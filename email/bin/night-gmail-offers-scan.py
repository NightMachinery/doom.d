#!/usr/bin/env python3
"""Scan Gmail for offers with a model that has no tools.

This is the unattended driver of night-gmail-offers.py. That script fetches the
mails, checks the offers and sends them to Telegram; here a model reads each
mail in a call of its own, without tools, files or network (ai_no_tools.py in
~/scripts/python). A mail that tries to give orders can only spoil its own
offers: links must occur in that same mail, and everything else is checked and
escaped before it is sent.

Mails about passwords, sign-ins and codes are never shown to the model.

A program of yours can have the model look for something else in the same mails:
put it at ~/.local/share/night-gmail/offer-scan/finds-hook. Called with --ask it
prints what to look for, as JSON: {"task": ..., "schema": <the form of a list>}.
After the scan it gets {"finds": [...]} on standard input, each find with the
sender's site, the date and the link of its mail, but never a mail. What it does
not take waits for the next scan. Delete the file to end this.

    night-gmail-offers-scan.py             # scan, deliver, advance the checkpoint
    night-gmail-offers-scan.py --dry-run   # print what would be sent; change nothing

The Paseo schedule "Gmail offers scan" runs it every day as its command before the
run. Standard output stays empty, so Paseo never asks the schedule's own model:
this script asks one for each mail instead. Counts go to ~/logs/gmail-offers.log.
"""

import argparse
import contextlib
import copy
import datetime as dt
import fcntl
import importlib.util
import io
import json
import os
import re
import subprocess
import sys
from pathlib import Path

sys.path.insert(0, str(Path.home() / 'scripts/python'))
from ai_no_tools import AskError, ask  # noqa: E402

spec = importlib.util.spec_from_file_location('offers', Path(__file__).with_name('night-gmail-offers.py'))
base = importlib.util.module_from_spec(spec)
spec.loader.exec_module(base)

ACCOUNT = re.compile(
    r'pass(word|wort|code|key)|kennwort|zwei-?faktor|two-?factor|2fa\b|\botp\b|one-?time|einmal(code|kennwort|passwort|pin)|'
    r'(verification|security|login|sign-?in|access|confirmation) code|(best(ä|ae)tigungs|sicherheits|anmelde|zugangs|verifizierungs)-?code|'
    r'security (alert|notice)|sicherheits(warnung|hinweis|meldung)|new (sign-?in|login|device)|neue anmeldung|neues ger(ä|ae)t|'
    r'(verify|confirm) your (e-?mail|account|identity)|(e-?mail|konto|identit(ä|ae)t)\S* (best(ä|ae)tigen|verifizieren)|'
    r'recovery|wiederherstell|zur(ü|ue)cksetz|magic link|anmeldelink', re.I)
#: In a body only plain signs count: shop footers mention accounts and passwords.
ACCOUNT_BODY = re.compile(
    r'reset (your|the) password|passwort zur(ü|ue)cksetzen|(verification|security|login|sign-?in) code (is|:)|'
    r'(best(ä|ae)tigungs|sicherheits|anmelde|verifizierungs)-?code (ist|lautet|:)|one-?time (code|password)|einmal(code|passwort)', re.I)

TEXT = {'type': 'string'}
NUMBER = {'type': 'number'}
SCHEMA = {
    'type': 'object', 'additionalProperties': False, 'required': ['offers'],
    'properties': {'offers': {'type': 'array', 'maxItems': 12, 'items': {
        'type': 'object', 'additionalProperties': False,
        'required': ['merchant', 'offer_scope', 'expires', 'expiry_display', 'conditions', 'redemption',
                     'links', 'english_excerpt'],
        'properties': {
            'merchant': TEXT, 'offer_scope': TEXT, 'percent': NUMBER, 'eur': NUMBER, 'price': TEXT, 'code': TEXT,
            'expires': {'type': 'string', 'description': 'ISO 8601 with UTC offset'},
            'expiry_display': TEXT, 'conditions': TEXT,
            'redemption': {'type': 'string', 'enum': ['code', 'credit', 'automatic']},
            'links': {'type': 'array', 'items': TEXT, 'maxItems': 4}, 'english_excerpt': TEXT,
            'image_ids': {'type': 'array', 'items': {'type': 'integer'}, 'maxItems': 2},
            'steam_appids': {'type': 'array', 'items': {'type': 'integer'}, 'maxItems': 1},
        }}}},
}

TASK = """Find genuinely worthwhile offers in one e-mail (German or English) and return them; return an empty list if none qualifies. Now: {now}.

An offer qualifies only if every condition holds:
- It guarantees at least 25% off or at least 10 euros in savings. Compare prices only when both are stated. A free seat for a normally paid event qualifies if the price is explicitly waived; an inherently free event or a vague "up to" discount does not.
- It has a stated expiry more than two hours away. Use the stated time zone, or Europe/Berlin for German offers without one. If only a date is stated, use the start of that date for `expires` unless the message explicitly includes that whole date, and keep `expiry_display` free of a time. An event date alone is not a deadline.
- It needs no referral and names a concrete way to redeem: a promo code, account credit, or an automatic discount. A venue that explicitly applies an advertised rate counts as automatic. A generic sale announcement is not enough.
- It is not a price, stock or product-tracking alert from Keepa, also when forwarded.
- It is not for streaming of any kind (subscriptions, trials, rentals, streamed events). In-person cinema, theatre and concerts are fine.
- It is not for a video game, DLC, in-game item or gaming subscription. One exception: if `steam_wishlist_account` is true, each game in the mail may qualify under the other rules: merchant "Steam", one offer per game, `offer_scope` "<game title> wishlist sale", redemption "automatic", the stated "Offer ends" time as expiry, and `steam_appids` with that game's number from `steam_apps`.
- It is not in `already_sent`, not even as a reminder, with other wording, or with only a later expiry. A new campaign or a material change to savings, items, eligibility or redemption counts as new.
Look closely at theatre, opera, cinema, concert and museum offers for students or staff.

Fields: `merchant` is the usual name. `offer_scope` is a short, stable English label of what is discounted; reuse the wording of `already_sent` where it fits. `conditions` covers eligibility, minimum spend and how to redeem. `links` are redemption links copied exactly from the mail. `english_excerpt` is a short English version of the relevant passage, under 850 characters. `image_ids` names up to two images from `images` that clearly show the offered product; leave out logos, banners and anything unclear. Leave out e-mail addresses, personal links, tracking and unsubscribe links."""


LOG = Path.home() / 'logs/gmail-offers.log'
HOOK = base.STATE / 'finds-hook'


def report(line):
    print(line, file=sys.stderr)
    LOG.parent.mkdir(exist_ok=True)
    with LOG.open('a') as log:
        print(f'{dt.datetime.now():%F %T} {line}', file=log)


def quiet(function, *args):
    out = io.StringIO()
    with contextlib.redirect_stdout(out):
        function(*args)
    return json.loads(out.getvalue()) if out.getvalue().strip() else None


def about_account(mail):
    return bool(ACCOUNT.search(mail.get('subject', '')) or ACCOUNT_BODY.search(mail.get('body', '')))


def usable(offer, mail, state, pending):
    """Whether night-gmail-offers.py accepts this offer; one bad offer must not stop the rest."""
    offer['id'] = mail['id']
    offer['links'] = [link for link in dict.fromkeys(offer.get('links', [])) if link in mail['body']]
    offer['english_excerpt'] = ' '.join(str(offer.get('english_excerpt', '')).split())[:849]
    try:
        list(base.render_offers([offer], pending, state))
    except (ValueError, KeyError, TypeError, OverflowError) as error:
        report(f'{mail["id"]}: offer dropped: {error}')
        return False
    return True


def hook(*args, given=''):
    """What the hook answers, or None when there is none or it fails."""
    if not HOOK.exists():
        return None
    try:
        run = subprocess.run([HOOK, *args], input=given, text=True, capture_output=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired) as error:
        report(f'finds-hook: {type(error).__name__}')
        return None
    if run.returncode:
        report('finds-hook: ' + (' '.join(run.stderr.split())[:200] or f'exit code {run.returncode}'))
        return None
    return run.stdout


def wishes():
    """The task and the schema for the model, with what the hook wants besides."""
    task = TASK.format(now=dt.datetime.now().astimezone().isoformat(timespec='minutes'))
    try:
        wish = json.loads(hook('--ask') or '')
        schema = copy.deepcopy(SCHEMA)
        schema['properties']['finds'] = wish['schema']
        schema['required'].append('finds')
        return task + '\n\n' + wish['task'], schema
    except (ValueError, KeyError, TypeError):
        return task, SCHEMA


def said(find, mail):
    """A find without what its mail does not say: a model may make up a code, a link or a quote."""
    text = ' '.join(f'{mail["subject"]} {mail["body"]}'.split())
    find = {k: v for k, v in find.items()
            if k not in ('code', 'link', 'quote') or ' '.join(str(v).split()) in text}
    return find | {'mail': {'from': base.parseaddr(mail['sender'])[1].rpartition('@')[2], 'date': mail['received'][:10]}}


def hand_over(state):
    """Give the hook what was found; it waits in the state until the hook has taken it."""
    if state.get('finds'):
        answer = hook(given=json.dumps({'finds': state['finds']}))
        if answer is not None:
            report('finds-hook: ' + ' '.join(answer.split())[:200])
            del state['finds']
            base.save(state)


def scan(state, model):
    batch = quiet(base.fetch, state)
    if not batch:
        return None, [], [], {'mails': 0}
    offers, finds, count = [], [], {'mails': len(batch['ids']), 'account': 0, 'expired': 0}
    task, schema = wishes()
    for message_id in batch['ids']:
        mail = quiet(base.open_message, state, batch['token'], message_id)
        if mail.get('expired'):
            count['expired'] += 1
            continue
        if about_account(mail):
            count['account'] += 1
            continue
        sent = batch['delivered_offers'] + [
            {k: o.get(k) for k in ('merchant', 'offer_scope', 'percent', 'eur', 'code', 'expires')} for o in offers]
        answer = ask(task + '\n\nalready_sent: ' + json.dumps(sent, ensure_ascii=False),
                     json.dumps({k: v for k, v in mail.items() if k != 'id'}, ensure_ascii=False),
                     schema=schema, model=model)
        offers += [o for o in answer.get('offers', []) if usable(o, mail, state, state['pending'])]
        link = state['pending'].get('sources', {}).get(message_id, '')
        for find in answer.get('finds', []):
            find = said(find, mail)
            find['mail']['link'] = link
            finds.append(find)
    return batch['token'], offers, finds, count


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('--dry-run', action=argparse.BooleanOptionalAction, default=False,
                        help='send nothing and save nothing (default: %(default)s)')
    parser.add_argument('--model', default='haiku', help='default: %(default)s')
    parser.add_argument('--days', type=float, help='with --dry-run: look this far back instead of to the last scan')
    args = parser.parse_args()
    if args.days and not args.dry_run:
        parser.error('--days needs --dry-run')
    os.umask(0o077)
    base.STATE.mkdir(mode=0o700, exist_ok=True)
    with (base.STATE / 'lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        path = base.STATE / 'state.json'
        state = json.loads(path.read_text()) if path.exists() else {}
        if args.dry_run:
            state, base.save = copy.deepcopy(state), lambda _: None
            if args.days:
                state['checkpoint'] = int(dt.datetime.now().timestamp() - args.days * base.DAY)
        try:
            if not args.dry_run:
                base.check_itad(state)
            token, offers, finds, count = scan(state, args.model)
        except base.GmailAuthError as error:
            if not args.dry_run:
                base.raise_alert(state, 'gmail', error)
            report(f'Gmail sign-in failed: {error}')
            sys.exit(1)
        except AskError as error:
            #: The checkpoint stays, so the next run covers these mails again.
            report(f'The model could not be asked: {error}')
            sys.exit(1)
        if args.dry_run:
            print(json.dumps({'count': count, 'offers': offers, 'finds': finds}, ensure_ascii=False, indent=1))
            return
        base.clear_alert(state, 'gmail')
        if finds:
            state['finds'] = (state.get('finds', []) + finds)[-200:]
        if token:
            base.complete_scan(state, token, offers)
        report(f'{count} offers={len(offers)} finds={len(finds)}')
        hand_over(state)


if __name__ == '__main__':
    main()
