#!/usr/bin/env python3
"""Read a bounded Gmail window and deliver qualified offers to Telegram."""

import argparse
import base64
import datetime as dt
from email.utils import getaddresses, parseaddr
import fcntl
from html import escape
from html.parser import HTMLParser
import json
import math
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
import time
import unicodedata
from urllib.parse import quote, urlsplit
from uuid import uuid4


ROOT = Path(os.environ.get('NIGHT_GMAIL_HOME', Path.home() / '.local/share/night-gmail'))
STATE = ROOT / 'offer-scan'
DAY = 86400
OFFER_HISTORY_GRACE = dt.timedelta(days=7)
API = 'https://gmail.googleapis.com/gmail/v1/users/{}/messages'
PHOTO_LABEL = 'Product photo'
PHOTO_LINE = f'  ![{PHOTO_LABEL}]('
ITAD_API = 'https://api.isthereanydeal.com'
ITAD_STEAM_SHOP = 61
CHART_COUNTRY = 'UA'
CHART_DAYS = 730
STEAM_APP = re.compile(r'https?://store\.steampowered\.com/app/([0-9]{1,10})(?:/([^/?#\s\]]*))?', re.I)


class GmailAuthError(RuntimeError):
    """Gmail refused the stored sign-in; only the user can fix it."""


def gmail():
    from google.auth.transport.requests import AuthorizedSession
    from google.oauth2.credentials import Credentials

    path = ROOT / 'mail/gmail/.credentials.gmailieer.json'
    if not path.exists():
        raise GmailAuthError('The Gmail credentials file is missing')
    return AuthorizedSession(Credentials.from_authorized_user_file(path))


def request(session, path='', **params):
    from google.auth.exceptions import RefreshError

    account = json.loads((ROOT / 'mail/gmail/.gmailieer.json').read_text())['account']
    # Gmail signals per-user rate limits as 429 or as 403 with a rate-limit
    # reason, for example while a lieer pull runs at the same time.
    for delay in (2, 4, 8, 16, 32, None):
        try:
            response = session.get(API.format(quote(account, safe='')) + path, params=params, timeout=30)
        except RefreshError as error:
            raise GmailAuthError(' '.join(str(error).split())[:300]) from error
        if response.status_code == 401:
            raise GmailAuthError('Gmail API returned HTTP 401')
        if response.ok:
            return response.json()
        reasons = gmail_error_reasons(response)
        limited = response.status_code in {429, 500, 502, 503, 504} or (
            response.status_code == 403 and reasons & {'rateLimitExceeded', 'userRateLimitExceeded'})
        if not limited or delay is None:
            detail = ', '.join(sorted(reasons)) or 'no reason given'
            raise RuntimeError(f'Gmail API returned HTTP {response.status_code} ({detail})')
        time.sleep(delay)


def gmail_error_reasons(response):
    try:
        error = response.json().get('error', {})
        return {str(item.get('reason', '')) for item in error.get('errors', [])} - {''}
    except ValueError:
        return set()


def desk(*args, text=None):
    command = shutil.which('agent-desk') or str(Path.home() / 'go/bin/agent-desk')
    return subprocess.run([command, *args], input=text, capture_output=True, text=True, timeout=60)


def desk_node():
    run = f'scan-{dt.date.today().isoformat()}/coord'
    desk('join', run, '--project', 'gmail-offers')
    return run


ALERTS = {
    'gmail': {
        'title': 'Gmail offers scan cannot sign in: re-authorize Gmail',
        'body': """The daily Gmail offers scan cannot sign in to Gmail, so no offers are scanned until it is re-authorized.

Gmail said: `{error}`

To fix it, sign in again with your own Google OAuth client (Desktop app type), then answer this question:

    ~/.local/share/night-gmail/night-gmail authorize -f -c <client_secret.json>

The steps for making the client are in `~/doom.d/docs/email.md` (section Personal Gmail).""",
        'recovered': ('Gmail offers scan can sign in again',
                      'A scan reached Gmail again, so the daily offer scans have resumed.'),
    },
    'itad': {
        'title': 'Gmail offers scan: IsThereAnyDeal API key missing or rejected',
        'body': """The Gmail offers scan cannot use the IsThereAnyDeal API, so Steam deals arrive without their IsThereAnyDeal link and Ukraine price chart. Everything else still works.

Problem: `{error}`

To fix it, copy the API key of your app at https://isthereanydeal.com/apps/my/ (the API Key field, not OAuth), then run this and answer this question:

    pbpaste > ~/.local/share/night-gmail/offer-scan/itad-api-key && chmod 600 ~/.local/share/night-gmail/offer-scan/itad-api-key""",
        'recovered': ('Gmail offers scan: IsThereAnyDeal key works again',
                      'A scan used the IsThereAnyDeal API again, so Steam deals get their charts again.'),
    },
}


def send_plain(title, body):
    command = '[[ -n ${tlg_heart-} ]] && command tsend --parse-mode=none -- "${tlg_heart}" "$1"'
    result = subprocess.run(['zsh', '-lc', command, 'gmail-offers', f'{title}\n\n{body}'],
                            capture_output=True, timeout=90)
    return result.returncode == 0


def raise_alert(state, service, error):
    """Report each outage of a service once: a blocking desk question from an agent session, else a Telegram message."""
    alerts = state.setdefault('alerts', {})
    if alerts.get(service):
        return
    spec = ALERTS[service]
    on_answer = shlex.join([sys.executable, str(Path(__file__).resolve()), 'alert-answered', service])
    problem = spec['body'].format(error=' '.join(str(error).split())[:300])
    body = (problem + '\n\n'
            'Answering only re-arms this alert: if the next scan still has the problem, it asks again. '
            'When a scan gets through, it says so here.\n')
    result = desk('ask', '--blocked', '--node', desk_node(), '--on-answer', on_answer,
                  '--title', spec['title'], text=body)
    #: The desk refuses callers that are no agent session, such as a Paseo command.
    if result.returncode and not send_plain(spec['title'], re.sub(r',? (then|and) answer this question', '', problem)):
        print('Neither agent-desk nor Telegram took the alert: ' + ' '.join(result.stderr.split())[:300], file=sys.stderr)
        return
    question = re.search(r'\bq-[0-9a-z]+\b', result.stdout)
    alerts[service] = {'question': question[0] if question else '', 'since': int(time.time())}
    save(state)


def clear_alert(state, service):
    alert = state.get('alerts', {}).pop(service, None)
    if not alert:
        return
    save(state)
    title, text = ALERTS[service]['recovered']
    question = alert.get('question')
    if not question or desk('tell', '--re', question, '--title', title, text=text + '\n').returncode:
        send_plain(title, text)


def save(state):
    temporary = STATE / 'state.tmp'
    temporary.write_text(json.dumps(state, ensure_ascii=False))
    temporary.replace(STATE / 'state.json')


def query_window(checkpoint, now):
    start = max(checkpoint if checkpoint is not None else now - DAY, now - 7 * DAY)
    after = max(start - 1, now - 7 * DAY)
    terms = (STATE / 'query').read_text().strip()
    if not terms:
        raise ValueError('Missing Gmail offer search terms')
    return start, f'{terms} after:{after} before:{now + 1}'


def fresh(timestamp):
    return timestamp >= time.time_ns() // 1_000_000 - 7 * DAY * 1000


def header_values(headers, name):
    return [h['value'] for h in headers if h['name'].lower() == name]


def sender_domain(headers):
    sender = next(iter(header_values(headers, 'from')), '')
    return parseaddr(sender)[1].rpartition('@')[2].casefold()


def keepa_alert(headers):
    domain = sender_domain(headers)
    return domain == 'keepa.com' or domain.endswith('.keepa.com')


def steam_mail(headers):
    domain = sender_domain(headers)
    return domain == 'steampowered.com' or domain.endswith('.steampowered.com')


def own_steam_account(headers):
    """Whether Steam addressed this mail to one of the wanted Steam accounts.

    Mail forwarded from other Steam accounts keeps their address in To, while
    Delivered-To names this mailbox, so only To identifies the account. The
    wanted addresses live in the private offer-scan/steam-accounts file, one
    per line; without it, no Steam mail is scanned.
    """
    path = STATE / 'steam-accounts'
    wanted = set()
    if path.exists():
        wanted = {line.strip().casefold() for line in path.read_text().splitlines()
                  if line.strip() and not line.lstrip().startswith('#')}
    recipients = {address.casefold() for _, address in getaddresses(header_values(headers, 'to'))}
    return bool(wanted & recipients)


def skipped_sender(headers):
    return keepa_alert(headers) or (steam_mail(headers) and not own_steam_account(headers))


def prune_history(state):
    cutoff = dt.datetime.now(dt.timezone.utc) - OFFER_HISTORY_GRACE
    if 'delivered_offers' in state:
        state['delivered_offers'] = [offer for offer in state['delivered_offers']
                                     if dt.datetime.fromisoformat(offer['expires']) > cutoff]


def fetch(state, probe=False):
    now = int(time.time())
    start, query = query_window(state.get('checkpoint'), now)
    candidates = {}
    with gmail() as session:
        args = {'q': query, 'maxResults': 500, 'fields': 'messages/id,nextPageToken,resultSizeEstimate'}
        while True:
            page = request(session, **args)
            for hit in page.get('messages', []):
                message_id = hit['id']
                details = request(session, '/' + message_id, format='metadata',
                                  metadataHeaders=['From', 'To'], fields='internalDate,payload/headers')
                received = int(details['internalDate'])
                if (start * 1000 <= received < now * 1000 and fresh(received)
                        and not skipped_sender(details.get('payload', {}).get('headers', []))):
                    candidates[message_id] = received
            if 'nextPageToken' not in page:
                break
            args['pageToken'] = page['nextPageToken']

    if probe:
        print(json.dumps({'candidates': len(candidates)}))
    elif candidates:
        prune_history(state)
        pending = {'token': uuid4().hex, 'through': now, 'candidates': candidates, 'opened': []}
        state['pending'] = pending
        save(state)
        print(json.dumps({'token': pending['token'], 'ids': list(candidates),
                          'delivered_offers': state.get('delivered_offers', [])}, ensure_ascii=False))
    else:
        finish_window(state, now)


class EmailHTML(HTMLParser):
    def __init__(self, images):
        super().__init__(convert_charrefs=True)
        self.text = []
        self.images = images
        self.hidden = None

    def handle_starttag(self, tag, attrs):
        if tag in {'style', 'script', 'template'}:
            self.hidden = tag
        if not self.hidden and tag in {'br', 'p', 'li', 'tr', 'div'}:
            self.text.append('\n')
        if self.hidden:
            return
        attrs = dict(attrs)
        link = attrs.get('href')
        if tag == 'a' and link and valid_link(link):
            self.text.append(f' [Link: {link}] ')
        if tag == 'img':
            url = public_image_url(attrs)
            if url and url not in self.images:
                self.images[url] = ' '.join((attrs.get('alt') or '').split())[:160]

    def handle_endtag(self, tag):
        if self.hidden == tag:
            self.hidden = None

    def handle_data(self, data):
        if not self.hidden:
            self.text.append(data)


def valid_link(link):
    try:
        url = urlsplit(link)
        return url.scheme in {'https', 'http'} and bool(url.hostname) and not url.username
    except ValueError:
        return False


def public_image_url(attrs):
    src = attrs.get('src') or ''
    # Product photos use public asset URLs. Do not embed personalized URLs,
    # tracking pixels, or addresses that the sender's browser must resolve.
    if len(src) > 1024 or not re.fullmatch(
        r'https://(?:[a-z0-9-]+\.)+[a-z]{2,}/[a-z0-9._~%/()-]+\.(?:jpe?g|png|webp)', src, re.I
    ):
        return ''
    host = urlsplit(src).hostname
    if host.endswith(('.local', '.localhost', '.internal', '.lan', '.test', '.invalid', '.example')):
        return ''
    for name in ('width', 'height'):
        size = re.fullmatch(r'([0-9]{1,5})(?:px)?', (attrs.get(name) or '').strip(), re.I)
        if size and int(size[1]) < 96:
            return ''
    return src


def body_text(part, images):
    headers = {item['name'].lower(): item['value'] for item in part.get('headers', [])}
    if part.get('filename') or 'attachment' in headers.get('content-disposition', '').lower():
        return []
    contents = [text for child in part.get('parts', []) for text in body_text(child, images)]
    mime = part.get('mimeType')
    data = part.get('body', {}).get('data')
    if mime not in {'text/plain', 'text/html'} or not data:
        return contents
    charset = re.search(r'charset\s*=\s*"?([\w.-]+)', headers.get('content-type', ''), re.I)
    raw = base64.urlsafe_b64decode(data + '=' * (-len(data) % 4))
    try:
        text = raw.decode(charset[1] if charset else 'utf-8', errors='replace')
    except LookupError:
        text = raw.decode('utf-8', errors='replace')
    if mime == 'text/html':
        parser = EmailHTML(images)
        parser.feed(text)
        text = ''.join(parser.text)
    return contents + [text]


BODY_LIMIT = 12000


def compact_body(text):
    """Collapse layout whitespace and cap the length, so one opened mail fits an agent's tool output."""
    lines, blank = [], False
    for line in text.splitlines():
        line = ' '.join(line.split())
        if line or not blank:
            lines.append(line)
        blank = not line
    body = '\n'.join(lines).strip()
    if len(body) > BODY_LIMIT:
        body = body[:BODY_LIMIT].rstrip() + '\n[Body truncated]'
    return body


def current_run(state, token):
    pending = state.get('pending')
    if not pending or pending['token'] != token:
        raise ValueError('This scan has been superseded or completed')
    return pending


def gmail_link(message_id, thread_id):
    """Link to an exact Message-ID search, falling back to the Gmail thread."""
    root = 'https://mail.google.com/mail/u/0/'
    message_id = message_id.strip().strip('<>')
    if re.fullmatch(r'[^\s<>]+@[^\s<>]+', message_id):
        return root + '#search/' + quote('rfc822msgid:' + message_id, safe='')
    if re.fullmatch(r'[0-9a-fA-F]+', thread_id):
        return root + '#all/' + thread_id
    return ''


def open_message(state, token, message_id):
    pending = current_run(state, token)
    received = pending['candidates'].get(message_id)
    if received is None:
        raise ValueError('Message was outside the selected scan window')
    result = {'id': message_id, 'expired': True}
    if fresh(received):
        with gmail() as session:
            message = request(session, '/' + message_id, format='full', fields='internalDate,threadId,payload')
        if fresh(int(message['internalDate'])):
            payload = message['payload']
            header_list = payload.get('headers', [])
            headers = {h['name'].lower(): h['value'] for h in header_list}
            link = gmail_link(headers.get('message-id', ''), message.get('threadId', ''))
            if link:
                pending.setdefault('sources', {})[message_id] = link
            images = {}
            body = compact_body('\n\n'.join(body_text(payload, images)))
            pending.setdefault('images', {})[message_id] = list(images)
            result = {
                'id': message_id,
                'received': dt.datetime.fromtimestamp(received / 1000, dt.timezone.utc).isoformat(),
                'subject': headers.get('subject', ''),
                'sender': headers.get('from', ''),
                'body': body,
                'images': [{'id': i, 'url': url, 'alt': alt}
                           for i, (url, alt) in enumerate(images.items(), 1)],
            }
            if steam_mail(header_list) and own_steam_account(header_list):
                apps = {}
                for app_id, slug in STEAM_APP.findall(body):
                    apps.setdefault(app_id, ' '.join((slug or '').split('_')))
                pending.setdefault('steam_apps', {})[message_id] = list(apps)
                result['steam_wishlist_account'] = True
                result['steam_apps'] = [{'appid': int(i), 'slug': slug} for i, slug in apps.items()]
    if message_id not in pending['opened']:
        pending['opened'].append(message_id)
    save(state)
    print(json.dumps(result, ensure_ascii=False))


def field(offer, name, default=''):
    value = offer.get(name, default)
    if not isinstance(value, str):
        raise ValueError(f'{name} must be text')
    return ' '.join(value.split())


def positive_amount(offer, name):
    amount = offer.get(name) or 0
    if type(amount) not in {float, int} or not math.isfinite(amount) or amount < 0:
        raise ValueError(f'{name} must be a non-negative number')
    return amount


def normalize_offer_text(text):
    return ' '.join(re.findall(r'[^\W_]+', unicodedata.normalize('NFKC', text).casefold()))


def delivery_record(offer, merchant, terms, percent, eur, deadline, code):
    return {
        'merchant': normalize_offer_text(merchant),
        'scope': normalize_offer_text(field(offer, 'offer_scope') or terms),
        'percent': float(percent),
        'eur': float(eur),
        'redemption': offer['redemption'],
        'code': unicodedata.normalize('NFKC', code).casefold(),
        'expires': deadline.astimezone(dt.timezone.utc).isoformat(),
    }


def delivery_key(record):
    # A reminder can extend a still-live offer without otherwise changing it.
    return json.dumps({key: value for key, value in record.items() if key != 'expires'},
                      sort_keys=True, ensure_ascii=False)


def markdown(text):
    """Keep email-derived text literal in Telegram's rich Markdown parser."""
    return re.sub(r'([\\`*_{}\[\]()#+.!|~$-])', r'\\\1', escape(text, quote=False))


def itad_key():
    path = STATE / 'itad-api-key'
    return path.read_text().strip() if path.exists() else ''


def itad_get(key, path, **params):
    import requests

    response = requests.get(ITAD_API + path, params=params, headers={'ITAD-API-Key': key}, timeout=20)
    if response.status_code in {401, 403}:
        reason = ' '.join(response.text.split())[:200]
        raise ItadKeyError(f'IsThereAnyDeal returned HTTP {response.status_code}: {reason}')
    response.raise_for_status()
    return response.json()


def itad_game(key, app_id):
    """The IsThereAnyDeal game for a Steam app id, or None."""
    found = itad_get(key, '/games/lookup/v1', appid=app_id)
    game = found.get('game') if found.get('found') else None
    if (game and re.fullmatch(r'[0-9a-z][0-9a-z-]*', str(game.get('slug', '')))
            and re.fullmatch(r'[0-9a-f-]{36}', str(game.get('id', '')))):
        return {'id': game['id'], 'slug': game['slug'], 'title': str(game.get('title', ''))}
    return None


class ItadKeyError(RuntimeError):
    """IsThereAnyDeal has no usable API key: missing, invalid or expired."""


def check_itad(state):
    """Alert when the IsThereAnyDeal key is missing or rejected; clear the alert when it works."""
    key = itad_key()
    try:
        if not key:
            raise ItadKeyError('The key file offer-scan/itad-api-key is missing or empty')
        itad_get(key, '/games/lookup/v1', appid=620)
    except ItadKeyError as error:
        raise_alert(state, 'itad', error)
    except Exception as error:  # A network hiccup says nothing about the key.
        print(f'IsThereAnyDeal check failed: {error}', file=sys.stderr)
    else:
        clear_alert(state, 'itad')


def itad_page(game):
    return f'https://isthereanydeal.com/game/{game["slug"]}/history/'


def itad_history(key, game_id):
    """Steam price changes in the chart country, oldest first: (time, price, regular, currency)."""
    since = dt.datetime.now(dt.timezone.utc) - dt.timedelta(days=CHART_DAYS)
    rows = itad_get(key, '/games/history/v2', id=game_id, country=CHART_COUNTRY,
                    shops=ITAD_STEAM_SHOP, since=since.isoformat(timespec='seconds'))
    points = []
    for row in rows:
        if (row.get('shop') or {}).get('id') != ITAD_STEAM_SHOP:
            continue
        when = dt.datetime.fromisoformat(row['timestamp'])
        deal = row.get('deal')
        if deal:
            points.append((when, float(deal['price']['amount']), float(deal['regular']['amount']),
                           str(deal['price']['currency'])))
        else:
            points.append((when, None, None, None))
    return sorted(points, key=lambda point: point[0])


def nice_step(span, ticks=5):
    raw = span / ticks
    magnitude = 10 ** math.floor(math.log10(raw)) if raw > 0 else 1
    return next(magnitude * f for f in (1, 2, 2.5, 5, 10) if magnitude * f >= raw)


def price_chart_svg(title, points, now):
    """A step chart of the Steam price and regular price, as SVG text."""
    priced = [p for p in points if p[1] is not None]
    currency = priced[-1][3]
    width, height, left, right, top, bottom = 960, 440, 64, 120, 84, 44
    x0, x1 = points[0][0], now
    span = max((x1 - x0).total_seconds(), 1)
    step = nice_step(max(max(p[2] for p in priced), max(p[1] for p in priced)) * 1.05)
    y_max = step * math.ceil(max(max(p[2] for p in priced), max(p[1] for p in priced)) * 1.05 / step)
    def x(when):
        return left + (width - left - right) * (when - x0).total_seconds() / span
    def y(amount):
        return top + (height - top - bottom) * (1 - amount / y_max)
    def esc(text):
        return escape(text, quote=True)
    ink, muted, grid, series = '#191919', '#666666', '#e4e4e4', '#257de0'
    out = [f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" '
           f'viewBox="0 0 {width} {height}" font-family="Helvetica, Arial, sans-serif">',
           f'<rect width="{width}" height="{height}" fill="#ffffff"/>',
           f'<text x="{left}" y="30" font-size="20" font-weight="bold" fill="{ink}">{esc(title[:70])}</text>',
           f'<text x="{left}" y="54" font-size="14" fill="{muted}">Steam price in Ukraine ({esc(currency)}), '
           f'from IsThereAnyDeal</text>']
    tick = 0.0
    while tick <= y_max + 1e-9:
        out.append(f'<line x1="{left}" x2="{width - right}" y1="{y(tick):.1f}" y2="{y(tick):.1f}" '
                   f'stroke="{grid}" stroke-width="1"/>')
        out.append(f'<text x="{left - 8}" y="{y(tick) + 4:.1f}" font-size="12" fill="{muted}" '
                   f'text-anchor="end">{tick:g}</text>')
        tick += step
    months = max(1, round(span / (86400 * 30.4) / 6))
    month = dt.datetime(x0.year, x0.month, 1, tzinfo=x0.tzinfo) 
    labels = 0
    while month <= x1 and labels < 12:
        if month >= x0:
            out.append(f'<text x="{x(month):.1f}" y="{height - bottom + 20}" font-size="12" fill="{muted}" '
                       f'text-anchor="middle">{month.strftime("%b %Y")}</text>')
            labels += 1
        total = month.month - 1 + months
        month = month.replace(year=month.year + total // 12, month=total % 12 + 1)
    def path(index, dashed, colour, widthpx):
        segments, current = [], []
        for here, after in zip(points, points[1:] + [(now, None, None, None)]):
            if here[index] is None:
                if current:
                    segments.append(current)
                current = []
                continue
            current += [(x(here[0]), y(here[index])), (x(after[0]), y(here[index]))]
        if current:
            segments.append(current)
        dash = ' stroke-dasharray="6 5"' if dashed else ''
        return [f'<polyline fill="none" stroke="{colour}" stroke-width="{widthpx}"{dash} '
                f'stroke-linejoin="round" points="' + ' '.join(f'{a:.1f},{b:.1f}' for a, b in seg) + '"/>'
                for seg in segments]
    out += path(2, True, muted, 1.5) + path(1, False, series, 2)
    low = min(priced, key=lambda p: (p[1], p[0]))
    last = priced[-1]
    out.append(f'<circle cx="{x(low[0]):.1f}" cy="{y(low[1]):.1f}" r="5" fill="{series}" '
               f'stroke="#ffffff" stroke-width="2"/>')
    anchor = 'end' if x(low[0]) > width - right - 140 else 'start'
    shift = -8 if anchor == 'end' else 8
    out.append(f'<text x="{x(low[0]) + shift:.1f}" y="{y(low[1]) + 20:.1f}" font-size="13" fill="{ink}" '
               f'text-anchor="{anchor}">Lowest {low[1]:.2f} ({low[0].strftime("%b %Y")})</text>')
    out.append(f'<text x="{width - right + 8}" y="{y(last[1]) + 4:.1f}" font-size="13" fill="{ink}">'
               f'Now {last[1]:.2f}</text>')
    regular_y = min(y(last[2]) - 6, y(last[1]) - 14)
    out.append(f'<text x="{width - right + 8}" y="{regular_y:.1f}" font-size="12" fill="{muted}">'
               f'Regular {last[2]:.2f}</text>')
    legend_x = width - right - 260
    out.append(f'<line x1="{legend_x}" x2="{legend_x + 24}" y1="50" y2="50" stroke="{series}" stroke-width="2"/>'
               f'<text x="{legend_x + 30}" y="54" font-size="13" fill="{ink}">Price</text>'
               f'<line x1="{legend_x + 90}" x2="{legend_x + 114}" y1="50" y2="50" stroke="{muted}" '
               f'stroke-width="1.5" stroke-dasharray="6 5"/>'
               f'<text x="{legend_x + 120}" y="54" font-size="13" fill="{ink}">Regular price</text>')
    out.append('</svg>')
    return '\n'.join(out)


def price_chart_png(key, game, directory):
    points = itad_history(key, game['id'])
    if not any(p[1] is not None for p in points):
        return None
    now = dt.datetime.now(dt.timezone.utc)
    svg = directory / f'{game["slug"]}.svg'
    png = directory / f'{game["slug"]}.png'
    svg.write_text(price_chart_svg(game['title'] or game['slug'], points, now))
    renderer = shutil.which('rsvg-convert') or '/opt/homebrew/bin/rsvg-convert'
    subprocess.run([renderer, '--zoom=2', '-o', str(png), str(svg)], check=True, capture_output=True, timeout=60)
    return png


def send_charts(charts):
    """Send each delivered Steam game's price chart as a photo. Best effort."""
    key = itad_key()
    if not key or not charts:
        return
    directory = STATE / 'charts'
    directory.mkdir(mode=0o700, exist_ok=True)
    command = ('[[ -n ${tlg_heart-} ]] || exit 1\n'
               'command tsend --parse-mode=html --file="$2" -- "${tlg_heart}" "$1"')
    shell = next(path for path in ('/opt/homebrew/bin/zsh', '/usr/local/bin/zsh', '/bin/zsh')
                 if os.access(path, os.X_OK))
    for chart in charts:
        game = chart['game']
        try:
            png = price_chart_png(key, game, directory)
            if not png:
                continue
            caption = (f'<b>{escape(game["title"] or game["slug"])}</b>: Steam price history in Ukraine\n'
                       f'<a href="{escape(steamdb_chart(chart["app_id"]))}">SteamDB (Ukraine)</a> · '
                       f'<a href="{escape(itad_page(game))}">IsThereAnyDeal</a>')
            result = subprocess.run([shell, '-lc', command, 'gmail-offers', caption, str(png)],
                                    capture_output=True, timeout=120)
            if result.returncode:
                raise RuntimeError('Telegram photo delivery failed')
        except Exception as error:  # A chart never blocks the scan.
            print(f'Price chart for Steam app {chart["app_id"]} skipped: {error}', file=sys.stderr)
        finally:
            for leftover in directory.glob(f'{game["slug"]}.*'):
                leftover.unlink(missing_ok=True)


def steamdb_chart(app_id):
    # SteamDB serves its price history on the app page; cc selects the store region.
    return f'https://steamdb.info/app/{app_id}/?cc=ua'


def markdown_link(label, url):
    destination = quote(url, safe=':/?#[]@!$&\'*,;=+%~-._')
    return f'[{label}]({destination})'


def render_offers(offers, pending, state):
    groups = {}
    key = itad_key()
    now = dt.datetime.now(dt.timezone.utc)
    seen = {delivery_key(record) for record in state.get('delivered_offers', [])
            if dt.datetime.fromisoformat(record['expires']) > now}
    legacy_sent = state.get('sent', {})
    for offer in offers:
        source = offer['id']
        if source not in pending['opened'] or not fresh(pending['candidates'][source]):
            raise ValueError('Offer did not come from an opened, recent message')
        merchant = field(offer, 'merchant')
        deadline = dt.datetime.fromisoformat(offer['expires'])
        if deadline.tzinfo is None:
            raise ValueError('Expiry must include its time zone')
        percent, eur = positive_amount(offer, 'percent'), positive_amount(offer, 'eur')
        if deadline <= now + dt.timedelta(hours=2) or (percent < 25 and eur < 10):
            continue
        redemption = offer['redemption']
        code = field(offer, 'code')
        if redemption not in {'code', 'credit', 'automatic'} or (redemption == 'code' and not code):
            raise ValueError('Offer needs a concrete redemption method')
        terms, expiry = field(offer, 'conditions'), field(offer, 'expiry_display')
        links = offer.get('links', [])
        if not merchant or not terms or not expiry or not isinstance(links, list) or not all(
            isinstance(link, str) and not any(char.isspace() for char in link) and valid_link(link)
            for link in links
        ):
            raise ValueError('Invalid offer summary fields')
        legacy_key = json.dumps([source, merchant.casefold(), deadline.isoformat(), code])
        record = delivery_record(offer, merchant, terms, percent, eur, deadline, code)
        key = delivery_key(record)
        if key in seen or legacy_key in legacy_sent:
            continue
        seen.add(key)
        discount = ' / '.join(part for part in [f'{percent:g}%' if percent else '', f'€{eur:g}' if eur else ''] if part)
        value = field(offer, 'price')
        excerpt = field(offer, 'english_excerpt')
        if not excerpt or len(excerpt) > 850:
            raise ValueError('Include a concise English excerpt of the source offer')
        actions = [markdown_link('Redeem offer' if i == 1 else f'Redeem option {i}', link)
                   for i, link in enumerate(links, 1)]
        steam_apps = offer.get('steam_appids', [])
        if not isinstance(steam_apps, list):
            raise ValueError('steam_appids must be a list')
        known_apps = pending.get('steam_apps', {}).get(source, [])
        charts = []
        for app_id in dict.fromkeys(steam_apps):
            if type(app_id) is not int or str(app_id) not in known_apps:
                raise ValueError('steam_appids must come from the opened message')
            actions.append(markdown_link('SteamDB price chart (Ukraine)', steamdb_chart(app_id)))
            game = None
            if key:
                try:
                    game = itad_game(key, app_id)
                except Exception as error:  # The links and chart are extras.
                    print(f'IsThereAnyDeal lookup for Steam app {app_id} failed: {error}', file=sys.stderr)
            if game:
                actions.append(markdown_link('IsThereAnyDeal price history', itad_page(game)))
                charts.append({'app_id': app_id, 'game': game})
        gmail_url = pending.get('sources', {}).get(source)
        if gmail_url:
            actions.append(markdown_link('Open in Gmail', gmail_url))
        scope = field(offer, 'offer_scope')
        lines = [f'  - **Offer:** {markdown(scope)}'] if scope else []
        lines.append(f'  - **Discount:** {discount}' + (f' ({markdown(value)})' if value else ''))
        if code:
            lines.append(f'  - **Code:** {markdown(code)}')
        lines += [f'  - **Expiry:** {markdown(expiry)}', f'  - **Conditions:** {markdown(terms)}']
        if actions:
            lines.append('  - ' + ' · '.join(actions))
        lines += ['', '  <details><summary>Offer details in English</summary>', '',
                  '  ' + markdown(excerpt), '']
        image_ids = offer.get('image_ids', [])
        if isinstance(image_ids, list):
            images = pending.get('images', {}).get(source, [])
            selected = list(dict.fromkeys(i for i in image_ids if type(i) is int and 1 <= i <= len(images)))
            for image_id in selected[:2]:
                lines += ['  !' + markdown_link(PHOTO_LABEL, images[image_id - 1]), '']
        lines.append('  </details>')
        block = '\n'.join(lines)
        _, blocks, records, group_charts = groups.setdefault(record['merchant'], (merchant, [], [], []))
        blocks.append(block)
        records.append(record)
        group_charts += charts
    for merchant, blocks, records, group_charts in groups.values():
        yield f'- **{markdown(merchant)}**\n' + '\n\n'.join(blocks), records, group_charts


def without_photos(text):
    return '\n'.join(line for line in text.split('\n') if not line.startswith(PHOTO_LINE))


def telegram_batch_fits(text):
    return (len(text) <= 32768 and text.count('\n' + PHOTO_LINE) <= 50
            and len(without_photos(text).encode('utf-16-le')) // 2 <= 3900)


def notify(text):
    # Use the same destination as notif-tlg-heart and send the rich source as data.
    command = ('[[ -n ${tlg_heart-} ]] || exit 1\n'
               'command tsend --parse-mode=rich -- "${tlg_heart}" "$1"')
    shell = next(path for path in ('/opt/homebrew/bin/zsh', '/usr/local/bin/zsh', '/bin/zsh')
                 if os.access(path, os.X_OK))
    args = [shell, '-lc', command, 'gmail-offers']
    result = subprocess.run(args + [text], capture_output=True, timeout=60)
    # A confirmed Telegram media rejection is safe to retry without photos.
    # A transport failure may have delivered the first request already.
    if result.returncode and re.search(
        rb'(?m)^tsend: Cannot send a rich message to .*?(?:WEBPAGE_CURL_FAILED|WEBPAGE_MEDIA_EMPTY|MEDIA_INVALID|'
        rb'PHOTO_INVALID|IMAGE_PROCESS_FAILED|RICH_MESSAGE_INVALID|CHAT_SEND_PHOTOS_FORBIDDEN|'
        rb'WebpageCurlFailedError|MediaInvalidError|PhotoInvalid\w*Error|ChatSendPhotosForbiddenError|'
        rb'failed to get HTTP URL content|wrong type of the web page content)', result.stderr, re.I
    ):
        plain = without_photos(text)
        if plain != text:
            result = subprocess.run(args + [plain], capture_output=True, timeout=60)
    if result.returncode:
        raise RuntimeError('Telegram delivery failed')


def finish_window(state, through):
    prune_history(state)
    state['checkpoint'] = through
    state.pop('pending', None)
    state.pop('sent', None)
    save(state)


def complete_scan(state, token, offers):
    pending = current_run(state, token)
    if set(pending['opened']) != set(pending['candidates']):
        raise ValueError('Open each selected message before completing the scan')
    if not isinstance(offers, list):
        raise ValueError('Expected a JSON array of offers')
    prune_history(state)
    batches = []
    text, delivered, charts = '', [], []
    for block, records, block_charts in render_offers(offers, pending, state):
        if not telegram_batch_fits(block):
            block = without_photos(block)
        if not telegram_batch_fits(block):
            raise ValueError('A merchant summary is too long for Telegram')
        joined = '\n'.join(filter(None, [text, block]))
        if not telegram_batch_fits(joined):
            batches.append((text, delivered, charts))
            text, delivered, charts = block, records, block_charts
        else:
            text, delivered, charts = joined, delivered + records, charts + block_charts
    if text:
        batches.append((text, delivered, charts))
    for text, records, batch_charts in batches:
        notify(text)
        state.setdefault('delivered_offers', []).extend(records)
        save(state)
        send_charts(batch_charts)
    finish_window(state, pending['through'])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest='command', required=True)
    sub.add_parser('fetch').add_argument('--probe', action='store_true')
    open_cmd = sub.add_parser('open')
    open_cmd.add_argument('token')
    open_cmd.add_argument('message_id')
    complete_cmd = sub.add_parser('email-complete-offer-scan', aliases=['finish'],
                                  help='Deliver qualifying offers and save the checkpoint.')
    complete_cmd.add_argument('token')
    complete_cmd.add_argument('--offers', type=Path)
    sub.add_parser('alert-answered', help='Re-arm an alert after the user answered it.').add_argument(
        'service', choices=sorted(ALERTS))
    args = parser.parse_args()
    os.umask(0o077)
    STATE.mkdir(mode=0o700, exist_ok=True)
    with (STATE / 'lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        path = STATE / 'state.json'
        state = json.loads(path.read_text()) if path.exists() else {}
        if args.command == 'alert-answered':
            # agent-desk runs this when the user answers an alert's question.
            state.get('alerts', {}).pop(args.service, None)
            save(state)
            return
        try:
            if args.command == 'fetch':
                check_itad(state)
                fetch(state, args.probe)
            elif args.command == 'open':
                open_message(state, args.token, args.message_id)
            else:
                complete_scan(state, args.token, json.loads(args.offers.read_text()) if args.offers else [])
        except GmailAuthError as error:
            raise_alert(state, 'gmail', error)
            sys.exit(f'Gmail sign-in failed: {error}')
        if args.command == 'fetch':
            clear_alert(state, 'gmail')


if __name__ == '__main__':
    main()
