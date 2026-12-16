# Open a document’s PDF

Open a local PDF with the file picker, press `RET` in Dired, or follow an Org
`file:` or `zf:` link to send it to `zopen`. Use `C-u C-c C-o` on an Org link
to open the PDF in Emacs instead. Remote files and background buffer visits
stay in Emacs.

Run `M-x night/open-corresponding-pdf` from a file buffer. In Org, the command
first checks the whole-file PDF export path, including any path set by
`#+EXPORT_FILE_NAME:`. It then checks beside the source file, for example
`report.pdf` beside `report.org` or `report.tex`. Run it from a PDF buffer to
open that PDF directly. The command passes the first readable local PDF to
`zopen` and reports the paths it checked if the PDF is missing.

Use `[[pdf-id:UUID][Open the report PDF]]` in Org, with the ID of the source
file or one of its headings. Following the link resolves the ID with Org’s
normal lookup and opens the PDF for the containing file. You can replace
`id:` with `pdf-id:` in an existing link, including one with a `::SEARCH`
suffix.
