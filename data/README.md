# Embedded data files

- pico.classless.blue.min.css: CSS stylesheet from https://picocss.com
- simple-datatables.min.js + simple-datatables.min.css: JavaScript and
  stylesheet of simple-datatables v10.4.0 (https://simple-datatables.github.io/),
  vendored from `https://cdn.jsdelivr.net/npm/simple-datatables@10.4.0`. Served
  locally so the explorer does not depend on a CDN at page-load time.
  **License: LGPL-3.0** — see `LICENSES/LGPL-3.0.txt` and
  `LICENSES/simple-datatables-NOTICE.txt` in this directory, and
  `THIRD_PARTY_NOTICES.md` at the repository root.
- htmlapi-table.js + htmlapi-plots.js: JavaScript for the html API
  (see e.g. server.poseidon-adna.org)
- htmlapi.css: shared CSS for the html API pages
- favicon.svg: small favicon served at `/favicon.svg` (the classic
  `/favicon.ico` is redirected there)

## Licenses

- `LICENSES/LGPL-3.0.txt`: canonical text of the GNU LESSER GENERAL PUBLIC
  LICENSE, Version 3 (from https://www.gnu.org/licenses/lgpl-3.0.txt).
- `LICENSES/simple-datatables-NOTICE.txt`: verbatim upstream LICENSE file of
  simple-datatables (LGPL-3.0 text plus the MIT notice for the incorporated
  Vanilla-DataTables work by Karl Saunders).
