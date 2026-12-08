# Pages site

Served at <https://ocha-dap.github.io/ds-aa-eth-drought/> by `.github/workflows/deploy-pages.yml`,
which publishes this directory as-is on every push to `main` that touches `pages/`.

- `index.html` — landing page, one card per product (hand-edited). Styling copied from
  `OCHA-DAP/ds-seas5-skill/pages/assets/` (HDX v2 tokens + particle hero).
- `jjas-2026/` — June–September 2026 season check. A self-contained HTML page with its data
  inlined.
- `ond-2026/` — October–December 2026 season check, same format.
- `mam-2026/` — March–May 2026 season check: the return-period maps only, same format.

All three pages are built by the scripts in `exploration/season_checks_2026/`.

## Adding a page

Create `pages/<name>/index.html`, keep the "← Ethiopia drought AA" link as the first element
inside `<body>`, and add a card to `index.html`. Keep pages light: generated images or large
data files belong on blob, not in git.
