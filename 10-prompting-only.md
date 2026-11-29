# Prompt: Typographic map of Cologne

Create a typographic map of Cologne made exclusively of the letters of the names
of its 86 city districts (Stadtteile). No lines, fills, frames, legend or other
background elements in the map. Outlines must emerge solely from where letters
are placed. The only additions are a title, a source caption and a credit line
with a fine rule above it (specified below).

## Data

- District boundaries: GeoJSON from the GitHub repo phytax/data, file
  `data/geo-base/stadtteile/stadtteile.geojson`
  (via `git clone --depth 1 https://github.com/phytax/data.git`).
  Fields: `STT_NAME` (name), `STT_NR` (three digits; first digit = borough /
  Stadtbezirk 1–9).
- Reproject to EPSG:25832 (UTM 32N); use Python (shapely, pyproj) and render with
  pycairo. All sizes below are in map metres unless stated as px.

## Fonts

- **Instrument Sans** – Regular for fill text, caption, credit line and the light
  part of the title; Bold for highlighted names and the bold part of the title.
  Static TTFs from <https://github.com/Instrument/instrument-sans>
  (`fonts/ttf/InstrumentSans-Regular.ttf` and `InstrumentSans-Bold.ttf`).
- **Font Awesome 6 Brands** for the icons in the credit line:
  `webfonts/fa-brands-400.ttf` from <https://github.com/FortAwesome/Font-Awesome>
  (branch `6.x`).
- Install all fonts via fontconfig (`~/.fonts` + `fc-cache -f`) and verify that
  cairo picks them up.

## Canvas and layout

- Scale 1 px = 6 m, 400 m margin around the city's bounding box; place this map
  block centred on an exact 4:5 canvas of **4600 × 5750 px**.
- Buffer every district polygon inwards by 28 m so that narrow empty gaps form
  the borders.

## Fill text (size per district)

- t = (ln(√area) − ln 800) / (ln 3800 − ln 800), clamped to [0, 1].
- Font size FS = 158 + 82·t (i.e. 158–240 m), line pitch 1.08·FS.
- Baselines on a grid starting at the city's southernmost point
  (y = miny + k·pitch).
- For each line, find the horizontal intervals where the buffered polygon covers
  the full line height: intersect the polygon with horizontal lines at
  baseline − 0.18·FS, baseline, baseline + 0.37·FS and baseline + 0.74·FS, and
  intersect the resulting interval sets.
- Fill the intervals with "Name Name Name …" (single space separator). Offset the
  start per line (phase = (k·0.381966 mod 1)·width of "Name ") so names don't
  stack in columns.
- Only draw characters that lie completely inside the interval; then drop word
  fragments shorter than 3 letters unless they are a complete word of the name
  (e.g. "Eil").
- Colour: borough colour lightened to 60 % strength towards white.

## Highlighted name (once per district, as large as possible)

- Starting size LFS = FS · (1.6 + 2.6·t). Place the full name in Bold so that,
  including 0.3·FS padding left and right, it fits a band from
  baseline − 0.2·LFS to baseline + 0.76·LFS (test at 6 heights). The baseline
  sits on the line grid. Choose the position closest to the district's
  `representative_point`.
- If it doesn't fit, shrink LFS step by step by a factor of 0.94 as long as
  LFS/FS > 1.15.
- In fill lines that overlap the range baseline − 0.3·LFS to
  baseline + 0.85·LFS, leave out the name's horizontal extent plus 0.45·FS on
  each side.
- If no large name fits: set the name in Bold at fill size inside the best
  fitting fill line, centred, with fill text on both sides. If even that fails,
  shrink FS for this district by 0.93 per step (minimum 80 m) until it fits.
- Colour: full borough colour.

## Borough colours (first digit of `STT_NR`)

| # | Borough | Colour |
|---|---|---|
| 1 | Innenstadt | `#b2182b` |
| 2 | Rodenkirchen | `#2c7a3f` |
| 3 | Lindenthal | `#1f5fa8` |
| 4 | Ehrenfeld | `#d06a12` |
| 5 | Nippes | `#7b3fa0` |
| 6 | Chorweiler | `#0f8a8a` |
| 7 | Porz | `#8a6d12` |
| 8 | Kalk | `#c2337a` |
| 9 | Mülheim | `#3d4a5c` |

## Title (px, 120 px page margin)

- Top right, right-aligned to width − 120 px, baseline at y = 382 px, size 300 px.
- "Köln" in Instrument Sans Bold, `#262626`, immediately followed by
  " / Cologne" in Regular, `#262626` lightened to 55 % strength.

## Caption (px)

- Bottom left at x = 120 px, size 75 px, line height 102 px, colour `#262626`
  lightened to 70 % strength.
- Word-wrap automatically to a maximum width of 1560 px; last baseline at
  height − 350 px (120 px above the rule).
- Two paragraphs:
  - "The 86 districts of Cologne, set in their own names. Colours by borough."
  - "Data: district boundaries, City of Cologne – Office for Urban Development and
    Statistics, Open Data Cologne (Data licence Germany – Zero – 2.0), obtained
    via github.com/phytax/data"

## Footer (px)

- Fine horizontal rule: 2 px, `#262626` lightened to 35 % strength, at
  y = height − 230 px, from x = 120 px to width − 120 px.
- Centred credit line below it, baseline at height − 120 px, size 70 px,
  `#262626` lightened to 70 % strength, three items:
  1. "Visualization: Ansgar Wolsing"
  2. Bluesky icon (Font Awesome U+E671) + "ansgarw.bsky.social"
  3. LinkedIn icon (Font Awesome U+F08C) + "ansgar-wolsing"
- Icons at the same size as the text; gap icon → text 0.35 em, gap between items
  1.6 em.

## Output

- PNG with white background, plus SVG and PDF with transparent background
  (cairo, text as glyph outlines), all 4600 × 5750 px.
- Do not depict the Rhine separately (boundaries run to the middle of the river).
- Before delivering, check a downscaled preview: each of the 86 names must appear
  at least once complete and in bold, and title, caption and credit line must not
  overlap any map text.
