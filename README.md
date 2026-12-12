# Dutch Textile Trade

A modern, local-first remake of the Dutch Textile Trade research website. The new SvelteKit front
end brings the project narrative, textile glossary, image archive, downloadable data, and redesigned
research applications into one responsive site. The original R Shiny applications remain in the
repository for reference.

## Run locally

Install Node.js 26.5.1 or later and Bun 1.3.14 or later, then run:

```sh
bun install
bun run dev
```

Open the local URL printed by Vite. The development server binds only to `127.0.0.1`.

If an editor or local preview proxy replaces that URL with its own hostname, Vite may return
`403 Blocked request`. Allow only that exact hostname for the current shell, then start the server
again:

```powershell
$env:__VITE_ADDITIONAL_SERVER_ALLOWED_HOSTS='the-hostname-from-the-403-message'
bun run dev
```

Direct `127.0.0.1`, `localhost`, and IP-address requests are allowed by default. Avoid allowing
every hostname, because doing so removes Vite's source code protection against DNS rebinding.

Useful commands:

```sh
bun run check       # TypeScript and Svelte diagnostics
bun run audit:copy  # Original content and five-word interface copy
bun run audit:atlas # Verify Atlas coverage, routes, and exports
bun run audit:atlas-selection # Verify filters, dates, and comparison measures
bun run audit:data  # Verify canonical data, calculations, and parser
bun run build       # Generate the static site in build/ and audit it
bun run audit:site  # Recheck links, metadata and the 25 MiB asset limit
bun run preview     # Preview the production build locally
```

No deployment or hosting configuration is included.

## What is included

- An editorial homepage and complete project overview
- A searchable glossary with fourteen textile entries
- A zoomable OpenFreeMap route map
- A two-cohort values and modifiers comparison lab
- A client-side explorer for all 31,897 original VOC and WIC app records
- A searchable, paginated archive of 315 textile images with full-size views and comparison tools
- Data, sources, contributors, contact, and methodology pages
- Preserved URLs for the original project features
- Fully prerendered output using SvelteKit's static adapter

The application source is in `src/`. It reads the existing research material directly from `data/`
and `pictures/`, so the legacy data is not duplicated. The social sharing image is in
`static/og.png`.

Published project copy was imported from [dutchtextiletrade.org](https://dutchtextiletrade.org/) and
retained under the project's stated CC BY-NC-SA 4.0 license. Original prose, captions, and research
data stay authoritative. Do not add decorative copy; new functional labels must contain no more than
five words. Run `bun run audit:copy` after changing interface text.

The main research applications are:

- `/map/` — route map, ranked journeys, filters, and export
- `/values/` — unit-aware cohort comparison
- `/swatches/` — visual search, details, and side-by-side comparison
- `/atlas/` — textile images, essays, mapped routes, records by year, and comparisons
- `/explore/` — the complete chart, route, and record workbench

The interactive map uses OpenFreeMap's Natural Earth raster tiles. If OpenFreeMap cannot be loaded,
the map presents a retry control instead of substituting a different map.

## Design experiments

Use **Feel** in the header at any screen size. Editorial expands one sample among five strips.
Gallery lays out all five complete plates. Immersive fills the opening with one textile. **Studio**
puts a named swatch index and trade counts beside the artwork. On narrow screens, choose the textile
from a dropdown. **Detail crop** toggles between a close-up and the full object. In Atlas, Studio
shows titles and dates alongside the thumbnails.

The choice persists locally and is shareable through the `feel` URL parameter. Try `/?feel=studio`
or `/atlas/?feel=studio`. Older Folio links and preferences open Studio. Switching keeps the current
sample and active filters. Back from an essay restores the glossary search and display mode.
[DESIGN.md](DESIGN.md) documents the research, layout choices and shared tokens.

Under **Feel → Color mode**, choose **Light** or **Dark** for any layout. **System** follows your
device and is the default. Your color choice carries across pages and tabs on this browser and stays
out of shared links.

Long filters support type-to-search and checkbox selection. Image listings retain natural aspect
ratios. Original annotation notes select their image regions. Research apps export filtered CSVs and
labelled PNGs; swatch comparisons export the selected original images with their metadata. Downloads
have descriptive dated filenames. Old project links and the primary sources workbook are local;
collection, archive, and publication links retain their external destinations.

## Homepage sample book

Use the sample controls or the arrow keys to select a textile. Its name opens the essay. Select the
active image or its title to see the original, date, credit, caption and collection links. The chart
counts trade records for that textile. Use arrow keys and Enter to open a year in Atlas. On small
screens, choose a year and use **View routes**. Back restores the sample and selected year.

The sample book uses the existing catalogue files listed in `src/routes/+page.server.ts`. The static
page contains the five object descriptions and yearly summaries. Trade rows stay in the research
applications.

## Atlas

`/atlas/` connects all 31,897 trade records, 315 archive images, and the glossary’s 131 images in
one textile-focused workspace. The textile index includes entries without images or trade records.
Image inspection retains original proportions, credits, captions, and annotation coordinates.
Company, route, and year selections narrow the same record set; source records can be pinned and
exported. Collection images remain associated with their documented textile, not with a specific
shipment or selected trade date.

Trade grouping uses the glossary’s explicit `dataTerms`. Image connections use exact normalized
names and documented glossary aliases; other names retain their own entries. The URL preserves
textile, image, company, date range, route, attributes, comparisons, and Feel. Pins are stored
locally when storage is available. The initial page carries only the first textile’s records. Other
textiles use individually prerendered JSON files, cached after selection. **All textiles** loads the
full collection in parallel parts of up to 8,000 records and checks the combined IDs before updating
the Atlas. The build checks each output file against the Cloudflare Pages limit of 25 MiB.

The local basemap is Natural Earth’s public-domain
[110m land data](https://github.com/nvkelso/natural-earth-vector/blob/master/geojson/ne_110m_land.geojson),
retrieved September 27, 2026. Routes are schematic connections between the existing representative
regional coordinates. Unmapped routes remain in the route list and record totals.

Run `bun run audit:atlas` to verify complete coverage, declared connections, local image assets,
route counts, missing values, and CSV round trips.

Atlas opens directly onto the selected textile, its collection images, and routes. Researchers build
selections using company, route, an inclusive date range and exact recorded attributes. Multiple
values within one field are combined with OR; different fields are combined with AND. Missing
attributes remain selectable. Changing textiles or companies preserves the active filters.

Use **From** and **To** for a precise date range, or drag across the timeline. Use the arrow keys to
move between years and Enter to select one. The count opens matching source rows. When there are no
matches, use the filters to review or remove individual conditions. Both the drawer and workspace
show the active selections. **Clear all** also clears the company, route and year.

**Save selection** retains the current scope and image. **Compare** opens up to three selections
with aligned images, criteria, record counts, sources, routes and timelines. Researchers can choose
records, quantity totals or median unit prices. Quantity and price summaries always use one explicit
recorded unit; zero, missing values and other/unknown units are counted separately. Piece sizes can
vary even when the unit name matches. Shared timeline scales compare source-row counts, not inferred
trade volume. Every selection opens its source rows and exports the full selected records as CSV.

Drag the divider or select a width beside the image caption. Auto uses the current Feel’s default.
The map expands from its corner control. Click an image for its complete source and annotations. Use
the arrow keys to move through the thumbnails. On phones the panes stack.

**Find textile** searches names, aliases, artwork titles, and credits. Narrow the index to entries
with images, records, or essays. Sort by name or by the number of images or records. Counts in the
index describe the entire collection. The main record count reflects the current filters.

**By year** shows a row for each route and a column for each year. Company and attribute filters set
the counts. The grid keeps all years and routes visible for context and highlights the current
selection. Dark cells have fewer records. Hover or focus for the exact count. Arrow keys move
between cells and route names. Select a cell to set the route and year together, then use **Selected
records** to inspect the source rows. Selecting that cell again clears both filters. The URL retains
this view with `view=years`.

**All textiles** opens the complete corpus from the textile index or Atlas toolbar. Its records load
only when requested; the 280 canonical textile groups remain disjoint. The same filters, routes,
timeline, saved selections and CSV exports work across the full corpus.

A measures surface shows quantity, recorded value and median unit price for the selection. Quantity
and price share an explicit unit. Included, missing and other-unit counts open the exact
contributing or excluded rows. The adjacent attribute distribution uses the same exact-value facets
as the drawer; selecting a bar updates the shared scope, while its own field remains available for
OR selection.

The record ledger supports search, stable sorting and pagination. Quantity and price sort within
units, with missing values last in either direction. Record details retain all 30 source columns,
including both years, region codes, suppliers, means of exchange, categories and original modifier
wording. Timeline years continue to use origin year, falling back to destination year. Source
records opens the complete corpus with that exact source reference. The source register remains a
separate download: its identifiers do not match the trade-row references, so no inferred join is
made.

The image index searches all 446 images, including the visual attributes and catalogue metadata of
315 archive items. Original uncertainty notes, catalogue geography and origins, alternate titles,
identifiers and source links remain visible in the inspector. Visual attributes are distinct from
trade-record modifiers. **Back to results** or Escape returns to the current thumbnail in the same
search. **Back to comparison** restores the saved selections, measure and units. Previewing a
comparison image leaves the working filters in place.

Comparison selections persist locally and in the URL. They can be reopened for further exploration.
Original per-record pins and image annotations remain available. No preset questions, selected
findings, or fixed research cohorts are included.

Run `bun run audit:atlas-selection` to verify exact filters, matching rules, inclusive dates, saved
selections and unit-separated measures against the canonical data and boundary fixtures.

## Updating the website data

The trade applications read `data/week4.rds`, the same processed data frame used by the original
Shiny applications in `maps/` and `values/`. The three copies currently match byte for byte and
contain 31,897 records. `src/lib/server/rds.ts` reads their uncompressed XDR version 2 format at
build time and rejects unsupported or damaged files. No R runtime is needed to run or build the
site.

Values and unit prices come directly from the original `data/clean.R` calculations, including the
Indian-to-Dutch guilder conversion. For the 25 records already converted from half pieces to pieces,
the interface uses the calculated quantity unit and retains `originalUnit` in exports.

The map uses representative centers derived from the original `data/geoJSON/` region geometries;
these are regional positions, not port coordinates. Six records for Mauritius have no source
geometry and remain available in the data explorer without invented map positions.

`/data/trade-records.csv` provides all 30 original app columns and all 31,897 records. The original
Excel workbook remains downloadable. The older `pictures/datasets/WIC_VOC_Cleaned.csv` is retained
for legacy reference; its incomplete extract and malformed monetary values are not used by the port.

`static/SRC_Primary.xlsx` is the original primary-source lookup workbook linked from the Sources
page, downloaded unchanged from the
[published workbook](https://dutchtextiletrade.org/wp-content/uploads/2023/03/SRC_Primary.xlsx). It
resolves the archival `src_#####` references and is separate from the trade dataset. The local copy
is 17,814 bytes; SHA-256: `94b6cfeb39ec472a344adceffc534933741d2fce9f11cd4d35f1ec18142a6429`.

The swatch archive is generated from:

- `pictures/datasets/material_gallery.csv`
- `static/gallery/thumbs/` for the paginated result grid
- `static/gallery/full/` for full-size record and comparison views

Those 315 records and source images were imported from
[drewd1231/Textile_Image_Gallery](https://github.com/drewd1231/Textile_Image_Gallery) at commit
`b1b1b62ee3340c200d0890a4fc0e578ce0f70bb1`. Annotated glossary images, captions, and collection
credits are stored under `static/textile-media/` and indexed by
`src/lib/data/original-textile-media.json`; they were recovered from the corresponding published
entries on dutchtextiletrade.org.

After changing source data, run `bun run audit:data`, `bun run check`, and `bun run build`. The data
audit checks source parity, record counts, original calculations, units, geography, CSV round trips,
and parser failures. Update its explicit source expectations when intentionally updating the
research dataset. Keep all three RDS copies synchronized in the uncompressed XDR version 2 format.
SvelteKit will regenerate the static pages, canonical CSV, and bundled archive data.

## License

This work is licensed under a Creative Commons Attribution-NonCommercial-ShareAlike 4.0
International License. Collection images and third-party map data retain the rights and attribution
requirements identified in the interface.

The local [CC BY-NC-SA badge](static/marks/cc-by-nc-sa.svg) is the unmodified SVG from
[Creative Commons’ official downloads](https://mirrors.creativecommons.org/presskit/buttons/88x31/svg/by-nc-sa.svg).

The historical [VOC monogram](https://commons.wikimedia.org/wiki/File:VOC.svg) is public domain. The
[WIC monogram](https://commons.wikimedia.org/wiki/File:Monogram_WIC.svg) is attributed to an unknown
author and shared under CC BY-SA 4.0; the site uses local copies sourced from Wikimedia Commons.

## Legacy Shiny applications

`maps`, `pictures`, and `values` are the original standalone Shiny apps.

- [Maps App](https://dutchtextiletradeapps.shinyapps.io/maps/)
- [Values App](https://dutchtextiletradeapps.shinyapps.io/values/)

To run one, open its `server.R` or `ui.R` in RStudio and select **Run App**.

After updating the Excel spreadsheet under `data`:

1. Source `clean.R`.
2. Replace `week4.rds` and `unitvec.rds` in the relevant app folders.
3. Redeploy and verify the Shiny apps.

## Code of Conduct

Refer to the [Middlebury Handbook](https://www.middlebury.edu/handbook/).
