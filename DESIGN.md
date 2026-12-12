# Interface system

The source prose and collection records are authoritative. New functional text has at most five
words. No decorative copy.

## Typography

Instrument Sans is used for navigation, controls, data, and section labels. Newsreader is used for
display headings, essays, definitions, and artwork titles. Load real roman and italic variable faces
locally.

- --type-body: one responsive reading size and 1.62 line height, including every Context paragraph
  and About prose.
- --type-section: shared sans section heading.
- --type-label: shared interface label.
- --reading-width: 62 characters. Large editorial mastheads are separate from reading text. Italics
  identify definitions and artwork titles, not arbitrary paragraphs.

## Images

Preserve original pixels and collection borders. Natural aspect ratios in collection listings;
deliberate focal crops only in editorial features. Waterfall rows follow DOM order, so visual and
keyboard order match. Annotations use the original coordinates and words. Pointer, touch, and
keyboard selection connect the note to its image region. Frame selections update instantly, without
shadow animations or changing the caption layout. Image insets never alter the annotation coordinate
system. Related-work counts scale with their heading rather than using metadata-sized text.

## Controls

Long lists use searchable checkbox selectors, with removable selections and a clear action. Choices
within a field use OR; different fields narrow the result together. Swatches and map modifiers
expose explicit Match all / Match any modes. Never require modifier keys. Exports use current
filters and units, with descriptive dated filenames. Chart PNGs include the current metric, series
and filter context.

## Navigation

Home appears explicitly in primary navigation. Project routes and downloads are local. Museum,
archive, publication, and license links retain their external destinations.

## Design feels

The header's **Feel** control stays visible on phones. Each choice previews the layout and names the
browsing style. Selection is saved locally and can be shared with `?feel=editorial`,
`?feel=gallery`, `?feel=immersive`, or `?feel=studio`. Changing a feel uses shallow history to
preserve the mounted app and its filters. A small bootstrap sets the choice before first paint.
Existing `folio` preferences and URLs resolve to Studio. The switcher updates legacy URLs while
preserving other query parameters and fragments. Unknown values fall back to the saved choice, then
Editorial.

**Feel → Color mode** applies to all four layouts. Following Google’s
[Modern Web Guidance](https://github.com/GoogleChrome/modern-web-guidance/blob/main/skills/modern-web-guidance/guides/ui-components/dark-mode-toggle.md),
the page follows the device until a reader selects Light or Dark. The head script applies that
choice before first paint. Selecting System removes `textiles-color-scheme` from local storage. Tabs
share the setting. Color changes leave the URL, selected sample, filters and Atlas pane widths
alone. Keep text over Immersive photographs on the dark palette in either mode.

| Feel      | Opening                                                                                        | Atlas and collections                                                                                      |
| --------- | ---------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------- |
| Editorial | Five expanding samples on warm paper, Newsreader titles and madder accents                     | A 54% image pane, horizontal thumbnails and a two-column glossary                                          |
| Gallery   | Complete plates with numbered labels and a compact sans masthead                               | A 43% image pane with a contact sheet, three glossary columns and compact image results                    |
| Immersive | One full-width textile, a dark gradient behind the title and direct selectors along the bottom | A 62% image pane with controls over the image, large image results and a single glossary column on desktop |
| Studio    | Named swatches and record counts beside an intact textile with an optional detail crop         | A 40% image pane, vertical image list with titles and dates, compact glossary rows on wide screens         |

Semantic typography and surface tokens live in `src/lib/design/feels.css`; the registry is in
`src/lib/design/feels.ts`. Shared components consume those tokens. Structural recipes are
centralized in the same CSS file rather than duplicated page templates. The original image-viewer
palette, annotation contrast, map geography colors, and portable PNG output are deliberately
independent of the page palette. Source images are not processed or made transparent.

Start new feels with visually inspected museum or gallery references and record which interface
principles are being adapted. To add a feel, add a registry entry and a matching token/recipe block,
then include its identifier in the pre-paint allowlist in `src/app.html`. Keep a single source of
content and data. Check the homepage, glossary, a textile essay, About, and each research app at
desktop and phone widths.

## Museum research

Reviewed September 24 and 26, 2026. These are references for interface principles, not copied
designs or assets.

- [Whitney collection](https://whitney.org/collection/works): visually inspected its bold sans
  hierarchy, fine rules, prominent search, natural-proportion image rows, and labelled filters.
  Gallery uses those principles to make a dense archive easy to scan.
- [Rijksmuseum collection](https://www.rijksmuseum.nl/en/collection): visually inspected the
  full-viewport artwork opening, large title, explicit Home link, and search/filter controls at the
  image edge. Immersive adapts that artwork-first scale to this project's own material.
- [MoMA collection](https://www.moma.org/collection/): reviewed its publicly indexed collection
  structure, artist/work search, on-view filter, dates, and routes into artwork types. Its browser
  security screen prevented direct visual inspection, so no typography claims rely on it.

- [The Met collection](https://www.metmuseum.org/art/collection) and
  [National Gallery](https://www.nationalgallery.org.uk/paintings/collection-overview) informed
  readable sans-serif controls, search and clear alignment.
- A [2014 V&A search screen](https://www.grasart.com/uploads/1/1/7/6/11763273/673848_orig.png)
  reproduced by
  [Constantine Gras](https://www.grasart.com/blog/marie-henderson-victorian-actress-of-melodrama)
  shows category counts beside a visual catalogue. Studio pairs each textile name with its trade
  record count, leaving the image and its own date visible for study. We reviewed this screen on
  December 12, 2026.

These references define interface principles. Museum copy, logos, fonts, and artwork are not
imported. Search remains labelled and keyboard-operable in every feel; artwork notes and exports
retain the original record content.

## Studio implementation

We used [GoogleChrome/modern-web-guidance](https://github.com/GoogleChrome/modern-web-guidance) for
the Studio layout and controls. The
[responsive design guide](https://github.com/GoogleChrome/modern-web-guidance/blob/main/skills/modern-web-guidance/guides/css/responsive-design.md)
informed the container breakpoints. Below 46rem of available space, a native select takes the place
of the radio group. At 66rem the caption moves into a third column. Both controls share the same
index as the chart and viewer.

Following the
[color guide](https://github.com/GoogleChrome/modern-web-guidance/blob/main/skills/modern-web-guidance/guides/visual-design/color.md),
Studio uses separate light and dark palettes, system colors in forced-colors mode and native checked
states. Check foregrounds against their own surfaces in both modes, including accent buttons and
focus outlines. The
[image priority guide](https://github.com/GoogleChrome/modern-web-guidance/blob/main/skills/modern-web-guidance/guides/performance/optimize-image-priority.md)
informed the homepage loading order. The server supplies image dimensions, the active sample
receives high priority and the closed inspector defers its image.

## Scholarly references

Original bracketed reference numbers link to stable note anchors. Each note returns to the exact
reference selected, including references in Related textiles. Native links work without JavaScript;
with JavaScript, focus follows the jump for keyboard and screen-reader users. Colors and target
highlights use the active feel’s tokens. The source prose and numbering remain unchanged.

The footer cites the project’s published address and links to the local homepage. Its local CC badge
and license name link to the license; the surrounding sentence is plain text.

## Interaction research

Reviewed December 12, 2026. These are design hypotheses drawn from published guidance. The project
has not run a participant study of these changes.

- [Harvard Library’s Mirador guide](https://ask.library.harvard.edu/faq/392399) describes several
  ways to view a collection and compare objects. The
  [Library of Congress](https://blogs.loc.gov/picturethis/2021/06/the-greatness-of-the-grid-displaying-search-results-en-masse/)
  explains when a grid helps with visual recognition and when a list helps with dates or missing
  images. Gallery prioritizes scanning, Immersive isolates the object, and Studio pairs names with
  counts and source details. The textile index still includes entries without images.
- The [V&A guide](https://www.vam.ac.uk/info/explore-the-collections) describes two places to remove
  a filter.
  [Baymard’s applied filter research](https://baymard.com/research-articles/how-to-design-applied-filters)
  found that an overview helped shoppers confirm and revise selections. We adapted that pattern to
  show the full set of constraints in the Atlas workspace and filter drawer, including when a change
  of textile leaves zero results.
- [W3C guidance on dragging](https://www.w3.org/WAI/WCAG22/Understanding/dragging-movements.html)
  informed the date and width selectors. Users can also choose a year and follow the link on the
  small homepage chart. The
  [W3C dialog pattern](https://www.w3.org/WAI/ARIA/apg/patterns/dialog-modal/) informed keyboard
  focus and dismissal. A detail view provides a return path to the selected search result or the
  control in the comparison table that opened it.

## Sample book

The same five objects and controls stay mounted when the Feel changes. The name in the caption opens
the essay. Select the active plate or artwork title to see the full original, its date, and its
credit. Changing textiles updates the trade chart, the essay and all Atlas destinations. Back
restores the sample and the year chosen in the small-screen selector.

## Atlas interactions

Atlas is a full-width textile, image and route workspace. A large textile heading and live record
count sit above an image and route view. Drag the divider or select an image width. An explicit
width persists across Feel changes. Auto follows the selected layout. The map's corner control
expands it and restores the shared view. At phone widths the surfaces stack. Clicking an image opens
its complete source, provenance and annotations. Arrow keys follow the thumbnail rows and columns.

The route field uses the shared inverse palette, with selectable paths, linked route rows and
endpoint labels. Zoom and pan change the map viewport only. Reset appears only after a viewport
change. Schematic routes remain identified.

The same space can show a grid of routes by year. Each cell counts source rows, including routes
without coordinates. Empty cells stay visible. A square-root scale makes small counts visible, with
exact values on focus or hover. The route names and years stay in view while scrolling. Keep the
grid in a single tab stop with arrow navigation. A textile without images gives the full width to
routes. The index shows counts for every group, even when no image is available.

The timeline shows the entire date span at every width. Brush its bars, move the handles or select
From and To. Arrow keys, Home and End navigate the bars in a single tab stop. The count opens
matching records. Zero results lead back to filters. Undated records retain a separate selection.

Record fields are visible in a side drawer. Researchers save up to three exact selections into an
image tray and open an aligned comparison workspace. Images, record counts and synchronized year
highlights share the same column; each year also has a full-size inspection selector. Keep selection
criteria visible, retain filters between textiles and companies, and make source rows reachable from
comparisons. Avoid editorial questions, preset findings and automatic interpretations.

The
[V&A's collection filtering guide](https://developers.vam.ac.uk/guide/v2/filter/introduction.html)
distinguishes precise field filters from general text search and explains the effect of catalogue
coverage. Atlas uses exact recorded values for facets, preserves missing values and keeps search
available for inspection.
[Yale's LUX overview](https://news.yale.edu/2023/06/01/17-million-reasons-love-lux-yales-new-collections-search-tool)
provides a reference for connecting collections within one research environment. These references
inform the interaction choices; Atlas continues to use only its own documented data connections.

Keep quantities and prices separated by their recorded units. Comparison images retain their own
dates and credits; record filters do not imply that an image depicts the filtered cargo. New visible
copy remains functional and no longer than five words.

The full-corpus scope lives in the textile index and Atlas toolbar. Measures and an attribute
distribution continue below the timeline, using the same selection rather than opening another
application. Every measure exposes its included and missing rows. The record ledger keeps a selected
record beside sortable columns; on phones the detail follows the table and receives focus when a row
is selected. Numeric sorts keep units distinct.

Browse opens the searchable image index. Inspection retains the current search and page. Returning
to results focuses the current thumbnail, including after stepping across a page boundary.
Comparison previews keep the active Atlas selection intact. The comparison table stays mounted while
inspecting a source row or image so its units, measure and scroll position survive the trip.
Inspection preserves original uncertainty notes and separates visual attributes from catalogue
origins and trade-record descriptions. All-textile images can open their documented textile group.
