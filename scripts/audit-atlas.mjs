import assert from "node:assert/strict";
import { existsSync, readFileSync } from "node:fs";
import { parse } from "csv-parse/sync";
import { createServer } from "vite";
import { getTradeRecords } from "../src/lib/server/trade.ts";
import { readRDataFrame } from "../src/lib/server/rds.ts";
import { designFeels, resolveFeel } from "../src/lib/design/feels.ts";
import {
    buildAtlas,
    atlasOverview,
    searchAtlasImages,
    atlasRoutes,
    atlasYears,
    atlasYearCounts,
    atlasRouteYears,
    recordsCsv,
    normalize,
} from "../src/lib/utils/atlas.ts";

const server = await createServer({
    server: { middlewareMode: true, hmr: false },
    appType: "custom",
});

async function auditViews(home, entries, overview, heatmap) {
    assert.deepEqual(
        designFeels.map(({ id }) => id),
        ["editorial", "gallery", "immersive", "studio"],
    );
    for (const { id } of designFeels) assert.equal(resolveFeel(id), id);
    assert.equal(resolveFeel("folio"), "studio");
    assert.equal(resolveFeel("invalid"), undefined);
    // Render with the same Svelte instance that compiled the components.
    const { render } = await server.ssrLoadModule("svelte/server");
    const { default: Book } = await server.ssrLoadModule("/src/routes/SampleBook.svelte");
    const { default: Index } = await server.ssrLoadModule("/src/lib/components/AtlasIndex.svelte");
    const { default: Stage } = await server.ssrLoadModule("/src/lib/components/AtlasStage.svelte");
    const { routeYearTarget } = await server.ssrLoadModule(
        "/src/lib/components/AtlasRouteYears.svelte",
    );
    // The row header is a focusable cell before the first year.
    const rows = ["A", "B"].map((name) => ({
        cells: ["route", "1700", "1701"].map((column) => ({
            querySelector: (selector) => (selector === "button" ? name + " " + column : null),
        })),
    }));
    const table = { tBodies: [{ rows }] };
    const move = (row, column, key, ctrlKey = false) =>
        routeYearTarget(table, row, column, { key, ctrlKey });
    assert.equal(move(0, 0, "ArrowLeft"), "A route");
    assert.equal(move(0, -1, "ArrowRight"), "A 1700");
    assert.equal(move(0, 1, "ArrowDown"), "B 1701");
    assert.equal(move(0, 1, "ArrowUp"), "A 1701");
    assert.equal(move(1, 1, "Home"), "B route");
    assert.equal(move(1, 1, "Home", true), "A route");
    assert.equal(move(0, -1, "End", true), "B 1701");
    assert.equal(move(0, 0, "Tab"), undefined);
    const { default: Images, imagesPerPage } = await server.ssrLoadModule(
        "/src/lib/components/AtlasImages.svelte",
    );
    const { default: Timeline } = await server.ssrLoadModule(
        "/src/lib/components/AtlasTimeline.svelte",
    );
    const { default: Facets } = await server.ssrLoadModule(
        "/src/lib/components/AtlasFacets.svelte",
    );
    for (const [index, sample] of home.samples.entries()) {
        const { body } = render(Book, { props: { samples: home.samples, index } });
        const cover = body.split("<dialog")[0];
        // Both index layouts use the same selection as the hero and its Atlas link.
        const radios = cover.match(/<input\b[^>]*type="radio"[^>]*>/g);
        assert.equal(radios.length, home.samples.length);
        assert.deepEqual(
            radios.filter((input) => input.includes("checked")),
            [radios[index]],
        );
        const options = cover.match(/<option\b[^>]*>/g);
        assert.equal(options.length, home.samples.length);
        assert.deepEqual(
            options.filter((option) => option.includes("selected")),
            [options[index]],
        );
        const priority = cover.match(/<img\b[^>]*fetchpriority="high"[^>]*>/g);
        assert.equal(priority.length, 1);
        assert.ok(priority[0].includes(`src="${sample.image.image}"`));
        assert.ok(!priority[0].includes('loading="lazy"'));
        for (const tag of body.match(/<img\b[^>]*>/g)) {
            assert.match(tag, /\bwidth="[1-9]\d*"/);
            assert.match(tag, /\bheight="[1-9]\d*"/);
        }
        assert.ok(cover.includes(`href="/textiles/${sample.id}/"`));
        assert.equal(cover.match(/aria-pressed="true"/g).length, 2);
        assert.equal(cover.match(/aria-pressed=/g).length, home.samples.length * 2);
        assert.ok(cover.includes(`aria-label="Inspect ${sample.name}"`));
        assert.ok(
            body.includes(`href="/atlas/?textile=${sample.id}&amp;image=${sample.image.id}"`),
        );
    }

    const noop = () => {};
    const results = (search, options = {}) =>
        render(Index, {
            props: { overview, entries, active: overview.id, search, onselect: noop, ...options },
        }).body;
    assert.equal(results("").match(/aria-pressed="/g).length, entries.length + 1);
    assert.match(results("kalamkari rijksmuseum"), /Chintz \/ Kalamkari/);
    assert.match(results("no-such-collection-1234"), /No matches/);

    const illustrated = entries.filter((item) => item.images.length);
    const sorted = results("", { availability: "images", order: "images" });
    assert.equal(sorted.match(/aria-pressed="/g).length, illustrated.length + 1);
    const counts = [
        ...sorted.matchAll(/<span class="sr-only[^"]*">Images\s*<\/span>([\d,]+)/g),
    ].map(([, count]) => Number(count.replaceAll(",", "")));
    assert.deepEqual(
        counts,
        illustrated.map((item) => item.images.length).sort((a, b) => b - a),
    );

    // The result that opens the inspector also provides its return focus target on later pages.
    const imageResults = (search, page, selected) =>
        render(Images, { props: { images: overview.images, search, page, selected, onopen: noop } })
            .body;
    const search = "textile";
    const matches = searchAtlasImages(overview.images, search);
    assert.ok(matches.length > imagesPerPage);
    for (const index of [0, imagesPerPage - 1, imagesPerPage, matches.length - 1]) {
        const page = Math.floor(index / imagesPerPage);
        const body = imageResults(search, page, matches[index].id);
        const selected = body.match(/<button[^>]*aria-current="true"[^>]*>[\s\S]*?<\/button>/g);
        assert.equal(selected?.length, 1);
        assert.ok(selected[0].includes(`src="${matches[index].thumbnail}"`));
        assert.ok(body.includes(`value="${search}"`));
    }
    assert.match(imageResults("no-such-image-1234", 0, ""), /Clear search/);

    const years = home.samples[0].years.map(({ year, count }) => ({ value: String(year), count }));
    const timeline = render(Timeline, {
        props: {
            years,
            value: "1703-1707",
            anchor: 1703,
            recordCount: 128,
            onrecords: noop,
            onfilters: noop,
            onselect: noop,
            onrange: noop,
            onclear: noop,
        },
    }).body;
    assert.match(timeline, /128 records/);
    assert.equal(timeline.match(/data-year="/g).length, years.length);
    assert.equal(timeline.match(/tabindex="0"/g).length, 1);
    assert.equal(timeline.match(/aria-pressed="true"/g).length, 5);
    for (const [label, value] of [
        ["From year", 1703],
        ["To year", 1707],
    ]) {
        const select = timeline.split(`aria-label="${label}"`)[1].split("</select>")[0];
        assert.equal(select.match(/<option/g).length, years.length);
        assert.match(select, new RegExp(`<option[^>]*selected[^>]*>${value}</option>`));
    }
    const empty = render(Facets, {
        props: { records: [], filters: { color: ["indigo"] }, ondone: noop },
    }).body;
    assert.match(empty, /indigo/);
    assert.match(empty, /Clear field/);
    assert.match(empty, /Show results/);

    for (const entry of [
        overview,
        entries.find((item) => !item.images.length && item.recordIds.length),
    ]) {
        const ids = new Set(entry.recordIds);
        const matrix =
            entry === overview
                ? heatmap
                : atlasRouteYears(
                      getTradeRecords().filter((row) => ids.has(row.id)),
                      heatmap.dates,
                  );
        const props = {
            entry,
            matrix,
            year: String(matrix.dates[1]),
            routes: matrix.rows,
            selected: matrix.rows[0].id,
            onroute: noop,
            oncell: noop,
            onrecords: noop,
            onview: noop,
            onimage: noop,
            onbrowse: noop,
        };
        const { body } = render(Stage, { props });
        assert.equal(body.includes("No collection image"), !entry.images.length);
        assert.match(body, /Selected records/);
        assert.equal(body.includes('aria-label="Image width"'), !!entry.images.length);
        assert.equal(body.includes('aria-label="Browse images"'), !!entry.images.length);
        const grid = body.match(/<table\b[\s\S]+?<\/table>/)[0];
        assert.equal(grid.match(/<td\b/g).length, matrix.rows.length * matrix.dates.length);
        assert.equal(grid.match(/tabindex="0"/g).length, 1);
    }
}

try {
    const { archiveItems } = await server.ssrLoadModule("/src/lib/data/archive.ts");
    const { textiles } = await server.ssrLoadModule("/src/lib/data/textiles.ts");
    const { originalTextileMedia } = await server.ssrLoadModule(
        "/src/lib/data/original-textile-media.ts",
    );
    const records = getTradeRecords();
    const entries = buildAtlas(records, archiveItems, textiles, originalTextileMedia);
    const { load: loadAtlas } = await server.ssrLoadModule("/src/routes/atlas/+page.server.ts");
    const recordRoute = await server.ssrLoadModule(
        "/src/routes/atlas/records/[id].json/+server.ts",
    );
    const { allRecordParts } = loadAtlas();
    const files = new Set(recordRoute.entries().map(({ id }) => id));
    assert.ok(!files.has("all"));
    assert.ok(allRecordParts.length > 1);
    assert.equal(files.size, entries.length + allRecordParts.length);
    for (const entry of entries) assert.ok(files.has(entry.id));
    let offset = 0;
    for (const id of allRecordParts) {
        assert.ok(files.has(id));
        const response = await recordRoute.GET({ params: { id } });
        const part = await response.json();
        assert.ok(part.length > 0);
        for (const record of part) assert.deepEqual(record, records[offset++]);
    }
    assert.equal(offset, records.length);
    const years = atlasYears(records);
    assert.equal(years[0], 1699);
    assert.equal(years.at(-1), 1724);
    const { load } = await server.ssrLoadModule("/src/routes/+page.server.ts");
    const home = load();
    assert.equal(home.glossary.length, textiles.length);
    assert.equal(home.records, records.length);
    assert.equal(home.textiles, entries.length);
    assert.equal(new Set(home.samples.map((sample) => sample.id)).size, 5);
    for (const sample of home.samples) {
        const entry = entries.find((candidate) => candidate.id === sample.id);
        assert.ok(entry.glossary);
        assert.deepEqual(
            sample.image,
            entry.images.find((image) => image.id === sample.image.id),
        );
        const ids = new Set(entry.recordIds);
        const rows = records.filter((record) => ids.has(record.id));
        assert.equal(sample.records, rows.length);
        assert.equal(sample.routes, atlasRoutes(rows).length);
        assert.deepEqual(
            sample.years,
            years.map((year) => ({
                year,
                count: rows.filter((record) => record.year === year).length,
            })),
        );
    }
    assert.equal(records.length, 31897);
    assert.equal(new Set(entries.map((entry) => entry.id)).size, entries.length);
    assert.equal(archiveItems.length, 315);
    const recordIds = entries.flatMap((entry) => entry.recordIds);
    assert.equal(recordIds.length, records.length);
    assert.equal(new Set(recordIds).size, records.length);
    const images = entries.flatMap((entry) => entry.images);
    const archiveIds = images.flatMap((image) => (image.archiveId ? [image.archiveId] : []));
    assert.equal(archiveIds.length, archiveItems.length);
    assert.equal(new Set(archiveIds).size, archiveItems.length);
    assert.equal(entries.filter((entry) => entry.glossary).length, textiles.length);
    for (const textile of textiles) {
        const entry = entries.find((entry) => entry.id === textile.slug);
        const names = new Set(textile.dataTerms.map(normalize));
        assert.deepEqual(
            entry.recordIds,
            records
                .filter((record) => names.has(normalize(record.textile)))
                .map((record) => record.id),
        );
        assert.equal(
            entry.images.filter((image) => !image.archiveId).length,
            originalTextileMedia[textile.slug].stories.length +
                originalTextileMedia[textile.slug].gallery.length,
        );
    }
    for (const image of images) {
        assert.ok(existsSync("static" + image.image), image.image);
        assert.ok(existsSync("static" + image.thumbnail), image.thumbnail);
    }
    for (const entry of entries) {
        const ids = new Set(entry.recordIds);
        const subset = records.filter((record) => ids.has(record.id));
        const routes = atlasRoutes(subset);
        assert.equal(
            routes.reduce((count, route) => count + route.count, 0),
            subset.length,
        );
        for (const route of routes) {
            assert.equal(
                subset.filter(
                    (record) => JSON.stringify([record.origin, record.destination]) === route.id,
                ).length,
                route.count,
            );
        }
    }
    const unmapped = records.filter(
        (record) => record.originLong === null || record.destinationLong === null,
    );
    assert.ok(unmapped.length > 0);
    assert.equal(
        atlasRoutes(unmapped).reduce((sum, route) => sum + route.count, 0),
        unmapped.length,
    );
    assert.deepEqual(atlasRoutes([]), []);
    const heatmap = atlasRouteYears(records, years);
    const yearCounts = atlasYearCounts(records);
    for (const [index, date] of heatmap.dates.entries())
        assert.equal(
            heatmap.rows.reduce((total, row) => total + row.counts[index], 0),
            yearCounts.get(date) ?? 0,
        );
    assert.deepEqual([...atlasYearCounts([{ year: null }, { year: null }])], [[null, 2]]);
    assert.deepEqual(heatmap.dates, years);
    assert.equal(heatmap.rows.length, atlasRoutes(records).length);
    const countByRoute = new Map();
    for (const record of records) {
        const key = JSON.stringify([record.origin, record.destination, record.year]);
        countByRoute.set(key, (countByRoute.get(key) ?? 0) + 1);
    }
    assert.equal(heatmap.peak, Math.max(...countByRoute.values()));
    for (const row of heatmap.rows) {
        assert.equal(
            row.counts.reduce((sum, n) => sum + n, 0),
            row.count,
        );
        for (const [i, year] of years.entries()) {
            const key = JSON.stringify([row.origin, row.destination, year]);
            assert.equal(row.counts[i], countByRoute.get(key) ?? 0, key);
            countByRoute.delete(key);
        }
    }
    assert.equal(countByRoute.size, 0);
    const sparse = [1700, 1702, 1702, null].map((year) => ({ ...unmapped[0], year }));
    const gaps = atlasRouteYears(sparse, atlasYears(sparse));
    assert.deepEqual(gaps.dates, [1700, 1701, 1702, null]);
    assert.deepEqual(gaps.rows[0].counts, [1, 0, 2, 1]);
    assert.deepEqual(atlasRouteYears([], []), { dates: [], rows: [], peak: 0 });
    assert.throws(() => atlasRouteYears(sparse, [1700]), /calendar/);
    assert.equal(recordsCsv([]), "");
    const sample = [
        {
            ...records[0],
            quantity: 0,
            value: null,
            source: 'quote "test",\nsource',
            unit: "ps.",
            originalUnit: "half ps.",
        },
        { ...records[1], value: 0 },
    ];
    const exported = parse(recordsCsv(sample), { columns: true });
    assert.equal(exported[0].quantity, "0");
    assert.equal(exported[0].value, "");
    assert.equal(exported[1].value, "0");
    assert.equal(exported[0].source, sample[0].source);
    assert.equal(exported[0].originalUnit, "half ps.");
    assert.equal(Object.keys(exported[0]).length, Object.keys(records[0]).length);

    // Every original column is retained in Atlas records, including empty fields.
    const raw = readRDataFrame("data/week4.rds");
    const columns = {
        exchange_nr: "exchangeNumber",
        source: "source",
        company: "company",
        means_of_exchange: "meansOfExchange",
        orig_yr: "originYear",
        dest_yr: "destinationYear",
        orig_loc_port_modern: "originPort",
        orig_loc_region_modern: "origin",
        orig_loc_abr: "originCode",
        dest_loc_port: "destinationPort",
        dest_loc_region: "destination",
        dest_loc_abr: "destinationCode",
        textile_quantity: "quantity",
        textile_unit: "originalUnit",
        textile_category: "category",
        textile_subcategory: "subcategory",
        textile_name: "textile",
        textile_modifier_fulltext: "modifierText",
        textile_color_arch: "color",
        textile_color_inf: "inferredColor",
        textile_pattern_arch: "pattern",
        textile_process_arch: "process",
        textile_fiber_arch: "fiber",
        textile_geography_arch: "geography",
        textile_quality_arch: "quality",
        textile_other_unknown_arch: "other",
        textile_quality_inferred: "inferredQuality",
        supplier: "supplier",
        total_value: "value",
        price_per_unit: "pricePerUnit",
    };
    assert.deepEqual(Object.keys(columns).sort(), Object.keys(raw[0]).sort());
    const numeric = new Set(["originYear", "destinationYear", "quantity", "value", "pricePerUnit"]);
    raw.forEach((row, index) => {
        for (const [column, key] of Object.entries(columns)) {
            const original = row[column];
            const expected = numeric.has(key)
                ? original === null || original === "" || !Number.isFinite(Number(original))
                    ? null
                    : Number(original)
                : String(original ?? "").trim();
            assert.equal(records[index][key], expected, key + " row " + index);
        }
        assert.equal(
            records[index].year,
            records[index].originYear ?? records[index].destinationYear,
        );
    });
    const overview = atlasOverview(entries);
    assert.equal(overview.id, "all");
    assert.deepEqual(
        overview.recordIds,
        records.map((record) => record.id),
    );
    assert.equal(overview.images.length, 446);
    assert.equal(new Set(overview.images.map((image) => image.id)).size, 446);
    assert.equal(entries.length, 280);
    await auditViews(home, entries, overview, heatmap);
    const gallery = parse(readFileSync("pictures/datasets/material_gallery.csv", "utf8"), {
        columns: true,
        bom: true,
        skip_empty_lines: true,
        relax_column_count: true,
    });
    const cleanGallery = (input) =>
        !input || input.trim() === "NA" ? "" : input.trim().replaceAll("�", "’");
    for (const item of archiveItems) {
        const image = overview.images.find((image) => image.archiveId === item.id);
        assert.deepEqual(image.archive, item);
        const source = gallery.find((row) => cleanGallery(row.mat_no) === item.id);
        for (const [key, column] of [
            ["notes", "notes"],
            ["sourceText", "text_source"],
            ["catalogueGeography", "textile_geography_catalogue"],
            ["originRegion", "orig_loc_region_catalogue"],
            ["originPort", "orig_loc_port_catalogue"],
            ["alternateTitle", "title_other"],
            ["narrativeId", "id_narrative"],
            ["primaryColor", "textile_color_visual"],
            ["pattern", "textile_pattern_visual"],
            ["process", "textile_process_visual"],
            ["weave", "textile_weave_visual"],
            ["fiber", "textile_fiber_visual"],
            ["quality", "textile_quality_visual"],
        ])
            assert.equal(image.archive[key], cleanGallery(source[column]), item.id + " " + key);
    }
    assert.equal(searchAtlasImages(overview.images, "").length, 446);
    const uncertain = searchAtlasImages(overview.images, "UNCLEAR caption");
    assert.ok(uncertain.length > 0);
    assert.ok(uncertain.some((image) => image.archive?.notes.includes("unclear whether")));
    const woven = overview.images.find((image) => image.archive?.weave && image.archive?.fiber);
    assert.ok(
        searchAtlasImages(overview.images, woven.archive.weave + " " + woven.archive.fiber).some(
            (image) => image.id === woven.id,
        ),
    );

    console.log(
        `Atlas audit passed: ${entries.length} textiles, ${recordIds.length} records, ${images.length} images (315 archive), all 30 source columns, sample controls, sorted index, image pagination, timeline, facets, route-year grids and CSV round trips.`,
    );
} finally {
    await server.close();
}
