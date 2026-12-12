import assert from "node:assert/strict";
import { getTradeRecords } from "../src/lib/server/trade.ts";
import {
    atlasFields,
    atlasUrl,
    cleanFilters,
    cleanYear,
    matchesYear,
    yearBounds,
    filterAttributes,
    filterScope,
    facetOptions,
    cleanScope,
    cleanRoute,
    routeLabel,
    scopeKey,
    readComparisons,
    metricUnits,
    measureRecords,
} from "../src/lib/utils/atlas-selection.ts";

import {
    formatAtlasNumber,
    sortLedger,
    recordedValue,
    measurementRows,
} from "../src/lib/utils/atlas-data.ts";

const records = getTradeRecords();
const base = records[0];
const fixture = [
    {
        ...base,
        id: 1,
        year: 1700,
        company: "VOC",
        origin: "A",
        destination: "B",
        color: "red",
        quality: "fine",
        quantity: 0,
        unit: "ps.",
        pricePerUnit: 0,
        priceUnit: "ps.",
    },
    {
        ...base,
        id: 2,
        year: 1701,
        company: "VOC",
        origin: "A",
        destination: "B",
        color: "blue",
        quality: "fine",
        quantity: null,
        unit: "ps.",
        pricePerUnit: 2,
        priceUnit: "ps.",
    },
    {
        ...base,
        id: 3,
        year: 1702,
        company: "WIC",
        origin: "A",
        destination: "C",
        color: "",
        quality: "ordinary",
        quantity: 10,
        unit: "ps.",
        pricePerUnit: null,
        priceUnit: "ps.",
    },
    {
        ...base,
        id: 4,
        year: 1724,
        company: "VOC",
        origin: "A",
        destination: "B",
        color: "red",
        quality: "ordinary",
        quantity: 100,
        unit: "el",
        pricePerUnit: 80,
        priceUnit: "el",
    },
    {
        ...base,
        id: 5,
        year: null,
        company: "VOC",
        origin: "",
        destination: "",
        color: "red, blue",
        quality: "fine, ordinary",
        quantity: 90,
        unit: "",
        pricePerUnit: 200,
        priceUnit: "",
    },
];
const ids = (rows) => rows.map((r) => r.id);
const scope = { id: "sample", company: "", year: "all", route: "", image: "image-1", filters: {} };
const entryIds = new Set(["sample", "other", "third", "fourth"]);
assert.deepEqual(yearBounds("1724-1700"), [1700, 1724]);
assert.equal(cleanYear("1724-1700"), "1700-1724");
assert.equal(cleanYear("1700-1700"), "1700");
assert.equal(cleanYear("junk"), "all");
assert.equal(cleanYear(null), "all");
assert.ok(matchesYear(1699, "all"));
assert.ok(matchesYear(null, "unknown"));
assert.ok(!matchesYear(null, "1700-1724"));
assert.ok(!matchesYear(1699, "1700-1724"));
assert.ok(matchesYear(1700, "1700-1724"));
assert.ok(matchesYear(1724, "1700-1724"));
assert.ok(!matchesYear(1725, "1700-1724"));
assert.deepEqual(
    ids(filterAttributes(fixture, { color: ["red", "blue"], quality: ["fine"] })),
    [1, 2],
);
assert.deepEqual(ids(filterAttributes(fixture, { color: [""] })), [3]);
assert.deepEqual(ids(filterAttributes(fixture, { quality: ["fine"] })), [1, 2]);
assert.deepEqual(ids(filterAttributes(fixture, { quality: [] })), [1, 2, 3, 4, 5]);
assert.deepEqual(
    ids(
        filterScope(fixture, {
            ...scope,
            company: "VOC",
            year: "1700-1701",
            route: JSON.stringify(["A", "B"]),
            filters: { color: ["blue"] },
        }),
    ),
    [2],
);
assert.deepEqual(ids(filterScope(fixture, { ...scope, year: "unknown" })), [5]);
assert.deepEqual(ids(filterScope(fixture, { ...scope, route: JSON.stringify(["B", "A"]) })), []);
const facets = facetOptions(fixture, { color: ["green"], quality: ["fine"] }, "color");
assert.deepEqual(facets, [
    { value: "blue", count: 1 },
    { value: "red", count: 1 },
    { value: "green", count: 0 },
]);
assert.deepEqual(cleanFilters({ color: ["red", "red", "", 3], bogus: ["x"] }), {
    color: ["red", ""],
});
assert.equal(
    cleanFilters({ source: Array.from({ length: 70 }, (_, i) => String(i)) }).source.length,
    70,
);
assert.deepEqual(cleanFilters(null), {});
assert.equal(cleanScope({ ...scope, id: "missing" }, entryIds), null);
for (const route of [null, "abc", "{}", "[]", '["A"]', '["A",1]', '["A","B","C"]'])
    assert.equal(cleanRoute(route), "");
assert.equal(cleanRoute(' [ "A", "B" ] '), '["A","B"]');
assert.equal(cleanRoute('["","B"]'), '["","B"]');
assert.equal(routeLabel('["","B"]'), "Not recorded → B");
assert.equal(routeLabel("abc"), "Route");
assert.equal(
    cleanScope({ ...scope, route: "not JSON", year: "bad", company: "invalid" }, entryIds).route,
    "",
);
assert.deepEqual(cleanScope({ ...scope, company: "invalid", year: "bad" }, entryIds), scope);
const a = { ...scope, filters: { color: ["blue", "red"], quality: ["fine"] } };
const b = { ...scope, filters: { quality: ["fine"], color: ["red", "blue"] } };
const shared = atlasUrl(
    "https://local.invalid/atlas/?feel=studio&compare=pending#atlas-route-plane",
    { ...a, year: "1714", company: "VOC" },
    true,
);
assert.equal(shared.searchParams.get("compare"), "pending");
assert.equal(shared.searchParams.get("textile"), scope.id);
assert.equal(shared.searchParams.get("feel"), "studio");
assert.equal(shared.searchParams.get("year"), "1714");
assert.equal(shared.searchParams.get("view"), "years");
assert.deepEqual(JSON.parse(shared.searchParams.get("filters")), a.filters);
assert.equal(shared.hash, "#atlas-route-plane");
const saved = atlasUrl(shared.href, scope, false, [a]);
assert.deepEqual(readComparisons(JSON.parse(saved.searchParams.get("compare")), entryIds), [a]);
for (const key of ["year", "company", "view", "filters"]) assert.ok(!saved.searchParams.has(key));
assert.ok(!atlasUrl(saved.href, scope, false, []).searchParams.has("compare"));
assert.equal(scopeKey(a), scopeKey(b));
assert.notEqual(scopeKey(scope), scopeKey({ ...scope, image: "image-2" }));
assert.equal(readComparisons([a, b, { ...scope, id: "missing" }], entryIds).length, 1);
assert.equal(
    readComparisons(
        [scope, { ...scope, id: "other" }, { ...scope, id: "third" }, { ...scope, id: "fourth" }],
        entryIds,
    ).length,
    3,
);
assert.deepEqual(metricUnits(fixture, "quantity"), ["el", "ps."]);
assert.deepEqual(measureRecords(fixture, "quantity", "ps."), {
    value: 10,
    measured: 2,
    missing: 1,
    otherUnits: 2,
    min: 0,
    max: 10,
});
assert.deepEqual(measureRecords(fixture, "price", "ps."), {
    value: 1,
    measured: 2,
    missing: 1,
    otherUnits: 2,
    min: 0,
    max: 2,
});
assert.equal(measureRecords(fixture, "records").value, 5);
assert.equal(measureRecords([], "quantity", "ps.").value, null);
assert.equal(measureRecords([fixture[0]], "quantity", "ps.").value, 0);
assert.equal(measureRecords(fixture, "quantity", "").value, null);
assert.equal(measureRecords(fixture, "quantity", "missing").value, null);
assert.equal(
    measureRecords(
        fixture.map((r) => (r.unit !== "ps." ? { ...r, quantity: 999999 } : r)),
        "quantity",
        "ps.",
    ).value,
    10,
);

// Compare real-data selections directly to source predicates.
for (const field of atlasFields) {
    assert.ok(
        records.every((r) => r[field.key].length <= 500),
        field.key + ": value exceeds URL validator",
    );
    const options = facetOptions(records, {}, field.key);
    assert.equal(
        options.reduce((n, option) => n + option.count, 0),
        records.length,
    );
    for (const option of options.slice(0, 4)) {
        assert.deepEqual(
            ids(filterAttributes(records, { [field.key]: [option.value] })),
            ids(records.filter((r) => r[field.key] === option.value)),
        );
    }
}
const selected = filterScope(records, {
    ...scope,
    company: "VOC",
    year: "1700-1705",
    filters: { quality: ["fine", "ordinary"], priceUnit: ["ps."] },
});
const expected = records.filter(
    (r) =>
        r.company === "VOC" &&
        r.year !== null &&
        r.year >= 1700 &&
        r.year <= 1705 &&
        ["fine", "ordinary"].includes(r.quality) &&
        r.priceUnit === "ps.",
);
assert.deepEqual(ids(selected), ids(expected));
for (const metric of ["quantity", "price"])
    for (const unit of metricUnits(selected, metric)) {
        const summary = measureRecords(selected, metric, unit);
        assert.equal(summary.measured + summary.missing + summary.otherUnits, selected.length);
        const field = metric === "quantity" ? "quantity" : "pricePerUnit";
        const unitField = metric === "quantity" ? "unit" : "priceUnit";
        const values = selected
            .filter((r) => r[unitField] === unit && r[field] !== null)
            .map((r) => r[field])
            .sort((a, b) => a - b);
        const middle = Math.floor(values.length / 2);
        const value = !values.length
            ? null
            : metric === "quantity"
              ? values.reduce((n, v) => n + v, 0)
              : values.length % 2
                ? values[middle]
                : (values[middle - 1] + values[middle]) / 2;
        assert.equal(summary.value, value);
    }

const measuredFixture = [
    { ...fixture[0], value: 0 },
    { ...fixture[1], value: null },
    { ...fixture[2], value: 12.5 },
    { ...fixture[3], value: 2.5 },
    { ...fixture[4], value: Number.NaN },
];
assert.deepEqual(recordedValue(measuredFixture), { value: 15, measured: 3, missing: 2 });
assert.equal(recordedValue([]).value, null);
assert.equal(formatAtlasNumber(null), "—");
assert.equal(formatAtlasNumber(null, "Not recorded"), "Not recorded");
assert.equal(formatAtlasNumber(0), "0");
assert.equal(formatAtlasNumber(0.000005833333), "0.000005833");
assert.equal(formatAtlasNumber(0.000933333), "0.0009333");
assert.equal(formatAtlasNumber(1234.56789), "1,234.5679");
for (const rows of [measuredFixture, records, []]) {
    for (const unit of [...metricUnits(rows, "quantity"), ""]) {
        for (const key of ["quantity", "pricePerUnit", "value"]) {
            const included = measurementRows(rows, key, unit, "included");
            const missing = measurementRows(rows, key, unit, "missing");
            const other = measurementRows(rows, key, unit, "other");
            assert.equal(
                new Set([...included, ...missing, ...other].map((row) => row.id)).size,
                rows.length,
            );
            assert.equal(included.length + missing.length + other.length, rows.length);
            const summary =
                key === "value"
                    ? recordedValue(rows)
                    : measureRecords(rows, key === "quantity" ? "quantity" : "price", unit);
            assert.equal(included.length, summary.measured);
            assert.equal(missing.length, summary.missing);
            if (key !== "value") assert.equal(other.length, summary.otherUnits);
        }
    }
}
const sortFixture = [
    { ...base, id: 1, quantity: 10, unit: "ps.", source: "" },
    { ...base, id: 2, quantity: null, unit: "ps.", source: "B" },
    { ...base, id: 3, quantity: 100, unit: "el", source: "A" },
    { ...base, id: 4, quantity: 0, unit: "ps.", source: "B" },
    { ...base, id: 5, quantity: 10, unit: "ps.", source: "A" },
    { ...base, id: 6, quantity: 1000, unit: "", source: "C" },
];
assert.deepEqual(ids(sortLedger(sortFixture, "quantity")), [3, 4, 1, 5, 6, 2]);
assert.deepEqual(ids(sortLedger(sortFixture, "quantity", true)), [3, 1, 5, 4, 6, 2]);
assert.deepEqual(ids(sortLedger(sortFixture, "source")), [3, 5, 2, 4, 6, 1]);
assert.deepEqual(ids(sortLedger(sortFixture, "source", true)), [6, 2, 4, 3, 5, 1]);
assert.deepEqual(ids(sortFixture), [1, 2, 3, 4, 5, 6]);
assert.deepEqual(sortLedger([], "id"), []);
const allScope = { ...scope, id: "all", filters: { supplier: ["Abraham Terborch"] } };
assert.deepEqual(readComparisons([allScope], new Set(["all"])), [allScope]);
assert.deepEqual(
    ids(filterScope(records, allScope)),
    ids(records.filter((record) => record.supplier === "Abraham Terborch")),
);

console.log(
    "Atlas selection audit passed: exact facets, OR/AND matching, inclusive dates, saved scopes, zero/missing values, sorting, drilldowns and unit-separated measures across all " +
        records.length.toLocaleString("en") +
        " rows.",
);
