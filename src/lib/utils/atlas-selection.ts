import type { TradeRecord } from "$lib/server/trade";

export const atlasFields = [
    { key: "color", label: "Color" },
    { key: "pattern", label: "Pattern" },
    { key: "process", label: "Process" },
    { key: "fiber", label: "Fiber" },
    { key: "quality", label: "Quality" },
    { key: "geography", label: "Geography" },
    { key: "origin", label: "Origin" },
    { key: "destination", label: "Destination" },
    { key: "originPort", label: "Origin port" },
    { key: "destinationPort", label: "Destination port" },
    { key: "source", label: "Source" },
    { key: "textile", label: "Recorded name" },
    { key: "unit", label: "Quantity unit" },
    { key: "priceUnit", label: "Price unit" },
    { key: "inferredColor", label: "Inferred color" },
    { key: "other", label: "Other" },
    { key: "meansOfExchange", label: "Means of exchange" },
    { key: "supplier", label: "Supplier" },
    { key: "category", label: "Category" },
    { key: "subcategory", label: "Subcategory" },
    { key: "modifierText", label: "Original wording" },
    { key: "inferredQuality", label: "Inferred quality" },
] as const;
export type AtlasField = (typeof atlasFields)[number]["key"];
export type AtlasFilters = Partial<Record<AtlasField, string[]>>;
export type AtlasScope = {
    id: string;
    company: string;
    year: string;
    route: string;
    image: string;
    filters: AtlasFilters;
};
export type AtlasMetric = "records" | "quantity" | "price";

export function cleanFilters(value: unknown): AtlasFilters {
    if (!value || typeof value !== "object" || Array.isArray(value)) return {};
    const result: AtlasFilters = {};
    for (const { key } of atlasFields) {
        const items = (value as Record<string, unknown>)[key];
        if (!Array.isArray(items)) continue;
        const selected = [
            ...new Set(
                items.filter(
                    (item): item is string => typeof item === "string" && item.length <= 500,
                ),
            ),
        ];
        if (selected.length) result[key] = selected;
    }
    return result;
}
export function yearBounds(value: string): [number, number] | null {
    const match = /^(\d{4})(?:-(\d{4}))?$/.exec(value);
    if (!match) return null;
    const a = Number(match[1]),
        b = Number(match[2] ?? match[1]);
    return [Math.min(a, b), Math.max(a, b)];
}
export function cleanYear(value: unknown) {
    if (value === "unknown") return "unknown";
    if (typeof value !== "string") return "all";
    const range = yearBounds(value);
    return range ? (range[0] === range[1] ? String(range[0]) : range.join("-")) : "all";
}
export function matchesYear(year: number | null, selection: string) {
    if (selection === "all") return true;
    if (selection === "unknown") return year === null;
    const range = yearBounds(selection);
    return !!range && year !== null && year >= range[0] && year <= range[1];
}
export function filterAttributes(
    records: TradeRecord[],
    filters: AtlasFilters,
    except?: AtlasField,
) {
    return records.filter((record) =>
        atlasFields.every(
            ({ key }) =>
                key === except || !filters[key]?.length || filters[key]!.includes(record[key]),
        ),
    );
}
export function filterScope(records: TradeRecord[], scope: AtlasScope) {
    return filterAttributes(
        records.filter(
            (record) =>
                (!scope.company || record.company === scope.company) &&
                matchesYear(record.year, scope.year) &&
                (!scope.route ||
                    JSON.stringify([record.origin, record.destination]) === scope.route),
        ),
        scope.filters,
    );
}
export function facetOptions(records: TradeRecord[], filters: AtlasFilters, field: AtlasField) {
    const counts = new Map<string, number>();
    for (const record of filterAttributes(records, filters, field)) {
        const value = record[field];
        counts.set(value, (counts.get(value) ?? 0) + 1);
    }
    for (const value of filters[field] ?? []) if (!counts.has(value)) counts.set(value, 0);
    return [...counts]
        .map(([value, count]) => ({ value, count }))
        .sort((a, b) => b.count - a.count || a.value.localeCompare(b.value));
}
function routeEndpoints(value: unknown): string[] | null {
    if (typeof value !== "string" || !value || value.length > 1200) return null;
    try {
        const endpoints: unknown = JSON.parse(value);
        if (
            Array.isArray(endpoints) &&
            endpoints.length === 2 &&
            endpoints.every((endpoint) => typeof endpoint === "string")
        )
            return endpoints;
    } catch {
        // A malformed link should leave the route unrestricted.
    }
    return null;
}
export function cleanRoute(value: unknown) {
    const endpoints = routeEndpoints(value);
    return endpoints ? JSON.stringify(endpoints) : "";
}
export function routeLabel(value: string) {
    return (
        routeEndpoints(value)
            ?.map((place) => place || "Not recorded")
            .join(" → ") ?? "Route"
    );
}
export function cleanScope(value: unknown, entryIds: Set<string>): AtlasScope | null {
    if (!value || typeof value !== "object" || Array.isArray(value)) return null;
    const input = value as Record<string, unknown>;
    if (typeof input.id !== "string" || !entryIds.has(input.id)) return null;
    return {
        id: input.id,
        company: ["VOC", "WIC", "Unknown"].includes(String(input.company))
            ? String(input.company)
            : "",
        year: cleanYear(input.year),
        route: cleanRoute(input.route),
        image: typeof input.image === "string" && input.image.length <= 500 ? input.image : "",
        filters: cleanFilters(input.filters),
    };
}
export function scopeKey(scope: AtlasScope) {
    return JSON.stringify([
        scope.id,
        scope.company,
        cleanYear(scope.year),
        scope.route,
        scope.image,
        atlasFields.flatMap(({ key }) =>
            scope.filters[key]?.length ? [[key, [...scope.filters[key]!].sort()]] : [],
        ),
    ]);
}

// Keep preferences, the section anchor and any comparison still loading from this link.
export function atlasUrl(
    href: string,
    scope: AtlasScope,
    byYear: boolean,
    comparisons?: AtlasScope[],
) {
    const url = new URL(href);
    const filters = cleanFilters(scope.filters);
    url.searchParams.set("textile", scope.id);
    url.searchParams.delete("question");
    for (const [key, value] of [
        ["view", byYear ? "years" : ""],
        ["company", scope.company],
        ["year", scope.year === "all" ? "" : scope.year],
        ["route", scope.route],
        ["image", scope.image],
        ["filters", Object.keys(filters).length ? JSON.stringify(filters) : ""],
    ]) {
        if (value) url.searchParams.set(key, value);
        else url.searchParams.delete(key);
    }
    if (comparisons) {
        if (comparisons.length) url.searchParams.set("compare", JSON.stringify(comparisons));
        else url.searchParams.delete("compare");
    }
    return url;
}

export function readComparisons(value: unknown, entryIds: Set<string>) {
    if (!Array.isArray(value)) return [];
    const result: AtlasScope[] = [],
        seen = new Set<string>();
    for (const candidate of value) {
        const scope = cleanScope(candidate, entryIds);
        if (!scope) continue;
        const key = scopeKey(scope);
        if (!seen.has(key)) {
            result.push(scope);
            seen.add(key);
        }
        if (result.length === 3) break;
    }
    return result;
}
export function metricUnits(records: TradeRecord[], metric: AtlasMetric) {
    if (metric === "records") return [];
    const field = metric === "quantity" ? "unit" : "priceUnit";
    return [...new Set(records.map((r) => r[field]).filter(Boolean))].sort();
}
export function measureRecords(records: TradeRecord[], metric: AtlasMetric, unit = "") {
    if (metric === "records")
        return {
            value: records.length,
            measured: records.length,
            missing: 0,
            otherUnits: 0,
            min: null,
            max: null,
        };
    const unitField = metric === "quantity" ? "unit" : "priceUnit";
    const field = metric === "quantity" ? "quantity" : "pricePerUnit";
    const matching = unit ? records.filter((r) => r[unitField] === unit) : [];
    const values = matching
        .flatMap((r) => (r[field] !== null && Number.isFinite(r[field]) ? [r[field]!] : []))
        .sort((a, b) => a - b);
    const i = Math.floor(values.length / 2);
    return {
        value: !values.length
            ? null
            : metric === "quantity"
              ? values.reduce((sum, n) => sum + n, 0)
              : values.length % 2
                ? values[i]
                : (values[i - 1] + values[i]) / 2,
        measured: values.length,
        missing: matching.length - values.length,
        otherUnits: records.length - matching.length,
        min: values.length ? values[0] : null,
        max: values.length ? values[values.length - 1] : null,
    };
}
