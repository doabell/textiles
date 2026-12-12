import type { TradeRecord } from "$lib/server/trade";
import type { ArchiveItem } from "$lib/data/archive";
import type { TextileEntry } from "$lib/data/textiles";
import type { TextileAnnotation, TextileMedia } from "$lib/data/original-textile-media";

export type AtlasImage = {
    id: string;
    image: string;
    thumbnail: string;
    title: string;
    date: string;
    credit: string;
    caption: string;
    catalogueUrl: string;
    annotations: TextileAnnotation[];
    archiveId?: string;
    archive?: ArchiveItem;
};
export type AtlasEntry = {
    id: string;
    name: string;
    terms: string[];
    recordIds: number[];
    images: AtlasImage[];
    glossary: TextileEntry | null;
};
export const normalize = (value: string) =>
    value
        .toLocaleLowerCase("en")
        .normalize("NFKD")
        .replace(/[\u0300-\u036f]/g, "")
        .replace(/[^\p{L}\p{N}]+/gu, " ")
        .trim();

export function buildAtlas(
    records: TradeRecord[],
    archive: ArchiveItem[],
    textiles: TextileEntry[],
    media: Record<string, TextileMedia>,
) {
    const entries: AtlasEntry[] = textiles.map((textile) => ({
        id: textile.slug,
        name: textile.name,
        terms: [...textile.dataTerms],
        recordIds: [],
        glossary: textile,
        images: [
            ...(media[textile.slug]?.gallery ?? []),
            ...(media[textile.slug]?.stories ?? []),
        ].map((image, index) => ({
            id: textile.slug + "-" + index,
            image: image.image,
            thumbnail: image.image,
            title: image.title,
            date: image.date,
            credit: image.credit,
            caption: image.caption,
            catalogueUrl: image.catalogueUrl,
            annotations: "annotations" in image ? (image.annotations as TextileAnnotation[]) : [],
        })),
    }));
    // Trade groups follow the explicit dataTerms mapping, never visual similarity.
    const tradeNames = new Map<string, AtlasEntry>();
    const imageNames = new Map<string, AtlasEntry>();
    for (const entry of entries) {
        for (const term of entry.terms) tradeNames.set(normalize(term), entry);
        const glossary = entry.glossary!;
        for (const name of [
            ...entry.terms,
            glossary.name,
            ...glossary.name.split(/[\/()]/),
            ...glossary.variants,
        ]) {
            if (normalize(name)) imageNames.set(normalize(name), entry);
        }
    }
    const extra = new Map<string, AtlasEntry>();
    function extraEntry(name: string) {
        const key = normalize(name);
        if (!extra.has(key)) {
            const entry: AtlasEntry = {
                id: "name-" + (key || "unrecorded").replaceAll(" ", "-"),
                name: name || "Not recorded",
                terms: [],
                recordIds: [],
                images: [],
                glossary: null,
            };
            extra.set(key, entry);
            entries.push(entry);
        }
        return extra.get(key)!;
    }
    for (const record of records) {
        const entry = tradeNames.get(normalize(record.textile)) ?? extraEntry(record.textile);
        entry.recordIds.push(record.id);
        if (!entry.terms.includes(record.textile)) entry.terms.push(record.textile);
    }
    for (const item of archive) {
        const entry = imageNames.get(normalize(item.textile)) ?? extraEntry(item.textile);
        entry.images.push({
            id: "archive-" + item.id,
            archiveId: item.id,
            archive: item,
            image: item.fullImage,
            thumbnail: item.image,
            title: item.title,
            date: item.date,
            credit: [item.collection, item.inventory].filter(Boolean).join(", "),
            caption: item.additionalInfo,
            catalogueUrl: item.catalogueUrl,
            annotations: [],
        });
    }
    return entries.sort(
        (a, b) =>
            Number(!!b.glossary) - Number(!!a.glossary) ||
            b.recordIds.length - a.recordIds.length ||
            a.name.localeCompare(b.name),
    );
}

// A virtual scope keeps canonical textile groups disjoint.
export function atlasOverview(entries: AtlasEntry[]): AtlasEntry {
    return {
        id: "all",
        name: "All textiles",
        terms: [...new Set(entries.flatMap((entry) => entry.terms))],
        recordIds: [...new Set(entries.flatMap((entry) => entry.recordIds))].sort((a, b) => a - b),
        images: entries.flatMap((entry) => entry.images),
        glossary: null,
    };
}

export function searchAtlasImages(images: AtlasImage[], query: string) {
    const words = normalize(query).split(" ").filter(Boolean);
    if (!words.length) return images;
    return images.filter((image) => {
        const text = normalize(
            [
                image.title,
                image.date,
                image.credit,
                image.caption,
                ...Object.values(image.archive ?? {}),
                ...image.annotations.map((note) => note.text),
            ].join(" "),
        );
        return words.every((word) => text.includes(word));
    });
}

export function atlasYears(records: TradeRecord[]) {
    const dates = new Set(records.flatMap(({ year }) => (year === null ? [] : [year])));
    if (!dates.size) return [];
    const first = Math.min(...dates);
    return Array.from({ length: Math.max(...dates) - first + 1 }, (_, i) => first + i);
}

export function atlasYearCounts(records: TradeRecord[]) {
    const counts = new Map<number | null, number>();
    for (const { year } of records) counts.set(year, (counts.get(year) ?? 0) + 1);
    return counts;
}

export function atlasRouteId({ origin, destination }: TradeRecord) {
    return JSON.stringify([origin, destination]);
}

export type AtlasRoute = {
    id: string;
    origin: string;
    destination: string;
    count: number;
    from: [number, number] | null;
    to: [number, number] | null;
};
export function atlasRoutes(records: TradeRecord[]) {
    const routes = new Map<string, AtlasRoute>();
    for (const record of records) {
        const id = atlasRouteId(record);
        const route = routes.get(id) ?? {
            id,
            origin: record.origin,
            destination: record.destination,
            count: 0,
            from:
                record.originLong !== null && record.originLat !== null
                    ? ([record.originLong, record.originLat] as [number, number])
                    : null,
            to:
                record.destinationLong !== null && record.destinationLat !== null
                    ? ([record.destinationLong, record.destinationLat] as [number, number])
                    : null,
        };
        route.count++;
        routes.set(id, route);
    }
    return [...routes.values()].sort((a, b) => b.count - a.count || a.id.localeCompare(b.id));
}

// Use the corpus calendar, even when a textile has gaps. Each source row contributes
// exactly once, including rows whose endpoints have no representative coordinates.
export function atlasRouteYears(records: TradeRecord[], years: number[]) {
    const dates: (number | null)[] = [...years];
    if (records.some((record) => record.year === null)) dates.push(null);
    const columns = new Map(dates.map((date, index) => [date, index]));
    const rows = atlasRoutes(records).map((route) => ({
        ...route,
        counts: dates.map(() => 0),
    }));
    const routes = new Map(rows.map((row) => [row.id, row]));
    let peak = 0;
    for (const record of records) {
        const column = columns.get(record.year);
        if (column === undefined) throw new Error("Incomplete Atlas calendar");
        const row = routes.get(atlasRouteId(record))!;
        peak = Math.max(peak, ++row.counts[column]);
    }
    return { dates, rows, peak };
}

export function recordsCsv(records: TradeRecord[]) {
    if (!records.length) return "";
    const columns = Object.keys(records[0]) as (keyof TradeRecord)[];
    const cell = (value: unknown) => '"' + String(value ?? "").replaceAll('"', '""') + '"';
    return [
        columns.map(cell).join(","),
        ...records.map((record) => columns.map((key) => cell(record[key])).join(",")),
    ].join("\r\n");
}
