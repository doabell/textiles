import { getTradeRecords } from "./trade";
import { archiveItems } from "$lib/data/archive";
import { textiles } from "$lib/data/textiles";
import { originalTextileMedia } from "$lib/data/original-textile-media";
import { buildAtlas } from "$lib/utils/atlas";

// Keep each static JSON asset well below Cloudflare Pages' 25 MiB file limit.
const recordsPerPart = 8_000;

let cached: ReturnType<typeof build>;
function build() {
    const records = getTradeRecords();
    const entries = buildAtlas(records, archiveItems, textiles, originalTextileMedia);
    const byId = new Map(records.map((record) => [record.id, record]));
    const recordFiles = new Map(
        entries.map((entry) => [entry.id, entry.recordIds.map((id) => byId.get(id)!)]),
    );
    const allRecordParts: string[] = [];
    for (let start = 0; start < records.length; start += recordsPerPart) {
        const id = "all-" + (allRecordParts.length + 1);
        allRecordParts.push(id);
        recordFiles.set(id, records.slice(start, start + recordsPerPart));
    }
    return { entries, records, recordFiles, allRecordParts };
}
export function getAtlasData() {
    return (cached ??= build());
}
