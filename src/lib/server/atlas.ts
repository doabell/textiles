import { getTradeRecords } from "./trade";
import { archiveItems } from "$lib/data/archive";
import { textiles } from "$lib/data/textiles";
import { originalTextileMedia } from "$lib/data/original-textile-media";
import { buildAtlas } from "$lib/utils/atlas";

let cached: ReturnType<typeof build>;
function build() {
    const records = getTradeRecords();
    const entries = buildAtlas(records, archiveItems, textiles, originalTextileMedia);
    const byId = new Map(records.map((record) => [record.id, record]));
    const recordGroups = new Map(
        entries.map((entry) => [entry.id, entry.recordIds.map((id) => byId.get(id)!)]),
    );
    recordGroups.set("all", records);
    return { entries, recordGroups };
}
export function getAtlasData() {
    return (cached ??= build());
}
