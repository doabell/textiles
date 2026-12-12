import { getAtlasData } from "$lib/server/atlas";
import { atlasYears } from "$lib/utils/atlas";
import type { PageServerLoad } from "./$types";

export const load: PageServerLoad = () => {
    const { entries, records, recordFiles, allRecordParts } = getAtlasData();
    return {
        years: atlasYears(records),
        entries,
        allRecordParts,
        records: recordFiles.get("chintz-kalamkari")!,
    };
};
