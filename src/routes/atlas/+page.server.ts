import { getAtlasData } from "$lib/server/atlas";
import { atlasYears } from "$lib/utils/atlas";
import type { PageServerLoad } from "./$types";

export const load: PageServerLoad = () => {
    const { entries, recordGroups } = getAtlasData();
    return {
        years: atlasYears(recordGroups.get("all")!),
        entries,
        records: recordGroups.get("chintz-kalamkari")!,
    };
};
