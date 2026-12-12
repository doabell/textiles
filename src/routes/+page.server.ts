import { getAtlasData } from "$lib/server/atlas";
import { atlasRoutes, atlasYearCounts, atlasYears } from "$lib/utils/atlas";
import { imageSize } from "$lib/utils/image-size";
import type { PageServerLoad } from "./$types";

// Use the same catalogue items and record groups as Atlas. Only ship summaries here.
const plates = [
    ["chintz-kalamkari", "gallery-01.jpg"],
    ["gingham", "gallery-03.jpeg"],
    ["muslin", "gallery-02.jpg"],
    ["patola", "gallery-02.jpg"],
    ["nickanees", "gallery-01.jpg"],
];

export const load: PageServerLoad = () => {
    const { entries, recordGroups } = getAtlasData();
    const all = recordGroups.get("all")!;
    const years = atlasYears(all);
    const samples = plates.map(([id, file]) => {
        const entry = entries.find((item) => item.id === id);
        const image = entry?.images.find((item) => item.image === `/textile-media/${id}/${file}`);
        if (!entry?.glossary || !image) throw new Error("Missing glossary plate for " + id);
        const records = recordGroups.get(id)!;
        const counts = atlasYearCounts(records);
        return {
            id,
            name: entry.name,
            image,
            dimensions: imageSize(image.image),
            records: records.length,
            routes: atlasRoutes(records).length,
            years: years.map((year) => ({ year, count: counts.get(year) ?? 0 })),
        };
    });
    const glossary = entries.flatMap((entry) =>
        entry.glossary
            ? [
                  {
                      id: entry.id,
                      name: entry.name,
                      image: entry.glossary.image,
                      dimensions: imageSize(entry.glossary.image),
                  },
              ]
            : [],
    );
    return { samples, glossary, records: all.length, textiles: entries.length };
};
