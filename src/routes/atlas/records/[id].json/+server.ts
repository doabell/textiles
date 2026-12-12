import { error, json } from "@sveltejs/kit";
import { getAtlasData } from "$lib/server/atlas";
import type { EntryGenerator, RequestHandler } from "./$types";

export const prerender = true;
export const entries: EntryGenerator = () =>
    [...getAtlasData().recordGroups.keys()].map((id) => ({ id }));

export const GET: RequestHandler = ({ params }) => {
    const records = getAtlasData().recordGroups.get(params.id);
    if (!records) error(404, "Textile unavailable");
    return json(records);
};
