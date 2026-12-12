export const designFeels = [
    { id: "editorial", label: "Editorial", detail: "Expanding samples" },
    { id: "gallery", label: "Gallery", detail: "Plate grid" },
    { id: "immersive", label: "Immersive", detail: "Single artwork" },
    { id: "studio", label: "Studio", detail: "Swatch index" },
] as const;

export type DesignFeel = (typeof designFeels)[number]["id"];
export const defaultFeel: DesignFeel = "editorial";
export const feelStorageKey = "textiles-feel";
export function resolveFeel(value: string | null | undefined): DesignFeel | undefined {
    if (value === "folio") return "studio";
    return designFeels.find((feel) => feel.id === value)?.id;
}
