<script lang="ts">
    import { onMount, untrack, tick } from "svelte";
    import { afterNavigate, replaceState } from "$app/navigation";
    import { page } from "$app/state";
    import {
        ArrowUpRight,
        SlidersHorizontal,
        ArrowRight,
        ChevronLeft,
        ChevronRight,
        Grid2X2,
        X,
        Plus,
        Download,
        BookOpen,
        Search,
        Rows3,
        Pin,
    } from "@lucide/svelte";
    import AtlasIndex from "$lib/components/AtlasIndex.svelte";
    import AtlasData from "$lib/components/AtlasData.svelte";
    import AtlasLedger from "$lib/components/AtlasLedger.svelte";
    import AtlasImages, { imagesPerPage } from "$lib/components/AtlasImages.svelte";
    import AtlasImageDetails from "$lib/components/AtlasImageDetails.svelte";
    import AtlasFacets from "$lib/components/AtlasFacets.svelte";
    import AtlasCompare from "$lib/components/AtlasCompare.svelte";
    import {
        atlasFields,
        atlasUrl,
        cleanFilters,
        cleanRoute,
        routeLabel,
        cleanYear,
        matchesYear,
        yearBounds,
        filterAttributes,
        filterScope,
        readComparisons,
        scopeKey,
        type AtlasFilters,
        type AtlasScope,
        type AtlasField,
    } from "$lib/utils/atlas-selection";
    import AtlasStage from "$lib/components/AtlasStage.svelte";
    import AtlasTimeline from "$lib/components/AtlasTimeline.svelte";
    import TradeRecordCard from "$lib/components/TradeRecordCard.svelte";
    import ReferencedText from "$lib/components/ReferencedText.svelte";
    import {
        type AtlasEntry,
        atlasRouteId,
        atlasRoutes,
        atlasYearCounts,
        atlasRouteYears,
        atlasOverview,
        recordsCsv,
        normalize,
        searchAtlasImages,
    } from "$lib/utils/atlas";
    import { imageSize } from "$lib/utils/image-size";
    import { downloadBlob, exportFilename } from "$lib/utils/download";
    import type { TradeRecord } from "$lib/server/trade";
    import type { PageData } from "./$types";

    let { data }: { data: PageData } = $props();
    // svelte-ignore state_referenced_locally
    let recordsCache = $state.raw<TradeRecord[]>($state.snapshot(data.records));
    let pinsRestored = $state(false);
    let filters = $state<AtlasFilters>({});
    let field = $state<AtlasField>("color");
    let comparisons = $state<AtlasScope[]>([]);
    let comparisonsReady = $state(false);
    let failedComparisons = $state.raw<AtlasScope[] | null>(null);
    let comparisonRestoreVersion = 0;
    let recordOverride = $state<TradeRecord[] | null>(null);
    let recordScopeLabel = $state("");
    let yearAnchor = $state<number | null>(null);
    let entryId = $state("chintz-kalamkari");
    let company = $state("");
    let year = $state("all");
    let byYear = $state(false);
    let routeId = $state("");
    let hoveredRoute = $state("");
    let imageIndex = $state(0);
    let imageSearch = $state("");
    let imagePage = $state(0);
    let imageBrowseSession = $state(false);
    let panel = $state<
        "index" | "image" | "images" | "records" | "context" | "pins" | "filters" | "compare" | null
    >(null);
    let indexSearch = $state("");
    let indexOrder = $state("index");
    let indexAvailability = $state("all");
    let dialog = $state<HTMLDialogElement>();
    let comparisonReturn = $state.raw<{ trigger: HTMLElement | null; scroll: number } | null>(null);
    let comparisonPreview = $state.raw<{ entry: AtlasEntry; index: number } | null>(null);
    const backLabel = $derived(
        comparisonReturn
            ? "Back to comparison"
            : panel === "image" && imageBrowseSession
              ? "Back to results"
              : "",
    );
    let recordSearch = $state("");
    let pinnedIds = $state<number[]>([]);
    let zoom = $state(1);
    let viewportWidth = $state(1200);
    let viewportHeight = $state(800);
    let annotation = $state<number | null>(null);
    let hydrated = $state(false);
    let noteReturns = $state<Record<number, string>>({});
    const format = (value: number) => value.toLocaleString("en");

    const recordMap = $derived(new Map(recordsCache.map((record) => [record.id, record])));
    const overview = $derived(atlasOverview(data.entries));
    const entries = $derived([overview, ...data.entries]);
    const active = $derived(entries.find((entry) => entry.id === entryId) ?? data.entries[0]);
    const activeIndex = $derived(data.entries.indexOf(active));
    const activeImage = $derived(active.images[imageIndex] ?? active.images[0]);
    // A comparison preview must never replace the active textile, URL or record filters.
    const viewerImage = $derived(
        comparisonPreview ? comparisonPreview.entry.images[comparisonPreview.index] : activeImage,
    );
    const inspectionImages = $derived(
        comparisonPreview?.entry.images ??
            (imageBrowseSession ? searchAtlasImages(active.images, imageSearch) : active.images),
    );
    const inspectionIndex = $derived(
        Math.max(
            0,
            inspectionImages.findIndex((image) => image.id === viewerImage?.id),
        ),
    );
    const imageDimensions = $derived(imageSize(viewerImage?.image ?? ""));
    const imageWidth = $derived(
        Math.min(
            imageDimensions.width ?? 1000,
            Math.min(1200, viewportWidth) - 96,
            viewportHeight * 0.56 * ((imageDimensions.width ?? 1) / (imageDimensions.height ?? 1)),
        ),
    );
    const baseRecords = $derived(active.recordIds.map((id) => recordMap.get(id)!).filter(Boolean));
    const companyRecords = $derived(
        baseRecords.filter((record) => !company || record.company === company),
    );
    const attributeRecords = $derived(filterAttributes(companyRecords, filters));
    const facetRecords = $derived(
        companyRecords.filter(
            (record) =>
                matchesYear(record.year, year) && (!routeId || atlasRouteId(record) === routeId),
        ),
    );
    const filterCount = $derived(
        atlasFields.reduce((count, field) => count + (filters[field.key]?.length ?? 0), 0),
    );
    const currentScope = $derived<AtlasScope>({
        id: active.id,
        company,
        year,
        route: routeId,
        image: activeImage?.id ?? "",
        filters,
    });
    const selectionSaved = $derived(
        comparisons.some((scope) => scopeKey(scope) === scopeKey(currentScope)),
    );
    const comparisonItems = $derived(
        comparisons.map((scope) => {
            const entry = entries.find((item) => item.id === scope.id)!;
            return {
                scope,
                entry,
                records: filterScope(
                    entry.recordIds.map((id) => recordMap.get(id)!).filter(Boolean),
                    scope,
                ),
            };
        }),
    );
    const allYears = $derived(data.years);
    const datedRecords = $derived(
        attributeRecords.filter((record) => matchesYear(record.year, year)),
    );
    const routes = $derived(atlasRoutes(datedRecords));
    const matrix = $derived(byYear ? atlasRouteYears(attributeRecords, allYears) : null);
    const currentRoute = $derived(routes.find((route) => route.id === routeId));
    const filtered = $derived(
        datedRecords.filter((record) => !routeId || atlasRouteId(record) === routeId),
    );
    const yearRecords = $derived(
        attributeRecords.filter((record) => !routeId || atlasRouteId(record) === routeId),
    );
    const years = $derived.by(() => {
        const groups = atlasYearCounts(yearRecords);
        return [
            ...allYears.map((value) => ({
                value: String(value),
                count: groups.get(value) ?? 0,
            })),
            ...(baseRecords.some((record) => record.year === null)
                ? [{ value: "unknown", count: groups.get(null) ?? 0 }]
                : []),
        ];
    });
    const period = $derived.by(() => {
        const dates = baseRecords.flatMap((record) => (record.year === null ? [] : [record.year]));
        return dates.length ? Math.min(...dates) + "–" + Math.max(...dates) : "";
    });
    // Build searchable text only when needed; immutable records stay outside deep proxies.
    const recordSearchIndex = $derived(
        new Map(
            recordsCache.map((record) => [record.id, normalize(Object.values(record).join(" "))]),
        ),
    );
    const inspected = $derived.by(() => {
        const records = recordOverride ?? filtered;
        const query = normalize(recordSearch);
        if (!query) return records;
        return records.filter((record) => recordSearchIndex.get(record.id)?.includes(query));
    });
    const pinned = $derived(pinnedIds.map((id) => recordMap.get(id)).filter((record) => !!record));
    $effect(() => {
        viewerImage;
        zoom = 1;
        annotation = null;
    });
    $effect(() => {
        if (!hydrated) return;
        const { href, pathname } = window.location;
        if (pathname !== untrack(() => page.url.pathname)) return;
        const url = atlasUrl(
            href,
            currentScope,
            byYear,
            comparisonsReady ? comparisons : undefined,
        );
        if (url.href === href) return;
        replaceState(
            url,
            untrack(() => page.state),
        );
    });
    $effect(() => {
        if (!pinsRestored) return;
        try {
            localStorage.setItem("trade-atlas-pins", JSON.stringify(pinnedIds));
        } catch {
            /* Storage is optional. */
        }
    });

    $effect(() => {
        if (!comparisonsReady) return;
        try {
            localStorage.setItem("trade-atlas-comparisons", JSON.stringify(comparisons));
        } catch {
            /* Storage is optional. */
        }
    });

    type AtlasNavigation = {
        id: string;
        company: string;
        year: string;
        route: string;
        image?: string;
        filters?: AtlasFilters;
        close: boolean;
    };
    let loading = $state(false);
    let loadFailed = $state(false);
    let pendingNavigation = $state<AtlasNavigation | null>(null);
    let navigationNumber = 0;
    const loadedEntries = new Set(["chintz-kalamkari"]);
    const pendingLoads = new Map<string, Promise<void>>();

    async function fetchRecords(file: string): Promise<TradeRecord[]> {
        const response = await fetch("/atlas/records/" + encodeURIComponent(file) + ".json");
        if (!response.ok) throw new Error("Records unavailable");
        return response.json();
    }

    async function ensureEntry(id: string) {
        if (loadedEntries.has(id)) return;
        if (!pendingLoads.has(id)) {
            const request = (async () => {
                const records =
                    id === "all"
                        ? (await Promise.all(data.allRecordParts.map(fetchRecords))).flat()
                        : await fetchRecords(id);
                const expected = entries.find((entry) => entry.id === id)!.recordIds;
                const expectedIds = new Set(expected);
                if (
                    records.length !== expected.length ||
                    records.some((record) => !expectedIds.has(record.id)) ||
                    new Set(records.map((record) => record.id)).size !== expected.length
                )
                    throw new Error("Invalid records");
                const existing = new Set(recordsCache.map((record) => record.id));
                recordsCache = [
                    ...recordsCache,
                    ...records.filter((record) => !existing.has(record.id)),
                ];
                loadedEntries.add(id);
                if (id === "all") for (const entry of data.entries) loadedEntries.add(entry.id);
            })().finally(() => pendingLoads.delete(id));
            pendingLoads.set(id, request);
        }
        await pendingLoads.get(id);
    }

    async function navigate(next: AtlasNavigation) {
        recordOverride = null;
        recordScopeLabel = "";
        const request = ++navigationNumber;
        pendingNavigation = next;
        loading = true;
        loadFailed = false;
        hydrated = false;
        try {
            await ensureEntry(next.id);
            if (request !== navigationNumber) return;
            if (entryId !== next.id) {
                field = next.id === "all" ? "textile" : "color";
                imageSearch = "";
                imagePage = 0;
            }
            imageBrowseSession = false;
            entryId = next.id;
            company = next.company;
            year = cleanYear(next.year);
            yearAnchor = yearBounds(year)?.[0] ?? null;
            filters = cleanFilters(next.filters);
            routeId = cleanRoute(next.route);
            const images = entries.find((entry) => entry.id === next.id)!.images;
            imageIndex = Math.max(
                0,
                images.findIndex((image) => image.id === next.image),
            );
            hoveredRoute = "";
            recordSearch = "";

            if (next.close) closePanel();
            hydrated = true;
        } catch {
            if (request === navigationNumber) loadFailed = true;
        } finally {
            if (request === navigationNumber) loading = false;
        }
    }

    function parseJson(value: string | null) {
        try {
            return value ? JSON.parse(value) : null;
        } catch {
            return null;
        }
    }
    async function restoreComparisons(restored: AtlasScope[]) {
        const version = ++comparisonRestoreVersion;
        comparisonsReady = false;
        failedComparisons = null;
        try {
            await Promise.all(restored.map((scope) => ensureEntry(scope.id)));
            if (version !== comparisonRestoreVersion) return;
            comparisons = restored;
            comparisonsReady = true;
        } catch {
            if (version === comparisonRestoreVersion) failedComparisons = restored;
        }
    }
    afterNavigate(() => {
        // Only read a completed Atlas navigation. Back can lead to an entirely different page.
        if (page.route.id !== "/atlas") return;
        const params = new URL(window.location.href).searchParams;
        byYear = params.get("view") === "years";
        const entry = entries.find((item) => item.id === params.get("textile"));
        const nextCompany = params.get("company") ?? "";
        let saved = parseJson(params.get("compare"));
        if (!params.has("compare")) {
            saved = comparisons;
            try {
                saved = parseJson(localStorage.getItem("trade-atlas-comparisons")) ?? comparisons;
            } catch {
                /* Optional storage. */
            }
        }
        const restored = readComparisons(saved, new Set(entries.map((item) => item.id)));
        void navigate({
            id: entry?.id ?? "chintz-kalamkari",
            company: ["VOC", "WIC", "Unknown"].includes(nextCompany) ? nextCompany : "",
            year: cleanYear(params.get("year")),
            route: params.get("route") ?? "",
            image: params.get("image") ?? "",
            filters: cleanFilters(parseJson(params.get("filters"))),
            close: false,
        });
        void restoreComparisons(restored);
    });
    onMount(() => {
        async function restorePins() {
            try {
                const saved: unknown = JSON.parse(localStorage.getItem("trade-atlas-pins") ?? "[]");
                if (Array.isArray(saved)) {
                    const locations = new Map(
                        data.entries.flatMap((entry) =>
                            entry.recordIds.map((id) => [id, entry.id] as const),
                        ),
                    );
                    const ids = [
                        ...new Set(
                            saved.filter(
                                (id): id is number => typeof id === "number" && locations.has(id),
                            ),
                        ),
                    ].slice(0, 4);
                    await Promise.all(ids.map((id) => ensureEntry(locations.get(id)!)));
                    pinnedIds = [...new Set([...pinnedIds, ...ids])].slice(0, 4);
                }
            } catch {
                return;
            }
            pinsRestored = true;
        }
        void restorePins();
    });
    function chooseEntry(id: string) {
        void navigate({ id, company, year, route: routeId, filters, close: true });
    }
    function stepEntry(delta: number) {
        const entry =
            data.entries[
                activeIndex < 0
                    ? delta > 0
                        ? 0
                        : data.entries.length - 1
                    : (activeIndex + delta + data.entries.length) % data.entries.length
            ];
        chooseEntry(entry.id);
    }
    function stepImage(delta: number) {
        if (!inspectionImages.length) return;
        const index = (inspectionIndex + delta + inspectionImages.length) % inspectionImages.length;
        if (comparisonPreview) {
            comparisonPreview = { ...comparisonPreview, index };
            return;
        }
        imageIndex = active.images.findIndex((image) => image.id === inspectionImages[index].id);
        if (imageBrowseSession) imagePage = Math.floor(index / imagesPerPage);
    }
    function chooseRoute(id: string) {
        routeId = routeId === id ? "" : id;
    }
    function chooseCell(id: string, date: string) {
        const clear = routeId === id && year === date;
        routeId = clear ? "" : id;
        year = clear ? "all" : date;
        yearAnchor = yearBounds(year)?.[0] ?? null;
    }
    function reset() {
        company = "";
        filters = {};
        year = "all";
        yearAnchor = null;
        routeId = "";
        recordSearch = "";
    }
    function togglePin(id: number) {
        pinsRestored = true;
        if (pinnedIds.includes(id)) pinnedIds = pinnedIds.filter((item) => item !== id);
        else if (pinnedIds.length < 4) pinnedIds = [...pinnedIds, id];
    }
    function exportRecords(pins = false) {
        const records = pins ? pinned : inspected;
        downloadBlob(
            new Blob([recordsCsv(records)], { type: "text/csv;charset=utf-8" }),
            exportFilename(
                "atlas",
                pins
                    ? ["pins", ...pinnedIds]
                    : recordOverride
                      ? ["selection", recordScopeLabel, recordSearch]
                      : [
                            active.name,
                            company,
                            year,
                            JSON.stringify(cleanFilters(filters)),
                            currentRoute?.origin ?? "",
                            currentRoute?.destination ?? "",
                            recordSearch,
                        ],
                "csv",
            ),
        );
    }
    function openRecords() {
        recordOverride = null;
        recordScopeLabel = "";
        recordSearch = "";

        panel = "records";
    }
    function toggleFilter(key: AtlasField, value: string) {
        const values = filters[key] ?? [];
        filters = {
            ...filters,
            [key]: values.includes(value)
                ? values.filter((item) => item !== value)
                : [...values, value],
        };
    }
    function openRelated(field: AtlasField, value: string) {
        void navigate({
            id: "all",
            company: "",
            year: "all",
            route: "",
            filters: { [field]: [value] },
            close: true,
        });
    }
    async function openImage(id: string) {
        imageBrowseSession = true;
        imageIndex = Math.max(
            0,
            active.images.findIndex((image) => image.id === id),
        );
        await showDetail("image");
    }
    async function openIndex() {
        panel = "index";
        await tick();
        document.getElementById("atlas-search")?.focus({ preventScroll: true });
    }
    async function openImageBrowser() {
        const returning = panel === "image" && imageBrowseSession;
        if (panel === "image" && !returning) {
            imageSearch = "";
            imagePage = Math.floor(imageIndex / imagesPerPage);
        }
        imageBrowseSession = false;
        panel = "images";
        await tick();
        if (!dialog) return;
        if (returning) {
            const selected = dialog.querySelector<HTMLButtonElement>(
                '.image-grid [aria-current="true"]',
            );
            if (selected) {
                selected.focus({ preventScroll: true });
                selected.scrollIntoView({ block: "center", behavior: "instant" });
                return;
            }
        }
        dialog.scrollTop = 0;
        document.getElementById("image-search")?.focus({ preventScroll: true });
    }
    function openImageTextile() {
        const entry = data.entries.find((item) =>
            item.images.some((image) => image.id === viewerImage?.id),
        );
        if (entry)
            void navigate({
                id: entry.id,
                company,
                year,
                route: routeId,
                filters,
                image: viewerImage?.id,
                close: true,
            });
    }
    function removeFilter(field: AtlasField, value: string) {
        filters = { ...filters, [field]: filters[field]?.filter((item) => item !== value) ?? [] };
    }
    function selectYear(value: string, extend = false) {
        const date = Number(value);
        if (extend && yearAnchor !== null && Number.isFinite(date)) {
            year = cleanYear(yearAnchor + "-" + date);
        } else {
            year = year === value ? "all" : value;
            yearAnchor = Number.isFinite(date) ? date : null;
        }
    }
    function addComparison() {
        if (!comparisonsReady || comparisons.length >= 3 || selectionSaved) return;
        comparisons = [...comparisons, $state.snapshot(currentScope)];
    }
    function removeComparison(index: number) {
        comparisons = comparisons.filter((_, i) => i !== index);
        if (!comparisons.length) closePanel();
    }
    function openSelection(scope: AtlasScope) {
        void navigate({ ...scope, close: true });
    }
    function inspectSelectionImage(scope: AtlasScope) {
        const entry = entries.find((item) => item.id === scope.id);
        if (!entry?.images.length) return;
        comparisonPreview = {
            entry,
            index: Math.max(
                0,
                entry.images.findIndex((image) => image.id === scope.image),
            ),
        };
        void showDetail("image");
    }
    function openComparisonRecords(records: TradeRecord[], label: string) {
        recordOverride = records;
        recordScopeLabel = label;
        recordSearch = "";
        void showDetail("records");
    }
    async function showDetail(detail: "records" | "image") {
        if (panel === "compare" && dialog) {
            comparisonReturn = {
                trigger:
                    document.activeElement instanceof HTMLElement ? document.activeElement : null,
                scroll: dialog.scrollTop,
            };
        }
        panel = detail;
        await tick();
        if (!dialog) return;
        dialog.scrollTop = 0;
        dialog.querySelector<HTMLButtonElement>(".back, .close")?.focus({ preventScroll: true });
    }
    function closePanel() {
        panel = null;
        comparisonReturn = null;
        comparisonPreview = null;
        imageBrowseSession = false;
    }
    async function goBack() {
        if (!comparisonReturn) {
            await openImageBrowser();
            return;
        }
        const { trigger, scroll } = comparisonReturn;
        comparisonReturn = null;
        comparisonPreview = null;
        recordOverride = null;
        recordScopeLabel = "";
        panel = "compare";
        await tick();
        if (!dialog) return;
        dialog.scrollTop = scroll;
        if (trigger && dialog.contains(trigger)) trigger.focus({ preventScroll: true });
        else dialog.querySelector<HTMLButtonElement>(".close")?.focus();
    }
    function exportSelection(item: {
        scope: AtlasScope;
        entry: { name: string };
        records: TradeRecord[];
    }) {
        downloadBlob(
            new Blob([recordsCsv(item.records)], { type: "text/csv;charset=utf-8" }),
            exportFilename(
                "atlas",
                [
                    item.entry.name,
                    item.scope.company,
                    item.scope.year,
                    item.scope.route,
                    JSON.stringify(cleanFilters(item.scope.filters)),
                ],
                "csv",
            ),
        );
    }
    function openRecordTextile(record: TradeRecord) {
        const entry = data.entries.find((item) => item.recordIds.includes(record.id));
        if (!entry) return;
        void navigate({
            id: entry.id,
            company: record.company,
            year: String(record.year ?? "unknown"),
            route: atlasRouteId(record),
            filters: {},
            close: true,
        });
    }

    function modal(node: HTMLDialogElement) {
        const previous = document.activeElement as HTMLElement | null;
        const overflow = document.body.style.overflow;
        node.showModal();
        document.body.style.overflow = "hidden";
        return {
            destroy() {
                node.close();
                document.body.style.overflow = overflow;
                if (previous?.isConnected) previous.focus({ preventScroll: true });
            },
        };
    }
    async function followNote(number: number, reference: string) {
        noteReturns = { ...noteReturns, [number]: reference };
        await tick();
        document.getElementById("note-atlas-" + active.id + "-" + number)?.focus();
    }
</script>

<svelte:window bind:innerWidth={viewportWidth} bind:innerHeight={viewportHeight} />
<svelte:head>
    <title>{active.name} | Atlas | Dutch Textile Trade</title>
    <meta name="description" content="Textiles, images and trade records" />
</svelte:head>

{#snippet appliedFilters()}
    {#if company || filterCount || routeId || year !== "all"}
        <div class="filter-strip" role="group" aria-label="Applied filters">
            {#if !loading && !filtered.length && baseRecords.length}
                <strong role="status">No matching records</strong>
            {/if}
            {#if company}<button type="button" onclick={() => (company = "")}
                    >{company}<X size={12} /></button
                >{/if}
            {#if year !== "all"}<button
                    type="button"
                    onclick={() => {
                        year = "all";
                        yearAnchor = null;
                    }}
                    >{year === "unknown" ? "Undated" : year.replace("-", "–")}<X
                        size={12}
                    /></button
                >{/if}
            {#if routeId}<button type="button" onclick={() => (routeId = "")}
                    >{routeLabel(routeId)}<X size={12} /></button
                >{/if}
            {#each atlasFields as field}{#each filters[field.key] ?? [] as value}
                    <button type="button" onclick={() => removeFilter(field.key, value)}
                        ><span>{field.label}</span>{value || "Not recorded"}<X size={12} /></button
                    >
                {/each}{/each}
            <button type="button" class="reset" onclick={reset}>Clear all</button>
        </div>
    {/if}
{/snippet}

<div class="atlas">
    <div class="atlas-bar">
        <a
            class="atlas-home"
            href="/atlas/?textile=all"
            onclick={(event) => {
                if (
                    event.button === 0 &&
                    !event.metaKey &&
                    !event.ctrlKey &&
                    !event.shiftKey &&
                    !event.altKey
                ) {
                    event.preventDefault();
                    chooseEntry("all");
                }
            }}>All textiles</a
        >
        <button type="button" class="index-trigger" onclick={openIndex}
            ><Search size={15} aria-hidden="true" />Find textile
            <span>{format(data.entries.length)}</span></button
        >
        <div class="entry-navigation">
            <span
                >{activeIndex < 0 ? "All" : String(activeIndex + 1).padStart(2, "0")} / {data
                    .entries.length}</span
            >
            <button type="button" aria-label="Previous textile" onclick={() => stepEntry(-1)}
                ><ChevronLeft size={17} /></button
            >
            <button type="button" aria-label="Next textile" onclick={() => stepEntry(1)}
                ><ChevronRight size={17} /></button
            >
        </div>
        {#if comparisons.length}
            <button class="compare-trigger" type="button" onclick={() => (panel = "compare")}>
                Compare <span>{comparisons.length}</span>
            </button>
        {/if}
        <button
            type="button"
            class="pin-trigger"
            onclick={() => (panel = "pins")}
            aria-label={"Pinned records " + pinnedIds.length}
            ><Pin size={15} /><span>{pinnedIds.length}</span></button
        >
    </div>

    <header class="atlas-heading">
        <div class="textile-heading">
            <h1 class:long-name={active.name.length > 25}>{active.name}</h1>
            {#if period}<span class="period">{period}</span>{/if}
        </div>
        <button type="button" class="record-total" onclick={openRecords}>
            <strong aria-live="polite">{format(filtered.length)}</strong>
            <span>Records <ArrowUpRight size={15} aria-hidden="true" /></span>
        </button>
    </header>

    <div class="selection-tools">
        <div class="company-switch" role="group" aria-label="Company">
            {#each ["", "VOC", "WIC", ...(baseRecords.some((record) => record.company === "Unknown") ? ["Unknown"] : [])] as value}
                <button
                    type="button"
                    aria-pressed={company === value}
                    onclick={() => (company = value)}>{value || "All"}</button
                >
            {/each}
        </div>
        <button type="button" class="filter-trigger" onclick={() => (panel = "filters")}
            ><SlidersHorizontal size={15} />Filter records {#if filterCount}<span
                    >{filterCount}</span
                >{/if}</button
        >
        {#if active.glossary}<button
                type="button"
                class="context-trigger"
                onclick={() => (panel = "context")}><BookOpen size={15} />Context</button
            >{/if}
        <button
            type="button"
            class="save-trigger"
            disabled={!comparisonsReady || comparisons.length >= 3 || selectionSaved}
            onclick={addComparison}
            ><Plus size={15} />{selectionSaved ? "Saved" : "Save selection"}
            <span>{comparisons.length} / 3</span></button
        >
    </div>

    {@render appliedFilters()}
    {#if failedComparisons}<div class="load-status" role="alert">
            Comparisons unavailable <button
                type="button"
                onclick={() => failedComparisons && restoreComparisons(failedComparisons)}
                >Retry</button
            >
        </div>{/if}
    {#if loading}<div class="load-status" role="status">Loading</div>{:else if loadFailed}<div
            class="load-status"
            role="alert"
        >
            Unable to load <button
                type="button"
                onclick={() => pendingNavigation && navigate(pendingNavigation)}>Retry</button
            >
        </div>{/if}

    <div class="workspace" aria-busy={loading}>
        <AtlasStage
            entry={active}
            bind:imageIndex
            {routes}
            {matrix}
            {year}
            onview={(showYears) => (byYear = showYears)}
            oncell={chooseCell}
            onrecords={openRecords}
            selected={routeId}
            bind:hovered={hoveredRoute}
            onroute={chooseRoute}
            onimage={() => {
                imageBrowseSession = false;
                panel = "image";
            }}
            onbrowse={openImageBrowser}
        />
        <AtlasTimeline
            {years}
            value={year}
            anchor={yearAnchor}
            recordCount={filtered.length}
            onrecords={openRecords}
            onfilters={() => (panel = "filters")}
            onselect={selectYear}
            onclear={() => {
                year = "all";
                yearAnchor = null;
            }}
            onrange={(from, to) => {
                year = cleanYear(from + "-" + to);
                yearAnchor = from;
            }}
        />
        <AtlasData
            records={filtered}
            {facetRecords}
            {filters}
            bind:field
            ontoggle={toggleFilter}
            onbrowse={() => (panel = "filters")}
            onrecords={openComparisonRecords}
        />
    </div>

    {#if comparisonItems.length}
        <section class="selection-tray" aria-label="Saved selections">
            <header>
                <h2>Selections <span>{comparisons.length} / 3</span></h2>
                <button type="button" onclick={() => (panel = "compare")}
                    >Compare <ArrowUpRight size={17} /></button
                >
            </header>
            <div class="saved-selections">
                {#each comparisonItems as item, index}
                    {@const savedImage =
                        item.entry.images.find((image) => image.id === item.scope.image) ??
                        item.entry.images[0]}
                    <article class:current={scopeKey(item.scope) === scopeKey(currentScope)}>
                        <button
                            type="button"
                            class="saved-selection"
                            onclick={() => openSelection(item.scope)}
                            aria-label={"Open " + item.entry.name}
                        >
                            <span class="selection-art"
                                >{#if savedImage}<img
                                        src={savedImage.thumbnail}
                                        alt=""
                                        loading="lazy"
                                    />{:else}<Rows3 size={21} strokeWidth={1} />{/if}</span
                            >
                            <span class="selection-text"
                                ><strong>{item.entry.name}</strong><span
                                    >{item.scope.company || "All"} · {item.scope.year === "all"
                                        ? "All years"
                                        : item.scope.year === "unknown"
                                          ? "Undated"
                                          : item.scope.year.replace("-", "–")}</span
                                ></span
                            >
                            <span class="selection-count"
                                >{format(item.records.length)}<small>Records</small></span
                            >
                        </button>
                        <button
                            type="button"
                            class="remove-selection"
                            aria-label="Remove selection"
                            onclick={() => removeComparison(index)}><X size={14} /></button
                        >
                    </article>
                {/each}
            </div>
        </section>
    {/if}
</div>

{#if panel}
    <dialog
        bind:this={dialog}
        class="atlas-dialog"
        class:image-dialog={panel === "image"}
        class:index-dialog={panel === "index" || panel === "images"}
        class:records-dialog={panel === "records"}
        class:compare-dialog={panel === "compare"}
        class:filter-dialog={panel === "filters"}
        aria-label={panel === "filters"
            ? "Filter records"
            : panel === "compare"
              ? "Compare"
              : panel === "index"
                ? "Textiles"
                : panel === "context"
                  ? "Context"
                  : panel === "pins"
                    ? "Pinned records"
                    : panel === "records"
                      ? "Records"
                      : panel === "images"
                        ? "Collection images"
                        : "Collection image"}
        use:modal
        oncancel={(event) => {
            event.preventDefault();
            if (backLabel) void goBack();
            else closePanel();
        }}
    >
        <header class="dialog-bar">
            {#if backLabel}
                <button type="button" class="back" onclick={goBack}>
                    <ChevronLeft size={17} />{backLabel}
                </button>
            {/if}
            <h2 class:detail-title={!!backLabel}>
                {panel === "filters"
                    ? "Filter records"
                    : panel === "compare"
                      ? "Compare"
                      : panel === "index"
                        ? "Textiles"
                        : panel === "context"
                          ? active.name
                          : panel === "pins"
                            ? "Pinned"
                            : panel === "records"
                              ? "Records"
                              : panel === "images"
                                ? "Collection images"
                                : "Collection image"}
            </h2>
            {#if loading}<span class="dialog-status" role="status">Loading</span>{/if}
            {#if panel === "records" || panel === "pins"}
                <button
                    type="button"
                    class="icon-label"
                    onclick={() => exportRecords(panel === "pins")}
                    disabled={panel === "pins" ? !pinned.length : !inspected.length}
                    ><Download size={17} /> CSV</button
                >
            {/if}
            <button type="button" class="close" aria-label="Close" onclick={closePanel}
                ><X size={23} /></button
            >
        </header>

        {#if loadFailed}<div class="load-status" role="alert">
                Unable to load <button
                    type="button"
                    onclick={() => pendingNavigation && navigate(pendingNavigation)}>Retry</button
                >
            </div>{/if}
        {#if panel === "compare" || comparisonReturn}
            <div hidden={panel !== "compare"}>
                <AtlasCompare
                    items={comparisonItems}
                    onremove={removeComparison}
                    onopen={openSelection}
                    onimage={inspectSelectionImage}
                    onrecords={openComparisonRecords}
                    onexport={exportSelection}
                />
            </div>
        {/if}
        {#if panel === "filters"}
            {@render appliedFilters()}
            <AtlasFacets records={facetRecords} bind:filters bind:field ondone={closePanel} />
        {:else if panel === "index"}
            <AtlasIndex
                entries={data.entries}
                {overview}
                active={active.id}
                bind:search={indexSearch}
                bind:order={indexOrder}
                bind:availability={indexAvailability}
                onselect={chooseEntry}
            />
        {:else if panel === "images"}
            <AtlasImages
                images={active.images}
                selected={activeImage?.id ?? ""}
                bind:search={imageSearch}
                bind:page={imagePage}
                onopen={openImage}
            />
        {:else if panel === "image" && viewerImage}
            <div class="image-workspace">
                <div class="image-tools">
                    <button
                        type="button"
                        aria-label="Previous image"
                        disabled={inspectionImages.length < 2}
                        onclick={() => stepImage(-1)}><ChevronLeft size={20} /></button
                    >
                    {#if comparisonPreview}
                        <span class="preview-count"
                            >{inspectionIndex + 1} / {inspectionImages.length}</span
                        >
                    {:else}
                        <button
                            type="button"
                            class="image-browser"
                            aria-label="Browse images"
                            onclick={openImageBrowser}
                            ><Grid2X2 size={16} />{inspectionIndex + 1} / {inspectionImages.length}</button
                        >{/if}
                    <button
                        type="button"
                        aria-label="Next image"
                        disabled={inspectionImages.length < 2}
                        onclick={() => stepImage(1)}><ChevronRight size={20} /></button
                    >
                    <label
                        >Zoom <input
                            type="range"
                            min="1"
                            max="3"
                            step=".25"
                            bind:value={zoom}
                        /></label
                    >
                    <a href={viewerImage.image} target="_blank" rel="noreferrer"
                        >Original <ArrowUpRight size={14} /></a
                    >
                </div>
                <!-- svelte-ignore a11y_no_noninteractive_tabindex (Scrollable image supports keyboard panning.) -->
                <div class="image-scroll" tabindex="0" role="region" aria-label="Image">
                    <div class="annotation-image" style:width={zoom * imageWidth + "px"}>
                        <img src={viewerImage.image} alt={viewerImage.title} />
                        {#each viewerImage.annotations as note}
                            <button
                                type="button"
                                class="annotation"
                                class:selected={annotation === note.number}
                                style:left={note.left + "%"}
                                style:top={note.top + "%"}
                                style:width={note.width + "%"}
                                style:height={note.height + "%"}
                                aria-label={"Annotation " + note.number}
                                aria-pressed={annotation === note.number}
                                onclick={() =>
                                    (annotation = annotation === note.number ? null : note.number)}
                                ><span>{note.number}</span></button
                            >
                        {/each}
                    </div>
                </div>
                <div class="image-details">
                    <AtlasImageDetails image={viewerImage} {annotation} />
                    {#if (comparisonPreview?.entry ?? active).id === "all"}<button
                            type="button"
                            class="image-textile"
                            onclick={openImageTextile}
                            >Open textile <ArrowUpRight size={15} /></button
                        >{/if}
                </div>
            </div>
        {:else if panel === "context" && active.glossary}
            <div class="context-reader">
                <p class="definition">{active.glossary.definition}</p>
                {#each active.glossary.essay as paragraph, index}
                    <p>
                        <ReferencedText
                            text={paragraph}
                            scope={"atlas-" + active.id}
                            section={"essay-" + index}
                            noteCount={active.glossary.footnotes.length}
                            onfollow={followNote}
                        />
                    </p>
                {/each}
                {#if active.glossary.footnotes.length}<ol class="footnotes">
                        {#each active.glossary.footnotes as note, index}
                            <li id={"note-atlas-" + active.id + "-" + (index + 1)} tabindex="-1">
                                {note}
                                {#if noteReturns[index + 1]}<a
                                        href={"#" + noteReturns[index + 1]}
                                        aria-label="Back to reference">↩</a
                                    >{/if}
                            </li>
                        {/each}
                    </ol>{/if}
                <a class="source-link" href={"/textiles/" + active.glossary.slug + "/"}
                    >Full entry <ArrowUpRight size={15} /></a
                >
            </div>
        {:else if panel === "records"}
            {#if recordScopeLabel}<div class="record-scope">{recordScopeLabel}</div>{/if}
            <div class="index-search">
                <label for="record-search">Search records</label>
                <input id="record-search" type="search" bind:value={recordSearch} /><span
                    role="status">{format(inspected.length)}</span
                >
            </div>
            <AtlasLedger
                records={inspected}
                {pinnedIds}
                onpin={togglePin}
                ontextile={openRecordTextile}
                onrelated={openRelated}
            />
        {:else if panel === "pins"}
            <div class="pins-toolbar">
                <span>{pinned.length} / 4</span>
                <button type="button" disabled={!pinned.length} onclick={() => (pinnedIds = [])}
                    >Clear pins</button
                >
            </div>
            <div class="pinned-records">
                {#each pinned as record}<TradeRecordCard
                        {record}
                        pinned
                        onpin={() => togglePin(record.id)}
                        onrelated={openRelated}
                    />
                {:else}<p class="empty">No pinned records</p>{/each}
            </div>
        {/if}
    </dialog>
{/if}

<style>
    .atlas-dialog.records-dialog {
        width: min(100% - 2rem, 1500px);
    }
    .dialog-status {
        font-size: 0.8125rem;
        color: var(--ink-soft);
        margin-left: auto;
    }
    .image-tools .image-browser {
        display: inline-flex;
        width: auto;
        gap: 0.5rem;
        padding-inline: 0.6rem;
        font-size: 0.75rem;
    }
    .image-textile {
        display: inline-flex;
        align-items: center;
        gap: 0.5rem;
        min-height: 2.75rem;
        margin-top: 1rem;
        padding: 0.4rem 0;
        border: 0;
        background: transparent;
        font-size: 0.8125rem !important;
    }
    .atlas {
        --atlas-pad: clamp(1.2rem, 3vw, 3.5rem);
        padding-bottom: 0;
    }
    .atlas button,
    .atlas-dialog button {
        font: inherit;
        cursor: pointer;
        color: inherit;
        border-radius: 0;
    }
    .atlas button:disabled,
    .atlas-dialog button:disabled {
        opacity: 0.38;
        cursor: default;
    }
    .atlas-bar {
        display: flex;
        align-items: center;
        gap: 1.7rem;
        min-height: 3.25rem;
        margin-inline: var(--atlas-pad);
        border-bottom: 1px solid var(--line);
    }
    .atlas-home {
        font-family: var(--editorial-font, var(--serif));
        font-size: 1.3rem;
        text-decoration: none;
        letter-spacing: -0.025em;
        line-height: 1;
    }
    .index-trigger,
    .compare-trigger,
    .pin-trigger {
        display: flex;
        align-items: center;
        justify-content: center;
        gap: 0.6rem;
        min-height: 2.75rem;
        border: 0;
        background: transparent;
        padding: 0.3rem 0;
        font-size: 0.8125rem !important;
    }
    .atlas .compare-trigger {
        color: var(--madder);
        font-weight: 600;
    }
    .atlas-bar :is(a, button):hover {
        color: var(--madder);
    }
    .index-trigger > span,
    .pin-trigger > span {
        font-size: 0.75rem;
        color: var(--ink-soft);
        font-variant-numeric: tabular-nums;
    }
    .entry-navigation {
        display: flex;
        gap: 0.25rem;
        align-items: center;
        margin-left: auto;
    }
    .entry-navigation span {
        color: var(--ink-soft);
        font-size: 0.75rem;
        font-variant-numeric: tabular-nums;
        padding-right: 1rem;
    }
    .entry-navigation button {
        width: 2.75rem;
        height: 2.75rem;
        display: grid;
        place-items: center;
        padding: 0;
        border: 0;
        background: none;
    }
    .pin-trigger {
        border-left: 1px solid var(--line);
        padding-left: 1.5rem;
    }
    .atlas-heading {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 2rem;
        padding: 1.45rem var(--atlas-pad) 1rem;
    }
    .textile-heading {
        display: flex;
        flex-wrap: wrap;
        align-items: baseline;
        gap: 0.7rem 1.5rem;
        min-width: 0;
    }
    h1 {
        font-family: var(--editorial-font, var(--serif));
        font-weight: var(--display-weight, 400);
        font-size: clamp(3.1rem, 5vw, 6rem);
        line-height: 0.95;
        letter-spacing: -0.055em;
        margin: 0;
        text-wrap: balance;
        overflow-wrap: anywhere;
    }
    h1.long-name {
        font-size: clamp(2.5rem, 4vw, 5rem);
    }
    .period {
        font-size: 0.8125rem;
        color: var(--ink-soft);
        font-variant-numeric: tabular-nums;
        white-space: nowrap;
    }
    .record-total {
        display: grid;
        flex: 0 0 auto;
        justify-items: end;
        border: 0;
        background: none;
        padding: 0.35rem 0;
    }
    .record-total strong {
        font-family: var(--editorial-font, var(--serif));
        color: var(--madder);
        font-size: clamp(2.1rem, 3.6vw, 4.2rem);
        font-weight: var(--display-weight, 400);
        line-height: 1;
        letter-spacing: -0.05em;
        font-variant-numeric: lining-nums tabular-nums;
    }
    .record-total > span {
        display: flex;
        align-items: center;
        gap: 0.55rem;
        font-size: 0.875rem;
        padding-top: 0.1rem;
    }
    .record-total :global(svg) {
        border-bottom: 1px solid var(--line-strong);
        transition: transform 180ms;
    }
    .record-total:hover :global(svg) {
        transform: translate(2px, -2px);
    }
    .selection-tools {
        display: flex;
        align-items: center;
        gap: 1.4rem;
        padding: 0 var(--atlas-pad) 0.95rem;
        flex-wrap: wrap;
    }
    .company-switch {
        display: flex;
        border: 1px solid var(--line-strong);
        padding: 0.15rem;
    }
    .atlas .company-switch button {
        min-height: 2.3rem;
        padding: 0.25rem 1rem;
        border: 0;
        background: none;
        color: var(--ink-soft);
        font-size: 0.8125rem;
    }
    .atlas .company-switch button[aria-pressed="true"] {
        background: var(--ink);
        color: var(--paper);
    }
    .filter-trigger,
    .context-trigger,
    .save-trigger {
        display: flex;
        align-items: center;
        justify-content: center;
        gap: 0.6rem;
        min-height: 2.75rem;
        border: 0;
        background: transparent;
        padding: 0.4rem 0;
        font-size: 0.8125rem !important;
    }
    .filter-trigger span,
    .save-trigger span {
        font-size: 0.75rem;
        color: var(--ink-soft);
    }
    .save-trigger {
        margin-left: auto;
        border: 1px solid var(--line-strong);
        padding-inline: 1rem;
        font-weight: 500;
    }
    .save-trigger:hover:not(:disabled) {
        background: var(--ink);
        color: var(--paper);
    }
    .save-trigger:hover:not(:disabled) span {
        color: inherit;
    }
    .filter-strip {
        display: flex;
        align-items: center;
        flex-wrap: wrap;
        gap: 0.4rem;
        margin: -0.3rem var(--atlas-pad) 0.85rem;
    }
    .filter-strip strong {
        color: var(--madder);
        font: var(--type-label);
    }
    .filter-dialog .filter-strip {
        margin: 1rem 1.5rem 0;
        max-height: max(5rem, 16dvh);
        overflow: auto;
        padding: 0.25rem;
    }
    .filter-strip button {
        display: flex;
        align-items: center;
        gap: 0.5rem;
        min-height: 2.25rem;
        border: 1px solid var(--line);
        background: none;
        max-width: 100%;
        text-align: left;
        overflow-wrap: anywhere;
        padding: 0.3rem 0.55rem;
        font-size: 0.8125rem;
    }
    .filter-strip button > span {
        color: var(--ink-soft);
    }
    .filter-strip .reset {
        border: 0;
        text-decoration: underline;
        text-underline-offset: 0.25rem;
    }
    .load-status {
        display: flex;
        align-items: center;
        gap: 1rem;
        padding: 0.6rem var(--atlas-pad);
        min-height: 2.75rem;
        font-size: 0.8rem;
        color: var(--ink-soft);
    }
    .load-status button {
        border: 1px solid var(--line);
        background: none;
        padding: 0.5rem 1rem;
    }
    .workspace {
        transition: opacity 160ms;
    }
    .workspace[aria-busy="true"] {
        opacity: 0.6;
    }
    .selection-tray {
        padding: 0.75rem var(--atlas-pad) 1.5rem;
    }
    .selection-tray > header {
        display: flex;
        align-items: center;
        justify-content: space-between;
        min-height: 3.1rem;
        margin-bottom: 0.5rem;
    }
    .selection-tray h2 {
        display: flex;
        gap: 0.9rem;
        align-items: center;
        font-size: 0.8rem;
        font-weight: 500;
        margin: 0;
    }
    .selection-tray h2 span {
        font-size: 0.75rem;
        color: var(--ink-soft);
    }
    .selection-tray header button {
        display: flex;
        align-items: center;
        gap: 1.5rem;
        font-size: 0.8rem;
        padding: 0.5rem 0 0.5rem 1rem;
        background: transparent;
        border: 0;
        min-height: 2.75rem;
    }
    .saved-selections {
        display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr));
        gap: 0.75rem;
    }
    .saved-selections article {
        position: relative;
        border: 1px solid var(--line);
        min-width: 0;
    }
    .saved-selections article.current {
        border-color: var(--madder);
    }
    .saved-selection {
        display: flex;
        align-items: center;
        gap: 0.9rem;
        width: 100%;
        height: 100%;
        text-align: left;
        border: 0;
        background: transparent;
        padding: 0.6rem 2.5rem 0.6rem 0.6rem;
    }
    .selection-art {
        flex: 0 0 3.6rem;
        height: 4.4rem;
        padding: 0.3rem;
        background: var(--paper-deep);
        display: grid;
        place-items: center;
    }
    .selection-art img {
        width: 100%;
        height: 100%;
        object-fit: contain;
    }
    .selection-text {
        min-width: 0;
        display: grid;
        gap: 0.35rem;
    }
    .selection-text strong {
        font-family: var(--editorial-font, var(--serif));
        font-size: 1.2rem;
        line-height: 1.1;
        font-weight: 450;
    }
    .selection-text > span {
        font-size: 0.75rem;
        color: var(--ink-soft);
    }
    .selection-count {
        margin-left: auto;
        font-size: 1rem;
        line-height: 1.4;
        font-variant-numeric: tabular-nums;
    }
    .selection-count small {
        display: block;
        font-size: 0.75rem;
        color: var(--ink-soft);
    }
    .remove-selection {
        position: absolute;
        right: 0;
        top: 0;
        border: 0;
        background: none;
        display: grid;
        place-items: center;
        width: 2.75rem;
        height: 2.75rem;
    }
    .record-scope {
        padding: 1rem 1.5rem 0;
        font-size: 0.85rem;
        color: var(--ink-soft);
    }
    .atlas-dialog {
        width: min(78rem, calc(100vw - 3rem));
        max-width: none;
        height: calc(100dvh - 3rem);
        max-height: none;
        padding: 0;
        color: var(--ink);
        background: var(--paper);
        border: 1px solid var(--line-strong);
        overflow: auto;
    }
    .atlas-dialog::backdrop {
        background: rgb(0 0 0 / 0.55);
        backdrop-filter: blur(6px);
    }
    .dialog-bar {
        position: sticky;
        top: 0;
        z-index: 5;
        display: flex;
        align-items: center;
        gap: 1rem;
        padding: 0.7rem 1.5rem;
        min-height: 4.5rem;
        border-bottom: 1px solid var(--line);
        background: var(--paper);
    }
    .dialog-bar h2 {
        margin: 0 auto 0 0;
        font-size: 1.15rem;
        font-weight: 500;
    }
    .dialog-bar button {
        display: inline-flex;
        align-items: center;
        gap: 0.5rem;
        justify-content: center;
        min-height: 2.75rem;
        min-width: 2.75rem;
        padding: 0.45rem;
        border: 0;
        background: transparent;
    }
    .dialog-bar .back {
        font-size: 0.875rem;
        padding-right: 1.2rem;
        color: var(--madder);
        border-right: 1px solid var(--line);
    }
    .dialog-bar .back:hover {
        text-decoration: underline;
    }
    .preview-count {
        font-size: 0.8125rem;
        font-variant-numeric: tabular-nums;
    }
    .index-search {
        display: flex;
        flex-wrap: wrap;
        align-items: center;
        gap: 1rem;
        padding: 1.25rem 1.5rem;
        border-bottom: 1px solid var(--line);
    }
    .index-search label {
        font-size: 0.875rem;
    }
    .index-search input {
        flex: 1;
        min-width: 8rem;
        min-height: 2.75rem;
        border: 0;
        border-bottom: 1px solid var(--line-strong);
        color: var(--ink);
        background: transparent;
        padding: 0.5rem;
    }
    .index-search > span {
        color: var(--ink-soft);
        font-size: 0.875rem;
    }
    .image-workspace {
        padding: 1rem 1.5rem 2rem;
    }
    .image-tools {
        display: flex;
        flex-wrap: wrap;
        align-items: center;
        gap: 0.7rem;
        padding-bottom: 1rem;
        font-size: 0.8rem;
    }
    .image-tools button {
        display: grid;
        place-items: center;
        min-width: 2.75rem;
        min-height: 2.75rem;
        border: 1px solid var(--line);
        background: transparent;
    }
    .image-tools label {
        display: flex;
        align-items: center;
        gap: 0.5rem;
        margin-left: auto;
    }
    .image-tools input {
        width: 7rem;
        accent-color: var(--madder);
    }
    .image-tools a,
    .source-link {
        display: inline-flex;
        gap: 0.35rem;
        align-items: center;
        text-decoration: none;
    }
    .image-scroll {
        overflow: auto;
        height: 62vh;
        background: var(--paper-deep);
        padding: 1rem;
    }
    .annotation-image {
        position: relative;
        margin-inline: auto;
    }
    .annotation-image > img {
        width: 100%;
        max-width: none;
        height: auto;
    }
    .annotation {
        position: absolute;
        min-width: 1.4rem;
        min-height: 1.4rem;
        border: 1px solid #fff;
        outline: 1px solid #222;
        background: transparent;
        padding: 0;
        text-align: left;
    }
    .annotation span {
        position: absolute;
        top: 0;
        left: 0;
        display: grid;
        place-items: center;
        min-width: 1.5rem;
        min-height: 1.5rem;
        color: #fff;
        background: #222;
        font-size: 0.8125rem;
    }
    .annotation.selected {
        border: 3px solid #fff;
        outline: 2px solid #222;
    }
    .image-details {
        max-width: 65ch;
        padding-top: 1.5rem;
    }
    .context-reader {
        max-width: 65ch;
        padding: 2.5rem 1.5rem 4rem;
        margin-inline: auto;
    }
    .context-reader p {
        font: var(--type-body);
    }
    .context-reader .definition {
        font-style: italic;
    }
    .footnotes {
        margin-top: 3rem;
        border-top: 1px solid var(--line);
        padding-top: 2rem;
    }
    .footnotes li {
        margin-bottom: 1rem;
        font-size: 0.95rem;
        scroll-margin-top: 6rem;
    }
    .footnotes a {
        margin-left: 0.5rem;
    }
    .pins-toolbar {
        display: flex;
        justify-content: space-between;
        align-items: center;
        gap: 1rem;
        padding: 1rem 1.5rem;
    }
    .pins-toolbar button {
        min-height: 2.75rem;
        background: transparent;
        border: 1px solid var(--line);
        padding: 0.5rem 1rem;
    }
    .pinned-records {
        display: grid;
        grid-template-columns: repeat(2, minmax(0, 1fr));
        gap: 1rem;
        padding: 0 1.5rem 2rem;
        align-items: start;
    }
    .empty {
        padding: 2rem 0.75rem;
        margin: 0;
        color: var(--ink-soft);
        font-size: 0.875rem;
    }

    .atlas-dialog.filter-dialog {
        width: min(55rem, 100vw);
        height: 100dvh;
        max-height: none;
        margin: 0 0 0 auto;
        border-block: 0;
        border-right: 0;
    }
    .atlas-dialog.index-dialog,
    .atlas-dialog.compare-dialog {
        width: 100vw;
        height: 100dvh;
        margin: 0;
        border: 0;
    }
    .atlas-dialog {
        animation: dialog-arrive 240ms cubic-bezier(0.2, 0.7, 0.2, 1);
    }
    .atlas-dialog::backdrop {
        background: rgb(0 0 0 / 0.35);
        backdrop-filter: blur(4px);
    }
    .dialog-bar h2 {
        font-family: var(--editorial-font, var(--serif));
        font-size: 1.6rem;
        letter-spacing: -0.03em;
    }
    .index-search {
        position: sticky;
        top: 4.5rem;
        z-index: 4;
        background: var(--paper);
    }
    .index-search input {
        font-family: var(--editorial-font, var(--serif));
        font-size: 1.7rem;
    }
    @keyframes dialog-arrive {
        from {
            opacity: 0;
            transform: translateY(12px);
        }
        to {
            opacity: 1;
            transform: none;
        }
    }
    @media (max-width: 1100px) {
        .saved-selections {
            grid-template-columns: repeat(2, minmax(0, 1fr));
        }
    }
    @media (max-width: 760px) {
        .atlas {
            --atlas-pad: 1rem;
        }
        .atlas-bar {
            min-height: 3.6rem;
            gap: 1rem;
        }
        .atlas-home {
            font-size: 1.2rem;
        }
        .entry-navigation span {
            display: none;
        }
        .entry-navigation button {
            width: 2.25rem;
        }
        .pin-trigger {
            padding-left: 0.8rem;
        }
        .atlas-heading {
            gap: 1rem;
            align-items: end;
            padding-top: 1.6rem;
            padding-bottom: 1.2rem;
        }
        h1 {
            font-size: clamp(2.8rem, 8.5vw, 4.5rem);
        }
        h1.long-name {
            font-size: clamp(2.3rem, 7vw, 3.5rem);
        }
        .period {
            font-size: 0.75rem;
        }
        .record-total strong {
            font-size: 2.3rem;
        }
        .record-total > span {
            gap: 0.5rem;
            font-size: 0.75rem;
        }
        .selection-tools {
            gap: 0.5rem 1rem;
            padding-bottom: 0.85rem;
        }
        .atlas .company-switch button {
            padding-inline: 0.8rem;
        }
        .context-trigger {
            order: 3;
        }
        .save-trigger {
            order: 4;
            min-height: 2.5rem;
        }
        .saved-selections {
            grid-template-columns: minmax(0, 1fr);
        }
        .selection-text strong {
            font-size: 1.4rem;
        }
        .selection-count {
            font-size: 1.1rem;
        }
        .atlas-dialog {
            width: 100vw;
            height: 100dvh;
            margin: 0;
            border: 0;
        }
        .dialog-bar .detail-title {
            display: none;
        }
        .dialog-bar .back {
            margin-right: auto;
            padding: 0;
            border: 0;
        }
        .dialog-bar {
            padding-inline: 0.75rem;
            gap: 0.5rem;
        }
        .index-search {
            padding: 1rem;
            gap: 0.5rem;
        }
        .index-search label {
            flex-basis: 100%;
        }
        .image-workspace {
            padding: 1rem;
        }
        .image-tools {
            gap: 0.4rem;
        }
        .image-tools label,
        .image-tools a {
            margin-left: auto;
        }
        .image-scroll {
            height: 60vh;
        }
        .pinned-records {
            grid-template-columns: minmax(0, 1fr);
            padding: 0 1rem 2rem;
        }
        .context-reader {
            padding-inline: 1.25rem;
        }
    }
    @media (max-width: 600px) {
        .atlas-bar {
            gap: 0.5rem;
            flex-wrap: wrap;
        }
        .compare-trigger {
            order: 1;
        }
    }
    @media (max-width: 480px) {
        .atlas-bar {
            gap: 0.45rem;
        }
        .index-trigger > span {
            display: none;
        }
        .entry-navigation button {
            width: 2rem;
        }
        .pin-trigger {
            padding-left: 0.6rem;
            gap: 0.4rem;
        }
        .atlas-heading {
            flex-wrap: wrap;
            gap: 0.75rem;
        }
        .textile-heading {
            width: 100%;
        }
        h1 {
            font-size: clamp(3rem, 11.5vw, 4.5rem);
        }
        h1.long-name {
            font-size: clamp(2.5rem, 9vw, 3.6rem);
        }
        .record-total {
            display: flex;
            align-items: baseline;
            gap: 0.75rem;
            padding-block: 0.1rem;
        }
        .record-total strong {
            font-size: 2rem;
        }
        .record-total > span {
            padding: 0;
        }
        .selection-tools {
            gap: 0.4rem 0.85rem;
        }
    }
    @media (prefers-reduced-motion: reduce) {
        .atlas-dialog {
            animation: none;
        }
        .workspace,
        .record-total :global(svg) {
            transition: none;
        }
    }
</style>
