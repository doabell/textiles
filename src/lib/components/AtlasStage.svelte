<script lang="ts">
    import { onMount, tick } from "svelte";
    import {
        Grid2X2,
        ArrowRight,
        ChevronsLeftRight,
        Map as MapIcon,
        ChartNoAxesColumnIncreasing,
        Maximize2,
        Minimize2,
        Plus,
    } from "@lucide/svelte";
    import AtlasMap from "$lib/components/AtlasMap.svelte";
    import AtlasRouteYears from "./AtlasRouteYears.svelte";
    import type { AtlasEntry, AtlasRoute, atlasRouteYears } from "$lib/utils/atlas";
    let {
        entry,
        imageIndex = $bindable(0),
        routes,
        year,
        matrix,
        onview,
        oncell,
        onrecords,
        selected,
        hovered = $bindable(""),
        onroute,
        onimage,
        onbrowse,
    }: {
        entry: AtlasEntry;
        imageIndex?: number;
        routes: AtlasRoute[];
        year: string;
        matrix: ReturnType<typeof atlasRouteYears> | null;
        onview: (byYear: boolean) => void;
        oncell: (route: string, year: string) => void;
        onrecords: () => void;
        selected: string;
        hovered?: string;
        onroute: (id: string) => void;
        onimage: () => void;
        onbrowse: () => void;
    } = $props();
    let mapExpanded = $state(false);
    let defaultSplit = $state(54);
    let userSplit = $state<number | null>(null);
    const split = $derived(userSplit ?? defaultSplit);
    const widths = $derived(
        [...new Set([30, 40, 50, 60, 70, Math.round(split)])].sort((a, b) => a - b),
    );
    let dragging = $state(false);
    let contactRail = $state<HTMLDivElement | null>(null);
    let verticalRail = $state(false);
    let surface: HTMLDivElement;
    const image = $derived(entry.images[imageIndex] ?? entry.images[0]);
    const fullWidth = $derived(mapExpanded || !image);
    const focusedRoute = $derived(routes.find((route) => route.id === (hovered || selected)));
    const format = (value: number) => value.toLocaleString("en");
    onMount(() => {
        function readLayout() {
            defaultSplit =
                parseFloat(getComputedStyle(surface).getPropertyValue("--initial-split")) || 54;
        }
        readLayout();
        window.addEventListener("textiles:feel", readLayout);
        return () => window.removeEventListener("textiles:feel", readLayout);
    });
    function revealSelection() {
        if (!contactRail) return;
        const selected = contactRail.querySelector<HTMLButtonElement>('[aria-pressed="true"]');
        if (!selected || !contactRail.clientWidth) return;
        const rail = contactRail.getBoundingClientRect();
        const cell = selected.getBoundingClientRect();
        if (cell.left < rail.left) contactRail.scrollLeft -= rail.left - cell.left;
        else if (cell.right > rail.right) contactRail.scrollLeft += cell.right - rail.right;
        if (cell.top < rail.top) contactRail.scrollTop -= rail.top - cell.top;
        else if (cell.bottom > rail.bottom) contactRail.scrollTop += cell.bottom - rail.bottom;
    }
    $effect(() => {
        image?.id;
        mapExpanded;
        imageIndex;
        revealSelection();
    });
    function watchRail(node: HTMLElement) {
        function updateRail() {
            verticalRail = getComputedStyle(node).flexDirection === "column";
            revealSelection();
        }
        const observer = new ResizeObserver(updateRail);
        observer.observe(node);
        window.addEventListener("textiles:feel", updateRail);
        return {
            destroy() {
                window.removeEventListener("textiles:feel", updateRail);
                observer.disconnect();
            },
        };
    }
    async function imageKey(event: KeyboardEvent, index: number) {
        if (event.ctrlKey || event.metaKey || event.altKey) return;
        const count = entry.images.length;
        const buttons = contactRail?.querySelectorAll("button");
        let columns = verticalRail ? 1 : 0;
        if (
            !verticalRail &&
            buttons?.length &&
            (event.key === "ArrowUp" || event.key === "ArrowDown")
        ) {
            columns = Array.from(buttons).findIndex(
                (button) => button.offsetTop > buttons[0].offsetTop,
            );
        }
        const next =
            event.key === "ArrowLeft"
                ? (index - 1 + count) % count
                : event.key === "ArrowRight"
                  ? (index + 1) % count
                  : event.key === "ArrowUp" && columns > 0
                    ? Math.max(0, index - columns)
                    : event.key === "ArrowDown" && columns > 0
                      ? Math.min(count - 1, index + columns)
                      : event.key === "Home"
                        ? 0
                        : event.key === "End"
                          ? count - 1
                          : null;
        if (next === null || next === index || !count) return;
        event.preventDefault();
        imageIndex = next;
        await tick();
        contactRail
            ?.querySelector<HTMLButtonElement>('[aria-pressed="true"]')
            ?.focus({ preventScroll: true });
    }
    async function toggleMap() {
        const aboveViewport = surface.getBoundingClientRect().top < 0;
        mapExpanded = !mapExpanded;
        await tick();
        if (aboveViewport) surface.scrollIntoView({ block: "start", behavior: "instant" });
    }
    function moveSplit(event: PointerEvent) {
        if (!dragging) return;
        const rect = surface.getBoundingClientRect();
        userSplit = Math.max(30, Math.min(70, ((event.clientX - rect.left) / rect.width) * 100));
    }
    function splitKey(event: KeyboardEvent) {
        const next =
            event.key === "ArrowLeft"
                ? split - 5
                : event.key === "ArrowRight"
                  ? split + 5
                  : event.key === "Home"
                    ? 30
                    : event.key === "End"
                      ? 70
                      : event.key === "Enter"
                        ? defaultSplit
                        : null;
        if (next === null) return;
        event.preventDefault();
        userSplit = event.key === "Enter" ? null : Math.max(30, Math.min(70, next));
    }
</script>

<div
    class="surface"
    class:dragging
    class:map-expanded={fullWidth}
    style:--split={userSplit === null ? undefined : userSplit + "%"}
    bind:this={surface}
>
    <section
        id="atlas-image-plane"
        class="image-plane"
        aria-label="Collection images"
        hidden={fullWidth}
    >
        {#if image}
            <button type="button" class="hero-image" onclick={onimage} aria-label="Inspect image">
                {#key image.id}<img
                        src={image.image}
                        alt={image.title}
                        fetchpriority="high"
                    />{/key}
                <span class="inspect"><Plus size={22} strokeWidth={1.3} /></span>
            </button>
            <div class="image-caption">
                <span title={image.title}>{image.title}</span>
                {#if image.date}<span class="image-date">{image.date}</span>{/if}
                <select
                    class="pane-width"
                    aria-label="Image width"
                    title="Image width"
                    value={userSplit === null ? "" : String(Math.round(split))}
                    onchange={(event) => {
                        const width = event.currentTarget.value;
                        userSplit = width ? Number(width) : null;
                    }}
                >
                    <option value="">Auto · {defaultSplit}%</option>
                    {#each widths as width}
                        <option value={String(width)}>{width}%</option>
                    {/each}
                </select>
                <button
                    type="button"
                    class="image-number"
                    onclick={onbrowse}
                    aria-label="Browse images"
                    title="Browse images"
                    ><Grid2X2 size={15} />Browse
                    <span>{imageIndex + 1} / {entry.images.length}</span></button
                >
            </div>
            <div
                class="contact-sheet"
                use:watchRail
                role="toolbar"
                aria-orientation={verticalRail ? "vertical" : "horizontal"}
                aria-label="Choose image"
                bind:this={contactRail}
            >
                {#each entry.images as item, index}
                    <button
                        type="button"
                        aria-label={item.title || "Collection image"}
                        title={item.title}
                        aria-pressed={imageIndex === index}
                        tabindex={imageIndex === index ? 0 : -1}
                        onclick={() => (imageIndex = index)}
                        onkeydown={(event) => imageKey(event, index)}
                    >
                        <img src={item.thumbnail} alt="" loading="lazy" />
                        <span class="image-label">
                            <strong>{item.title || "Collection image"}</strong>
                            {#if item.date}<small>{item.date}</small>{/if}
                        </span>
                    </button>
                {/each}
            </div>
        {/if}
    </section>
    {#if !fullWidth}
        <!-- svelte-ignore a11y_no_noninteractive_tabindex, a11y_no_noninteractive_element_interactions (Focusable window splitter follows the ARIA separator pattern.) -->
        <div
            class="splitter"
            role="separator"
            tabindex="0"
            aria-label="Resize image and routes"
            aria-orientation="vertical"
            aria-valuemin="30"
            aria-valuemax="70"
            aria-valuenow={Math.round(split)}
            aria-controls="atlas-image-plane atlas-route-plane"
            onpointerdown={(event) => {
                if (event.button !== 0) return;
                dragging = true;
                event.currentTarget.setPointerCapture(event.pointerId);
                moveSplit(event);
            }}
            onpointermove={moveSplit}
            onpointerup={() => (dragging = false)}
            onpointercancel={() => (dragging = false)}
            onlostpointercapture={() => (dragging = false)}
            onkeydown={splitKey}
            ondblclick={() => (userSplit = null)}
        >
            <span><ChevronsLeftRight size={18} /></span>
        </div>
    {/if}
    <section
        id="atlas-route-plane"
        class="route-plane"
        class:annual={matrix !== null}
        aria-label="Routes"
    >
        <div class="route-head">
            <span class="route-number">{format(matrix ? matrix.rows.length : routes.length)}</span>
            <span>Routes</span>
            <div class="route-views" role="group" aria-label="View routes">
                <button type="button" aria-pressed={!matrix} onclick={() => onview(false)}>
                    <MapIcon size={15} /> Map
                </button>
                <button
                    type="button"
                    aria-pressed={!!matrix}
                    onclick={() => {
                        hovered = "";
                        onview(true);
                    }}
                >
                    <ChartNoAxesColumnIncreasing size={15} /> By year
                </button>
            </div>
            {#if image}
                <button
                    type="button"
                    class="expand-map"
                    aria-label={mapExpanded
                        ? "Restore workspace"
                        : matrix
                          ? "Expand routes"
                          : "Expand map"}
                    title={mapExpanded
                        ? "Restore workspace"
                        : matrix
                          ? "Expand routes"
                          : "Expand map"}
                    aria-expanded={mapExpanded}
                    onclick={toggleMap}
                >
                    {#if mapExpanded}<Minimize2 size={18} />{:else}<Maximize2 size={18} />{/if}
                </button>
            {:else}
                <span class="missing">No collection image</span>
            {/if}
        </div>
        {#if matrix}
            <AtlasRouteYears {matrix} {selected} {year} {onroute} {oncell} {onrecords} />
        {:else}
            <div class="map-field">
                <AtlasMap {routes} {selected} bind:hovered onselect={onroute} />
                {#if focusedRoute}<div class="route-readout">
                        <span
                            >{focusedRoute.origin || "Not recorded"}
                            <ArrowRight size={14} />
                            {focusedRoute.destination || "Not recorded"}</span
                        >
                        <strong>{format(focusedRoute.count)} <small>records</small></strong>
                    </div>{/if}
            </div>
            <div class="route-index">
                {#each routes as route}
                    <button
                        type="button"
                        class:hovered={hovered === route.id}
                        aria-pressed={selected === route.id}
                        onmouseenter={() => (hovered = route.id)}
                        onmouseleave={() => (hovered = "")}
                        onfocus={() => (hovered = route.id)}
                        onblur={() => (hovered = "")}
                        onclick={() => onroute(route.id)}
                    >
                        <span>{route.origin || "Not recorded"}</span><ArrowRight size={13} /><span
                            >{route.destination || "Not recorded"}</span
                        >
                        <strong aria-label={"Records " + format(route.count)}
                            >{format(route.count)}</strong
                        >
                    </button>
                {:else}<span class="empty">No trade records</span>{/each}
            </div>
            {#if routes.some((route) => !route.from || !route.to)}<span class="unmapped"
                    >Unmapped routes included</span
                >{/if}
        {/if}
    </section>
</div>

<style>
    button {
        font: inherit;
        color: inherit;
        border-radius: 0;
    }
    .surface {
        --split: var(--initial-split, 54%);
        position: relative;
        display: grid;
        grid-template-columns: minmax(0, var(--split)) minmax(0, 1fr);
        height: clamp(30rem, 60svh, 48rem);
        border-block: 1px solid var(--line);
        scroll-margin-top: 5rem;
    }
    .surface.map-expanded {
        grid-template-columns: minmax(0, 1fr);
    }
    .image-plane {
        container-type: inline-size;
        display: grid;
        grid-template-rows: minmax(0, 1fr) auto auto;
        min-width: 0;
        overflow: hidden;
        background: var(--paper-deep);
    }
    .image-plane[hidden] {
        display: none;
    }
    .hero-image {
        display: grid;
        place-items: center;
        width: 100%;
        height: 100%;
        min-height: 0;
        position: relative;
        border: 0;
        padding: 0;
        background: none;
        overflow: hidden;
        cursor: zoom-in;
    }
    .hero-image:focus-visible {
        outline-offset: -0.3rem;
    }
    .hero-image img {
        width: 100%;
        height: 100%;
        min-height: 0;
        object-fit: cover;
        animation: arrive 350ms ease both;
    }
    .hero-image img[src$="/chintz-kalamkari/gallery-01.jpg"] {
        scale: 1.16;
    }
    .inspect {
        position: absolute;
        right: 1rem;
        top: 1rem;
        width: 2.75rem;
        height: 2.75rem;
        border-radius: 50%;
        background: var(--paper);
        border: 1px solid var(--line);
        display: grid;
        place-items: center;
        transition:
            color 160ms,
            background 160ms;
    }
    .hero-image:hover .inspect {
        color: var(--paper);
        background: var(--ink);
    }
    .image-caption {
        display: flex;
        align-items: center;
        gap: 1rem;
        padding: 0.3rem 1.15rem;
        color: var(--ink-soft);
        font-size: 0.8125rem;
        border-top: 1px solid var(--line);
    }
    .image-caption > span:first-child {
        flex: 1;
        font: italic 450 1.1rem/1.3 var(--editorial-font);
        color: var(--ink);
        overflow: hidden;
        text-overflow: ellipsis;
        white-space: nowrap;
    }
    .image-date {
        max-width: 40%;
        overflow: hidden;
        text-overflow: ellipsis;
        white-space: nowrap;
    }
    .image-label {
        display: none;
    }
    .pane-width {
        border: 0;
        border-bottom: 1px solid var(--line-strong);
        background: var(--paper-deep);
        color: var(--ink);
        font-size: 0.8125rem;
        height: 2.5rem;
        cursor: pointer;
    }
    @container (max-width: 36rem) {
        .image-caption .image-date {
            display: none;
        }
    }
    @container (max-width: 23rem) {
        .image-plane .image-caption {
            padding-inline: 0.65rem;
            gap: 0.6rem;
            flex-wrap: wrap;
        }
        .image-caption > span:first-child {
            flex-basis: 100%;
        }
        .image-number {
            margin-left: auto;
        }
    }
    .image-number:hover {
        text-decoration: underline;
        text-underline-offset: 0.3rem;
    }
    .image-number {
        display: inline-flex;
        align-items: center;
        gap: 0.5rem;
        background: transparent;
        border: 0;
        padding: 0;
        min-height: 2.75rem;
        cursor: pointer;
        flex-shrink: 0;
        font-size: 0.75rem;
        font-variant-numeric: tabular-nums;
    }
    .contact-sheet {
        display: flex;
        gap: 2px;
        overflow-x: auto;
        padding: 0.35rem 0.5rem 0.5rem;
        scrollbar-width: thin;
        overscroll-behavior-x: contain;
    }
    .contact-sheet button {
        flex: 0 0 4.35rem;
        height: 4.35rem;
        padding: 0.4rem;
        border: 1px solid transparent;
        background: transparent;
        transition:
            background 180ms,
            border-color 180ms;
    }
    .contact-sheet button:hover {
        background: var(--paper);
    }
    .contact-sheet button[aria-pressed="true"] {
        border-color: var(--madder);
        background: var(--paper);
    }
    .contact-sheet img {
        width: 100%;
        height: 100%;
        object-fit: contain;
    }
    .splitter {
        position: absolute;
        top: 0;
        bottom: 0;
        left: var(--split);
        transform: translateX(-50%);
        width: 1.5rem;
        z-index: 4;
        display: flex;
        align-items: center;
        justify-content: center;
        cursor: col-resize;
        touch-action: none;
    }
    .splitter::before {
        content: "";
        position: absolute;
        inset: 0;
        width: 1px;
        margin: auto;
        background: var(--line-strong);
    }
    .splitter span {
        display: grid;
        place-items: center;
        width: 1.5rem;
        height: 3.25rem;
        background: var(--paper);
        color: var(--ink);
        border: 1px solid var(--line-strong);
        border-radius: 2rem;
        z-index: 1;
    }
    .splitter:hover span,
    .dragging .splitter span {
        background: var(--madder);
        color: var(--paper);
        border-color: var(--madder);
    }
    .dragging {
        user-select: none;
    }
    .route-plane {
        --map-bg: var(--inverse-surface);
        container-type: inline-size;
        --map-fg: var(--inverse-ink);
        --map-muted: var(--inverse-muted);
        --map-line: color-mix(in srgb, var(--inverse-ink) 18%, transparent);
        --map-accent: color-mix(in srgb, var(--saffron) 75%, #fff);
        display: grid;
        grid-template-rows: auto minmax(0, 1fr) auto;
        min-width: 0;
        background: var(--map-bg);
        color: var(--map-fg);
        overflow: hidden;
    }
    .route-head {
        display: flex;
        align-items: center;
        gap: 0.65rem;
        padding: 0.75rem 1.25rem 0;
        font-size: 0.8125rem;
    }
    .route-plane.annual {
        grid-template-rows: auto minmax(0, 1fr);
    }
    .route-views {
        display: flex;
        margin-left: auto;
        gap: 0.3rem;
        border-bottom: 1px solid var(--map-line);
    }
    .route-views button {
        display: flex;
        gap: 0.45rem;
        align-items: center;
        padding: 0 0.8rem;
        min-height: 2.75rem;
        background: transparent;
        border: 0;
        color: var(--map-muted);
        border-bottom: 2px solid transparent;
        margin-bottom: -1px;
    }
    .route-views button:hover,
    .route-views button[aria-pressed="true"] {
        color: var(--map-accent);
        border-bottom-color: currentColor;
    }
    .missing {
        color: var(--map-muted);
        padding-left: 0.65rem;
    }
    .route-number {
        font-family: var(--editorial-font, var(--serif));
        font-size: 2.5rem;
        line-height: 1;
        letter-spacing: -0.04em;
    }
    .expand-map {
        display: grid;
        place-items: center;
        width: 2.75rem;
        height: 2.75rem;
        border: 1px solid var(--map-line);
        border-radius: 50%;
        background: none;
        flex: none;
    }
    .expand-map:hover {
        color: var(--map-accent);
        border-color: currentColor;
    }
    .map-field {
        position: relative;
        min-height: 0;
        padding: 0.5rem 1rem 0.7rem;
    }
    .map-field :global(.atlas-map) {
        height: 100%;
    }
    .route-readout {
        position: absolute;
        pointer-events: none;
        left: 1.25rem;
        right: 1.25rem;
        bottom: 2.4rem;
        display: flex;
        justify-content: space-between;
        align-items: center;
        gap: 1rem;
        padding: 0.65rem 0.8rem;
        background: var(--map-bg);
        border: 1px solid var(--map-line);
        font-size: 0.8125rem;
    }
    .route-readout > span {
        display: flex;
        align-items: center;
        flex-wrap: wrap;
        gap: 0.3rem;
    }
    .route-readout strong {
        white-space: nowrap;
        color: var(--map-accent);
        font-weight: 500;
    }
    .route-readout small {
        font-size: 0.75rem;
        color: var(--map-muted);
    }
    .route-index {
        max-height: 9.3rem;
        overflow-y: auto;
        border-top: 1px solid var(--map-line);
        margin: 0 1.25rem 0.75rem;
        scrollbar-width: thin;
        scrollbar-color: var(--map-muted) var(--map-bg);
    }
    .route-index button {
        display: grid;
        grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr) auto;
        align-items: center;
        column-gap: 0.65rem;
        min-height: 3rem;
        width: 100%;
        padding: 0.55rem 0.5rem;
        border: 0;
        border-bottom: 1px solid var(--map-line);
        background: none;
        text-align: left;
        font-size: 0.8125rem;
    }
    .route-index button > span {
        overflow-wrap: anywhere;
    }
    .route-index button > strong {
        font-weight: 500;
        font-variant-numeric: tabular-nums;
    }
    .route-index button.hovered {
        background: color-mix(in srgb, var(--map-fg) 8%, transparent);
    }
    .route-index button[aria-pressed="true"] {
        color: var(--map-bg);
        background: var(--map-accent);
    }
    .route-plane :global(:focus-visible) {
        outline-color: var(--map-accent);
        outline-offset: -2px;
    }
    .unmapped {
        grid-row: 4;
        color: var(--map-muted);
        padding: 0 1.25rem 0.6rem;
        font-size: 0.75rem;
    }
    .empty {
        display: block;
        padding: 1.25rem 0.5rem;
        color: var(--map-muted);
        font-size: 0.8125rem;
    }
    @container (max-width: 28rem) {
        .route-head {
            padding-inline: 1rem;
            flex-wrap: wrap;
            gap: 0.5rem;
        }
        .route-number {
            font-size: 1.75rem;
        }
        .route-views button {
            padding-inline: 0.55rem;
        }
        .route-views :global(svg) {
            display: none;
        }
        .missing {
            flex-basis: 100%;
            padding-left: 0;
        }
    }
    @keyframes arrive {
        from {
            opacity: 0.2;
        }
        to {
            opacity: 1;
        }
    }
    @media (min-width: 1000px) {
        .map-expanded .route-plane:not(.annual) {
            grid-template-columns: minmax(0, 1fr) 20rem;
            grid-template-rows: auto minmax(0, 1fr) auto;
        }
        .map-expanded .route-head {
            grid-column: 1 / -1;
        }
        .map-expanded .route-index {
            grid-column: 2;
            grid-row: 2;
            max-height: none;
            border-top: 0;
            border-left: 1px solid var(--map-line);
            padding-left: 1rem;
            margin-top: 1rem;
        }
        .map-expanded .map-field {
            grid-column: 1;
            grid-row: 2;
        }
        .map-expanded .unmapped {
            grid-column: 1 / -1;
            grid-row: 3;
        }
    }
    @media (max-width: 760px) {
        .surface {
            grid-template-columns: minmax(0, 1fr);
            height: auto;
        }
        .splitter,
        .pane-width {
            display: none;
        }
        .image-plane {
            height: clamp(28rem, 70svh, 40rem);
        }
        .route-plane {
            height: 30rem;
        }
        .map-expanded .route-plane {
            height: 70svh;
            min-height: 29rem;
        }
        .route-head {
            padding-top: 1rem;
        }
        .image-caption {
            font-size: 0.75rem;
            gap: 0.65rem;
        }
    }
    @media (prefers-reduced-motion: reduce) {
        .hero-image img {
            animation: none;
        }
        .inspect,
        .contact-sheet button {
            transition: none;
        }
    }
</style>
