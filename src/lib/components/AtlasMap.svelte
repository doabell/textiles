<script lang="ts">
    import { Minus, Plus, RotateCcw } from "@lucide/svelte";
    import { geoArea, geoGraticule10, geoNaturalEarth1, geoPath } from "d3-geo";
    import type { FeatureCollection, Geometry } from "geojson";
    import land from "$lib/data/atlas-land.json";
    import type { AtlasRoute } from "$lib/utils/atlas";
    let {
        routes,
        selected,
        hovered = $bindable(""),
        onselect,
    }: {
        routes: AtlasRoute[];
        selected: string;
        hovered?: string;
        onselect: (id: string) => void;
    } = $props();
    function winding(geometry: Geometry): Geometry {
        if (geometry.type === "Polygon")
            return geoArea(geometry) > Math.PI * 2
                ? {
                      ...geometry,
                      coordinates: geometry.coordinates.map((ring) => [...ring].reverse()),
                  }
                : geometry;
        if (geometry.type === "MultiPolygon")
            return {
                ...geometry,
                coordinates: geometry.coordinates.map(
                    (coordinates) =>
                        (winding({ type: "Polygon", coordinates }) as GeoJSON.Polygon).coordinates,
                ),
            };
        return geometry;
    }
    const geography = {
        ...(land as unknown as FeatureCollection),
        features: (land as unknown as FeatureCollection).features.map((feature) => ({
            ...feature,
            geometry: winding(feature.geometry),
        })),
    };
    const projection = geoNaturalEarth1().rotate([-12, 0]).scale(109).translate([340, 185]);
    const draw = geoPath(projection);
    const basePath = draw(geography) ?? "";
    const gridPath = draw(geoGraticule10()) ?? "";
    let zoom = $state(1);
    let panX = $state(0);
    let panY = $state(0);
    let panning = $state(false);
    const focus = $derived(routes.find((route) => route.id === (hovered || selected)));
    function resetView() {
        zoom = 1;
        panX = 0;
        panY = 0;
    }
    function setZoom(value: number) {
        zoom = Math.max(1, Math.min(3, value));
        if (zoom === 1) {
            panX = 0;
            panY = 0;
        }
    }
    function pan(node: SVGSVGElement) {
        let pointer: number | null = null;
        let x = 0;
        let y = 0;
        function down(event: PointerEvent) {
            if (
                event.button !== 0 ||
                zoom === 1 ||
                (event.target instanceof Element && event.target.closest("[data-route]"))
            )
                return;
            pointer = event.pointerId;
            x = event.clientX;
            y = event.clientY;
            panning = true;
            node.setPointerCapture(event.pointerId);
        }
        function move(event: PointerEvent) {
            if (pointer !== event.pointerId) return;
            const ratio = 680 / node.getBoundingClientRect().width;
            const boundX = 340 * (zoom - 1);
            const boundY = 180 * (zoom - 1);
            panX = Math.max(-boundX, Math.min(boundX, panX + (event.clientX - x) * ratio));
            panY = Math.max(-boundY, Math.min(boundY, panY + (event.clientY - y) * ratio));
            x = event.clientX;
            y = event.clientY;
        }
        function up() {
            pointer = null;
            panning = false;
        }
        node.addEventListener("pointerdown", down);
        node.addEventListener("pointermove", move);
        node.addEventListener("pointerup", up);
        node.addEventListener("pointercancel", up);
        node.addEventListener("lostpointercapture", up);
        return {
            destroy() {
                node.removeEventListener("pointerdown", down);
                node.removeEventListener("pointermove", move);
                node.removeEventListener("pointerup", up);
                node.removeEventListener("pointercancel", up);
                node.removeEventListener("lostpointercapture", up);
            },
        };
    }
    const plotted = $derived(routes.filter((route) => route.from && route.to));
    const points = $derived.by(() => {
        const all = new Map<string, { xy: [number, number]; name: string }>();
        for (const route of plotted) {
            if (route.from)
                all.set(route.origin, { xy: projection(route.from)!, name: route.origin });
            if (route.to)
                all.set(route.destination, { xy: projection(route.to)!, name: route.destination });
        }
        return [...all.values()];
    });
</script>

<div class="atlas-map">
    <div class="map-tools" role="group" aria-label="Map zoom">
        <button
            type="button"
            aria-label="Zoom out"
            disabled={zoom <= 1}
            onclick={() => setZoom(zoom - 0.5)}><Minus size={14} /></button
        >
        {#if zoom > 1 || panX || panY}<button
                type="button"
                aria-label="Reset map"
                disabled={zoom === 1 && !panX && !panY}
                onclick={resetView}><RotateCcw size={13} /></button
            >{/if}
        <button
            type="button"
            aria-label="Zoom in"
            disabled={zoom >= 3}
            onclick={() => setZoom(zoom + 0.5)}><Plus size={14} /></button
        >
    </div>
    <svg
        viewBox="0 0 680 360"
        aria-label="Trade routes"
        class:zoomed={zoom > 1}
        class:panning
        use:pan
    >
        <g
            transform={"translate(" +
                (340 + panX) +
                " " +
                (180 + panY) +
                ") scale(" +
                zoom +
                ") translate(-340 -180)"}
        >
            <path d={gridPath} class="graticule" />
            <path d={basePath} class="land" />
            {#each plotted as route}
                {@const routePath =
                    draw({ type: "LineString", coordinates: [route.from!, route.to!] }) ?? ""}
                <path
                    d={routePath}
                    class="connection"
                    class:active={route.id === (hovered || selected)}
                    class:muted={!!(hovered || selected) && route.id !== (hovered || selected)}
                    style:--weight={Math.min(3, 0.7 + Math.sqrt(route.count) / 15)}
                />
                <path
                    d={routePath}
                    class="hit"
                    data-route={route.id}
                    role="button"
                    tabindex="0"
                    aria-label={route.origin + " → " + route.destination}
                    aria-pressed={route.id === selected}
                    onmouseenter={() => (hovered = route.id)}
                    onmouseleave={() => (hovered = "")}
                    onfocus={() => (hovered = route.id)}
                    onblur={() => (hovered = "")}
                    onclick={() => onselect(route.id)}
                    onkeydown={(event) => {
                        if (event.key === "Enter" || event.key === " ") {
                            event.preventDefault();
                            onselect(route.id);
                        }
                    }}
                />
            {/each}
            {#each points as point}
                <circle
                    cx={point.xy[0]}
                    cy={point.xy[1]}
                    r="3"
                    class="point"
                    class:focused={point.name === focus?.origin ||
                        point.name === focus?.destination}><title>{point.name}</title></circle
                >
            {/each}
            {#if focus}
                {#each points.filter((point) => point.name === focus.origin || point.name === focus.destination) as point}
                    <text
                        x={point.xy[0]}
                        y={point.xy[1] - 11 / zoom}
                        class="place-label"
                        style:font-size={11 / zoom + "px"}
                        style:stroke-width={3 / zoom}>{point.name}</text
                    >
                {/each}
            {/if}
        </g>
    </svg>
    <div class="map-credit">
        <span>Schematic routes</span>
        <a
            href="https://www.naturalearthdata.com/about/terms-of-use/"
            target="_blank"
            rel="noreferrer">Natural Earth</a
        >
    </div>
</div>

<style>
    .atlas-map {
        min-width: 0;
        position: relative;
        display: grid;
        grid-template-rows: minmax(0, 1fr) auto;
    }
    svg {
        width: 100%;
        height: 100%;
        min-height: 0;
        display: block;
        overflow: hidden;
    }
    svg.zoomed {
        cursor: grab;
        touch-action: none;
    }
    svg.panning {
        cursor: grabbing;
    }
    .land {
        fill: color-mix(in srgb, var(--map-fg, var(--ink)) 13%, var(--map-bg, var(--paper)));
        stroke: var(--map-bg, var(--paper));
        stroke-width: 0.5;
    }
    .graticule {
        fill: none;
        stroke: var(--map-fg, var(--ink));
        stroke-width: 0.4;
        opacity: 0.13;
    }
    .connection {
        fill: none;
        stroke: var(--map-accent, var(--madder));
        stroke-width: var(--weight);
        opacity: 0.65;
        pointer-events: none;
        transition:
            opacity 180ms,
            stroke-width 180ms;
        vector-effect: non-scaling-stroke;
    }
    .connection.active {
        opacity: 1;
        stroke-width: 2.5;
    }
    .connection.muted {
        opacity: 0.1;
    }
    .hit {
        fill: none;
        stroke: transparent;
        stroke-width: 14;
        cursor: pointer;
        vector-effect: non-scaling-stroke;
    }
    .hit:focus-visible {
        outline: none;
        stroke: var(--map-fg, var(--ink));
        stroke-width: 3;
    }
    .point {
        fill: var(--map-fg, var(--ink));
        stroke: var(--map-bg, var(--paper));
        stroke-width: 1;
        pointer-events: none;
    }
    .point.focused {
        fill: var(--map-accent, var(--madder));
    }
    .place-label {
        fill: var(--map-fg, var(--ink));
        stroke: var(--map-bg, var(--paper));
        paint-order: stroke;
        text-anchor: middle;
        font-family: var(--sans);
        pointer-events: none;
    }
    .map-tools {
        position: absolute;
        top: 0.35rem;
        right: 0;
        z-index: 2;
        display: flex;
        border: 1px solid var(--map-line, var(--line));
        background: var(--map-bg, var(--paper));
    }
    .map-tools button {
        display: grid;
        place-items: center;
        width: 2rem;
        min-height: 2.5rem;
        padding: 0;
        border: 0;
        color: var(--map-fg, var(--ink));
        background: none;
    }
    .map-tools button:hover:not(:disabled) {
        color: var(--map-accent, var(--madder));
    }
    .map-credit {
        display: flex;
        justify-content: space-between;
        gap: 1rem;
        font-size: 0.75rem;
        color: var(--map-muted, var(--ink-soft));
        padding-top: 0.25rem;
    }
    .map-credit a {
        text-decoration: none;
    }
    @media (prefers-reduced-motion: reduce) {
        .connection {
            transition: none;
        }
    }
</style>
