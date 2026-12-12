<script lang="ts">
    import { ArrowUpRight, RotateCcw } from "@lucide/svelte";
    import { matchesYear, yearBounds } from "$lib/utils/atlas-selection";
    let {
        years,
        value,
        anchor,
        recordCount,
        onrecords,
        onfilters,
        onselect,
        onrange,
        onclear,
    }: {
        years: { value: string; count: number }[];
        value: string;
        anchor: number | null;
        recordCount: number;
        onrecords: () => void;
        onfilters: () => void;
        onselect: (value: string, extend?: boolean) => void;
        onrange: (from: number, to: number) => void;
        onclear: () => void;
    } = $props();
    let preview = $state<[number, number] | null>(null);
    let suppressClick = false;
    let focusedYear = $state<number | null>(null);
    const dated = $derived(years.filter((item) => item.value !== "unknown"));
    const dates = $derived(dated.map((item) => Number(item.value)));
    const undated = $derived(years.find((item) => item.value === "unknown"));
    const selected = $derived(preview ?? yearBounds(value));
    const max = $derived(Math.max(1, ...years.map((item) => item.count)));
    const displayValue = $derived(preview ? preview[0] + "-" + preview[1] : value);
    const startIndex = $derived(
        selected
            ? Math.max(
                  0,
                  Math.min(
                      dates.length - 1,
                      dates.findIndex((date) => date >= selected[0]) === -1
                          ? dates.length - 1
                          : dates.findIndex((date) => date >= selected[0]),
                  ),
              )
            : 0,
    );
    const endIndex = $derived(
        selected
            ? Math.max(
                  startIndex,
                  dates.findLastIndex((date) => date <= selected[1]),
              )
            : dates.length - 1,
    );
    const rangeVisible = $derived(
        value !== "unknown" &&
            dates.length > 0 &&
            (!selected || (selected[0] <= dates[dates.length - 1] && selected[1] >= dates[0])),
    );
    const rangeLabel = $derived(
        displayValue === "all"
            ? "All years"
            : displayValue === "unknown"
              ? "Undated"
              : displayValue.replace("-", "–"),
    );

    function moveFocus(event: KeyboardEvent, index: number) {
        if (event.altKey || event.ctrlKey || event.metaKey) return;
        const last = dates.length - 1;
        const next =
            event.key === "ArrowLeft"
                ? Math.max(0, index - 1)
                : event.key === "ArrowRight"
                  ? Math.min(last, index + 1)
                  : event.key === "Home"
                    ? 0
                    : event.key === "End"
                      ? last
                      : null;
        if (next === null) return;
        event.preventDefault();
        const button = event.currentTarget as HTMLButtonElement;
        button.parentElement?.querySelectorAll("button")[next]?.focus();
    }

    function setDate(side: "start" | "end", date: number) {
        if (side === "start") onrange(date, Math.max(date, dates[endIndex]));
        else onrange(Math.min(date, dates[startIndex]), date);
    }
    function moveBoundary(side: "start" | "end", input: HTMLInputElement) {
        let from = startIndex;
        let to = endIndex;
        const date = Number(input.value);
        if (!dates.length || !Number.isFinite(date)) return;
        const match = dates.findIndex((year) => year >= date);
        const index = match === -1 ? dates.length - 1 : match;
        if (side === "start") from = Math.min(index, to);
        else to = Math.max(index, from);
        input.value = String(dates[side === "start" ? from : to]);
        onrange(dates[from], dates[to]);
    }
    function brush(node: HTMLDivElement) {
        let pointer: number | null = null;
        let start = 0;
        let startX = 0;
        let extended = false;
        let cells: { value: number; left: number; right: number }[] = [];
        function down(event: PointerEvent) {
            if (event.button !== 0 || !(event.target instanceof Element)) return;
            const button = event.target.closest<HTMLButtonElement>("button[data-year]");
            if (!button || (pointer !== null && pointer !== event.pointerId)) return;
            start = event.shiftKey && anchor !== null ? anchor : Number(button.dataset.year);
            startX = event.clientX;
            extended = false;
            suppressClick = false;
            pointer = event.pointerId;
            button.setPointerCapture(event.pointerId);
            cells = [...node.querySelectorAll<HTMLButtonElement>("button[data-year]")].map(
                (cell) => {
                    const rect = cell.getBoundingClientRect();
                    return { value: Number(cell.dataset.year), left: rect.left, right: rect.right };
                },
            );
        }
        function move(event: PointerEvent) {
            if (event.pointerId !== pointer || !cells.length) return;
            if (!extended && Math.abs(event.clientX - startX) < 5) return;
            extended = true;
            suppressClick = true;
            node.setPointerCapture(event.pointerId);
            const cell =
                cells.find((item) => event.clientX <= item.right) ?? cells[cells.length - 1];
            preview = [Math.min(start, cell.value), Math.max(start, cell.value)];
        }
        function up(event: PointerEvent) {
            if (event.pointerId !== pointer) return;
            if (extended && preview) onrange(preview[0], preview[1]);
            preview = null;
            pointer = null;
            setTimeout(() => {
                suppressClick = false;
            }, 0);
        }
        function cancel(event: PointerEvent) {
            if (event.type === "lostpointercapture" && event.target !== node) return;
            preview = null;
            pointer = null;
            if (event.type !== "lostpointercapture") suppressClick = false;
        }
        node.addEventListener("pointerdown", down);
        node.addEventListener("pointermove", move);
        node.addEventListener("pointerup", up);
        node.addEventListener("pointercancel", cancel);
        node.addEventListener("lostpointercapture", cancel);
        return {
            destroy() {
                node.removeEventListener("pointerdown", down);
                node.removeEventListener("pointermove", move);
                node.removeEventListener("pointerup", up);
                node.removeEventListener("pointercancel", cancel);
                node.removeEventListener("lostpointercapture", cancel);
            },
        };
    }
</script>

<section class="chronology" aria-label="Records by year">
    <header>
        <h2>{rangeLabel}</h2>
        {#if value !== "all"}<button
                type="button"
                class="reset-years"
                onclick={onclear}
                aria-label="Reset years"
                title="Reset years"><RotateCcw size={15} /></button
            >{/if}
        {#if undated}<button
                type="button"
                class="undated"
                aria-pressed={value === "unknown"}
                onclick={() => onselect("unknown")}
                >Undated <span>{undated.count.toLocaleString("en")}</span></button
            >{/if}
        {#if dates.length}
            <div class="date-fields">
                <label
                    >From
                    <select
                        aria-label="From year"
                        value={rangeVisible ? dates[startIndex] : ""}
                        onchange={(event) => setDate("start", Number(event.currentTarget.value))}
                    >
                        {#if !rangeVisible}<option disabled value="">—</option>{/if}
                        {#each dates as date}<option value={date}>{date}</option>{/each}
                    </select>
                </label>
                <label
                    >To
                    <select
                        aria-label="To year"
                        value={rangeVisible ? dates[endIndex] : ""}
                        onchange={(event) => setDate("end", Number(event.currentTarget.value))}
                    >
                        {#if !rangeVisible}<option disabled value="">—</option>{/if}
                        {#each dates as date}<option value={date}>{date}</option>{/each}
                    </select>
                </label>
            </div>
        {/if}
        <button type="button" class="record-link" onclick={recordCount ? onrecords : onfilters}>
            {recordCount.toLocaleString("en") + (recordCount === 1 ? " record" : " records")}
            {#if !recordCount}
                · Filters{/if}
            <ArrowUpRight size={15} aria-hidden="true" />
        </button>
    </header>
    <div
        class="timeline"
        class:brushing={!!preview}
        style:--cell={100 / Math.max(1, dates.length) + "%"}
        style:--start={(100 * startIndex) / Math.max(1, dates.length) + "%"}
        style:--end={(100 * (endIndex + 1)) / Math.max(1, dates.length) + "%"}
    >
        {#if rangeVisible}<div
                class="selection-window"
                class:all={value === "all" && !preview}
            ></div>{/if}
        <div class="year-bars" use:brush role="toolbar" aria-label="Trade years">
            {#each dated as item, index}
                {@const chosen =
                    displayValue !== "all" && matchesYear(Number(item.value), displayValue)}
                <button
                    type="button"
                    data-year={item.value}
                    tabindex={index === (focusedYear ?? startIndex) ? 0 : -1}
                    onfocus={() => (focusedYear = index)}
                    onkeydown={(event) => moveFocus(event, index)}
                    aria-label={item.value + ": " + item.count.toLocaleString("en") + " records"}
                    aria-pressed={chosen}
                    class:outside={displayValue !== "all" && !chosen}
                    title="Drag to select years"
                    onclick={(event) => {
                        if (suppressClick) {
                            suppressClick = false;
                            return;
                        }
                        onselect(item.value, event.shiftKey);
                    }}
                >
                    <span class="year-count">{item.count.toLocaleString("en")}</span>
                    <span class="bar-space"
                        ><span
                            class="year-bar"
                            style:height={item.count
                                ? Math.max(2, (item.count / max) * 100) + "%"
                                : "0%"}
                        ></span></span
                    >
                    <span
                        class="year-label"
                        class:minor={index % 5 !== 0 && index !== dated.length - 1}
                        >{item.value}</span
                    >
                </button>
            {/each}
        </div>
        {#if rangeVisible}
            <div class="range-track" role="group" aria-label="Year range">
                <input
                    type="range"
                    class="range-start"
                    aria-label="Start year"
                    aria-valuetext={String(selected?.[0] ?? dates[0])}
                    min={dates[0]}
                    max={dates[dates.length - 1]}
                    step="1"
                    value={dates[startIndex]}
                    oninput={(event) => moveBoundary("start", event.currentTarget)}
                />
                <input
                    type="range"
                    class="range-end"
                    aria-label="End year"
                    aria-valuetext={String(selected?.[1] ?? dates[dates.length - 1])}
                    min={dates[0]}
                    max={dates[dates.length - 1]}
                    step="1"
                    value={dates[endIndex]}
                    oninput={(event) => moveBoundary("end", event.currentTarget)}
                />
            </div>
        {/if}
    </div>
</section>

<style>
    .chronology {
        padding: 0.65rem var(--atlas-pad) 0.9rem;
        background: var(--paper);
        border-bottom: 1px solid var(--line);
    }
    header {
        display: flex;
        align-items: center;
        gap: 0.35rem 0.65rem;
        flex-wrap: wrap;
        min-height: 3rem;
        margin-bottom: 0.25rem;
    }
    h2 {
        margin: 0;
        font-family: var(--editorial-font, var(--serif));
        font-size: 1.5rem;
        font-weight: 450;
        letter-spacing: -0.03em;
        font-variant-numeric: lining-nums tabular-nums;
    }
    button {
        font: inherit;
        color: inherit;
        border-radius: 0;
    }
    .reset-years {
        display: grid;
        place-items: center;
        width: 2.75rem;
        height: 2.75rem;
        border: 0;
        background: none;
        color: var(--ink-soft);
    }
    .reset-years:hover {
        color: var(--madder);
    }
    .undated {
        margin-left: auto;
        display: flex;
        align-items: center;
        gap: 0.5rem;
        min-height: 2.75rem;
        border: 0;
        background: none;
        padding: 0.4rem 0.65rem;
        font-size: 0.8125rem;
        color: var(--ink-soft);
    }
    .undated[aria-pressed="true"] {
        color: var(--paper);
        background: var(--ink);
    }
    .undated span {
        font-variant-numeric: tabular-nums;
        font-size: 0.75rem;
    }
    .record-link {
        display: flex;
        align-items: center;
        gap: 0.45rem;
        padding: 0;
        border: 0;
        background: transparent;
        margin-left: auto;
        min-height: 2.75rem;
        font: 550 0.875rem/1.4 var(--sans);
        font-variant-numeric: tabular-nums;
        color: var(--madder);
    }
    .record-link:hover {
        text-decoration: underline;
        text-underline-offset: 0.3rem;
    }
    .date-fields,
    .date-fields label {
        display: flex;
        align-items: center;
        gap: 0.5rem;
    }
    .date-fields {
        margin-left: auto;
        gap: 1.25rem;
    }
    .date-fields label {
        color: var(--ink-soft);
        font-size: 0.8125rem;
    }
    .date-fields select {
        min-height: 2.75rem;
        padding: 0.35rem 0.55rem;
        border: 1px solid var(--line);
        border-radius: 0;
        background: var(--paper);
        font: 500 0.95rem/1.2 var(--sans);
        font-variant-numeric: tabular-nums;
    }
    .undated + .date-fields,
    .date-fields + .record-link {
        margin-left: 0.5rem;
    }
    @media (max-width: 790px) {
        .date-fields,
        .undated + .date-fields {
            order: 1;
            width: 100%;
            margin-left: 0;
        }
        .date-fields label {
            flex: 1;
        }
        .date-fields select {
            flex: 1;
            font-size: 1rem;
        }
        .date-fields + .record-link {
            margin-left: auto;
        }
        .undated {
            order: 2;
            margin: 0;
            padding-inline: 0;
        }
    }
    .timeline {
        position: relative;
        padding-bottom: 2rem;
        user-select: none;
    }
    .year-bars {
        display: flex;
        position: relative;
        touch-action: pan-y;
    }
    .year-bars button {
        flex: 1 1 0;
        min-width: 0;
        display: flex;
        flex-direction: column;
        align-items: stretch;
        padding: 0.2rem 3px 0.5rem;
        border: 0;
        background: transparent;
        position: relative;
        touch-action: pan-y;
        cursor: crosshair;
    }
    .year-count {
        text-align: center;
        font-size: 0.75rem;
        color: var(--ink-soft);
        font-variant-numeric: tabular-nums;
        opacity: 0;
        height: 1.25rem;
    }
    .bar-space {
        display: flex;
        align-items: end;
        justify-content: center;
        height: 3.8rem;
        border-bottom: 1px solid var(--line-strong);
    }
    .year-bar {
        display: block;
        width: 100%;
        background: var(--ink);
        opacity: 0.7;
        transition:
            height 180ms ease,
            opacity 180ms;
    }
    .year-label {
        text-align: center;
        font-size: 0.75rem;
        color: var(--ink-soft);
        padding-top: 0.6rem;
        font-variant-numeric: tabular-nums;
    }
    .year-bars button[aria-pressed="true"] .year-bar,
    .year-bars button:hover .year-bar,
    .year-bars button:focus-visible .year-bar {
        background: var(--madder);
        opacity: 1;
    }
    .year-bars button.outside .year-bar {
        opacity: 0.18;
    }
    .year-bars button:hover .year-count,
    .year-bars button:focus-visible .year-count {
        opacity: 1;
    }
    .brushing .year-bar {
        transition: none;
    }
    .selection-window {
        position: absolute;
        left: var(--start);
        width: calc(var(--end) - var(--start));
        top: 1.4rem;
        bottom: 0.75rem;
        border: 1px solid var(--madder);
        border-bottom-width: 2px;
        background: color-mix(in srgb, var(--madder) 5%, transparent);
        pointer-events: none;
    }
    .selection-window.all {
        border-color: var(--line-strong);
        background: transparent;
    }
    .range-track {
        position: absolute;
        left: 0;
        right: 0;
        bottom: -0.5rem;
        height: 2.75rem;
        pointer-events: none;
    }
    .range-track input {
        position: absolute;
        top: 0;
        width: calc(100% - var(--cell) + 22px);
        height: 2.75rem;
        margin: 0;
        padding: 0;
        appearance: none;
        background: transparent;
        pointer-events: none;
        outline: 0;
        touch-action: none;
    }
    .range-start {
        left: -11px;
    }
    .range-end {
        left: calc(var(--cell) - 11px);
    }
    .range-track input::-webkit-slider-runnable-track {
        height: 2px;
        background: transparent;
    }
    .range-track input::-moz-range-track {
        height: 2px;
        background: transparent;
    }
    .range-track input::-webkit-slider-thumb {
        box-sizing: border-box;
        appearance: none;
        pointer-events: auto;
        width: 22px;
        height: 30px;
        margin-top: -14px;
        border-radius: 4px;
        border: 1px solid var(--line-strong);
        background: linear-gradient(var(--ink), var(--ink)) center / 2px 10px no-repeat var(--paper);
        box-shadow: 0 1px 3px #0000000d;
        cursor: ew-resize;
    }
    .range-track input::-moz-range-thumb {
        box-sizing: border-box;
        pointer-events: auto;
        width: 22px;
        height: 30px;
        border-radius: 4px;
        border: 1px solid var(--line-strong);
        background: linear-gradient(var(--ink), var(--ink)) center / 2px 10px no-repeat var(--paper);
        box-shadow: 0 1px 3px #0000000d;
        cursor: ew-resize;
    }
    .range-track input:focus-visible::-webkit-slider-thumb {
        outline: 2px solid var(--madder);
        outline-offset: 3px;
    }
    .range-track input:focus-visible::-moz-range-thumb {
        outline: 2px solid var(--madder);
        outline-offset: 3px;
    }
    .range-track input:hover::-webkit-slider-thumb {
        border-color: var(--madder);
    }
    .range-track input:hover::-moz-range-thumb {
        border-color: var(--madder);
    }
    @media (max-width: 1100px) {
        .year-label.minor {
            visibility: hidden;
        }
        .year-count {
            font-size: 0.75rem;
            overflow: visible;
            position: relative;
            z-index: 2;
            min-width: 2rem;
            align-self: center;
            padding-inline: 0.15rem;
            background: var(--paper);
        }
        .year-label {
            align-self: center;
            white-space: nowrap;
        }
        .year-bars button:first-child .year-label {
            align-self: flex-start;
        }
        .year-bars button:last-child .year-label {
            align-self: flex-end;
        }
    }
    @media (max-width: 760px) {
        .chronology {
            padding-inline: 1rem;
        }
        .year-bars button {
            padding-inline: 1px;
        }
        h2 {
            font-size: 1.35rem;
        }
        .bar-space {
            height: 3.5rem;
        }
    }
    @media (prefers-reduced-motion: reduce) {
        .year-bar {
            transition: none;
        }
    }
</style>
