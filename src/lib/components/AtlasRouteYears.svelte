<script module lang="ts">
    // Column -1 is the sticky route name. The first year starts in the next cell.
    export function routeYearTarget(
        table: HTMLTableElement,
        row: number,
        column: number,
        event: KeyboardEvent,
    ) {
        if (event.altKey || event.metaKey) return;
        const rows = table.tBodies[0].rows;
        const last = rows[row].cells.length - 2;
        switch (event.key) {
            case "ArrowDown":
                row++;
                break;
            case "ArrowUp":
                row--;
                break;
            case "ArrowLeft":
                column--;
                break;
            case "ArrowRight":
                column++;
                break;
            case "Home":
                column = -1;
                if (event.ctrlKey) row = 0;
                break;
            case "End":
                column = last;
                if (event.ctrlKey) row = rows.length - 1;
                break;
            default:
                return;
        }
        const targetRow = rows[Math.max(0, Math.min(rows.length - 1, row))];
        return targetRow.cells[Math.max(-1, Math.min(last, column)) + 1].querySelector("button");
    }
</script>

<script lang="ts">
    import { ArrowRight, ArrowUpRight } from "@lucide/svelte";
    import type { atlasRouteYears } from "$lib/utils/atlas";
    import { matchesYear } from "$lib/utils/atlas-selection";

    let {
        matrix,
        year,
        selected,
        onroute,
        oncell,
        onrecords,
    }: {
        matrix: ReturnType<typeof atlasRouteYears>;
        year: string;
        selected: string;
        onroute: (route: string) => void;
        oncell: (route: string, year: string) => void;
        onrecords: () => void;
    } = $props();

    const label = (date: number | null) => (date === null ? "Undated" : String(date));
    const value = (date: number | null) => String(date ?? "unknown");
    const format = (n: number) => n.toLocaleString("en");
    const recordCount = (n: number) => (n === 1 ? "1 record" : format(n) + " records");
    const place = (name: string) => name || "Not recorded";
    const short = (name: string) => place(name).split(" (")[0];
    const selectedRow = $derived(matrix.rows.findIndex((row) => row.id === selected));
    const selectedColumn = $derived(
        year === "all" ? -1 : matrix.dates.findIndex((date) => matchesYear(date, year)),
    );
    const exact = $derived(
        selectedRow >= 0 && selectedColumn >= 0 && value(matrix.dates[selectedColumn]) === year,
    );
    type Cell = { row: number; column: number };
    let focus = $state<Cell | null>(null);
    let hover = $state<Cell | null>(null);
    const cursor = $derived(
        focus ?? { row: Math.max(0, selectedRow), column: Math.max(0, selectedColumn) },
    );
    const point = $derived(hover ?? focus ?? (exact ? cursor : null));
    const route = $derived(point && matrix.rows[point.row]);
    let table = $state<HTMLTableElement>();

    // Scroll the table only. A shared link should never move the whole page on load.
    $effect(() => {
        if (!table || (selectedRow < 0 && selectedColumn < 0)) return;
        const scroller = table.parentElement;
        const row = table.tBodies[0].rows[Math.max(0, selectedRow)];
        const target = row?.cells[Math.max(0, selectedColumn) + 1];
        if (!scroller || !target) return;
        const rect = target.getBoundingClientRect();
        const box = scroller.getBoundingClientRect();
        if (selectedRow >= 0 && (rect.top < box.top + 36 || rect.bottom > box.bottom))
            scroller.scrollTop += rect.top - box.top - box.height / 2;
        if (
            selectedColumn >= 0 &&
            (rect.left < box.left + table.rows[0].cells[0].offsetWidth || rect.right > box.right)
        )
            scroller.scrollLeft += rect.left - box.left - box.width * 0.65;
    });

    function move(event: KeyboardEvent, row: number, column: number) {
        if (!table) return;
        const target = routeYearTarget(table, row, column, event);
        if (!target) return;
        event.preventDefault();
        hover = null;
        target.focus();
    }
</script>

<div class="matrix">
    {#if matrix.rows.length}
        <div class="scroll">
            <table
                bind:this={table}
                aria-label="Records by route and year"
                style:--columns={matrix.dates.length}
            >
                <thead>
                    <tr>
                        <th scope="col">All years</th>
                        {#each matrix.dates as date, column}
                            <th
                                scope="col"
                                class:chosen={year !== "all" && matchesYear(date, year)}
                            >
                                <span
                                    class:sr-only={column % 5 !== 0 &&
                                        column !== matrix.dates.length - 1}
                                >
                                    {label(date)}
                                </span>
                            </th>
                        {/each}
                    </tr>
                </thead>
                <tbody>
                    {#each matrix.rows as item, row}
                        {@const from = place(item.origin)}
                        {@const to = place(item.destination)}
                        {@const title = from + " → " + to}
                        <tr class:active={selected === item.id}>
                            <th scope="row">
                                <button
                                    type="button"
                                    {title}
                                    aria-label={title + ", " + recordCount(item.count)}
                                    aria-pressed={selected === item.id}
                                    tabindex={cursor.row === row && cursor.column === -1 ? 0 : -1}
                                    onkeydown={(e) => move(e, row, -1)}
                                    onfocus={() => (focus = { row, column: -1 })}
                                    onblur={() => (focus = null)}
                                    onmouseenter={() => (hover = { row, column: -1 })}
                                    onmouseleave={() => (hover = null)}
                                    onclick={() => onroute(item.id)}
                                >
                                    <span>{short(item.origin)}</span>
                                    <span><ArrowRight size={12} /> {short(item.destination)}</span>
                                </button>
                            </th>
                            {#each item.counts as count, column}
                                {@const date = matrix.dates[column]}
                                {@const inside =
                                    (!selected || selected === item.id) && matchesYear(date, year)}
                                <td>
                                    <button
                                        type="button"
                                        aria-label={title +
                                            ", " +
                                            label(date) +
                                            ", " +
                                            recordCount(count)}
                                        aria-pressed={exact && inside}
                                        class:outside={!inside}
                                        class:highlight={inside && (selected || year !== "all")}
                                        tabindex={cursor.row === row && cursor.column === column
                                            ? 0
                                            : -1}
                                        onkeydown={(e) => move(e, row, column)}
                                        onfocus={() => (focus = { row, column })}
                                        onblur={() => (focus = null)}
                                        onmouseenter={() => (hover = { row, column })}
                                        onmouseleave={() => (hover = null)}
                                        onclick={() => oncell(item.id, value(date))}
                                    >
                                        <span
                                            style:opacity={count
                                                ? 0.22 + 0.78 * Math.sqrt(count / matrix.peak)
                                                : 0}
                                        ></span>
                                    </button>
                                </td>
                            {/each}
                        </tr>
                    {/each}
                </tbody>
            </table>
        </div>
        <div class="readout">
            {#if point && route}
                <span>{place(route.origin)} → {place(route.destination)}</span>
                <strong
                    >{point.column === -1 ? "All years" : label(matrix.dates[point.column])} ·
                    {recordCount(
                        point.column === -1 ? route.count : route.counts[point.column],
                    )}</strong
                >
            {:else}
                <span>Records per year</span>
                <strong>0 <i></i> {format(matrix.peak)}</strong>
            {/if}
            {#if exact}
                <button type="button" onclick={onrecords}
                    >Selected records <ArrowUpRight size={14} /></button
                >
            {/if}
        </div>
    {:else}
        <p>No trade records</p>
    {/if}
</div>

<style>
    .matrix {
        min-height: 0;
        display: grid;
        grid-template-rows: minmax(0, 1fr) auto;
        margin: 0.7rem 1.25rem 0;
        font-size: 0.8125rem;
        font-variant-numeric: tabular-nums;
        container-type: inline-size;
    }
    .scroll {
        overflow: auto;
        scrollbar-width: thin;
        scrollbar-color: var(--map-muted) var(--map-bg);
        --name-width: clamp(7.5rem, 29cqw, 14rem);
        --cell: 1.5rem;
        scroll-padding: 2.4rem 0 0 var(--name-width);
    }
    table {
        table-layout: fixed;
        width: max(100%, calc(var(--name-width) + var(--cell) * var(--columns)));
        border-spacing: 0;
    }
    th,
    td {
        padding: 0;
    }
    th {
        background: var(--map-bg);
        font-weight: 500;
        color: var(--map-muted);
        text-align: left;
        position: sticky;
        z-index: 1;
    }
    th:first-child {
        width: var(--name-width);
        left: 0;
    }
    thead th {
        top: 0;
        height: 2.25rem;
        font-size: 0.75rem;
        z-index: 2;
    }
    thead th:first-child {
        z-index: 3;
    }
    thead th:last-child span {
        float: right;
    }
    .active th,
    .chosen {
        color: var(--map-accent);
    }
    button {
        font: inherit;
        color: inherit;
        border: 0;
        background: transparent;
        text-align: left;
        padding: 0;
    }
    tbody th button {
        display: block;
        width: 100%;
        padding: 0.35rem 0.5rem 0.35rem 0;
        height: 3.25rem;
        border-top: 1px solid var(--map-line);
    }
    tbody th span {
        display: block;
        white-space: nowrap;
        overflow: hidden;
        text-overflow: ellipsis;
    }
    tbody th span + span {
        color: var(--map-fg);
    }
    tbody th button:hover {
        color: var(--map-accent);
    }
    td button {
        position: relative;
        display: block;
        width: 100%;
        height: 3.1rem;
        padding: 1px;
    }
    td button::before,
    td span {
        position: absolute;
        inset: 1px;
        background: var(--map-accent);
    }
    td button::before {
        content: "";
        background: #ffffff0c;
    }
    td button.outside {
        opacity: 0.43;
    }
    .highlight,
    td button:hover,
    td button:focus-visible {
        outline: 1px solid var(--map-accent);
        outline-offset: -2px;
        opacity: 1;
    }
    td button[aria-pressed="true"],
    td button:hover,
    tbody button:focus-visible {
        outline: 2px solid var(--map-fg);
        outline-offset: -2px;
    }
    @media (forced-colors: active) {
        td span {
            forced-color-adjust: none;
            background: CanvasText;
        }
        tbody button:focus-visible,
        tbody button[aria-pressed="true"] {
            outline: 2px solid Highlight;
            outline-offset: -2px;
        }
    }
    .readout,
    strong,
    .readout button {
        flex: none;
        display: flex;
        align-items: center;
        gap: 0.65rem;
    }
    .readout {
        min-height: 4.5rem;
        border-top: 1px solid var(--map-line);
        line-height: 1.3;
        color: var(--map-muted);
        padding-block: 0.45rem;
    }
    .readout button {
        min-height: 2.75rem;
        color: var(--map-fg);
    }
    strong {
        color: var(--map-accent);
        font-weight: 500;
        white-space: nowrap;
        margin-left: auto;
    }
    i {
        width: 5rem;
        height: 0.55rem;
        background: linear-gradient(to right, #ffffff0c, var(--map-accent));
    }
    @media (pointer: coarse) {
        .scroll {
            --cell: 2rem;
        }
    }
    @container (max-width: 30rem) {
        .readout {
            flex-wrap: wrap;
            gap: 0.2rem 0.65rem;
        }
        .readout span {
            width: 100%;
        }
        strong {
            margin-left: 0;
        }
        .readout button {
            margin-left: auto;
        }
    }
</style>
