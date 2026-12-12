<script lang="ts">
    import { ArrowUpRight, Download, X, Image as ImageIcon } from "@lucide/svelte";
    import {
        atlasFields,
        routeLabel,
        metricUnits,
        measureRecords,
        type AtlasMetric,
        type AtlasScope,
    } from "$lib/utils/atlas-selection";
    import { atlasYearCounts, atlasRouteId, type AtlasEntry } from "$lib/utils/atlas";
    import { formatAtlasNumber as number } from "$lib/utils/atlas-data";
    import type { TradeRecord } from "$lib/server/trade";
    type Item = { scope: AtlasScope; entry: AtlasEntry; records: TradeRecord[] };
    let {
        items,
        onremove,
        onopen,
        onimage,
        onrecords,
        onexport,
    }: {
        items: Item[];
        onremove: (index: number) => void;
        onopen: (scope: AtlasScope) => void;
        onimage: (scope: AtlasScope) => void;
        onrecords: (records: TradeRecord[], label: string) => void;
        onexport: (item: Item) => void;
    } = $props();
    let metric = $state<AtlasMetric>("records");
    let hoveredYear = $state<number | null>(null);
    let unit = $state("");
    const units = $derived(
        metricUnits(
            items.flatMap((item) => item.records),
            metric,
        ),
    );
    const activeUnit = $derived(
        units.includes(unit) ? unit : units.includes("ps.") ? "ps." : (units[0] ?? ""),
    );
    const views = $derived(
        items.map((item) => ({
            ...item,
            image:
                item.entry.images.find((image) => image.id === item.scope.image) ??
                item.entry.images[0],
            stats: measureRecords(item.records, metric, activeUnit),
            sources: new Set(item.records.map((r) => r.source).filter(Boolean)).size,
            routes: new Set(item.records.map(atlasRouteId)).size,
            years: atlasYearCounts(item.records),
        })),
    );
    const years = $derived.by(() => {
        const dates = views.flatMap((view) =>
            [...view.years.keys()].filter((year) => year !== null),
        );
        if (!dates.length) return [];
        const first = Math.min(...dates);
        return Array.from({ length: Math.max(...dates) - first + 1 }, (_, i) => first + i);
    });
    const yearMax = $derived(Math.max(1, ...views.flatMap((item) => [...item.years.values()])));
</script>

<div class="comparison">
    <div class="comparison-tools">
        <label
            >Measure<select bind:value={metric}>
                <option value="records">Records</option><option value="quantity">Quantity</option
                ><option value="price">Unit price</option>
            </select></label
        >
        {#if metric !== "records"}
            <label
                >Unit
                <div class="unit-control">
                    {#if metric === "price"}<span>fl. /</span>{/if}<select
                        value={activeUnit}
                        onchange={(event) => (unit = event.currentTarget.value)}
                        disabled={!units.length}
                    >
                        {#each units as value}<option {value}>{value}</option>{:else}<option
                                value="">Not recorded</option
                            >{/each}
                    </select>
                </div></label
            >
        {/if}
    </div>
    <div class="comparison-scroll">
        <table style:--columns={items.length}>
            <thead
                ><tr
                    ><td></td>
                    {#each views as item, index}
                        <th scope="col">
                            <div class="column-heading">
                                <h3>{item.entry.name}</h3>
                                <button
                                    type="button"
                                    aria-label="Remove selection"
                                    onclick={() => onremove(index)}><X size={18} /></button
                                >
                            </div>
                            {#if item.image}<button
                                    type="button"
                                    class="comparison-image"
                                    aria-label="Inspect image"
                                    onclick={() => onimage(item.scope)}
                                    ><img
                                        src={item.image.thumbnail}
                                        alt={item.image.title}
                                    /></button
                                >
                                <p class="image-date">{item.image.date || "Undated image"}</p>
                            {:else}<div class="comparison-image missing">
                                    <ImageIcon size={25} /><span>No collection image</span>
                                </div>{/if}
                        </th>
                    {/each}
                </tr></thead
            >
            <tbody>
                <tr
                    ><th scope="row">Company</th>{#each views as item}<td
                            >{item.scope.company || "All"}</td
                        >{/each}</tr
                >
                <tr
                    ><th scope="row">Years</th>{#each views as item}<td
                            >{item.scope.year === "all"
                                ? "All years"
                                : item.scope.year === "unknown"
                                  ? "Undated"
                                  : item.scope.year.replace("-", "–")}</td
                        >{/each}</tr
                >
                <tr
                    ><th scope="row">Selection</th>{#each views as item}<td>
                            {#if item.scope.route}<span class="scope-value"
                                    >{routeLabel(item.scope.route)}</span
                                >{/if}
                            {#each atlasFields.filter((field) => item.scope.filters[field.key]?.length) as field}
                                <span class="scope-value"
                                    ><strong>{field.label}</strong>
                                    {item.scope.filters[field.key]!.map(
                                        (value) => value || "Not recorded",
                                    ).join(" / ")}</span
                                >
                            {/each}
                            {#if !item.scope.route && !atlasFields.some((field) => item.scope.filters[field.key]?.length)}—{/if}
                        </td>{/each}</tr
                >
                <tr class="count-row"
                    ><th scope="row">Records</th>{#each views as item}<td
                            ><button
                                type="button"
                                class="record-link"
                                onclick={() => onrecords(item.records, item.entry.name)}
                                >{number(item.records.length)}<ArrowUpRight size={16} /></button
                            ></td
                        >{/each}</tr
                >
                {#if metric !== "records"}
                    <tr class="measure-row"
                        ><th scope="row"
                            >{metric === "quantity" ? "Total quantity" : "Median price"}</th
                        >{#each views as item}<td>{number(item.stats.value)}</td>{/each}</tr
                    >
                    <tr
                        ><th scope="row">Measured records</th>{#each views as item}<td
                                >{number(item.stats.measured)}</td
                            >{/each}</tr
                    >
                    <tr
                        ><th scope="row">Missing values</th>{#each views as item}<td
                                >{number(item.stats.missing)}</td
                            >{/each}</tr
                    >
                    <tr
                        ><th scope="row">Other / unknown units</th>{#each views as item}<td
                                >{number(item.stats.otherUnits)}</td
                            >{/each}</tr
                    >
                    {#if metric === "price"}<tr
                            ><th scope="row">Minimum</th>{#each views as item}<td
                                    >{number(item.stats.min)}</td
                                >{/each}</tr
                        ><tr
                            ><th scope="row">Maximum</th>{#each views as item}<td
                                    >{number(item.stats.max)}</td
                                >{/each}</tr
                        >{/if}
                {/if}
                <tr
                    ><th scope="row">Routes</th>{#each views as item}<td>{number(item.routes)}</td
                        >{/each}</tr
                >
                <tr
                    ><th scope="row">Sources</th>{#each views as item}<td>{number(item.sources)}</td
                        >{/each}</tr
                >
                {#if years.length}
                    <tr class="timeline-row"
                        ><th scope="row">Records by year</th>{#each views as item}<td>
                                <div class="year-chart">
                                    {#each years as year}{@const count = item.years.get(year) ?? 0}
                                        <button
                                            type="button"
                                            disabled={!count}
                                            class:highlighted={hoveredYear === year}
                                            onmouseenter={() => (hoveredYear = year)}
                                            onmouseleave={() => (hoveredYear = null)}
                                            onfocus={() => (hoveredYear = year)}
                                            onblur={() => (hoveredYear = null)}
                                            aria-label={year + ": " + count + " records"}
                                            title={year + " · " + count}
                                            onclick={() =>
                                                onrecords(
                                                    item.records.filter((r) => r.year === year),
                                                    item.entry.name + " · " + year,
                                                )}
                                        >
                                            <span
                                                style:height={count
                                                    ? Math.max(2, (count / yearMax) * 100) + "%"
                                                    : "0%"}
                                            ></span>
                                        </button>
                                    {/each}
                                </div>
                                <div class="year-axis">
                                    <span>{years[0]}</span><span>{years.at(-1)}</span>
                                </div>
                                <div class="year-inspector">
                                    <select
                                        aria-label="Inspect year"
                                        value=""
                                        onchange={(event) => {
                                            const date = Number(event.currentTarget.value);
                                            if (!event.currentTarget.value) return;
                                            event.currentTarget.value = "";
                                            onrecords(
                                                item.records.filter(
                                                    (record) => record.year === date,
                                                ),
                                                item.entry.name + " · " + date,
                                            );
                                        }}
                                    >
                                        <option value="">Inspect year</option>
                                        {#each years as date}<option
                                                value={String(date)}
                                                disabled={!item.years.get(date)}
                                                >{date} · {number(
                                                    item.years.get(date) ?? 0,
                                                )}</option
                                            >{/each}
                                    </select>
                                    {#if hoveredYear !== null}<span
                                            >{hoveredYear} · {number(
                                                item.years.get(hoveredYear) ?? 0,
                                            )}</span
                                        >{/if}
                                </div>
                            </td>{/each}</tr
                    >
                {/if}
                {#if views.some((item) => item.years.has(null))}
                    <tr
                        ><th scope="row">Undated records</th>{#each views as item}<td
                                >{number(item.years.get(null) ?? 0)}</td
                            >{/each}</tr
                    >
                {/if}
                <tr class="column-actions"
                    ><td></td>{#each views as item}<td>
                            <button type="button" onclick={() => onopen(item.scope)}
                                >Open selection <ArrowUpRight size={15} /></button
                            >
                            <button
                                type="button"
                                onclick={() => onexport(item)}
                                disabled={!item.records.length}><Download size={15} />CSV</button
                            >
                        </td>{/each}</tr
                >
            </tbody>
        </table>
    </div>
    {#if metric !== "records"}<p class="unit-note">Units retained; piece sizes vary</p>{/if}
</div>

<style>
    .comparison {
        padding: 1.4rem 1.5rem 2rem;
    }
    .comparison-tools {
        display: flex;
        gap: 1rem;
        margin-bottom: 1rem;
        align-items: end;
    }
    .comparison-tools label {
        display: grid;
        gap: 0.35rem;
        font-size: 0.8rem;
        color: var(--ink-soft);
    }
    select {
        min-height: 2.75rem;
        padding: 0.4rem 0.8rem;
        background: var(--paper);
        border: 1px solid var(--line-strong);
        color: var(--ink);
        font: inherit;
        border-radius: 0;
    }
    .unit-control {
        display: flex;
        align-items: center;
        gap: 0.5rem;
    }
    button {
        color: var(--ink);
        font: inherit;
        cursor: pointer;
        border-radius: 0;
    }
    .comparison-scroll {
        overflow: auto;
    }
    table {
        table-layout: fixed;
        border-collapse: collapse;
        width: 100%;
        min-width: calc(9rem + var(--columns) * 16rem);
        font-size: 0.85rem;
    }
    th,
    td {
        text-align: left;
        padding: 0.75rem 1rem;
        vertical-align: top;
        border-bottom: 1px solid var(--line);
        font-weight: 450;
    }
    th:first-child,
    td:first-child {
        width: 9rem;
        padding-left: 0;
        color: var(--ink-soft);
    }
    td {
        font-variant-numeric: tabular-nums;
    }
    thead th {
        padding-top: 0;
    }
    .column-heading {
        display: flex;
        align-items: start;
        justify-content: space-between;
        gap: 0.75rem;
        min-height: 3.5rem;
    }
    h3 {
        font-family: var(--editorial-font, var(--serif));
        font-size: clamp(1.6rem, 2.6vw, 2.6rem);
        line-height: 1.12;
        font-weight: 450;
        margin: 0;
        color: var(--ink);
    }
    .column-heading button {
        min-width: 2rem;
        min-height: 2rem;
        display: grid;
        place-items: center;
        border: 0;
        background: transparent;
    }
    .comparison-image {
        width: 100%;
        height: clamp(14rem, 30svh, 24rem);
        border: 0;
        background: var(--paper-deep);
        padding: 0.6rem;
        display: grid;
        place-items: center;
        margin-top: 0.5rem;
    }
    .comparison-image img {
        max-width: 100%;
        max-height: 100%;
        object-fit: contain;
        width: auto;
        height: auto;
    }
    .comparison-image.missing {
        display: flex;
        flex-direction: column;
        justify-content: center;
        gap: 0.6rem;
        color: var(--ink-soft);
        font-size: 0.8125rem;
    }
    .image-date {
        font-size: 0.8125rem;
        margin: 0.5rem 0 0;
        color: var(--ink-soft);
    }
    .scope-value {
        display: block;
        font-size: 0.8125rem;
        margin-bottom: 0.4rem;
        overflow-wrap: anywhere;
    }
    .scope-value strong {
        font-weight: 450;
        color: var(--ink-soft);
        margin-right: 0.3rem;
    }
    .record-link {
        display: inline-flex;
        align-items: center;
        gap: 0.6rem;
        background: none;
        border: 0;
        padding: 0.2rem 0;
        font-size: 2.5rem;
        font-family: var(--editorial-font, var(--serif));
        font-weight: 450;
        letter-spacing: -0.03em;
        min-height: 2.75rem;
    }
    .count-row th,
    .measure-row th {
        vertical-align: middle;
    }
    .measure-row td {
        font-size: 1.4rem;
        color: var(--madder);
    }
    .year-chart {
        display: flex;
        align-items: end;
        height: 5rem;
        gap: 2px;
    }
    .year-chart button {
        flex: 1;
        min-width: 0.35rem;
        align-self: stretch;
        display: flex;
        align-items: end;
        padding: 0;
        border: 0;
        background: var(--paper-deep);
    }
    .year-chart button span {
        display: block;
        width: 100%;
        background: var(--ink);
    }
    .year-chart button:hover:not(:disabled) span {
        background: var(--madder);
    }
    .year-chart button:disabled {
        cursor: default;
    }
    .year-axis {
        display: flex;
        justify-content: space-between;
        color: var(--ink-soft);
        font-size: 0.75rem;
        margin-top: 0.3rem;
    }
    .column-actions td {
        border-bottom: 0;
    }
    .column-actions button {
        display: inline-flex;
        align-items: center;
        gap: 0.4rem;
        border: 1px solid var(--line);
        background: none;
        padding: 0.5rem 0.6rem;
        font-size: 0.8125rem;
        margin: 0.2rem 0.3rem 0.2rem 0;
        min-height: 2.75rem;
    }
    .unit-note {
        color: var(--ink-soft);
        font-size: 0.8125rem;
        margin: 1rem 0 0;
    }
    @media (max-width: 640px) {
        .comparison {
            padding: 1rem;
        }
        table {
            min-width: calc(7rem + var(--columns) * 15rem);
        }
        th:first-child,
        td:first-child {
            width: 7rem;
        }
    }

    .comparison-tools {
        padding-bottom: 0.75rem;
        border-bottom: 1px solid var(--line);
    }
    .comparison-image {
        padding: 1.1rem;
        cursor: zoom-in;
    }
    .year-chart button.highlighted span {
        background: var(--madder);
    }
    .year-chart button.highlighted {
        outline: 1px solid var(--madder);
        outline-offset: 1px;
    }
    .year-inspector {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 0.5rem;
        padding-top: 0.5rem;
        min-height: 3rem;
    }
    .year-inspector select {
        font-size: 0.8125rem;
        max-width: 9rem;
        padding-inline: 0.4rem;
        min-height: 2.5rem;
        border-color: var(--line);
    }
    .year-inspector > span {
        font-size: 0.75rem;
        color: var(--ink-soft);
    }
    @media (max-width: 640px) {
        .year-inspector {
            flex-wrap: wrap;
        }
    }
</style>
