<script lang="ts">
    import { ArrowUpRight } from "@lucide/svelte";
    import type { TradeRecord } from "$lib/server/trade";
    import {
        atlasFields,
        facetOptions,
        metricUnits,
        measureRecords,
        type AtlasField,
        type AtlasFilters,
    } from "$lib/utils/atlas-selection";
    import {
        formatAtlasNumber as number,
        recordedValue,
        measurementRows,
    } from "$lib/utils/atlas-data";
    let {
        records,
        facetRecords,
        filters,
        field = $bindable<AtlasField>("color"),
        ontoggle,
        onbrowse,
        onrecords,
    }: {
        records: TradeRecord[];
        facetRecords: TradeRecord[];
        filters: AtlasFilters;
        field?: AtlasField;
        ontoggle: (field: AtlasField, value: string) => void;
        onbrowse: () => void;
        onrecords: (records: TradeRecord[], label: string) => void;
    } = $props();
    let chosenUnit = $state("");
    const units = $derived(metricUnits(records, "quantity"));
    const unit = $derived(
        units.includes(chosenUnit) ? chosenUnit : units.includes("ps.") ? "ps." : (units[0] ?? ""),
    );
    const quantity = $derived(measureRecords(records, "quantity", unit));
    const price = $derived(measureRecords(records, "price", unit));
    const value = $derived(recordedValue(records));
    const metrics = $derived([
        { key: "quantity" as const, label: "Quantity", unit, ...quantity },
        { key: "value" as const, label: "Recorded value", unit: "fl.", otherUnits: 0, ...value },
        {
            key: "pricePerUnit" as const,
            label: "Median price",
            unit: unit ? "fl. / " + unit : "",
            ...price,
        },
    ]);
    const options = $derived(facetOptions(facetRecords, filters, field));
    const maximum = $derived(Math.max(1, ...options.map((item) => item.count)));
    function inspect(
        key: "quantity" | "value" | "pricePerUnit",
        subset: "included" | "missing" | "other",
    ) {
        const rows = measurementRows(records, key, unit, subset);
        const label = metrics.find((metric) => metric.key === key)!.label;
        onrecords(
            rows,
            label +
                " · " +
                (subset === "included"
                    ? "Included"
                    : subset === "missing"
                      ? "Missing"
                      : "Other units") +
                (key !== "value" && subset !== "other" && unit ? " · " + unit : ""),
        );
    }
</script>

<section class="data-surface" aria-label="Selection data">
    <div class="measures">
        <header>
            <h2>Measures</h2>
            {#if units.length}<label
                    >Unit <select
                        aria-label="Measurement unit"
                        value={unit}
                        onchange={(event) => (chosenUnit = event.currentTarget.value)}
                    >
                        {#each units as option}<option value={option}>{option}</option>{/each}
                    </select></label
                >{/if}
        </header>
        <div class="metric-grid">
            {#each metrics as metric}
                <article>
                    <button
                        class="metric"
                        type="button"
                        disabled={!metric.measured}
                        onclick={() => inspect(metric.key, "included")}
                    >
                        <span>{metric.label}<ArrowUpRight size={15} /></span>
                        <strong
                            class:long={number(metric.value).length > 11}
                            title={metric.value?.toLocaleString("en", { maximumFractionDigits: 8 })}
                            >{number(metric.value)}</strong
                        >
                        <small>{metric.unit || "Unit unrecorded"}</small>
                    </button>
                    <div class="coverage" aria-label={metric.label + " coverage"}>
                        <button
                            type="button"
                            disabled={!metric.measured}
                            onclick={() => inspect(metric.key, "included")}
                            ><span>Included</span><b>{number(metric.measured)}</b></button
                        >
                        <button
                            type="button"
                            disabled={!metric.missing}
                            onclick={() => inspect(metric.key, "missing")}
                            ><span>Missing</span><b>{number(metric.missing)}</b></button
                        >
                        {#if metric.otherUnits}<button
                                type="button"
                                onclick={() => inspect(metric.key, "other")}
                                ><span>Other / unknown units</span><b>{number(metric.otherUnits)}</b
                                ></button
                            >{/if}
                    </div>
                </article>
            {/each}
        </div>
        {#if unit}<p class="unit-note">Units retained; piece sizes vary</p>{/if}
    </div>
    <div class="distribution">
        <header>
            <select bind:value={field} aria-label="Record field">
                {#each atlasFields as item}<option value={item.key}>{item.label}</option>{/each}
            </select>
            <span>Records</span>
        </header>
        <div class="bars">
            {#each options.slice(0, 6) as item}
                <button
                    type="button"
                    class:missing={!item.value}
                    aria-pressed={filters[field]?.includes(item.value) ?? false}
                    style:--amount={(item.count / maximum) * 100 + "%"}
                    onclick={() => ontoggle(field, item.value)}
                >
                    <span>{item.value || "Not recorded"}</span><strong>{number(item.count)}</strong>
                </button>
            {:else}<p>No records</p>{/each}
        </div>
        {#if options.length > 6}<button class="browse" type="button" onclick={onbrowse}
                >All values <span>{options.length}</span><ArrowUpRight size={15} /></button
            >{/if}
    </div>
</section>

<style>
    .data-surface {
        display: grid;
        grid-template-columns: minmax(0, 1.5fr) minmax(18rem, 1fr);
        border-bottom: 1px solid var(--line-strong);
    }
    button,
    select {
        font: inherit;
        color: inherit;
        border-radius: 0;
    }
    button {
        cursor: pointer;
    }
    button:disabled {
        cursor: default;
    }
    .measures,
    .distribution {
        min-width: 0;
        padding: clamp(1.25rem, 2.6vw, 3rem);
    }
    .measures {
        background: var(--paper);
    }
    .distribution {
        border-left: 1px solid var(--line);
    }
    header {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 1rem;
        min-height: 2.75rem;
        margin-bottom: 1.25rem;
    }
    h2 {
        margin: 0;
        font-size: 0.875rem;
        font-weight: 500;
    }
    label,
    header > span {
        font-size: 0.75rem;
        color: var(--ink-soft);
    }
    label {
        display: flex;
        align-items: center;
        gap: 0.65rem;
    }
    select {
        min-height: 2.75rem;
        max-width: 100%;
        border: 0;
        border-bottom: 1px solid var(--line-strong);
        background: transparent;
        font-size: 0.875rem;
        padding: 0.35rem 1.25rem 0.35rem 0.25rem;
    }
    .unit-note {
        margin: 1.25rem 0 0;
        font-size: 0.7rem;
        color: var(--ink-soft);
    }
    .metric-grid {
        display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr));
        gap: clamp(0.75rem, 2vw, 2rem);
    }
    .metric {
        display: flex;
        flex-direction: column;
        align-items: start;
        width: 100%;
        min-height: 9.8rem;
        padding: 1rem 0;
        text-align: left;
        background: transparent;
        border: 0;
        border-top: 1px solid var(--ink);
    }
    .metric > span {
        display: flex;
        align-items: center;
        justify-content: space-between;
        width: 100%;
        gap: 0.25rem;
        font-size: 0.75rem;
    }
    .metric strong {
        display: block;
        margin-top: 1.75rem;
        font-family: var(--editorial-font, var(--serif));
        font-size: clamp(1.5rem, 2.5vw, 3.25rem);
        font-weight: 400;
        letter-spacing: -0.06em;
        line-height: 1.1;
        overflow-wrap: anywhere;
        font-variant-numeric: tabular-nums;
    }
    .metric strong.long {
        font-size: clamp(1.1rem, 1.8vw, 2.25rem);
    }
    .metric small {
        display: block;
        margin-top: 0.5rem;
        font-size: 0.75rem;
        color: var(--ink-soft);
    }
    .metric:hover:not(:disabled) strong {
        color: var(--madder);
    }
    .coverage {
        border-top: 1px solid var(--line);
        padding-top: 0.75rem;
    }
    .coverage button {
        display: flex;
        justify-content: space-between;
        align-items: center;
        gap: 0.4rem;
        width: 100%;
        padding: 0.35rem 0;
        min-height: 2rem;
        background: none;
        border: 0;
        text-align: left;
        font-size: 0.7rem;
        color: var(--ink-soft);
    }
    .coverage b {
        font-weight: 500;
        font-variant-numeric: tabular-nums;
        color: var(--ink);
    }
    .coverage button:disabled {
        opacity: 0.55;
    }
    .coverage button:hover:not(:disabled) {
        text-decoration: underline;
    }
    .bars {
        display: grid;
        gap: 0.3rem;
    }
    .bars button {
        position: relative;
        isolation: isolate;
        display: flex;
        justify-content: space-between;
        align-items: center;
        gap: 1rem;
        width: 100%;
        min-height: 2.75rem;
        padding: 0.7rem 0.8rem;
        border: 0;
        background: transparent;
        text-align: left;
        font-size: 0.8125rem;
    }
    .bars button::before {
        content: "";
        position: absolute;
        z-index: -1;
        inset: 0 auto 0 0;
        width: var(--amount);
        background: color-mix(in srgb, var(--ink) 7%, transparent);
        transition: width 180ms ease;
    }
    .bars button:hover::before {
        background: color-mix(in srgb, var(--madder) 20%, transparent);
    }
    .bars button[aria-pressed="true"] {
        box-shadow: inset 3px 0 0 var(--madder);
    }
    .bars button[aria-pressed="true"]::before {
        background: color-mix(in srgb, var(--madder) 18%, transparent);
    }
    .bars span {
        overflow-wrap: anywhere;
    }
    .bars strong {
        flex-shrink: 0;
        font-weight: 500;
        font-variant-numeric: tabular-nums;
    }
    .bars .missing {
        color: var(--ink-soft);
    }
    .bars p {
        font-size: 0.875rem;
        color: var(--ink-soft);
    }
    .browse {
        display: flex;
        align-items: center;
        gap: 0.75rem;
        width: 100%;
        min-height: 2.75rem;
        margin-top: 0.6rem;
        padding: 0.5rem 0;
        border: 0;
        background: transparent;
        font-size: 0.75rem;
    }
    .browse span {
        margin-left: auto;
        font-variant-numeric: tabular-nums;
    }
    @media (max-width: 1000px) {
        .data-surface {
            grid-template-columns: 1fr;
        }
        .distribution {
            border-left: 0;
            border-top: 1px solid var(--line);
        }
        .metric strong {
            font-size: clamp(1.6rem, 5vw, 3.5rem);
        }
        .metric {
            min-height: 9rem;
        }
    }
    @media (max-width: 600px) {
        .metric-grid {
            grid-template-columns: 1fr;
            gap: 1rem;
        }
        .metric-grid article {
            display: grid;
            grid-template-columns: minmax(0, 1.2fr) minmax(0, 1fr);
            gap: 1.25rem;
        }
        .metric {
            min-height: 0;
            padding-block: 0.8rem;
        }
        .metric strong {
            margin-top: 1rem;
            font-size: 2.2rem;
        }
        .metric strong.long {
            font-size: clamp(1.15rem, 4.5vw, 2rem);
        }
        .coverage {
            border-color: var(--ink);
            padding-top: 0.5rem;
        }
        .coverage button {
            min-height: 2.5rem;
        }
    }
    @media (prefers-reduced-motion: reduce) {
        .bars button::before {
            transition: none;
        }
    }
</style>
