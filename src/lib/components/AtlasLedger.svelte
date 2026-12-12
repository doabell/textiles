<script lang="ts">
    import { tick } from "svelte";
    import { ArrowDown, ArrowUp, ArrowUpRight, ChevronLeft, ChevronRight } from "@lucide/svelte";
    import TradeRecordCard from "$lib/components/TradeRecordCard.svelte";
    import {
        formatAtlasNumber as number,
        ledgerColumns,
        sortLedger,
        type LedgerColumn,
    } from "$lib/utils/atlas-data";
    import type { AtlasField } from "$lib/utils/atlas-selection";
    import type { TradeRecord } from "$lib/server/trade";
    let {
        records,
        pinnedIds,
        onpin,
        ontextile,
        onrelated,
    }: {
        records: TradeRecord[];
        pinnedIds: number[];
        onpin: (id: number) => void;
        ontextile: (record: TradeRecord) => void;
        onrelated: (field: AtlasField, value: string) => void;
    } = $props();
    let sort = $state<LedgerColumn>("id");
    let descending = $state(false);
    let page = $state(0);
    let selectedId = $state<number | null>(null);
    let detail = $state<HTMLDivElement | undefined>();
    const sorted = $derived(sortLedger(records, sort, descending));
    const pages = $derived(Math.max(1, Math.ceil(sorted.length / 40)));
    const visible = $derived(sorted.slice(page * 40, (page + 1) * 40));
    const selected = $derived(visible.find((record) => record.id === selectedId) ?? visible[0]);
    $effect(() => {
        sorted;
        page = 0;
        selectedId = null;
    });
    function order(key: LedgerColumn) {
        if (sort === key) descending = !descending;
        else {
            sort = key;
            descending = false;
        }
    }
    async function inspect(id: number) {
        selectedId = id;
        await tick();
        if (window.innerWidth <= 1000) {
            detail?.scrollIntoView({ block: "start", behavior: "instant" });
            detail?.focus({ preventScroll: true });
        }
    }
</script>

<div class="ledger">
    <div class="ledger-main">
        <!-- svelte-ignore a11y_no_noninteractive_tabindex (The table scrolls horizontally and vertically.) -->
        <div class="ledger-scroll" role="region" aria-label="Trade records" tabindex="0">
            <table>
                <thead
                    ><tr>
                        {#each ledgerColumns as column}
                            <th
                                scope="col"
                                aria-sort={sort === column.key
                                    ? descending
                                        ? "descending"
                                        : "ascending"
                                    : "none"}
                            >
                                <button
                                    type="button"
                                    onclick={() => order(column.key)}
                                    aria-label={column.key === "quantity"
                                        ? "Sort quantity within units"
                                        : column.key === "pricePerUnit"
                                          ? "Sort price within units"
                                          : "Sort " + column.label}
                                >
                                    {column.label}
                                    {#if sort === column.key}{#if descending}<ArrowDown
                                                size={12}
                                            />{:else}<ArrowUp size={12} />{/if}{/if}
                                </button>
                            </th>
                        {/each}
                    </tr></thead
                >
                <tbody>
                    {#each visible as record (record.id)}
                        <!-- svelte-ignore a11y_click_events_have_key_events, a11y_no_noninteractive_element_interactions (The record button provides the same action by keyboard.) -->
                        <tr
                            class:selected={selected?.id === record.id}
                            onclick={() => inspect(record.id)}
                        >
                            {#each ledgerColumns as column}
                                <td
                                    class:numeric={["quantity", "value", "pricePerUnit"].includes(
                                        column.key,
                                    )}
                                >
                                    {#if column.key === "id"}
                                        <button
                                            type="button"
                                            class="record-button"
                                            aria-label={"Open record " + record.id}
                                            aria-pressed={selected?.id === record.id}
                                            onclick={(event) => {
                                                event.stopPropagation();
                                                void inspect(record.id);
                                            }}>#{record.id}</button
                                        >
                                    {:else if column.key === "quantity"}
                                        <span>{number(record.quantity)}</span
                                        >{#if record.quantity !== null}<small
                                                >{record.unit || "Unit unrecorded"}</small
                                            >{/if}
                                    {:else if column.key === "value"}
                                        {number(record.value)}
                                    {:else if column.key === "pricePerUnit"}
                                        <span>{number(record.pricePerUnit)}</span
                                        >{#if record.pricePerUnit !== null}<small
                                                >fl. / {record.priceUnit ||
                                                    "Unit unrecorded"}</small
                                            >{/if}
                                    {:else}
                                        <span class="cell" title={String(record[column.key] ?? "")}
                                            >{record[column.key] || "—"}</span
                                        >
                                    {/if}
                                </td>
                            {/each}
                        </tr>
                    {:else}<tr><td colspan={ledgerColumns.length} class="empty">No matches</td></tr
                        >{/each}
                </tbody>
            </table>
        </div>
        <footer>
            {#if sort === "quantity" || sort === "pricePerUnit"}<span>Sorted within units</span
                >{/if}
            <span
                >{records.length ? (page * 40 + 1).toLocaleString("en") : 0}–{Math.min(
                    (page + 1) * 40,
                    records.length,
                ).toLocaleString("en")} / {records.length.toLocaleString("en")}</span
            >
            <div>
                <button
                    type="button"
                    aria-label="Previous page"
                    disabled={page === 0}
                    onclick={() => {
                        page--;
                        selectedId = null;
                    }}><ChevronLeft size={17} /></button
                >
                <span>{page + 1} / {pages}</span>
                <button
                    type="button"
                    aria-label="Next page"
                    disabled={page + 1 >= pages}
                    onclick={() => {
                        page++;
                        selectedId = null;
                    }}><ChevronRight size={17} /></button
                >
            </div>
        </footer>
    </div>
    {#if selected}
        <div class="ledger-detail" bind:this={detail} tabindex="-1">
            <TradeRecordCard
                record={selected}
                pinned={pinnedIds.includes(selected.id)}
                disabled={pinnedIds.length >= 4 && !pinnedIds.includes(selected.id)}
                onpin={() => onpin(selected.id)}
                {onrelated}
            />
            <button class="open-textile" type="button" onclick={() => ontextile(selected)}
                >Open textile <ArrowUpRight size={15} /></button
            >
        </div>
    {/if}
</div>

<style>
    .ledger {
        display: grid;
        grid-template-columns: minmax(0, 1fr) minmax(19rem, 25rem);
        gap: 1.5rem;
        padding: 0 1.5rem 1.5rem;
        align-items: start;
    }
    .ledger-main {
        min-width: 0;
    }
    .ledger-scroll {
        overflow: auto;
        max-height: 65dvh;
        border: 1px solid var(--line-strong);
        scrollbar-width: thin;
    }
    table {
        width: 100%;
        border-collapse: separate;
        border-spacing: 0;
        font-size: 0.75rem;
    }
    thead {
        position: sticky;
        top: 0;
        z-index: 2;
    }
    th {
        background: var(--paper);
        border-bottom: 1px solid var(--ink);
        text-align: left;
        font-weight: 500;
        white-space: nowrap;
    }
    button {
        font: inherit;
        color: inherit;
        background: transparent;
        cursor: pointer;
        border-radius: 0;
    }
    th button {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 0.8rem;
        min-height: 3rem;
        width: 100%;
        padding: 0.6rem 0.8rem;
        border: 0;
    }
    th[aria-sort="ascending"],
    th[aria-sort="descending"] {
        background: color-mix(in srgb, var(--ink) 8%, var(--paper));
    }
    td {
        padding: 0.6rem 0.8rem;
        border-bottom: 1px solid var(--line);
        vertical-align: top;
    }
    tbody tr {
        cursor: pointer;
    }
    tbody tr:hover {
        background: color-mix(in srgb, var(--ink) 4%, transparent);
    }
    tbody tr.selected {
        background: color-mix(in srgb, var(--madder) 10%, transparent);
    }
    tbody tr.selected td:first-child {
        box-shadow: inset 3px 0 0 var(--madder);
    }
    .cell {
        display: block;
        max-width: 17rem;
        min-width: 4rem;
        overflow: hidden;
        text-overflow: ellipsis;
        white-space: nowrap;
        padding-block: 0.6rem;
    }
    .numeric {
        text-align: right;
        white-space: nowrap;
        font-variant-numeric: tabular-nums;
        padding-top: 1.2rem;
    }
    td small {
        display: block;
        margin-top: 0.35rem;
        font-size: 0.6875rem;
        color: var(--ink-soft);
    }
    .record-button {
        border: 0;
        min-height: 2.75rem;
        padding: 0.5rem 0;
        font-variant-numeric: tabular-nums;
        text-decoration: underline;
        text-underline-offset: 0.25em;
    }
    footer {
        display: flex;
        justify-content: space-between;
        align-items: center;
        flex-wrap: wrap;
        gap: 0.5rem;
        padding-top: 0.5rem;
        font-size: 0.75rem;
        font-variant-numeric: tabular-nums;
        color: var(--ink-soft);
    }
    footer div {
        display: flex;
        align-items: center;
        gap: 0.75rem;
    }
    footer button {
        display: grid;
        place-items: center;
        width: 2.75rem;
        height: 2.75rem;
        border: 1px solid var(--line);
    }
    button:disabled {
        opacity: 0.35;
        cursor: default;
    }
    .ledger-detail {
        min-width: 0;
        scroll-margin-top: 5rem;
    }
    .open-textile {
        display: flex;
        justify-content: space-between;
        align-items: center;
        min-height: 3rem;
        width: 100%;
        border: 1px solid var(--line-strong);
        border-top: 0;
        padding: 0.7rem 1rem;
        font-size: 0.8125rem;
    }
    .empty {
        text-align: center;
        padding: 3rem;
    }
    @media (max-width: 1000px) {
        .ledger {
            grid-template-columns: 1fr;
        }
        .ledger-scroll {
            max-height: 25rem;
        }
    }
    @media (max-width: 600px) {
        .ledger {
            padding-inline: 1rem;
            gap: 1rem;
        }
    }
</style>
