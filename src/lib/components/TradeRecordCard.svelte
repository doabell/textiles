<script lang="ts">
    import { ArrowUpRight, Download } from "@lucide/svelte";
    import type { AtlasField } from "$lib/utils/atlas-selection";
    import { formatAtlasNumber } from "$lib/utils/atlas-data";
    import type { TradeRecord } from "$lib/server/trade";
    let {
        record,
        pinned = false,
        disabled = false,
        onpin,
        onrelated,
    }: {
        record: TradeRecord;
        pinned?: boolean;
        disabled?: boolean;
        onpin: () => void;
        onrelated?: (field: AtlasField, value: string) => void;
    } = $props();
    const number = (value: number | null) => formatAtlasNumber(value, "Not recorded");
    const modifiers = $derived(
        [
            ["Category", record.category],
            ["Subcategory", record.subcategory],
            ["Color", record.color],
            ["Inferred color", record.inferredColor],
            ["Pattern", record.pattern],
            ["Process", record.process],
            ["Fiber", record.fiber],
            ["Geography", record.geography],
            ["Quality", record.quality],
            ["Inferred quality", record.inferredQuality],
            ["Other", record.other],
        ].filter(([, value]) => value),
    );
</script>

<article class="record-card" aria-label={String(record.id)}>
    <header>
        <span>#{record.id}</span>
        <span>{record.company} · {record.year ?? "Not recorded"}</span>
        <button type="button" onclick={onpin} {disabled} aria-pressed={pinned}>
            {pinned ? "Unpin" : "Pin"}
        </button>
    </header>
    <h2>{record.textile || "Not recorded"}</h2>
    <div class="journey">
        <div>
            <span>Origin</span><strong>{record.origin || "Not recorded"}</strong>
            <small>{[record.originPort, record.originCode].filter(Boolean).join(" · ")}</small>
            <small>{record.originYear ?? "Not recorded"}</small>
        </div>
        <span aria-hidden="true">→</span>
        <div>
            <span>Destination</span><strong>{record.destination || "Not recorded"}</strong>
            <small
                >{[record.destinationPort, record.destinationCode]
                    .filter(Boolean)
                    .join(" · ")}</small
            >
            <small>{record.destinationYear ?? "Not recorded"}</small>
        </div>
    </div>
    <dl class="exchange-details">
        <div>
            <dt>Means of exchange</dt>
            <dd>{record.meansOfExchange || "Not recorded"}</dd>
        </div>
        {#if record.supplier}<div>
                <dt>Supplier</dt>
                <dd>{record.supplier}</dd>
            </div>{/if}
    </dl>
    <dl class="measures">
        <div>
            <dt>Quantity</dt>
            <dd>
                {number(record.quantity)}
                {record.quantity !== null ? record.unit || "Unit unrecorded" : ""}
            </dd>
        </div>
        <div>
            <dt>Value (fl.)</dt>
            <dd>{number(record.value)}</dd>
        </div>
        <div>
            <dt>Unit price</dt>
            <dd>
                {number(record.pricePerUnit)}
                {#if record.pricePerUnit !== null}<small
                        >fl. / {record.priceUnit || "Not recorded"}</small
                    >{/if}
            </dd>
        </div>
        {#if record.unit !== record.originalUnit}
            <div>
                <dt>Original unit</dt>
                <dd>{record.originalUnit || "Not recorded"}</dd>
            </div>
        {/if}
    </dl>
    {#if record.modifierText}<div class="original-wording">
            <span>Original wording</span>
            <p>{record.modifierText}</p>
        </div>{/if}
    {#if modifiers.length}
        <dl class="modifiers">
            {#each modifiers as [name, value]}<div>
                    <dt>{name}</dt>
                    <dd>{value}</dd>
                </div>{/each}
        </dl>
    {/if}
    <dl class="source">
        <div>
            <dt>Source</dt>
            <dd>{record.source || "Not recorded"}</dd>
        </div>
        <div>
            <dt>Exchange</dt>
            <dd>{record.exchangeNumber || "Not recorded"}</dd>
        </div>
    </dl>
    <div class="source-actions">
        {#if onrelated && record.source}<button
                type="button"
                onclick={() => onrelated?.("source", record.source)}
                >Source records <ArrowUpRight size={14} /></button
            >{/if}
        <a href="/SRC_Primary.xlsx" download>Source register <Download size={14} /></a>
    </div>
</article>

<style>
    .record-card {
        min-width: 0;
        border: 1px solid var(--line-strong);
        padding: clamp(1rem, 2.2vw, 2rem);
        background: var(--paper);
    }
    header {
        display: flex;
        flex-wrap: wrap;
        align-items: center;
        gap: 0.6rem 1rem;
        color: var(--ink-soft);
        font-size: 0.9rem;
        font-variant-numeric: tabular-nums;
    }
    header button {
        margin-left: auto;
        min-height: 2.75rem;
        padding: 0.35rem 0.85rem;
        border: 1px solid var(--line-strong);
        color: var(--ink);
        background: transparent;
        cursor: pointer;
    }
    header button[aria-pressed="true"] {
        color: var(--paper);
        background: var(--ink);
    }
    header button:disabled {
        opacity: 0.4;
        cursor: default;
    }
    h2 {
        margin: 1.3rem 0 1.8rem;
        font-family: var(--editorial-font, var(--serif));
        font-size: clamp(1.75rem, 3vw, 2.8rem);
        font-weight: 450;
        overflow-wrap: anywhere;
        line-height: 1.1;
    }
    .journey {
        display: grid;
        grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr);
        gap: 1rem;
        margin-bottom: 1.75rem;
    }
    .journey div {
        display: grid;
        align-content: start;
        gap: 0.25rem;
    }
    .journey span,
    dt,
    small {
        color: var(--ink-soft);
        font-size: 0.875rem;
    }
    .journey strong {
        font-weight: 550;
        overflow-wrap: anywhere;
    }
    dl {
        margin: 0;
    }
    dd {
        margin: 0;
        overflow-wrap: anywhere;
    }
    .measures {
        display: grid;
        grid-template-columns: repeat(2, minmax(0, 1fr));
        gap: 1.25rem;
        padding: 1.25rem 0;
        border-block: 1px solid var(--line);
    }
    .measures dd {
        font-size: 1.35rem;
        font-variant-numeric: tabular-nums;
    }
    .measures small {
        display: block;
    }
    .modifiers {
        padding: 1.25rem 0;
    }
    .exchange-details div,
    .modifiers div,
    .source div {
        display: grid;
        grid-template-columns: minmax(5rem, 0.7fr) minmax(0, 1fr);
        gap: 1rem;
        padding: 0.3rem 0;
    }
    .exchange-details {
        padding-bottom: 1rem;
    }
    .original-wording {
        padding-top: 1.25rem;
    }
    .original-wording span {
        font-size: 0.875rem;
        color: var(--ink-soft);
    }
    .original-wording p {
        margin: 0.5rem 0 0;
        font-family: var(--editorial-font, var(--serif));
        font-size: 1.4rem;
        line-height: 1.4;
        overflow-wrap: anywhere;
    }
    .source-actions {
        display: flex;
        flex-wrap: wrap;
        gap: 0.5rem 1.25rem;
        margin-top: 1rem;
    }
    .source-actions button,
    .source-actions a {
        display: inline-flex;
        align-items: center;
        gap: 0.5rem;
        min-height: 2.75rem;
        padding: 0.4rem 0;
        border: 0;
        background: transparent;
        color: var(--ink);
        font: inherit;
        font-size: 0.75rem;
        cursor: pointer;
        text-decoration: none;
    }
    .source-actions button:hover,
    .source-actions a:hover {
        text-decoration: underline;
    }
    .source {
        border-top: 1px solid var(--line);
        padding-top: 1rem;
    }
</style>
