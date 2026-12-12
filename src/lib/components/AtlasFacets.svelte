<script lang="ts">
    import { X } from "@lucide/svelte";
    import {
        atlasFields,
        facetOptions,
        filterAttributes,
        type AtlasField,
        type AtlasFilters,
    } from "$lib/utils/atlas-selection";
    import { normalize } from "$lib/utils/atlas";
    import type { TradeRecord } from "$lib/server/trade";
    let {
        records,
        ondone,
        field = $bindable<AtlasField>("color"),
        filters = $bindable<AtlasFilters>({}),
    }: {
        ondone: () => void;
        records: TradeRecord[];
        filters?: AtlasFilters;
        field?: AtlasField;
    } = $props();
    let search = $state("");
    const options = $derived(facetOptions(records, filters, field));
    const shown = $derived(
        options.filter((item) =>
            normalize(item.value || "Not recorded").includes(normalize(search)),
        ),
    );
    const maximum = $derived(Math.max(1, ...options.map((item) => item.count)));
    const matching = $derived(filterAttributes(records, filters).length);
    let values: HTMLDivElement;
    let searchBox: HTMLInputElement;
    function toggle(value: string) {
        const values = filters[field] ?? [];
        const next = values.includes(value)
            ? values.filter((item) => item !== value)
            : [...values, value];
        filters = { ...filters, [field]: next };
    }
    function clear(key: AtlasField) {
        filters = { ...filters, [key]: [] };
    }
</script>

<div class="facets">
    <div class="facet-tools">
        <div class="match-count" role="status">
            <strong>{matching.toLocaleString("en")}</strong><span>Records</span>
        </div>
        <label
            >Search values<input
                bind:this={searchBox}
                type="search"
                bind:value={search}
                oninput={() => (values.scrollTop = 0)}
            /></label
        >
    </div>
    <div class="facet-layout">
        <nav class="field-list" aria-label="Record fields">
            {#each atlasFields as item}
                <button
                    type="button"
                    aria-pressed={field === item.key}
                    onclick={() => {
                        field = item.key;
                        values.scrollTop = 0;
                        search = "";
                    }}
                >
                    {item.label}{#if filters[item.key]?.length}<span
                            >{filters[item.key]!.length}</span
                        >{/if}
                </button>
            {/each}
        </nav>
        <div
            class="facet-values"
            bind:this={values}
            role="group"
            aria-label={atlasFields.find((item) => item.key === field)!.label}
        >
            {#each shown as item}
                <label
                    class:selected={filters[field]?.includes(item.value)}
                    style:--amount={(item.count / maximum) * 100 + "%"}
                >
                    <input
                        type="checkbox"
                        checked={filters[field]?.includes(item.value) ?? false}
                        onchange={() => toggle(item.value)}
                    />
                    <span>{item.value || "Not recorded"}</span><strong
                        >{item.count.toLocaleString("en")}</strong
                    >
                </label>
            {:else}<p>
                    No matches
                    {#if search}
                        <button
                            type="button"
                            onclick={() => {
                                search = "";
                                searchBox.focus();
                            }}>Clear search</button
                        >
                    {/if}
                </p>{/each}
        </div>
    </div>
    <footer>
        <span>Any value per field</span>
        <button type="button" disabled={!filters[field]?.length} onclick={() => clear(field)}
            >Clear field <X size={14} /></button
        >
        <button type="button" class="done" onclick={ondone}>Show results</button>
    </footer>
</div>

<style>
    .facets {
        padding: 1.5rem;
    }
    input,
    button {
        font: inherit;
        color: var(--ink);
    }
    .facet-tools {
        display: flex;
        align-items: end;
        justify-content: space-between;
        gap: 2rem;
        padding-bottom: 1.5rem;
    }
    .facet-tools label {
        display: grid;
        width: min(60%, 22rem);
        gap: 0.6rem;
        font-size: 0.8125rem;
        color: var(--ink-soft);
    }
    .facet-tools input {
        width: 100%;
        min-width: 0;
        height: 2.8rem;
        border: 0;
        border-bottom: 1px solid var(--line-strong);
        background: var(--paper);
        padding: 0.5rem 0;
        border-radius: 0;
        font-size: 1.15rem;
    }
    .match-count {
        display: grid;
        gap: 0.2rem;
        font-size: 0.8125rem;
        color: var(--ink-soft);
    }
    .match-count strong {
        font-family: var(--editorial-font, var(--serif));
        font-size: 3.6rem;
        line-height: 1;
        letter-spacing: -0.045em;
        font-weight: 400;
        color: var(--ink);
        font-variant-numeric: tabular-nums;
    }
    .facet-layout {
        display: grid;
        grid-template-columns: 10rem minmax(0, 1fr);
        border-block: 1px solid var(--line-strong);
    }
    .field-list {
        display: flex;
        flex-direction: column;
        padding-block: 0.5rem;
        border-right: 1px solid var(--line);
        max-height: max(15rem, calc(100dvh - 24rem));
        overflow-y: auto;
        scrollbar-width: thin;
    }
    .field-list button {
        display: flex;
        justify-content: space-between;
        align-items: center;
        gap: 0.5rem;
        text-align: left;
        flex-shrink: 0;
        min-height: 2.75rem;
        padding: 0.5rem 0.85rem 0.5rem 0.5rem;
        border: 0;
        background: none;
        font-size: 0.8125rem;
        color: var(--ink-soft);
    }
    .field-list button[aria-pressed="true"] {
        color: var(--paper);
        background: var(--ink);
    }
    .field-list button span {
        display: grid;
        place-items: center;
        min-width: 1.3rem;
        height: 1.3rem;
        border-radius: 50%;
        border: 1px solid var(--line-strong);
        font-size: 0.75rem;
    }
    .field-list button[aria-pressed="true"] span {
        border-color: currentColor;
    }
    .facet-values {
        max-height: max(15rem, calc(100dvh - 24rem));
        min-height: 15rem;
        overflow-y: auto;
        scrollbar-width: thin;
    }
    .facet-values label {
        position: relative;
        isolation: isolate;
        display: flex;
        align-items: center;
        gap: 0.85rem;
        min-height: 3.5rem;
        padding: 0.8rem 1rem;
        border-bottom: 1px solid var(--line);
        cursor: pointer;
    }
    .facet-values label::before {
        content: "";
        position: absolute;
        inset: auto auto 0 0;
        width: var(--amount);
        height: 3px;
        background: color-mix(in srgb, var(--ink) 22%, var(--paper));
        z-index: -1;
        transition: width 160ms;
    }
    .facet-values label:hover {
        background: var(--paper-deep);
    }
    .facet-values label.selected {
        background: color-mix(in srgb, var(--madder) 7%, var(--paper));
    }
    .facet-values label.selected::before {
        background: var(--madder);
    }
    .facet-values input {
        accent-color: var(--madder);
        width: 1rem;
        height: 1rem;
        flex: 0 0 auto;
    }
    .facet-values span {
        font-size: 0.85rem;
        overflow-wrap: anywhere;
    }
    .facet-values strong {
        margin-left: auto;
        font-size: 0.8125rem;
        font-variant-numeric: tabular-nums;
        font-weight: 450;
    }
    .facet-values p {
        padding: 1rem;
        font-size: 0.85rem;
        color: var(--ink-soft);
    }
    .facet-values p button {
        display: block;
        min-height: 2.75rem;
        background: transparent;
        border: 0;
        text-decoration: underline;
    }
    footer {
        position: sticky;
        bottom: 0;
        background: var(--paper);
        padding-bottom: 0.75rem;
        display: flex;
        flex-wrap: wrap;
        align-items: center;
        gap: 0.5rem;
        padding-top: 1rem;
    }
    footer span {
        margin-right: auto;
        font-size: 0.8125rem;
        color: var(--ink-soft);
    }
    footer button {
        display: flex;
        align-items: center;
        gap: 0.5rem;
        min-height: 2.75rem;
        border: 1px solid var(--line);
        background: none;
        padding: 0.4rem 0.75rem;
        font-size: 0.8125rem;
    }
    footer .done {
        background: var(--ink);
        color: var(--paper);
        margin-left: auto;
    }
    @media (max-width: 520px), (max-height: 32rem) {
        footer span {
            display: none;
        }
        footer {
            padding-top: 0.5rem;
        }
    }
    @media (max-height: 32rem) {
        footer {
            position: static;
        }
    }
    button:disabled {
        opacity: 0.35;
        cursor: default;
    }
    @media (max-width: 600px) {
        .facets {
            padding: 1rem;
        }
        .facet-tools {
            gap: 1rem;
        }
        .match-count strong {
            font-size: 3rem;
        }
        .facet-layout {
            grid-template-columns: minmax(0, 1fr);
        }
        .field-list {
            flex-direction: row;
            overflow-x: auto;
            scroll-padding-inline: 1rem;
            gap: 0.2rem;
            border-right: 0;
            border-bottom: 1px solid var(--line);
        }
        .field-list button {
            padding-inline: 0.8rem;
        }
        .facet-values {
            max-height: max(15rem, calc(100dvh - 28rem));
        }
    }
    @media (prefers-reduced-motion: reduce) {
        .facet-values label::before {
            transition: none;
        }
    }
</style>
