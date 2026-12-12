<script lang="ts">
    import { ArrowUpRight, BookOpen, Search } from "@lucide/svelte";
    import { normalize, type AtlasEntry } from "$lib/utils/atlas";

    let {
        entries,
        overview,
        active,
        search = $bindable(""),
        availability = $bindable("all"),
        order = $bindable("index"),
        onselect,
    }: {
        entries: AtlasEntry[];
        overview: AtlasEntry;
        active: string;
        search?: string;
        availability?: string;
        order?: string;
        onselect: (id: string) => void;
    } = $props();

    const format = (n: number) => n.toLocaleString("en");
    function firstResult(event: Event) {
        (event.currentTarget as HTMLElement)
            .closest("dialog")
            ?.scrollTo({ top: 0, behavior: "instant" });
    }
    const index = $derived(
        entries.map((entry) => ({
            entry,
            text: normalize(
                [
                    entry.name,
                    ...entry.terms,
                    ...(entry.glossary?.variants ?? []),
                    ...entry.images.map((image) => image.title + " " + image.credit),
                ].join(" "),
            ),
        })),
    );
    const matches = $derived.by(() => {
        const words = normalize(search).split(" ").filter(Boolean);
        const matching = index
            .filter(
                ({ entry, text }) =>
                    (availability !== "images" || entry.images.length) &&
                    (availability !== "records" || entry.recordIds.length) &&
                    (availability !== "glossary" || entry.glossary) &&
                    words.every((word) => text.includes(word)),
            )
            .map(({ entry }) => entry);
        if (order !== "index")
            matching.sort(
                (a, b) =>
                    (order === "images"
                        ? b.images.length - a.images.length
                        : order === "records"
                          ? b.recordIds.length - a.recordIds.length
                          : 0) || a.name.localeCompare(b.name, "en"),
            );
        return matching;
    });
</script>

<div class="catalog">
    <div class="tools" oninput={firstResult}>
        <label class="query">
            <Search size={21} strokeWidth={1.5} />
            <input
                type="search"
                id="atlas-search"
                bind:value={search}
                aria-label="Search textiles"
                placeholder="Search textiles, names, collections"
                onkeydown={(event) => {
                    if (event.key === "Enter" && !event.isComposing && matches.length === 1)
                        onselect(matches[0].id);
                }}
            />
            <span role="status">{format(matches.length)} / {format(entries.length)}</span>
        </label>
        <select bind:value={availability} aria-label="Available material">
            <option value="all">Any material</option>
            <option value="images">With images</option>
            <option value="records">With records</option>
            <option value="glossary">With essay</option>
        </select>
        <select bind:value={order} aria-label="Sort textiles">
            <option value="index">Index order</option>
            <option value="name">Name A–Z</option>
            <option value="records">Most records</option>
            <option value="images">Most images</option>
        </select>
    </div>

    <div class="results">
        <div class="row headings"><span>Textile</span><span>Images</span><span>Records</span></div>
        <button
            type="button"
            class="row overview"
            aria-pressed={active === overview.id}
            onclick={() => onselect(overview.id)}
        >
            <strong>{overview.name}</strong>
            <span>{format(overview.images.length)}</span>
            <span>{format(overview.recordIds.length)}</span>
            <ArrowUpRight size={18} />
        </button>
        {#each matches as entry (entry.id)}
            <button
                type="button"
                class="row"
                aria-pressed={entry.id === active}
                onclick={() => onselect(entry.id)}
            >
                <span class="name">
                    {#if entry.images.length}
                        <img
                            src={entry.glossary?.image ?? entry.images[0].thumbnail}
                            alt=""
                            loading="lazy"
                        />
                    {/if}
                    <strong>{entry.name}</strong>
                    {#if entry.glossary}<BookOpen size={15} aria-label="Glossary" />{/if}
                </span>
                <span><span class="sr-only">Images </span>{format(entry.images.length)}</span>
                <span><span class="sr-only">Records </span>{format(entry.recordIds.length)}</span>
                <ArrowUpRight size={18} />
            </button>
        {:else}
            <p>No matches</p>
            <button
                type="button"
                class="button"
                onclick={() => {
                    search = "";
                    availability = "all";
                    document.getElementById("atlas-search")?.focus();
                }}>Clear search</button
            >
        {/each}
    </div>
</div>

<style>
    .catalog {
        max-width: 76rem;
        margin: auto;
        padding-inline: var(--page-pad);
        font-variant-numeric: tabular-nums;
    }
    .tools,
    .query,
    .name {
        display: flex;
        align-items: center;
        gap: 1rem;
        min-width: 0;
    }
    .tools {
        position: sticky;
        top: 4.45rem;
        z-index: 1;
        padding-block: 1.25rem;
        background: var(--paper);
    }
    .query {
        flex: 1;
        border-bottom: 1px solid var(--ink);
    }
    .query span {
        white-space: nowrap;
        font-size: 0.8125rem;
    }
    input,
    select {
        background: transparent;
        border: 0;
        min-height: 2.8rem;
        color: var(--ink);
    }
    input {
        flex: 1;
        min-width: 0;
        font: 450 clamp(1rem, 2vw, 1.45rem)/1.3 var(--editorial-font);
    }
    select {
        border: 1px solid var(--line-strong);
        padding: 0.35rem 0.6rem;
        font-size: 0.875rem;
        background: var(--paper);
    }
    .results {
        padding-bottom: 3rem;
    }
    .row {
        display: grid;
        align-items: center;
        gap: 1rem;
        grid-template-columns: minmax(0, 1fr) 5rem 6rem 1.5rem;
        text-align: right;
        padding: 0.6rem 0.8rem;
        width: 100%;
        background: transparent;
        border: 0;
        border-bottom: 1px solid var(--line);
        min-height: 3.6rem;
        color: var(--ink);
        font-size: 0.9375rem;
        scroll-margin-top: 10rem;
    }
    .row > :first-child {
        text-align: left;
    }
    .headings {
        font: var(--type-label);
        color: var(--ink-soft);
        min-height: 2rem;
    }
    .row strong {
        font: 450 clamp(1.2rem, 2.2vw, 1.75rem)/1.2 var(--editorial-font);
        letter-spacing: -0.025em;
        overflow-wrap: anywhere;
    }
    .row img {
        width: 3.2rem;
        height: 3.2rem;
        object-fit: contain;
    }
    .row :global(svg) {
        flex: none;
    }
    .row[aria-pressed="true"] {
        color: var(--madder);
        box-shadow: inset 3px 0 var(--madder);
    }
    .overview,
    button.row:hover {
        background: var(--paper-deep);
    }
    @media (max-width: 800px) {
        .tools {
            flex-wrap: wrap;
            gap: 0.75rem;
            padding-block: 0.75rem;
        }
        .query {
            flex-basis: 100%;
            gap: 0.5rem;
        }
        select {
            flex: 1;
            min-width: 0;
        }
        .row {
            grid-template-columns: minmax(0, 1fr) 3.5rem 4rem;
            gap: 0.4rem;
            padding-inline: 0.5rem;
            font-size: 0.8125rem;
            scroll-margin-top: 13rem;
        }
        .row :global(svg) {
            display: none;
        }
        .row img {
            width: 2rem;
            height: 2.5rem;
        }
        .name {
            gap: 0.5rem;
        }
    }
</style>
