<script module lang="ts">
    export const imagesPerPage = 48;
</script>

<script lang="ts">
    import { tick } from "svelte";
    import { ChevronLeft, ChevronRight } from "@lucide/svelte";
    import { searchAtlasImages, type AtlasImage } from "$lib/utils/atlas";
    let {
        images,
        selected,
        search = $bindable(""),
        page = $bindable(0),
        onopen,
    }: {
        images: AtlasImage[];
        selected: string;
        search?: string;
        page?: number;
        onopen: (id: string) => void;
    } = $props();
    let root = $state<HTMLDivElement | undefined>();
    const matches = $derived(searchAtlasImages(images, search));
    const pages = $derived(Math.max(1, Math.ceil(matches.length / imagesPerPage)));
    const visible = $derived(matches.slice(page * imagesPerPage, (page + 1) * imagesPerPage));
    function resetPage() {
        page = 0;
        root?.closest("dialog")?.scrollTo({ top: 0, behavior: "instant" });
    }
    function clear() {
        search = "";
        resetPage();
        root?.querySelector("input")?.focus();
    }
    async function turn(delta: number) {
        page += delta;
        await tick();
        root?.querySelector<HTMLButtonElement>(".image-grid button")?.focus();
    }
</script>

<div class="image-index" bind:this={root}>
    <header>
        <label for="image-search"
            >Search images<input
                id="image-search"
                type="search"
                bind:value={search}
                oninput={resetPage}
            /></label
        >
        <span role="status"
            >{matches.length.toLocaleString("en")} / {images.length.toLocaleString("en")}</span
        >
    </header>
    <div class="image-grid">
        {#each visible as image (image.id)}
            <button
                type="button"
                aria-current={selected === image.id ? "true" : undefined}
                class:selected={selected === image.id}
                onclick={() => onopen(image.id)}
            >
                <span class="art"><img src={image.thumbnail} alt="" loading="lazy" /></span>
                <strong>{image.title}</strong>
                {#if image.date}<span class="date">{image.date}</span>{/if}
                <span class="credit">{image.credit}</span>
            </button>
        {:else}<div>
                <p>No matches</p>
                <button type="button" class="button" onclick={clear}>Clear search</button>
            </div>{/each}
    </div>
    {#if pages > 1}<footer>
            <button
                type="button"
                aria-label="Previous page"
                disabled={page === 0}
                onclick={() => turn(-1)}><ChevronLeft size={17} /></button
            >
            <span>{page + 1} / {pages}</span>
            <button
                type="button"
                aria-label="Next page"
                disabled={page + 1 >= pages}
                onclick={() => turn(1)}><ChevronRight size={17} /></button
            >
        </footer>{/if}
</div>

<style>
    .image-index {
        padding: 1.5rem;
    }
    header {
        display: flex;
        align-items: end;
        justify-content: space-between;
        gap: 1rem;
        position: sticky;
        top: 4.5rem;
        z-index: 2;
        background: var(--paper);
        padding-block: 0.65rem;
        border-bottom: 1px solid var(--line);
        margin-bottom: 1.5rem;
    }
    header label {
        display: grid;
        gap: 0.5rem;
        width: min(70%, 32rem);
        font-size: 0.8125rem;
    }
    input {
        width: 100%;
        min-width: 0;
        min-height: 2.75rem;
        border: 0;
        border-bottom: 1px solid var(--line-strong);
        border-radius: 0;
        background: transparent;
        padding: 0.5rem 0;
        color: var(--ink);
        font: inherit;
        font-size: 1.1rem;
    }
    header > span {
        padding-bottom: 0.75rem;
        font-size: 0.8125rem;
        color: var(--ink-soft);
        font-variant-numeric: tabular-nums;
    }
    .image-grid {
        display: grid;
        grid-template-columns: repeat(4, minmax(0, 1fr));
        gap: 2rem 1rem;
    }
    button {
        color: inherit;
        font: inherit;
        border-radius: 0;
        cursor: pointer;
    }
    .image-grid > button {
        scroll-margin-block: 12rem 4rem;
        display: flex;
        flex-direction: column;
        align-items: start;
        gap: 0.4rem;
        min-width: 0;
        padding: 0 0 0.75rem;
        border: 0;
        border-bottom: 1px solid var(--line);
        background: none;
        text-align: left;
    }
    .art {
        display: grid;
        place-items: center;
        width: 100%;
        aspect-ratio: 1 / 1.08;
        padding: 0.8rem;
        margin-bottom: 0.4rem;
        background: color-mix(in srgb, var(--ink) 4%, var(--paper));
        overflow: hidden;
    }
    img {
        width: 100%;
        height: 100%;
        object-fit: contain;
        transition: transform 220ms ease;
    }
    .image-grid button:hover img {
        transform: scale(1.035);
    }
    .image-grid button.selected {
        border-color: var(--madder);
        box-shadow: 0 2px 0 var(--madder);
    }
    strong {
        font-family: var(--editorial-font, var(--serif));
        font-size: 1.3rem;
        font-weight: 450;
        line-height: 1.15;
        overflow-wrap: anywhere;
    }
    .date,
    .credit {
        font-size: 0.6875rem;
        line-height: 1.45;
        color: var(--ink-soft);
    }
    .credit {
        display: -webkit-box;
        -webkit-line-clamp: 2;
        line-clamp: 2;
        -webkit-box-orient: vertical;
        overflow: hidden;
    }
    footer {
        display: flex;
        justify-content: center;
        align-items: center;
        gap: 1rem;
        position: sticky;
        bottom: 0;
        background: var(--paper);
        padding-block: 0.5rem;
        border-top: 1px solid var(--line);
        margin-top: 2rem;
        font-size: 0.8125rem;
    }
    footer button {
        display: grid;
        place-items: center;
        min-width: 2.75rem;
        min-height: 2.75rem;
        background: none;
        border: 1px solid var(--line);
    }
    button:disabled {
        opacity: 0.35;
        cursor: default;
    }
    @media (min-width: 1450px) {
        .image-grid {
            grid-template-columns: repeat(5, minmax(0, 1fr));
        }
    }
    @media (max-width: 800px) {
        .image-grid {
            grid-template-columns: repeat(3, minmax(0, 1fr));
        }
    }
    @media (max-width: 520px) {
        .image-index {
            padding: 1rem;
        }
        .image-grid {
            grid-template-columns: repeat(2, minmax(0, 1fr));
            gap: 1.5rem 0.75rem;
        }
        .art {
            padding: 0.4rem;
        }
        strong {
            font-size: 1.15rem;
        }
    }
    @media (max-height: 35rem) {
        header,
        footer {
            position: static;
        }
        .image-grid button {
            scroll-margin-block: 5rem 0;
        }
    }
    @media (prefers-reduced-motion: reduce) {
        img {
            transition: none;
        }
    }
</style>
