<script lang="ts">
    import { tick } from "svelte";
    import { ArrowLeft, ArrowRight, ArrowUpRight, Maximize2, X } from "@lucide/svelte";
    import AtlasImageDetails from "$lib/components/AtlasImageDetails.svelte";
    import type { PageData } from "./$types";

    let { samples, index = $bindable(0) }: { samples: PageData["samples"]; index?: number } =
        $props();
    let viewer: HTMLDialogElement;
    let strips: HTMLDivElement;
    let detail = $state(false);
    const groupId = $props.id();

    function restoreFocus() {
        // A different plate may now occupy the single-image view.
        if (document.activeElement === document.body || strips.contains(document.activeElement)) {
            strips.querySelector<HTMLButtonElement>(".chosen")?.focus({ preventScroll: true });
        }
    }
    const current = $derived(samples[index]);
    const twoDigits = (value: number) => String(value).padStart(2, "0");

    function step(delta: number) {
        index = (index + delta + samples.length) % samples.length;
    }

    async function navigate(event: KeyboardEvent) {
        if (event.altKey || event.ctrlKey || event.metaKey) return;
        if (event.key === "ArrowRight") step(1);
        else if (event.key === "ArrowLeft") step(-1);
        else if (event.key === "Home") index = 0;
        else if (event.key === "End") index = samples.length - 1;
        else return;
        event.preventDefault();
        if (viewer.open) return;
        const group = (event.currentTarget as HTMLElement).parentElement;
        await tick();
        group?.querySelectorAll("button")[index]?.focus();
    }
</script>

{#snippet arrows()}
    <div class="steps">
        <button type="button" aria-label="Previous textile" onclick={() => step(-1)}>
            <ArrowLeft size={19} strokeWidth={1.5} />
        </button>
        <button type="button" aria-label="Next textile" onclick={() => step(1)}>
            <ArrowRight size={19} strokeWidth={1.5} />
        </button>
    </div>
{/snippet}

<figure class="sample-book" class:detail>
    <div class="studio-controls">
        <fieldset>
            <legend>Featured textiles</legend>
            {#each samples as sample, i (sample.id)}
                <div class="swatch-row">
                    <input
                        type="radio"
                        name={groupId}
                        id={groupId + i}
                        value={i}
                        bind:group={index}
                    />
                    <label for={groupId + i}>
                        <img
                            {...sample.dimensions}
                            src={sample.image.image}
                            alt=""
                            loading="lazy"
                        />
                        <span>
                            <strong>{sample.name}</strong>
                            <small>{sample.records.toLocaleString("en")} records</small>
                        </span>
                    </label>
                </div>
            {/each}
        </fieldset>
        <label class="compact-index">
            <span class="sr-only">Featured textiles</span>
            <select bind:value={index}>
                {#each samples as sample, i (sample.id)}
                    <option value={i}
                        >{sample.name} · {sample.records.toLocaleString("en")} records</option
                    >
                {/each}
            </select>
        </label>
        <label class="detail-switch">
            <input type="checkbox" bind:checked={detail} />
            Detail crop
        </label>
    </div>
    <div class="strips" bind:this={strips} role="group" aria-label="Featured textiles">
        {#each samples as sample, i (sample.id)}
            <button
                type="button"
                class:chosen={i === index}
                aria-label={i === index ? "Inspect " + sample.name : sample.name}
                title={i === index ? "Inspect image" : sample.name}
                aria-pressed={i === index}
                aria-haspopup={i === index ? "dialog" : undefined}
                onclick={() => {
                    if (i === index) viewer.showModal();
                    else index = i;
                }}
                onkeydown={navigate}
            >
                <img
                    {...sample.dimensions}
                    src={sample.image.image}
                    alt=""
                    fetchpriority={i === index ? "high" : undefined}
                    loading={i === index ? "eager" : "lazy"}
                />
                <span class="plate-label"><b>{twoDigits(i + 1)}</b>{sample.name}</span>
                {#if i === index}
                    <span class="expand"><Maximize2 size={18} strokeWidth={1.6} /></span>
                {/if}
            </button>
        {/each}
    </div>
    <div class="sample-nav" role="group" aria-label="Choose textile">
        {#each samples as sample, i (sample.id)}
            <button
                type="button"
                aria-label={sample.name}
                title={sample.name}
                aria-pressed={index === i}
                onclick={() => (index = i)}
                onkeydown={navigate}
            ></button>
        {/each}
    </div>
    <figcaption>
        <span class="counter"
            >{twoDigits(index + 1)} <span>/</span> {twoDigits(samples.length)}</span
        >
        <div class="caption" aria-live="polite" aria-atomic="true">
            <a href={"/textiles/" + current.id + "/"} title="Read essay">
                {current.name}
                <ArrowUpRight size={14} aria-hidden="true" />
            </a>
            <button type="button" aria-haspopup="dialog" onclick={() => viewer.showModal()}>
                <em>{current.image.title}</em>
                {#if current.image.date}<span>{current.image.date}</span>{/if}
            </button>
            {#if current.image.credit}<small>{current.image.credit}</small>{/if}
        </div>
        {@render arrows()}
    </figcaption>
</figure>

<dialog bind:this={viewer} aria-label="Textile details" onclose={restoreFocus} onkeydown={navigate}>
    <div class="viewer">
        <img
            {...current.dimensions}
            src={current.image.image}
            alt={current.image.title}
            loading="lazy"
            fetchpriority="low"
        />
        <div class="source">
            <header>
                {@render arrows()}
                <button type="button" aria-label="Close" onclick={() => viewer.close()}
                    ><X size={20} /></button
                >
            </header>
            <div aria-live="polite">
                <AtlasImageDetails image={current.image} annotation={null} />
            </div>
            <nav>
                <a class="text-link" href={"/textiles/" + current.id + "/"}
                    >Read essay <ArrowUpRight size={16} /></a
                >
                <a
                    class="text-link"
                    href={"/atlas/?textile=" + current.id + "&image=" + current.image.id}
                    >Open in Atlas <ArrowUpRight size={16} /></a
                >
            </nav>
        </div>
    </div>
</dialog>

<style>
    .sample-book {
        margin: 0;
        min-width: 0;
        display: grid;
        grid-template-columns: minmax(0, 1fr);
        grid-template-rows: minmax(0, 1fr) auto;
    }
    button {
        border: 0;
        background: transparent;
        color: inherit;
        padding: 0;
    }
    .plate-label,
    .studio-controls,
    .sample-nav,
    .caption small {
        display: none;
    }
    .strips {
        display: flex;
        min-height: clamp(27rem, 39vw, 42rem);
        gap: clamp(4px, 0.45vw, 8px);
    }
    .strips button {
        position: relative;
        overflow: hidden;
        flex: 1 1 0;
        min-width: 1.5rem;
        background: var(--paper-deep);
        transition: flex-grow 600ms cubic-bezier(0.22, 0.75, 0.18, 1);
    }
    .strips .chosen {
        flex-grow: 8;
        cursor: zoom-in;
    }
    .strips button:focus-visible {
        outline-offset: -4px;
    }
    .strips button:focus-visible::after {
        content: "";
        position: absolute;
        inset: 4px;
        border: 2px solid var(--paper);
        pointer-events: none;
    }
    .strips img {
        position: absolute;
        inset: 0;
        width: 100%;
        height: 100%;
        object-fit: cover;
        transition: transform 550ms ease;
    }
    /* Keep the cloth, including the embroidered centre of the muslin, in each narrow crop. */
    .strips button:nth-child(1) img {
        scale: 1.17;
    }
    .strips button:nth-child(2) img {
        scale: 1.48;
        object-position: 61% 50%;
    }
    .strips button:nth-child(3) img {
        scale: 1.14;
        object-position: 47% 50%;
    }
    .strips button:nth-child(4) img {
        scale: 1.22;
        object-position: 37% 50%;
    }
    .strips button:nth-child(5) img {
        scale: 1.18;
    }
    .strips button:hover img {
        transform: scale(1.04);
    }
    .expand {
        display: grid;
        place-items: center;
        position: absolute;
        top: 1.1rem;
        right: 1.1rem;
        width: 2.7rem;
        height: 2.7rem;
        border-radius: 50%;
        color: var(--ink);
        background: var(--paper);
    }
    figcaption,
    .steps,
    header,
    nav {
        display: flex;
        align-items: center;
    }
    figcaption {
        min-width: 0;
        padding-top: 1rem;
        gap: 1.25rem;
    }
    .counter {
        font-size: 0.8125rem;
        font-weight: 550;
        white-space: nowrap;
        font-variant-numeric: tabular-nums;
    }
    .counter span {
        color: var(--madder);
        padding-inline: 0.15rem;
    }
    .caption {
        padding-left: 1.25rem;
        border-left: 1px solid var(--line-strong);
        display: grid;
        gap: 0.28rem;
        text-align: left;
        min-width: 0;
        line-height: 1.2;
    }
    .caption a {
        display: inline-flex;
        align-items: center;
        gap: 0.25rem;
        width: fit-content;
        min-height: 1.5rem;
        font: 600 0.875rem/1.2 var(--sans);
        color: var(--madder);
        text-decoration: none;
    }
    .caption a:hover {
        text-decoration: underline;
    }
    .caption button {
        display: flex;
        align-items: baseline;
        flex-wrap: wrap;
        column-gap: 0.6rem;
        text-align: left;
        min-width: 0;
        min-height: 1.5rem;
    }
    .caption em {
        font: italic 450 clamp(1rem, 1.25vw, 1.25rem)/1.2 var(--editorial-font);
        white-space: nowrap;
        overflow: hidden;
        text-overflow: ellipsis;
    }
    .caption button:hover em {
        color: var(--madder);
    }
    .caption span {
        color: var(--ink-soft);
        font-size: 0.8125rem;
    }
    .steps {
        flex: none;
        gap: 0.55rem;
    }
    figcaption .steps {
        margin-left: auto;
    }
    .steps button,
    header > button {
        display: grid;
        place-items: center;
        width: 2.75rem;
        height: 2.75rem;
        border-radius: 50%;
        border: 1px solid var(--line-strong);
        transition:
            color 160ms,
            background 160ms;
    }
    .steps button:hover,
    header > button:hover {
        color: var(--paper);
        background: var(--ink);
    }
    dialog {
        width: min(92vw, 82rem);
        max-width: none;
        max-height: 92dvh;
        overscroll-behavior: contain;
        border: 0;
        padding: 0;
        color: var(--ink);
        background: var(--paper);
    }
    dialog::backdrop {
        background: rgb(12 18 22 / 78%);
    }
    .viewer {
        display: grid;
        grid-template-columns: minmax(0, 1.55fr) minmax(20rem, 1fr);
    }
    .viewer > img {
        background: var(--paper-deep);
        width: 100%;
        height: 84dvh;
        padding: 1.5rem;
        object-fit: contain;
    }
    .source {
        display: grid;
        align-content: space-between;
        padding: clamp(1.25rem, 3vw, 3rem);
        gap: 2rem;
        height: 84dvh;
        overflow: auto;
    }
    header {
        justify-content: space-between;
    }
    nav {
        gap: 1.5rem;
        flex-wrap: wrap;
    }
    @media (max-width: 920px) {
        figcaption {
            gap: 0.75rem;
        }
        .caption {
            padding-left: 0.75rem;
        }
        .viewer {
            grid-template-columns: minmax(0, 1fr);
        }
        .viewer > img {
            height: 53dvh;
            padding: 0.75rem;
        }
        .source {
            height: auto;
            gap: 1rem;
        }
        header > button {
            position: absolute;
            top: 0.6rem;
            right: 0.6rem;
            background: var(--paper);
        }
    }
    @media (max-width: 760px) {
        .strips {
            min-height: clamp(16.5rem, 78vw, 29rem);
        }
        .strips .chosen {
            flex-grow: 6.5;
        }
        .expand {
            top: 0.6rem;
            right: 0.6rem;
            width: 2.2rem;
            height: 2.2rem;
        }
        figcaption {
            padding-top: 0.8rem;
        }
        .steps {
            gap: 0.35rem;
        }
        .caption {
            padding-left: 0;
            border: 0;
        }
        .counter {
            display: none;
        }
    }
</style>
