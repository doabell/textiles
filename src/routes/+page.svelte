<script lang="ts">
    import { ArrowRight, ArrowUpRight } from "@lucide/svelte";
    import { projectTools } from "$lib/data/projects";
    import SampleBook from "./SampleBook.svelte";
    import type { PageData, Snapshot } from "./$types";

    let { data }: { data: PageData } = $props();
    let index = $state(0);
    let previewYear = $state<number | null>(null);
    let activeBar = $state(0);
    let chosenYear = $state("");
    const current = $derived(data.samples[index]);
    const atlasLink = $derived("/atlas/?textile=" + current.id + "&image=" + current.image.id);
    function yearLink(date: string) {
        return atlasLink + "&view=years" + (date ? "&year=" + date : "") + "#atlas-route-plane";
    }
    const peak = $derived(Math.max(1, ...current.years.map((item) => item.count)));
    const preview = $derived(
        current.years.find((item) => item.year === (previewYear ?? Number(chosenYear))),
    );
    const format = (value: number) => value.toLocaleString("en");

    export const snapshot: Snapshot<{ id: string; date: string }> = {
        capture: () => ({ id: current.id, date: chosenYear }),
        restore: ({ id, date }) => {
            index = Math.max(
                0,
                data.samples.findIndex((sample) => sample.id === id),
            );
            selectYear(date);
        },
    };

    function selectYear(date: string) {
        chosenYear = date;
        activeBar = Math.max(
            0,
            current.years.findIndex((item) => String(item.year) === date),
        );
    }

    function moveYear(event: KeyboardEvent, i: number) {
        const last = current.years.length - 1;
        const next =
            event.key === "ArrowRight"
                ? Math.min(last, i + 1)
                : event.key === "ArrowLeft"
                  ? Math.max(0, i - 1)
                  : event.key === "Home"
                    ? 0
                    : event.key === "End"
                      ? last
                      : null;
        if (next === null || event.altKey || event.metaKey || event.ctrlKey) return;
        event.preventDefault();
        const bar = event.currentTarget as HTMLAnchorElement;
        bar.parentElement?.querySelectorAll("a")[next].focus();
    }
</script>

<svelte:head>
    <title>The Dutch Textile Trade Project</title>
    <meta
        name="description"
        content="This project aims to understand the circulation of globally-sourced textiles on Dutch ships around the world in the seventeenth and eighteenth centuries by examining data drawn from trade records alongside samples of textiles and visual culture depicting textiles in use."
    />
</svelte:head>

<section class="opening page-shell" aria-labelledby="project-title">
    <div class="masthead">
        <div class="era">17th &amp; 18th centuries</div>
        <h1 id="project-title">The Dutch <em>Textile Trade</em> Project</h1>
    </div>
    <SampleBook samples={data.samples} bind:index />
    <div class="intro">
        <p>
            This project aims to understand the circulation of globally-sourced textiles on Dutch
            ships around the world in the seventeenth and eighteenth centuries by examining data
            drawn from trade records alongside samples of textiles and visual culture depicting
            textiles in use.
        </p>
        <div class="actions">
            <a class="button" href={atlasLink}
                >Explore the Atlas <ArrowRight size={19} strokeWidth={1.5} /></a
            >
            <a class="text-link" href="/textiles/"
                >Visual Textile Glossary <ArrowUpRight size={16} /></a
            >
        </div>
    </div>
</section>

<section class="trade-strip" aria-label="Trade records by year">
    <div class="page-shell">
        <div class="summary" aria-live="polite">
            <a href={atlasLink}>
                <h2>{current.name}</h2>
                <ArrowUpRight size={23} strokeWidth={1.4} />
            </a>
            <span>{format(current.records)} trade records</span>
            <span>{current.routes} routes</span>
        </div>
        <div class="chart">
            <div class="chart-head">
                <span>Records by year</span>
                <strong>{preview ? preview.year + " · " + format(preview.count) : ""}</strong>
            </div>
            <div class="bars" role="group" aria-label="Trade years">
                {#each current.years as item, i}
                    <a
                        href={yearLink(String(item.year))}
                        class:picked={chosenYear === String(item.year)}
                        aria-label={item.year +
                            ", " +
                            format(item.count) +
                            (item.count === 1 ? " trade record" : " trade records")}
                        tabindex={i === activeBar ? 0 : -1}
                        onclick={(event) => {
                            if (
                                !event.metaKey &&
                                !event.ctrlKey &&
                                !event.altKey &&
                                !event.shiftKey
                            )
                                selectYear(String(item.year));
                        }}
                        onkeydown={(event) => moveYear(event, i)}
                        onmouseenter={() => (previewYear = item.year)}
                        onmouseleave={() => (previewYear = null)}
                        onfocus={() => {
                            activeBar = i;
                            previewYear = item.year;
                        }}
                        onblur={() => (previewYear = null)}
                    >
                        <span class="bar" style:height={(100 * item.count) / peak + "%"}></span>
                        {#if i % 5 === 0 || i === current.years.length - 1}
                            <span class="tick">{item.year}</span>
                        {/if}
                    </a>
                {/each}
            </div>
            <div class="year-picker">
                <select
                    aria-label="Records by year"
                    value={chosenYear}
                    onchange={(event) => selectYear(event.currentTarget.value)}
                >
                    <option value="">All years</option>
                    {#each current.years as item}
                        <option value={String(item.year)}>
                            {item.year} · {format(item.count)}
                            {item.count === 1 ? "record" : "records"}
                        </option>
                    {/each}
                </select>
                <a href={yearLink(chosenYear)}>View routes <ArrowUpRight size={16} /></a>
            </div>
        </div>
    </div>
</section>

<section class="glossary-section page-shell">
    <div class="section-heading">
        <div>
            <h2>Visual Textile <em>Glossary</em></h2>
            <a class="text-link" href="/textiles/"
                >All {data.glossary.length} entries <ArrowUpRight size={17} /></a
            >
        </div>
        <p>
            The centerpiece of this project, the Visual Textile Glossary, provides each historical
            textile term with a short definition and a longer essay contextualizing that textile’s
            production and circulation. Each essay also includes visual and material examples, an
            interactive web application, and open access data.
        </p>
    </div>
    <div class="featured-grid">
        {#each data.glossary.slice(0, 4) as textile}
            <a class="textile-card" href={"/textiles/" + textile.id + "/"}>
                <figure>
                    <img {...textile.dimensions} src={textile.image} alt="" loading="lazy" />
                </figure>
                <div>
                    <h3>{textile.name}</h3>
                    <ArrowUpRight size={23} strokeWidth={1.4} aria-hidden="true" />
                </div>
            </a>
        {/each}
    </div>
</section>

<section class="tools-section">
    <div class="page-shell">
        <div class="section-heading">
            <h2>Data <em>Visualization</em></h2>
            <p>
                These dynamic apps allow users to explore the project data by geography, date,
                company, textile name and/or descriptors of the textiles found in archival sources
                (modifiers), and value of textiles, producing data visualizations.
            </p>
        </div>
        <div class="tool-list">
            <a href="/atlas/?textile=all" class="tool-item">
                <h3>Atlas</h3>
                <p>{format(data.records)} records · {format(data.textiles)} textiles</p>
                <span class="tool-arrow"><ArrowUpRight size={26} strokeWidth={1.3} /></span>
            </a>
            {#each projectTools as tool}
                <a href={tool.href} class="tool-item">
                    <h3>{tool.title}</h3>
                    {#if tool.description}<p>{tool.description}</p>{/if}
                    <span class="tool-arrow"
                        ><ArrowUpRight size={30} strokeWidth={1.3} aria-hidden="true" /></span
                    >
                </a>
            {/each}
        </div>
    </div>
</section>

<section class="about-project page-shell" id="introduction">
    <h2>
        <a href="/about/"
            >Welcome to the Dutch Textile Trade Project. <ArrowUpRight
                size={24}
                strokeWidth={1.4}
            /></a
        >
    </h2>
    <p class="award">
        Winner of the Renaissance Society of America’s 2024 <a
            href="https://www.rsa.org/page/DigitalInnovationAward"
            target="_blank"
            rel="noreferrer"
            >Digital Innovation Award <ArrowUpRight size={12} aria-hidden="true" /></a
        >
    </p>
</section>

<style>
    .opening,
    .trade-strip .page-shell {
        display: grid;
        grid-template-columns: minmax(0, 44fr) minmax(0, 56fr);
        column-gap: clamp(2rem, 4.6vw, 5rem);
    }
    .opening {
        grid-template-rows: 1fr auto;
        padding-block: clamp(2.2rem, 3.7vw, 4.5rem);
    }
    .opening :global(.sample-book) {
        grid-column: 2;
        grid-row: 1 / 3;
    }
    .masthead {
        align-self: end;
        container-type: inline-size;
    }
    .era,
    .chart-head {
        font: 600 0.72rem/1.4 var(--sans);
        letter-spacing: 0.14em;
        text-transform: uppercase;
    }
    .era {
        display: flex;
        align-items: center;
        color: var(--madder);
        margin-bottom: clamp(1.4rem, 2vw, 2rem);
    }
    .era::before {
        content: "";
        width: 2.65rem;
        height: 1px;
        margin-right: 0.85rem;
        background: currentColor;
    }
    .era::after {
        content: "";
        order: -1;
        width: 0.46rem;
        height: 0.46rem;
        transform: rotate(45deg);
        background: currentColor;
    }
    h1 {
        margin: 0;
        font: var(--display-weight, 400) min(19cqw, 7.25vw)/0.94 var(--editorial-font);
        letter-spacing: -0.052em;
    }
    h1 em {
        display: block;
        color: var(--madder);
        font-weight: 380;
        white-space: nowrap;
    }
    .intro {
        padding-bottom: clamp(0.5rem, 1.6vw, 1.5rem);
    }
    .intro p,
    .section-heading p {
        color: var(--ink-soft);
        margin: 0;
        font: 400 clamp(1.125rem, 1.35vw, 1.35rem)/1.5 var(--reading);
        max-width: 48ch;
    }
    .intro p {
        margin-block: clamp(1.15rem, 1.8vw, 2rem) clamp(1.3rem, 2.2vw, 2.75rem);
        text-wrap: pretty;
    }
    .actions {
        display: flex;
        flex-wrap: wrap;
        align-items: center;
        gap: 1rem clamp(1rem, 2vw, 2.25rem);
    }
    .actions .button {
        gap: 1.5rem;
        min-height: 3.35rem;
        padding-inline: 1.45rem;
        color: var(--paper);
        background: var(--madder);
        border-color: var(--madder);
    }
    .actions .button:hover {
        background: var(--ink);
        border-color: var(--ink);
    }
    .text-link {
        text-decoration: none;
        border-bottom: 1px solid var(--line-strong);
        min-height: 2.75rem;
    }
    .text-link:hover {
        color: var(--madder);
        border-color: currentColor;
    }
    .trade-strip {
        color: var(--inverse-ink);
        background: var(--inverse-surface);
    }
    .trade-strip .page-shell {
        padding-block: clamp(1.75rem, 2.75vw, 3rem);
        align-items: center;
    }
    .summary a {
        display: flex;
        width: fit-content;
        gap: 1.2rem;
        align-items: baseline;
        text-decoration: none;
        margin-bottom: 0.6rem;
    }
    .summary a:hover {
        color: var(--chart-ink);
    }
    .summary h2 {
        font: var(--display-weight, 400) clamp(2rem, 3vw, 3.25rem)/1.06 var(--editorial-font);
        letter-spacing: -0.035em;
        margin: 0;
    }
    .summary span {
        color: var(--inverse-muted);
        font-size: 0.9rem;
        font-variant-numeric: tabular-nums;
    }
    .summary span + span {
        border-left: 1px solid var(--inverse-line);
        margin-left: 1rem;
        padding-left: 1rem;
    }
    .trade-strip {
        --chart-ink: color-mix(in srgb, var(--saffron) 70%, white);
    }
    .chart-head {
        display: flex;
        justify-content: space-between;
        font-size: 0.6875rem;
        color: var(--inverse-muted);
    }
    .chart-head strong {
        color: var(--chart-ink);
        font-variant-numeric: tabular-nums;
    }
    .bars {
        position: relative;
        display: flex;
        height: 4.2rem;
        padding-top: 0.5rem;
        border-bottom: 1px solid var(--inverse-line);
        margin-bottom: 1.4rem;
    }
    .bars a {
        flex: 1;
        display: flex;
        justify-content: center;
        align-items: end;
        color: var(--inverse-muted);
        position: relative;
    }
    .bar {
        background: var(--chart-ink);
        width: 70%;
        max-width: 1.3rem;
        transition: height 350ms ease;
    }
    .bars a:is(:focus-visible, :hover) {
        background: #ffffff22;
        outline-color: var(--chart-ink);
    }
    .bars a:is(:focus-visible, :hover) .bar {
        background: var(--inverse-ink);
    }
    .tick {
        position: absolute;
        top: calc(100% + 0.3rem);
        font-size: 0.75rem;
        font-variant-numeric: tabular-nums;
    }
    .bars a:first-child .tick {
        left: 0;
    }
    .bars a:last-child .tick {
        right: 0;
    }
    .year-picker {
        display: none;
    }
    .bars a.picked {
        background: #ffffff22;
        box-shadow: 0 1px var(--chart-ink);
    }
    @media (forced-colors: active) {
        .bar {
            forced-color-adjust: none;
            background: CanvasText;
        }
        .bars a:is(:focus-visible, :hover, .picked) .bar {
            background: Highlight;
        }
    }
    @media (max-width: 760px), (any-pointer: coarse), (forced-colors: active) {
        .year-picker {
            display: flex;
            align-items: center;
            gap: 0.65rem;
            margin-top: 1.8rem;
        }
        .year-picker select {
            background: var(--inverse-surface);
            color: inherit;
            flex: 1;
            min-width: 0;
            padding-inline: 0.5rem;
            border: 1px solid var(--inverse-line);
            border-radius: 0;
            font-size: 1rem;
            min-height: 2.75rem;
        }
        .year-picker a {
            display: inline-flex;
            gap: 0.4rem;
            align-items: center;
            min-height: 2.75rem;
            font-size: 0.875rem;
            text-decoration: none;
        }
    }
    .glossary-section {
        padding-block: clamp(4rem, 7vw, 8rem);
    }
    .section-heading,
    .about-project {
        display: grid;
        grid-template-columns: 1.05fr 0.95fr;
        align-items: center;
        gap: 2rem clamp(2rem, 6vw, 7rem);
    }
    .section-heading {
        margin-bottom: clamp(2rem, 4vw, 4rem);
    }
    .section-heading h2,
    .about-project h2 {
        margin: 0;
        font: var(--display-weight, 400) clamp(2.7rem, 5vw, 5.25rem)/1 var(--editorial-font);
        letter-spacing: -0.04em;
    }
    .section-heading em {
        display: block;
    }
    .section-heading .text-link {
        margin-top: 0.75rem;
    }
    .about-project {
        padding-block: clamp(3rem, 5vw, 6rem);
    }
    .about-project h2 {
        max-width: 22ch;
        font-size: clamp(2rem, 3.2vw, 3rem);
        line-height: 1.08;
    }
    .about-project h2 a {
        text-decoration: none;
    }
    .about-project a:hover {
        color: var(--madder);
    }
    .award {
        margin: 0;
        max-width: 42ch;
        color: var(--ink-soft);
    }
    .award a {
        text-underline-offset: 0.25rem;
    }
    .featured-grid {
        display: grid;
        grid-template-columns: repeat(4, minmax(0, 1fr));
        align-items: start;
        gap: 1.5rem;
    }
    .textile-card {
        min-width: 0;
        text-decoration: none;
    }
    .textile-card:nth-child(even) {
        margin-top: 7rem;
    }
    .textile-card figure {
        aspect-ratio: 0.68;
        margin: 0;
        overflow: hidden;
        background: var(--paper-deep);
    }
    .textile-card img {
        width: 100%;
        height: 100%;
        object-fit: cover;
        transition: transform 700ms cubic-bezier(0.2, 0.7, 0.2, 1);
    }
    .textile-card:hover img {
        transform: scale(1.045);
    }
    .textile-card > div {
        display: flex;
        justify-content: space-between;
        align-items: start;
        gap: 0.7rem;
        padding: 1.25rem 0;
        border-bottom: 1px solid var(--line-strong);
    }
    .textile-card h3 {
        margin: 0;
        font-family: var(--editorial-font);
        font-size: clamp(1.4rem, 2.4vw, 2.4rem);
        line-height: 1.1;
        font-weight: var(--display-weight, 400);
        letter-spacing: var(--display-tracking, -0.03em);
    }
    .textile-card :global(svg) {
        flex-shrink: 0;
        margin-top: 0.2rem;
    }
    .tools-section {
        padding: clamp(4rem, 7vw, 7rem) 0;
        color: var(--inverse-ink);
        background: var(--inverse-surface);
    }
    .tools-section .section-heading p {
        color: var(--inverse-muted);
    }
    .tool-list {
        border-top: 1px solid var(--inverse-line);
    }
    .tool-item {
        display: grid;
        grid-template-columns: minmax(0, 1fr) minmax(0, 1fr) auto;
        align-items: center;
        gap: clamp(1.5rem, 4vw, 4rem);
        padding: 2.7rem 0;
        border-bottom: 1px solid var(--inverse-line);
        text-decoration: none;
    }
    .tool-item h3 {
        margin: 0;
        font-family: var(--editorial-font);
        font-size: clamp(1.6rem, 3vw, 2.8rem);
        font-weight: var(--display-weight, 450);
        letter-spacing: var(--display-tracking, -0.035em);
        line-height: 1.1;
        transition: color 200ms;
    }
    .tool-item p {
        margin: 0;
        color: var(--inverse-muted);
        font-family: var(--reading);
        font-size: 1.1875rem;
        line-height: 1.5;
    }
    .tool-arrow {
        grid-column: 3;
        display: grid;
        place-items: center;
        width: 4rem;
        height: 4rem;
        border: 1px solid var(--inverse-line);
        border-radius: 50%;
        transition:
            background 200ms,
            color 200ms,
            transform 200ms;
    }
    .tool-item:hover .tool-arrow {
        color: var(--ink);
        background: var(--paper);
        transform: rotate(45deg);
    }

    @media (max-width: 960px) {
        .actions {
            gap: 0.75rem;
        }
        .actions .button {
            gap: 0.7rem;
            padding-inline: 1rem;
        }
        .actions a {
            font-size: 0.8125rem;
        }
        .featured-grid {
            gap: 1rem;
        }
        .textile-card:nth-child(even) {
            margin-top: 4rem;
        }
    }
    @media (max-width: 760px) {
        .opening,
        .trade-strip .page-shell,
        .section-heading,
        .about-project {
            grid-template-columns: minmax(0, 1fr);
            gap: 1.6rem;
        }
        .opening {
            padding-block: 2rem;
        }
        .opening :global(.sample-book) {
            grid-area: 2 / 1;
        }
        .era {
            font-size: 0.675rem;
            margin-bottom: 1.2rem;
        }
        h1 {
            font-size: min(16.5cqw, 5.5rem);
            line-height: 0.95;
        }
        .intro {
            padding: 0;
            display: flex;
            flex-direction: column;
            gap: 1.6rem;
        }
        .intro p {
            margin: 0;
        }
        .intro .actions {
            order: -1;
        }
        .actions {
            gap: 0.7rem 1.2rem;
        }
        .actions .button {
            min-height: 3rem;
        }
        .featured-grid {
            grid-template-columns: repeat(2, minmax(0, 1fr));
            gap: 2rem 1rem;
        }
        .textile-card:nth-child(even) {
            margin-top: 2rem;
        }
        .textile-card figure {
            aspect-ratio: 0.75;
        }
        .textile-card h3 {
            font-size: 1.4rem;
        }
        .tool-item {
            grid-template-columns: 1fr auto;
            gap: 1rem 1.5rem;
            padding: 2rem 0;
        }
        .tool-item p {
            grid-column: 1;
            grid-row: 2;
        }
        .tool-arrow {
            grid-column: 2;
            grid-row: 1;
            width: 3rem;
            height: 3rem;
        }
    }
</style>
