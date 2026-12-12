<script lang="ts">
    import { ArrowUpRight } from "@lucide/svelte";
    import type { AtlasImage } from "$lib/utils/atlas";
    let { image, annotation }: { image: AtlasImage; annotation: number | null } = $props();
    const archive = $derived(image.archive);
    const visual = $derived(
        archive
            ? [
                  ["Color", archive.primaryColor],
                  ["Pattern", archive.pattern],
                  ["Process", archive.process],
                  ["Weave", archive.weave],
                  ["Fiber", archive.fiber],
                  ["Quality", archive.quality],
              ].filter(([, value]) => value)
            : [],
    );
    const catalogue = $derived(
        archive
            ? [
                  ["Original wording", archive.sourceText],
                  [
                      "Alternate title",
                      archive.alternateTitle !== archive.title ? archive.alternateTitle : "",
                  ],
                  ["Catalogue geography", archive.catalogueGeography],
                  ["Origin region", archive.originRegion],
                  ["Origin port", archive.originPort],
                  ["Identifier", archive.identifier],
                  [
                      "Narrative ID",
                      archive.narrativeId !== archive.inventory ? archive.narrativeId : "",
                  ],
                  ["Source filename", archive.originalFilename],
              ].filter(([, value]) => value)
            : [],
    );
</script>

<div class="details">
    <h3>{image.title}</h3>
    {#if image.date}<span class="date">{image.date}</span>{/if}
    {#if image.credit}<p class="credit">{image.credit}</p>{/if}
    {#if annotation !== null}<p class="annotation-note">
            {image.annotations.find((note) => note.number === annotation)?.text}
        </p>{/if}
    {#if image.caption}<p>{image.caption}</p>{/if}
    {#if archive?.notes}<div class="notes">
            <h4>Catalogue notes</h4>
            <p>{archive.notes}</p>
        </div>{/if}
    {#if visual.length}<section>
            <h4>Visual attributes</h4>
            <dl class="visual">
                {#each visual as [label, value]}<div>
                        <dt>{label}</dt>
                        <dd>{value}</dd>
                    </div>{/each}
            </dl>
        </section>{/if}
    {#if catalogue.length}<details>
            <summary>Catalogue record</summary>
            <dl>
                {#each catalogue as [label, value]}<div>
                        <dt>{label}</dt>
                        <dd>{value}</dd>
                    </div>{/each}
            </dl>
        </details>{/if}
    <div class="links">
        {#if image.catalogueUrl}<a href={image.catalogueUrl} target="_blank" rel="noreferrer"
                >Collection <ArrowUpRight size={14} /></a
            >{/if}
        {#if archive?.catalogueImageUrl && archive.catalogueImageUrl !== image.catalogueUrl}<a
                href={archive.catalogueImageUrl}
                target="_blank"
                rel="noreferrer">Image catalogue <ArrowUpRight size={14} /></a
            >{/if}
    </div>
</div>

<style>
    h3 {
        margin: 0 0 0.5rem;
        font-family: var(--editorial-font, var(--serif));
        font-weight: 450;
        font-size: clamp(1.8rem, 3vw, 3rem);
        letter-spacing: -0.035em;
        line-height: 1.1;
    }
    .date,
    .credit {
        color: var(--ink-soft);
        font-size: 0.8125rem;
    }
    p {
        margin: 1rem 0;
        font-size: 0.9375rem;
        line-height: 1.65;
        overflow-wrap: anywhere;
    }
    h4 {
        margin: 0 0 0.75rem;
        font-size: 0.75rem;
        font-weight: 500;
    }
    .annotation-note {
        padding-left: 1rem;
        border-left: 2px solid var(--madder);
    }
    .notes {
        padding: 1rem;
        margin-block: 1rem;
        border-left: 2px solid var(--madder);
        background: color-mix(in srgb, var(--madder) 7%, transparent);
    }
    .notes p {
        margin: 0;
    }
    section,
    details {
        padding-block: 1.25rem;
        border-top: 1px solid var(--line);
    }
    dl {
        margin: 0;
    }
    dl div {
        display: grid;
        grid-template-columns: minmax(5rem, 0.7fr) minmax(0, 1fr);
        gap: 1rem;
        padding-block: 0.35rem;
        font-size: 0.8125rem;
        line-height: 1.5;
    }
    dt {
        color: var(--ink-soft);
    }
    dd {
        margin: 0;
        overflow-wrap: anywhere;
    }
    .visual {
        display: grid;
        grid-template-columns: repeat(2, minmax(0, 1fr));
        gap: 0.6rem 2rem;
    }
    .visual div {
        display: block;
    }
    summary {
        min-height: 1.5rem;
        cursor: pointer;
        font-size: 0.8125rem;
    }
    details[open] summary {
        margin-bottom: 0.75rem;
    }
    .links {
        display: flex;
        flex-wrap: wrap;
        gap: 1rem 2rem;
    }
    a {
        display: inline-flex;
        align-items: center;
        gap: 0.5rem;
        min-height: 2.75rem;
        font-size: 0.8125rem;
        text-underline-offset: 0.3em;
    }
</style>
