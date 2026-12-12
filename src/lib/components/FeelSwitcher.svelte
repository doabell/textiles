<script lang="ts">
    import { afterNavigate, replaceState } from "$app/navigation";
    import { page } from "$app/state";
    import { onMount, tick } from "svelte";
    import { Check, Monitor, Moon, Sun } from "@lucide/svelte";
    import {
        designFeels,
        defaultFeel,
        feelStorageKey,
        resolveFeel,
        type DesignFeel,
    } from "$lib/design/feels";

    const colorModes = [
        { value: "light", label: "Light", icon: Sun },
        { value: "dark", label: "Dark", icon: Moon },
        { value: "system", label: "System", icon: Monitor },
    ] as const;
    type ColorMode = (typeof colorModes)[number]["value"];
    const modeKey = "textiles-color-scheme";
    let mode = $state<ColorMode>("system");
    let systemDark = $state(false);
    let themeColor = $state<string>();
    let current = $state<DesignFeel>(defaultFeel);
    let open = $state(false);
    let root: HTMLDivElement;
    let trigger: HTMLButtonElement;
    let panel = $state<HTMLDivElement>();
    let { onopen }: { onopen?: () => void } = $props();
    const id = $props.id();

    function sync() {
        const html = document.documentElement;
        current = resolveFeel(html.dataset.feel) ?? defaultFeel;
        themeColor = getComputedStyle(html).backgroundColor;
    }
    function setMode(value: string | null) {
        mode = value === "light" || value === "dark" ? value : "system";
        const meta = document.querySelector<HTMLMetaElement>('meta[name="color-scheme"]');
        if (meta) meta.content = mode === "system" ? "light dark" : mode;
        sync();
    }
    function chooseMode(value: ColorMode) {
        setMode(value);
        try {
            if (value === "system") localStorage.removeItem(modeKey);
            else localStorage.setItem(modeKey, value);
        } catch {
            /* Keep the selection for this visit when storage is blocked. */
        }
    }
    function apply(value: DesignFeel) {
        document.documentElement.dataset.feel = value;
        try {
            localStorage.setItem(feelStorageKey, value);
        } catch {
            /* Storage is optional. */
        }
        window.dispatchEvent(new Event("textiles:feel"));
    }
    function updateUrl(value: DesignFeel) {
        // Atlas updates the address with shallow routing between page navigations.
        const url = new URL(window.location.href);
        url.searchParams.set("feel", value);
        replaceState(url, page.state);
    }
    afterNavigate(() => {
        const param = new URL(window.location.href).searchParams.get("feel");
        const value = resolveFeel(param);
        if (value) {
            apply(value);
            if (param !== value) updateUrl(value);
        }
        open = false;
    });
    onMount(() => {
        const scheme = window.matchMedia("(prefers-color-scheme: dark)");
        systemDark = scheme.matches;
        setMode(
            document.querySelector<HTMLMetaElement>('meta[name="color-scheme"]')?.content ?? null,
        );
        function systemChanged() {
            systemDark = scheme.matches;
            sync();
        }
        function storageChanged(event: StorageEvent) {
            if ((event.key === modeKey || event.key === null) && event.storageArea === localStorage)
                setMode(event.newValue);
        }
        scheme.addEventListener("change", systemChanged);
        window.addEventListener("storage", storageChanged);
        window.addEventListener("textiles:feel", sync);
        return () => {
            scheme.removeEventListener("change", systemChanged);
            window.removeEventListener("storage", storageChanged);
            window.removeEventListener("textiles:feel", sync);
        };
    });
    async function choose(value: DesignFeel) {
        apply(value);
        updateUrl(value);
        open = false;
        await tick();
        if (trigger?.isConnected) trigger.focus();
    }
    async function toggle() {
        open = !open;
        if (open) {
            onopen?.();
            await tick();
            panel?.querySelector<HTMLButtonElement>('[aria-pressed="true"]')?.focus();
        }
    }
    function handleKey(event: KeyboardEvent) {
        if (!open) return;
        if (event.key === "Escape") {
            event.stopPropagation();
            open = false;
            trigger?.focus();
            return;
        }
        if (event.altKey || event.ctrlKey || event.metaKey || !panel) return;
        if (event.target instanceof HTMLInputElement) return;
        const choices = Array.from(panel.querySelectorAll<HTMLButtonElement>(".feel-option"));
        const i = choices.findIndex((button) => button === event.target);
        const next =
            event.key === "ArrowDown"
                ? (i + 1) % choices.length
                : event.key === "ArrowUp"
                  ? (i + choices.length - 1) % choices.length
                  : event.key === "Home"
                    ? 0
                    : event.key === "End"
                      ? choices.length - 1
                      : null;
        if (next === null) return;
        event.preventDefault();
        choices[next]?.focus();
    }
    function dismiss(event: Event) {
        if (open && !event.composedPath().includes(root)) open = false;
    }
    function scope(node: HTMLElement) {
        node.addEventListener("keydown", handleKey);
        return {
            destroy() {
                node.removeEventListener("keydown", handleKey);
            },
        };
    }
</script>

<svelte:head>
    {#if themeColor}<meta name="theme-color" content={themeColor} />{/if}
</svelte:head>

<svelte:window onpointerdown={dismiss} onfocusin={dismiss} />
<div class="feel-switcher" bind:this={root} use:scope>
    <button
        class="feel-trigger"
        type="button"
        bind:this={trigger}
        onclick={toggle}
        aria-label={"Feel " + current + ", color mode"}
        title="Change feel and color mode"
        aria-expanded={open}
        aria-controls={open ? id : undefined}
    >
        <span class="light-icon" aria-hidden="true"><Sun size={18} strokeWidth={1.7} /></span>
        <span class="dark-icon" aria-hidden="true"><Moon size={18} strokeWidth={1.7} /></span>
        <span>Feel</span>
        <strong
            >{#each designFeels as feel}<span class="feel-name" data-feel-label={feel.id}
                    >{feel.label}</span
                >{/each}</strong
        >
    </button>
    {#if open}
        <div class="feel-panel" {id} bind:this={panel} role="group" aria-label="Appearance">
            {#each designFeels as feel}
                <button
                    class="feel-option"
                    type="button"
                    aria-pressed={current === feel.id}
                    onclick={() => choose(feel.id)}
                >
                    <span class={"feel-sample " + feel.id} aria-hidden="true"
                        ><i></i><i></i><i></i></span
                    >
                    <span>{feel.label}<small>{feel.detail}</small></span>
                    {#if current === feel.id}<Check size={15} />{/if}
                </button>
            {/each}
            <fieldset>
                <legend>Color mode <span>System is {systemDark ? "dark" : "light"}</span></legend>
                <div class="modes">
                    {#each colorModes as option}
                        <label>
                            <input
                                class="sr-only"
                                type="radio"
                                name={id + "-mode"}
                                value={option.value}
                                checked={mode === option.value}
                                onchange={() => chooseMode(option.value)}
                            />
                            <span><option.icon size={16} aria-hidden="true" />{option.label}</span>
                        </label>
                    {/each}
                </div>
            </fieldset>
        </div>
    {/if}
</div>

<style>
    .feel-switcher {
        position: relative;
    }
    .feel-trigger {
        display: flex;
        align-items: center;
        gap: 0.5rem;
        min-height: 2.75rem;
        color: var(--ink);
        background: transparent;
        border: 0;
        border-left: 1px solid var(--line-strong);
        padding: 0 0 0 clamp(1rem, 2.2vw, 2.2rem);
        font: var(--type-label);
        white-space: nowrap;
    }
    .feel-trigger strong {
        font-weight: 500;
        color: var(--ink-soft);
    }
    .light-icon {
        display: var(--light-icon);
    }
    .dark-icon {
        display: var(--dark-icon);
    }
    .feel-name {
        display: none;
    }
    :global(html[data-feel="editorial"]) .feel-name[data-feel-label="editorial"],
    :global(html[data-feel="gallery"]) .feel-name[data-feel-label="gallery"],
    :global(html[data-feel="immersive"]) .feel-name[data-feel-label="immersive"],
    :global(html[data-feel="studio"]) .feel-name[data-feel-label="studio"] {
        display: inline;
    }
    .feel-panel {
        position: absolute;
        z-index: 80;
        right: 0;
        top: calc(100% + 0.7rem);
        width: min(20rem, 92vw);
        max-height: calc(100dvh - 6rem);
        overflow-y: auto;
        overscroll-behavior: contain;
        display: grid;
        padding: 0.5rem;
        border: 1px solid var(--line-strong);
        background: var(--paper);
        box-shadow: 0 0.8rem 2.5rem #0002;
    }
    .feel-option {
        display: grid;
        grid-template-columns: 4.75rem 1fr 1rem;
        align-items: center;
        gap: 0.8rem;
        min-height: 4.5rem;
        padding: 0.5rem;
        border: 0;
        text-align: left;
        color: var(--ink);
        background: transparent;
        font: var(--type-label);
    }
    .feel-option:hover,
    .feel-option[aria-pressed="true"] {
        background: var(--paper-deep);
    }
    .feel-option small {
        display: block;
        color: var(--ink-soft);
        font-size: 0.8125rem;
        font-weight: 400;
    }
    fieldset {
        min-inline-size: 0;
        margin: 0.5rem 0 0;
        padding: 0 0.25rem 0.25rem;
        border: 0;
        font: var(--type-label);
    }
    legend {
        display: flex;
        align-items: baseline;
        justify-content: space-between;
        width: 100%;
        padding: 0.85rem 0.25rem 0.6rem;
        border-top: 1px solid var(--line);
    }
    legend span {
        color: var(--ink-soft);
        font-size: 0.8125rem;
        font-weight: 400;
    }
    .modes {
        display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr));
        padding: 0.2rem;
        gap: 0.2rem;
        background: var(--paper-deep);
        border-radius: 0.55rem;
    }
    label span {
        display: flex;
        justify-content: center;
        align-items: center;
        gap: 0.35rem;
        min-height: 2.75rem;
        border-radius: 0.4rem;
        cursor: pointer;
    }
    label:hover span {
        background: var(--paper);
    }
    input:checked + span {
        color: var(--on-accent-fill);
        background: var(--accent-fill);
    }
    input:focus-visible + span {
        outline: 2px solid var(--ink);
        outline-offset: 1px;
    }
    @media (forced-colors: active) {
        input:checked + span {
            border: 2px solid Highlight;
        }
    }
    .feel-sample {
        display: grid;
        height: 3.2rem;
        gap: 3px;
        padding: 6px;
        border: 1px solid #0003;
        background: #f9f6ee;
        border-color: light-dark(#0003, #ffffff45);
        background: light-dark(#f9f6ee, #1e1c1b);
        grid-template-columns: 5fr 1fr 1fr;
    }
    .feel-sample i {
        background: #a33428;
        background: light-dark(#a33428, #ff9e86);
    }
    .editorial i:nth-child(2) {
        background: #d4a965;
    }
    .editorial i:last-child {
        background: #182e39;
        background: light-dark(#182e39, #9cccd9);
    }
    .feel-sample.gallery {
        grid-template-columns: repeat(3, 1fr);
        background: #fff;
        background: light-dark(#fff, #121316);
    }
    .gallery i {
        background: #e1e3e6;
        border-top: 5px solid #111;
        border-bottom: 3px solid #1744d4;
        background: light-dark(#e1e3e6, #444852);
        border-top-color: light-dark(#111, #f7f8fc);
        border-bottom-color: light-dark(#1744d4, #9dbaff);
    }
    .feel-sample.immersive {
        grid-template-columns: 1fr auto auto;
        align-items: end;
        background: linear-gradient(35deg, #10130f 30%, #775638, #edbc78);
    }
    .immersive i {
        background: #eeede6;
        height: 7px;
        width: 7px;
        border-radius: 50%;
    }
    .immersive i:first-child {
        width: 55%;
        height: 3px;
        border-radius: 0;
    }
    .feel-sample.studio {
        background: #edf8f3;
        border-color: #447069;
        background: light-dark(#edf8f3, #092824);
        border-color: light-dark(#447069, #7fa89c);
        grid-template-columns: 2fr 3fr;
        grid-template-rows: 1fr 1fr;
    }
    .studio i {
        background: #006659;
        background: light-dark(#006659, #7de3c5);
    }
    .studio i:first-child {
        background: #cefa69;
        border: 1px solid #006659;
    }
    .studio i:last-child {
        grid-column: 2;
        grid-row: 1 / 3;
        background: #103d37;
        background: light-dark(#103d37, #327467);
    }
    @media (min-width: 1051px) and (max-width: 1250px), (max-width: 540px) {
        .feel-trigger strong {
            display: none;
        }
    }
    @media (max-width: 1050px) {
        .feel-switcher {
            position: static;
        }
        .feel-trigger {
            padding: 0 0.5rem;
            border-left: 0;
        }
        .feel-panel {
            right: var(--page-pad);
            top: 100%;
        }
    }
    @media (max-width: 400px) {
        .feel-trigger {
            padding: 0 0.25rem;
            gap: 0.35rem;
            font-size: 0.875rem;
        }
        .feel-panel {
            right: 4vw;
        }
    }
</style>
