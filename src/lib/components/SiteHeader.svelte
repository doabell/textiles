<script lang="ts">
    import { afterNavigate } from "$app/navigation";
    import { page } from "$app/state";
    import { Menu, X } from "@lucide/svelte";
    import BrandMark from "./BrandMark.svelte";
    import FeelSwitcher from "./FeelSwitcher.svelte";

    let menuOpen = $state(false);
    let menuButton: HTMLButtonElement;
    let headerElement: HTMLElement;

    afterNavigate(() => {
        menuOpen = false;
    });

    function closeMenu(event: KeyboardEvent) {
        if (event.key === "Escape" && menuOpen) {
            menuOpen = false;
            menuButton?.focus();
        }
    }

    function dismissOutside(event: Event) {
        if (menuOpen && !event.composedPath().includes(headerElement)) menuOpen = false;
    }

    const nav = [
        { href: "/", label: "Home" },
        { href: "/textiles/", label: "Textiles" },
        { href: "/atlas/", label: "Atlas" },
        { href: "/explore/", label: "Explore" },
        { href: "/map/", label: "Map" },
        { href: "/values/", label: "Compare" },
        { href: "/swatches/", label: "Swatches" },
        { href: "/about/", label: "About" },
    ];

    const isActive = (href: string) =>
        href === "/" ? page.url.pathname === "/" : page.url.pathname.startsWith(href);
</script>

<svelte:window onkeydown={closeMenu} onclick={dismissOutside} onfocusin={dismissOutside} />

<header class="site-header" bind:this={headerElement}>
    <a
        class="brand"
        href="/"
        aria-label="Dutch Textile Trade home"
        onclick={() => (menuOpen = false)}
    >
        <BrandMark compact />
        <span>
            <strong>Dutch Textile Trade</strong>
        </span>
    </a>

    <div class="header-actions">
        <nav class="desktop-nav" aria-label="Primary navigation">
            {#each nav as item}
                <a
                    class:active={isActive(item.href)}
                    aria-current={isActive(item.href) ? "page" : undefined}
                    href={item.href}>{item.label}</a
                >
            {/each}
        </nav>

        <FeelSwitcher onopen={() => (menuOpen = false)} />
        <button
            bind:this={menuButton}
            class="menu-button"
            aria-controls={menuOpen ? "mobile-navigation" : undefined}
            type="button"
            aria-label={menuOpen ? "Close navigation" : "Open navigation"}
            aria-expanded={menuOpen}
            onclick={() => (menuOpen = !menuOpen)}
        >
            {#if menuOpen}
                <X size={22} strokeWidth={1.7} />
            {:else}
                <Menu size={22} strokeWidth={1.7} />
            {/if}
        </button>
    </div>

    {#if menuOpen}
        <nav id="mobile-navigation" class="mobile-nav" aria-label="Mobile navigation">
            {#each nav as item}
                <a
                    aria-current={isActive(item.href) ? "page" : undefined}
                    class:active={isActive(item.href)}
                    href={item.href}
                    onclick={() => (menuOpen = false)}
                >
                    {item.label}
                </a>
            {/each}
            <div class="mobile-meta">
                <a href="/data-visualization/" onclick={() => (menuOpen = false)}
                    >All research apps</a
                >
                <a href="/data/" onclick={() => (menuOpen = false)}>Our data</a>
                <a href="/sources/" onclick={() => (menuOpen = false)}>Sources</a>
            </div>
        </nav>
    {/if}
</header>
