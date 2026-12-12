<script lang="ts">
    let { compact = false }: { compact?: boolean } = $props();
</script>

<span class:compact class="brand-mark" aria-hidden="true"></span>

<style>
    .brand-mark {
        width: 3.25rem;
        aspect-ratio: 1;
        flex: none;
        background: currentColor;
        mask: url("/favicon.svg") center / contain no-repeat;
    }
    .compact {
        width: 2.55rem;
        background: var(--madder);
    }
</style>
