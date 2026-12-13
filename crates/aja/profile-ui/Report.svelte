<script>
    import Flamegraph from './Flamegraph.svelte';
    import Hotspots from './Hotspots.svelte';

    let { profile } = $props();
    let split = $state(55);
    let workspace;
    let selected = $state.raw(null);

    function resize(event) {
        if (!event.currentTarget.hasPointerCapture(event.pointerId)) return;
        const bounds = workspace.getBoundingClientRect();
        split = Math.max(20, Math.min(80, 100 * (event.clientY - bounds.top) / bounds.height));
    }
</script>

<header>
    <svg width="21" height="18" viewBox="0 0 21 18" fill="currentColor" aria-hidden="true">
        <path d="M0 14h21v4H0zM0 8h12v4H0zM14 8h7v4h-7zM4 2h8v4H4z"/>
    </svg>
    <strong>Aja Profiler</strong>
    <h1 title={profile.program}>{profile.program}</h1>
    <span>Wall time <b>{profile.total.toFixed(3)} ms</b></span>
</header>
<div class="workspace" bind:this={workspace} style:--split="{split}%">
    <Flamegraph {profile} {selected} />
    <input class="divider" type="range" min="20" max="80" step="1" aria-label="Flamegraph pane height"
        value={split} oninput={event => split = event.target.valueAsNumber}
        onpointerdown={event => { event.preventDefault(); event.currentTarget.setPointerCapture(event.pointerId); }}
        onpointermove={resize} ondblclick={() => split = 55} />
    <Hotspots rows={profile.rows} bind:selected />
</div>
<footer>
    <b>VM</b>
    <span>Instructions <b>{profile.instructions.toLocaleString()}</b></span>
    <span>Tasks spawned <b>{profile.tasks.toLocaleString()}</b></span>
    <span>Scheduler / wait <b>{profile.scheduler.toFixed(3)} ms</b></span>
    <span>GC <b>{profile.collections.toLocaleString()} cycles · {profile.gc.toFixed(3)} ms</b></span>
    <span>Heap at end <b>{profile.heap.toLocaleString()} bytes</b></span>
</footer>
