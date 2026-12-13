<script>
    import { on } from 'svelte/events';
    import { callTree, layout, view, visibleFrames, zoomAt } from './flamegraph.js';

    let { profile, selected } = $props();
    let graph = $derived(layout(callTree(profile)));
    let range = $state.raw(view(0, 100));
    let visible = $derived(visibleFrames(graph.frames, range));
    let scale = $derived(100 / range.width);
    let detail = $state('');
    let viewport, height = $state(0);
    let step = $derived(Math.max(14, Math.min(23, Math.floor(height / (graph.levels || 1)))));
    let drag = null;
    let panning = $state(false);

    function reset() {
        range = view(0, 100);
        viewport.scrollTop = 0;
        detail = '';
    }

    function wheel(event) {
        event.preventDefault();
        const unit = event.deltaMode === 1 ? 16 : event.deltaMode === 2 ? height : 1;
        if (event.shiftKey) {
            viewport.scrollTop += (event.deltaY || event.deltaX) * unit;
        } else if (Math.abs(event.deltaX) > Math.abs(event.deltaY)) {
            range = view(range.left + event.deltaX * unit * range.width / viewport.clientWidth, range.width);
        } else {
            const anchor = (event.clientX - viewport.getBoundingClientRect().left) / viewport.clientWidth;
            const factor = Math.exp(-event.deltaY * unit * (event.ctrlKey ? 0.02 : 0.003));
            range = zoomAt(range, factor, anchor);
        }
    }

    function start(event) {
        if (event.button !== 0) return;
        drag = { id: event.pointerId, x: event.clientX, y: event.clientY, top: viewport.scrollTop, range };
    }

    function move(event) {
        if (drag?.id !== event.pointerId) return;
        const dx = event.clientX - drag.x;
        const dy = event.clientY - drag.y;
        if (!panning && Math.hypot(dx, dy) < 4) return;
        // Capture only after movement so a stationary click reaches the frame.
        if (!panning) viewport.setPointerCapture(event.pointerId);
        panning = true;
        range = view(drag.range.left - dx * drag.range.width / viewport.clientWidth, drag.range.width);
        viewport.scrollTop = drag.top - dy;
    }

    function stop() {
        drag = null;
        panning = false;
    }

    function fit(frame) {
        if (range.left === frame.left && range.width === frame.width) reset();
        else range = view(frame.left, frame.width);
    }

    function keydown(event) {
        if (event.target.tagName === 'INPUT') return;
        if (event.key === 'Escape') reset();
    }

    $effect(() => on(viewport, 'wheel', wheel, { passive: false }));
</script>

<svelte:window onkeydown={keydown} onpointermove={move} onpointerup={stop} onpointercancel={stop} />
<section class="flames" aria-label="Flamegraph">
    <div class="toolbar">
        <h2>Flamegraph</h2>
        <span class="caption">Inclusive wall time{#if profile.depthLimit} · First {profile.depthLimit} levels{/if}</span>
        <div class="controls">
            <button aria-label="Zoom out" disabled={scale === 1} onclick={() => range = zoomAt(range, 0.5, 0.5)}>−</button>
            <output>{scale.toFixed(scale < 100 ? 2 : 0)}×</output>
            <button aria-label="Zoom in" disabled={scale >= 1e6} onclick={() => range = zoomAt(range, 2, 0.5)}>+</button>
            <button id="reset" title="Reset zoom (Esc)" onclick={reset}>Reset zoom</button>
        </div>
    </div>
    <div class="overview" title="Visible share of the full profile">
        <div style:left="{range.left}%" style:width="{range.width}%"></div>
    </div>
    <div id="viewport" bind:this={viewport} bind:clientHeight={height} class:panning
        role="group" aria-label="Call stacks" onpointerdown={start}>
        <div id="graph" style:height="{graph.levels * step}px" style:--step="{step}px">
            {#each visible as { frame, x, w } (frame.node)}
                <button
                    aria-label={frame.description}
                    class:dim={selected && selected !== frame.node.row}
                    class:highlight={selected === frame.node.row}
                    style:left="{x}%" style:width="{w}%"
                    style:top="{frame.depth * step}px" style:background={frame.node.color}
                    onmouseenter={() => detail = frame.description} onmouseleave={() => detail = ''}
                    onfocus={() => detail = frame.description} onblur={() => detail = ''}
                    onclick={() => fit(frame)}
                >{frame.node.name}</button>
            {/each}
        </div>
    </div>
    <div id="detail" aria-live="polite">
        {detail || (graph.levels ? 'Wheel to zoom · Drag to pan · Click to fit · Shift + wheel to scroll stacks' : 'No elapsed time recorded')}
    </div>
</section>
