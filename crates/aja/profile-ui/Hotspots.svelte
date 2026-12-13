<script>
    let { rows, selected = $bindable() } = $props();
    const columns = [
        ['name', 'Function'], ['percent', 'Self %'], ['ms', 'Self ms'],
        ['calls', 'Calls'], ['instructions', 'Instructions'], ['location', 'Source']
    ];
    let sort = $state('ms');
    let descending = $state(true);
    let filter = $state('');
    let query = $derived(filter.trim().toLowerCase());
    let matches = $derived(rows.filter(row =>
        row.name.toLowerCase().includes(query) || row.location.toLowerCase().includes(query)
    ).sort((a, b) => {
        const order = typeof a[sort] === 'number' ? a[sort] - b[sort] : a[sort].localeCompare(b[sort]);
        return descending ? -order : order;
    }));

    function reorder(key) {
        descending = sort === key ? !descending : key !== 'name' && key !== 'location';
        sort = key;
    }
</script>

<section class="hotspots" aria-label="Function hotspots">
    <div class="toolbar">
        <h2>Functions</h2>
        <span>{matches.length} / {rows.length}</span>
        {#if selected}
            <button class="clear" onclick={() => selected = null}>Clear highlight ×</button>
        {:else}
            <span class="caption">Select a function to highlight its frames</span>
        {/if}
        <input type="search" bind:value={filter} aria-label="Filter functions or files" placeholder="Filter functions or files…">
    </div>
    <div class="table">
        <table>
            <thead>
                <tr>
                    {#each columns as [key, label]}
                        <th aria-sort={sort !== key ? 'none' : descending ? 'descending' : 'ascending'}>
                            <button onclick={() => reorder(key)}>{label}{sort === key ? descending ? ' ↓' : ' ↑' : ''}</button>
                        </th>
                    {/each}
                </tr>
            </thead>
            <tbody>
                {#each matches as row (row)}
                    <tr class:active={selected === row}>
                        <th scope="row"><button aria-pressed={selected === row} onclick={() => selected = selected === row ? null : row}>{row.name}</button></th>
                        <td>
                            <span class="track"><span style:width="{row.percent}%"></span></span>
                            {row.percent.toFixed(2)}%
                        </td>
                        <td>{row.ms.toFixed(3)}</td>
                        <td>{row.calls.toLocaleString()}</td>
                        <td>{row.instructions.toLocaleString()}</td>
                        <td>{row.location}</td>
                    </tr>
                {:else}
                    <tr><td colspan="6">No matching functions</td></tr>
                {/each}
            </tbody>
        </table>
    </div>
</section>
