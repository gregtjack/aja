const colors = ['#ffa572', '#ffd078', '#ff9584', '#ffc588', '#fda09d', '#ffb250'];

// Paths are in parent-first order. Sum their exclusive milliseconds in
// reverse so every frame includes its descendants exactly once.
export function callTree({ rows, paths, scheduler, total }) {
    const root = { name: 'All tasks', total, children: [], color: '#abc3de' };
    const nodes = [root];
    for (const [parent, index, time] of paths) {
        const { name, location } = rows[index];
        const node = { row: rows[index], name, location, total: time, children: [], color: colors[index % colors.length] };
        nodes[parent].children.push(node);
        nodes.push(node);
    }
    for (let i = paths.length; i > 0; i--) {
        const [parent] = paths[i - 1];
        if (parent !== 0) nodes[parent].total += nodes[i].total;
    }
    root.children.push({ name: 'Scheduler / wait', total: scheduler, children: [], color: '#b6c6d5' });
    for (const node of nodes) node.children.sort((a, b) => b.total - a.total);
    return root;
}

export function layout(base) {
    const frames = [];
    let levels = 0;
    function visit(node, left, depth) {
        if (!node.total) return;
        const width = 100 * node.total / base.total;
        const share = width.toFixed(2);
        const label = `${node.name} · ${node.total.toFixed(3)} ms · ${share}% of run`;
        const description = node.location ? `${label} · ${node.location}` : label;
        frames.push({ node, left, width, depth, description });
        levels = Math.max(levels, depth + 1);
        for (const child of node.children) {
            visit(child, left, depth + 1);
            left += 100 * child.total / base.total;
        }
    }
    visit(base, 0, 0);
    return { frames, levels };
}

// The visible interval is in percentage points of the full profile.
export function view(left, width) {
    width = Math.max(0.0001, Math.min(100, width));
    return { left: Math.max(0, Math.min(100 - width, left)), width };
}

export function zoomAt(current, factor, anchor) {
    const width = view(0, current.width / factor).width;
    return view(current.left + anchor * (current.width - width), width);
}

// Clip before drawing to keep labels readable when the frame starts offscreen.
export function visibleFrames(frames, { left, width }) {
    const visible = [];
    for (const frame of frames) {
        const start = Math.max(frame.left, left);
        const end = Math.min(frame.left + frame.width, left + width);
        if (end > start) visible.push({ frame, x: 100 * (start - left) / width, w: 100 * (end - start) / width });
    }
    return visible;
}
