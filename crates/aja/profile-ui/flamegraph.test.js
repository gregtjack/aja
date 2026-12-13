import assert from 'node:assert/strict';
import test from 'node:test';
import { callTree, layout, view, visibleFrames, zoomAt } from './flamegraph.js';

test('zoom preserves the profile coordinate under the pointer even at maximum zoom', () => {
    const start = view(10, 60);
    const anchor = 0.25;
    for (const factor of [2, 100, 1e12]) {
        const zoomed = zoomAt(start, factor, anchor);
        assert.ok(zoomed.width > 0 && zoomed.width < start.width);
        assert.equal(zoomed.left + anchor * zoomed.width, 25);
        assert.deepEqual(zoomAt(zoomed, 1e-12, anchor), view(0, 100));
    }
});

test('panning clips callers to the viewport and hides offscreen siblings', () => {
    const root = callTree({
        rows: [{ name: 'main' }, { name: 'left' }, { name: 'right' }],
        paths: [[0, 0, 0], [1, 1, 60], [1, 2, 40]], scheduler: 0, total: 100,
    });
    const { frames } = layout(root);
    const spans = left => visibleFrames(frames, view(left, 40)).map(({ frame, x, w }) => [frame.node.name, x, w]);
    assert.deepEqual(spans(50), [
        ['All tasks', 0, 100], ['main', 0, 100], ['left', 0, 25], ['right', 25, 75],
    ]);
    assert.deepEqual(spans(110), [['All tasks', 0, 100], ['main', 0, 100], ['right', 0, 100]]);
    assert.deepEqual(spans(-10), [['All tasks', 0, 100], ['main', 0, 100], ['left', 0, 100]]);
});
