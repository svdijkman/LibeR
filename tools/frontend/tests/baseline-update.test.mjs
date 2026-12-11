import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {root} from '../build.mjs';
import {captureRenders, writeRenderBaselines} from '../update-baselines.mjs';

test('render updates are reproducible and retain independent protocol expectations', t => {
  const previous = JSON.parse(fs.readFileSync(new URL('./render-baseline.json', import.meta.url)));
  const captured = captureRenders();
  const directory = fs.mkdtempSync(path.join(os.tmpdir(), 'liber-render-update-'));
  t.after(() => fs.rmSync(directory, {recursive: true, force: true}));
  assert.deepEqual(writeRenderBaselines(directory, captured, previous), []);
  const output = JSON.parse(fs.readFileSync(path.join(directory, 'render-baseline.json')));
  assert.deepEqual(output, previous);
  assert.deepEqual(output.patchReplay, previous.patchReplay);
  const before = fs.readFileSync(path.join(directory, 'render-baseline.json'), 'utf8');
  writeRenderBaselines(directory, captureRenders(), output);
  assert.equal(fs.readFileSync(path.join(directory, 'render-baseline.json'), 'utf8'), before);
  assert.throws(() => writeRenderBaselines(directory, captured, {}), /patchReplay/);
});

test('intentional render changes can update snapshots without freezing declaration bodies', t => {
  const previous = JSON.parse(fs.readFileSync(new URL('./render-baseline.json', import.meta.url)));
  const captured = captureRenders((pkg, widget) => {
    const source = fs.readFileSync(path.join(root, pkg, 'inst/htmlwidgets', widget + '.js'), 'utf8');
    // Test-only edit of rendered text, never a change to the package sources.
    return pkg === 'LibeRtAD' ? source.replace('"No accuracy checks"', '"No accuracy checks yet"') : source;
  });
  const directory = fs.mkdtempSync(path.join(os.tmpdir(), 'liber-render-intent-'));
  t.after(() => fs.rmSync(directory, {recursive: true, force: true}));
  const changes = writeRenderBaselines(directory, captured, previous);
  assert(changes.length > 0, 'The intentional text edit must alter a rendered scenario.');
  assert(changes.every(name => name.startsWith('LibeRtAD/')));
  const output = JSON.parse(fs.readFileSync(path.join(directory, 'render-baseline.json')));
  assert.deepEqual(output.patchReplay, previous.patchReplay);
  assert.deepEqual(output.LibeRtAD, captured.baselines.LibeRtAD);
  assert.deepEqual(JSON.parse(fs.readFileSync(path.join(directory, 'render-snapshots/LibeRtAD.json'))), captured.snapshots.LibeRtAD);
});
