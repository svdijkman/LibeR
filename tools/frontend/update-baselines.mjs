// Intentional render-snapshot updates only. Protocol/reducer expectations are
// independent tests and must not be regenerated from observed implementation.
import fs from 'node:fs';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {root, workbenches, buildAll} from './build.mjs';
import {harness, canonical, fingerprint, scenarios} from './tests/harness.mjs';

export function captureRenders(readBundle = (pkg, widget) =>
  fs.readFileSync(path.join(root, pkg, 'inst/htmlwidgets', widget + '.js'), 'utf8')) {
  const baselines = {}, snapshots = {};
  for (const [pkg, widget] of Object.entries(workbenches)) {
    baselines[pkg] = {};
    snapshots[pkg] = {};
    const source = readBundle(pkg, widget);
    for (const scenario of scenarios(pkg)) {
      const app = harness(source, scenario.overrides, scenario.dark);
      const render = canonical(app.render({inputId: 'test-workbench', ...scenario.props}));
      const unmount = app.mount();
      const handlers = Object.keys(app.handlers).sort();
      const inputs = canonical(app.inputs);
      unmount();
      const listenersAfterUnmount = [...app.listeners]
        .filter(([, set]) => set.size).map(([key, set]) => [key, set.size]);
      snapshots[pkg][scenario.name] = {render, handlers, inputs, listenersAfterUnmount};
      baselines[pkg][scenario.name] = {
        render: fingerprint(render), handlers, inputs: fingerprint(inputs), listenersAfterUnmount
      };
    }
  }
  return {baselines, snapshots};
}

export function writeRenderBaselines(directory, captured, previous) {
  if (!Array.isArray(previous.patchReplay)) {
    throw Error('Existing independent patchReplay fixture is required; it is not regenerated.');
  }
  const changes = [];
  for (const [pkg, entries] of Object.entries(captured.baselines)) {
    for (const [name, fixture] of Object.entries(entries)) {
      if (JSON.stringify(previous[pkg]?.[name]) !== JSON.stringify(fixture)) changes.push(pkg + '/' + name);
    }
  }
  fs.mkdirSync(path.join(directory, 'render-snapshots'), {recursive: true});
  for (const [pkg, entries] of Object.entries(captured.snapshots)) {
    fs.writeFileSync(path.join(directory, 'render-snapshots', pkg + '.json'), JSON.stringify(entries, null, 2) + '\n');
  }
  // Keep unrelated behavioural fixtures, especially patch replay, untouched.
  fs.writeFileSync(path.join(directory, 'render-baseline.json'),
    JSON.stringify({...previous, ...captured.baselines}, null, 2) + '\n');
  return changes;
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  await buildAll(true);
  const directory = fileURLToPath(new URL('./tests/', import.meta.url));
  const previous = JSON.parse(fs.readFileSync(path.join(directory, 'render-baseline.json'), 'utf8'));
  const changes = writeRenderBaselines(directory, captureRenders(), previous);
  console.log('Updated inspectable render snapshots; changed scenarios: ' + changes.length);
  for (const name of changes) console.log('  ' + name);
  console.log('Review the snapshot diff before committing. Patch/reducer/transport tests were not updated.');
}
