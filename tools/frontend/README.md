# Workbench build and contract tests

The four React workbenches have explicit ES-module sources in each package's
`inst/workbench-src`. R loads the committed, generated `inst/htmlwidgets/*Workbench.js`
as before. React and reactR remain supplied by the host; they are not duplicated
in the bundle. No Node installation or build step is required for package users.

From this directory, using Node 22 or newer:

```
npm ci --ignore-scripts
npm run build
npm run check
npm test
```

The lockfile pins development-only dependencies. CI verifies that bundled files
match the sources. Headless render/transport tests cover widget registration, payloads and lifecycle
without starting an interactive browser. These are not visual/browser-layout tests.

Module boundaries follow responsibilities: host dependencies, pure values and
state, transport, AI providers, model/editing workflows, diagnostics/results,
and UI components. The dependency graph must stay acyclic. Mathematical model
execution remains on the R/C++ side; these modules do not redefine estimators.

## Intentional UI changes

After editing `inst/workbench-src`, run:

```
npm run update-baselines
npm run check
npm test
```

The first command rebuilds all four widgets and updates render fingerprints plus
readable element-tree snapshots in `tests/render-snapshots/`. Review the diff to
confirm every change is intentional; do not accept a baseline update merely to
silence a failing test. Commit source, generated bundle and expected snapshots
together. The updater reports which scenarios changed and refuses stale bundles
when invoked directly. `npm test` and CI never regenerate expected results.

Patch replay, run identity, immutability, strict mode, explicit imports, acyclic
dependencies and transport cleanup remain independently asserted. The updater
does not change the `patchReplay` behavioural fixture. Tests also exercise a
temporary intentional text change to verify the update workflow without editing
the application or weakening those independent contracts.

`tests/source-move-baseline.json` is retained solely as historical evidence of
the refactor verified at commit `2790413`. Declaration hashes are no longer
enforced by ordinary CI: freezing function bodies would prevent legitimate
maintenance. Do not overwrite that historical file for subsequent UI changes.

The headless harness identifies hook fixtures by function name, so `keepNames`
is currently required by this test infrastructure. Bundle-size optimisation is
separate work and must first account for that dependency as well as application
uses of function names.
