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
match the sources. Source-move fingerprints preserve the original declarations;
headless render/transport tests cover widget registration, payloads and lifecycle
without starting an interactive browser. These are not visual/browser-layout tests.

Module boundaries follow responsibilities: host dependencies, pure values and
state, transport, AI providers, model/editing workflows, diagnostics/results,
and UI components. The dependency graph must stay acyclic. Mathematical model
execution remains on the R/C++ side; these modules do not redefine estimators.
