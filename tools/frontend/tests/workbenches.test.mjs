import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import vm from 'node:vm';
import path from 'node:path';
import {parse} from 'acorn';
import {analyze} from 'eslint-scope';
import {root,workbenches} from '../build.mjs';
import {harness,fingerprint,scenarios,patchSequence,canonical} from './harness.mjs';

// Snapshot updates must not approve an unbound label or a duplicate target.
// The objectives tab renders the same picker in the sidebar and main panel.
function checkSelectLabels(tree, pkg, scenario) {
  const expected = [];
  if (pkg === 'LibeRality') {
    expected.push('Design criterion');
    if (scenario === 'tab-objectives') expected.push('Design criterion');
  }
  if (pkg === 'LibeRator') expected.push('Medication', 'Population model');
  if (!expected.length) return;

  const nodes = [];
  function visit(node) {
    if (Array.isArray(node)) return node.forEach(visit);
    if (!node?.props) return;
    nodes.push(node);
    visit(node.props.children);
  }
  visit(tree);
  const labels = nodes.filter(n => n.type === 'label' && expected.includes(n.props.children));
  assert.deepEqual(labels.map(n => n.props.children).sort(), expected);
  const ids = labels.map(n => n.props.htmlFor);
  assert.equal(new Set(ids).size, ids.length, 'Each picker needs its own label target');
  for (const id of ids) {
    assert.ok(typeof id === 'string' && id.trim(), 'Missing htmlFor');
    const targets = nodes.filter(n => n.props.id === id);
    assert.deepEqual(targets.map(n => n.type), ['select'], 'Expected one select for ' + id);
  }
}

function files(directory){return fs.readdirSync(directory,{withFileTypes:true}).flatMap(entry=>entry.isDirectory()?files(path.join(directory,entry.name)):[path.join(directory,entry.name)]);}
for(const [pkg,widget] of Object.entries(workbenches)) {
  test(pkg+': explicit imports and acyclic module dependencies',()=>{
    const directory=path.join(root,pkg,'inst/workbench-src'),edges=new Map();
    for(const file of files(directory).filter(file=>file.endsWith('.js'))){
      const source=fs.readFileSync(file,'utf8').replaceAll('\r\n','\n');
      const ast=parse(source,{ecmaVersion:'latest',sourceType:'module',ranges:true});
      const allowed=new Set(['globalThis','Array','undefined','Number','isFinite','window','document','Math','Object','Date','String','Error','setTimeout','clearTimeout','Worker','Promise','JSON','RegExp','FileReader','Boolean','isNaN','navigator','Set','CustomEvent']);
      const unresolved=analyze(ast,{ecmaVersion:2022,sourceType:'module',optimistic:true}).globalScope.through.map(ref=>ref.identifier.name);
      assert.deepEqual([...new Set(unresolved.filter(name=>!allowed.has(name)))],[],file+': unresolved imports');
      edges.set(file,ast.body.filter(n=>n.type==='ImportDeclaration').map(n=>path.resolve(path.dirname(file),n.source.value)));
    }
    const complete=new Set();
    function visit(file,stack=[]){assert(!stack.includes(file),'Dependency cycle: '+[...stack,file].join(' -> '));assert(edges.has(file),'Missing module '+file);if(complete.has(file))return;for(const dep of edges.get(file))visit(dep,[...stack,file]);complete.add(file);}
    for(const file of edges.keys())visit(file);
  });
  for(const scenario of scenarios(pkg))test(pkg+': '+scenario.name+' reviewed render and lifecycle contract',()=>{
    const source=fs.readFileSync(path.join(root,pkg,'inst/htmlwidgets',widget+'.js'),'utf8');
    const fixture=JSON.parse(fs.readFileSync(new URL('./render-baseline.json',import.meta.url)))[pkg][scenario.name];
    const app=harness(source,scenario.overrides,scenario.dark);
    const tree=app.render({inputId:'test-workbench',...scenario.props});
    checkSelectLabels(tree, pkg, scenario.name);
    const snapshot=JSON.parse(fs.readFileSync(new URL('./render-snapshots/'+pkg+'.json',import.meta.url)))[scenario.name];
    assert.deepEqual(canonical(tree),snapshot.render,'Inspectable render snapshot changed');
    assert.equal(fingerprint(snapshot.render),fixture.render,'Snapshot and fingerprint disagree');
    assert.equal(fingerprint(tree),fixture.render,'React element tree changed');
    assert.deepEqual(Object.keys(app.widgets),[widget]);
    const component=Object.values(app.widgets[widget].components)[0];
    assert.throws(()=>component.caller,{name:'TypeError'},'Generated IIFE must preserve original strict mode');
    const unmount=app.mount();
    assert.deepEqual(Object.keys(app.handlers).sort(),fixture.handlers);
    assert.equal(fingerprint(app.inputs),fixture.inputs);
    assert.deepEqual(canonical(app.inputs),snapshot.inputs);
    unmount();
    assert.deepEqual([...app.listeners].filter(([,set])=>set.size).map(([key,set])=>[key,set.size]),fixture.listenersAfterUnmount);
  });
}

test('asynchronous patches preserve legacy replay, run identity and immutable inputs',async()=>{
  const file=path.join(root,'LibeRation/inst/workbench-src/state/workbench-patch.js');
  const {reduceWorkbenchPatch,projectWorkbenchPatch}=await import('data:text/javascript;base64,'+Buffer.from(fs.readFileSync(file,'utf8')).toString('base64'));
  const source=fs.readFileSync(path.join(root,'LibeRation/inst/htmlwidgets/liberWorkbench.js'),'utf8');
  const expected=JSON.parse(fs.readFileSync(new URL('./render-baseline.json',import.meta.url))).patchReplay;
  const app=harness(source);app.render({inputId:'test-workbench'});const unmount=app.mount();
  let state={};
  patchSequence.forEach((detail,i)=>{
    const before=fingerprint(state);
    if(!detail.inputId||detail.inputId==='test-workbench'){
      const next=reduceWorkbenchPatch(state,detail);assert.equal(fingerprint(state),before);state=next;
    }
    app.window.dispatchEvent({type:'liber-workbench-patch',detail});
    assert.deepEqual(canonical(state),expected[i]);
    assert.deepEqual(canonical(app.states.find(s=>s.component==='LibeRWorkbench'&&s.slot===0).value),expected[i]);
  });
  const props={workspace:{current_run:'run1'},fit:{available:false},diagnostics:{available:{}}};
  assert.equal(projectWorkbenchPatch(props,state).fit.available,false);
  assert.deepEqual(projectWorkbenchPatch(props,state).diagnostics.available,{});
  assert.equal(projectWorkbenchPatch({...props,workspace:{current_run:'run2'}},state).fit.ofv,42);
  unmount();const before=fingerprint(app.states);app.window.dispatchEvent({type:'liber-workbench-patch',detail:{jobs:[{id:'late'}]}});assert.equal(fingerprint(app.states),before);
});

test('Shiny patches remain deferred, scoped and inert after unmount/remount',()=>{
  const app=harness(fs.readFileSync(path.join(root,'LibeRation/inst/htmlwidgets/liberWorkbench.js'),'utf8'));
  app.render({inputId:'first'});let unmount=app.mount();
  const first=app.states.find(s=>s.component==='LibeRWorkbench'&&s.slot===0);
  app.handlers['liber-workbench-patch']({inputId:'first',jobs:[{id:'first-job'}]});
  assert.deepEqual(canonical(first.value),{});app.flushTimers();assert.equal(first.value.jobs[0].id,'first-job');
  app.handlers['liber-workbench-patch']({inputId:'first',jobs:[{id:'late-job'}]});unmount();
  app.render({inputId:'second'});unmount=app.mount();app.flushTimers();
  const second=app.states.filter(s=>s.component==='LibeRWorkbench'&&s.slot===0).at(-1);
  assert.deepEqual(canonical(second.value),{});assert.equal(first.value.jobs[0].id,'first-job');
  app.handlers['liber-workbench-patch']({inputId:'second',jobs:[{id:'second-job'}]});app.flushTimers();
  assert.equal(second.value.jobs[0].id,'second-job');
  unmount();assert.equal(app.listeners.get('window:liber-workbench-patch').size,0);
});

test('plot patches cannot outlive a selection, a full render or a same-input reconnect',async()=>{
  const file=path.join(root,'LibeRation/inst/workbench-src/state/workbench-patch.js');
  const {reduceWorkbenchPatch,projectWorkbenchPatch}=await import('data:text/javascript;base64,'+Buffer.from(fs.readFileSync(file,'utf8')).toString('base64'));
  const props={inputId:'workbench',task:{scope:'one'},workspace:{current_run:'same'},
    server:{selectionRevision:4,patchRevision:0,queue_id:'local'},fit:{available:false}};
  const patch={inputId:'workbench',scope:'one',selectionRevision:4,patchRevision:1,queueId:'local',
    run:'same',fit:{available:true,ofv:42},diagnostics:{vpc:{image:'old'}}};
  let live=reduceWorkbenchPatch({},patch,props);
  assert.equal(projectWorkbenchPatch(props,live).fit.ofv,42);
  for(const changed of [
    {...props,server:{...props.server,selectionRevision:6}},
    {...props,server:{...props.server,patchRevision:1}},
    {...props,task:{scope:'two'}}
  ]){
    assert.equal(projectWorkbenchPatch(changed,live).fit.available,false);
    assert.deepEqual(reduceWorkbenchPatch({},patch,changed),{});
  }
  const fresh={...props,server:{...props.server,selectionRevision:6,patchRevision:1}};
  live=reduceWorkbenchPatch(live,{...patch,selectionRevision:6,patchRevision:3,fit:{ofv:11},diagnostics:{npc:{image:'new'}}},fresh);
  assert.equal(projectWorkbenchPatch(fresh,live).diagnostics.vpc,undefined);
  assert.equal(reduceWorkbenchPatch(live,{...patch,selectionRevision:6,patchRevision:2},fresh),live);
  assert.equal(reduceWorkbenchPatch(live,{...patch,patchRevision:4},fresh),live);
  assert.equal(reduceWorkbenchPatch(live,{...patch,selectionRevision:6,queueId:'other',patchRevision:4},fresh),live);
  assert.equal(projectWorkbenchPatch(fresh,live).fit.ofv,11);
  const app=harness(fs.readFileSync(path.join(root,'LibeRation/inst/htmlwidgets/liberWorkbench.js'),'utf8'));
  app.render(props);let unmount=app.mount();
  app.handlers['liber-workbench-patch'](patch);
  unmount();
  app.render({...props,task:{scope:'two'}});unmount=app.mount();app.flushTimers();
  const latest=app.states.filter(s=>s.component==='LibeRWorkbench'&&s.slot===0).at(-1);
  assert.deepEqual(canonical(latest.value),{});
  app.handlers['liber-workbench-patch']({...patch,scope:'two'});app.flushTimers();
  assert.equal(latest.value.fit.ofv,42);
  unmount();
});

test('task notifications cannot revive cancelled work or overwrite a reconnected session',()=>{
  const app=harness('');
  delete app.window.LibeRDesign.taskState;
  vm.runInContext(fs.readFileSync(path.join(root,'tools/shared/gui/liber-design-system.js'),'utf8'),app.context);
  const use=app.window.LibeRDesign.taskState.use,React=app.context.React;
  const task={scope:'one',revision:1,inputId:'same',id:'old',running:true};
  use(React,'same',task);
  let unmount=app.mount();
  const notify=app.handlers['liber-task-state'];
  notify({...task,revision:2,running:false});notify(task);
  assert.equal(app.states[0].value.running,false);
  unmount();
  use(React,'same',{...task,scope:'two',revision:0,running:false});unmount=app.mount();
  notify({...task,revision:3});assert.equal(app.states[1].value.running,false);
  notify({...task,scope:'two',id:'new'});assert.equal(app.states[1].value.id,'new');
  unmount();
});

test('new model preview supersedes an older request even with the same selected key',()=>{
  const app=harness(fs.readFileSync(path.join(root,'LibeRality/inst/htmlwidgets/liberalityWorkbench.js'),'utf8'));
  app.render({inputId:'workbench',task:{scope:'one'},workflow:{revision:4}});
  const unmount=app.mount(),notify=app.handlers['liberality-model-browser'];
  const browser=app.states.find(s=>s.component==='App'&&s.slot===4);
  const pending={scope:'one',selectionRevision:4,selectedKey:'model',requestId:'new'};
  app.window.dispatchEvent({type:'liberality:model-browser',detail:{...pending,pending:true}});
  notify({...pending,preview:{name:'current'}});
  for(const stale of [{requestId:'old'},{scope:'other'},{selectionRevision:3}]) {
    notify({...pending,...stale,preview:{name:'old'}});
    assert.equal(browser.value.preview.name,'current');
  }
  unmount();
});

test('benchmark logs reject replay, superseded processes and deferred callbacks after unmount',()=>{
  const app=harness(fs.readFileSync(path.join(root,'LibeRtAD/inst/htmlwidgets/libertadWorkbench.js'),'utf8'));
  app.render({inputId:'workbench',task:{scope:'one'},ecosystemId:'new',ecosystemLog:['start']});
  const unmount=app.mount(),notify=app.handlers['libertad-workbench-patch'];
  const log=app.states.find(s=>s.component==='Workbench'&&s.slot===5);
  const patch={inputId:'workbench',scope:'one',ecosystemId:'new',offset:1,ecosystemLogAppend:['next']};
  notify({...patch,ecosystemId:'old',ecosystemLogAppend:['wrong']});
  notify({...patch,scope:'other',ecosystemLogAppend:['wrong']});
  notify(patch);notify(patch);app.flushTimers();
  assert.deepEqual(canonical(log.value),['start','next']);
  notify({...patch,offset:2});unmount();app.flushTimers();
  assert.deepEqual(canonical(log.value),['start','next']);
});
