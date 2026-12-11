import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import crypto from 'node:crypto';
import {parse} from 'acorn';
import {analyze} from 'eslint-scope';
import {root,workbenches} from '../build.mjs';
import {harness,fingerprint,scenarios,patchSequence,canonical} from './harness.mjs';

const baseline=JSON.parse(fs.readFileSync(new URL('./source-move-baseline.json',import.meta.url)));
function files(directory){return fs.readdirSync(directory,{withFileTypes:true}).flatMap(entry=>entry.isDirectory()?files(path.join(directory,entry.name)):[path.join(directory,entry.name)]);}
for(const [pkg,widget] of Object.entries(workbenches)) {
  test(pkg+': preserved declaration bodies and explicit acyclic imports',()=>{
    const directory=path.join(root,pkg,'inst/workbench-src'),actual=new Map(),edges=new Map();
    for(const file of files(directory).filter(file=>file.endsWith('.js'))){
      const source=fs.readFileSync(file,'utf8').replaceAll('\r\n','\n');
      const ast=parse(source,{ecmaVersion:'latest',sourceType:'module',ranges:true});
      const allowed=new Set(['globalThis','Array','undefined','Number','isFinite','window','document','Math','Object','Date','String','Error','setTimeout','clearTimeout','Worker','Promise','JSON','RegExp','FileReader','Boolean','isNaN','navigator','Set','CustomEvent']);
      const unresolved=analyze(ast,{ecmaVersion:2022,sourceType:'module',optimistic:true}).globalScope.through.map(ref=>ref.identifier.name);
      assert.deepEqual([...new Set(unresolved.filter(name=>!allowed.has(name)))],[],file+': unresolved imports');
      edges.set(file,ast.body.filter(n=>n.type==='ImportDeclaration').map(n=>path.resolve(path.dirname(file),n.source.value)));
      for(const node of ast.body){
        const names=node.type==='FunctionDeclaration'?[node.id.name]:node.type==='VariableDeclaration'?node.declarations.map(d=>d.id.name):[];
        if(names.length)actual.set(names.join(','),crypto.createHash('sha256').update(source.slice(node.start,node.end)).digest('hex'));
      }
    }
    for(const item of baseline[pkg]){
      // This shell delegates its former inline patch block to a pure reducer and
      // scoped subscription. Its render/lifecycle and patch replay gates below
      // replace byte comparison for that one intentional boundary extraction.
      if(pkg==='LibeRation'&&item.names[0]==='LibeRWorkbench')continue;
      assert.equal(actual.get(item.names.join(',')),item.sha256,item.names.join(','));
    }
    const complete=new Set();
    function visit(file,stack=[]){assert(!stack.includes(file),'Dependency cycle: '+[...stack,file].join(' -> '));assert(edges.has(file),'Missing module '+file);if(complete.has(file))return;for(const dep of edges.get(file))visit(dep,[...stack,file]);complete.add(file);}
    for(const file of edges.keys())visit(file);
  });
  for(const scenario of scenarios(pkg))test(pkg+': '+scenario.name+' legacy render and lifecycle contract',()=>{
    const source=fs.readFileSync(path.join(root,pkg,'inst/htmlwidgets',widget+'.js'),'utf8');
    const fixture=JSON.parse(fs.readFileSync(new URL('./render-baseline.json',import.meta.url)))[pkg][scenario.name];
    const app=harness(source,scenario.overrides,scenario.dark);
    const tree=app.render({inputId:'test-workbench',...scenario.props});
    assert.equal(fingerprint(tree),fixture.render,'React element tree changed');
    assert.deepEqual(Object.keys(app.widgets),[widget]);
    const component=Object.values(app.widgets[widget].components)[0];
    assert.throws(()=>component.caller,{name:'TypeError'},'Generated IIFE must preserve original strict mode');
    const unmount=app.mount();
    assert.deepEqual(Object.keys(app.handlers).sort(),fixture.handlers);
    assert.equal(fingerprint(app.inputs),fixture.inputs);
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
