import vm from 'node:vm';
import crypto from 'node:crypto';

// Deliberately headless: compare React element contracts, hooks, handlers and
// Shiny payloads without a browser/GPU/network or a long-running Shiny process.
export function harness(source, overrides = {}, dark = false) {
  const widgets = {}, handlers = {}, listeners = new Map(), effects = [], inputs = [], states = [], timers=[];
  let mountedEffects=0;
  let current = '', index = 0;
  const eventTarget = label => ({
    addEventListener(name, fn) { const key=label+':'+name; if(!listeners.has(key))listeners.set(key,new Set()); listeners.get(key).add(fn); },
    removeEventListener(name, fn) { listeners.get(label+':'+name)?.delete(fn); },
    dispatchEvent(event) { for(const fn of listeners.get(label+':'+event.type)||[])fn(event); }
  });
  const React = {
    createElement(type, props, ...children) {
      props = {...props}; if(children.length)props.children=children.length===1?children[0]:children;
      if(typeof type==='function') {
        const previous=[current,index]; current=type.name; index=0;
        try{return type(props);}finally{[current,index]=previous;}
      }
      return {type,props};
    },
    useState(initial) {
      const slot=index++, value=Object.hasOwn(overrides[current]||{},slot)?overrides[current][slot]:typeof initial==='function'?initial():initial;
      const state={component:current,slot,value}; states.push(state);
      return [value,next=>{state.value=typeof next==='function'?next(state.value):next;}];
    },
    useRef(value){return {current:value};},
    useEffect(fn){effects.push(fn);}, useLayoutEffect(fn){effects.push(fn);},
    useMemo(fn){return fn();},useCallback(fn){return fn;},memo(fn){return fn;},
    Fragment:'Fragment'
  };
  const document={...eventTarget('document'),activeElement:{focus(){}},documentElement:{classList:{add(){},remove(){},toggle(){}}},body:{classList:{add(){},remove(){},toggle(){}}},getElementById(){return null;}};
  const window={...eventTarget('window'),setTimeout(fn){timers.push(fn);return timers.length;},clearTimeout(){},setInterval(){return 1;},clearInterval(){},localStorage:{getItem(){return null;},setItem(){}},
    LibeRDesign:{theme:{initialDark(){return dark;},store(){}},taskState:{use(r,id,task){return task||{running:false};}}},
    Shiny:{addCustomMessageHandler(name,fn){handlers[name]=fn;},setInputValue(...args){inputs.push(args);}}
  };
  class FixedDate extends Date { static now(){return 1700000000000;} }
  const context=vm.createContext({React,reactR:{reactWidget(name,kind,components){widgets[name]={kind,components};}},window,document,console,
    Date:FixedDate,setTimeout:window.setTimeout,clearTimeout:window.clearTimeout,
    CustomEvent:class {constructor(type,options){this.type=type;this.detail=options?.detail;}},
    navigator:{},Worker:class{constructor(){throw Error('Unexpected worker startup during render');}}
  });
  vm.runInContext(source,context,{timeout:2000});
  return {widgets,handlers,listeners,inputs,states,window,document,context,
    render(props={}){const registration=Object.values(widgets)[0];return React.createElement(Object.values(registration.components)[0],{fit:{available:false},editor:{},model:{},data:{},dataset:{},workspace:{},server:{},diagnostics:{available:{}},...props});},
    mount(){const cleanup=effects.slice(mountedEffects).map(fn=>fn()).filter(fn=>typeof fn==='function');mountedEffects=effects.length;return()=>cleanup.reverse().forEach(fn=>fn());},
    flushTimers(){let count=0;while(timers.length){if(++count>100)throw Error('Unbounded timer loop');timers.shift()();}}
  };
}
export function canonical(value) {
  return JSON.parse(JSON.stringify(value,(key,item)=>typeof item==='function'?'[function]':key==='ref'?'[ref]':item));
}
export function fingerprint(value) {return crypto.createHash('sha256').update(JSON.stringify(canonical(value))).digest('hex');}
export const patchSequence = [
  {inputId:'another-widget',jobs:[{id:'wrong'}]},
  {inputId:'test-workbench',jobs:[{id:'job1',status:'running'}],job_log:['started'],server:{status:'online'}},
  {run:'run1',diagnostics:{available:{vpc:true},vpc:{image:'vpc1'}}},
  {run:'run1',diagnostics:{available:{npc:true},npc:{image:'npc1'}}},
  {run:'run2',diagnostics:{available:{npde:true},npde:{image:'npde2'}}},
  {run:'run2',fit:{available:true,ofv:42}},
  {jobs:[],job_log:[],server:{status:'offline'}}
];
export function scenarios(packageName) {
  const scenarios=[{name:'empty-light',overrides:{},dark:false},{name:'empty-dark',overrides:{},dark:true}];
  const tabs={LibeRation:['LibeRWorkbench',1,['jobs','data']],LibeRality:['App',1,['model','schedule','objectives','precision','simulation','robustness','optimisation']],LibeRator:['LibeRatorWorkbench',0,['posterior','regimens','forecast','evidence']],LibeRtAD:['Workbench',1,['accuracy','log']]};
  const [component,slot,values]=tabs[packageName];
  for(const value of values)scenarios.push({name:'tab-'+value,overrides:{[component]:{[slot]:value}}});
  const dialogs={LibeRality:['App',2,[{type:'identity'},{type:'criterion-help'},{type:'wizard'}]],LibeRator:['LibeRatorWorkbench',1,['patient','medication','assessment_static','endpoint_library','model_library']]};
  if(dialogs[packageName]){const [c,s,values]=dialogs[packageName];for(const value of values)scenarios.push({name:'dialog-'+(value.type||value),overrides:{[c]:{[s]:value}}});}
  if(packageName==='LibeRation'){
    for(const tab of ['gof','vpc','hmm','kalman'])scenarios.push({name:'diagnostic-'+tab,overrides:{HomePage:{0:tab}},props:{workspace:{current_run:'run2'},fit:{available:true,gof_loaded:false},diagnostics:{available:{vpc:true}},hmm:{available:true},kalman:{available:true}}});
    for(const run of ['run1','run2'])scenarios.push({name:'projection-'+run,overrides:{LibeRWorkbench:{0:{run:'run2',fit_run:'run2',fit:{available:true,ofv:42},diagnostics:{available:{vpc:true},vpc:{image:'plot'}},server:{status:'online'},jobs:[]}}},props:{workspace:{current_run:run}}});
  }
  return scenarios;
}
