// Pure run-scoped asynchronous state: never perform transport, storage or rendering.
export function reduceWorkbenchPatch(current, message) {
  var next=Object.assign({},current);
  if(Object.prototype.hasOwnProperty.call(message,"jobs"))next.jobs=message.jobs;
  if(Object.prototype.hasOwnProperty.call(message,"job_log"))next.job_log=message.job_log;
  if(message.server)next.server=Object.assign({},next.server||{},message.server);
  if(message.diagnostics){
    var run=String(message.run||""),same=String(current.run||"")===run;
    next.run=run;
    next.diagnostics=Object.assign({},same?current.diagnostics||{}:{},message.diagnostics);
    next.diagnostics.available=Object.assign({},same&&current.diagnostics?current.diagnostics.available||{}:{},message.diagnostics.available||{});
  }
  if(message.fit){
    next.fit_run=String(message.run||"");
    next.fit=message.fit;
  }
  return next;
}

export function projectWorkbenchPatch(incomingProps, live) {
  var incomingRun=String(incomingProps.workspace&&incomingProps.workspace.current_run||""),liveDiagnostics=String(live.run||"")===incomingRun?live.diagnostics:null,liveFit=String(live.fit_run||"")===incomingRun?live.fit:null;
  var props=Object.assign({},incomingProps);
  if(Object.prototype.hasOwnProperty.call(live,"jobs"))props.jobs=live.jobs;
  if(Object.prototype.hasOwnProperty.call(live,"job_log"))props.job_log=live.job_log;
  if(live.server)props.server=Object.assign({},incomingProps.server||{},live.server);
  if(liveFit)props.fit=liveFit;
  if(liveDiagnostics){
    props.diagnostics=Object.assign({},incomingProps.diagnostics||{},liveDiagnostics);
    props.diagnostics.available=Object.assign({},incomingProps.diagnostics&&incomingProps.diagnostics.available||{},liveDiagnostics.available||{});
  }
  return props;
}
