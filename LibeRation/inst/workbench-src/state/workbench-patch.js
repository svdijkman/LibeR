// A full render supersedes all patches through its patchRevision. Reopening
// the same run, including an unsaved fit, starts a distinct selection.
function currentPatch(patch, props) {
  var scope=props.task&&props.task.scope,server=props.server||{};
  if (!scope) return !patch.scope;
  return patch.scope===scope && patch.selectionRevision===server.selectionRevision &&
    patch.queueId===server.queue_id && patch.patchRevision>server.patchRevision;
}

export function reduceWorkbenchPatch(current, message, props={}) {
  if (!currentPatch(message,props)) return current;
  if (!currentPatch(current,props)) current={};
  if (message.scope && message.patchRevision<=current.patchRevision) return current;
  var next=Object.assign({},current);
  if (message.scope) {
    next.scope=message.scope;
    next.selectionRevision=message.selectionRevision;
    next.patchRevision=message.patchRevision;
    next.queueId=message.queueId;
  }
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
  if (!currentPatch(live,incomingProps)) return incomingProps;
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
