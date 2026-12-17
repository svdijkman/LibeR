// Shiny/custom-event adapter owns subscription lifetime; the reducer is UI-independent.
import { React } from "../host.js";
import { reduceWorkbenchPatch } from "../state/workbench-patch.js";

export function useWorkbenchPatch(props) {
  var inputId=props.inputId,server=props.server||{},scope=props.task&&props.task.scope;
  var patchState = React.useState({});
  React.useEffect(function(){
    function applyPatch(event) {
      var message=event&&event.detail||{};
      if(message.inputId&&message.inputId!==inputId)return;
      patchState[1](function(current){return reduceWorkbenchPatch(current,message,props);});
    }
    window.addEventListener("liber-workbench-patch",applyPatch);
    if(window.Shiny&&window.Shiny.addCustomMessageHandler){
      window.Shiny.addCustomMessageHandler("liber-workbench-patch",function(message){
        window.setTimeout(function(){
          window.dispatchEvent(new CustomEvent("liber-workbench-patch",{detail:message||{}}));
        },0);
      });
    }
    return function(){window.removeEventListener("liber-workbench-patch",applyPatch);};
  },[inputId,scope,server.selectionRevision,server.patchRevision,server.queue_id]);
  return patchState[0];
}
