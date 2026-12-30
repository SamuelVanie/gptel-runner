// Run with node --test test/canvas-session.test.mjs. No browser or worker needed.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";

// Run the actual inline Step controls with a delayed Emacs bridge.
const page=readFileSync(new URL("../gptel-runner-canvas.html",import.meta.url),"utf8");
const controls=page.slice(page.indexOf("const drafts="),page.indexOf("function displayView("));
function dashboard(send) {
  const elements=new Map(),buttons=new Map();
  const element=(kind,cls,...children)=>({
    kind,cls,children,value:"",maxLength:4096,focus(){},
    replaceChildren(...items){this.children=items;},
    append(item){this.children.push(item);},prepend(item){this.children.unshift(item);}
  });
  const byId=id=>{
    if(!elements.has(id)) elements.set(id,element(id));
    return elements.get(id);
  };
  let view;
  const bridge={async call(method,args){
    if(method==="runner.session") return view;
    return send(method,args);
  }};
  const scope={
    byId,bridge,acting:false,updateCommands(){},trackReceipt(){},refresh(){},
    nameOf:node=>node.id,el:element,span:element.bind(null,"span"),div:element.bind(null,"div"),
    button(_,onclick,text){
      const item={onclick,text};
      buttons.set(text,item);
      return item;
    },report:error=>{throw error;}
  };
  const show=runInNewContext(controls+"\nrenderSession",scope);
  const draft=byId("draft");
  return {
    byId,draft,click:text=>buttons.get(text).onclick(),type(text){draft.value=text;draft.oninput();},
    select(call="a",state="running",queue=[]){
      view={target:call+"/"+state,call,mode:"steer",queue};
      return show({id:"run",revision:"live"},{id:"read",started:1,actions:["open"]},"step");
    }
  };
}

test("drafts follow the call across tool waits, never another iteration",async()=>{
  const ui=dashboard();
  await ui.select();
  ui.type("Review the tests");
  await ui.select("a","waiting-tool");
  assert.equal(ui.draft.value,"Review the tests");
  await ui.select("b");
  assert.equal(ui.draft.value,"");
  await ui.select("a");
  assert.equal(ui.draft.value,"Review the tests");
});

test("approval of a submitted instruction leaves later typing intact",async()=>{
  let acknowledge,submitted;
  const ui=dashboard((method,args)=>{
    assert.equal(method,"runner.message");
    submitted=args;
    return new Promise(resolve=>{acknowledge=resolve;});
  });
  await ui.select();
  ui.type("Check the fixture");
  const pending=ui.byId("submit-draft").onclick();
  ui.type("A separate follow-up");
  acknowledge({message:"Queued"});
  await pending;
  assert.equal(submitted.text,"Check the fixture");
  assert.equal(submitted.target,"a/running");
  assert.equal(ui.draft.value,"A separate follow-up");
  assert.equal(ui.byId("submit-draft").disabled,false);
});

test("an expired edit cannot be resubmitted or combined with a separate draft",async()=>{
  const ui=dashboard();
  await ui.select("a","running",[{id:"first",text:"Original",editable:true}]);
  ui.type("Separate draft");
  ui.click("Edit");
  assert.equal(ui.draft.value,"Original");
  ui.type("Late edit");
  await ui.select();
  assert.equal(ui.byId("submit-draft").disabled,true);
  assert.equal(ui.draft.value,"Late edit");
  ui.byId("stop-edit").onclick();
  assert.equal(ui.draft.value,"Separate draft");
});

test("Git comments use the current destination or deleted source at every hunk",async()=>{
  const diff=[
    "diff --git a/new file b/new file",
    "--- /dev/null","+++ b/new file\t","@@ -0,0 +1 @@","+first",
    "diff --git a/old b/changed",
    "--- a/old","+++ b/changed","@@ -1 +1 @@ heading","--- content","+++ content",
    "@@ -20,2 +20,2 @@",
    "diff --git a/deleted b/deleted",
    '--- "a/caf\\303\\251 \\"x\\""','+++ /dev/null',"@@ -1 +0,0 @@","-gone",
    "diff --git a/quoted b/quoted",
    '--- "a/a\\tb"','+++ "b/a\\tb"',"@@ -1 +1 @@"
  ].join("\n");
  const ui=dashboard(method=>{
    assert.equal(method,"runner.changes");
    return {workspace:"/project",diff};
  });
  await ui.select();
  ui.type("Review");
  await ui.byId("review-diff").onclick();
  const [header,,,preview]=ui.byId("changes").children;
  assert.equal(header.children[0].children[0],"Current workspace");
  for(const row of preview.children.filter(line=>line.cls==="hunk")) {
    assert.equal(row.children[0].text,"Comment");
    row.children[0].onclick();
  }
  assert.equal(ui.draft.value,[
    "Review","new file @@ -0,0 +1 @@ ","changed @@ -1 +1 @@ ","changed @@ -20,2 +20,2 @@ ",
    'café "x" @@ -1 +0,0 @@ ','"a\\tb" @@ -1 +1 @@ '
  ].join("\n"));
});
