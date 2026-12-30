// Run with node --test test/canvas-session.test.mjs. No browser or worker needed.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";

// Run the actual inline Step controls with a delayed Emacs bridge.
const page=readFileSync(new URL("../gptel-runner-canvas.html",import.meta.url),"utf8");
const controls=page.slice(page.indexOf("const receipts="),page.indexOf("function actions("))+
  page.slice(page.indexOf("const drafts="),page.indexOf("function displayView("));
function dashboard(send,clipboard) {
  const elements=new Map(),buttons=new Map();
  const element=(kind,cls,...children)=>({
    kind,cls,children,value:"",maxLength:4096,focus(){},showModal(){this.open=true;},select(){this.selected=true;},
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
    byId,bridge,acting:false,currentRun:"run",document:{querySelectorAll:()=>[]},
    navigator:{clipboard},readable:String,notify(){},refresh(){},
    nameOf:node=>node.id,el:element,span:element.bind(null,"span"),div:element.bind(null,"div"),
    button(_,onclick,text){
      const item={onclick,text};
      buttons.set(text,item);
      return item;
    },report:error=>{throw error;}
  };
  const {renderSession,refreshReceipts}=runInNewContext(controls+"\n({renderSession,refreshReceipts})",scope);
  const draft=byId("draft");
  return {
    byId,draft,click:text=>buttons.get(text).onclick(),type(text){draft.value=text;draft.oninput();},
    submit:()=>byId("submit-draft").onclick(),poll:()=>refreshReceipts("run"),
    recovery(text,index=0){
      return byId("receipts").children[index]?.children.find(item=>item.text===text)?.onclick;
    },
    select(call="a",state="running",queue=[],mode="steer"){
      view={target:call+"/"+state,call,mode,queue};
      return renderSession({id:"run",revision:"live"},{id:"read",started:1,actions:["open"]},"step");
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

test("rejected worker drafts outlive receipt pruning and restore only to the same call and mode",async()=>{
  const sent=[];
  const ui=dashboard((method,args)=>{
    if(method==="runner.receipt") return {status:args.receipt==="1"?"rejected":"applied"};
    sent.push(args.text);
    return {receipt:String(sent.length),operation:args.operation};
  });
  await ui.select("a","paused",[],"feedback");
  ui.type("Fix the review");
  await ui.submit();
  assert.equal(ui.draft.value,"");
  await ui.select("b");
  for(let i=0;i<4;i++) {
    ui.type("next "+i);
    await ui.submit();
  }
  await ui.poll();
  assert.equal(ui.recovery("Copy"),undefined);
  const restore=ui.recovery("Restore",3);
  assert.throws(restore,/original step/);
  await ui.select("a");
  assert.throws(restore,/original step/);
  await ui.select("a","paused",[],"feedback");
  restore();
  assert.equal(ui.draft.value,"Fix the review");
  assert.equal(ui.recovery("Restore",3),undefined);
  assert.equal(sent.length,5);
});

test("later edits survive an acknowledgement and a rejected receipt, even with identical text",async()=>{
  let acknowledge,copied;
  const ui=dashboard(method=>method==="runner.receipt" ? {status:"rejected"} :
    new Promise(resolve=>{acknowledge=resolve;}),{writeText:text=>{copied=text;}});
  await ui.select();
  ui.type("Check this");
  const pending=ui.submit();
  ui.type("");
  ui.type("Check this");
  acknowledge({receipt:"r"});
  await pending;
  assert.equal(ui.draft.value,"Check this");
  ui.type("A newer instruction");
  await ui.poll();
  assert.throws(ui.recovery("Restore"),/already has text/);
  assert.equal(ui.draft.value,"A newer instruction");
  await ui.recovery("Copy")();
  assert.equal(copied,"Check this");
  ui.recovery("Discard copy")();
  assert.equal(ui.recovery("Copy"),undefined);
});

test("unavailable and indeterminate outcomes support manual copy without retries",async()=>{
  let reads=0,sends=0;
  const ui=dashboard(method=>{
    if(method==="runner.receipt") {
      if(++reads===1) throw Error("offline");
      return {status:"indeterminate"};
    }
    sends++;
    return {receipt:"worker"};
  });
  await ui.select();
  ui.type("Uncertain");
  await ui.submit();
  for(let i=0;i<3;i++) {
    await ui.poll();
    assert.equal(ui.recovery("Restore"),undefined);
    await ui.recovery("Copy")();
    assert.ok(ui.byId("copy-submission").open);
    assert.ok(ui.byId("submitted-text").selected);
    assert.equal(ui.byId("submitted-text").value,"Uncertain");
    assert.equal(ui.draft.value,"");
  }
  assert.equal(sends,1);
  assert.equal(reads,2);
});

test("a lost acknowledgement keeps both the submitted copy and the newer draft",async()=>{
  let fail,copied;
  const ui=dashboard(()=>new Promise((_,reject)=>{fail=reject;}),{writeText:text=>{copied=text;}});
  await ui.select();
  ui.type("Submitted");
  const pending=ui.submit();
  ui.type("Unsaved");
  fail(Error("Connection closed"));
  await pending;
  assert.equal(ui.draft.value,"Unsaved");
  assert.equal(ui.recovery("Restore"),undefined);
  await ui.recovery("Copy")();
  assert.equal(copied,"Submitted");
});

test("rejected edits can return to a live message without replacing the main draft",async()=>{
  const ui=dashboard(method=>method==="runner.receipt" ? {status:"rejected"} : {receipt:"edit"});
  const queue=[{id:"first",text:"Original",editable:true}];
  await ui.select("a","running",queue);
  ui.type("Separate draft");
  ui.click("Edit");
  ui.type("Edited");
  await ui.submit();
  assert.equal(ui.draft.value,"Separate draft");
  await ui.poll();
  await ui.select();
  assert.throws(ui.recovery("Restore"),/original step/);
  await ui.select("a","waiting-tool",queue);
  ui.recovery("Restore")();
  assert.equal(ui.draft.value,"Edited");
  ui.byId("stop-edit").onclick();
  assert.equal(ui.draft.value,"Separate draft");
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
