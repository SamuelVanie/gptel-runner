// Run the bundled dashboard with its real loading, rendering and selection logic.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";

const html=readFileSync(new URL("../gptel-runner-canvas.html",import.meta.url),"utf8");
const script=html.match(/<script>([\s\S]*)<\/script>/)[1];
const id="background:job",node="node:inspect",first="call:1:c",second="call:2:c";

class Element {
  constructor(tag) { this.tag=tag; }
  children=[]; dataset={}; attrs={}; value="";
  classList={add(){},toggle(){}};
  setAttribute(name,value) { this.attrs[name]=value; }
  append(...children) { this.children.push(...children); }
  replaceChildren(...children) { this.children=children; }
  add(option) { this.append(option); if(option.selected) this.value=option.value; }
  get firstElementChild() { return this.children[0]; }
  get lastElementChild() { return this.children.at(-1); }
  getBoundingClientRect() { return {left:0,top:0,right:10,bottom:10,width:10,height:10}; }
  scrollTo() {}
  querySelector() { return this.find(e=>e.attrs["aria-pressed"]==="true"); }
  find(test) {
    if(test(this)) return this;
    for(const child of this.children) {
      const match=child?.find?.(test);
      if(match) return match;
    }
  }
}

function dashboard() {
  const elements=new Map(), actions={},calls=[],patches=[];
  const get=id=>{
    if(!elements.has(id)) elements.set(id,new Element(id));
    return elements.get(id);
  };
  get("pan").append(get("track"));
  get("notice").append(new Element("span"),new Element("button"));
  const run={
    id,workflow:"review",source:"background",revision:"r",state:"running",attention:2,
    root:{id:node,kind:"agent",label:"inspect",state:"waiting-tool",iteration:2,
      actions:["open"],attention:2},
    executions:[
      {node,id:first,epoch:1,iteration:1,state:"succeeded",attention:0,actions:["open"]},
      {node,id:second,epoch:2,iteration:2,state:"waiting-tool",attention:2,actions:["open"]}
    ],
    artifacts:[{id:"old",name:"Report",producer:first},{id:"new",name:"Report",producer:second}]
  };
  let release;
  const startup=new Promise(resolve=>{release=resolve;});
  const bridge={
    state:{value:{focus:{view:"runs",runId:id,nodeId:first,panel:"step"}},
      watch(fn){fn(this.value);},patch(view){patches.push(view);}},
    action(name,_,callback){ actions[name]=callback; },
    async call(method,args) {
      calls.push({method,...args});
      if(method==="runner.snapshot") {
        assert.ok(actions["view.selectNode"],"registered before reading initial selection");
        await startup;
        return {runs:[run],jobs:[]};
      }
      if(method==="runner.detail") return run;
      if(method==="runner.inspect") return {result:args.node};
      if(method==="runner.session") return {call:args.node,target:"target",queue:[]};
      if(method==="runner.readArtifact") return {text:args.artifact};
      throw Error("Unexpected "+method);
    }
  };
  runInNewContext(script,{
    window:{gptel:bridge},matchMedia:()=>({matches:true,addEventListener(){}}),
    document:{activeElement:new Element("body"),getElementById:get,querySelectorAll:()=>[],
      createElement:tag=>new Element(tag),createElementNS:(_,tag)=>new Element(tag),addEventListener(){}},
    ResizeObserver:class {observe(){}},setInterval(){},
    Option:class { constructor(text,value,_,selected){ Object.assign(this,{text,value,selected}); } }
  });
  return {get,run,actions,calls,patches,release,inspect:actions["view.inspect"]};
}

test("a native jump waits for its own graph, pins the worker epoch and never broadcasts",async()=>{
  const ui=dashboard();
  const reading=ui.inspect();
  assert.equal(ui.calls.length,1);
  ui.release();
  const view=await reading;
  assert.equal(ui.get("connection").textContent,"Live");
  assert.equal(ui.get("pan").hidden,false);
  assert.equal(view.node,first);
  assert.equal(view.call,first);
  assert.equal(view.iteration,1);
  assert.equal(ui.get("pan").querySelector().dataset.node,node);
  assert.equal(ui.get("node-info").find(e=>e.tag==="select").value,first);
  assert.ok(ui.get("summary").find(e=>e.children.includes("2 decisions pending →")));
  for(const method of ["runner.inspect","runner.session"])
    assert.equal(ui.calls.find(c=>c.method===method).node,first);
  await ui.actions["view.refresh"]();
  assert.equal((await ui.inspect()).call,first);
  assert.deepEqual(ui.patches,[]);
  ui.run.executions.shift();
  await ui.actions["view.refresh"]();
  assert.equal((await ui.inspect()).call,null);
  assert.equal(ui.get("empty").hidden,false);
  assert.equal(ui.get("run").hidden,true);
});

test("publication history links to its own call and ordinary selection follows the latest",async()=>{
  const ui=dashboard();
  ui.release();
  await ui.inspect();
  const panel=ui.actions["view.selectPanel"];
  assert.equal((await panel({id,panel:"artifacts"})).artifact,"new");
  await panel({id,panel:"artifacts",artifact:"old"});
  const back=ui.get("node-info").find(e=>e.children.includes("Show producing step · inspect"));
  await back.onclick();
  assert.equal((await ui.inspect()).node,first);
  const picker=ui.get("node-info").find(e=>e.tag==="select");
  picker.value=node;
  await picker.onchange();
  assert.equal((await ui.inspect()).call,second);
  assert.equal(ui.calls.findLast(c=>c.method==="runner.inspect").node,second);
  assert.equal(ui.patches.length,2,"only the two agent requests patch shared state");
  await assert.rejects(ui.actions["view.selectNode"]({id,node:"call:3:c"}),/Unknown step/);
});

test("a skipped repeat still offers its previous result without attributing it to this round",async()=>{
  const ui=dashboard();
  ui.run.executions.pop();
  Object.assign(ui.run.root,{state:"skipped",actions:[],attention:0});
  ui.release();
  await ui.inspect();
  await ui.actions["view.selectNode"]({id,node});
  assert.equal((await ui.inspect()).call,null);
  const picker=ui.get("node-info").find(e=>e.tag==="select");
  assert.equal(picker.value,node);
  assert.equal(picker.children[1].value,first);
  picker.value=first;
  await picker.onchange();
  assert.equal((await ui.inspect()).call,first);
});
