// Exercise the complete trusted renderer without starting Emacs or a server.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";

const page = readFileSync(new URL("../gptel-runner-artifact.html", import.meta.url), "utf8");
const program = page.match(/<script>([\s\S]*?)<\/script>/)[1];
function render(type, body, producer) {
  const calls = [], data = Buffer.from(body).toString("base64");
  const elements = new Map(), get = name => {
    if (!elements.has(name)) elements.set(name, {style: {}, hidden: true});
    return elements.get(name);
  };
  runInNewContext(program.replace("/*PUBLICATION*/ null", JSON.stringify({type, data, producer})), {
    atob, TextDecoder, document: {getElementById: get, querySelector: get},
    gptel: {call: async (...args) => calls.push(args)}
  });
  return {calls, get};
}

test("untrusted markup goes only into the sandboxed document", async () => {
  const payload = "Résumé</script><script>gptel.call('runner.snapshot')</script>";
  const {calls, get} = render("text/html", payload, true);
  assert.match(page, /<iframe hidden sandbox="" referrerpolicy="no-referrer"/);
  assert.equal(get("iframe").srcdoc, payload);
  assert.equal(get("iframe").hidden, false);
  assert.equal(get("img").src, undefined);
  assert.deepEqual(calls, []);
  await get("step").onclick({isTrusted: false});
  assert.deepEqual(calls, []);
  await get("step").onclick({isTrusted: true});
  assert.deepEqual(calls, [["artifact.visit"]]);
  assert.equal(get("output").textContent, "Selected in Emacs");
});

test("image bytes stay in a data URL and zoom never invokes Runner", () => {
  const bytes = Buffer.from([137,80,78,71,0,255]);
  const {calls, get} = render("image/png", bytes, false);
  assert.equal(get("img").src, "data:image/png;base64," + bytes.toString("base64"));
  assert.equal(get("step").onclick, undefined);
  assert.equal(get("iframe").srcdoc, undefined);
  get("zoom").value = 250;
  get("zoom").oninput();
  assert.equal(get("view").style.transform, "scale(2.5)");
  get("reset").onclick();
  assert.equal(get("view").style.transform, "scale(1)");
  assert.deepEqual(calls, []);
});
