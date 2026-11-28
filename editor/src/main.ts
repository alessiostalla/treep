import "prosemirror-view/style/prosemirror.css";
import "@rich-code/core/chrome.css";
import "./style.css";
import { activeBlock, applyMark, blockNodeViews, deleteActiveBlock, richCodeSetup, TEXT_BLOCK } from "@rich-code/core";
import { EditorState, Selection } from "prosemirror-state";
import type { Command } from "prosemirror-state";
import { EditorView } from "prosemirror-view";
import { createTreepEditor, nodeKey, treepSource, readSavedDocument } from "./model";
import type { Snapshot } from "./model";

document.getElementById("app")!.innerHTML = `
  <header><div><span class="eyebrow">Treep / Rich Code Editor</span><h1>Code, as a document.</h1></div>
    <nav><button id="core">Core language</button><button id="example">Tree example</button>
    <label class="button">Open file<input id="open" type="file" accept=".treep,.json" hidden></label>
    <button id="save">Save document</button><button id="download">Export .treep</button></nav></header>
  <main><aside><h2>Editing</h2><p id="active">Choose a block</p>
    <label>Feature<select id="role"></select></label>
    <label id="literal-label"><input id="string-value" type="checkbox"> String value</label>
    <div id="marks"></div>
    <h2>Add code</h2><label>Block type<select id="kind"></select></label>
    <label>Insert location<select id="insert-location"><option value="child">Inside active container</option><option value="root">At document end</option></select></label>
    <label>Assign to feature<select id="new-role"></select></label>
    <button id="add">Insert child or root</button><button id="prose">Add prose</button>
    <button id="delete">Delete active block</button>
    <p class="hint">Type inside value blocks. Select prose and mark it as a property, or add nested code.
      Unmarked prose stays in the rich document.</p>
    <p class="hint">Ctrl+Enter: insert menu<br>Ctrl+.: all blocks<br>Mod+Z: undo</p>
  </aside><section class="paper"><div class="paper-heading"><h2 id="title">Treep document</h2><span id="state">Loading…</span></div>
    <div id="editor"></div></section>
  <section class="source-panel"><h2>Treep source</h2><p class="hint">Preview updates as you edit. Paste source here and choose Read source to load it.</p>
    <textarea id="source" aria-label="Treep source" spellcheck="false"></textarea>
    <div class="source-actions"><button id="read">Read source</button><button id="validate">Validate with Treep</button></div>
    <p id="message" role="status"></p></section></main>`;

const $ = <T extends HTMLElement = HTMLElement>(id: string) => document.getElementById(id) as T;
const source = $<HTMLTextAreaElement>("source");
const role = $<HTMLSelectElement>("role"), newRole = $<HTMLSelectElement>("new-role");
const kind = $<HTMLSelectElement>("kind");
let editor: ReturnType<typeof createTreepEditor>;
let view: EditorView | undefined;
let snapshot: Snapshot;
let validSource: string | null = null;
let busy = false;

function message(text: string, error = false) {
  $("message").textContent = text; $("message").classList.toggle("error", error);
}
function run(command: Command) {
  if (view) { command(view.state, view.dispatch, view); view.focus(); }
}
function option(value: string, text: string) { const item = document.createElement("option"); item.value = value; item.textContent = text; return item; }
function conceptFor(node: import("prosemirror-model").Node) {
  return [...editor.concepts.values()].find(c => nodeKey(c.key) === node.type.name);
}
function parentContainer() {
  if (!view) return null;
  const location = activeBlock(view.state, editor.registry);
  if (location && (conceptFor(location.node) || location.kind.name === "treep_list")) return location;
  const $from = location ? view.state.doc.resolve(location.pos) : view.state.selection.$from;
  for (let depth = $from.depth; depth > 0; depth--) {
    const node = $from.node(depth);
    if (conceptFor(node) || node.type.name === "treep_list") return { node, pos: $from.before(depth) };
  }
  return null;
}
function refresh() {
  if (!view) return;
  const location = activeBlock(view.state, editor.registry);
  $("active").textContent = location ? location.kind.label(location.node, { state: view.state, registry: editor.registry }).text : "Document root";
  const container = $<HTMLSelectElement>("insert-location").value === "root" ? null : parentContainer();
  const parentConcept = container && conceptFor(container.node);
  const oldNewRole = newRole.value;
  newRole.replaceChildren(option("", container?.node.type.name === "treep_list" ? "List item" : "Unassigned"));
  for (const feature of parentConcept?.features.filter(f => !f.editor) ?? []) newRole.appendChild(option(feature.name, `${feature.name} · ${feature.kind}`));
  if ([...newRole.options].some(o => o.value === oldNewRole)) newRole.value = oldNewRole;
  role.replaceChildren(option("", "Unassigned / root"));
  if (location) {
    const $pos = view.state.doc.resolve(location.pos);
    const owner = conceptFor($pos.parent);
    for (const feature of owner?.features.filter(f => !f.editor) ?? []) role.appendChild(option(feature.name, feature.name));
    role.value = location.node.attrs.role ?? "";
  }
  role.disabled = !location;
  const literal = location?.kind.name === "treep_literal";
  $("literal-label").hidden = !literal;
  $<HTMLInputElement>("string-value").checked = literal && location.node.attrs.stringValue;
  $("marks").replaceChildren();
  if (location) {
    // The active prose paragraph belongs to its nearest containing code block.
    for (const mark of editor.registry.markKinds().filter(m => m.appliesTo(location.kind.name))) {
      const button = document.createElement("button"); button.textContent = `Mark as ${mark.title}`;
      button.onmousedown = event => event.preventDefault(); button.onclick = () => run(applyMark(mark.name));
      $("marks").appendChild(button);
    }
  }
  try {
    const result = treepSource(view.state.doc, editor.concepts);
    validSource = result.source;
    if (document.activeElement !== source) source.value = result.source;
    $("state").textContent = result.prose ? "Includes document prose" : "Source ready";
    message(result.prose ? "Prose is retained in Save document; source export includes semantic values only." : "Read and validate use Treep’s reader without evaluating code.");
  } catch (error) {
    validSource = null; $("state").textContent = "Needs a feature assignment"; message(String(error), true);
  }
  $<HTMLButtonElement>("download").disabled = validSource === null;
  $<HTMLButtonElement>("validate").disabled = validSource === null;
}
function load(data: Snapshot, title: string, docJSON?: unknown) {
  const next = createTreepEditor(data);
  const doc = docJSON ? readSavedDocument(docJSON, next.schema, next.concepts) : next.doc;
  doc.check();
  view?.destroy(); $("editor").replaceChildren();
  editor = next; snapshot = data;
  view = new EditorView($("editor"), {
    state: EditorState.create({ doc, plugins: richCodeSetup(editor.registry) }),
    nodeViews: blockNodeViews(editor.registry),
    dispatchTransaction(transaction) { view!.updateState(view!.state.apply(transaction)); refresh(); },
  });
  kind.replaceChildren(option("treep_literal", "Literal / string"), option("treep_list", "List"));
  for (const concept of editor.concepts.values()) kind.appendChild(option(nodeKey(concept.key), concept.key));
  $("title").textContent = title; refresh();
}
async function request(path: string, text?: string): Promise<Snapshot> {
  const response = await fetch(`/api/${path}`, text === undefined ? undefined : { method: "POST", body: text, headers: { "Content-Type": "text/plain; charset=utf-8" } });
  const data = await response.json();
  if (!response.ok || data.error) throw new Error(data.error ?? response.statusText);
  return data;
}
async function task(action: () => Promise<void>) {
  if (busy) return;
  busy = true; $("state").textContent = "Reading…";
  try { await action(); } catch (error) { message(String(error), true); $("state").textContent = "Read failed; document retained"; }
  finally { busy = false; }
}
function download(name: string, text: string, type: string) {
  const url = URL.createObjectURL(new Blob([text], { type }));
  const link = document.createElement("a"); link.href = url; link.download = name; link.click(); URL.revokeObjectURL(url);
}
$("core").onclick = () => void task(async () => load(await request("core"), "Treep core language"));
$("example").onclick = () => void task(async () => load(await request("example"), "Build a tree"));
$("read").onclick = () => void task(async () => load(await request("read", source.value), "Treep document"));
$("validate").onclick = () => void task(async () => {
  await request("read", validSource!); $("state").textContent = "Validated"; message("Treep read the exported source successfully. Code was not executed.");
});
$("download").onclick = () => { if (validSource !== null) download("document.treep", validSource, "text/plain"); };
$("save").onclick = () => {
  if (view) download("document.treep.json", JSON.stringify({ format: "treep-rich-document-1", snapshot: { ...snapshot, forms: [] }, doc: view.state.doc.toJSON() }, null, 2), "application/json");
};
$("open").onchange = () => void task(async () => {
  const file = $<HTMLInputElement>("open").files?.[0]; if (!file) return;
  const text = await file.text();
  if (file.name.endsWith(".json")) {
    const data = JSON.parse(text);
    if (data.format !== "treep-rich-document-1") throw new Error("Unsupported rich document format");
    load(data.snapshot, file.name, data.doc);
  } else load(await request("read", text), file.name);
  $<HTMLInputElement>("open").value = "";
});
role.onchange = () => {
  if (!view) return;
  const location = activeBlock(view.state, editor.registry); if (!location) return;
  view.dispatch(view.state.tr.setNodeMarkup(location.pos, undefined, { ...location.node.attrs, role: role.value || null })); view.focus();
};
$("string-value").onchange = () => {
  const location = view && activeBlock(view.state, editor.registry); if (!location) return;
  view!.dispatch(view!.state.tr.setNodeMarkup(location.pos, undefined, { ...location.node.attrs, stringValue: $<HTMLInputElement>("string-value").checked })); view!.focus();
};
$("insert-location").onchange = refresh;
function insert(prose = false) {
  if (!view) return;
  const container = $<HTMLSelectElement>("insert-location").value === "root" ? null : parentContainer();
  const type = editor.schema.nodes[prose ? TEXT_BLOCK : kind.value];
  const attrs = { role: container ? newRole.value || null : null };
  const blockKind = editor.registry.blockKind(type.name);
  const node = type.createAndFill(attrs, blockKind?.defaultContent(editor.schema)); if (!node) return;
  const pos = container ? container.pos + container.node.nodeSize - 1 : view.state.doc.content.size;
  const tr = view.state.tr.insert(pos, node);
  tr.setSelection(Selection.near(tr.doc.resolve(pos + 1))).scrollIntoView(); view.dispatch(tr); view.focus();
}
$("add").onclick = () => insert(); $("prose").onclick = () => insert(true);
$("delete").onclick = () => run(deleteActiveBlock);
void task(async () => load(await request("core"), "Treep core language"));
