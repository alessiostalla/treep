import { execFileSync } from "node:child_process";
import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { EditorState } from "prosemirror-state";
import { history, undo } from "prosemirror-history";
import { booleanPropertyKey, createTreepEditor, nodeKey, treepSource, readSavedDocument } from "../src/model";
import type { Snapshot } from "../src/model";

const bridge = fileURLToPath(new URL("../bridge.lisp", import.meta.url));
function read(source?: string): Snapshot {
  return JSON.parse(execFileSync("sbcl", ["--noinform", "--script", bridge, ...(source === undefined ? ["--core"] : [])], {
    input: source ?? "", encoding: "utf8", env: { ...process.env, LC_ALL: "en_US.UTF-8" }, timeout: 120000,
  }));
}
function roundtrip(source?: string) {
  const initial = read(source);
  const editor = createTreepEditor(initial);
  const output = treepSource(editor.doc, editor.concepts);
  const reread = read(output.source);
  expect(reread.forms).toEqual(initial.forms);
  return { initial, editor, output };
}

describe("Treep native reader → rich document → source → native reader", () => {
  it("reflects the running core, including bootstrapped features, and reads its projection", () => {
    const { initial } = roundtrip();
    expect(initial.concepts.find(c => c.key === "treep:concept")?.features.map(f => f.name)).toContain("superconcepts");
    expect(initial.concepts.find(c => c.key === "treep:set-feature")?.features.map(f => f.name)).toContain("value");
  });
  it("round-trips the complete tree construction example without executing it", () => {
    roundtrip(readFileSync(new URL("../../examples/build-tree.treep", import.meta.url), "utf8"));
  });
  it("preserves strings, escaped quotes, backslashes, empty strings, numbers, paths, booleans and mixed lists", () => {
    roundtrip('(constant value:"a\\\\b\\\"c") (constant value:"") (constant value:42) (constant value:3/4) (constant value:#t) (constant value:#f) (ref path:~unresolved:target)');
  });
  it("preserves annotations and dynamically declared concepts including inherited features", () => {
    roundtrip('(define-language name:"demo" concepts:[(concept name:"base" features:[(attribute name:"title")]) (concept name:"child" superconcepts:[(ref path:~base)])]) (language name:"demo") @(treep:documentation text:"note") (child title:"hello")');
  });
  it("preserves mixed multiple values in declared languages", () => {
    roundtrip('(define-language name:"demo" concepts:[(concept name:"bag" features:[(attribute name:"values" multiplicity:(multiplicity))])]) (language name:"demo") (bag values:[1 "two" ~path #f (constant value:#t)])');
  });
  it("uses annotated owner attributes, preserves absence and false, and supports undo and legacy documents", () => {
    const language = '(define-language name:"demo" concepts:[(concept name:"settings" features:[@(editor:checkbox label:"Enabled") (attribute name:"enabled") (attribute name:"other")])]) (language name:"demo") ';
    const { editor } = roundtrip(language + '(settings enabled:#f other:#f) (settings enabled:#t) (settings)');
    const owner = editor.doc.child(2);
    const key = booleanPropertyKey("enabled");
    expect(owner.attrs[key]).toBe(false);
    expect(editor.doc.child(3).attrs[key]).toBe(true);
    expect(editor.doc.child(4).attrs[key]).toBe(null);
    expect(owner.childCount).toBe(1); // Only the unannotated "other" value is nested.
    expect(owner.firstChild!.attrs.role).toBe("other");
    expect(owner.firstChild!.type.name).toBe("treep_literal");
    const block = editor.registry.blockKind(owner.type.name)!;
    expect(block.booleanProperties).toEqual([{ attribute: key, label: "Enabled" }]);
    expect(block.insertMenu(owner, { state: EditorState.create({ doc: editor.doc }), registry: editor.registry }).some(o => o.attrs?.role === "enabled")).toBe(false);
    let state = EditorState.create({ doc: editor.doc, plugins: [history()] });
    const pos = editor.doc.child(0).nodeSize + editor.doc.child(1).nodeSize;
    state = state.apply(state.tr.setNodeMarkup(pos, undefined, { ...owner.attrs, [key]: true }));
    expect(read(treepSource(state.doc, editor.concepts).source).forms[2]).toEqual(read(language + '(settings enabled:#t other:#f)').forms[2]);
    expect(editor.schema.nodeFromJSON(state.doc.toJSON()).eq(state.doc)).toBe(true);
    expect(undo(state, tr => { state = state.apply(tr); })).toBe(true);
    expect(state.doc.eq(editor.doc)).toBe(true);
    expect(editor.schema.nodes.treep_boolean).toBeUndefined();
    const legacyOwner = { type: owner.type.name, content: [{ type: "treep_boolean", attrs: { role: "enabled", value: false } }] };
    const upgraded = readSavedDocument(legacyOwner, editor.schema, editor.concepts);
    expect(upgraded.attrs[key]).toBe(false);
    expect(upgraded.firstChild!.type.name).toBe("textBlock");
  });
  it("inherits editor annotations and rejects invalid checkbox declarations and values", () => {
    const source = '(define-language name:"demo" concepts:[(concept name:"base" features:[@(editor:checkbox) (attribute name:"enabled")]) (concept name:"derived" superconcepts:[(ref path:~base)])]) (language name:"demo") (derived enabled:#t)';
    const { editor } = roundtrip(source);
    expect(editor.doc.child(2).attrs[booleanPropertyKey("enabled")]).toBe(true);
    const bad = read(source.replace('(derived enabled:#t)', '(derived enabled:"yes")'));
    expect(() => createTreepEditor(bad)).toThrow("requires #t or #f");
    expect(() => read('(define-language name:"bad" concepts:[(concept name:"item" features:[@(editor:checkbox) (containment name:"child")])])')).toThrow();
  });
  it("keeps prose in saved documents and leaves it out of source", () => {
    const { editor } = roundtrip('(binding name:"greeting" value:"hello")');
    const prose = editor.schema.nodes.textBlock.create(null, editor.schema.text("My explanation"));
    const doc = editor.schema.nodes.doc.create(null, [editor.doc.firstChild!, prose]);
    expect(treepSource(doc, editor.concepts).prose).toBe(1);
    expect(treepSource(doc, editor.concepts).source).not.toContain("My explanation");
    expect(editor.schema.nodeFromJSON(doc.toJSON()).eq(doc)).toBe(true);
  });
  it("extracts marked text as an attribute and rejects duplicate or unassigned fields", () => {
    const { editor } = roundtrip('(binding name:"before" value:"hello")');
    const mark = editor.registry.markKinds().find(m => m.title === "name" && m.appliesTo(nodeKey("treep:binding")))!;
    const paragraph = editor.schema.nodes.textBlock.create(null, editor.schema.text("after", [editor.schema.marks[mark.name].create()]));
    const binding = editor.doc.firstChild!;
    const marked = binding.type.create(binding.attrs, [binding.child(1), paragraph]);
    const doc = editor.schema.nodes.doc.create(null, marked);
    expect(treepSource(doc, editor.concepts).source).toContain('name:"after"');
    const duplicate = binding.type.create(null, [binding.child(1), binding.child(1)]);
    expect(() => treepSource(editor.schema.nodes.doc.create(null, duplicate), editor.concepts)).toThrow("Duplicate feature");
    const unassigned = editor.schema.nodes.treep_literal.create(null, editor.schema.text("text"));
    expect(() => treepSource(editor.schema.nodes.doc.create(null, binding.type.create(null, unassigned)), editor.concepts)).toThrow("Assign");
  });
});
