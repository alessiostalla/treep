import { execFileSync } from "node:child_process";
import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { EditorState } from "prosemirror-state";
import { history, undo } from "prosemirror-history";
import { booleanPropertyKey, createTreepEditor, nodeKey, orderedFeatures, treepSource, readSavedDocument } from "../src/model";
import type { Snapshot } from "../src/model";
import { TEXT_VALUE_NODE, INLINE_TEXT_VALUE_NODE, textValueError } from "../src/textValue";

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
  const reopened = readSavedDocument(editor.doc.toJSON(), editor.schema, editor.concepts);
  expect(treepSource(reopened, editor.concepts).source).toBe(output.source);
  // Editor-only text nodes await substitution; do not process declarations
  // containing them. Ordinary source without text nodes still round-trips.
  if (!output.editorOnly) expect(read(output.source).forms).toEqual(initial.forms);
  return { initial, editor, output };
}

describe("Treep reader, rich documents, and preserved editor source", () => {
  it("uses annotation labels for display while keeping concept identity and source names", () => {
    const snapshot = read('(define-language name:"demo")');
    const editor = createTreepEditor(snapshot);
    const concept = editor.concepts.get("treep:define-language")!;
    const node = editor.doc.firstChild!;
    expect(concept.name).toBe("define-language");
    expect(concept.editor?.label).toBe("Language");
    expect(editor.registry.blockKind(node.type.name)!.title).toBe("Language");
    expect(editor.registry.blockKind(node.type.name)!.label(node, { state: EditorState.create({ doc: editor.doc }), registry: editor.registry }).text).toBe("Language");
    expect(treepSource(editor.doc, editor.concepts).source).toMatch(/^\(define-language/);
    const custom = roundtrip('(define-language name:"demo" concepts:[@(editor:block-label text:"Item") (concept name:"item")]) (language name:"demo") (item)');
    expect(custom.editor.concepts.get("demo:item")?.editor?.label).toBe("Item");
    expect(custom.output.source).toContain("(demo:item");
  });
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
    expect(block.attrs[key]).toEqual({ type: "boolean", default: null, label: "Enabled" });
    expect(block.insertMenu(owner, { state: EditorState.create({ doc: editor.doc }), registry: editor.registry }).some(o => o.attrs?.role === "enabled")).toBe(false);
    let state = EditorState.create({ doc: editor.doc, plugins: [history()] });
    const pos = editor.doc.child(0).nodeSize + editor.doc.child(1).nodeSize;
    state = state.apply(state.tr.setNodeMarkup(pos, undefined, { ...owner.attrs, [key]: true }));
    expect(treepSource(state.doc, editor.concepts).source).toContain('enabled:#t');
    expect(state.doc.child(2).attrs[key]).toBe(true);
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
  it("keeps inherited features first and positions controls in declaration order with optional overrides", () => {
    const language = '(define-language name:"demo" concepts:[(concept name:"base" features:[(attribute name:"name") @(editor:checkbox) (attribute name:"enabled")]) (concept name:"child" superconcepts:[(ref path:~base)] features:[(attribute name:"value") @(editor:checkbox) (attribute name:"archived")])]) (language name:"demo") ';
    const { editor } = roundtrip(language + '(child archived:#f value:42 enabled:#t name:"hello")');
    const concept = editor.concepts.get("demo:child")!;
    expect(concept.features.map(f => f.name)).toEqual(["annotations", "name", "enabled", "value", "archived"]);
    const owner = editor.doc.child(2);
    const controls = Object.entries(editor.registry.blockKind(owner.type.name)!.attrs).filter(([, spec]) => spec.type === "boolean");
    expect(controls.map(([name]) => name)).toEqual([booleanPropertyKey("enabled"), booleanPropertyKey("archived")]);
    expect(owner.firstChild!.textContent).toBe("hello");
    expect(owner.child(1).attrs.role).toBe("value");
    const override = language.replace('(concept name:"child"', '@(editor:feature-order names:["archived" "value" "name" "enabled"]) (concept name:"child"');
    const customized = roundtrip(override + '(child enabled:#t name:"hello" value:42 archived:#f)');
    const child = customized.editor.doc.child(2);
    expect(orderedFeatures(customized.editor.concepts.get("demo:child")!).map(f => f.name)).toEqual(["archived", "value", "name", "enabled", "annotations"]);
    expect(child.firstChild!.attrs.role).toBe("value");
    expect(Object.entries(customized.editor.registry.blockKind(child.type.name)!.attrs).filter(([, spec]) => spec.type === "boolean").map(([name]) => name)).toEqual([booleanPropertyKey("archived"), booleanPropertyKey("enabled")]);
  });
  it("does not project absent max or nil as false", () => {
    const { initial, editor, output } = roundtrip('(multiplicity min:0) (constant value:#f)');
    const multiplicity = initial.forms[0];
    expect(multiplicity.kind).toBe("form");
    if (multiplicity.kind !== "form") throw new Error("Expected a form");
    expect(multiplicity.features.map(f => f.name)).toEqual(["min"]);
    expect(output.source).not.toContain("max:");
    expect(output.source).toContain("value:#f");
    expect(editor.doc.child(0).childCount).toBe(1);
  });
  it("projects multiplicity syntax into editor-only text values and preserves the exact text", () => {
    const initial = read('(multiplicity min:0 max:1) (multiplicity min:1 max:1) (multiplicity min:0) (multiplicity min:2 max:5) (multiplicity min:3)');
    const editor = createTreepEditor(initial);
    expect(Array.from({ length: editor.doc.childCount }, (_, i) => editor.doc.child(i).textContent)).toEqual(["?", "{1, 1}", "*", "{2, 5}", "{3, nil}"]);
    expect(editor.doc.firstChild!.type.name).toBe(TEXT_VALUE_NODE);
    expect(editor.doc.firstChild!.attrs.original).toEqual(initial.forms[0]);
    const edited = editor.doc.firstChild!.type.create(editor.doc.firstChild!.attrs, editor.schema.text(" { 2, 9 } "));
    const doc = editor.schema.nodes.doc.create(null, edited);
    const saved = readSavedDocument(doc.toJSON(), editor.schema, editor.concepts);
    expect(saved.firstChild!.textContent).toBe(" { 2, 9 } ");
    const output = treepSource(saved, editor.concepts);
    expect(output.editorOnly).toBe(1);
    expect(output.source).toContain('(editor:text-value');
    expect(output.source).toContain('text:" { 2, 9 } "');
    const reread = read(output.source);
    expect(reread.forms[0].kind === "form" && reread.forms[0].concept).toBe("editor:text-value");
    expect(createTreepEditor(reread).doc.firstChild!.textContent).toBe(" { 2, 9 } ");
  });
  it("uses inherited inline annotations while leaving unannotated text values as blocks", () => {
    const source = '(define-language name:"demo" concepts:[(concept name:"base" features:[@(editor:inline-value) @(editor:text-syntax name:"multiplicity") (containment name:"compact") @(editor:text-syntax name:"multiplicity") (containment name:"expanded")]) (concept name:"child" superconcepts:[(ref path:~base)])]) (language name:"demo") (child compact:(multiplicity min:0 max:1) expanded:(multiplicity min:1 max:1)) (child)';
    const editor = createTreepEditor(read(source));
    const owner = editor.doc.child(2);
    expect(owner.child(0).type.name).toBe("textBlock");
    const inline = owner.child(0).firstChild!;
    expect(inline.type.name).toBe(INLINE_TEXT_VALUE_NODE);
    expect(inline.attrs.role).toBe("compact");
    expect(owner.child(1).type.name).toBe(TEXT_VALUE_NODE);
    expect(editor.doc.child(3).textContent).toBe("");
    let position = 0;
    editor.doc.descendants((node, pos) => { if (node === inline) position = pos; });
    let state = EditorState.create({ doc: editor.doc, plugins: [history()] });
    state = state.apply(state.tr.insertText(" { 2, 8 } ", position + 1, position + inline.nodeSize - 1));
    expect(state.doc.nodeAt(position)!.textContent).toBe(" { 2, 8 } ");
    const reopened = readSavedDocument(state.doc.toJSON(), editor.schema, editor.concepts);
    expect(reopened.eq(state.doc)).toBe(true);
    expect(treepSource(reopened, editor.concepts).source).toContain('text:" { 2, 8 } "');
    expect(treepSource(reopened, editor.concepts).prose).toBe(0);
    expect(undo(state, tr => { state = state.apply(tr); })).toBe(true);
    expect(state.doc.eq(editor.doc)).toBe(true);
    const legacy = owner.type.create(owner.attrs, [
      editor.schema.nodes[TEXT_VALUE_NODE].create(inline.attrs, inline.content), owner.child(1),
    ]);
    const upgraded = readSavedDocument(editor.schema.nodes.doc.create(null, legacy).toJSON(), editor.schema, editor.concepts);
    expect(upgraded.firstChild!.child(0).firstChild!.type.name).toBe(INLINE_TEXT_VALUE_NODE);
    expect(upgraded.firstChild!.child(1).type.name).toBe(TEXT_VALUE_NODE);
    expect(() => read('(define-language name:"bad" concepts:[(concept name:"item" features:[@(editor:inline-value) (attribute name:"value")])])')).toThrow();
  });
  it("flags invalid multiplicity text without losing it or replacing it with a valid value", () => {
    const editor = createTreepEditor(read('(attribute name:"item" multiplicity:(multiplicity min:0 max:1))'));
    const owner = editor.doc.firstChild!;
    const value = owner.child(0).lastChild!;
    expect(value.type.name).toBe(INLINE_TEXT_VALUE_NODE);
    expect(value.isInline).toBe(true);
    const invalid = value.type.create(value.attrs, editor.schema.text("sometimes"));
    const changed = owner.type.create(owner.attrs, editor.schema.nodes.textBlock.create(null, [owner.child(0).firstChild!, invalid]));
    const doc = editor.schema.nodes.doc.create(null, changed);
    const restored = readSavedDocument(doc.toJSON(), editor.schema, editor.concepts);
    expect(restored.firstChild!.child(0).lastChild!.textContent).toBe("sometimes");
    expect(textValueError("multiplicity", "sometimes")).not.toBe(null);
    expect(() => treepSource(restored, editor.concepts)).toThrow("Parse error");
    const malformed = createTreepEditor(read('(multiplicity min:3 max:2)'));
    expect(malformed.doc.firstChild!.textContent).toBe("{3, 2}");
    expect(() => treepSource(malformed.doc, malformed.concepts)).toThrow("Parse error");
    const valid = treepSource(editor.doc, editor.concepts);
    expect(createTreepEditor(read(valid.source)).doc.firstChild!.child(0).lastChild!.textContent).toBe("?");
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
