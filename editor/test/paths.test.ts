import { describe, expect, it } from "vitest";
import { EditorState, TextSelection } from "prosemirror-state";
import { undo } from "prosemirror-history";
import type { EditorView } from "prosemirror-view";
import { openReference, parseErrorDecorations, richCodeSetup } from "@rich-code/core";
import { createTreepEditor, readSavedDocument, treepSource } from "../src/model";
import type { Snapshot, Value } from "../src/model";
import { PATH_NODE, PATH_MARK, parsePath, pathLinksPlugin, pathTargets } from "../src/paths";

const literal = (source: string): Value => ({ kind: "literal", source });
const form = (concept: string, fields: Record<string, Value>): Value => ({ kind: "form", concept,
  features: Object.entries(fields).map(([name, value]) => ({ name, value })) });
function fixture(forms?: Value[]) {
  const snapshot: Snapshot = { format: "treep-rich-code-1", concepts: [
    { key: "treep:binding", name: "binding", features: [
      { name: "name", kind: "attribute", multiple: false, min: 1, max: 1 },
    ] },
    { key: "treep:ref", name: "ref", features: [
      { name: "path", kind: "attribute", multiple: false, min: 1, max: 1 },
    ] },
  ], forms: forms ?? [form("treep:binding", { name: literal('"target"') }), form("treep:ref", { path: literal("~target") })] };
  const editor = createTreepEditor(snapshot);
  let pos = 0;
  editor.doc.descendants((node, at) => { if (node.type.name === PATH_NODE) pos = at; });
  const state = EditorState.create({ doc: editor.doc, selection: TextSelection.create(editor.doc, pos + 1),
    plugins: [...richCodeSetup(editor.registry), pathLinksPlugin(editor.concepts)] });
  return { ...editor, state, pos };
}

describe("editable Treep path links", () => {
  it("projects all path literals, preserving strings, mixed lists, and source prefixes", () => {
    const f = fixture([literal("~node:label"), literal('"~a string"'), { kind: "list", items: [literal("~unknown"), literal("3")] }]);
    expect(f.doc.firstChild!.type.name).toBe(PATH_NODE);
    expect(f.doc.firstChild!.textContent).toBe("node:label");
    expect(f.doc.firstChild!.firstChild!.marks[0].type.name).toBe(PATH_MARK);
    expect(f.doc.child(1).textContent).toBe("~a string");
    expect(treepSource(f.doc, f.concepts).source).toBe('~node:label\n\n"~a string"\n\n[~unknown 3]\n');
    expect(readSavedDocument(f.doc.toJSON(), f.schema, f.concepts).eq(f.doc)).toBe(true);
  });
  it("follows a local target through the framework, while unresolved paths stay editable", () => {
    const f = fixture(); let state = f.state, focused = false;
    const view = { get state() { return state; }, dispatch(tr: Parameters<typeof state.apply>[0]) { state = state.apply(tr); },
      focus() { focused = true; } } as unknown as EditorView;
    expect(openReference(view, f.pos + 1)).toBe(true);
    expect(state.selection.from).toBe(0);
    expect(focused).toBe(true);
    const unresolved = fixture([literal("~missing")]);
    expect(unresolved.doc.firstChild!.firstChild!.marks[0].attrs.targetId).toBeNull();
  });
  it("retains link semantics through edits, full deletion, retyping, and undo", () => {
    const f = fixture(); let state = f.state;
    const apply = (tr: Parameters<typeof state.apply>[0]) => { state = state.applyTransaction(tr).state; };
    apply(state.tr.insertText("missing", f.pos + 1, f.pos + 1 + "target".length));
    expect(treepSource(state.doc, f.concepts).source).toContain("path:~missing");
    expect(state.doc.nodeAt(f.pos)!.firstChild!.marks[0].attrs.targetId).toBeNull();
    expect(undo(state, apply)).toBe(true);
    expect(state.doc.eq(f.doc)).toBe(true);
    apply(state.tr.delete(f.pos + 1, f.pos + 7));
    expect(parseErrorDecorations(state.doc, f.registry).find()).toHaveLength(1);
    apply(state.tr.insertText("target", f.pos + 1));
    expect(state.doc.nodeAt(f.pos)!.firstChild!.marks[0].attrs.targetId).toBe("treep-node:0");
    expect(parseErrorDecorations(state.doc, f.registry).find()).toHaveLength(0);
  });
  it("migrates saved raw path literals without changing strings", () => {
    const f = fixture();
    const doc = { type: "doc", content: [
      { type: "treep_literal", attrs: { stringValue: false, role: "path" }, content: [{ type: "text", text: "~node:label" }] },
      { type: "treep_literal", attrs: { stringValue: true }, content: [{ type: "text", text: "~string" }] },
    ] };
    const upgraded = readSavedDocument(doc, f.schema, f.concepts);
    expect(upgraded.firstChild!.type.name).toBe(PATH_NODE);
    expect(upgraded.firstChild!.attrs.role).toBe("path");
    expect(upgraded.firstChild!.textContent).toBe("node:label");
    expect(upgraded.child(1).type.name).toBe("treep_literal");
    expect(treepSource(upgraded, f.concepts).source).toBe('~node:label\n\n"~string"\n');
  });
  it("keeps invalid path text in saved documents and reports a parse error", () => {
    const f = fixture([literal("~valid")]);
    const doc = f.doc.type.create(null, f.schema.nodes[PATH_NODE].create(null, f.schema.text("bad::path")));
    const restored = readSavedDocument(doc.toJSON(), f.schema, f.concepts);
    expect(restored.textContent).toBe("bad::path");
    expect(parseErrorDecorations(restored, f.registry).find()).toHaveLength(1);
    expect(() => treepSource(restored, f.concepts)).toThrow("Parse error");
    for (const text of ["a", "node:label", "treep:concept:name", "éclair:名称", "a-b:c2", "_:+:*"]) expect(parsePath(text).ok).toBe(true);
    for (const text of ["", "~a", "a::b", "a:", "1a", "a b", "a/b"]) expect(parsePath(text).ok).toBe(false);
  });
  it("resolves let bodies lexically while initializers use the enclosing scope", () => {
    const base = fixture();
    const list = (items: Value[]): Value => ({ kind: "list", items });
    const ref = () => form("treep:ref", { path: literal("~x") });
    const nested = form("treep:let", {
      bindings: list([form("treep:binding", { name: literal('"x"'), value: ref() })]),
      body: list([ref()]),
    });
    const outer = form("treep:let", {
      bindings: list([form("treep:binding", { name: literal('"x"'), value: ref() })]),
      body: list([ref(), nested, ref()]),
    });
    const editor = createTreepEditor({ format: "treep-rich-code-1", concepts: [
      ...base.concepts.values(),
      { key: "treep:let", name: "let", features: ["bindings", "body"].map(name => ({ name, kind: "containment", multiple: true, min: 0, max: null })) },
    ], forms: [form("treep:binding", { name: literal('"x"') }), outer, ref()] });
    const bindings: number[] = [], targets: unknown[] = [];
    editor.doc.descendants((node, pos) => {
      if (node.type.name === base.doc.firstChild!.type.name) bindings.push(pos);
      if (node.type.name === PATH_NODE) targets.push(node.firstChild!.marks[0].attrs.targetId);
    });
    const [global, local, inner] = bindings.map(pos => `treep-node:${pos}`);
    expect(targets).toEqual([global, local, local, inner, local, global]);
    expect(pathTargets(editor.doc, editor.concepts).get("x")).toBe(0);
    expect(readSavedDocument(editor.doc.toJSON(), editor.schema, editor.concepts).eq(editor.doc)).toBe(true);
  });
  it("does not navigate to an arbitrary definition when a name is ambiguous", () => {
    const f = fixture([form("treep:binding", { name: literal('"same"') }), form("treep:binding", { name: literal('"same"') }), literal("~same")]);
    expect(pathTargets(f.doc, f.concepts).get("same")).toBeNull();
    expect(f.doc.lastChild!.firstChild!.marks[0].attrs.targetId).toBeNull();
  });
});
