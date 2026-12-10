import { describe, expect, it } from "vitest";
import { hasInlineLayout, richCodeSetup } from "@rich-code/core";
import { EditorState } from "prosemirror-state";
import { createTreepEditor, readSavedDocument, treepSource } from "../src/model";
import type { Concept, Feature, Snapshot, Value } from "../src/model";

const feature = (name: string, kind = "attribute", multiple = false): Feature => ({ name, kind, multiple, min: 0, max: multiple ? null : 1 });
const annotations = feature("annotations", "containment", true);
const concept = (name: string, features: Feature[]): Concept => ({ key: `treep:${name}`, name, features: [annotations, ...features] });
const literal = (source: string): Value => ({ kind: "literal", source });
const form = (name: string, fields: Record<string, Value>): Value => ({ kind: "form", concept: `treep:${name}`, features: Object.entries(fields).map(([name, value]) => ({ name, value })) });
const snapshot: Snapshot = { format: "treep-rich-code-1", concepts: [
  concept("create-node", [feature("concept", "containment")]), concept("ref", [feature("path")]),
  concept("binding", [feature("name"), feature("value", "containment")]),
  concept("language", [feature("name")]),
], forms: [
  form("create-node", { concept: literal("~node") }),
  form("create-node", { concept: form("ref", { path: literal("~node") }) }),
  form("binding", { name: literal('"target"'), value: form("create-node", { concept: literal("~node") }) }),
  form("create-node", { concept: form("binding", { name: literal('"target"') }) }),
  form("language", { name: literal('"example"') }),
] };

describe("Treep automatic inline presentation", () => {
  it("renders create-node with an inline path/ref, single attributes, and single references inline", () => {
    const editor = createTreepEditor(snapshot);
    expect([0, 1, 4].map(i => hasInlineLayout(editor.doc.child(i), editor.registry))).toEqual([true, true, true]);
    expect(hasInlineLayout(editor.doc.child(2), editor.registry)).toBe(false);
    expect(hasInlineLayout(editor.doc.child(3), editor.registry)).toBe(false);
    expect(hasInlineLayout(editor.doc.child(2).lastChild!, editor.registry)).toBe(true);
  });
  it("keeps Treep fields, prose-capable structure, source, and saved documents intact", () => {
    const editor = createTreepEditor(snapshot), source = treepSource(editor.doc, editor.concepts);
    const state = EditorState.create({ doc: editor.doc, plugins: richCodeSetup(editor.registry) });
    expect(state.doc).toBe(editor.doc);
    expect(source.source).toContain("concept:~node");
    expect(source.source).toContain("path:~node");
    const reopened = readSavedDocument(editor.doc.toJSON(), editor.schema, editor.concepts);
    expect(reopened.eq(editor.doc)).toBe(true);
    expect(treepSource(reopened, editor.concepts)).toEqual(source);
    editor.doc.check();
  });
});
