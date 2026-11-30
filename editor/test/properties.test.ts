import { describe, expect, it } from "vitest";
import { EditorState, NodeSelection, TextSelection } from "prosemirror-state";
import { undo } from "prosemirror-history";
import { richCodeSetup, insertOptionsAt, TEXT_BLOCK } from "@rich-code/core";
import { createTreepEditor, insertTextProperty, nodeKey, treepSource, readSavedDocument } from "../src/model";
import type { Snapshot } from "../src/model";
import { INLINE_TEXT_VALUE_NODE } from "../src/textValue";

function fixture(named = false) {
  const snapshot: Snapshot = { format: "treep-rich-code-1", concepts: [{ key: "demo:item", name: "item", features: [
    { name: "name", kind: "attribute", min: 0, max: 1, multiple: false },
    { name: "multiplicity", kind: "containment", min: 0, max: 1, multiple: false,
      editor: { widget: "text-syntax", syntax: "multiplicity", inline: true } },
    { name: "computed", kind: "attribute", min: 0, max: 1, multiple: false, editor: { widget: "checkbox" } },
  ] }], forms: [{ kind: "form", concept: "demo:item", features: named
    ? [{ name: "name", value: { kind: "literal", source: '"items"' } }] : [] }] };
  const editor = createTreepEditor(snapshot), concept = editor.concepts.get("demo:item")!;
  const state = EditorState.create({ doc: editor.doc, plugins: richCodeSetup(editor.registry) });
  return { ...editor, concept, state };
}

describe("inline attribute insertion", () => {
  it("marks selected prose as multiplicity and retains text, save/reopen, and undo", () => {
    const f = fixture(true), owner = f.doc.firstChild!;
    const prose = f.schema.nodes[TEXT_BLOCK].create(null, f.schema.text("optional"));
    const doc = f.schema.nodes.doc.create(null, owner.type.create(owner.attrs, [owner.child(0), prose]));
    const start = 1 + owner.child(0).nodeSize + 1;
    let state = EditorState.create({ doc, selection: TextSelection.create(doc, start, start + 8), plugins: richCodeSetup(f.registry) });
    const command = insertTextProperty(f.concept, f.concept.features[1]);
    expect(command(state, tr => { state = state.apply(tr); })).toBe(true);
    const value = state.doc.firstChild!.child(1).firstChild!;
    expect(value.type.name).toBe(INLINE_TEXT_VALUE_NODE);
    expect(value.textContent).toBe("optional");
    expect(value.attrs.role).toBe("multiplicity");
    expect(treepSource(state.doc, f.concepts).prose).toBe(0);
    expect(treepSource(state.doc, f.concepts).source).toContain('name:"items"');
    expect(treepSource(state.doc, f.concepts).source).toContain('text:"optional"');
    expect(readSavedDocument(state.doc.toJSON(), f.schema, f.concepts).eq(state.doc)).toBe(true);
    expect(command(state)).toBe(false); // Single-valued fields cannot be duplicated.
    expect(undo(state, tr => { state = state.apply(tr); })).toBe(true);
    expect(state.doc.eq(doc)).toBe(true);
  });
  it("uses attribute insert-menu commands for both name and multiplicity, ready for typing", () => {
    const f = fixture();
    let state = f.state.apply(f.state.tr.setSelection(NodeSelection.create(f.doc, 0)));
    const options = insertOptionsAt(state);
    expect(options.find(option => option.title === "name · attribute")?.run).toBeTypeOf("function");
    expect(options.find(option => option.title === "multiplicity · attribute")?.run).toBeTypeOf("function");
    expect(options.find(option => option.title === "name · attribute")!.run!(state, tr => { state = state.apply(tr); })).toBe(true);
    state = state.apply(state.tr.insertText("items"));
    expect(treepSource(state.doc, f.concepts).source).toContain('name:"items"');
    expect(state.doc.firstChild!.firstChild!.type.name).toBe(TEXT_BLOCK);
    expect(options.find(option => option.title === "multiplicity · attribute")!.run!(state, tr => { state = state.apply(tr); })).toBe(true);
    expect(state.selection.$from.parent.type.name).toBe(INLINE_TEXT_VALUE_NODE);
    state = state.apply(state.tr.insertText("mandatory"));
    expect(treepSource(state.doc, f.concepts).source).toContain('text:"mandatory"');
    expect(state.doc.firstChild!.childCount).toBe(2);
    expect(state.doc.firstChild!.firstChild!.textContent).toBe("items");
    expect(state.doc.firstChild!.child(1).firstChild!.type.name).toBe(INLINE_TEXT_VALUE_NODE);
    expect(state.doc.firstChild!.type.name).toBe(nodeKey("demo:item"));
  });
  it("inserts a field in declaration order when the owner is selected", () => {
    const f = fixture(true);
    let state = f.state.apply(f.state.tr.setSelection(NodeSelection.create(f.doc, 0)));
    const command = insertTextProperty(f.concept, f.concept.features[1]);
    expect(command(state, tr => { state = state.apply(tr); })).toBe(true);
    expect(state.doc.firstChild!.child(0).textContent).toBe("items");
    expect(state.doc.firstChild!.child(1).firstChild!.type.name).toBe(INLINE_TEXT_VALUE_NODE);
    expect(() => treepSource(state.doc, f.concepts)).toThrow("Parse error");
    state = state.apply(state.tr.insertText("multiple"));
    expect(treepSource(state.doc, f.concepts).source).toContain('text:"multiple"');
  });
});
