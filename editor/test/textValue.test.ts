import { describe, expect, it } from "vitest";
import { Registry, richCodeSetup, parseErrorDecorations, parseNode } from "@rich-code/core";
import { EditorState, TextSelection } from "prosemirror-state";
import { history, undo } from "prosemirror-history";
import { Decoration, DecorationSet } from "prosemirror-view";
import { TextValueBlock, InlineTextValue, TEXT_VALUE_NODE, INLINE_TEXT_VALUE_NODE } from "../src/textValue";

const registry = new Registry().register(new TextValueBlock(), new InlineTextValue());
const schema = registry.buildSchema();
function document(text: string, inline: boolean) {
  const value = schema.nodes[inline ? INLINE_TEXT_VALUE_NODE : TEXT_VALUE_NODE].create(
    { syntax: "multiplicity", role: "multiplicity" }, text ? schema.text(text) : undefined);
  return schema.nodes.doc.create(null, inline ? schema.nodes.textBlock.create(null, value) : value);
}

describe("text value diagnostics", () => {
  it("can use the native caret without inserting a noneditable widget into the value", () => {
    const doc = document("bad", true);
    for (const inlineCaret of [true, false]) {
      const state = EditorState.create({ doc, selection: TextSelection.create(doc, 3),
        plugins: richCodeSetup(registry, { inlineCaret }) });
      const hasSyntheticCaret = state.plugins.some(plugin => {
        const decorations = plugin.props.decorations?.call(plugin, state) as DecorationSet | null | undefined;
        return decorations?.find().some(decoration => decoration.spec.key === "rce-inline-caret");
      });
      expect(hasSyntheticCaret).toBe(false);
    }
  });
  for (const inline of [true, false]) {
    it(`decorates invalid ${inline ? "inline" : "block"} text with a hover message, preserving the label`, () => {
      const doc = document("sometimes", inline);
      const decorations = parseErrorDecorations(doc, registry).find();
      expect(decorations).toHaveLength(1);
      const start = inline ? 1 : 0;
      expect(decorations[0]).toEqual(Decoration.inline(start + 1, start + 1 + "sometimes".length, {
        class: "rce-parse-error",
        title: "Parse error: Expected optional, mandatory, multiple, {m, n}, or m+ (nonnegative integer bounds).",
        "aria-invalid": "true",
      }));
      const value = inline ? doc.firstChild!.firstChild! : doc.firstChild!;
      expect(parseNode(value, registry)?.ok).toBe(false);
      expect(registry.blockKind(value.type.name)!.label(value, { state: EditorState.create({ doc }), registry }).text).toBe(inline ? "multiplicity: " : "multiplicity");
      expect(parseErrorDecorations(document("optional", inline), registry).find()).toHaveLength(0);
      expect(parseErrorDecorations(document("", inline), registry).find()).toHaveLength(1);
    });
  }
  it("updates diagnostics after correction and undo, without adding them to saved content", () => {
    let state = EditorState.create({ doc: document("bad", true), plugins: [history()] });
    const original = state.doc.toJSON();
    state = state.apply(state.tr.insertText("mandatory", 2, 5));
    expect(parseErrorDecorations(state.doc, registry).find()).toHaveLength(0);
    expect(undo(state, tr => { state = state.apply(tr); })).toBe(true);
    expect(parseErrorDecorations(state.doc, registry).find()).toHaveLength(1);
    expect(state.doc.toJSON()).toEqual(original);
    expect(JSON.stringify(original)).not.toContain("rce-parse-error");
  });
});
