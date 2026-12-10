import { BlockKind, MarkKind, Registry, TEXT_BLOCK, applyMark, inlineSuffixPosition, layoutInlineProperties } from "@rich-code/core";
import type { AttrSpec, EditorContext, InsertOption, InlineSuffixSpec } from "@rich-code/core";
import type { Node as PMNode, Schema } from "prosemirror-model";
import { NodeSelection, TextSelection } from "prosemirror-state";
import type { Command } from "prosemirror-state";
import { upgradeMultiplicityText } from "./multiplicity";
import { PATH_NODE, pathLinks, pathSource, pathValue, registerPaths } from "./paths";
import { TextValueBlock, InlineTextValue, TEXT_VALUE_NODE, INLINE_TEXT_VALUE_NODE, formatTextValue, textValueSource, unquoteText } from "./textValue";

export interface Feature { name: string; kind: string; min: number; max: number | null; multiple: boolean | null; editor?: { widget: "checkbox" | "flag" | "text-syntax"; label?: string; syntax?: string; inline?: boolean | null; after?: string | null; command?: string | null } | null }
export interface Concept { key: string; name: string; features: Feature[]; editor?: { label?: string | null; featureOrder?: string[] | null; syntax?: string | null } | null }
export type Value =
  | { kind: "form"; concept: string; features: { name: string; value: Value }[] }
  | { kind: "list"; items: Value[] }
  | { kind: "literal"; source: string };
export interface Snapshot { format: "treep-rich-code-1"; concepts: Concept[]; forms: Value[] }

export const nodeKey = (key: string) => "treep_" + Array.from(key, c => c.codePointAt(0)!.toString(16)).join("_");
export const booleanPropertyKey = (feature: string) => nodeKey(`boolean/${feature}`);
export function orderedFeatures(concept: Concept): Feature[] {
  const named = concept.editor?.featureOrder ?? [];
  return [...named.map(name => concept.features.find(feature => feature.name === name)!),
    ...concept.features.filter(feature => !named.includes(feature.name))];
}
export const isBooleanProperty = (feature: Feature) => feature.editor?.widget === "checkbox" || feature.editor?.widget === "flag";
export const checkboxFeatures = (concept: Concept) => orderedFeatures(concept).filter(isBooleanProperty);
const markKey = (concept: string, feature: string) => nodeKey(`${concept}/${feature}`);
const quote = (text: string) => `"${text.replace(/\\/g, "\\\\").replace(/"/g, '\\"')}"`;
const roleAttrs = { role: { default: null } };
export function inlineSuffixes(concept: Concept): InlineSuffixSpec[] {
  return concept.features.filter(f => f.editor?.inline && f.editor.after).map(feature => ({
    node: INLINE_TEXT_VALUE_NODE, attributes: { role: feature.name }, label: feature.name,
    afterMark: markKey(concept.key, feature.editor!.after!),
  }));
}


export const isTextProperty = (feature: Feature) =>
  (feature.kind === "attribute" && !feature.multiple && !feature.editor) ||
  (feature.editor?.widget === "text-syntax" && !!feature.editor.inline);

class PropertyMark extends MarkKind {
  readonly name: string;
  readonly title: string;
  constructor(readonly concept: Concept, readonly feature: Feature) {
    super(); this.name = markKey(concept.key, feature.name); this.title = feature.name;
  }
  appliesTo(kind: string) { return kind === nodeKey(this.concept.key); }
  toDOM(): [string, Record<string, string>, number] {
    return ["span", { "data-mark-kind": this.name, "data-feature": this.title, class: this.feature.name === "name" ? "rce-code-identifier" : "treep-property", title: this.title }, 0];
  }
}

/** A direct child may carry a feature role or semantic property marks. */
function childFeatures(node: PMNode, concept: Concept): string[] {
  if (node.attrs.role) return [node.attrs.role];
  if (node.type.name !== TEXT_BLOCK) return [];
  const result: string[] = [];
  node.forEach(inline => {
    if (inline.type.name === INLINE_TEXT_VALUE_NODE && inline.attrs.role) result.push(inline.attrs.role);
    for (const feature of concept.features)
      if (inline.marks.some(mark => mark.type.name === markKey(concept.key, feature.name)))
        result.push(feature.name);
  });
  return result;
}

function featureBoundary(node: PMNode, concept: Concept, feature: Feature): number {
  const features = orderedFeatures(concept), rank = features.indexOf(feature);
  for (let i = 0; i < node.childCount; i++) {
    const names = childFeatures(node.child(i), concept);
    if (!names.length && !node.child(i).textContent.trim()) return i;
    if (names.some(name => features.findIndex(f => f.name === name) > rank)) return i;
  }
  return node.childCount;
}

/** Mark selected prose as a property, or create a field ready for typing. */
export function insertTextProperty(concept: Concept, feature: Feature): Command {
  return (state, dispatch, view) => {
    if (!isTextProperty(feature)) return false;
    const { selection, schema } = state, { $from, $to } = selection;
    let owner: { node: PMNode; pos: number } | undefined;
    if (selection instanceof NodeSelection && selection.node.type.name === nodeKey(concept.key))
      owner = { node: selection.node, pos: selection.from };
    else for (let depth = $from.depth; depth > 0; depth--) {
      if ($from.node(depth).type.name === nodeKey(concept.key)) {
        owner = { node: $from.node(depth), pos: $from.before(depth) }; break;
      }
    }
    if (!owner) return false;
    const parsed = feature.editor?.widget === "text-syntax";
    if (parsed && Array.from({ length: owner.node.childCount }, (_, i) => owner!.node.child(i))
      .some(child => childFeatures(child, concept).includes(feature.name))) return false;
    const inProse = selection instanceof TextSelection && $from.sameParent($to) &&
      $from.parent.type.name === TEXT_BLOCK && $from.node($from.depth - 1) === owner.node &&
      !(parsed && selection.empty && $from.marks().some(mark =>
        concept.features.some(f => mark.type.name === markKey(concept.key, f.name))));
    if (inProse && !selection.empty) {
      let textOnly = true;
      $from.parent.nodesBetween($from.parentOffset, $to.parentOffset, node => { if (!node.isText) textOnly = false; });
      if (!textOnly) return false;
    }
    const suffix = parsed && feature.editor?.after
      ? inlineSuffixPosition(owner.node, markKey(concept.key, feature.editor.after)) : null;
    if (parsed && suffix !== null) {
      if (dispatch) {
        const text = inProse ? state.doc.textBetween(selection.from, selection.to, "") : "";
        const value = schema.nodes[INLINE_TEXT_VALUE_NODE].create({ role: feature.name, syntax: feature.editor!.syntax }, text ? schema.text(text) : undefined);
        const tr = state.tr;
        if (inProse && !selection.empty) tr.delete(selection.from, selection.to);
        const pos = tr.mapping.map(owner.pos + 1 + suffix);
        tr.insert(pos, value).setSelection(TextSelection.create(tr.doc, pos + 1 + text.length));
        dispatch(tr.scrollIntoView());
      }
      return true;
    }
    if (inProse && !parsed) return applyMark(markKey(concept.key, feature.name))(state, dispatch, view);
    const attrs = { role: feature.name, syntax: feature.editor?.syntax };
    if (inProse && parsed) {
      if (dispatch) {
        const text = state.doc.textBetween(selection.from, selection.to, "");
        const value = schema.nodes[INLINE_TEXT_VALUE_NODE].create(attrs, text ? schema.text(text) : undefined);
        const tr = state.tr.replaceSelectionWith(value, false);
        tr.setSelection(TextSelection.create(tr.doc, selection.from + 1 + text.length));
        dispatch(tr.scrollIntoView());
      }
      return true;
    }
    let pos = owner.pos + 1;
    const boundary = featureBoundary(owner.node, concept, feature);
    for (let i = 0; i < boundary; i++) pos += owner.node.child(i).nodeSize;
    const existing = boundary < owner.node.childCount ? owner.node.child(boundary) : null;
    const empty = existing?.type.name === TEXT_BLOCK && existing.content.size === 0;
    if (dispatch) {
      const paragraph = schema.nodes[TEXT_BLOCK].create(null, parsed ? schema.nodes[INLINE_TEXT_VALUE_NODE].create(attrs) : undefined);
      const tr = state.tr.replaceWith(pos, empty ? pos + existing!.nodeSize : pos, paragraph);
      tr.setSelection(TextSelection.create(tr.doc, pos + (parsed ? 2 : 1)));
      if (!parsed) tr.setStoredMarks([schema.marks[markKey(concept.key, feature.name)].create()]);
      dispatch(tr.scrollIntoView());
    }
    return true;
  };
}

class FormBlock extends BlockKind {
  readonly name: string;
  attrs: Record<string, AttrSpec> = { ...roleAttrs };
  presentation = "code" as const;
  constructor(readonly concept: Concept) {
    super(); this.name = nodeKey(concept.key);
    this.title = concept.editor?.label ?? concept.name;
    this.inlineSuffixes = inlineSuffixes(concept);
    this.features = concept.features.map(feature => ({
      kind: feature.kind as "attribute" | "reference" | "containment",
      multiple: !!feature.multiple,
      metadata: feature.name === "annotations",
      children: (node: PMNode) => {
        const values: PMNode[] = [];
        node.forEach(child => {
          if (child.attrs.role === feature.name) values.push(child);
          else if (child.type.name === TEXT_BLOCK) child.forEach(inline => {
            if (inline.attrs.role === feature.name) values.push(inline);
          });
        });
        return values;
      },
    }));
    for (const feature of checkboxFeatures(concept))
      this.attrs[booleanPropertyKey(feature.name)] = {
        type: "boolean", default: null, label: feature.editor!.label ?? feature.name,
        ...(feature.editor?.widget === "flag" ? { presentation: "chip" as const, toggleLabel: feature.editor.command ?? undefined } : {}),
      };
  }
  label(node: PMNode) { return { text: `${node.attrs.role ? `${node.attrs.role} · ` : ""}${this.concept.editor?.label ?? this.concept.name}` }; }
  defaultContent(schema: Schema) { return [schema.nodes[TEXT_BLOCK].create()]; }
  insertMenu(): InsertOption[] {
    return orderedFeatures(this.concept).filter(f => !isBooleanProperty(f)).map(feature => ({
      kind: feature.editor?.widget === "text-syntax" ? (feature.editor.inline ? INLINE_TEXT_VALUE_NODE : TEXT_VALUE_NODE) : feature.multiple ? "treep_list" : "treep_literal",
      title: `${feature.name} · ${isTextProperty(feature) ? "attribute" : feature.kind}${feature.multiple ? " list" : ""}`,
      attrs: { role: feature.name, ...(feature.editor?.widget === "text-syntax" ? { syntax: feature.editor.syntax } : {}) },
      ...(isTextProperty(feature) ? { run: insertTextProperty(this.concept, feature) } : {}),
    }));
  }
  extract(node: PMNode, _ctx: EditorContext) { return { concept: this.concept.key, text: node.textContent }; }
}

class LiteralBlock extends BlockKind {
  readonly name = "treep_literal";
  content = "inline*";
  features = [{ kind: "attribute" as const }];
  attrs = { ...roleAttrs, stringValue: { default: true } };
  label(node: PMNode) { return { text: `${node.attrs.role ?? "value"} · ${node.attrs.stringValue ? "string" : "literal"}` }; }
  extract(node: PMNode) { return { source: node.attrs.stringValue ? quote(node.textContent) : node.textContent }; }
}

class ListBlock extends BlockKind {
  presentation = "list" as const;
  readonly name = "treep_list";
  attrs = roleAttrs;
  label(node: PMNode) { return { text: `${node.attrs.role ?? "list"}` }; }
  defaultContent(schema: Schema) { return [schema.nodes[TEXT_BLOCK].create()]; }
  insertMenu(node: PMNode, ctx: EditorContext): InsertOption[] {
    const children: Record<string, string[]> = {
      concepts: ["treep:concept"],
      features: ["treep:attribute", "treep:containment", "treep:reference"],
      superconcepts: ["treep:ref"],
      bindings: ["treep:binding"],
      body: ["treep:let", "treep:create-node", "treep:get-feature", "treep:set-feature", "treep:add-element", "treep:remove-element", "treep:ref", "treep:constant"],
      annotations: ["treep:documentation", "editor:flag", "editor:checkbox", "editor:text-syntax", "editor:inline-value", "editor:feature-order", "editor:block-label"],
    };
    const options = (children[node.attrs.role] ?? []).flatMap(key => {
      const kind = ctx.registry.blockKind(nodeKey(key));
      return kind ? [{ kind: kind.name, title: kind.title ?? key }] : [];
    });
    return options.length ? options : [{ kind: "treep_literal", title: "Literal value" }];
  }
  extract(node: PMNode) { return { list: node.textContent }; }
}

export function createTreepEditor(snapshot: Snapshot) {
  if (snapshot.format !== "treep-rich-code-1") throw new Error("Unsupported Treep document format");
  const registry = new Registry().register(new LiteralBlock(), new ListBlock(), new TextValueBlock(), new InlineTextValue());
  const concepts = new Map(snapshot.concepts.map(concept => [concept.key, concept]));
  registerPaths(registry);
  for (const concept of concepts.values()) {
    registry.registerBlock(new FormBlock(concept));
    for (const feature of orderedFeatures(concept).filter(f => f.kind === "attribute" && !f.multiple && !f.editor))
      registry.registerMark(new PropertyMark(concept, feature));
  }
  const schema = registry.buildSchema();
  function textValue(value: Value, syntax: string, role: string | null): PMNode {
    const text = formatTextValue(syntax, value);
    return schema.nodes[TEXT_VALUE_NODE].create({ role, syntax, target: value.kind === "form" ? value.concept : "treep:multiplicity", original: value }, text ? schema.text(text) : undefined);
  }
  function fromValue(value: Value, role: string | null = null): PMNode {
    if (value.kind === "form" && value.concept === "editor:text-value") {
      const stringField = (name: string) => {
        const field = value.features.find(feature => feature.name === name)?.value;
        return field?.kind === "literal" && field.source.startsWith('"') ? unquoteText(field.source) : null;
      };
      const rawText = stringField("text") ?? "";
      const text = stringField("syntax") === "multiplicity" ? upgradeMultiplicityText(rawText) : rawText;
      return schema.nodes[TEXT_VALUE_NODE].create({ role, syntax: stringField("syntax"), target: stringField("target"),
        original: value.features.find(feature => feature.name === "original")?.value ?? null }, text ? schema.text(text) : undefined);
    }
    if (value.kind === "form" && concepts.get(value.concept)?.editor?.syntax)
      return textValue(value, concepts.get(value.concept)!.editor!.syntax!, role);
    if (value.kind === "literal") {
      if (value.source.startsWith("~")) return pathValue(schema, value.source.slice(1), role);
      const stringValue = value.source.startsWith('"');
      const text = stringValue ? value.source.slice(1, -1).replace(/\\(.)/gs, "$1") : value.source;
      return schema.nodes.treep_literal.create({ role, stringValue }, text ? schema.text(text) : undefined);
    }
    const attrs: Record<string, unknown> = { role };
    const children = value.kind === "list"
      ? value.items.map(item => fromValue(item))
      : [...value.features].sort((a, b) => {
          const features = orderedFeatures(concepts.get(value.concept)!);
          return features.findIndex(f => f.name === a.name) - features.findIndex(f => f.name === b.name);
        }).map(feature => {
          const descriptor = concepts.get(value.concept)?.features.find(f => f.name === feature.name);
          if (descriptor && isBooleanProperty(descriptor)) {
            if (feature.value.kind !== "literal" || !/^#[tf]$/i.test(feature.value.source))
              throw new Error(`Checkbox property ${value.concept}.${feature.name} requires #t or #f`);
            attrs[booleanPropertyKey(feature.name)] = feature.value.source.toLowerCase() === "#t";
            return null;
          }
          if (descriptor?.editor?.widget === "text-syntax") {
            const value = feature.value.kind === "form" && feature.value.concept === "editor:text-value"
              ? fromValue(feature.value, feature.name)
              : textValue(feature.value, descriptor.editor.syntax!, feature.name);
            return descriptor.editor.inline
              ? schema.nodes[TEXT_BLOCK].create(null, schema.nodes[INLINE_TEXT_VALUE_NODE].create(value.attrs, value.content))
              : value;
          }
          const mark = schema.marks[markKey(value.concept, feature.name)];
          if (mark && feature.value.kind === "literal" && feature.value.source.startsWith('"') && feature.value.source !== '""') {
            const text = feature.value.source.slice(1, -1).replace(/\\(.)/gs, "$1");
            return schema.nodes[TEXT_BLOCK].create(null, schema.text(text, [mark.create()]));
          }
          return fromValue(feature.value, feature.name);
        });
    const content = children.filter((child): child is PMNode => child !== null);
    const type = value.kind === "list" ? schema.nodes.treep_list : schema.nodes[nodeKey(value.concept)];
    if (!type) throw new Error(`Unknown concept: ${value.kind === "form" && value.concept}`);
    const node = type.create(attrs, content.length ? content : [schema.nodes[TEXT_BLOCK].create()]);
    return value.kind === "form" ? layoutInlineProperties(node, inlineSuffixes(concepts.get(value.concept)!)) : node;
  }
  const doc = pathLinks(schema.nodes.doc.create(null, snapshot.forms.length
    ? snapshot.forms.map(value => fromValue(value)) : [schema.nodes[TEXT_BLOCK].create()]), concepts);
  doc.check();
  return { registry, schema, doc, concepts, fromValue };
}

export function treepSource(doc: PMNode, concepts: Map<string, Concept>) {
  const byType = new Map([...concepts.values()].map(c => [nodeKey(c.key), c]));
  let prose = 0;
  let editorOnly = 0;
  function values(parent: PMNode): PMNode[] {
    const result: PMNode[] = [];
    parent.forEach(child => {
      if (child.type.name === TEXT_BLOCK) {
        let freeText = "";
        child.forEach(inline => {
          if (inline.type.name === INLINE_TEXT_VALUE_NODE) result.push(inline);
          else if (!inline.marks.length) freeText += inline.textContent;
        });
        if (freeText.trim()) prose++;
      } else result.push(child);
    });
    return result;
  }
  function write(node: PMNode, depth: number): string {
    if (node.type.name === PATH_NODE) return pathSource(node);
    if (node.type.name === TEXT_VALUE_NODE || node.type.name === INLINE_TEXT_VALUE_NODE) { editorOnly++; return textValueSource(node); }
    if (node.type.name === "treep_literal") {
      if (!node.attrs.stringValue && !node.textContent.trim()) throw new Error(`Empty literal: ${node.attrs.role ?? "value"}`);
      return node.attrs.stringValue ? quote(node.textContent) : node.textContent;
    }
    if (node.type.name === "treep_list") return `[${values(node).map(n => write(n, depth)).join(" ")}]`;
    const concept = byType.get(node.type.name);
    if (!concept) throw new Error(`Unknown block: ${node.type.name}`);
    const fields = new Map<string, string>();
    for (const feature of checkboxFeatures(concept)) {
      const value = node.attrs[booleanPropertyKey(feature.name)];
      if (value === null || value === undefined) continue;
      if (typeof value !== "boolean") throw new Error(`Invalid Boolean property ${concept.name}.${feature.name}`);
      fields.set(feature.name, value ? "#t" : "#f");
    }
    for (const child of values(node)) {
      const role = child.attrs.role as string | null;
      const feature = concept.features.find(f => f.name === role);
      if (!feature) throw new Error(`Assign ${child.type.name} to a feature of ${concept.name}`);
      if (isBooleanProperty(feature)) throw new Error(`Edit ${concept.name}.${role} using its owning block's controls`);
      if (fields.has(role!)) throw new Error(`Duplicate feature ${concept.name}.${role}`);
      if (!!feature.multiple !== (child.type.name === "treep_list"))
        throw new Error(`${concept.name}.${role} ${feature.multiple ? "requires a list" : "requires a single value"}`);
      fields.set(role!, write(child, depth + 1));
    }
    // Marked words assign String attributes. Unmarked prose remains editor-only.
    for (const feature of orderedFeatures(concept).filter(f => f.kind === "attribute" && !f.multiple && !f.editor)) {
      let text = "", found = false;
      node.forEach(child => {
        if (child.type.name !== TEXT_BLOCK) return;
        child.forEach(inline => {
          if (inline.isText && inline.marks.some(m => m.type.name === markKey(concept.key, feature.name))) {
            found = true; text += inline.text;
          }
        });
      });
      if (found) fields.set(feature.name, quote(text));
    }
    const name = concept.key.startsWith("treep:") ? concept.name : concept.key;
    const indent = "  ".repeat(depth + 1);
    const ordered = [...fields].sort(([a], [b]) =>
      concept.features.findIndex(f => f.name === a) - concept.features.findIndex(f => f.name === b));
    return `(${name}${ordered.map(([role, value]) => `\n${indent}${role}:${value}`).join("")})`;
  }
  const source = values(doc).map(node => write(node, 0)).join("\n\n");
  return { source: source ? source + "\n" : "", prose, editorOnly };
}

/** Move legacy nested values into attributes only when language metadata requests it. */
export function upgradeBooleanLiterals(node: PMNode, concepts: Map<string, Concept>): PMNode {
  if (node.isLeaf) return node;
  const attrs = { ...node.attrs };
  const concept = [...concepts.values()].find(c => nodeKey(c.key) === node.type.name);
  const children: PMNode[] = [];
  node.forEach(child => {
    const upgraded = upgradeBooleanLiterals(child, concepts);
    const feature = concept && checkboxFeatures(concept).find(f => f.name === upgraded.attrs.role);
    if (feature) {
      if (upgraded.type.name !== "treep_literal" || upgraded.attrs.stringValue || !/^#[tf]$/i.test(upgraded.textContent))
        throw new Error(`Checkbox property ${feature.name} requires #t or #f`);
      const key = booleanPropertyKey(feature.name);
      if (attrs[key] !== null && attrs[key] !== undefined) throw new Error(`Duplicate feature ${feature.name}`);
      attrs[key] = upgraded.textContent.toLowerCase() === "#t";
    } else if (concept && upgraded.type.name === TEXT_VALUE_NODE && concept.features.some(f =>
      f.name === upgraded.attrs.role && f.editor?.inline)) {
      children.push(node.type.schema.nodes[TEXT_BLOCK].create(null,
        node.type.schema.nodes[INLINE_TEXT_VALUE_NODE].create(upgraded.attrs, upgraded.content)));
    } else children.push(upgraded);
  });
  if (concept && !children.length) children.push(node.type.schema.nodes[TEXT_BLOCK].create());
  const upgraded = node.type.create(attrs, children, node.marks);
  return concept ? layoutInlineProperties(upgraded, inlineSuffixes(concept)) : upgraded;
}

/** Decode old documents without exposing legacy Boolean value blocks in the palette. */
export function readSavedDocument(json: unknown, schema: Schema, concepts: Map<string, Concept>): PMNode {
  function normalize(value: unknown): unknown {
    if (!value || typeof value !== "object") throw new Error("Invalid rich document node");
    const node = value as { type: string; attrs?: Record<string, unknown>; content?: unknown[] };
    if (node.type === "treep_boolean") {
      if (typeof node.attrs?.value !== "boolean") throw new Error("Invalid saved Boolean value");
      return { type: "treep_literal", attrs: { role: node.attrs.role ?? null, stringValue: false },
        content: [{ type: "text", text: node.attrs.value ? "#t" : "#f" }] };
    }
    if (node.type === "treep_literal" && node.attrs?.stringValue === false && node.content?.every(child => (child as { type: string }).type === "text")) {
      const text = (node.content as { text: string }[]).map(child => child.text).join("");
      if (text.startsWith("~")) return { type: PATH_NODE, attrs: { role: node.attrs?.role ?? null },
        content: text.length > 1 ? [{ type: "text", text: text.slice(1) }] : [] };
    }
    if ((node.type === TEXT_VALUE_NODE || node.type === INLINE_TEXT_VALUE_NODE) && node.attrs?.syntax === "multiplicity") {
      const content = node.content as { type: string; text?: string }[] | undefined;
      if (content?.every(child => child.type === "text")) {
        const text = upgradeMultiplicityText(content.map(child => child.text ?? "").join(""));
        return { ...node, content: text ? [{ type: "text", text }] : [] };
      }
    }
    return { ...node, ...(node.content ? { content: node.content.map(normalize) } : {}) };
  }
  return pathLinks(upgradeBooleanLiterals(schema.nodeFromJSON(normalize(json)), concepts), concepts);
}
