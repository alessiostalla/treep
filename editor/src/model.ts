import { BlockKind, MarkKind, Registry, TEXT_BLOCK } from "@rich-code/core";
import type { EditorContext, InsertOption } from "@rich-code/core";
import type { Node as PMNode, Schema } from "prosemirror-model";
import { TextValueBlock, TEXT_VALUE_NODE, formatTextValue, textValueSource, unquoteText } from "./textValue";

export interface Feature { name: string; kind: string; min: number; max: number | null; multiple: boolean | null; editor?: { widget: "checkbox" | "text-syntax"; label?: string; syntax?: string } | null }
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
export const checkboxFeatures = (concept: Concept) => orderedFeatures(concept).filter(f => f.editor?.widget === "checkbox");
const markKey = (concept: string, feature: string) => nodeKey(`${concept}/${feature}`);
const quote = (text: string) => `"${text.replace(/\\/g, "\\\\").replace(/"/g, '\\"')}"`;
const roleAttrs = { role: { default: null } };

class PropertyMark extends MarkKind {
  readonly name: string;
  readonly title: string;
  constructor(readonly concept: Concept, readonly feature: Feature) {
    super(); this.name = markKey(concept.key, feature.name); this.title = feature.name;
  }
  appliesTo(kind: string) { return kind === nodeKey(this.concept.key); }
  toDOM(): [string, Record<string, string>, number] {
    return ["span", { "data-mark-kind": this.name, "data-feature": this.title, class: "treep-property", title: this.title }, 0];
  }
}

/** A direct child may carry a feature role or semantic property marks. */
function childFeatures(node: PMNode, concept: Concept): string[] {
  if (node.attrs.role) return [node.attrs.role];
  if (node.type.name !== TEXT_BLOCK) return [];
  const result: string[] = [];
  node.forEach(inline => {
    for (const feature of concept.features)
      if (inline.marks.some(mark => mark.type.name === markKey(concept.key, feature.name)))
        result.push(feature.name);
  });
  return result;
}

class FormBlock extends BlockKind {
  readonly name: string;
  attrs = roleAttrs;
  constructor(readonly concept: Concept) {
    super(); this.name = nodeKey(concept.key);
    this.title = concept.editor?.label ?? concept.name;
    this.booleanProperties = checkboxFeatures(concept).map(feature => ({
      attribute: booleanPropertyKey(feature.name), label: feature.editor!.label ?? feature.name,
      beforeChild: (node: PMNode) => {
        const features = orderedFeatures(concept);
        const rank = features.indexOf(feature);
        for (let i = 0; i < node.childCount; i++) {
          const names = childFeatures(node.child(i), concept);
          if (!names.length && !node.child(i).textContent.trim()) return i;
          if (names.some(name => features.findIndex(f => f.name === name) > rank)) return i;
        }
        return node.childCount;
      },
    }));
  }
  label(node: PMNode) { return { text: `${node.attrs.role ? `${node.attrs.role} · ` : ""}${this.concept.editor?.label ?? this.concept.name}` }; }
  defaultContent(schema: Schema) { return [schema.nodes[TEXT_BLOCK].create()]; }
  insertMenu(): InsertOption[] {
    return orderedFeatures(this.concept).filter(f => f.editor?.widget !== "checkbox").map(feature => ({
      kind: feature.editor?.widget === "text-syntax" ? TEXT_VALUE_NODE : feature.multiple ? "treep_list" : "treep_literal",
      title: `${feature.name} · ${feature.kind}${feature.multiple ? " list" : ""}`,
      attrs: { role: feature.name, ...(feature.editor?.widget === "text-syntax" ? { syntax: feature.editor.syntax } : {}) },
    }));
  }
  extract(node: PMNode, _ctx: EditorContext) { return { concept: this.concept.key, text: node.textContent }; }
}

class LiteralBlock extends BlockKind {
  readonly name = "treep_literal";
  content = "inline*";
  attrs = { ...roleAttrs, stringValue: { default: true } };
  label(node: PMNode) { return { text: `${node.attrs.role ?? "value"} · ${node.attrs.stringValue ? "string" : "literal"}` }; }
  extract(node: PMNode) { return { source: node.attrs.stringValue ? quote(node.textContent) : node.textContent }; }
}

class ListBlock extends BlockKind {
  readonly name = "treep_list";
  attrs = roleAttrs;
  label(node: PMNode) { return { text: `${node.attrs.role ?? "values"} · list` }; }
  defaultContent(schema: Schema) { return [schema.nodes[TEXT_BLOCK].create()]; }
  insertMenu() { return [{ kind: "treep_literal", title: "Literal value" }]; }
  extract(node: PMNode) { return { list: node.textContent }; }
}

export function createTreepEditor(snapshot: Snapshot) {
  if (snapshot.format !== "treep-rich-code-1") throw new Error("Unsupported Treep document format");
  const registry = new Registry().register(new LiteralBlock(), new ListBlock(), new TextValueBlock());
  const concepts = new Map(snapshot.concepts.map(concept => [concept.key, concept]));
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
      const text = stringField("text") ?? "";
      return schema.nodes[TEXT_VALUE_NODE].create({ role, syntax: stringField("syntax"), target: stringField("target"),
        original: value.features.find(feature => feature.name === "original")?.value ?? null }, text ? schema.text(text) : undefined);
    }
    if (value.kind === "form" && concepts.get(value.concept)?.editor?.syntax)
      return textValue(value, concepts.get(value.concept)!.editor!.syntax!, role);
    if (value.kind === "literal") {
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
          if (descriptor?.editor?.widget === "checkbox") {
            if (feature.value.kind !== "literal" || !/^#[tf]$/i.test(feature.value.source))
              throw new Error(`Checkbox property ${value.concept}.${feature.name} requires #t or #f`);
            attrs[booleanPropertyKey(feature.name)] = feature.value.source.toLowerCase() === "#t";
            return null;
          }
          if (descriptor?.editor?.widget === "text-syntax")
            return feature.value.kind === "form" && feature.value.concept === "editor:text-value"
              ? fromValue(feature.value, feature.name)
              : textValue(feature.value, descriptor.editor.syntax!, feature.name);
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
    return type.create(attrs, content.length ? content : [schema.nodes[TEXT_BLOCK].create()]);
  }
  const doc = schema.nodes.doc.create(null, snapshot.forms.length
    ? snapshot.forms.map(value => fromValue(value)) : [schema.nodes[TEXT_BLOCK].create()]);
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
          if (!inline.marks.length) freeText += inline.textContent;
        });
        if (freeText.trim()) prose++;
      } else result.push(child);
    });
    return result;
  }
  function write(node: PMNode, depth: number): string {
    if (node.type.name === TEXT_VALUE_NODE) { editorOnly++; return textValueSource(node); }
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
      if (feature.editor?.widget === "checkbox") throw new Error(`Edit ${concept.name}.${role} using its owning block's checkbox`);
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
    } else children.push(upgraded);
  });
  if (concept && !children.length) children.push(node.type.schema.nodes[TEXT_BLOCK].create());
  return node.type.create(attrs, children, node.marks);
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
    return { ...node, ...(node.content ? { content: node.content.map(normalize) } : {}) };
  }
  return upgradeBooleanLiterals(schema.nodeFromJSON(normalize(json)), concepts);
}
