import { BlockKind, ReferenceMarkKind, TEXT_BLOCK } from "@rich-code/core";
import type { Registry } from "@rich-code/core";
import type { Mark, Node as PMNode, Schema } from "prosemirror-model";
import { Plugin } from "prosemirror-state";
import type { Concept } from "./model";

export const PATH_NODE = "treep_path";
export const PATH_MARK = "treep_path_link";
const key = (concept: string) => "treep_" + Array.from(concept, c => c.codePointAt(0)!.toString(16)).join("_");
const segment = "[\\p{L}_+*\\-][\\p{L}0-9_+*\\-]*";
const pathPattern = new RegExp(`^${segment}(?::${segment})*$`, "u");
export function parsePath(text: string) {
  return pathPattern.test(text) ? { ok: true as const, value: text }
    : { ok: false as const, error: "Expected a path such as node or node:label, without ~." };
}

/** A path is a typed value whose editable text omits its source-only prefix. */
export class PathBlock extends BlockKind {
  readonly name = PATH_NODE;
  title = "Path";
  presentation = "plain" as const;
  layout = "inline" as const;
  labelVisible = false;
  content = "inline*";
  attrs = { role: { default: null } };
  label(node: PMNode) { return { text: node.attrs.role ?? "path" }; }
  parse(text: string) { return parsePath(text); }
  extract(node: PMNode) { return { path: node.textContent }; }
}
class PathLink extends ReferenceMarkKind {
  override inclusive = true;
  constructor() { super(PATH_MARK, "Path · Ctrl/Cmd-click to follow; click to edit", "treep", "path"); }
  override toDOM(mark: Mark): [string, Record<string, string>, number] {
    const unresolved = !mark.attrs.targetId;
    return ["span", {
      "data-mark-kind": this.name, "data-reference-feature": this.feature, role: "link",
      ...(mark.attrs.targetId ? { "data-reference-target-id": mark.attrs.targetId } : {}),
      class: `rce-reference${unresolved ? " rce-reference--unresolved" : ""}`,
      title: unresolved ? "Unresolved path · click to edit" : this.title,
    }, 0];
  }
}

function nameOf(node: PMNode, concept: Concept): string | null {
  let name = "";
  node.forEach(child => {
    if (child.type.name === "treep_literal" && child.attrs.role === "name" && child.attrs.stringValue) name += child.textContent;
    if (child.type.name === TEXT_BLOCK) child.forEach(text => {
      if (text.isText && text.marks.some(mark => mark.type.name === key(`${concept.key}/name`))) name += text.text;
    });
  });
  return name || null;
}

/** Only named definitions are navigation targets; nothing is evaluated. Ambiguous names stay unresolved. */
function pathIndex(doc: PMNode, concepts: Map<string, Concept>) {
  const scopes: { from: number; to: number; bindings: Map<string, number | null> }[] = [];
  const types = new Map([...concepts.values()].map(c => [key(c.key), c]));
  const targets = new Map<string, number | null>();
  const add = (name: string, pos: number) => targets.set(name, targets.has(name) && targets.get(name) !== pos ? null : pos);
  function visit(parent: PMNode, start: number, scope: string[], local = false) {
    parent.forEach((node, offset) => {
      const pos = start + offset, concept = types.get(node.type.name);
      let nested = scope;
      if (concept?.key === "treep:let") {
        const bindings = new Map<string, number | null>();
        node.forEach((list, listOffset) => {
          if (list.attrs.role !== "bindings") return;
          list.forEach((binding, offset) => {
            const descriptor = types.get(binding.type.name);
            const name = descriptor?.key === "treep:binding" ? nameOf(binding, descriptor) : null;
            if (name) bindings.set(name, bindings.has(name) ? null : pos + 2 + listOffset + offset);
          });
        });
        node.forEach((body, offset) => {
          if (body.attrs.role === "body") scopes.push({ from: pos + 2 + offset, to: pos + offset + body.nodeSize, bindings });
        });
      }
      if (concept && !(local && concept.key === "treep:binding") && ["treep:define-language", "treep:concept", "treep:binding", "treep:attribute", "treep:containment", "treep:reference"].includes(concept.key)) {
        const name = nameOf(node, concept);
        if (name) {
          nested = [...scope, name];
          for (let i = 0; i < nested.length; i++) {
            // Feature paths need their concept, rather than a bare feature name.
            if (i === nested.length - 1 && ["treep:attribute", "treep:containment", "treep:reference"].includes(concept.key)) continue;
            add(nested.slice(i).join(":"), pos);
          }
        }
      }
      if (!node.isLeaf) visit(node, pos + 1, nested, local || concept?.key === "treep:let");
    });
  }
  visit(doc, 0, []);
  return { targets, scopes };
}

export function pathTargets(doc: PMNode, concepts: Map<string, Concept>): Map<string, number | null> {
  return pathIndex(doc, concepts).targets;
}

export function registerPaths(registry: Registry) {
  registry.register(new PathBlock(), new PathLink()).configureReferences("treep", {
    editModes: ["text"], defaultEditMode: "text",
    localTarget(reference) {
      const target = reference.targetId?.match(/^treep-node:(\d+)$/);
      return target ? Number(target[1]) : null;
    },
  }, "path");
}

/** Keep the entire value linked, including text retyped after deleting it all. */
export function pathLinks(doc: PMNode, concepts: Map<string, Concept>): PMNode {
  const { targets, scopes } = pathIndex(doc, concepts), mark = doc.type.schema.marks[PATH_MARK];
  function visit(node: PMNode, pos: number): PMNode {
    if (node.type.name === PATH_NODE) {
      const text = node.textContent;
      let target = targets.get(text);
      for (const scope of scopes)
        if (pos >= scope.from && pos < scope.to && scope.bindings.has(text)) target = scope.bindings.get(text);
      const targetId = target != null ? `treep-node:${target}` : null;
      const content = text ? node.type.schema.text(text, [mark.create({ targetId })]) : undefined;
      const next = node.type.create(node.attrs, content, node.marks);
      return next.eq(node) ? node : next;
    }
    if (node.isLeaf) return node;
    const children: PMNode[] = []; let changed = false;
    node.forEach((child, offset) => { const next = visit(child, pos + 1 + offset); children.push(next); changed ||= next !== child; });
    return changed ? node.type.create(node.attrs, children, node.marks) : node;
  }
  return visit(doc, -1);
}

export function pathLinksPlugin(concepts: Map<string, Concept>): Plugin {
  return new Plugin({ appendTransaction(transactions, _old, state) {
    if (!transactions.some(tr => tr.docChanged)) return null;
    const linked = pathLinks(state.doc, concepts);
    if (linked === state.doc) return null;
    const tr = state.tr;
    linked.descendants((node, pos) => {
      if (node.type.name !== PATH_NODE || !node.content.size) return;
      const mark = node.firstChild!.marks.find(m => m.type.name === PATH_MARK)!;
      tr.addMark(pos + 1, pos + node.nodeSize - 1, mark);
      return false;
    });
    return tr.docChanged ? tr : null;
  } });
}

export function pathValue(schema: Schema, text: string, role: string | null): PMNode {
  return schema.nodes[PATH_NODE].create({ role }, text ? schema.text(text) : undefined);
}
export function pathSource(node: PMNode): string {
  const result = parsePath(node.textContent);
  if (!result.ok) throw new Error(`Parse error in ${node.attrs.role ?? "path"}: ${result.error}`);
  return `~${node.textContent}`;
}
