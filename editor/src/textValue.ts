import { BlockKind } from "@rich-code/core";
import type { Node as PMNode } from "prosemirror-model";
import type { Value } from "./model";
import { formatMultiplicity, parseMultiplicity } from "./multiplicity";

export const TEXT_VALUE_NODE = "treep_text_value";
export const quoteText = (text: string) => `"${text.replace(/\\/g, "\\\\").replace(/"/g, '\\"')}"`;
export const unquoteText = (text: string) => text.slice(1, -1).replace(/\\(.)/gs, "$1");

/** Serialize retained source data without projecting it or interpreting text. */
export function retainedSource(value: Value): string {
  if (value.kind === "literal") return value.source;
  if (value.kind === "list") return `[${value.items.map(retainedSource).join(" ")}]`;
  const name = value.concept.startsWith("treep:") ? value.concept.slice(6) : value.concept;
  return `(${name}${value.features.map(feature => ` ${feature.name}:${retainedSource(feature.value)}`).join("")})`;
}

export function formatTextValue(syntax: string, original: Value): string {
  if (syntax !== "multiplicity" || original.kind !== "form") return retainedSource(original);
  const min = original.features.find(feature => feature.name === "min")?.value;
  const max = original.features.find(feature => feature.name === "max")?.value;
  const integer = (value: Value | undefined) => value?.kind === "literal" && /^\d+$/.test(value.source)
    ? BigInt(value.source) : undefined;
  const minimum = integer(min), maximum = max === undefined ? null : integer(max);
  if (minimum === undefined || maximum === undefined) return retainedSource(original);
  try { return formatMultiplicity({ min: minimum, max: maximum }); }
  catch { return maximum === null ? `${minimum}+` : `{${minimum}, ${maximum}}`; }
}

export function textValueError(syntax: string, text: string): string | null {
  if (syntax !== "multiplicity") return `Unknown editor syntax: ${syntax}`;
  const result = parseMultiplicity(text);
  return result.ok ? null : result.error;
}

export class TextValueBlock extends BlockKind {
  readonly name = TEXT_VALUE_NODE;
  title = "Editor text value";
  content = "inline*";
  attrs = {
    role: { default: null }, syntax: { default: "multiplicity" },
    target: { default: "treep:multiplicity" }, original: { default: null },
  };
  label(node: PMNode) {
    const error = textValueError(node.attrs.syntax, node.textContent);
    return error
      ? { text: `${node.attrs.role ?? node.attrs.syntax} · Parse error: ${error}`, className: "treep-text-error-label" }
      : { text: node.attrs.role ?? node.attrs.syntax, title: "Editor-only text value; Treep substitution is deferred." };
  }
  extract(node: PMNode) {
    return { concept: "editor:text-value", syntax: node.attrs.syntax, text: node.textContent,
      target: node.attrs.target, original: node.attrs.original,
      error: textValueError(node.attrs.syntax, node.textContent) };
  }
}

export function textValueSource(node: PMNode): string {
  const error = textValueError(node.attrs.syntax, node.textContent);
  if (error) throw new Error(`Parse error in ${node.attrs.role ?? node.attrs.syntax}: ${error}`);
  return `(editor:text-value syntax:${quoteText(node.attrs.syntax)} text:${quoteText(node.textContent)}` +
    (node.attrs.target ? ` target:${quoteText(node.attrs.target)}` : "") +
    (node.attrs.original ? ` original:${retainedSource(node.attrs.original)}` : "") + ")";
}
