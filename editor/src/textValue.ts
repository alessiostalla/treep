import { BlockKind } from "@rich-code/core";
import type { ParseResult } from "@rich-code/core";
import type { Node as PMNode } from "prosemirror-model";
import type { Value } from "./model";
import { formatMultiplicity, parseMultiplicity } from "./multiplicity";

export const TEXT_VALUE_NODE = "treep_text_value";
export const INLINE_TEXT_VALUE_NODE = "treep_inline_text_value";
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

/** Treep owns the syntax rules; rich-code-editor owns diagnostic rendering. */
export function parseTextValue(syntax: string, text: string): ParseResult {
  if (syntax !== "multiplicity") return { ok: false, error: `Unknown editor syntax: ${syntax}` };
  return parseMultiplicity(text);
}

export function textValueError(syntax: string, text: string): string | null {
  const result = parseTextValue(syntax, text);
  return result.ok ? null : result.error;
}

export class TextValueBlock extends BlockKind {
  readonly name: string = TEXT_VALUE_NODE;
  title = "Editor text value";
  presentation: "code" | "plain" = "code";
  content = "inline*";
  attrs = {
    role: { default: null }, syntax: { default: "multiplicity" },
    target: { default: "treep:multiplicity" }, original: { default: null },
  };
  parse(text: string, node: PMNode) { return parseTextValue(node.attrs.syntax, text); }
  label(node: PMNode) {
    return { text: node.attrs.role ?? node.attrs.syntax };
  }
  extract(node: PMNode) {
    return { concept: "editor:text-value", syntax: node.attrs.syntax, text: node.textContent,
      target: node.attrs.target, original: node.attrs.original,
      error: textValueError(node.attrs.syntax, node.textContent) };
  }
}

/** A feature value edited directly in its owner's text, without a value block. */
export class InlineTextValue extends TextValueBlock {
  readonly name = INLINE_TEXT_VALUE_NODE;
  inline = true;
  presentation = "plain" as const;
  labelVisible = false;
  elide(node: PMNode) {
    if (node.attrs.syntax !== "multiplicity") return false;
    const parsed = parseMultiplicity(node.textContent);
    return parsed.ok && parsed.value.min === 1n && parsed.value.max === 1n;
  }
}

export function textValueSource(node: PMNode): string {
  const error = textValueError(node.attrs.syntax, node.textContent);
  if (error) throw new Error(`Parse error in ${node.attrs.role ?? node.attrs.syntax}: ${error}`);
  return `(editor:text-value syntax:${quoteText(node.attrs.syntax)} text:${quoteText(node.textContent)}` +
    (node.attrs.target ? ` target:${quoteText(node.attrs.target)}` : "") +
    (node.attrs.original ? ` original:${retainedSource(node.attrs.original)}` : "") + ")";
}
