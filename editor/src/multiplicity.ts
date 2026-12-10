import type { ParseResult } from "@rich-code/core";

export interface Multiplicity { min: bigint; max: bigint | null }
export type MultiplicityParseResult = ParseResult<Multiplicity>;

const grammar = 'Expected ?, *, +, or {m, n} (nonnegative integer bounds; nil for no maximum).';

export function parseMultiplicity(text: string): MultiplicityParseResult {
  const source = text.trim();
  if (source === "?" || source === "optional") return { ok: true, value: { min: 0n, max: 1n } };
  if (source === "mandatory") return { ok: true, value: { min: 1n, max: 1n } };
  if (source === "*" || source === "multiple") return { ok: true, value: { min: 0n, max: null } };
  if (source === "+") return { ok: true, value: { min: 1n, max: null } };
  const finite = /^\{\s*(\d+)\s*,\s*(\d+|nil)\s*\}$/.exec(source);
  if (finite) {
    const min = BigInt(finite[1]), max = finite[2] === "nil" ? null : BigInt(finite[2]);
    if (max !== null && max < min) return { ok: false, error: "The maximum must be at least the minimum." };
    return { ok: true, value: { min, max } };
  }
  const unbounded = /^(\d+)\s*\+$/.exec(source);
  if (unbounded) return { ok: true, value: { min: BigInt(unbounded[1]), max: null } };
  return { ok: false, error: grammar };
}

export function formatMultiplicity(value: Multiplicity): string {
  const { min, max } = value;
  if (min < 0n || (max !== null && (max < 0n || max < min)))
    throw new Error("Multiplicity bounds must be nonnegative and the maximum must be at least the minimum.");
  if (min === 0n && max === 1n) return "?";
  if (min === 0n && max === null) return "*";
  if (min === 1n && max === null) return "+";
  return `{${min}, ${max === null ? "nil" : max}}`;
}

/** Upgrade the old editor spellings while preserving invalid and other user text. */
export function upgradeMultiplicityText(text: string): string {
  const trimmed = text.trim();
  if (!/^(optional|mandatory|multiple|\d+\s*\+)$/.test(trimmed)) return text;
  const parsed = parseMultiplicity(text);
  return parsed.ok ? text.replace(trimmed, formatMultiplicity(parsed.value)) : text;
}
