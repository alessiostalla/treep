import type { ParseResult } from "@rich-code/core";

export interface Multiplicity { min: bigint; max: bigint | null }
export type MultiplicityParseResult = ParseResult<Multiplicity>;

const grammar = 'Expected optional, mandatory, multiple, {m, n}, or m+ (nonnegative integer bounds).';

export function parseMultiplicity(text: string): MultiplicityParseResult {
  const source = text.trim();
  if (source === "optional") return { ok: true, value: { min: 0n, max: 1n } };
  if (source === "mandatory") return { ok: true, value: { min: 1n, max: 1n } };
  if (source === "multiple") return { ok: true, value: { min: 0n, max: null } };
  const finite = /^\{\s*(\d+)\s*,\s*(\d+)\s*\}$/.exec(source);
  if (finite) {
    const min = BigInt(finite[1]), max = BigInt(finite[2]);
    if (max < min) return { ok: false, error: "The maximum must be at least the minimum." };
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
  if (min === 0n && max === 1n) return "optional";
  if (min === 1n && max === 1n) return "mandatory";
  if (min === 0n && max === null) return "multiple";
  return max === null ? `${min}+` : `{${min}, ${max}}`;
}
