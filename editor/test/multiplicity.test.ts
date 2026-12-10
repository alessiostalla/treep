import { describe, expect, it } from "vitest";
import { formatMultiplicity, parseMultiplicity } from "../src/multiplicity";

describe("multiplicity text syntax", () => {
  it.each([
    [0n, 1n, "?"], [1n, 1n, "{1, 1}"], [0n, null, "*"], [1n, null, "+"],
    [2n, 5n, "{2, 5}"], [0n, 0n, "{0, 0}"], [3n, null, "{3, nil}"],
    [9007199254740993n, null, "{9007199254740993, nil}"],
  ] as const)("formats (%s, %s) as %s and parses it back", (min, max, text) => {
    expect(formatMultiplicity({ min, max })).toBe(text);
    expect(parseMultiplicity(text)).toEqual({ ok: true, value: { min, max } });
  });
  it("accepts whitespace and keeps arbitrary-sized integer bounds exact", () => {
    expect(parseMultiplicity(" { 2 , 9007199254740993 } ")).toEqual({ ok: true, value: { min: 2n, max: 9007199254740993n } });
  });
  it.each(["", "nil", "#f", "Optional", "0 1", "{1}", "{3, 2}", "{-1, 2}", "{1.5, 2}", "1", "1++", "2+ trailing"])("flags %j as a parse error", text => {
    expect(parseMultiplicity(text).ok).toBe(false);
  });
});
