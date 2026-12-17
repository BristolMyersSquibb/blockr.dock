// A check of whether a Json value is an array, for TypeScript to narrow the
// value's type.

import type { Json } from "@blockr/core";

// Whether a value is an array, as Array.isArray() says, which TypeScript does
// not take to narrow a readonly array.
export function isList(value: Json | undefined): value is readonly Json[] {
  return Array.isArray(value);
}
