// A check of whether a Json value is an array, which TypeScript takes to narrow
// the value's type.
// Core's isObject() of `@blockr/core/util` checks whether a value is an object.

import type { Json } from "@blockr/core";

// Whether a value is an array, as Array.isArray() says, which TypeScript does
// not take to narrow a readonly array.
export function isList(value: Json | undefined): value is readonly Json[] {
  return Array.isArray(value);
}
