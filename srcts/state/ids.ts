// The ids of what packages define, as the dock's state holds them: plain
// objects of a package and an id, since the state is JSON.
// The code of the state has no `core` to make an Id of one, so it compares an
// id by its two fields.
// Core's isIdRecord() checks such an id and its idText() names one, from
// @blockr/core/ids, which keeps no table of ids.

// Whether two ids name the same, by their packages and their ids, so that one
// that JSON gave matches the Id that core makes of the same pair.
export function sameId(a: { readonly package: string; readonly id: string }, b: { readonly package: string; readonly id: string }): boolean {
  return a.package === b.package && a.id === b.id;
}
