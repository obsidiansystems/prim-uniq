# Revision history for prim-uniq

## Unreleased

* Support `some` 1.1, which gave `GEq` and `GCompare` the superclasses `EqP`
  and `OrdP`. `Tag` has instances for both. Builds against `some` 1.0 are
  unaffected.
* Allow `dependent-sum` 0.8, the release that moves to `some` 1.1.

## 0.2 - 2020-04-11

* Update for dependent-sum 0.7. (Support GHC 8.8.)
* `dependent-sum` dropped the `(:=)` type. Use `(:~:)` instead.
* Fix a minor strictness issue (#1).
