Here are the main bugs in the Clojure port:

1. **`collect` returns `nil` when there is nothing to merge**
   ```clojure
   (cond
     (not (string/blank? ele)) ...
     (seq sub) ...)
   ```
   If both `ele` is blank and `sub` is empty, `cond` falls through to `nil`. It should return `atoms` unchanged, like the TypeScript version does when `name` and `sub` are both empty.

2. **`collect` merges only `ele` *or* `sub`, never both**
   The TypeScript `merge` has two independent `if`s:
   ```typescript
   if (name.length > 0) { ... }
   if (sub) { ... }
   ```
   The Clojure `cond` picks only one branch. If a sub-formula `sub` is non-empty and a new atom `ele` starts, the sub-formula is discarded.

3. **Wrong formula when merging a sub-map**
   ```clojure
   (update ret k + (get ret k 0) (* v factor))
   ```
   This adds the existing value **twice** (once via `update`, once via `(get ret k 0)`). It should be:
   ```clojure
   (update ret k (fnil + 0) (* v factor))
   ```

4. **`parse` does not return the remaining characters after `)`**
   The TypeScript version returns `[atoms, index]` so the caller can skip past the closing `)`. The Clojure version returns only `{:atoms ...}`, so after a recursive call for `(`, the outer loop re-parses from inside the parentheses instead of after the `)`.

5. **Recursive `parse` result is used as top-level `atoms` instead of `sub`**
   ```clojure
   (let [{:keys [atoms sub]} (parse more)]
     (recur more 0 "" atoms sub))
   ```
   The recursive result should become the new `sub` (the parenthesized group waiting for its multiplier). Instead, it replaces the top-level `atoms` and `sub` is set to `{}`.

6. **Missing final formatting / sorting**
   The TypeScript `countOfAtoms` sorts atom names alphabetically and omits the count when it is `1`. The Clojure `count-atoms` currently returns a raw map.

A corrected `collect` would look like:

```clojure
(defn collect [atoms sub ele cnt]
  (let [factor (if (zero? cnt) 1 cnt)
        atoms  (if (string/blank? ele)
                 atoms
                 (update atoms ele (fnil + 0) factor))]
    (reduce (fn [ret [k v]]
              (update ret k (fnil + 0) (* v factor)))
            atoms
            sub)))
```
