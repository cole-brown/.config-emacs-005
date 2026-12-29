# `imp` code review

The feature branch for this work is `feature/imp-simplification`.

Reviewed on 2026-12-28 at commit `173a792`. The review covers
[`source/core/packages/imp/*.el`](../../source/core/packages/imp/),
how [init.el](../../init.el) uses the package, and the recent path refactoring
in `287fdbc^..e218b8e`.

**Reduce `imp` to a small amount of syntax for loading files, a runtime path
resolver, and optional startup instrumentation.** Emacs already provides most
of the remaining functionality.

The current implementation is 6,074 lines across 17 files. A substantial
portion implements abstractions that init barely uses. The recent
[`path.el`](../../source/core/packages/imp/path.el) refactoring is a good model
for the rest of the package.

The design goals are to use only standard Elisp shipped with Emacs 30.2, do
little work during macro expansion, and make it easy to stop using `imp`.
Ideally, a user can replace each macro with its expansion and then replace
the remaining value-producing `imp` functions with their results or equivalent
standard Elisp expressions.

## 1. How init actually uses `imp`

[init.el](../../init.el#L42) loads `imp`, registers the `user` root, and wraps
most of startup in [`imp-timing`](../../init.el#L98). It loads the package
configuration, the namespaced libraries, the external `secret.d` init, and
user configuration. The namespaced libraries register their own roots and
load files in dependency order.

I traced the declarations reachable from `init.el`, reading the Elisp forms
so that commented-out declarations were excluded.

| Usage                                                         | Occurrences |
|---------------------------------------------------------------|------------:|
| `(imp user:/...)` and other registered roots, without options |          84 |
| `(imp ./...)` without options                                 |          34 |
| `imp` with `:root` and `:path`                                |           2 |
| `imp` with just `:path`                                       |           2 |
| `imp` with `:after`                                           |           3 |
| **Total `imp` declarations**                                  |     **125** |
| `imp-provide`                                                 |         100 |
| `imp-provide-from-root`                                       |          23 |
| `imp-feature-assert`                                          |          78 |
| `imp-path-root-set`                                           |          16 |
| `imp-timing`                                                  |          18 |
| `imp-eval-after`                                              |           1 |
| `imp-provided?`                                               |           1 |

These are static call-site counts, including deferred code. They exclude
`imp`'s own implementation and the contents of the external `secret.d`
configuration.

**118 of 125 declarations (94%) take no arguments beyond the feature name.**

### Keyword usage

| Keyword                  |                     Usage | Recommendation      |
|--------------------------|--------------------------:|---------------------|
| `:path`                  |                         4 | Keep                |
| `:root`                  |                         2 | Keep                |
| `:after`                 |            3 declarations | Keep                |
| `:mux`                   |    External configuration | Keep and simplify   |
| `:optional`              |    External configuration | Keep                |
| `:error`                 |                         0 | Remove              |
| `:if`                    |                         0 | Keep                |
| `:when`                  |                         0 | Keep                |
| `:unless`                |                         0 | Keep                |
| `:requires`              |                         0 | Remove              |
| `:disabled`              |                         0 | Keep                |
| `:multiplex`             |      0 in checked-in init | Prefer one spelling |
| `:stats` / `:statistics` | Incomplete implementation | Remove              |

Commit `b8720ed` confirms that the external `secret.d` init uses multiplexing.
The [caller-relative mux test](../../source/core/packages/imp/test/path-callers.el#L236)
exercises that use with `:optional`. Preserve this behavior despite its absence
from the checked-in declarations.

### Loading a file and providing a feature are separate operations

For example, [init.el](../../init.el#L261) loads the undo configuration with
the following declaration.

```elisp
(imp user:/config/undo)
```

The [loaded file](../../source/user/config/undo.el#L157) ends with a different
feature name.

```elisp
(imp-provide user config undo-tree)
```

Similarly, `dlv:/+display` provides `dlv:/display`, and
`user:/config/emacs/custom` doesn't provide a feature at all.

This supports the recent decision to remove `imp-require`. Retain explicit
loading, avoid automatically skipping provided features, and avoid requiring
the loaded file to provide the name used to locate it.

## 2. The main architectural problems

### A. The argument parser is disproportionately complicated

The implementation spans `load.el`, `parser.el`, `list.el`, and `settings.el`.
A declaration currently travels through roughly the following sequence.

```text
imp
├── imp-parser-normalize-keywords
│   ├── imp-parser-unalias-keywords
│   ├── imp-parser-normalize-plist
│   │   ├── imp-parser-split-list
│   │   ├── dynamically discovered normalizer
│   │   └── imp-parser-merge-keys
│   └── imp-parser-sort-keywords
└── imp-parser-process-keywords
    └── dynamically discovered handler
        └── imp-parser-handle-state
            └── imp-parser-process-keywords
                └── ...
                    └── imp-parser-load
                        └── imp--load
```

This is effectively a miniature extensible `use-package` implementation.
Finding the implementation of a keyword requires understanding dynamically
constructed function names, aliases, normalization conventions, processing
order, merging rules and state propagation.

#### Proposed parser

Require exactly one explicit value per keyword. Start with a single pass
over the keyword/value pairs in `load.el`, using `pcase` to handle each
keyword. Keep the common case unchanged.

```elisp
(imp user:/config/undo)
```

Write flags with an explicit value, including `:root t`, `:optional t` and
`:disabled t`. Both [`namespaced`](../../init.el#L139) and
[`secret.d`](../../init.el#L221) currently use bare `:root`. Use `:root t`
to register the first segment of the feature name as the root.

```elisp
(imp namespaced
  :root t
  :path (imp-path user-emacs-directory
                  "source/core/packages/namespaced/init.el"))
```

Make adding or removing a keyword a local change. Keep its syntax checks
and handling together in one branch, with a matching docstring entry and
focused tests. Avoid a separate keyword registry, configurable processing
order, and handler names constructed at runtime.

During expansion, check the syntax and emit code. Leave caller expressions,
root lookup and file access until runtime. Report unknown keywords and
missing values directly, distinguishing an omitted value from an explicit
`nil`. Reject duplicate `:root` and `:path` values with a clear error. Preserve
the repeated `:after` declarations in
[Zenburn](../../source/user/config/theme/zenburn/init.el#L86), where both
dependencies must load.

#### Documentation and migration

Update the `imp` docstring, examples, callers and tests alongside the parser.
Check each retained keyword against the implementation and correct any
discrepancies. In particular, document when guards run relative to `:after`
and what each explicit value means. The current parser has several corner
cases to address.

- Repeating `:root` produces a `wrong-type-argument sequencep` error.
- `:requires` silently skips the declaration despite documenting assertion-like behavior.
- `:if` is processed before `:after`, although the documentation says `:after` delays all other effects.
- The `:stats` alias exists despite its implementation being commented out.
- `:path root` means something different from evaluating a variable named `root`.

Use the [keyword usage table](#keyword-usage) to decide which cases to
retain and test. Include the external `secret.d` configuration in the
migration plan because its mux declaration may still use a bare `:optional`.

### B. The feature tree duplicates Emacs's feature registry

**Decision.** Remove `imp-features` and `tree.el`. Use Emacs's `provide` and
`featurep` as the sole way to register and check features. Keep `imp-roots`
for path resolution.

[`tree.el`](../../source/core/packages/imp/tree.el),
[`feature.el`](../../source/core/packages/imp/feature.el) and
[`provide.el`](../../source/core/packages/imp/provide.el) maintain two
representations of provided features, `imp-features` and Emacs's `features`.
Every normal `imp-provide` updates both.

The tree requires its own construction, validation, traversal, insertion,
deletion, debugging and mapping operations. It also introduces semantics that
differ from Emacs. I reproduced the following with a registered `example` root
and an initially empty tree.

```elisp
(imp-provide example child)

(imp-feature? 'example)  ; => t
(featurep 'example)      ; => nil
(imp-feature-count)      ; => 2
```

A parent node exists merely because a descendant was provided. The count
includes intermediate nodes. Consequently, an assertion that a package has
finished loading can succeed before its root feature has actually been
provided.

I checked the 78 dependency assertions against the explicit provides
encountered in the static init traversal. All had a corresponding earlier
explicit provide. I found no need for implicit parent availability in the
checked-in configuration.

During implementation, replace the
[imp-only assertion test](../../source/core/packages/imp/test/feature.el#L23)
with a regression test for exact feature checks. After providing
`example:/child`, an assertion for the child should pass. An assertion for
`example` should fail until the parent is explicitly provided.

If a hierarchical feature browser becomes useful, derive the hierarchy from
feature names when displaying it. Maintaining it during every startup is
unnecessary.

### C. Feature normalization does too many different jobs

**Decision.** Simplify feature handling around the forms used by the
checked-in init. A feature has one literal Emacs symbol as its name.
Registering a root changes where `imp` looks for files. It should never
change which symbol `provide` registers or `featurep` checks.

The same [normalization machinery](../../source/core/packages/imp/feature.el#L106)
handles all of the following.

- Flattening arbitrary nested lists.
- Removing quotation.
- Converting symbols and strings.
- Removing punctuation and whitespace.
- Splitting names into segments.
- Detecting registered roots.
- Reconstructing normalized symbols.
- Producing display names.
- Constructing feature-tree keys.

This makes feature identity dependent on runtime state. I confirmed that
`(imp-feature-normalize 'example:/child)` can return either `example:/child`
or `example/child` depending on whether `example` has a registered root.

#### What init actually needs

| Operation                    | Observed usage                                                                          | Proposed handling                                                                                                |
|------------------------------|-----------------------------------------------------------------------------------------|------------------------------------------------------------------------------------------------------------------|
| Load a file                  | 89 rooted symbols, 24 `./` symbols, 10 `"./…"` strings and 2 plain symbols with `:path` | Interpret these forms in the path resolver. Preserve the file's own choice of provided feature.                  |
| Check a dependency           | All 78 `imp-feature-assert` calls pass one quoted symbol                                | Pass the symbol directly to `featurep`.                                                                          |
| Provide a feature            | 28 `imp-provide` calls pass one symbol and 72 pass two to four literal segments         | Keep single symbols verbatim. Convert the multi-argument calls to their existing feature names during migration. |
| Derive a feature from a file | All 23 `imp-provide-from-root` calls use `user`                                         | Build `user:/…` from the root and relative filename without the extension.                                       |

Check the resulting names before migrating the multi-argument calls.
For example, [`(imp-provide buffer region)`](../../source/core/packages/namespaced/buffer/region.el#L157)
provides `buffer:/region`. With the roots registered by the checked-in init,
[`(imp-provide art box)`](../../source/user/art/box.el#L562) provides
`art/box` because `art` has no registered root. Inserting `:/` everywhere
would silently rename that feature.

Handle the remaining special cases at their callers. Use `(featurep 'dlv)`
for [Taskspace's `(imp-provided? :dlv)`](../../source/user/packages/taskspace/group.el#L357).
Removing the redundant `imp-timing` wrappers in
[Namespaced](../../source/core/packages/namespaced/init.el#L27) and
[Org](../../source/user/mode/org/init.el#L24) also eliminates the special
timing labels `:namespaced` and `'(user mode org)`.

Once those callers are migrated, drop recursive flattening, automatic
unquoting and punctuation stripping. Reject unsupported syntax explicitly
so distinct names stay distinct.

### D. `imp-provide` is surprisingly dynamic

**Decision.** Delete `imp-provide` and `imp--provide-parse`. Use Emacs's
`provide` directly for literal feature names. Keep `imp-provide-from-root`
for files that derive their feature name from their location.

[`imp--provide-parse`](../../source/core/packages/imp/provide.el#L34) checks
whether symbols are bound, retrieves variable values, calls functions and
evaluates arbitrary forms. I reproduced this behavior.

```elisp
(defvar example-feature 'something-else)

(imp-provide example-feature)
;; => something-else
```

This happens at runtime. A declaration's meaning can change when an unrelated
package defines a variable.

Migrate all 100 calls in the checked-in init chain and the calls in `imp`
itself before deleting the macro. Preserve the exact feature names identified
in section 2.C, including the distinction between `:/` and `/`.

| Current declaration | Replacement |
|---|---|
| `(imp-provide taskspace)` | `(provide 'taskspace)` |
| `(imp-provide user config undo-tree)` | `(provide 'user:/config/undo-tree)` |
| `(imp-provide art box)` | `(provide 'art/box)` |

Have `imp-provide-from-root` expand directly to `provide` with a runtime
function that computes the feature name. For example, the proposed expansion
of `(imp-provide-from-root user)` is

```elisp
(provide (imp-feature-from-file 'user load-file-name))
```

That leaves a single value-producing function to replace when removing `imp`.

### E. There are two dependency-delay implementations

[`imp--after` and `imp--after-once`](../../source/core/packages/imp/load.el#L465)
and [`imp-eval-after`](../../source/core/packages/imp/package.el#L95) support
overlapping combinations of `:and`, `:all`, `:or`, and `:any`, with different
expansion strategies and execution semantics.

The actual usage is considerably simpler. In
[buffer/init.el](../../source/core/packages/namespaced/buffer/init.el#L69),
the current declaration is as follows.

```elisp
(imp buffer:/line-hydra
  :after hydra)
```

It could use the standard Elisp form directly.

```elisp
(with-eval-after-load 'hydra
  (imp buffer:/line-hydra))
```

The two declarations in
[zenburn/init.el](../../source/user/config/theme/zenburn/init.el#L86)
could share a pair of guards.

```elisp
(with-eval-after-load 'org
  (with-eval-after-load 'zenburn-theme
    (imp user:/config/theme/zenburn/org-mode)
    (imp user:/config/theme/zenburn/whitespace)))
```

The single `imp-eval-after` in
[completion.el](../../source/user/config/completion.el#L735) could use the
same pattern for `embark` and `which-key`.

This eliminates an entire subsystem and makes the execution order immediately
recognizable to an Elisp developer. The existing tests for compound alternatives
demonstrate functionality this change would intentionally give up. I found no
checked-in init caller requiring those alternatives.

## 3. Macro expansion and making `imp` removable

The recent path changes established a good boundary between syntax processing
and execution. Extend that principle with a second requirement.

> A macro expansion should expose the operation being performed. Remaining
> `imp` functions should preferably compute values that can be replaced
> independently.

### Current state

| Macro | Expansion quality |
|---|---|
| `imp-path` | Excellent. Standard Elisp expansion. |
| `imp-path-join` | Excellent. Standard Elisp expansion. |
| `imp` | Runtime evaluation is mostly well deferred, but the resulting operation remains hidden behind `imp--load`. |
| `imp-provide` | Large expansion with parsing, normalization and registry mutation. |
| `imp-provide-from-root` | Runtime resolution is appropriate, but tree maintenance complicates the expansion. |
| `imp-unprovide` | Complex mutation of two registries. |
| `imp-eval-after` | Consults feature availability during byte compilation. |
| `imp-timing` | Duplicates the entire body in its expansion. |
| `imp-ignore-errors` | Good, small expansion using standard Elisp. |
| Tree and alist macros | Unnecessary mutation abstractions with indirect evaluation. |
| `imp-test-load` | Resolves the current directory during macro expansion. |

### What to aim for

Today, `(imp user:/config/undo)` expands to the following call.

```elisp
(imp--load 'user/config/undo)
```

Replacing `imp--load` with its result would remove the operation that actually
loads the file. Aim for an expansion shaped like this instead.

```elisp
(load (imp-resolve-file 'user:/config/undo)
      nil 'nomessage 'nosuffix)
```

Here the proposed `imp-resolve-file` would return the actual located filename,
including its suffix. The `load` operation remains visible, and the custom
function computes a replaceable value.

An eventual migration for a configuration that loads this source file
explicitly could look like this.

```elisp
(load (expand-file-name "source/user/config/undo.el"
                        user-emacs-directory)
      nil 'nomessage 'nosuffix)
```

For caller-relative files, `(imp ./types)` could eventually become the
following form.

```elisp
(load (expand-file-name "types"
                        (file-name-directory load-file-name))
      nil 'nomessage)
```

These examples illustrate the desired shape. A complete implementation would
need to preserve the existing suffix selection, optional-file behavior, root
registration order, and timing. Avoid producing permanently expanded absolute
paths tied to one machine. This configuration supports Linux and Windows.

### What should happen during expansion?

| Operation | Expansion | Runtime |
|---|:---:|:---:|
| Validate argument syntax | ✓ | |
| Reject duplicate keywords | ✓ | |
| Convert literal symbols to strings | ✓ | |
| Join literal segments | ✓ | |
| Generate standard Elisp forms | ✓ | |
| Evaluate caller expressions | | ✓ |
| Consult `imp-roots` | | ✓ |
| Consult `features` | | ✓ |
| Resolve current filename | | ✓ |
| Consult filesystem or filename handlers | | ✓ |
| Register roots | | ✓ |
| Load files | | ✓ |
| Record timing | | ✓ |

The current `imp` macro already achieves much of the expansion/runtime
separation. Its remaining problem is primarily the amount of machinery needed
to generate a very small expansion.

## 4. Timing deserves separate treatment

At 1,116 lines, [timing.el](../../source/core/packages/imp/timing.el) is the
largest file. Retain the timing functionality. The recent commits improving
the statistics buffer, highlighting, deferred package reporting and failure
summary suggest that this is actively useful.

Separate three responsibilities.

1. Measuring an operation.
2. Recording its result.
3. Rendering the statistics buffer.

### Confirmed issue — duplicated macro bodies

[`imp-timing`](../../source/core/packages/imp/timing.el#L494) effectively
expands into the following structure.

```elisp
(if timing-enabled
    (prog1
        (let (...)
          BODY)
      ...)
  BODY)
```

I tested this with a counting macro inside `imp-timing`. Calling
`macroexpand-all` expanded that nested macro **twice**.

The runtime body executes once, but the compiler and recursive macro expander
see two copies. This is particularly significant because almost the entire
`init.el` is inside one `imp-timing` form.

Make the macro emit its body exactly once.

### Confirmed issue — timing state isn't restored correctly

`imp--timing-feature-current` is assigned using `setq`, then cleared after
the body finishes. I reproduced both of these cases.

- Finishing a nested timing operation clears the parent's current feature.
- Signaling an error inside a timed operation leaves the failed feature set.

The latter can interfere with the final summary timer, which waits for the
current feature to become nil.

Dynamic binding with `let` and appropriate `unwind-protect` cleanup would
make the lifetime of timing state much easier to reason about.

### Other simplifications

- Replace `range-uncompress` with `number-sequence`.
- Replace the custom font-lock keyword constructor with ordinary font-lock entries.
- Remove commented-out statistics implementations.
- Remove skip reporting for already-provided features if that behavior remains unsupported.
- Remove redundant inner `imp-timing` wrappers where the enclosing `imp` load
  already times the file. Keep the [outer startup timer](../../init.el#L98)
  to measure the full init sequence.

Keep the `use-package` integration isolated. Its advice on `display-warning`
and dependency on internal statistics details make it the part most likely to
need maintenance independently of the loader.

## 5. File-by-file review

All files below are in [`source/core/packages/imp/`](../../source/core/packages/imp/).

| File | Lines | Recommendation | Findings |
|---|---:|---|---|
| [debug.el](../../source/core/packages/imp/debug.el) | 208 | **Simplify heavily** | A debug variable, initialization expression, logging function and toggle should suffice. `imp--debug-newline` references the nonexistent `imp-debugging?`. |
| [error.el](../../source/core/packages/imp/error.el) | 54 | **Keep** | The error hierarchy and `imp-ignore-errors` are useful and understandable. Reduce coupling to the output formatter. |
| [feature.el](../../source/core/packages/imp/feature.el) | 419 | **Rewrite** | Use literal feature symbols and `featurep`. Remove tree management, recursive normalization, punctuation filtering and redundant conversions. |
| [fundamental.el](../../source/core/packages/imp/fundamental.el) | 79 | **Delete** | Both string helpers appear unused. The remaining unquote helper becomes unnecessary with literal syntax. |
| [init.el](../../source/core/packages/imp/init.el) | 172 | **Simplify** | Compute the package directory once, load the required files with `dolist`, remove tree documentation and unnecessary dependencies. The fallback error at line 129 has a missing format argument. |
| [list.el](../../source/core/packages/imp/list.el) | 250 | **Delete** | Prefer `alist-get`, `assq`, `setf`, `plist-get` and ordinary list operations. The mutation macros introduce unnecessary `eval` and `set` behavior. |
| [load.el](../../source/core/packages/imp/load.el) | 668 | **Rewrite** | Keep the public declaration and runtime loading semantics. Remove generic keyword dispatch, aliases, sorting, merging, dormant implementations and dependency scheduling. |
| [mux.el](../../source/core/packages/imp/mux.el) | 269 | **Simplify** | Preserve the existing system identifiers and caller-relative lookup. Remove generic expression evaluation and unnecessary configuration of the identifier format. |
| [output.el](../../source/core/packages/imp/output.el) | 171 | **Simplify heavily** | The configurable sink framework, nested caller formatting and calculated prefix alignment seem excessive for two actively used levels. |
| [package.el](../../source/core/packages/imp/package.el) | 202 | **Split responsibilities** | Keep the `use-package` timing integration independently. Replace `imp-eval-after` with standard Elisp at its single caller. |
| [parser.el](../../source/core/packages/imp/parser.el) | 305 | **Delete** | Most of the parser exists to support the generic keyword architecture. Move the few necessary syntax checks into `load.el`. |
| [path.el](../../source/core/packages/imp/path.el) | 550 | **Keep and refine** | Good macro-expansion model. Simplify root storage and feature resolution after removing the feature tree. Fix relative-path matching. |
| [provide.el](../../source/core/packages/imp/provide.el) | 150 | **Rewrite** | Delete `imp-provide` and use `provide` directly. Keep `imp-provide-from-root`. Remove the second registry and broad unprovide behavior. |
| [settings.el](../../source/core/packages/imp/settings.el) | 223 | **Reduce or distribute** | Remove parser customization, unused options, keyword ordering and merge configuration. Keep meaningful user-facing timing and debug settings near their implementations. |
| [test.el](../../source/core/packages/imp/test.el) | 544 | **Delete** | Legacy test loader, outside the startup chain. References removed helpers, contains free variables and resolves paths during expansion. Current ERT tests provide a better approach. |
| [timing.el](../../source/core/packages/imp/timing.el) | 1,116 | **Keep and split** | Preserve the statistics functionality. Simplify instrumentation and rendering, fix nested state management and avoid duplicated macro bodies. |
| [tree.el](../../source/core/packages/imp/tree.el) | 694 | **Delete** | Entire subsystem becomes unnecessary when Emacs owns the feature registry. |

The five files marked for deletion total **1,872 lines**, approximately 31%
of the package. Their remaining necessary functionality is small enough to
absorb into other files after changing the design.

## 6. Additional correctness findings

### `imp-path-relative` treats directory names as regular expressions

[path.el:521](../../source/core/packages/imp/path.el#L521) uses this expression.

```elisp
(replace-regexp-in-string root "" path :fixedcase :literal)
```

The `:literal` argument applies to the replacement string. The search pattern
remains a regular expression. I reproduced the following result.

```elisp
(imp-path-relative "/tmp/a.b" "/tmp/axb/x.el")
;; => "x.el"
```

That should signal an error because the file is outside the requested root.
The search is also unanchored.

Use `string-prefix-p` followed by `string-remove-prefix` on the normalized
directory and filename, preserving the existing containment requirement and
the directory separator at the end of the prefix.

### `imp-unprovide` is overly broad

[provide.el:92](../../source/core/packages/imp/provide.el#L92) removes features
sharing the same root from Emacs's global `features` list.

Some root names overlap with standard Emacs libraries, including `package`
and `color`. Deleting entries from `features` also doesn't undo definitions,
hooks, advice or other effects of loading a file.

I found no active caller. Remove this functionality.

### Several error branches can themselves fail

I found the following during byte compilation and isolated execution.

| Location | Problem |
|---|---|
| [debug.el:116](../../source/core/packages/imp/debug.el#L116) | Incorrect variable name `imp-debugging?`. |
| [init.el:129](../../source/core/packages/imp/init.el#L129) | Missing argument for `%s`. |
| [list.el:160,204](../../source/core/packages/imp/list.el#L160) | Uses `typeof` instead of `type-of`. |
| [tree.el:384,558](../../source/core/packages/imp/tree.el#L384) | Same `typeof` problem. |
| [load.el:334](../../source/core/packages/imp/load.el#L334) | Invalid mux arguments can produce `void-function which-function`. |
| [mux.el:101](../../source/core/packages/imp/mux.el#L101) | References an unbound `hash` variable. |
| [mux.el:181](../../source/core/packages/imp/mux.el#L181) | `called-interactively-p` is called without its required argument. |
| [test.el:464](../../source/core/packages/imp/test.el#L464) | Calls the removed `imp--path-filename` function. |

Many of these disappear naturally when the corresponding abstractions are
removed.

## 7. Dependencies and testing

### Standard Elisp

The current bootstrap successfully loads under `emacs -Q` without third-party
packages. The directly required libraries are standard Emacs libraries,
including `cl-lib`, `cl-macs`, `seq`, `rx`, `range` and `subr-x`.

Keep using standard libraries where they make the implementation clearer.
In particular, there's no reason to avoid `cl-lib` simply to reduce dependency
count. Remove `range` because its one meaningful use can be replaced directly.

I tested `imp` independently on **Emacs 30.2** and reviewed the checked-in
init chain statically, without executing the full personal init or external
secret configuration.

### Existing tests

I ran the current ERT suites and byte-compiled temporary copies of all 17
files. To repeat the ERT run from the repository root, use the following
command.

```sh
cd source/core/packages/imp
emacs -Q --batch -l test/path-callers.el -l test/feature.el -l test/package-timing.el -f ert-run-tests-batch-and-exit
```

| Result | Count |
|---|---:|
| Tests run | 77 |
| Passed | 74 |
| Failed | 3 |

All three failures are in [test/path.el:359–387](../../source/core/packages/imp/test/path.el#L359-L387)
and refer to older path APIs.

- `imp--path-platform-agnostic` no longer exists.
- `imp--path-to-str` and `imp--path-append` no longer exist.
- The extension test expects the previous `imp-path-sans-extension` interface.

Update or retire these tests before further refactoring.

Retain the recent tests covering syntax-only expansion, evaluation order,
lexical scope, deferred execution, runtime root registration, multiplexing
and package timing.

Add regression tests for the following behaviors.

- Timing bodies expand exactly once.
- Timing state is restored after errors and nesting.
- Literal feature names remain independent of variable bindings.
- Providing a child doesn't implicitly provide its parent.
- Feature identity remains independent of registered roots.
- Relative paths containing regular-expression characters respect the root boundary.
- Expanded forms execute with progressively fewer `imp` definitions available.

## 8. Suggested end state

A possible file layout follows.

```text
imp/
├── init.el
├── error.el
├── path.el
├── load.el
├── feature.el
├── mux.el
├── timing.el
├── timing-mode.el
├── package.el
└── test/
```

Keep the public interface deliberately small.

```elisp
;; Loading
(imp user:/config/undo)
(imp ./types)
(imp example :path some-path :root)
(imp example :path some-path :mux :optional)

;; Paths
(imp-path ...)
(imp-path-join ...)
(imp-path-root-set ...)
(imp-path-root-get ...)
(imp-path-current-file)
(imp-path-current-dir)
(imp-path-relative ...)

;; Features
(provide 'user:/config/undo-tree)
(imp-provide-from-root user)
(imp-feature-assert 'buffer:/region)

;; Instrumentation
(imp-timing ...)
(imp-timing-final)
(imp-timing-restart)
```

## 9. Recommended refactoring order

| Priority | Work | Reason |
|---|---|---|
| 1 | Repair stale tests and add regression coverage | Establish a trustworthy baseline. |
| 2 | Migrate literal feature names to `provide` and delete `imp-provide` | Preserve existing names and make feature identity predictable. |
| 3 | Remove `imp-features` and `tree.el` | Eliminate the largest unnecessary abstraction. |
| 4 | Replace the four deferred configuration sites with standard Elisp | Remove both dependency scheduling implementations. |
| 5 | Rewrite the `imp` argument parser | Reduce the supported language to actual requirements. |
| 6 | Make `imp` expand toward ordinary `load` forms | Accomplish the removability goal. |
| 7 | Simplify timing and package instrumentation | Preserve useful diagnostics while reducing coupling. |
| 8 | Remove leftover utilities, settings and legacy code | Finish consolidation. |

**After the tests, start with `feature.el`, `provide.el` and `tree.el`.**
Their complexity affects almost every other subsystem. Simplifying them first
should make the subsequent loader and parser changes considerably easier.

The most important design rule to carry forward from `path.el` is that
someone reading the macro expansion should be able to understand the operation
using their existing knowledge of Elisp, with very little knowledge of `imp`
itself.
