# Review

Feel free to propose additional review phases per case.

After each run, propose additions/changes/removals to the review process but only if anything significant comes up.

Recommended review agents: one per section, running in parallel with no shared context with the implementer. Non-exhaustive list:

* Code Quality
    * Naming. Not too specific. Not too generic. Parameter name corresponds to semantics of how it's being used inside the function.
    * Type hierarchy. Each subtype passes the "X is a Y" test; shared parts go to a common parent.
    * List design decisions and validate one by one.
* Alignment with the rest of the language. 
    * Non-NGS artifacts (e.g. TextMate grammar, VS Code manifest) follow their own ecosystem's conventions and documented fields
    * Leaning into types, subtypes, multiple dispatch, `guard`s, pattern matching whenever possible.
        * patterns - Stdlib can be an exception for performance reasons, case dependent.
    * Use validate() for argument validation.
    * Use assert() for invariants.
    * Behave like other similar types and methods
    * When adding a method, consider whether it makes sense to add implementation for other types so that users won't have to guess which are implemented
    * Use verbs NGS already has instead of new names
    * Copy the doc and style of an existing method of the same shape
    * Order of definitions follows similar sections (e.g. type, constructors, main methods, then ==/Str/inspect, TESTs last)
    * A constructor returns the most specific type it can for the input
    * No new syntax unless there is no other way
    * Always brace an `if` body in C, also for a one-statement body
* Errors
    * Malformed input throws
    * Throw the most specific existing exception type, consider adding new one if that would make a difference for callers
* Simplicity
    * No dead code, no speculative parameters or options
    * C holds the minimum; the rest goes in stdlib, or, if big, in its own autoloaded file (`lib/autoload/`)
        * Input validation and policy go in stdlib; C only marshals and calls. A stdlib method wraps a native of the same name and signature via `super()` (e.g. `meta()` in `stdlib.ngs`), so no rename is needed.
        * A wrapper of an always-available native goes in `stdlib.ngs`, not in an autoloaded file, so behavior does not depend on what was loaded.
* API ergonomics
    * Write 2-5 realistic uses. Looks clean?
    * Compare to other languages and frameworks
* Tests
    * One `TEST` (or one case, in any other test format) per behavior added or fixed
    * No variants of the same case, and no tests for behavior already covered
    * A fix's test fails on the base commit and passes on the head; a new case fails without its change
* Docs
    * Every new public method has `doc` with params, `%RET`, and `%EX` where it helps
    * Documentation should be concise
    * Documentation must not include historical survey of how we arrived at current implementation
    * Install and usage steps (README, `doc` `%EX`, `release.md`) are confirmed by a run or by the tool's docs or source, not assumed
    * A user-facing change has an extremely concise one-line CHANGELOG entry under the unreleased version
        * Shaped like most entries in the file, not like the nearest one: a method by its signature, e.g. ``Add `in(IPNet, IPNet)` - ...``
* Blind duck in space development
    * Correlate the code with all avaiable official documentation.
    * Any code arrived to by trial and error?
    * Any design choice resting on an unchecked assumption about the language (e.g. "needs a rename" when `super()` exists)? Check with `ngs -pi`, `doc/`, and existing stdlib code doing the same (e.g. `meta()` wraps its native via `super()`).
* Generated files
    * A second run of the generator gives the same output
    * Never edited by hand; reviewed apart from the hand-written diff
    * Starts with a comment (or alike, e.g. a JSON `comment` key) naming what generated it, where the format allows
* Logical bugs
* Security bugs
* Performance
    * Check the performance impact, especially when adding an implementation to a commonly used method (e.g. `.`, `==`, `Str`): every call of it may now check one more candidate
    * No quadratic or catastrophic-backtracking behavior on input size (e.g. regexes on long lines)
