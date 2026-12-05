# Review

Feel free to propose additional review phases per case.

After each run, propose improvement edits to REVIEW.md and/or AGENTS.md but only if anything significant comes up.

A finding resting on a claim about behavior quotes the doc lines or the code that does it (not a comment). Without them it is reported as `bds: unverified`, and nothing is changed on it.

Recommended review agents: one per section, running in parallel with no shared context with the implementer. Non-exhaustive list:

* Problem and solution
    * Doubt the definition of the problem. Is it the real problem, or a symptom or a special case of another one?
    * Check that the solution is the best one for the problem: simplest, most semantically correct, etc. Compare with alternatives.
    * Also for what the brief lists as decided
    * An external facility is used as its docs intend, in the setup the change targets
* Code Quality
    * Naming. Not too specific. Not too generic. Parameter name corresponds to semantics of how it's being used inside the function.
        * Not a word that is special in NGS, e.g. `collector`
    * Fewer parameters, except in C exposure (the native and its stdlib wrapper). Where possible, propose how to have less
    * Readability. Each line is clear at first read to someone who didn't write it.
        * Named items instead of indexes: `.apply(F(ret, data, address) {...})`, not `.{ A[0] ... A[1..3] }`
        * In C, one initialized variable per declaration line
    * Type hierarchy. Each subtype passes the "X is a Y" test; shared parts go to a common parent.
        * One type doing several jobs is split into one subtype per job: look for fields used only by some instances (null in the others), and methods that branch on which job the instance does
        * The constructor (or the method that creates it) returns the subtype for the input
        * `if`s in methods are a code smell pointing to missing subtyping
    * No 3+ blocks with the same structure: factor them into a macro or helper, also where the copied method repeats them
    * List design decisions and validate one by one.
    * To support human review for the sake of code quality, propose to split the changes to phases, each with own commit. Standalone logical units, each can be benefitial without the next ones. Assume reviews of phases won't be adjacent in time.
* Alignment with the rest of the language. 
    * Non-NGS artifacts (e.g. TextMate grammar, VS Code manifest) follow their own ecosystem's conventions and documented fields
    * Leaning into types, subtypes, multiple dispatch, `guard`s, pattern matching whenever possible.
        * patterns - Stdlib can be an exception for performance reasons, case dependent.
        * A method that picks a case at the top (`if CASE { ...; return }`, then the other case) is split into one method per case, chosen by `guard` or parameter types
    * Use validate() for argument validation.
    * Use assert() for invariants.
    * Behave like other similar types and methods
        * A forwarding overload forwards `**kwargs` too (`F f(x:Path, *args, **kwargs) f(x.path, *args, **kwargs)`), except to a native method (it rejects any `**`)
    * When adding a method, consider whether it makes sense to add implementation for other types so that users won't have to guess which are implemented
    * Use verbs NGS already has instead of new names
    * Copy the doc and style of an existing method of the same shape, also where it differs from the Docs rules on what a `doc` says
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
    * State in one sentence what each new method promises. Try to break it with arguments of every kind it accepts, including subtypes and negations (`Not(5)`).
        * Also for an API listed as decided in the brief
* Tests
    * One `TEST` (or one case, in any other test format) per behavior added or fixed
    * No variants of the same case, and no tests for behavior already covered
    * A fix's test fails on the base commit and passes on the head; a new case fails without its change
* Docs
    * Every new public method has a `doc` (a copied one: see Alignment):
        * What the thing is, in a few words (`doc A test`)
        * Parameters: only what the name doesn't say
        * `%RET`, terse
        * `%EX` where it helps
        * No usage prose, no "does not X", no repeating other docs unless necessary
    * Documentation should be concise
    * Documentation must not include historical survey of how we arrived at current implementation
    * Install and usage steps (README, `doc` `%EX`, `release.md`) are confirmed by a run or by the tool's docs or source, not assumed
    * A user-facing change has an extremely concise one-line CHANGELOG entry under the unreleased version
        * Shaped like most entries in the file, not like the nearest one: a method by its signature, e.g. ``Add `in(IPNet, IPNet)` - ...``
* Blind duck in space development
    * Correlate the code with all avaiable official documentation.
    * Any code arrived to by trial and error?
    * Any design choice resting on an unchecked assumption about the language, the OS or a library (e.g. "needs a rename" when `super()` exists)? Check with `ngs -pi`, `doc/`, existing stdlib code doing the same (e.g. `meta()` wraps its native via `super()`), and the OS's or library's docs or source.
    * Check the change's premises, including those the brief states.
    * A comment the change rests on or touches, stating how something behaves, is a claim. Check it against the docs or source, fix it when wrong.
* Generated files
    * A second run of the generator gives the same output
    * Never edited by hand; reviewed apart from the hand-written diff
    * Starts with a comment (or alike, e.g. a JSON `comment` key) naming what generated it, where the format allows
* Logical bugs
* Security bugs
* Performance
    * Check the performance impact, especially when adding an implementation to a commonly used method (e.g. `.`, `==`, `Str`): every call of it may now check one more candidate
    * No quadratic or catastrophic-backtracking behavior on input size (e.g. regexes on long lines)
