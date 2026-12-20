# Glue binding requirements

**Status** — Requirements draft. Haskell is the first implementation target. The contract is domain-independent and should be usable by other Glue runtimes and by definitions written in Glue.

## 1. Purpose

**A running Glue application should be able to describe its own API.** A person or an external agent should be able to ask the running system what it can do, how to compose its operations, what a call will change, and how to recover from an error. The answers must describe the definitions actually loaded in that environment, including in a release build.

A *binding* connects a Glue name to a value, computation or language construct. Its *contract* describes how to use it and supplies the rules the runtime uses to handle it. The author declares those rules once. Argument handling, validation, documentation and introspection all use the same declaration.

### Agent-native applications

A domain developer implements capabilities in the host language. An external agent discovers these capabilities and writes a Glue program that combines them into an application. The agent can work through the Model Context Protocol (MCP). The runtime owns the descriptions and execution rules, so an IDE, a REPL, a documentation browser and an MCP adapter can all use the same information.

For example, an agent building a climate panel needs to discover how to find zones, read temperatures, create controls and subscribe to changes. The contract tells it which identifiers can pass between functions, which units a control expects, which operations affect equipment and how to release a subscription. The agent can then assemble the panel, check its code against the live environment and correct a bad call using a structured error.

The resulting Glue program remains available for a person to inspect, edit and run independently of the agent. A reusable function created in Glue should itself be able to carry a contract, so the next developer or agent can discover and compose it in exactly the same way.

### The problem in the Haskell implementation

The current intermediate representation (IR) supplies execution primitives. Individual bindings still make many of the same decisions by hand.

| Existing example | What the binding does today | What the contract should provide |
|---|---|---|
| `Math.Trigonometric.Sin` | Matches integers and floats, converts to a host number and wraps the result. | A reusable numeric decoder and a result encoder. |
| `Collections.Put` | Builds a chain of three `NativeFunc` values around a map insertion. | Automatic currying and a typed map argument. |
| `List.Range` | Evaluates every argument, selects one of three call shapes and rejects a zero step. | Overload selection, evaluation policy and a nonzero constraint. |
| `Bool.If` | Evaluates the condition and only the selected branch. | A separate evaluation policy for each argument. |
| `List.Length` | Accepts a string, a list or `Void`, while the type error only mentions a list. | One description of accepted inputs for both execution and diagnostics. |

These are examples from `haskell/glue/src/Glue/Lib/`. The requirements below concern **how an author constructs an individual binding**. Module layout, imports and the choice of MCP transport are outside this document.

## 2. Authoring guarantees

1. **Documentation is mandatory.** The supported construction API must make it impossible to finish a binding with missing required documentation. Reject empty or whitespace-only descriptions. Apply the same rule to nested arguments, fields, enum variants and results.
2. **The signature constrains the implementation.** For a typed Haskell binding, GHC should reject an implementation whose decoded arguments or result disagree with the declaration. Values arriving from Glue still require runtime checks.
3. **Declare each fact once.** Derive accepted call shapes, conversions, error expectations, help and machine-readable schemas from the same contract. A change to a type or constraint must reach every consumer.
4. **Keep ordinary functions simple.** The author supplies the domain function and its documented signature. The binding mechanism handles currying, argument decoding, validation, invocation and result encoding. A pure host function should require no knowledge of `IR` or `Eval`.
5. **Support specialized behavior explicitly.** Special forms and domain-specific decoders must declare their semantics and documentation through the same authoring interface. Low-level implementation hooks must preserve those guarantees.

For example, a binding for `sin` should need only the following information from its author. This is an illustration of the contract, not proposed syntax.

| Item | Declaration |
|---|---|
| Name and purpose | `sin` computes the sine of an angle. |
| Argument | `angle` is a required number in radians. The numeric decoder accepts a Glue integer or float and supplies a Haskell `Double`. |
| Result | A Glue `Float` containing the sine of the input angle. |
| Effects | Pure. |
| Example | `(sin 0)` returns `0.0`. |
| Implementation | `Prelude.sin` specialized to `Double -> Double`. |

The author should never have to repeat the two numeric cases in the implementation, an error string and an MCP schema.

## 3. Kinds of binding

| Kind | What must be described |
|---|---|
| Function | Accepted calls, argument evaluation, result, errors and effects. Functions may accept or return other functions. |
| Special form | Syntax, which expressions it receives, when it evaluates each one and in which environment. Examples include `if`, `def` and `quote`. |
| Evaluable | A computation with no explicit arguments, triggered by resolving its name. Specify whether each access produces a fresh value, reads state or reuses a value. |
| Constant | A fixed value and its type, meaning and units, where applicable. Examples include `pi` and `void`. |
| Object | A set of named fields, each with a contract. Indicate which fields hold values and which run getters. |
| Enumeration | A named set of variants, their meanings and their representation in Glue. An object exposing enum members must identify the enum they belong to. |
| Native object | A host value with a stable type identity. Describe which properties are accessible, which operations accept it and any ownership or lifetime rules. |

The distinction between a constant and an evaluable is observable. A logical wildcard may allocate a fresh variable on every lookup. Reading its documentation must never allocate one.

## 4. Types, fields and results

Use one type vocabulary for arguments, object fields, callback parameters and results. The vocabulary must describe both the public Glue representation and the conversion to or from a host value. The following names describe capabilities and do not prescribe a type system implementation.

| Family | Required coverage |
|---|---|
| Glue values | `Integer`, `Float`, `String`, `Bool`, `Symbol`, `DottedSymbol`, `Void` and an explicit `Any` for unrestricted values. |
| Structured values | Homogeneous lists, fixed tuples, objects with named fields, maps, sets, enums, unions and recursive types through named references. |
| Host values | Native Haskell scalars, records and domain types. A type may have a structured Glue representation or remain an opaque native value. |
| Computation and syntax | Callable values with signatures, unevaluated expressions, identifiers and syntax patterns. |
| Polymorphic values | Type variables and their relationships across arguments and results, including the result of a callback. |

For example, the list case of `map` relates the callback input to the element type and the callback output to the result element type. A useful description preserves that relationship as `(a -> b) -> List a -> List b`. A full contract must also describe the string and `Void` cases supported by the implementation.

### Presence and defaults

Each parameter or field needs a name, description, type, presence rule, constraints and any default. A parameter also has a position or a named calling convention. The contract must distinguish **omission** from **an explicit Glue value of `Void`**.

| Presence | Accepts `Void` | When omitted | When explicitly `Void` |
|---|---|---|---|
| Required | No | Missing input | Reject |
| Required | Yes | Missing input | Accept |
| Optional | No | Use the declared default or preserve absence | Reject |
| Optional | Yes | Use the declared default or preserve absence | Accept |

For a curried function, a required input is missing only once the call is considered complete. Preserve absence until the binding applies its declared policy. A default for an omitted field must not silently replace an explicit `Void`, `False`, zero or an empty collection.

Objects must specify how to handle unknown fields and duplicate names. If a representation discards duplicate names, rejection must take place before that conversion. Results must describe whether they can contain `Void`, what it means and how a successful call with no useful result differs from failure.

### Conversion and validation

A reusable *codec* describes the accepted Glue representation and implements the required decoding or encoding. A single host type can have several codecs. A Haskell `Text` argument might require a Glue string, while an identifier might accept a string, a symbol or a dotted symbol. The binding selects the policy explicitly.

The contract must express numeric ranges, nonzero values, lengths, nonempty collections, allowed variants, object structure and relationships between inputs. Examples include `step /= 0`, `min <= max` and mutually exclusive fields. Custom validators must expose a description and a stable failure code. Make any coercion, precision loss or overflow policy discoverable.

## 5. Calling and evaluation

**Call shapes.** Support fixed and variable arity, positional arguments, named properties, overloads by arity or type, currying and partial application. Describe which properties form a single object argument. Preserve a callable result and the signature of its remaining arguments. The contract must distinguish a completed call that returns a function from an incomplete application.

**Overload selection.** Describe each legal call shape, its defaults and result. Resolve the choice deterministically or report ambiguity. Candidate selection must never evaluate an effectful argument more than once or force an expression that the selected form leaves unevaluated.

| Call | Required behavior for the existing binding |
|---|---|
| `(range 3)` | Complete the one-argument form and return the list `(0 1 2)`. |
| `(range 5 1)` | Infer a descending step and exclude the endpoint, yielding `(5 4 3 2)`. |
| `(range 1 5 -1)` | Return the empty list because the specified step moves away from the endpoint. |
| `(range 1 4 0)` | Reject the zero step. This is a constraint failure on a correctly typed integer. |
| `(put key value)` | With both names bound, return a function awaiting a map. No missing-argument error occurs yet. |

**Evaluation policy.** Specify the policy per argument, including order and evaluation count when they affect behavior.

| Policy | Example |
|---|---|
| Evaluate once before passing the value | The angle supplied to `sin`. |
| Preserve syntax | The argument of `quote` or the name being defined by `def`. |
| Evaluate only if selected | The branches of `if`. |
| Evaluate repeatedly | A loop condition or body. |
| Evaluate in another environment | A closure body with captured bindings and parameter values. |

An unselected branch can be checked for syntax without running it. Validate the value of a deferred expression when it is evaluated. For callbacks, describe the arguments the runtime passes, what result it requires and how callback errors propagate. For example, `filter` expects a Boolean predicate result.

## 6. Failure reporting

The runtime must return structured failures that both a programmer and an agent can act on. Distinguish failures in the declaration itself from failures in a particular call.

| Stage | Cases to distinguish |
|---|---|
| Construction | Missing documentation, invalid defaults, conflicting declarations and incompatible host signatures. |
| Call selection | Missing, extra, duplicate or unknown arguments, no matching overload and ambiguous overloads. |
| Decoding | Missing or unexpected fields, wrong type, disallowed `Void`, unknown enum variant and failed conversion. |
| Validation | Invalid value, failed cross-field constraint or invalid callback result. |
| Execution and return | Domain failure, host operation failure and result encoding or contract violation. |

Provide a stable code, binding identity, argument or result location and, where applicable, the nested field or index path, expected type or constraint, actual type and a concise explanation. Keep machine-readable data independent of the language used for display.

An illustrative diagnostic for a nested configuration field might look like this. The wire format remains open.

```json
{
  "code": "type-mismatch",
  "binding": "app",
  "argument": "config",
  "path": ["proxy", "port"],
  "expected": "Integer",
  "actual": "String",
  "message": "Pass the port as an integer."
}
```

For an ordinary strict call, validate the inputs before starting the host operation. For special forms, report the error at the point where the declared evaluation policy makes the input available. An empty result, a successful `Void` result and a failed call must remain distinguishable.

## 7. Effects and resource ownership

The contract must describe observable effects of calling a function, looking up an evaluable or reading a property. Cover pure computation, state reads and writes, I/O, changes to the Glue environment, execution of supplied code, resource creation and event subscriptions. A higher-order operation may inherit effects from a callback.

Document determinism and idempotence where relevant. A read may return different values over time. Repeating a write may trigger a second physical action. Record whether a failed call may already have produced an effect so an agent can decide whether retrying is appropriate.

For resources and subscriptions, describe ownership, lifetime, update delivery, cancellation, disposal and behavior after release. For opaque native values, describe how callers obtain them and which bindings consume them. The runtime remains responsible for enforcing access rules independently of these descriptions.

## 8. Documentation carried by the runtime

**Required at construction.** Every binding must have a stable identity, kind, a nonempty summary in a base language and documentation for every applicable parameter, field, variant and result. Describe the behavior a caller cannot infer from the signature, including units, boundary cases, special evaluation rules, errors and effects. A constant does not need an argument list. A special form needs its syntax explained.

**Examples and localization.** Support executable Glue examples with expected values, expected errors or observable outcomes. Keep the example code independent of its localized explanation. Record prerequisites and any effects so an example can be inspected without running it. Support language fallback, detailed notes, related definitions, version introduced, deprecation and a suggested replacement.

**Derived information.** The runtime must derive signatures, conversions, default values, constraints and standard validation errors from the executable contract. Authors supply meaning, examples and domain-specific rules. Construction checks can enforce the presence and structure of prose. Review and executable examples establish whether it accurately explains the behavior.

### Introspection and external agents

The runtime must make its descriptions available to Glue code and authorized external clients. A client must be able to do the following without triggering application behavior.

1. List or search the bindings visible in the current environment by name, kind and signature.
2. Read the selected binding's contract, follow type references and find related operations, including producers and consumers of native values.
3. Retrieve localized documentation, examples and source information where available. Host source code is optional.
4. Inspect the remaining parameters of a partially applied function.
5. Detect when a definition has changed and retrieve the contract for the currently active version.

Inspection must not call the binding, run a getter, resolve an evaluable, execute an example or acquire a resource. Replacing a definition must update its behavior and description together. Tools must be able to distinguish an unsupported capability from one that is currently available.

An MCP adapter should project the same descriptions used by the IDE and REPL. Where a call maps cleanly to a tool, the adapter can derive its input and result schemas. For closures, special forms and opaque values, the agent needs access to the full Glue contract and an authorized way to compose Glue expressions. Publishing an individual MCP tool for every binding is optional.

## 9. Extending the contract

Domain authors must be able to introduce named types, codecs, compound schemas, validators, domain errors and additional metadata without changing the Glue core. Extensions must describe themselves through the same interface as built-in definitions. A generic client must still be able to present the base contract when it does not understand a domain extension.

The first implementation should demonstrate these requirements with Haskell bindings. The same semantics should later be expressible for bindings in other host languages and functions written in Glue. The choice of Haskell combinators, internal representation and serialized format remains open.

## 10. Acceptance criteria

| Check | Evidence of success |
|---|---|
| Incomplete declaration | Omitting a required description prevents construction. A blank parameter description also fails. |
| Host type mismatch | A typed binding that supplies a `Double` cannot be wired to an implementation expecting `Text`. GHC rejects it. |
| Simple function | The author binds `Prelude.sin` without matching on IR constructors. `(sin 0)` returns `0.0`, and `(sin "0")` reports the invalid angle. |
| Shared type information | `(length void)` returns `0`. Help and type errors both list strings, lists and `Void` as accepted inputs. |
| Presence | An omitted optional field uses its default. Explicit `Void` follows the field's separate rule. A nested type failure identifies its full path. |
| Partial calls and overloads | The `put` and `range` cases in section 5 follow their declared call shapes without double evaluation. |
| Deferred evaluation | `(if 1 (range 3) (range 1 4 0))` returns `(0 1 2)`. The invalid step in the unselected branch never triggers an error. |
| Safe inspection | Reading the description of a fresh-variable evaluable leaves the allocation count unchanged. Two actual lookups produce distinct variables. |
| Live updates | After a constraint changes, the next call, the REPL, the IDE and the agent all observe the same new constraint. |
| Agent-native composition | Using only runtime descriptions and examples, an external agent finds compatible operations, composes a Glue function, corrects a bad call and exposes the documented composition for reuse. The saved program runs without the agent. |

## 11. Open design decisions

- How should the Haskell API express ordinary functions, overloads and special forms while preserving type checking and concise declarations?
- How should a binding declare when a valid shorter call wins over a possible partial application of a longer signature?
- Which parts of a polymorphic or higher-order signature can be checked before execution, and which require checks when a callback runs?
- Which examples must be present for each kind of binding, and how should tests provide fixtures for examples with external effects?
- How should clients identify revisions and retain references to contracts for previously captured functions after a live update?
