#import "@preview/touying:0.7.4": *
#import themes.simple: *
#import "./functions.typ": b, derive, flexbox, type_name
#import "./sections/02_declarative.typ": (
  declarative, instantiation, row_lookup, semantics,
)

#show: simple-theme.with(aspect-ratio: "16-9")
#set text(size: 18pt)

#let Name(block) = text(fill: gray, block)
#let dim(body) = text(fill: gray, body)
#let stuck = smallcaps("Stuck")
#let clash = smallcaps("Clash")
#let occurs = smallcaps("Occurs")

#title-slide[
  = A Record Calculus with Asymmetric Concatenation for Nix
  #v(1em)
  Sebastian Klähn \
  #text(14pt)[Master Thesis - University of Freiburg]
]

#let meta = [
  == Todo
  - ★ needs proper introduction
  - Extra slide that motivates the unknown type?
]

== Agenda
1. Motivation
2. The declarative calculus
3. The Algorithm
4. Limits
5. Extension: First-class labels
6. Conclusion

== Motivation
- *NixLang* is the domain specific language (DSL) of the Nix ecosystem
- The *Nix package manager* hosts over 140,000 packages (four million lines of NixLang code)
- The package manager is the most up-to-date package repository
- The *NixOs* operating system is known for its reliability and reproducibility-guarantees
- *NixLang has no static typesystem for over 20 years*
- In this thesis, we tackle the issue of *type inference* again


== Usage of NixLang
- Systems and packages are configured using records
- Asymmetric concatenation `//` merges configurations; the right side wins

// Todo: better example
// This one is too overloaded
#v(0.5em)
#text(15pt)[
  ```nix
  # 1. A package is marked broken; the rest of its meta survives.
  drv: drv // { meta = (drv.meta or { }) // { broken = true; }; }

  # 2. In a derivation, fields are overridden with extra fields.
  mkDerivation (args // { buildInputs = (args.buildInputs or [ ]) ++ [ extra ]; })

  # 3. A conditional build based on the host platform.
  { pname = "hello"; } // lib.optionalAttrs stdenv.isDarwin { NIX_LDFLAGS = "-liconv"; }
  ```
]

== Asymmetric Record Concatenation
$ a: b: (a ‖ b).l $

#v(0.5em)
- If $b$ has $l$, the result is $b.l$ because of shadowing
- Otherwise, the result is $a.l$
- Neither has $l$: lookup error
- The answer depends on the *arguments*, not on the definition
// todo: verify this claim
- Every typesystem with row unification has to guess where the field is from
- We take another approach by delaying the lookup operation
- To handle *asymmetric record concat* which only a few typesystems


== The Goal of the Thesis
Designing a *Record Calculus* for the NixLang that:
- Supports *asymmetric concatenation* and *first-class labels*
- Respecting the following design goals:
- *G1 No source changes*: inference runs on today's nixpkgs without annotations
- *G2 No semantic change*: no casts or dynamic checks; laziness is untouched
- *G3 Totality*: all working code gets a type; ambiguity is reported, not rejected
- *G4 Efficient inference*: nixpkgs is reachable from one file; no exponential procedures, no backtracking


// == The Wand Ambiguity
// - Usual approach: a selection hands a field demand to unification
// - For $a: {α}$ and $b: {β}$, unification has to solve the *Wand equation*

// $ (β | α) scripts(≐)_r (l: 𝓫) $

// - Two unifiers, neither more general than the other:
// $
//   [α ≔ (l: 𝓫), β ≔ ε] quad "or" quad [α ≔ ε, β ≔ (l: 𝓫)]
// $
// - No most general unifier (Wand, 1991)


// == Why Not Existing Systems?
// Every known remedy for the Wand ambiguity breaks a goal:

// #v(0.5em)
// #table(
//   columns: (auto, auto, 1fr),
//   stroke: none,
//   inset: (x: 8pt, y: 6pt),
//   table.header([*Remedy*], [*Goal*], [*Systems*]),
//   table.hline(stroke: 0.5pt),
//   [Annotations, explicit rows], [G1], [Wand, Rémy],
//   [Casts], [G2], [gradual records],
//   [Reject the program], [G3], [disjoint concatenation],
//   [Backtracking, AC-unification], [G4], [set-theoretic types],
// )

// #v(0.5em)
// - HM(X) and Rose defer attribution to an unspecified solver
// - Closest: *Paszke and Xie*, first-class labels and asymmetric concatenation with unification-based inference. We build on it.


== Contributions
1. *MiniNix*: scoped labels, unknown type ★, three-valued lookup, qualified schemes; type-safe up to lookup errors
2. *Inference*: sound and terminating; undecided lookups are deferred and kept as qualifiers
3. *Incompleteness*: where and why unification and inference give up
4. *First-class labels*: all results carry over
5. *Lean mechanization*: sorry-free, no additional axioms


= MiniNix

// todo: actually show syntax here?

== Scoped Labels and Three-Valued Lookup
- Concatenation loses nothing: $e₁ ‖ e₂ : {ρ₂ | ρ₁}$, the right operand comes first
- Duplicate labels stay in the row and lookup takes the leftmost one
- Lookup $ρ.l ↓ r$ has *three* results:

$
  r ::= τ #h(1em) Name("found") quad | quad ⊥ #h(1em) Name("absent") quad | quad ? #h(1em) Name("blocked on a row-variable")
$

#v(0.5em)
#align(center, text(15pt, flexbox(
  derive("L-hit", ($l₁ = l₂$,), $(l₁: τ).l₂ ↓ τ$),
  derive("L-miss", ($l₁ ≠ l₂$,), $(l₁: τ).l₂ ↓ ⊥$),
  derive("L-var", (), $α.l ↓ #h(0.2em) ?$),
  derive("L-conc-skip", ($ρ₁.l ↓ ⊥$, $ρ₂.l ↓ r$), $(ρ₁ | ρ₂).l ↓ r$),
)))

- A blocked lookup advances once substitution solves the row-variable

== Qualified Schemes
- $x: x.l$ has the typings ${l: 𝓫} → 𝓫$ and ${ε} → ★$, but not ${ε} → {ε}$
- No plain scheme captures exactly these
- A *stump* $⟨ρ.l ↓ δ⟩$ records a pending lookup in the scheme:

$ "selQ" = ∀(β: "Row", δ: "Type"). #h(0.3em) ⟨β.l ↓ δ⟩ ⇒ {β} → δ $

- Every instance *replays* the lookup and fixes $δ$:

#text(15pt, table(
  columns: 3,
  stroke: none,
  inset: (x: 10pt, y: 5pt),
  [$β ≔ (l: 𝓫)$], [hit], [$δ = 𝓫$],
  [$β ≔ ε$], [miss], [$δ = ★$],
  [$β$ still blocked], [$?$], [$δ = ★$],
))

== The Running Example
$ f = a: b: (a ‖ b).l $
$ f : ∀(α, β: "Row", δ: "Type"). #h(0.3em) ⟨(β | α).l ↓ δ⟩ ⇒ {α} → {β} → δ $

#v(0.5em)
Each use answers the lookup on its own:

#table(
  columns: 3,
  stroke: none,
  inset: (x: 10pt, y: 6pt),
  [$f {l = c₁} {}$], [$(ε | l: 𝓫_(c₁)).l$], [$𝓫_(c₁)$],
  [$f {l = c₁} {l = c₂}$],
  [$(l: 𝓫_(c₂) | l: 𝓫_(c₁)).l$],
  [$𝓫_(c₂)$ #dim[(shadowing)]],

  [$f {} {}$], [$(ε | ε).l$], [★],
)

#v(0.5em)
- Unification never has to attribute the field

== Typing Rules
#align(center, flexbox(
  derive(
    "T-conc",
    ($Γ ⊢ e₁: {ρ₁}$, $Γ ⊢ e₂: {ρ₂}$),
    $Γ ⊢ e₁ ‖ e₂: { ρ₂ | ρ₁ }$,
  ),
  derive("T-sel", ($Γ ⊢ e: {ρ}$, $ρ.l ↓ τ$), $Γ ⊢ e.l: τ$),
  derive("T-sel-⊥", ($Γ ⊢ e: {ρ}$, $ρ.l ↓ ⊥$), $Γ ⊢ e.l: ★$),
  derive("T-sel-★", ($Γ ⊢ e: {ρ}$, $ρ.l ↓ #h(0.2em) ?$), $Γ ⊢ e.l: ★$),
))

#v(0.5em)
- A definite miss is typed at ★: Nix is lazy, the error may never be forced (G3)
- ★ has no elimination form: it can be passed on, but not used

= Metatheory

== Type Safety
Call-by-name small-step semantics with a lookup error $↯$ for selecting a missing field.

#v(0.5em)
*Theorem (Progress).* If $∅ ⊢ e : τ$, then $e$ is a value, $e → e′$, or $e ↯$.

*Theorem (Preservation).* If $∅ ⊢ e : τ$ and $e → e′$, then $∅ ⊢ e′ : τ$.

#v(0.5em)
- Safety holds *up to lookup errors*: a selection typed at ★ may still fail
- This is the price of G3


= Algorithm
== Spines and Windows
- Flatten a row into a *spine*: a sequence of fields and row-variables

$ ((l: 𝓫 | ε) | (α | m: 𝓫)) quad ↦ quad ⟨l: 𝓫, α, m: 𝓫⟩ $

- Fields with distinct labels commute; *nothing crosses a row-variable*
- A *window* is the field-only segment at either end

$
  ⟨underbrace(#[$m: 𝓫, l: 𝓫$], "leading window"), α, underbrace(#[$l: 𝓫′$], "trailing window")⟩
$

- Rows modulo $≈$ form a *trace monoid*:
  - decidable equivalence with a normal form
  - cancellative: $(ρ | ρ₁) ≈ (ρ | ρ₂)$ implies $ρ₁ ≈ ρ₂$

== Row Unification
// todo: add a few of them unification rules
- Lookups are deferred, so unification never receives field demands
- Every move is *forced*: it keeps all unifiers. No backtracking (G4)
- Verdicts: a solution $θ$, #clash, #occurs, or #stuck when no move applies

#v(0.5em)
*Theorem.* Unification terminates. A solution is a most general unifier. #clash and #occurs mean no unifier exists.

#v(0.5em)
- #stuck is conservative: the Wand equation is stuck, but so are some solvable problems

== Inference
- Algorithm W, except at selection: a blocked lookup is *parked* in the solver state

$ ⟨α ⊳ ρ.l ↓ δ⟩ quad Name("stump on blocker") α $

- When unification solves the blocker, the stump *wakes up*:
  - *hit*: unify $δ$ with the field type
  - *miss*: $δ ≔ ★$
  - *blocked again*: repark on the new blocker
- At let, stumps on generalized variables become qualifiers of the scheme
- The entry point checks that the scheme has an instance (fillability)

#v(0.5em)
*Theorem.* Inference terminates, and every instance of the inferred scheme is a declarative typing.

== Running Example
$ a: b: (a ‖ b).l $

1. $a: {α}$, $b: {β}$, concatenation gives ${β | α}$
2. Lookup $(β | α).l$ stops at $β$: park $⟨β ⊳ (β | α).l ↓ δ⟩$, result $δ$
3. Generalize: $∀α, β, δ. #h(0.3em) ⟨(β | α).l ↓ δ⟩ ⇒ {α} → {β} → δ$
4. Use $f {l = c₁} {}$: solving $β ≔ ε$ wakes the stump
5. Lookup skips $ε$, hits $l: 𝓫_(c₁)$ in $α$: $δ ≔ 𝓫_(c₁)$

#v(0.5em)
- No guess, no backtracking, no annotation

= Limits
== Irreducible Problems
Some row equations have no most general unifier:

#v(0.5em)
#table(
  columns: (auto, 1fr),
  stroke: none,
  inset: (x: 8pt, y: 6pt),
  [*Wand*], [$(α₁ | … | α_n) scripts(≐)_r (l: 𝓫)$ #h(1em) no mgu],
  [*Two-sided*], [$(α | l: 𝓫) scripts(≐)_r (l: 𝓫 | β)$ #h(1em) no mgu],
  [*Shift*],
  [$(α | l: 𝓫) scripts(≐)_r (l: 𝓫 | α)$ #h(1em) no finite complete set],
)

#v(0.5em)
- All three are reported as #stuck
- The running example avoids them: its lookup is deferred, never handed to unification

== Where Inference Gives Up
- *Solvable but stuck*: $(α | l: 𝓫) scripts(≐)_r (β | m: 𝓫)$ has an mgu, but the host move only works at the leading end
- *Stuck equations*: a typing needs only some unifier; inference needs a most general one
- *Partially generalized lets*: a variable that cannot be generalized stays monomorphic
- *Dead bindings*: $#b[let] x = c #h(0.2em) c #b[in] c$ types declaratively but clashes in inference
- *Unrestricted T-★-intro*: ★ acts as a top type, unification only finds common instances

= First-Class Labels
== Keyed Lookup
- Nix computes labels: `x.${e}` and `{ ${e} = v; }`
- Keys $k ::= l | α | ∗$: literal, label variable, or unknown string
- Key comparison is three-valued: two literals are equal or apart, *everything else is undecided*
- A field under a non-literal key acts like a row-variable: a *barrier* for lookup

#v(0.5em)
$
  #raw("a: x: x.${a}") quad : quad ∀(α: "Label", β: "Row", δ: "Type"). #h(0.3em) ⟨β.α ↓ δ⟩ ⇒ ⌊α⌋ → {β} → δ
$

#v(0.5em)
- Three new lookup rules, one new unification move
- Type safety, unification theorems, soundness and termination of inference carry over

= Conclusion

== The Idioms, Typed
Inferred by the Lean implementation on MacroNix:

#v(0.5em)
#text(15pt)[
  ```nix
  drv: drv // { meta = (drv.meta or {}) // { broken = false; }; }
  ```
  $
    ⟨(ρ₁ | "meta": {ε})."meta" ↓ {ρ₂}⟩ ⇒ {ρ₁} → {"meta": {"broken": "bool" | ρ₂} | ρ₁}
  $
]

- `broken` shadows the old one, all other fields of `meta` and `drv` survive
- The default `or {}` ensures the lookup never misses
- Override and conditional extension are typed likewise; `optionalAttrs` needs unions for its conditional

== Goals Revisited
#table(
  columns: (auto, auto, 1fr),
  stroke: none,
  inset: (x: 8pt, y: 8pt),
  [*G1*], [No source changes], [met for MiniNix, not yet for full Nix],
  [*G2*], [No semantic change], [met by construction: purely static],
  [*G3*], [Totality], [in part: ★ has no eliminators, inference is incomplete],
  [*G4*],
  [Efficient inference],
  [first-order, no backtracking, terminates; complexity bound open],
)

== Contributions
- *MiniNix*: three-valued lookup and qualified schemes solve the Wand ambiguity by deferring it
- Type-safe up to lookup errors; qualified schemes are principal where plain ones are not
- Rows as a trace monoid: forced, most general row unification
- Sound and terminating inference that never backtracks
- First-class labels on top, all results carry over
- Everything mechanized in Lean

== Outlook
- *Eliminators for ★*: gradual typing without casts, relying on the runtime checks of the Nix evaluator
- *Recursion*: recursive lets with the standard ML treatment
- *Conditionals and lists*: faithful typing needs unions
- *Row equivalence*: identify ${l: τ | l: τ′}$ with ${l: τ}$, as Nix does
- *Completeness*: a statement for typings without T-★-intro

= Thank you for listening!

#show: appendix
#set heading(numbering: none)

= Backup

== Typing Rules
#text(12pt, declarative)

== Operational Semantics
#text(13pt, semantics)

== Lookup and Instantiation
#text(13pt, row_lookup)
#text(13pt, instantiation)


== Proof Sketches
- *Progress, preservation*: Wright-Felleisen style; ↯ is the residual disjunct of progress
- *No plain principal scheme*: covering both instances needs a variable result; sending it to ${ε}$ yields ${ε} → {ε}$
- *Unification termination*: lexicographic on the number of distinct variables, then size
- *Mgu*: every move is forced, i.e. preserves the set of unifiers on the problem's variables
- *Inference soundness*: fillability builds a witness instance; spent stumps are filled from the far end of a chain

== Incompleteness Examples
- *Two-sided* $(α | l: 𝓫) scripts(≐)_r (l: 𝓫 | β)$:
  - $α$ has $l$: $[α ≔ (l: 𝓫 | γ), β ≔ (γ | l: 𝓫)]$
  - $α$ lacks $l$: $α = β$, a variable-free row without $l$
  - no unifier of one case is an instance of the other
- *Shift* $(α | l: 𝓫) scripts(≐)_r (l: 𝓫 | α)$: $α$ ranges over variable-free rows whose $l$-fields all have type $𝓫$
- *Stuck before solvable*: $(k: {β | α} | β) scripts(≐)_r (k: {l: 𝓫} | l: 𝓫)$; the $k$-fields would determine $β = (l: 𝓫)$
- *T-★-intro*: `g: {a = g {l = c} | b = g {m = c}}` types at $(★ → 𝓫) → {a: 𝓫 | b: 𝓫}$, inference clashes
