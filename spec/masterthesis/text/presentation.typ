#import "@preview/touying:0.7.4": *
#import themes.simple: *
#import "./functions.typ": b, derive, flexbox, subbox, type_name
#import "./sections/02_declarative.typ": (
  declarative, instantiation, row_lookup, semantics, syntax,
)
#import "./sections/04_unification.typ": (
  u_band, u_clash, u_go, u_no, u_ok, u_phase, u_step,
)
#import "./figures/stump-lifecycle.typ": stump-lifecycle

#show: simple-theme.with(
  aspect-ratio: "16-9",
  config-colors(primary: rgb("#344A9A")),
)
#set text(size: 18pt)
#show figure.caption: set text(size: 14pt)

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


== Agenda
1. Motivation
2. The Declarative System
3. The Algorithmic System
4. Extension: First-class labels
5. Conclusion


== Motivation
- *NixLang* is the domain-specific language (DSL) of the Nix ecosystem
- The *Nix package manager* hosts over 140,000 packages (four million lines of NixLang code)
- The package manager is the most up-to-date package repository (Repology)
- The *NixOS* operating system is known for its reliability and reproducibility guarantees
- *NixLang has had no static type system for over 20 years*
- In this thesis, we tackle the issue of *type inference* again


== Usage of NixLang
- Systems and packages configurations are built from *records*
- A record is a composed of multiple key-value bindings

#v(0.5em)
#figure(caption: "A package definition, partially overridden with //.", text(
  15pt,
)[
  ```nix
  {
    name = "Sioyek";
    version = "1.2.0";
    source = (…);
    buildInputs = [ pkgs.cc pkgs.rustc ];
    meta = { … };
  } // {
    source = pkgs.fetchFromGitHub {
      name = "sioyek";
      commit = "9b12tD5";
    };
  }
  ```
])

== Asymmetric Record Concatenation
$ a: b: (a ‖ b).l $

#v(0.5em)
- If $b$ has $l$, the result is $b.l$ because of shadowing
- Otherwise, the result is $a.l$
- If neither has $l$, a lookup error occurs
- The problem is *field-attribution*
- Whether the field should be attributed to $a$ or $b$ cannot be decided on the spot
- All existing systems decide early: they annotate, cast, reject, or backtrack
- In this thesis we explore another route: *Delaying the attribution decision* as long as possible


== The Goal of the Thesis
Design a *record calculus* for NixLang that:
- Supports *asymmetric concatenation* and *first-class labels*

#v(1cm)

Respecting the following design goals:
- *G1 No source changes*: A codebase of this size and change frequency cannot be rewritten easily
- *G2 No semantic change*: Typing must not alter evaluation (laziness, errors)
- *G3 Totality*: Type inference must accept as much code as possible
  - Instead of rejecting, undecidible cases are marked by an unkown type ★
- *G4 Efficient inference*: No exponential decision procedures, no backtracking


== Contributions
1. *MiniNix*: A typesafe record calculus with *scoped, first-class labels*, *unknown type ★* and *qualified schemes*
2. *Inference*: A sound and terminating inference algorithm using *deferred lookups*
3. *Incompleteness*: An incompleteness analysis that shows where the algorithm fails
5. *Lean mechanization*: Sorry-free, no additional axioms


= MiniNix

== Syntax
#figure(
  caption: "Excerpt of MiniNix's syntax.",
  box(width: 100%, stack(
    spacing: 20pt,
    subbox(caption: "Record Terms")[
      $
        #type_name("Expressions") e & ::= { ξ } | (e₁ ‖ e₂) | e.l \
        #type_name("Record Body") ξ & ::= ε | l = e | (ξ₁ | ξ₂) \
      $
    ],
    subbox(caption: "Record Types")[
      $
        #type_name("Type") τ, δ & ::= { ρ } \
            #type_name("Row") ρ & ::= ε | α | l: τ | (ρ₁ | ρ₂) \
      $
    ],
  )),
)

== The Semantic of Records
- A record consists of multiple key-value bindings ${l: τ | m: τ | k : τ}$
- If a label is present multiple times, the left-most occurrence wins

${ l: τ | m: τ' | l: τ' }.l quad : τ$

- Record concatenation then only combines the argument types
- Given $e₁ : {ρ₁}$ and $e₂ : {ρ₂}$, the term $(e₁ ‖ e₂)$ has type ${ρ₂ | ρ₁}$


== The Three Valued Lookup Relation
- We define a new lookup relation $ρ.l ↓ r$ that traverses a row
- It returns a definite hit, a definite miss or "don't know"
- The don't know case marks places like the wand ambiguity

#v(3em)
$
  r ::= τ #h(1em) Name("found") quad | quad ⊥ #h(1em) Name("absent") quad | quad ? #h(1em) Name("undecided")
$

#v(0.5em)
#figure(caption: "Selected rules of the three-valued row lookup.", text(
  15pt,
  flexbox(
    derive("L-hit", ($l₁ = l₂$,), $(l₁: τ).l₂ ↓ τ$),
    derive("L-miss", ($l₁ ≠ l₂$,), $(l₁: τ).l₂ ↓ ⊥$),
    derive("L-var", (), $α.l ↓ #h(0.2em) ?$),
    derive("L-conc-skip", ($ρ₁.l ↓ ⊥$, $ρ₂.l ↓ r$), $(ρ₁ | ρ₂).l ↓ r$),
  ),
))


== The Wand Ambiguity, Typed
- Problem: The result type of $(a ‖ b).l$ depends on the argument that contains $l$
- Instead of deciding it, we return fresh variable $δ$ and record *how* to compute it
- The constraint $⟨ρ.l ↓ δ⟩$ captures all information needed to compute δ

$
  (a: b: (a ‖ b).l) : ∀(α, β: "Row", δ: "Type"). #h(0.3em) ⟨(β | α).l ↓ δ⟩ ⇒ {α} → {β} → δ
$

// #v(0.5em)
// Each use answers the lookup on its own:

// #figure(
//   caption: [Three uses of $f$, with the instantiated lookup and its result.],
//   table(
//     columns: 3,
//     stroke: none,
//     inset: (x: 10pt, y: 6pt),
//     [$f {l = c₁} {}$], [$(ε | l: 𝓫_(c₁)).l$], [$𝓫_(c₁)$],
//     [$f {l = c₁} {l = c₂}$], [$(l: 𝓫_(c₂) | l: 𝓫_(c₁)).l$], [$𝓫_(c₂)$],
//     [$f {} {}$], [$(ε | ε).l$], [★],
//   ),
// )

== Inference Rules
#text(12pt, declarative)

#v(0.5em)

= The Algorithmic System

== Inference
- The decision of attribution can be delayed by returning type variables
- The inference algorithm stores the undecidible cases for later
- An undecided lookups is then stored under its blocker: $⟨α ⊳ ρ.l ↓ δ⟩$
  - We call this a *stump*
- Unification solves row-variables and turns a stump *stale*
- So after unification, every stale stump has to be *re-checked*
- The lookup is re-run and might not return a definite result
- Otherwise the stump has to be *re-parked* under its new blocker $β$


== Lifecycle of a Stump
#align(center + horizon, scale(135%, reflow: true, text(14pt, stump-lifecycle)))


== The Benefit of Stumps
- *Lookups are deferred*, so unification never receives field demands
- We discovered the *trace monoid* of rows which gives two properties:
  - Normal form
  - Cancellativity: $(ρ | ρ₁) ≈ (ρ | ρ₂)$ implies $ρ₁ ≈ ρ₂$
- Using these techniques, every move is *forced*, so no backtracking // (G4)
- This lets us type *strictly more* programs than our reference work by Paszke and Xie

// #v(0.3em)
// #figure(caption: "The first row-moves, in the order they are tried.", scale(
//   120%,
//   reflow: true,
//   box(width: 15cm, stack(
//     spacing: 8pt,
//     align(center, box(
//       inset: (x: 14pt, y: 7pt),
//       radius: 4pt,
//       fill: luma(96%),
//       stroke: 0.5pt + luma(70%),
//       text(10pt, $s₁ scripts(≐)_r s₂$),
//     )),
//     align(center, text(size: 14pt, fill: luma(60%), "↓")),
//     table(
//       columns: (auto, auto, auto, 1fr, auto),
//       stroke: (x, y) => (top: if y > 0 { 0.4pt + luma(88%) }),
//       inset: (x: 8pt, y: 7pt),
//       row-gutter: 0pt,

//       u_phase("exhaust", u_band.exhaust, 2),
//       ..u_step(
//         both: true,
//         "U-ε-var",
//         [$⟨⟩ scripts(≐)_r s$ with $s$ field-free],
//         $[overline(β) ≔ ε]$,
//         u_ok,
//       ),
//       ..u_step(
//         both: true,
//         "U-ε-clash",
//         [$⟨⟩ scripts(≐)_r s$ with a field in $s$],
//         u_clash,
//         u_no,
//       ),

//       u_phase("cancel", u_band.cancel, 2),
//       ..u_step(
//         "U-cancel-L",
//         $α · t₁ scripts(≐)_r α · t₂$,
//         [cancel, recurse on $t₁, t₂$],
//         u_go,
//       ),
//       ..u_step(
//         "U-cancel-R",
//         $t₁ · α scripts(≐)_r t₂ · α$,
//         [cancel, recurse on $t₁, t₂$],
//         u_go,
//       ),

//       u_phase("solve", u_band.solve, 2),
//       ..u_step(
//         "U-var-collapse",
//         both: true,
//         $α scripts(≐)_r s$ + [, ] + $α ∈ "vars"(s)$ + [, $s$ field-free],
//         $[overline(β) ≔ ε]$,
//         u_ok,
//       ),
//       ..u_step(
//         "U-var-solve",
//         both: true,
//         $α scripts(≐)_r s$ + [, ] + $α ∉ "rv"(s)$,
//         $[α ≔ s]$,
//         u_ok,
//       ),
//     ),
//   )),
// ))

== The Wand Ambiguity, Inferred
$ a: b: (a ‖ b).l $

1. $a: {α}$, $b: {β}$, concatenation gives ${β | α}$
2. Lookup $(β | α).l$ stops at $β$: park $⟨β ⊳ (β | α).l ↓ δ⟩$, result $δ$
3. Generalize: $∀α, β, δ. #h(0.3em) ⟨(β | α).l ↓ δ⟩ ⇒ {α} → {β} → δ$
4. Use $f {l = c₁} {}$: solving $β ≔ ε$ wakes the stump
5. Lookup skips $ε$, hits $l: 𝓫_(c₁)$ in $α$: $δ ≔ 𝓫_(c₁)$

// #v(0.5em)
// - No guess, no backtracking, no annotation

= First-Class Labels
== Keyed Lookup
- Nix computes labels: `x.${e}` and `{ ${e} = v; }`
- A row can then contain a label variable $γ$
- It blocks a lookup exactly like a row-variable
- We generalize both to *barriers* and the same techniques apply (parking, lookup, uncertainty)
- Only three new lookup rules and one new unification move are needed
- Type safety, unification theorems, soundness and termination of inference all carry over

#v(0.5em)
$
  #raw("a: x: x.${a}") quad : quad ∀(α: "Label", β: "Row", δ: "Type"). #h(0.3em) ⟨β.α ↓ δ⟩ ⇒ ⌊α⌋ → {β} → δ
$

#v(0.5em)

= Conclusion & Outlook

// == Goals Revisited
// #table(
//   columns: (auto, auto, auto),
//   align: left,
//   stroke: none,
//   inset: (x: 8pt, y: 8pt),
//   [*G1*], [No source changes], [met for MiniNix, not yet for full Nix],
//   [*G2*], [No semantic change], [met by construction: purely static],
//   [*G3*], [Totality], [in part: ★ has no eliminators, inference is incomplete],
//   [*G4*],
//   [Efficient inference],
//   [first-order, no backtracking, terminates; complexity bound open],
// )

== Summary
- A *type-safe record calculus (MiniNix)* with *asymmetric concatenation*, *scoped labels*, the *unknown type ★* and *let-polymorphism*
- A novel *lookup relation* $ρ.l ↓ r$ on rows and its treatment as *qualified types*
- *Row unification* with only forced moves, based on the *trace monoid* structure of rows
- Sound and terminating inference that *never backtracks* using *deferred lookups*
- An *incompleteness analysis* that shows where the algorithm fails
- A simple *first-class label* extension, reusing the *existing machinery*
- MacroNix, an extension of MiniNix with "trivial" NixLang features
- A *Lean formalization* of all results: 38,000 lines of code, sorry-free, no additional axioms

// == Outlook
// - *Eliminators for ★*: Eliminators can be added using (erasure) gradual typing
// - *Conditionals and Lists*: faithful typing needs unions


= Thank you for listening!

#show: appendix
#set heading(numbering: none)

= Backup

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
