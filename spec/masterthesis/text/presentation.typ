#import "@preview/touying:0.7.4": *
#import themes.simple: *
#import "./functions.typ": b, derive, flexbox, subbox, type_name
#import "./sections/02_declarative.typ": (
  declarative, instantiation, row_lookup, semantics, syntax,
)
#import "./sections/04_unification.typ": (
  u_band, u_clash, u_go, u_no, u_ok, u_phase, u_step,
)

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

#let meta = [
  == Todo
  - ★ needs proper introduction
  - Extra slide that motivates the unknown type?
]

== Agenda
1. Motivation
2. The Declarative System
3. The Algorithmic System
4. Limitations of Inference
5. Extension: First-class labels
6. Outlook & Conclusion

== Motivation
- *NixLang* is the domain-specific language (DSL) of the Nix ecosystem
- The *Nix package manager* hosts over 140,000 packages (four million lines of NixLang code)
- The package manager is the most up-to-date package repository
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
    version = 1.2.0;
    source = (…);
    builtInputs = [ pkgs.cc pkgs.rustc ];
    meta = { … };
  } // {
    source = pkgs.fetchGitHub {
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
// actually more reasons here
- So every type system with row unification has to *guess* where the field is from
- In this thesis we explore another route: *Delaying the lookup operation* as far as possible


== The Goal of the Thesis
Desig a *record calculus* for NixLang that:
- Supports *asymmetric concatenation* and *first-class labels*

#v(1cm)

// A bit overloaded to explain every one of them maybe
Respect the following design goals:
- *G1 No source changes*: A codebase of this size and change frequency cannot be rewritten easily
- *G2 No semantic change*: The lazy behaviour must be preserved to stay performant
- *G3 Totality*: Type inference must accept as much code as possible, including bad style
- *G4 Efficient inference*: To make it applicable, no exponential decision procedures, no backtracking


== Contributions
1. *MiniNix*: A record calculus with *scoped labels*, *unknown type ★* and *qualified schemes*
2. *Inference*: A sound and terminating inference algorithm with *deferred lookups*
3. *Incompleteness*: An incompleteness analysis that shows where the algorithm fails
4. *First-class labels*: An extension with first-class labels that fits our new approach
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
             #type_name("Constraints") Q & ::= ε | Q, ⟨ρ.l ↓ δ⟩ \
             #type_name("Type Scheme") σ & ::= ∀(macron(α): macron(κ)). Q ⇒ τ | τ \
        #type_name("Type Environment") Γ & ::= ∅ | Γ · (x: σ) | Γ · (α: κ) \
      $
    ],
  )),
)

== Scoped Labels
- A record consists of multiple key-value bindings ${l: τ | m: τ | k : τ}$
- If a labels is present multiple times, the left-most occurrence wins

${ l: τ | m: τ' | l: τ' }.l quad : τ$

- Record concatenation then only the combines the argument types
- Given $e₁ : ρ₁$ and $e₂: ρ₂$, the term $(e₁ ‖ e₂)$ has type ${ρ₂ | ρ₁}$


== A Three Valued Lookup Relation
- The left-first lookup relation $e.l ↓ r$ then gives precedence to the second operand
- A blocked lookup advances once substitution solves the row-variable

#v(3em)
$
  r ::= τ #h(1em) Name("found") quad | quad ⊥ #h(1em) Name("absent") quad | quad ? #h(1em) Name("undecidible")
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
- Problem: $a: b: (a ‖ b).l$ can still not be typed
- Instead of deciding the lookup on the spot, *we leave a variable in its place*
- The constraint $⟨ρ.l ↓ δ⟩$ captures the exact lookup requirement

$
  (a: b: (a ‖ b).l) : ∀(α, β: "Row", δ: "Type"). #h(0.3em) ⟨(β | α).l ↓ δ⟩ ⇒ {α} → {β} → δ
$

#v(0.5em)
Each use answers the lookup on its own:

#figure(
  caption: [Three uses of $f$, with the instantiated lookup and its result.],
  table(
    columns: 3,
    stroke: none,
    inset: (x: 10pt, y: 6pt),
    [$f {l = c₁} {}$], [$(ε | l: 𝓫_(c₁)).l$], [$𝓫_(c₁)$],
    [$f {l = c₁} {l = c₂}$], [$(l: 𝓫_(c₂) | l: 𝓫_(c₁)).l$], [$𝓫_(c₂)$],

    [$f {} {}$], [$(ε | ε).l$], [★],
  ),
)

#v(0.5em)

// == Typing Rules
// #align(center, flexbox(
//   derive(
//     "T-conc",
//     ($Γ ⊢ e₁: {ρ₁}$, $Γ ⊢ e₂: {ρ₂}$),
//     $Γ ⊢ e₁ ‖ e₂: { ρ₂ | ρ₁ }$,
//   ),
//   derive("T-sel", ($Γ ⊢ e: {ρ}$, $ρ.l ↓ τ$), $Γ ⊢ e.l: τ$),
//   derive("T-sel-⊥", ($Γ ⊢ e: {ρ}$, $ρ.l ↓ ⊥$), $Γ ⊢ e.l: ★$),
//   derive("T-sel-★", ($Γ ⊢ e: {ρ}$, $ρ.l ↓ #h(0.2em) ?$), $Γ ⊢ e.l: ★$),
// ))

// #v(0.5em)
// - A definite miss is typed at ★: Nix is lazy, the error may never be forced (G3)
// - ★ has no elimination form: it can be passed on, but not used

// = Metatheory

// == Type Safety
// Call-by-name small-step semantics with a lookup error $↯$ for selecting a missing field.

// #v(0.5em)
// *Theorem (Progress).* If $∅ ⊢ e : τ$, then $e$ is a value, $e → e′$, or $e ↯$.

// *Theorem (Preservation).* If $∅ ⊢ e : τ$ and $e → e′$, then $∅ ⊢ e′ : τ$.

// #v(0.5em)
// - Safety holds *up to lookup errors*: a selection typed at ★ may still fail
// - This is the price of G3


= The Algorithmic System
== Spines and Windows
- Flatten a row into a sequence of fields and row-variables, called a *spine*

$ ((l: 𝓫 | ε) | (α | m: 𝓫)) quad ↦ quad ⟨l: 𝓫, α, m: 𝓫⟩ $

- Fields with distinct labels commute and nothing crosses a row-variable
- Rows modulo $≈$ form a *trace monoid*:
  - Decidable equivalence with a normal form
  - Cancellative: $(ρ | ρ₁) ≈ (ρ | ρ₂)$ implies $ρ₁ ≈ ρ₂$


== Row Unification
- Lookups are deferred, so unification never receives field demands
- Every move is *forced* (it keeps all unifiers) so no backtracking (G4)
- Verdicts: a solution $θ$, #clash, #occurs, or #stuck when no move applies

#v(0.3em)
#figure(caption: "The first row-moves, in the order they are tried.", scale(
  120%,
  reflow: true,
  box(width: 15cm, stack(
    spacing: 8pt,
    align(center, box(
      inset: (x: 14pt, y: 7pt),
      radius: 4pt,
      fill: luma(96%),
      stroke: 0.5pt + luma(70%),
      text(10pt, $s₁ scripts(≐)_r s₂$),
    )),
    align(center, text(size: 14pt, fill: luma(60%), "↓")),
    table(
      columns: (auto, auto, auto, 1fr, auto),
      stroke: (x, y) => (top: if y > 0 { 0.4pt + luma(88%) }),
      inset: (x: 8pt, y: 7pt),
      row-gutter: 0pt,

      u_phase("exhaust", u_band.exhaust, 2),
      ..u_step(
        both: true,
        "U-ε-var",
        [$⟨⟩ scripts(≐)_r s$ with $s$ field-free],
        $[overline(β) ≔ ε]$,
        u_ok,
      ),
      ..u_step(
        both: true,
        "U-ε-clash",
        [$⟨⟩ scripts(≐)_r s$ with a field in $s$],
        u_clash,
        u_no,
      ),

      u_phase("cancel", u_band.cancel, 2),
      ..u_step(
        "U-cancel-L",
        $α · t₁ scripts(≐)_r α · t₂$,
        [cancel, recurse on $t₁, t₂$],
        u_go,
      ),
      ..u_step(
        "U-cancel-R",
        $t₁ · α scripts(≐)_r t₂ · α$,
        [cancel, recurse on $t₁, t₂$],
        u_go,
      ),

      u_phase("solve", u_band.solve, 2),
      ..u_step(
        "U-var-collapse",
        both: true,
        $α scripts(≐)_r s$ + [, ] + $α ∈ "vars"(s)$ + [, $s$ field-free],
        $[overline(β) ≔ ε]$,
        u_ok,
      ),
      ..u_step(
        "U-var-solve",
        both: true,
        $α scripts(≐)_r s$ + [, ] + $α ∉ "rv"(s)$,
        $[α ≔ s]$,
        u_ok,
      ),
    ),
  )),
))


== Inference
- Algorithm W, except that a blocked lookup is *parked* in the solver state

$ ⟨α ⊳ ρ.l ↓ δ⟩ quad Name("stump on blocker") α $

- When unification solves the blocker, the stump wakes up:
  - *hit*: unify $δ$ with the field type
  - *miss*: $δ ≔ ★$
  - *blocked again*: repark on the new blocker
- At let, stumps on generalized variables become qualifiers of the scheme

#v(0.5em)
*Theorem.* Inference terminates, and every instance of the inferred scheme is a declarative typing.

== The Wand Ambiguity, Inferred
$ a: b: (a ‖ b).l $

1. $a: {α}$, $b: {β}$, concatenation gives ${β | α}$
2. Lookup $(β | α).l$ stops at $β$: park $⟨β ⊳ (β | α).l ↓ δ⟩$, result $δ$
3. Generalize: $∀α, β, δ. #h(0.3em) ⟨(β | α).l ↓ δ⟩ ⇒ {α} → {β} → δ$
4. Use $f {l = c₁} {}$: solving $β ≔ ε$ wakes the stump
5. Lookup skips $ε$, hits $l: 𝓫_(c₁)$ in $α$: $δ ≔ 𝓫_(c₁)$

#v(0.5em)
- No guess, no backtracking, no annotation

// = Limitations of Inference
// == Irreducible Problems
// Some row equations have no most general unifier:

// #v(0.5em)
// #figure(caption: "The three irreducible row problems.", table(
//   columns: (auto, auto, auto),
//   align: left,
//   stroke: none,
//   inset: (x: 8pt, y: 6pt),
//   [*Wand*], [$(α₁ | … | α_n) scripts(≐)_r (l: 𝓫)$], [no mgu],
//   [*Two-sided*], [$(α | l: 𝓫) scripts(≐)_r (l: 𝓫 | β)$], [no mgu],
//   [*Shift*], [$(α | l: 𝓫) scripts(≐)_r (l: 𝓫 | α)$], [no finite complete set],
// ))

// #v(0.5em)
// - All three are reported as #stuck
// - The running example avoids them: its lookup is deferred, never handed to unification

// == Where Inference Gives Up
// - *Solvable but stuck*: $(α | l: 𝓫) scripts(≐)_r (β | m: 𝓫)$ has an mgu, but the host move only works at the leading end
// - *Stuck equations*: a typing needs only some unifier; inference needs a most general one
// - *Partially generalized lets*: a variable that cannot be generalized stays monomorphic
// - *Dead bindings*: $#b[let] x = c #h(0.2em) c #b[in] c$ types declaratively but clashes in inference
// - *Unrestricted T-★-intro*: ★ acts as a top type, unification only finds common instances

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
- Only three new lookup rules and one new unification move are needed
- Type safety, unification theorems, soundness and termination of inference all carry over

= Conclusion

== Typed Nix Code
Inferred by the Lean implementation on *MacroNix*:

#v(0.5em)
#figure(caption: "The conditional-extension idiom and its inferred type.", text(
  15pt,
)[
  ```nix
  drv: drv // { meta = (drv.meta or {}) // { broken = false; }; }
  ```
  $
    ⟨(ρ₁ | "meta": {ε})."meta" ↓ {ρ₂}⟩ ⇒ {ρ₁} → {"meta": {"broken": "bool" | ρ₂} | ρ₁}
  $
])

- `broken` shadows the old one, all other fields of `meta` and `drv` survive
- The default `or {}` ensures the lookup never misses
- Override and conditional extension are typed likewise; `optionalAttrs` needs unions for its conditional

== Goals Revisited
#figure(caption: "The design goals and how far MiniNix meets them.", table(
  columns: (auto, auto, auto),
  align: left,
  stroke: none,
  inset: (x: 8pt, y: 8pt),
  [*G1*], [No source changes], [met for MiniNix, not yet for full Nix],
  [*G2*], [No semantic change], [met by construction: purely static],
  [*G3*], [Totality], [in part: ★ has no eliminators, inference is incomplete],
  [*G4*],
  [Efficient inference],
  [first-order, no backtracking, terminates; complexity bound open],
))

== Contributions
- A *type-safe record calculus (MiniNix)* with *asymmetric concatenation* and *let-polymorphism*
- A novel *lookup relation* on row types ⟨ρ.l ↓ r⟩ and its treatment as *qualified types*
- Sound and terminating inference that *never backtracks* using *deferred lookups*
- A simple *first-class label* extension, reusing the *existing machinery*
- A *Lean formalization* of all results, comprising 38,000 lines of code


== Outlook
- *Eliminators for ★*: gradual typing without casts, relying on the runtime checks of the Nix evaluator
- *Conditionals and Lists*: faithful typing needs unions
- *Recursion*: recursive lets with the standard ML treatment
- *Row equivalence*: identify ${l: τ | l: τ′}$ with ${l: τ}$, as Nix does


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
