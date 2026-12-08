#import "@preview/fletcher:0.5.8" as fletcher: diagram, edge, node

// Lifecycle of a parked stump (Chapter 05, Inference).
// The loop Parked -> Stale -> Wake-up -> Parked is the retry that happens
// every time unification writes a row solution for the blocker.

#let _state(body, ..args) = node(
  body,
  corner-radius: 4pt,
  stroke: 0.6pt + luma(120),
  inset: 7pt,
  ..args,
)
#let _done(body, ..args) = node(
  body,
  corner-radius: 4pt,
  stroke: 0.6pt + luma(120),
  fill: luma(240),
  inset: 7pt,
  ..args,
)
#let _lbl(body) = text(size: 0.8em, body)

#let stump-lifecycle = figure(
  caption: [The lifecycle of a stump. The loop is retried each time a row solution reaches the blocker.],
  diagram(
    spacing: (3.2em, 2em),
    edge-stroke: 0.6pt,
    mark-scale: 80%,
    label-size: 0.8em,

    node((0, 0), $e.l$, name: <sel>),
    _state((1, 0), [*parked* \ $⟨α ⊳ ρ.l ↓ δ⟩$], name: <parked>),
    _state((2, 0), [*stale* \ $α$ solved], name: <stale>),
    _state((3, 0), [*wake-up* \ re-run $(⟦S⟧ρ).l$], name: <wake>),
    _done((4, -0.6), [$δ ≐ τ$ \ dropped], name: <hit>),
    _done((4, 0.6), [$δ ≐ ★$ \ dropped], name: <bot>),
    _state((2, 1.3), [*qualifier* \ $⟨ρ.l ↓ δ⟩ ∈ Q$], name: <qual>),
    _done((0.6, 1.3), [top-level \ scheme], name: <entry>),

    edge(<sel>, <parked>, "-|>", [A-sel-\?]),
    edge(<parked>, <stale>, "-|>", _lbl[unify writes \ $α ≔ ρ′$]),
    edge(<stale>, <wake>, "-|>", [K!-step]),
    edge(<wake>, <hit>, "-|>", [K-hit], label-side: left),
    edge(<wake>, <bot>, "-|>", [K-⊥], label-side: right),
    edge(
      <wake>,
      <parked>,
      "-|>",
      bend: -50deg,
      [K-repark: $? "on" α′$],
      label-side: right,
    ),
    edge(<parked>, <qual>, "-|>", _lbl[A-let: \ $α ∈ macron(α)$], label-side: right),
    edge(
      <qual>,
      <wake>,
      "-|>",
      _lbl[A-var: \ instantiate, \ replay],
      label-side: right,
    ),
    edge(<parked>, <entry>, "-|>", [Entry], label-side: left),
  ),
)
