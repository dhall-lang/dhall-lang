# NFLB normalization

NFLB normalization (`⇝`) chooses the representative of a β-equivalence class
that is stored, hashed, cached, and compared for equivalence. β-normalization
(`⇥`) is unchanged, including the rule that substitutes every `let`.
α-normalization (`↦`) is unchanged. Two expressions are β-equal exactly when
their NFLBs are α-equal, because unfolding an NFLB and running `⇥` recovers
the α-normal form of the β-normal form.

An implementation produces the final term of `⇝`. It does not have to
allocate the β-normal term as a data structure along the way. The β-normal
term appears in the judgment because `⇝` is a function of the β-class.

## NFLB

    t₀ ⇥ t₁
    t₁ ↦ t₂
    t₂ ▹ t₃
    t₃ ◃ t₄
    t₄ ↦ t₅
    ────────
    t₀ ⇝ t₅

The last `↦` spells every binder as `_`.

## `▹`

Stage 1 has the form `t₀ ▹ t₁`.

* `t₀` is already in αβ-normal form.
* `t₁` is that expression with one `let` for every nominal subterm that
  `keep` selects.

`t₀ ▹ t₁` holds for exactly one `t₁`.


    y₁ = a₁, …, yₙ = aₙ is the block at ●, in that order, and n ≥ 1
    place(t) = t₁
    ─────────────────────────────────────────────────────
    t ▹ let y₁ = a₁ in … in let yₙ = aₙ in t₁


    the block at ● is empty
    place(t) = t₁
    ────────────────
    t ▹ t₁


Stage-1 `let`s have no type annotation.

## `◃`

Stage 2 has the form `t₀ ◃ t₁`.

* `t₀` is a result of `▹`.
* `t₁` replaces each selected uniform iteration by a `let` when the factored
  form has strictly smaller ink.

`t₀ ◃ t₁` holds for exactly one `t₁`. `local(t)` is the term that replaces
`t`, with every `let` whose scope lies inside `t` already wrapped.
`pending(t)` is the set of pairs `(s, f = a)` whose `let` belongs to a scope
outside `t`.


    local(t) = t*
    the pairs in pending(t) whose scope is ●, together with the lets already at the start of t*, form the block y₁ = a₁, …, yₙ = aₙ in stage-1 order, and n ≥ 1
    t* without that leading let prefix is t₀
    ────────────────────────────────────────────────────────────────
    t ◃ let y₁ = a₁ in … in let yₙ = aₙ in t₀


    local(t) = t*
    pending(t) has no pair whose scope is ●
    t* has no leading let
    ──────────────────────
    t ◃ t*


Unfolding a stage-1 `let` is the ordinary substitution used by `⇥`.
Unfolding a stage-2 `let` is that substitution followed by the β-rule for
each application of the named function.


    t₀ ⇝ t₁
    unfold(t₁) ⇥ u
    u ↦ u₁
    t₀ ⇥ t₂
    t₂ ↦ t₃
    ───────────
    u₁ = t₃


## Ink

`‖t‖` is the ink of `t`. A variable costs 1. A nullary constructor (`Type`,
`Bool`, `Natural`, and the other builtin constants) costs 1. A `Bool`
literal costs 2. A `Natural` or `Integer` literal whose payload is `v` costs
`1 + max(1, ⌈log₂(1 + |v|)⌉)`. A `Double` literal costs 4. A `Date`, `Time`,
or `TimeZone` literal costs 1. A chunk-free `Text` literal costs 1 plus its
character length. A `Text` literal with interpolations costs 1, plus the
character length of every literal chunk, plus the ink of each interpolated
expression, with no extra node per chunk. A `Bytes` literal costs 1 plus
its byte length. Every other constructor costs 1 plus the ink of its
rendered children.


    ──────────
    ‖x@n‖ = 1


    ────────────────────────────  ; φ nullary, not a literal
    ‖φ‖ = 1


    ────────────────────────────────────────────────────  ; v a Natural or Integer
    ‖v‖ = 1 + max(1, ⌈log₂(1 + |v|)⌉)


    ──────────────
    ‖Double‖ = 4


    ‖tᵢ‖ = nᵢ
    ──────────────────────────────
    ‖φ(t₁, …, tₖ)‖ = 1 + n₁ + … + nₖ


    ‖A‖ = n    ‖b‖ = m
    ────────────────────────────
    ‖λ(x : A) → b‖ = 1 + n + m


    ‖a‖ = n    ‖b‖ = m
    ───────────────────────────────
    ‖let x = a in b‖ = 1 + n + m


For a `Bool` literal the numeric-payload formula also gives 2, since the
payload is 0 or 1. A `Double` has no integer payload; its ink is the
constant 4, not the length of a rendering. `Date`, `Time`, and `TimeZone`
literals are childless constructors and cost 1.

## Nominal subterms and multiplicity

Work only with a term `t` that is already in αβ-normal form. Give every
binder in `t` a distinct identity, in left-to-right preorder. A variable
leaf is labeled by the binder identity it resolves to, not by the raw index
`x@n`. Record fields stay in the order `⇥` already canonicalizes.

`t|_p` is the subterm at position `p`. Two positions satisfy `p ≃ₜ q` when
the subtrees are equal as constructor trees and corresponding free
variables resolve to the same binder identity. A de Bruijn pattern under
two different lambdas does not satisfy `≃ₜ`. The whole closed lambda can.

`#(u, t)` is the number of positions `p` such that `t|_p ≃ₜ u`. The root
occurs once, so `#(t, t) = 1`.

## Keep or write out

`c(u, t)` is the rendered ink of the nominal subterm `u` inside `t`. It is
defined only after `keep` or `inline` has been decided for every proper
nominal subterm of `u`. A kept child contributes a variable. An inlined
child contributes its own rendered ink. The root is never kept only because
it is the root: `#(t, t) = 1`, and the inequality below fails for `m = 1`.


    keep(uᵢ, t)
    ─────────────
    d(uᵢ, t) = 1


    inline(uᵢ, t)
    ─────────────────
    d(uᵢ, t) = c(uᵢ, t)


    u is a variable, literal, or nullary constructor
    ────────────────────────────────────────────────
    c(u, t) = ‖u‖


    u = φ(u₁, …, uₖ)
    d(uᵢ, t) = dᵢ
    ─────────────────────────────
    c(u, t) = 1 + d₁ + … + dₖ


    #(u, t) = m
    c(u, t) = c
    (m − 1) · c > m + 1
    u is not the root
    ─────────────────────
    keep(u, t)


    #(u, t) = m
    c(u, t) = c
    (m − 1) · c ≤ m + 1
    ─────────────────────
    inline(u, t)


## Where a kept subterm is bound

`FV(u)` is the set of binder identities free in `u`. `●` is the root.
Let-bound variables do not pull scope inward. `x` in `scope(u) = x` means
the body of that binder. Every occurrence of `u` lies under every binder in
`FV(u)`, and those binders are nested, so the innermost one exists and
covers every occurrence. A variable that no binder in `t` binds is not a
binder identity and is not a member of `FV(u)`. A duplicated subterm that
mentions only such variables is bound at the root.


    FV(u) = ∅
    ─────────────
    scope(u) = ●


    FV(u) ≠ ∅
    x is the innermost binder in FV(u)
    ───────────────────────────────────
    scope(u) = x


## Stage 1

`place(u)` is the image of a subterm. A kept subterm becomes the variable
of its `let`. An inlined subterm keeps its constructor. Entering a binder
emits the block for that binder at the start of the body. `rhs(u)` is the
image used as the right-hand side.


    keep(u, t)
    ───────────────  ; x is the name chosen for u
    place(u) = x


    inline(u, t)
    u = λ(x : A) → b
    place(A) = A₁
    body(x, b) = b₁
    ────────────────────────────────
    place(u) = λ(x : A₁) → b₁


    inline(u, t)
    u = ∀(x : A) → B
    place(A) = A₁
    body(x, B) = B₁
    ────────────────────────────────
    place(u) = ∀(x : A₁) → B₁


    inline(u, t)
    u = φ(u₁, …, uₖ)    ; φ is not λ or ∀
    place(uᵢ) = vᵢ
    ─────────────────────────────────────
    place(u) = φ(v₁, …, vₖ)


    keep(u, t)
    u = λ(x : A) → b
    place(A) = A₁
    body(x, b) = b₁
    ────────────────────────────────
    rhs(u) = λ(x : A₁) → b₁


    keep(u, t)
    u = ∀(x : A) → B
    place(A) = A₁
    body(x, B) = B₁
    ────────────────────────────────
    rhs(u) = ∀(x : A₁) → B₁


    keep(u, t)
    u = φ(u₁, …, uₖ)    ; φ is not λ or ∀
    place(uᵢ) = vᵢ
    ──────────────────────────
    rhs(u) = φ(v₁, …, vₖ)


The block at scope `s` is the kept subterms whose scope is `s`, written
`y₁ = a₁, …, yₙ = aₙ` with `aᵢ = rhs(uᵢ)`. `pos(u)` is the least preorder
index of an occurrence of `u` in `t`. Preorder is parent before children,
children left to right.


    the rendered rhs of u refers to v
    ─────────────────────────────────
    v precedes u


    neither refers to the other
    pos(u) < pos(v)
    ─────────────────
    u precedes v


Emit a binding only when every binding it refers to has already been
emitted. If several are eligible, emit the one with the least `pos`.


    y₁ = a₁, …, yₙ = aₙ is the block at x, in that order, and n ≥ 1
    place(b) = b₁
    ────────────────────────────────────────────────────────────
    body(x, b) = let y₁ = a₁ in … in let yₙ = aₙ in b₁


    the block at x is empty
    place(b) = b₁
    ────────────────────────
    body(x, b) = b₁


Fresh `let` names are deterministic and distinct from names already in
scope. The final `↦` rewrites them to `_`.

## Stage 2

A uniform context is a β-normal term `B` together with a variable `y` that
occurs free in `B` at least once. Filling every free `y` with the same term
uses capture-avoiding substitution. Stage-1 variables are skeleton, not
holes.


    ↑(1, y, 0, s) = s₁
    B[y ≔ s₁] = B₁
    ↑(-1, y, 0, B₁) = C¹[s]


    ────────────
    C⁰[s] = s


    Cᵏ[s] = sₖ
    C¹[sₖ] = sₖ₊₁
    ──────────────
    Cᵏ⁺¹[s] = sₖ₊₁


The application spine is right-nested, as in `f (f (f x))`:


    ─────────────
    y¹(s) = y s


    yᵏ(s) = sₖ
    ──────────────────
    yᵏ⁺¹(s) = y sₖ


`(C, s, n)` decomposes `t` when the iteration reproduces `t`. It is
primitive when the context is not itself an iteration, and maximal when the
seed is not one more step of the same context.


    n ≥ 2
    Cⁿ[s] = t
    ─────────────────────────
    (C, s, n) decomposes t


    there is no D and k ≥ 2 such that C¹[z] = Dᵏ[z] for a fresh z
    ─────────────────────────────────────────────────────────────
    C is primitive


    s is not of the form C¹[s₁]
    ───────────────────────────
    (C, s, n) is maximal


If several primitive maximal decompositions remain, select one, written
`(C, s, n) ⊳ t`:


    (C, s, n) is a primitive maximal decomposition of t
    n is the greatest such depth
    B has the fewest free occurrences of y among those
    the preorder indices of those occurrences are lex-smallest
    ───────────────────────────────────────────────────────────
    (C, s, n) ⊳ t


The type of the hole is the type of the seed under type inference, in the
context of the surrounding α-normal form. Every iterate has that same type.
Do not invent a second type system for this premise.


    (C, s, n) ⊳ t
    Γ ⊢ s : A
    B ▹ B₀
    B₀ ◃ B₁
    s ◃ s₁
    ‖let f = λ(y : A) → B₁ in fⁿ(s₁)‖ < ‖t‖
    ────────────────────────────────────────
    bind(t) = f = λ(y : A) → B₁
    spine(t) = fⁿ(s₁)


`f` and `y` are distinct. The `let` carries no annotation. The λ does.
`‖t‖` on the last premise is the ink of the stage-1 term at this
occurrence. Committing a tower does not also factor an inner iterate of
that same context. The seed is still factored (`s ◃ s₁`).

`local` and `pending` are defined by the following rules. The first one
is the commit. The others apply only when `bind(t)` is not defined. A
binding whose scope is an ancestor is pending; it is not wrapped around the
occurrence.


    bind(t) = f = λ(y : A) → B
    spine(t) = sₚ
    scope(λ(y : A) → B) = s
    ────────────────────────────────────────
    local(t) = sₚ
    pending(t) = { (s, f = λ(y : A) → B) }


    bind(t) is not defined
    t is a variable, a literal, or a nullary constructor
    ────────────────────────────────────────────────────
    local(t) = t
    pending(t) = ∅


    bind(t) is not defined
    t = let x = a in b
    local(a) = a₁
    local(b) = b₁
    ──────────────────────────────────
    local(t) = let x = a₁ in b₁
    pending(t) = pending(a) ∪ pending(b)


    bind(t) is not defined
    t = λ(x : A) → b
    local(A) = A₁
    local(b) = b₁
    the pairs in pending(A) ∪ pending(b) whose scope is x, together with the lets already at the start of b₁, form the block y₁ = a₁, …, yₙ = aₙ in stage-1 order, and n ≥ 1
    b₁ without that leading let prefix is b₀
    ────────────────────────────────
    local(t) = λ(x : A₁) → let y₁ = a₁ in … in let yₙ = aₙ in b₀
    pending(t) = (pending(A) ∪ pending(b)) minus the pairs whose scope is x


    bind(t) is not defined
    t = λ(x : A) → b
    local(A) = A₁
    local(b) = b₁
    no pair in pending(A) ∪ pending(b) has scope x, and b₁ has no leading let
    ────────────────────────────────
    local(t) = λ(x : A₁) → b₁
    pending(t) = pending(A) ∪ pending(b)


    bind(t) is not defined
    t = ∀(x : A) → B
    local(A) = A₁
    local(B) = B₁
    the pairs in pending(A) ∪ pending(B) whose scope is x, together with the lets already at the start of B₁, form the block y₁ = a₁, …, yₙ = aₙ in stage-1 order, and n ≥ 1
    B₁ without that leading let prefix is B₀
    ────────────────────────────────
    local(t) = ∀(x : A₁) → let y₁ = a₁ in … in let yₙ = aₙ in B₀
    pending(t) = (pending(A) ∪ pending(B)) minus the pairs whose scope is x


    bind(t) is not defined
    t = ∀(x : A) → B
    local(A) = A₁
    local(B) = B₁
    no pair in pending(A) ∪ pending(B) has scope x, and B₁ has no leading let
    ────────────────────────────────
    local(t) = ∀(x : A₁) → B₁
    pending(t) = pending(A) ∪ pending(B)


    bind(t) is not defined
    t = φ(t₁, …, tₖ)    ; φ is not let, λ, or ∀
    local(tᵢ) = vᵢ
    ──────────────────────────────────
    local(t) = φ(v₁, …, vₖ)
    pending(t) = pending(t₁) ∪ … ∪ pending(tₖ)


The rules for `t ◃ t₁` insert every pending binding whose scope is `●` into
the root block and order that block again. The final `↦` of `⇝` then
renames every binder to `_`.
