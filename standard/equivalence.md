# Equivalence

```haskell
module Equivalence where

import AlphaNormalization (alphaNormalize)
import BetaNormalization (betaNormalize)
import Binary (encode)
import Syntax (Expression)
```

Equivalence is a relationship between two expression of the form:

    l ≡ r


... where:


* `l` (an input) is an expression to test for equivalence to `r`
* `r` (an input) is an expression to test for equivalence to `l`

```haskell
equivalent :: Expression -> Expression -> Bool
```

Two expressions are equivalent if their NFLBs encode to the same bytes.
`⇝` already includes the final α-normalization, so the encoded terms are
`l₁` and `r₁` themselves:


    l₀ ⇝ l₁   encode(l₁) = b   r₀ ⇝ r₁   encode(r₁) = b
    ───────────────────────────────────────────────────
    l₀ ≡ r₀


Unfolding an NFLB and running `⇥` recovers the α-normal form of the
β-normal form, so this is the same relation as comparing encoded αβ-normal
forms. The bytes that are hashed and cached are the bytes of `⇝`.

```haskell
equivalent l₀ r₀ = encode l₁ == encode r₁
  where
    -- Unfolding `⇝` and running `⇥` recovers α(β), so this `Bool` matches
    -- the judgment. The hashed bytes are `encode` of `⇝`, specified above.
    -- This illustration decides the `Bool` from the αβ-normal form.
    l₁ = alphaNormalize (betaNormalize l₀)
    r₁ = alphaNormalize (betaNormalize r₀)
```

Note that this definition of equivalence does not include η-equivalence, so
`λ(f : Bool → Bool) → λ(x : Bool) → f x` and `λ(f : Bool → Bool) → f` are not
equivalent.

Note also that this means that `Double`s should not be compared using standard float equality.
