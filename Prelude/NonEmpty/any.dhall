{-|
Returns `True` if the supplied function returns `True` for any element in the
`NonEmpty` list
-}
let NonEmpty =
        missing
          sha256:10830b7221a837555a6bda8dee1197ccb0d6ad9fca26d7ead795a4ad4197f1e3
      ? ./Type.dhall

let NonEmpty/toList =
        missing
          sha256:50f864f1a9daf6555aa5b3ba6b55331451c175bf8da6f0e69dae8593b056b641
      ? ./toList.dhall

let any
    : ∀(a : Type) → (a → Bool) → NonEmpty a → Bool
    = λ(a : Type) →
      λ(f : a → Bool) →
      λ(xs : NonEmpty a) →
        List/fold
          a
          (NonEmpty/toList a xs)
          Bool
          (λ(x : a) → λ(r : Bool) → f x || r)
          False

let example0 =
      assert : any Natural Natural/even { head = 2, tail = [ 3, 5 ] } ≡ True

let example1 =
        assert
      : any Natural Natural/even { head = 3, tail = [] : List Natural } ≡ False

in  any
