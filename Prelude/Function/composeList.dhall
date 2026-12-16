{-|
Composes a list of functions starting from the left.
-}
let compose =
        missing
          sha256:9ba9ba19effbfb8aeee2e18599bcb27ce247c520b56aff9d289a66f70650f9ea
      ? ./compose.dhall

let identity =
        missing
          sha256:07b691c560511e119a736d0f7626e380cb2f777cef43bf0dc3fe7e3b192cba90
      ? ./identity.dhall

let composeList
    : ∀(a : Type) → List (a → a) → a → a
    = λ(a : Type) →
      λ(functions : List (a → a)) →
        List/fold (a → a) functions (a → a) (compose a a a) (identity a)

let example0 =
        assert
      :   composeList
            Natural
            [ λ(x : Natural) → x * 2, λ(x : Natural) → x + 1 ]
            1
        ≡ 3

let property0 =
      λ(a : Type) →
      λ(f : a → a) →
      λ(g : a → a) →
      λ(h : a → a) →
        assert : composeList a [ f, g, h ] ≡ (λ(x : a) → h (g (f x)))

in  composeList
