--| Apply a function across a list, keeping only the `Some` results.
let List/unpackOptionals =
        missing
          sha256:badaca27f339540a7bf1865c76a78eb36b35502b47673e8534f94ea5afd1ce78
      ? ./unpackOptionals.dhall

let List/map =
        missing
          sha256:791ef885c10c602ac1900b0b729565e0769bad85a73d00408f0229f4925c7ad3
      ? ./map.dhall

let mapMaybe
    : ∀(a : Type) → ∀(b : Type) → (a → Optional b) → List a → List b
    = λ(a : Type) →
      λ(b : Type) →
      λ(f : a → Optional b) →
      λ(xs : List a) →
        List/unpackOptionals b (List/map a (Optional b) f xs)

let property =
      λ(a : Type) →
      λ(b : Type) →
      λ(f : a → Optional b) →
        assert : mapMaybe a b f ([] : List a) ≡ ([] : List b)

let example0 =
        assert
      :   mapMaybe
            Natural
            Text
            ( λ(n : Natural) →
                if Natural/isZero n then None Text else Some (Natural/show n)
            )
            [ 0, 1, 2, 3 ]
        ≡ [ "1", "2", "3" ]

in  mapMaybe
