--| Apply a function across a list, keeping only the `Some` results.
let List/unpackOptionals =
      ./unpackOptionals.dhall
        sha256:53bd7fca3a7a9e2562578438aa47e1fa0b863ac18a1a7c5c7ed6434f781665bc

let List/map =
      ./map.dhall
        sha256:669558f0f6625016640a477a371dfcb246cfb0efc3e3d390a13a7138e0b37f3f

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
