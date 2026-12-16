--| Truncate a list to the first `n` elements
let Natural/lessThan =
        missing
          sha256:bd63841e364b02aeeb76947b32bf53fe0364f487b2fd0af09f339e54c0cb4e20
      ? ../Natural/lessThan.dhall

let take
    : ∀(n : Natural) → ∀(a : Type) → List a → List a
    = λ(n : Natural) →
      λ(a : Type) →
      λ(xs : List a) →
        List/fold
          { index : Natural, value : a }
          (List/indexed a xs)
          (List a)
          ( λ(x : { index : Natural, value : a }) →
            λ(xs : List a) →
              if Natural/lessThan x.index n then [ x.value ] # xs else xs
          )
          ([] : List a)

let example = assert : take 2 Natural [ 2, 3, 5 ] ≡ [ 2, 3 ]

let example = assert : take 5 Natural [ 2, 3, 5 ] ≡ [ 2, 3, 5 ]

in  take
