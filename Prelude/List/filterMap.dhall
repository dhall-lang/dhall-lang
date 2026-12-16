--| Transform a list by applying a function to each element and omitting None results.
let List/concatMap =
        missing
          sha256:7f2bbad0098af94c63bb304e3cb1070954dc070bb15aa1d5c71ea182ec735917
      ? ./concatMap.dhall

let Optional/toList =
        missing
          sha256:65d5e5b78ff88fc5e4865865b5da61ce276058a8a0af8c48073fdb2f342ed6db
      ? ../Optional/toList.dhall

let filterMap
    : ∀(a : Type) → ∀(b : Type) → (a → Optional b) → List a → List b
    = λ(a : Type) →
      λ(b : Type) →
      λ(f : a → Optional b) →
        List/concatMap a b (λ(x : a) → Optional/toList b (f x))

let example0 =
        assert
      :   filterMap
            (List Natural)
            Natural
            (List/head Natural)
            [ [ 1 ], [] : List Natural, [ 3, 4 ] ]
        ≡ [ 1, 3 ]

let example1 =
      let Example = < Left : Bool | Right : Natural >

      in    assert
          :   filterMap
                Example
                Natural
                ( λ(x : Example) →
                    merge
                      { Left = λ(_ : Bool) → None Natural
                      , Right = λ(n : Natural) → Some n
                      }
                      x
                )
                [ Example.Left False, Example.Right 2, Example.Left True ]
            ≡ [ 2 ]

in  filterMap
