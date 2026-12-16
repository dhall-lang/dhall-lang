{-|
Transform a `NonEmpty` list by applying a function to each element and
flattening the results
-}
let NonEmpty =
        missing
          sha256:10830b7221a837555a6bda8dee1197ccb0d6ad9fca26d7ead795a4ad4197f1e3
      ? ./Type.dhall

let NonEmpty/toList =
        missing
          sha256:50f864f1a9daf6555aa5b3ba6b55331451c175bf8da6f0e69dae8593b056b641
      ? ./toList.dhall

let List/concatMap =
        missing
          sha256:7f2bbad0098af94c63bb304e3cb1070954dc070bb15aa1d5c71ea182ec735917
      ? ../List/concatMap.dhall

let concatMap
    : ∀(a : Type) → ∀(b : Type) → (a → NonEmpty b) → NonEmpty a → NonEmpty b
    = λ(a : Type) →
      λ(b : Type) →
      λ(f : a → NonEmpty b) →
      λ(xs : NonEmpty a) →
        let ys = f xs.head

        in  { head = ys.head
            , tail =
                  ys.tail
                # List/concatMap
                    a
                    b
                    (λ(x : a) → NonEmpty/toList b (f x))
                    xs.tail
            }

let example0 =
        assert
      :   concatMap
            Natural
            Natural
            (λ(n : Natural) → { head = n, tail = [ n ] })
            { head = 2, tail = [ 3, 5 ] }
        ≡ { head = 2, tail = [ 2, 3, 3, 5, 5 ] }

let example1 =
        assert
      :   concatMap
            Natural
            Natural
            (λ(n : Natural) → { head = n, tail = [ n ] })
            { head = 2, tail = [] : List Natural }
        ≡ { head = 2, tail = [ 2 ] }

in  concatMap
