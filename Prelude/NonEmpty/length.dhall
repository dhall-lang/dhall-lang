--| Returns the number of elements in a `NonEmpty` list
let NonEmpty =
        missing
          sha256:10830b7221a837555a6bda8dee1197ccb0d6ad9fca26d7ead795a4ad4197f1e3
      ? ./Type.dhall

let length
    : ∀(a : Type) → NonEmpty a → Natural
    = λ(a : Type) → λ(xs : NonEmpty a) → List/length a xs.tail + 1

let example0 = assert : length Natural { head = 0, tail = [ 1, 2 ] } ≡ 3

let example1 =
      assert : length Natural { head = 0, tail = [] : List Natural } ≡ 1

in  length
