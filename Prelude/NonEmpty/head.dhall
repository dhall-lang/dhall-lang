--| Retrieve the first element of the `NonEmpty` list
let NonEmpty =
        missing
          sha256:10830b7221a837555a6bda8dee1197ccb0d6ad9fca26d7ead795a4ad4197f1e3
      ? ./Type.dhall

let head
    : ∀(a : Type) → NonEmpty a → a
    = λ(a : Type) → λ(xs : NonEmpty a) → xs.head

let example = assert : head Natural { head = 0, tail = [ 1, 2 ] } ≡ 0

in  head
