--| Transform a `NonEmpty` list by applying a function to each element
let NonEmpty =
        missing
          sha256:10830b7221a837555a6bda8dee1197ccb0d6ad9fca26d7ead795a4ad4197f1e3
      ? ./Type.dhall

let List/map =
        missing
          sha256:791ef885c10c602ac1900b0b729565e0769bad85a73d00408f0229f4925c7ad3
      ? ../List/map.dhall

let map
    : ∀(a : Type) → ∀(b : Type) → (a → b) → NonEmpty a → NonEmpty b
    = λ(a : Type) →
      λ(b : Type) →
      λ(f : a → b) →
      λ(xs : NonEmpty a) →
        { head = f xs.head, tail = List/map a b f xs.tail }

let example0 =
        assert
      :   map Natural Bool Natural/even { head = 2, tail = [ 3, 5 ] }
        ≡ { head = True, tail = [ False, False ] }

let example1 =
        assert
      :   map Natural Bool Natural/even { head = 2, tail = [] : List Natural }
        ≡ { head = True, tail = [] : List Bool }

in  map
