--| An empty `Map` of the given key and value types
let Map =
        missing
          sha256:eb586ac70696cc35c231e291c93017b2420e1fe9ad5a75c98f8eaf4822e62ebc
      ? ./Type.dhall

let empty
    : ∀(k : Type) → ∀(v : Type) → Map k v
    = λ(k : Type) → λ(v : Type) → [] : Map k v

let example0 =
      assert : empty Text Bool ≡ ([] : List { mapKey : Text, mapValue : Bool })

in  empty
