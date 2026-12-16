--| Turn a `Map k (Optional v)` into a `Map k v` by dropping all
--  entries with value `None`.
let List/concatMap =
        missing
          sha256:7f2bbad0098af94c63bb304e3cb1070954dc070bb15aa1d5c71ea182ec735917
      ? ../List/concatMap.dhall

let Map/Entry =
        missing
          sha256:02b9a886b0a51a45c2a251cffefadfd1bf85f9394d3118a48504751b77dbd0bd
      ? ./Entry.dhall

let Map/Type =
        missing
          sha256:eb586ac70696cc35c231e291c93017b2420e1fe9ad5a75c98f8eaf4822e62ebc
      ? ./Type.dhall

let unpackOptionals
    : ∀(k : Type) → ∀(v : Type) → Map/Type k (Optional v) → Map/Type k v
    = λ(k : Type) →
      λ(v : Type) →
        List/concatMap
          (Map/Entry k (Optional v))
          (Map/Entry k v)
          ( λ(e : Map/Entry k (Optional v)) →
              merge
                { None = [] : Map/Type k v
                , Some = λ(v : v) → [ { mapKey = e.mapKey, mapValue = v } ]
                }
                e.mapValue
          )

let example0 =
        assert
      :   unpackOptionals
            Text
            Text
            (toMap { foo = Some "bar", baz = None Text })
        ≡ toMap { foo = "bar" }

in  unpackOptionals
