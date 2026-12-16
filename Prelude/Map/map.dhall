--| Transform a `Map` by applying a function to each value
let Map =
        missing
          sha256:eb586ac70696cc35c231e291c93017b2420e1fe9ad5a75c98f8eaf4822e62ebc
      ? ./Type.dhall

let Entry =
        missing
          sha256:02b9a886b0a51a45c2a251cffefadfd1bf85f9394d3118a48504751b77dbd0bd
      ? ./Entry.dhall

let List/map =
        missing
          sha256:791ef885c10c602ac1900b0b729565e0769bad85a73d00408f0229f4925c7ad3
      ? ../List/map.dhall

let map
    : ∀(k : Type) → ∀(a : Type) → ∀(b : Type) → (a → b) → Map k a → Map k b
    = λ(k : Type) →
      λ(a : Type) →
      λ(b : Type) →
      λ(f : a → b) →
      λ(m : Map k a) →
        List/map
          (Entry k a)
          (Entry k b)
          ( λ(before : Entry k a) →
              { mapKey = before.mapKey, mapValue = f before.mapValue }
          )
          m

let example0 =
        assert
      :   map
            Text
            Natural
            Bool
            Natural/even
            [ { mapKey = "A", mapValue = 2 }
            , { mapKey = "B", mapValue = 3 }
            , { mapKey = "C", mapValue = 5 }
            ]
        ≡ [ { mapKey = "A", mapValue = True }
          , { mapKey = "B", mapValue = False }
          , { mapKey = "C", mapValue = False }
          ]

let example1 =
        assert
      :   map
            Text
            Natural
            Bool
            Natural/even
            ([] : List { mapKey : Text, mapValue : Natural })
        ≡ ([] : List { mapKey : Text, mapValue : Bool })

in  map
