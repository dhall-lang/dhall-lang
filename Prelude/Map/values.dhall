--| Get all of the values of a `Map` as a `List`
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

let values
    : ∀(k : Type) → ∀(v : Type) → Map k v → List v
    = λ(k : Type) →
      λ(v : Type) →
        List/map (Entry k v) v (λ(x : Entry k v) → x.mapValue)

let example0 =
        assert
      :   values
            Text
            Natural
            [ { mapKey = "A", mapValue = 2 }
            , { mapKey = "B", mapValue = 3 }
            , { mapKey = "C", mapValue = 5 }
            ]
        ≡ [ 2, 3, 5 ]

let example1 =
        assert
      :   values Text Natural ([] : List { mapKey : Text, mapValue : Natural })
        ≡ ([] : List Natural)

in  values
