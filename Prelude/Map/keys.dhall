--| Get all of the keys of a `Map` as a `List`
let Map =
      ./Type.dhall
        sha256:210c7a9eba71efbb0f7a66b3dcf8b9d3976ffc2bc0e907aadfb6aa29c333e8ed

let Entry =
      ./Entry.dhall
        sha256:f334283bdd9cd88e6ea510ca914bc221fc2dab5fb424d24514b2e0df600d5346

let List/map =
      ../List/map
        sha256:669558f0f6625016640a477a371dfcb246cfb0efc3e3d390a13a7138e0b37f3f

let keys
    : ∀(k : Type) → ∀(v : Type) → Map k v → List k
    = λ(k : Type) →
      λ(v : Type) →
        List/map (Entry k v) k (λ(x : Entry k v) → x.mapKey)

let example0 =
        assert
      :   keys
            Text
            Natural
            [ { mapKey = "A", mapValue = 2 }
            , { mapKey = "B", mapValue = 3 }
            , { mapKey = "C", mapValue = 5 }
            ]
        ≡ [ "A", "B", "C" ]

let example1 =
        assert
      :   keys Text Natural ([] : List { mapKey : Text, mapValue : Natural })
        ≡ ([] : List Text)

in  keys
