{-|
Create a JSON array from a `List` of JSON values

```
let JSON = ./package.dhall
in  JSON.render (JSON.array [ JSON.double 1.0, JSON.bool True ])
= "[ 1.0, true ]"

let JSON/Type = ./Type
let JSON = ./package.dhall
in  JSON.render (JSON.array ([] : List JSON/Type))
= "[ ]"
```
-}
let JSON =
        missing
          sha256:544f20babf13e97f32a864308a2dd226abde641b339c9d5d4cc9946be0475e49
      ? ./Type.dhall

let List/map =
        missing
          sha256:791ef885c10c602ac1900b0b729565e0769bad85a73d00408f0229f4925c7ad3
      ? ../List/map.dhall

let array
    : List JSON → JSON
    = λ(x : List JSON) →
      λ(JSON : Type) →
      λ ( json
        : { array : List JSON → JSON
          , bool : Bool → JSON
          , double : Double → JSON
          , integer : Integer → JSON
          , null : JSON
          , object : List { mapKey : Text, mapValue : JSON } → JSON
          , string : Text → JSON
          }
        ) →
        json.array (List/map JSON@1 JSON (λ(j : JSON@1) → j JSON json) x)

in  array
