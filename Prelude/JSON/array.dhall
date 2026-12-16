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
      ./Type.dhall
        sha256:40edbc9371979426df63e064333b02689b969c4cfbbccfa481216d2d1a6e9759

let List/map =
      ../List/map.dhall
        sha256:669558f0f6625016640a477a371dfcb246cfb0efc3e3d390a13a7138e0b37f3f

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
