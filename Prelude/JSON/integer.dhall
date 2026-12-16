{-|
Create a JSON number from a Dhall `Integer`

```
let JSON = ./package.dhall
in  JSON.render (JSON.integer -1)
= "-1"

let JSON = ./package.dhall
in  JSON.render (JSON.integer +2)
= "+2"
```
-}
let JSON =
        missing
          sha256:544f20babf13e97f32a864308a2dd226abde641b339c9d5d4cc9946be0475e49
      ? ./Type.dhall

let integer
    : Integer → JSON
    = λ(x : Integer) →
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
        json.integer x

in  integer
