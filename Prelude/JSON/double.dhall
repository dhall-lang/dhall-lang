{-|
Create a JSON number from a Dhall `Double`

```
let JSON = ./package.dhall
in  JSON.render (JSON.double 42.0)
= "42.0"

let JSON = ./package.dhall
in  JSON.render (JSON.double -1.5e-10)
= "-1.5e-10"
```
-}
let JSON =
        missing
          sha256:544f20babf13e97f32a864308a2dd226abde641b339c9d5d4cc9946be0475e49
      ? ./Type.dhall

let double
    : Double → JSON
    = λ(x : Double) →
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
        json.double x

in  double
