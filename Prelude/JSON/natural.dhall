{-|
Create a JSON number from a Dhall `Natural`

```
let JSON = ./package.dhall
in  JSON.render (JSON.natural 42)
= "42"
```
-}
let JSON =
        missing
          sha256:544f20babf13e97f32a864308a2dd226abde641b339c9d5d4cc9946be0475e49
      ? ./Type.dhall

let natural
    : Natural → JSON
    = λ(x : Natural) →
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
        json.integer (Natural/toInteger x)

in  natural
