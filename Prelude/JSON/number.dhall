{-|
Create a JSON number from a Dhall `Double`

```
let JSON = ./package.dhall
in  JSON.render (JSON.number 42.0)
= "42.0"

let JSON = ./package.dhall
in  JSON.render (JSON.number -1.5e-10)
= "-1.5e-10"
```
-}
let JSON =
        missing
          sha256:544f20babf13e97f32a864308a2dd226abde641b339c9d5d4cc9946be0475e49
      ? ./Type.dhall

let double =
        missing
          sha256:61d61f4c10bcdd74ab19eedfa09785608390ae8aab16a6e02d7742c66ced35b1
      ? ./double.dhall

let number
    : Double → JSON
    = double

in  number
