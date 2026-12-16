{-|
Create an XML element value without child elements.

```
let XML = ./package.dhall

in  XML.render (XML.leaf { name = "foobar", attributes = XML.emptyAttributes })

= "<foobar/>"
```
-}
let XML =
        missing
          sha256:31e089a08da3bd3e37f0829b0a083918a6dc4abe9dd7593a4e361c2caf0f0b7c
      ? ./Type.dhall

let element =
        missing
          sha256:3cde6b1fbbabdebc6cb7647516c80e283f2e28f456db7a22000d66a5eadd24dd
      ? ./element.dhall

let leaf
    : { attributes : List { mapKey : Text, mapValue : Text }, name : Text } →
        XML
    = λ ( elem
        : { attributes : List { mapKey : Text, mapValue : Text }, name : Text }
        ) →
        element (elem ⫽ { content = [] : List XML })

in  leaf
