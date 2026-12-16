{-|
Return a Text with the number of spaces specified.

This function is particularly helpful when trying to generate Text where
whitespace is significant, i.e. with nested indentation.
-}
let replicate =
      ./replicate.dhall
        sha256:988531428c8e0be86e996fb6f59141b670c4f5762cb0f76142ebb237f64a7a15

let spaces
    : Natural → Text
    = λ(a : Natural) → replicate a " "

let example0 = assert : spaces 1 ≡ " "

let example1 = assert : spaces 0 ≡ ""

in  spaces
