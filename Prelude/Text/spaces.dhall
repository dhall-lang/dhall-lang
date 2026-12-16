{-|
Return a Text with the number of spaces specified.

This function is particularly helpful when trying to generate Text where
whitespace is significant, i.e. with nested indentation.
-}
let replicate =
        missing
          sha256:beada48b0c49a6b567518da50dbf62ef307e3382e16283ebeb9be8de56a460c3
      ? ./replicate.dhall

let spaces
    : Natural → Text
    = λ(a : Natural) → replicate a " "

let example0 = assert : spaces 1 ≡ " "

let example1 = assert : spaces 0 ≡ ""

in  spaces
