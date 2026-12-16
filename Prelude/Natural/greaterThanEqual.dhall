{-|
`greaterThanEqual` checks if one Natural is greater than or equal to another.
-}
let lessThanEqual =
        missing
          sha256:fd4a84e0342ea6c77a7d7c6cb5501628f642fc84e86b7311953b3ac8a990bda9
      ? ./lessThanEqual.dhall

let greaterThanEqual
    : Natural → Natural → Bool
    = λ(x : Natural) → λ(y : Natural) → lessThanEqual y x

let example0 = assert : greaterThanEqual 5 6 ≡ False

let example1 = assert : greaterThanEqual 5 5 ≡ True

let example2 = assert : greaterThanEqual 5 4 ≡ True

let property0 = λ(n : Natural) → assert : greaterThanEqual n 0 ≡ True

let property1 = λ(n : Natural) → assert : greaterThanEqual n n ≡ True

in  greaterThanEqual
