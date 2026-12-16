--| `max a b` returns the larger of `a` or `b`
let lessThanEqual =
        missing
          sha256:fd4a84e0342ea6c77a7d7c6cb5501628f642fc84e86b7311953b3ac8a990bda9
      ? ./lessThanEqual.dhall

let max
    : Natural → Natural → Natural
    = λ(a : Natural) → λ(b : Natural) → if lessThanEqual a b then b else a

let example0 = assert : max 1 2 ≡ 2

let example1 = assert : max 2 1 ≡ 2

let property0 = λ(n : Natural) → assert : max n n ≡ n

let property1 = λ(n : Natural) → assert : max 0 n ≡ n

in  max
