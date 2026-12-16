--| `equal` checks if two Naturals are equal.
let lessThanEqual =
        missing
          sha256:fd4a84e0342ea6c77a7d7c6cb5501628f642fc84e86b7311953b3ac8a990bda9
      ? ./lessThanEqual.dhall

let equal
    : Natural → Natural → Bool
    = λ(a : Natural) → λ(b : Natural) → lessThanEqual a b && lessThanEqual b a

let example0 = assert : equal 5 5 ≡ True

let example1 = assert : equal 5 6 ≡ False

let property0 = λ(n : Natural) → assert : equal n n ≡ True

in  equal
