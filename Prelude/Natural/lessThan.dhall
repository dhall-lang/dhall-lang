--| `lessThan` checks if one Natural is strictly less than another.
let greaterThanEqual =
        missing
          sha256:caed6342ed5d2cc5beaaafac9a323f66c0e48f1baf0c3b60859b0fd6a8ff2824
      ? ./greaterThanEqual.dhall

let Bool/not =
        missing
          sha256:f6f01e27ea5ff03c231b75dffff1eefb6d2f7f2933661df89783a6fb6d8ecad9
      ? ../Bool/not.dhall

let lessThan
    : Natural → Natural → Bool
    = λ(x : Natural) → λ(y : Natural) → Bool/not (greaterThanEqual x y)

let example0 = assert : lessThan 5 6 ≡ True

let example1 = assert : lessThan 5 5 ≡ False

let example2 = assert : lessThan 5 4 ≡ False

let property0 = λ(n : Natural) → assert : lessThan n 0 ≡ False

let property1 = λ(n : Natural) → assert : lessThan n n ≡ False

in  lessThan
