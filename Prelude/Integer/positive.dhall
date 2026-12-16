{-|
Returns `True` for any `Integer` greater than `+0`.

`positive` is more efficient than `./greaterThan +0` or `./greaterThanEqual +1`.
-}
let not =
        missing
          sha256:f6f01e27ea5ff03c231b75dffff1eefb6d2f7f2933661df89783a6fb6d8ecad9
      ? ../Bool/not.dhall

let nonPositive =
        missing
          sha256:c410b952a3126497719475222b5a51b92f319df706210d79e16a8b16eb188f25
      ? ./nonPositive.dhall

let positive
    : Integer → Bool
    = λ(n : Integer) → not (nonPositive n)

let example0 = assert : positive +1 ≡ True

let example1 = assert : positive +0 ≡ False

let example2 = assert : positive -1 ≡ False

in  positive
