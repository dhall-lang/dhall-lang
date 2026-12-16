{-|
Returns `True` for `+0` and any positive `Integer`.

`nonNegative` is more efficient than `./greaterThanEqual +0` or `./greaterThan -1`.
-}
let nonPositive =
        missing
          sha256:c410b952a3126497719475222b5a51b92f319df706210d79e16a8b16eb188f25
      ? ./nonPositive.dhall

let nonNegative
    : Integer → Bool
    = λ(n : Integer) → nonPositive (Integer/negate n)

let example0 = assert : nonNegative +1 ≡ True

let example1 = assert : nonNegative +0 ≡ True

let example2 = assert : nonNegative -1 ≡ False

in  nonNegative
