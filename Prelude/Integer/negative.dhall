{-|
Returns `True` for any `Integer` less than `+0`.

`negative` is more efficient than `./lessThan +0` or `./lessThanEqual -1`.
-}
let positive =
        missing
          sha256:248ffdb144c64b1a84039f34c0faedc85afb1a96ca8c5a27c48bc0c148b90670
      ? ./positive.dhall

let negative
    : Integer → Bool
    = λ(n : Integer) → positive (Integer/negate n)

let example0 = assert : negative +1 ≡ False

let example1 = assert : negative +0 ≡ False

let example2 = assert : negative -1 ≡ True

in  negative
