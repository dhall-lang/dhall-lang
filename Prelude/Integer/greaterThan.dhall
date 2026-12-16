--| `greaterThan` checks if one Integer is greater than another.
let Bool/not =
        missing
          sha256:f6f01e27ea5ff03c231b75dffff1eefb6d2f7f2933661df89783a6fb6d8ecad9
      ? ../Bool/not.dhall

let lessThanEqual =
        missing
          sha256:6684bfbb92e274523f24b8e86e948d67314c68ac377de72ed3b69c4edd7f6781
      ? ./lessThanEqual.dhall

let greaterThan
    : Integer → Integer → Bool
    = λ(x : Integer) → λ(y : Integer) → Bool/not (lessThanEqual x y)

let example0 = assert : greaterThan +5 +6 ≡ False

let example1 = assert : greaterThan +5 +5 ≡ False

let example2 = assert : greaterThan +5 +4 ≡ True

let example3 = assert : greaterThan -5 +8 ≡ False

let example4 = assert : greaterThan -5 -3 ≡ False

let example5 = assert : greaterThan -3 -5 ≡ True

let example6 = assert : greaterThan -3 -3 ≡ False

in  greaterThan
