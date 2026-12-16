--| `lessThan` checks if one Integer is less than another.
let greaterThan =
        missing
          sha256:dd27d9f6e5757875a4bc2ba4d19671560fac678bb9c894552ee463834e94f39c
      ? ./greaterThan.dhall

let lessThan
    : Integer → Integer → Bool
    = λ(x : Integer) → λ(y : Integer) → greaterThan y x

let example0 = assert : lessThan +5 +6 ≡ True

let example1 = assert : lessThan +5 +5 ≡ False

let example2 = assert : lessThan +5 +4 ≡ False

let example3 = assert : lessThan -5 +8 ≡ True

let example4 = assert : lessThan -5 -3 ≡ True

let example5 = assert : lessThan -3 -5 ≡ False

let example6 = assert : lessThan -3 -3 ≡ False

in  lessThan
