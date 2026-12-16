--| `lessThan` checks if one Integer is less than another.
let greaterThan =
      ./greaterThan.dhall
        sha256:82cb1f629da7d4be0bf5da70eaa105f15b9835b7e4085f04a833c03d4f3ee001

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
