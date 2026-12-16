--| `lessThanEqual` checks if one Integer is less than or equal to another.
let Natural/greaterThanEqual =
        missing
          sha256:caed6342ed5d2cc5beaaafac9a323f66c0e48f1baf0c3b60859b0fd6a8ff2824
      ? ../Natural/greaterThanEqual.dhall

let Natural/lessThanEqual =
        missing
          sha256:fd4a84e0342ea6c77a7d7c6cb5501628f642fc84e86b7311953b3ac8a990bda9
      ? ../Natural/lessThanEqual.dhall

let nonPositive =
        missing
          sha256:c410b952a3126497719475222b5a51b92f319df706210d79e16a8b16eb188f25
      ? ./nonPositive.dhall

let nonNegative =
        missing
          sha256:0887689762015fe299ffff917ab134e09325b786ce966f70aa3d53d633d5bfcc
      ? ./nonNegative.dhall

let lessThanEqual
    : Integer → Integer → Bool
    = λ(x : Integer) →
      λ(y : Integer) →
        if    nonPositive x
        then      nonNegative y
              ||  Natural/greaterThanEqual
                    (Integer/clamp (Integer/negate x))
                    (Integer/clamp (Integer/negate y))
        else  Natural/lessThanEqual (Integer/clamp x) (Integer/clamp y)

let example0 = assert : lessThanEqual +5 +6 ≡ True

let example1 = assert : lessThanEqual +5 +5 ≡ True

let example2 = assert : lessThanEqual +5 +4 ≡ False

let example3 = assert : lessThanEqual -5 +8 ≡ True

let example4 = assert : lessThanEqual -5 -3 ≡ True

let example5 = assert : lessThanEqual -3 -5 ≡ False

let example6 = assert : lessThanEqual -3 -3 ≡ True

in  lessThanEqual
