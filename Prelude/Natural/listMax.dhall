{-|
`listMax` returns the largest element of a `List` or `None Natural` if the
`List` is empty
-}
let max =
        missing
          sha256:23f1932c3a8c05894e6c9b0a02c08daec7f2bf38c3dff65553d5b2c7524c1878
      ? ./max.dhall

let Optional/map =
        missing
          sha256:e9186f54841fadb6d7bce37aa3be2c17811d156858a27b6e61abf58067fecca0
      ? ../Optional/map.dhall

let listMax
    : List Natural → Optional Natural
    = λ(xs : List Natural) →
        Optional/map
          Natural
          Natural
          (λ(n : Natural) → List/fold Natural xs Natural max n)
          (List/head Natural xs)

let example0 = assert : listMax [ 1, 2 ] ≡ Some 2

let example1 = assert : listMax ([] : List Natural) ≡ None Natural

let property0 = λ(n : Natural) → assert : listMax [ n ] ≡ Some n

in  listMax
