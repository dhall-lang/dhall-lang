{-|
`listMin` returns the smallest element of a `List` or `None Natural` if the
`List` is empty
-}
let min =
        missing
          sha256:d2bf47891d2ce7914f8c1f4f38764982a91768ec5fe7dcddb4dc1a0d282d1cf4
      ? ./min.dhall

let Optional/map =
        missing
          sha256:e9186f54841fadb6d7bce37aa3be2c17811d156858a27b6e61abf58067fecca0
      ? ../Optional/map.dhall

let listMin
    : List Natural → Optional Natural
    = λ(xs : List Natural) →
        Optional/map
          Natural
          Natural
          ( λ(n : Natural) →
              if Natural/isZero n then n else List/fold Natural xs Natural min n
          )
          (List/head Natural xs)

let example0 = assert : listMin [ 0, 1 ] ≡ Some 0

let example1 = assert : listMin ([] : List Natural) ≡ None Natural

let example2 = assert : listMin [ 3, 2, 1 ] ≡ Some 1

let property0 = λ(n : Natural) → assert : listMin [ n ] ≡ Some n

in  listMin
