--| `sort` sorts a `List` of `Natural`s in ascending order
let greaterThanEqual =
        missing
          sha256:caed6342ed5d2cc5beaaafac9a323f66c0e48f1baf0c3b60859b0fd6a8ff2824
      ? ./greaterThanEqual.dhall

let listMin =
        missing
          sha256:a207325dbb1e7047ec2fd8ff46302ec61df05973c444d51bae530796fe4d727e
      ? ./listMin.dhall

let List/partition =
        missing
          sha256:d044e46f85e327ae5ccf9bd2bebc1bea9d3911925401268aa2501d064fb39b43
      ? ../List/partition.dhall

let Accumulator = { sorted : List Natural, rest : List Natural }

let partitionMinima =
      λ(xs : List Natural) →
        merge
          { Some =
              λ(m : Natural) → List/partition Natural (greaterThanEqual m) xs
          , None = { true = [] : List Natural, false = [] : List Natural }
          }
          (listMin xs)

let test0 =
        assert
      : partitionMinima [ 2, 1, 1, 3 ] ≡ { true = [ 1, 1 ], false = [ 2, 3 ] }

let step =
      λ(x : Accumulator) →
        let p = partitionMinima x.rest

        in  { sorted = x.sorted # p.true, rest = p.false }

let test1 =
        assert
      :   step { sorted = [ 1, 1 ], rest = [ 2, 3 ] }
        ≡ { sorted = [ 1, 1, 2 ], rest = [ 3 ] }

let sort
    : List Natural → List Natural
    = λ(xs : List Natural) →
        let x =
              Natural/fold
                (List/length Natural xs)
                Accumulator
                step
                { sorted = [] : List Natural, rest = xs }

        in  x.sorted

let example0 = assert : sort ([] : List Natural) ≡ ([] : List Natural)

let example1 = assert : sort [ 1 ] ≡ [ 1 ]

let example2 = assert : sort [ 3, 2, 1, 3, 2, 1 ] ≡ [ 1, 1, 2, 2, 3, 3 ]

in  sort
