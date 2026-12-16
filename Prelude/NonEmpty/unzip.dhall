--| Unzip a `NonEmpty` list into two separate `NonEmpty` lists
let NonEmpty =
        missing
          sha256:10830b7221a837555a6bda8dee1197ccb0d6ad9fca26d7ead795a4ad4197f1e3
      ? ./Type.dhall

let NonEmpty/map =
        missing
          sha256:4c62d689f48a8c3481931b6ca1bd5f5b382fd34a7d2b04c2c1596972ef282467
      ? ./map.dhall

let unzip
    : ∀(a : Type) →
      ∀(b : Type) →
      NonEmpty { _1 : a, _2 : b } →
        { _1 : NonEmpty a, _2 : NonEmpty b }
    = λ(a : Type) →
      λ(b : Type) →
      λ(xs : NonEmpty { _1 : a, _2 : b }) →
        { _1 =
            NonEmpty/map
              { _1 : a, _2 : b }
              a
              (λ(x : { _1 : a, _2 : b }) → x._1)
              xs
        , _2 =
            NonEmpty/map
              { _1 : a, _2 : b }
              b
              (λ(x : { _1 : a, _2 : b }) → x._2)
              xs
        }

let example0 =
        assert
      :   unzip
            Text
            Bool
            { head = { _1 = "ABC", _2 = True }
            , tail = [ { _1 = "DEF", _2 = False }, { _1 = "GHI", _2 = True } ]
            }
        ≡ { _1 = { head = "ABC", tail = [ "DEF", "GHI" ] }
          , _2 = { head = True, tail = [ False, True ] }
          }

let example1 =
        assert
      :   unzip
            Text
            Bool
            { head = { _1 = "ABC", _2 = True }
            , tail = [] : List { _1 : Text, _2 : Bool }
            }
        ≡ { _1 = { head = "ABC", tail = [] : List Text }
          , _2 = { head = True, tail = [] : List Bool }
          }

in  unzip
