{-|
Zip two `NonEmpty` lists into a single `NonEmpty`

The resulting `NonEmpty` will have the length of the shortest of its arguments.
-}
let NonEmpty =
        missing
          sha256:10830b7221a837555a6bda8dee1197ccb0d6ad9fca26d7ead795a4ad4197f1e3
      ? ./Type.dhall

let List/zip =
        missing
          sha256:208c98c3e32447395f18105601a298b1e509faf9518dca510d2fd1562308c33e
      ? ../List/zip.dhall

let zip
    : ∀(a : Type) →
      NonEmpty a →
      ∀(b : Type) →
      NonEmpty b →
        NonEmpty { _1 : a, _2 : b }
    = λ(a : Type) →
      λ(xs : NonEmpty a) →
      λ(b : Type) →
      λ(ys : NonEmpty b) →
        { head = { _1 = xs.head, _2 = ys.head }
        , tail = List/zip a xs.tail b ys.tail
        }

let example0 =
        assert
      :   zip
            Text
            { head = "ABC", tail = [ "DEF", "GHI" ] }
            Natural
            { head = 1, tail = [ 2, 3 ] }
        ≡ { head = { _1 = "ABC", _2 = 1 }
          , tail = [ { _1 = "DEF", _2 = 2 }, { _1 = "GHI", _2 = 3 } ]
          }

let example1 =
        assert
      :   zip
            Text
            { head = "ABC", tail = [ "DEF" ] }
            Bool
            { head = True, tail = [] : List Bool }
        ≡ { head = { _1 = "ABC", _2 = True }
          , tail = [] : List { _1 : Text, _2 : Bool }
          }

let example2 =
        assert
      :   zip
            Text
            { head = "ABC", tail = [] : List Text }
            Natural
            { head = 1, tail = [ 2 ] }
        ≡ { head = { _1 = "ABC", _2 = 1 }
          , tail = [] : List { _1 : Text, _2 : Natural }
          }

in  zip
