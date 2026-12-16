--| Build a Text by copying the given Text the specified number of times
let concat =
        missing
          sha256:0074804437ba7fc8052c80e5b577371ce87419eddb7a1d887903043f176f2ade
      ? ./concat.dhall

let List/replicate =
        missing
          sha256:477301f812180384165fe485d26b0ee391ec8592bf14b296e593b2f1e411ebf2
      ? ../List/replicate.dhall

let replicate
    : Natural → Text → Text
    = λ(num : Natural) → λ(text : Text) → concat (List/replicate num Text text)

let example0 = assert : replicate 3 "foo" ≡ "foofoofoo"

let property = λ(text : Text) → assert : replicate 0 text ≡ ""

in  replicate
