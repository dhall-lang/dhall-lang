--| Prepare a union value for JSON- or YAML-encoding with the nested layout
let Nesting =
        missing
          sha256:484c35116d6ecf8d41342221db598891fed0cbafd5e9521d993de002bf2852aa
      ? ./Nesting.dhall

let Tagged =
        missing
          sha256:a3cc4a65e83f83c6e5fcb664fbc4fc84a99cab6f3d9a7ab26b0dee6002cd6631
      ? ./Tagged.dhall

let tagNested
    : Text → Text → ∀(a : Type) → a → Tagged a
    = λ(contentsFieldName : Text) →
      λ(tagFieldName : Text) →
      λ(a : Type) →
      λ(contents : a) →
        { nesting = Nesting.Nested contentsFieldName
        , field = tagFieldName
        , contents
        }

let example0 =
      let Example = < Left : { foo : Natural } | Right : { bar : Bool } >

      in    assert
          :   tagNested "value" "name" Example (Example.Left { foo = 2 })
            ≡ { field = "name"
              , nesting = Nesting.Nested "value"
              , contents = Example.Left { foo = 2 }
              }

in  tagNested
