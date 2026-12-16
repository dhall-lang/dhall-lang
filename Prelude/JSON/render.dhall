{-|
Render a `JSON` value as `Text`

This is useful for debugging `JSON` values or for tests.  For anything
more sophisticated you should use `dhall-to-json` or `dhall-to-yaml`
-}
let JSON =
        missing
          sha256:2b2bb48842fdd69ace3e0d5941691a7778c2e00fa4c2a2b3394585e77683ea40
      ? ./core.dhall

let renderAs =
        missing
          sha256:9090ec1724174e98f1d62f3545afcb39d1c4ae7153685d9b78e3a85526a34849
      ? ./renderAs.dhall

let Format =
        missing
          sha256:83d95514fe6ec8961be4bd56d33d4f3491c424526e514b545c3eaf6fcbeb1895
      ? ./Format.dhall

let render
    : JSON.Type → Text
    = renderAs Format.JSON

let example0 =
      let data =
              assert
            :   render
                  ( JSON.array
                      [ JSON.bool True
                      , JSON.string "Hello"
                      , JSON.object
                          [ { mapKey = "foo", mapValue = JSON.null }
                          , { mapKey = "bar", mapValue = JSON.double 1.0 }
                          ]
                      ]
                  )
              ≡ ''
                [
                  true,
                  "Hello",
                  {
                    "foo": null,
                    "bar": 1.0
                  }
                ]
                ''

      in  True

in  render
