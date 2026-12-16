{-|
A record of functions useful for constructing `JSON` values.

This is only a subset of what `package.dhall` exports. If you are not writing a
JSON prelude function, you should use the `package.dhall` file instead.

It is used internally by `render`, `renderYAML` and `omitNullFields` instead of
`package.dhall` to avoid import cycles.
-}
{ Type =
      missing
        sha256:544f20babf13e97f32a864308a2dd226abde641b339c9d5d4cc9946be0475e49
    ? ./Type.dhall
, Tagged =
      missing
        sha256:a3cc4a65e83f83c6e5fcb664fbc4fc84a99cab6f3d9a7ab26b0dee6002cd6631
    ? ./Tagged.dhall
, Nesting =
      missing
        sha256:484c35116d6ecf8d41342221db598891fed0cbafd5e9521d993de002bf2852aa
    ? ./Nesting.dhall
, keyText =
      missing
        sha256:43072bfdbb045c53f5e07bb6d1ae53bdcf67ea0f37a36849e0fee00a6c111337
    ? ./keyText.dhall
, keyValue =
      missing
        sha256:ad02cdd0b951b7a5fb9f7951947104da8fd74047f6d9ccdd95ca1a295e594cd5
    ? ./keyValue.dhall
, string =
      missing
        sha256:5cf725effd6465975d82fa26a1318a24ee539dbbe79d84b6a135ab5d75ca1a48
    ? ./string.dhall
, number =
      missing
        sha256:61d61f4c10bcdd74ab19eedfa09785608390ae8aab16a6e02d7742c66ced35b1
    ? ./number.dhall
, double =
      missing
        sha256:61d61f4c10bcdd74ab19eedfa09785608390ae8aab16a6e02d7742c66ced35b1
    ? ./double.dhall
, integer =
      missing
        sha256:0da98d58292fb184eb59db11676c368d0d977f34009fa777542de1040bc86070
    ? ./integer.dhall
, natural =
      missing
        sha256:e3241f784b424caa0ec45b2b94321dc240b56c1fa5f4ce01f54bec3a117c2400
    ? ./natural.dhall
, object =
      missing
        sha256:1ef099aeac464769868e29ea31f794d8caf9b88c77440b30c45cd6c693fbc1d4
    ? ./object.dhall
, array =
      missing
        sha256:f49d9a7cd898a25fc734d38107e67284721bb426520498f493369e84214327a5
    ? ./array.dhall
, bool =
      missing
        sha256:81b03f581300ee54c4053815b06e9ce4fb7e0c167cf9a48b3d7d86eb4cd9b388
    ? ./bool.dhall
, null =
      missing
        sha256:3cd231a2cb6adb12ca3e795736996ddb2e7da49e8a2250246df5db49bc4242ad
    ? ./null.dhall
, renderInteger =
      missing
        sha256:c1952a5bb7bfab60cbab2130327823aa1b00b60ddc617714ebc1da9c583bd0ab
    ? ./renderInteger.dhall
}
