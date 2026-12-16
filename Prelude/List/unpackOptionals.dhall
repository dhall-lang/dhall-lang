--| Unpack Optionals in a List, omitting None items.
let List/filterMap =
      ./filterMap.dhall
        sha256:6c6aa3a24fed1c115dc7f884b39ff709d5c23d77b6e73443833dcad8f2f3c92f

let unpackOptionals
    : ∀(a : Type) → ∀(l : List (Optional a)) → List a
    = λ(a : Type) → List/filterMap (Optional a) a (λ(x : Optional a) → x)

let property1 =
      λ(a : Type) → λ(x : a) → assert : unpackOptionals a [ Some x ] ≡ [ x ]

let property2 =
      λ(a : Type) → assert : unpackOptionals a [ None a ] ≡ ([] : List a)

let example0 =
        assert
      : unpackOptionals Natural [ Some 1, None Natural, Some 3 ] ≡ [ 1, 3 ]

let example1 =
        assert
      :   unpackOptionals Natural ([] : List (Optional Natural))
        ≡ ([] : List Natural)

let example2 =
        assert
      :   unpackOptionals Natural [ None Natural, None Natural ]
        ≡ ([] : List Natural)

in  unpackOptionals
