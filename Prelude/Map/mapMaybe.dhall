--| Apply a function across the values of a `Map k v`, dropping
--  entries whose values return `None`.
let Map/empty =
      ./empty.dhall
        sha256:4c612558b8bbe8f955550ed3fb295d57b1b864c85cd52615b52d0ee0e9682e52

let Map/unpackOptionals =
      ./unpackOptionals.dhall
        sha256:9a15e910878bdac087e9228c9d1e01bd5807758eba120ab9cafb0501a16c9e7d

let Map/map =
      ./map.dhall
        sha256:b45b6631af88ec653a4a32106cac858e092ef493d3c1052ea8b64c053d7cffd2

let Map/Type =
      ./Type.dhall
        sha256:210c7a9eba71efbb0f7a66b3dcf8b9d3976ffc2bc0e907aadfb6aa29c333e8ed

let mapMaybe
    : ∀(k : Type) →
      ∀(a : Type) →
      ∀(b : Type) →
      (a → Optional b) →
      Map/Type k a →
        Map/Type k b
    = λ(k : Type) →
      λ(a : Type) →
      λ(b : Type) →
      λ(f : a → Optional b) →
      λ(m : Map/Type k a) →
        Map/unpackOptionals k b (Map/map k a (Optional b) f m)

let property =
      λ(k : Type) →
      λ(a : Type) →
      λ(b : Type) →
      λ(f : a → Optional b) →
        assert : mapMaybe k a b f (Map/empty k a) ≡ Map/empty k b

let example0 =
        assert
      :   mapMaybe
            Text
            Natural
            Text
            ( λ(n : Natural) →
                if Natural/isZero n then None Text else Some (Natural/show n)
            )
            (toMap { foo = 2, bar = 0 })
        ≡ toMap { foo = "2" }

in  mapMaybe
