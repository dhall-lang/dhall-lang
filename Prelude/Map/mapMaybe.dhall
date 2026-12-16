--| Apply a function across the values of a `Map k v`, dropping
--  entries whose values return `None`.
let Map/empty =
        missing
          sha256:113e6926e1285371a318ee398ebdda39048622064fe3c8a4f1eae73db69de42b
      ? ./empty.dhall

let Map/unpackOptionals =
        missing
          sha256:43206b9b2e68809ed3d66499739739f30d797516487e24d0095fefb0796f2c03
      ? ./unpackOptionals.dhall

let Map/map =
        missing
          sha256:da064701b34c8779fbe3643237b490f45aca3065a0f5acd934e33f62ebb4fbb2
      ? ./map.dhall

let Map/Type =
        missing
          sha256:eb586ac70696cc35c231e291c93017b2420e1fe9ad5a75c98f8eaf4822e62ebc
      ? ./Type.dhall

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
