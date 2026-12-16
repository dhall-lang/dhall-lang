let Optional/fold =
        missing
          sha256:68629e0fcc29e73b8859124c727965e73b0cd9fc81204c9eb92096b0c51f5190
      ? ./fold.dhall

let Optional/null =
        missing
          sha256:3b22f0d3ad3203cbc81aeeea59f0c08f6391e8ac3f930ab38b7943ca3af0d08f
      ? ./null.dhall

let equal
    : forall (a : Type) -> (a -> a -> Bool) -> Optional a -> Optional a -> Bool
    = \(a : Type) ->
      \(compare : a -> a -> Bool) ->
      \(ox : Optional a) ->
      \(oy : Optional a) ->
        Optional/fold
          a
          ox
          Bool
          (\(x : a) -> Optional/fold a oy Bool (compare x) False)
          (Optional/null a oy)

in  equal
