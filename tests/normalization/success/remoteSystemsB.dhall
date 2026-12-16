let _ = List Text

let _ = Optional Text

let _ =
      { cores : Natural
      , host : Text
      , key : Text
      , mandatoryFeatures : _@1
      , platforms : _@1
      , speedFactor : Natural
      , supportedFeatures : _@1
      , user : _
      }

let _ = λ(_ : Text) → _

let _ = { Empty = "", NonEmpty = _ }

let _ = List/fold Text

let _ = < Empty | NonEmpty : Text >

let _ = _.NonEmpty

let _ =
      λ(_ : Text) →
        let _ = _@1 _

        let _ = λ(_ : Text) → let _ = "${_@2},${_}" let _ = _@4 _ in _

        let _ = { Empty = _@1, NonEmpty = _ }

        let _ = λ(_ : _@5) → let _ = merge _@1 _ in _

        in  _

in  λ(_ : List _@6) →
      List/fold
        _@7
        _
        Text
        ( λ(_ : _@7) →
          λ(_ : Text) →
            ''
            ${merge
                { None = _@1.host, Some = λ(_ : Text) → "${_}@${_@2.host}" }
                _@1.user} ${merge
                              _@7
                              ( _@6 _@1.platforms _@5 _@3 _@5.Empty
                              )} ${_@1.key} ${Integer/show
                                                ( Natural/toInteger _@1.cores
                                                )} ${Integer/show
                                                       ( Natural/toInteger
                                                           _@1.speedFactor
                                                       )} ${merge
                                                              _@7
                                                              ( _@6
                                                                  _@1.supportedFeatures
                                                                  _@5
                                                                  _@3
                                                                  _@5.Empty
                                                              )} ${merge
                                                                     _@7
                                                                     ( _@6
                                                                         _@1.mandatoryFeatures
                                                                         _@5
                                                                         _@3
                                                                         _@5.Empty
                                                                     )}
            ${_}''
        )
        ""
