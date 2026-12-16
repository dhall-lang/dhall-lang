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

in  λ(_ : List _@5) →
      List/fold
        _@6
        _
        Text
        ( λ(_ : _@6) →
          λ(_ : Text) →
            ''
            ${merge
                { None = _@1.host, Some = λ(_ : Text) → "${_}@${_@2.host}" }
                _@1.user} ${merge
                              _@6
                              ( _@5
                                  _@1.platforms
                                  _@4
                                  ( λ(_ : Text) →
                                    λ(_ : _@5) →
                                      merge
                                        { Empty = _@5 _@1
                                        , NonEmpty =
                                            λ(_ : Text) → _@6 "${_@2},${_}"
                                        }
                                        _
                                  )
                                  _@4.Empty
                              )} ${_@1.key} ${Integer/show
                                                ( Natural/toInteger _@1.cores
                                                )} ${Integer/show
                                                       ( Natural/toInteger
                                                           _@1.speedFactor
                                                       )} ${merge
                                                              _@6
                                                              ( _@5
                                                                  _@1.supportedFeatures
                                                                  _@4
                                                                  ( λ ( _
                                                                      : Text
                                                                      ) →
                                                                    λ(_ : _@5) →
                                                                      merge
                                                                        { Empty =
                                                                            _@5
                                                                              _@1
                                                                        , NonEmpty =
                                                                            λ ( _
                                                                              : Text
                                                                              ) →
                                                                              _@6
                                                                                "${_@2},${_}"
                                                                        }
                                                                        _
                                                                  )
                                                                  _@4.Empty
                                                              )} ${merge
                                                                     _@6
                                                                     ( _@5
                                                                         _@1.mandatoryFeatures
                                                                         _@4
                                                                         ( λ ( _
                                                                             : Text
                                                                             ) →
                                                                           λ ( _
                                                                             : _@5
                                                                             ) →
                                                                             merge
                                                                               { Empty =
                                                                                   _@5
                                                                                     _@1
                                                                               , NonEmpty =
                                                                                   λ ( _
                                                                                     : Text
                                                                                     ) →
                                                                                     _@6
                                                                                       "${_@2},${_}"
                                                                               }
                                                                               _
                                                                         )
                                                                         _@4.Empty
                                                                     )}
            ${_}''
        )
        ""
