let _s2 = List Bool

let _s3 = ∀(_b0 : _s2) → Bool

let _s16 = ∀(_b6 : Bool) → Bool

let _s17 = ∀(_b5 : Bool) → _s16

let _s108 = ∀(_b34 : Integer) → Integer

let _s109 = ∀(_b33 : Integer) → _s108

let _s110 = ∀(_b37 : Integer) → Bool

let _s111 = ∀(_b36 : Integer) → _s110

let _s115 = Optional Natural

let _s118 = ∀(_b58 : Type) → Type

let _s154 =
      ∀(_b59 : Type) →
        let _s120 = List _b59

        let _s121 = ∀(_b60 : _s120) → _b59

        let _s122 = ∀(_b61 : Bool) → _b59

        let _s123 = ∀(_b62 : Double) → _b59

        let _s124 = ∀(_b63 : Integer) → _b59

        let _s125 = { mapKey : Text, mapValue : _b59 }

        let _s126 = List _s125

        let _s127 = ∀(_b64 : _s126) → _b59

        let _s128 = ∀(_b65 : Text) → _b59

        let _s129 =
              { array : _s121
              , bool : _s122
              , double : _s123
              , integer : _s124
              , null : _b59
              , object : _s127
              , string : _s128
              }

        let _s130 = ∀(_b66 : _s129) → _b59

        in  _s130

let _s256 = { mapKey : Text, mapValue : Text }

let _s257 = ∀(_b104 : Text) → _s256

let _s258 = ∀(_b103 : Text) → _s257

let _s269 =
      ∀(_b105 : Type) →
        let _s261 = ∀(_b107 : _b105) → { mapKey : Text, mapValue : _b105 }

        in  ∀(_b106 : Text) → _s261

let _s467 = ∀(_b176 : _s154) → Text

let _s550 =
      ∀(_b206 : Type) →
        let _s543 =
              { contents : _b206
              , field : Text
              , nesting : < Inline | Nested : Text >
              }

        in  ∀(_b207 : _b206) → _s543

let _s670 =
      ∀(_b237 : Type) →
        let _s664 = List _b237 let _s665 = ∀(_b238 : _s664) → _s664 in _s665

let _s803 =
      ∀(_b267 : Type) →
        let _s795 = List _b267

        let _s796 = Optional _b267

        let _s797 = ∀(_b268 : _s795) → _s796

        in  _s797

let _s1362 =
      ∀(_b357 : Type) →
        let _s1356 = ∀(_b358 : _b357) → _b357 in ∀(_b359 : _s1356) → _s1356

let _s1364 = List Natural

let _s1366 = ∀(_b364 : Natural) → Bool

let _s1367 = ∀(_b363 : Natural) → _s1366

let _s1376 = ∀(_b383 : Natural) → Natural

let _s1377 = ∀(_b382 : Natural) → _s1376

let _s1471 =
      ∀(_b411 : Type) →
        let _s1464 = { head : _b411, tail : List _b411 }

        in  ∀(_b412 : _s1464) → _b411

let _s1715 = ∀(_b457 : Text) → Text

let _s1989 = ∀(_b520 : List Text) → Text

let _s2040 = List _s256

let _s2059 =
      ∀(_b551 : Type) →
        let _s2042 = List _b551

        let _s2043 = { attributes : _s2040, content : _s2042, name : Text }

        let _s2044 = ∀(_b552 : _s2043) → _b551

        let _s2045 = ∀(_b553 : Text) → _b551

        let _s2046 = { element : _s2044, rawText : _s2045, text : _s2045 }

        let _s2047 = ∀(_b555 : _s2046) → _b551

        in  _s2047

in  { Bool :
        { and : _s3
        , build :
            ∀ ( _b4
              : ∀(_b1 : Type) →
                  let _s7 = ∀(_b2 : _b1) → ∀(_b3 : _b1) → _b1 in _s7
              ) →
              Bool
        , equal : _s17
        , even : _s3
        , fold :
            ∀(_b8 : Bool) →
            ∀(_b1 : Type) →
              let _s7 = ∀(_b2 : _b1) → ∀(_b3 : _b1) → _b1 in _s7
        , not : _s16
        , odd : _s3
        , or : _s3
        , show : ∀(_b15 : Bool) → Text
        }
    , Date : { show : ∀(_b16 : Date) → Text }
    , Double : { show : ∀(_b17 : Double) → Text }
    , Function :
        { compose :
            ∀(_b18 : Type) →
            ∀(_b19 : Type) →
            ∀(_b20 : Type) →
            ∀(_b22 : ∀(_b21 : _b18) → _b19) →
            ∀(_b24 : ∀(_b23 : _b19) → _b20) →
            ∀(_b25 : _b18) →
              _b20
        , composeList :
            ∀(_b26 : Type) →
            ∀(_b28 : List (∀(_b27 : _b26) → _b26)) →
            ∀(_b27 : _b26) →
              _b26
        , identity : ∀(_b30 : Type) → ∀(_b31 : _b30) → _b30
        }
    , Integer :
        { abs : ∀(_b32 : Integer) → Natural
        , add : _s109
        , clamp : ∀(_b32 : Integer) → Natural
        , equal : _s111
        , greaterThan : _s111
        , greaterThanEqual : _s111
        , lessThan : _s111
        , lessThanEqual : _s111
        , multiply : _s109
        , negate : _s108
        , negative : _s110
        , nonNegative : _s110
        , nonPositive : _s110
        , positive : _s110
        , show : ∀(_b53 : Integer) → Text
        , subtract : _s109
        , toDouble : ∀(_b56 : Integer) → Double
        , toNatural : ∀(_b57 : Integer) → _s115
        }
    , JSON :
        { Nesting : Type
        , Tagged : _s118
        , Type : Type
        , array : ∀(_b67 : List _s154) → _s154
        , bool : ∀(_b76 : Bool) → _s154
        , double : ∀(_b85 : Double) → _s154
        , integer : ∀(_b94 : Integer) → _s154
        , keyText : _s258
        , keyValue : _s269
        , natural : ∀(_b108 : Natural) → _s154
        , null : _s154
        , number : ∀(_b85 : Double) → _s154
        , object : ∀(_b142 : List { mapKey : Text, mapValue : _s154 }) → _s154
        , omitNullFields : ∀(_b159 : _s154) → _s154
        , render : _s467
        , renderCompact : _s467
        , renderInteger : ∀(_b53 : Integer) → Text
        , renderYAML : _s467
        , string : ∀(_b196 : Text) → _s154
        , tagInline : ∀(_b205 : Text) → _s550
        , tagNested : ∀(_b208 : Text) → ∀(_b205 : Text) → _s550
        }
    , List :
        { all :
            ∀(_b212 : Type) →
              let _s563 = ∀(_b215 : List _b212) → Bool

              let _s564 = ∀(_b214 : ∀(_b213 : _b212) → Bool) → _s563

              in  _s564
        , any :
            ∀(_b212 : Type) →
              let _s563 = ∀(_b215 : List _b212) → Bool

              let _s564 = ∀(_b214 : ∀(_b213 : _b212) → Bool) → _s563

              in  _s564
        , build :
            ∀(_b220 : Type) →
            ∀ ( _b226
              : ∀(_b221 : Type) →
                ∀(_b224 : ∀(_b222 : _b220) → ∀(_b223 : _b221) → _b221) →
                ∀(_b223 : _b221) →
                  _b221
              ) →
              List _b220
        , concat : ∀(_b227 : Type) → ∀(_b228 : List (List _b227)) → List _b227
        , concatMap :
            ∀(_b229 : Type) →
            ∀(_b230 : Type) →
            ∀(_b232 : ∀(_b231 : _b229) → List _b230) →
            ∀(_b233 : List _b229) →
              List _b230
        , default :
            ∀(_b234 : Type) → ∀(_b235 : Optional (List _b234)) → List _b234
        , drop : ∀(_b236 : Natural) → _s670
        , empty : ∀(_b239 : Type) → List _b239
        , filter :
            ∀(_b240 : Type) →
            ∀(_b242 : ∀(_b241 : _b240) → Bool) →
            ∀(_b243 : List _b240) →
              List _b240
        , filterMap :
            ∀(_b244 : Type) →
            ∀(_b245 : Type) →
            ∀(_b247 : ∀(_b246 : _b244) → Optional _b245) →
            ∀(_b248 : List _b244) →
              List _b245
        , fold :
            ∀(_b249 : Type) →
            ∀(_b250 : List _b249) →
            ∀(_b251 : Type) →
            ∀(_b254 : ∀(_b252 : _b249) → ∀(_b253 : _b251) → _b251) →
            ∀(_b253 : _b251) →
              _b251
        , foldLeft :
            ∀(_b256 : Type) →
            ∀(_b257 : List _b256) →
            ∀(_b258 : Type) →
            ∀(_b261 : ∀(_b259 : _b258) → ∀(_b260 : _b256) → _b258) →
            ∀(_b262 : _b258) →
              _b258
        , generate :
            ∀(_b263 : Natural) →
            ∀(_b264 : Type) →
            ∀(_b266 : ∀(_b265 : Natural) → _b264) →
              List _b264
        , head : _s803
        , index : ∀(_b269 : Natural) → _s803
        , indexed :
            ∀(_b272 : Type) →
            ∀(_b273 : List _b272) →
              List { index : Natural, value : _b272 }
        , iterate :
            ∀(_b274 : Natural) →
            ∀(_b275 : Type) →
            ∀(_b277 : ∀(_b276 : _b275) → _b275) →
            ∀(_b278 : _b275) →
              List _b275
        , last : _s803
        , length : ∀(_b281 : Type) → ∀(_b282 : List _b281) → Natural
        , map :
            ∀(_b283 : Type) →
            ∀(_b284 : Type) →
            ∀(_b286 : ∀(_b285 : _b283) → _b284) →
            ∀(_b287 : List _b283) →
              List _b284
        , mapMaybe :
            ∀(_b288 : Type) →
            ∀(_b289 : Type) →
            ∀(_b291 : ∀(_b290 : _b288) → Optional _b289) →
            ∀(_b292 : List _b288) →
              List _b289
        , mapWithIndex :
            ∀(_b293 : Type) →
            ∀(_b294 : Type) →
            ∀(_b297 : ∀(_b295 : Natural) → ∀(_b296 : _b293) → _b294) →
            ∀(_b298 : List _b293) →
              List _b294
        , null : ∀(_b299 : Type) → ∀(_b300 : List _b299) → Bool
        , partition :
            ∀(_b301 : Type) →
              let _s964 = List _b301

              in  ∀(_b303 : ∀(_b302 : _b301) → Bool) →
                  ∀(_b304 : _s964) →
                    { false : _s964, true : _s964 }
        , replicate :
            ∀(_b305 : Natural) → ∀(_b306 : Type) → ∀(_b307 : _b306) → List _b306
        , reverse : _s670
        , shifted :
            ∀(_b310 : Type) →
              let _s994 = List { index : Natural, value : _b310 }

              in  ∀(_b311 : List _s994) → _s994
        , take : ∀(_b236 : Natural) → _s670
        , unpackOptionals :
            ∀(_b315 : Type) → ∀(_b316 : List (Optional _b315)) → List _b315
        , unzip :
            ∀(_b317 : Type) →
            ∀(_b318 : Type) →
            ∀(_b319 : List { _1 : _b317, _2 : _b318 }) →
              { _1 : List _b317, _2 : List _b318 }
        , zip :
            ∀(_b320 : Type) →
            ∀(_b321 : List _b320) →
            ∀(_b322 : Type) →
            ∀(_b323 : List _b322) →
              List { _1 : _b320, _2 : _b322 }
        }
    , Location : { Type : Type }
    , Map :
        { Entry : ∀(_b324 : Type) → _s118
        , Type : ∀(_b324 : Type) → _s118
        , empty :
            ∀(_b328 : Type) →
            ∀(_b329 : Type) →
              List { mapKey : _b328, mapValue : _b329 }
        , keyText : _s258
        , keyValue : _s269
        , keys :
            ∀(_b335 : Type) →
            ∀(_b336 : Type) →
            ∀(_b337 : List { mapKey : _b335, mapValue : _b336 }) →
              List _b335
        , map :
            ∀(_b338 : Type) →
            ∀(_b339 : Type) →
            ∀(_b340 : Type) →
            ∀(_b342 : ∀(_b341 : _b339) → _b340) →
            ∀(_b343 : List { mapKey : _b338, mapValue : _b339 }) →
              List { mapKey : _b338, mapValue : _b340 }
        , mapMaybe :
            ∀(_b344 : Type) →
            ∀(_b345 : Type) →
            ∀(_b346 : Type) →
            ∀(_b348 : ∀(_b347 : _b345) → Optional _b346) →
            ∀(_b349 : List { mapKey : _b344, mapValue : _b345 }) →
              List { mapKey : _b344, mapValue : _b346 }
        , unpackOptionals :
            ∀(_b350 : Type) →
            ∀(_b351 : Type) →
            ∀(_b352 : List { mapKey : _b350, mapValue : Optional _b351 }) →
              List { mapKey : _b350, mapValue : _b351 }
        , values :
            ∀(_b353 : Type) →
            ∀(_b354 : Type) →
            ∀(_b355 : List { mapKey : _b353, mapValue : _b354 }) →
              List _b354
        }
    , Monoid : _s118
    , Natural :
        { build : ∀(_b361 : _s1362) → Natural
        , enumerate : ∀(_b362 : Natural) → _s1364
        , equal : _s1367
        , even : _s1366
        , fold : ∀(_b366 : Natural) → _s1362
        , greaterThan : _s1367
        , greaterThanEqual : _s1367
        , isZero : _s1366
        , lessThan : _s1367
        , lessThanEqual : _s1367
        , listMax : ∀(_b380 : _s1364) → _s115
        , listMin : ∀(_b380 : _s1364) → _s115
        , max : _s1377
        , min : _s1377
        , odd : _s1366
        , product : ∀(_b387 : _s1364) → Natural
        , show : ∀(_b388 : Natural) → Text
        , sort : ∀(_b389 : _s1364) → _s1364
        , subtract : _s1377
        , sum : ∀(_b387 : _s1364) → Natural
        , toDouble : ∀(_b393 : Natural) → Double
        , toInteger : ∀(_b394 : Natural) → Integer
        }
    , NonEmpty :
        { Type : _s118
        , all :
            ∀(_b396 : Type) →
              let _s1387 = { head : _b396, tail : List _b396 }

              let _s1389 =
                    ∀(_b398 : ∀(_b397 : _b396) → Bool) →
                    ∀(_b399 : _s1387) →
                      Bool

              in  _s1389
        , any :
            ∀(_b396 : Type) →
              let _s1387 = { head : _b396, tail : List _b396 }

              let _s1389 =
                    ∀(_b398 : ∀(_b397 : _b396) → Bool) →
                    ∀(_b399 : _s1387) →
                      Bool

              in  _s1389
        , concat :
            ∀(_b404 : Type) →
              let _s1413 = List _b404

              let _s1414 = { head : _b404, tail : _s1413 }

              in  ∀(_b405 : { head : _s1414, tail : List _s1414 }) → _s1414
        , concatMap :
            ∀(_b406 : Type) →
            ∀(_b407 : Type) →
              let _s1431 = { head : _b407, tail : List _b407 }

              in  ∀(_b409 : ∀(_b408 : _b406) → _s1431) →
                  ∀(_b410 : { head : _b406, tail : List _b406 }) →
                    _s1431
        , head : _s1471
        , index :
            ∀(_b413 : Natural) →
            ∀(_b414 : Type) →
            ∀(_b415 : { head : _b414, tail : List _b414 }) →
              Optional _b414
        , indexed :
            ∀(_b416 : Type) →
            ∀(_b417 : { head : _b416, tail : List _b416 }) →
              { head : { index : Natural, value : _b416 }
              , tail : List { index : Natural, value : _b416 }
              }
        , last : _s1471
        , length :
            ∀(_b420 : Type) →
            ∀(_b421 : { head : _b420, tail : List _b420 }) →
              Natural
        , make :
            ∀(_b422 : Type) →
            ∀(_b423 : _b422) →
            ∀(_b424 : List _b422) →
              { head : _b422, tail : List _b422 }
        , map :
            ∀(_b425 : Type) →
            ∀(_b426 : Type) →
            ∀(_b428 : ∀(_b427 : _b425) → _b426) →
            ∀(_b429 : { head : _b425, tail : List _b425 }) →
              { head : _b426, tail : List _b426 }
        , reverse :
            ∀(_b430 : Type) →
              let _s1569 = { head : _b430, tail : List _b430 }

              in  ∀(_b431 : _s1569) → _s1569
        , shifted :
            ∀(_b432 : Type) →
              let _s1578 = { index : Natural, value : _b432 }

              let _s1579 = List _s1578

              let _s1580 = { head : _s1578, tail : _s1579 }

              in  ∀(_b433 : { head : _s1580, tail : List _s1580 }) → _s1580
        , singleton :
            ∀(_b434 : Type) →
            ∀(_b435 : _b434) →
              { head : _b434, tail : List _b434 }
        , toList :
            ∀(_b436 : Type) →
            ∀(_b437 : { head : _b436, tail : List _b436 }) →
              List _b436
        , unzip :
            ∀(_b438 : Type) →
            ∀(_b439 : Type) →
            ∀ ( _b440
              : { head : { _1 : _b438, _2 : _b439 }
                , tail : List { _1 : _b438, _2 : _b439 }
                }
              ) →
              { _1 : { head : _b438, tail : List _b438 }
              , _2 : { head : _b439, tail : List _b439 }
              }
        , zip :
            ∀(_b441 : Type) →
            ∀(_b442 : { head : _b441, tail : List _b441 }) →
            ∀(_b443 : Type) →
            ∀(_b444 : { head : _b443, tail : List _b443 }) →
              { head : { _1 : _b441, _2 : _b443 }
              , tail : List { _1 : _b441, _2 : _b443 }
              }
        }
    , Operator :
        { `!=` : _s17
        , `#` :
            ∀(_b447 : Type) →
              let _s1706 = List _b447

              in  ∀(_b448 : _s1706) → ∀(_b449 : _s1706) → _s1706
        , `&&` : _s17
        , `*` : _s1377
        , `+` : _s1377
        , `++` : ∀(_b456 : Text) → _s1715
        , `==` : _s17
        , `||` : _s17
        }
    , Optional :
        { all :
            ∀(_b462 : Type) →
              let _s1721 = ∀(_b465 : Optional _b462) → Bool

              let _s1722 = ∀(_b464 : ∀(_b463 : _b462) → Bool) → _s1721

              in  _s1722
        , any :
            ∀(_b462 : Type) →
              let _s1721 = ∀(_b465 : Optional _b462) → Bool

              let _s1722 = ∀(_b464 : ∀(_b463 : _b462) → Bool) → _s1721

              in  _s1722
        , build :
            ∀(_b470 : Type) →
            ∀ ( _b475
              : ∀(_b471 : Type) →
                ∀(_b473 : ∀(_b472 : _b470) → _b471) →
                ∀(_b474 : _b471) →
                  _b471
              ) →
              Optional _b470
        , concat :
            ∀(_b476 : Type) →
            ∀(_b477 : Optional (Optional _b476)) →
              Optional _b476
        , concatMap :
            ∀(_b478 : Type) →
            ∀(_b479 : Type) →
            ∀(_b481 : ∀(_b480 : _b478) → Optional _b479) →
            ∀(_b482 : Optional _b478) →
              Optional _b479
        , default :
            ∀(_b483 : Type) →
            ∀(_b484 : _b483) →
            ∀(_b485 : Optional _b483) →
              _b483
        , equal :
            ∀(_b486 : Type) →
            ∀(_b489 : ∀(_b487 : _b486) → ∀(_b488 : _b486) → Bool) →
            ∀(_b490 : Optional _b486) →
            ∀(_b491 : Optional _b486) →
              Bool
        , filter :
            ∀(_b492 : Type) →
            ∀(_b494 : ∀(_b493 : _b492) → Bool) →
            ∀(_b495 : Optional _b492) →
              Optional _b492
        , fold :
            ∀(_b496 : Type) →
            ∀(_b497 : Optional _b496) →
            ∀(_b498 : Type) →
            ∀(_b500 : ∀(_b499 : _b496) → _b498) →
            ∀(_b501 : _b498) →
              _b498
        , head :
            ∀(_b502 : Type) →
              let _s1879 = Optional _b502

              let _s1881 = ∀(_b503 : List _s1879) → _s1879

              in  _s1881
        , last :
            ∀(_b502 : Type) →
              let _s1879 = Optional _b502

              let _s1881 = ∀(_b503 : List _s1879) → _s1879

              in  _s1881
        , length : ∀(_b506 : Type) → ∀(_b507 : Optional _b506) → Natural
        , map :
            ∀(_b508 : Type) →
            ∀(_b509 : Type) →
            ∀(_b511 : ∀(_b510 : _b508) → _b509) →
            ∀(_b512 : Optional _b508) →
              Optional _b509
        , null : ∀(_b513 : Type) → ∀(_b514 : Optional _b513) → Bool
        , toList : ∀(_b515 : Type) → ∀(_b516 : Optional _b515) → List _b515
        , unzip :
            ∀(_b517 : Type) →
            ∀(_b518 : Type) →
            ∀(_b519 : Optional { _1 : _b517, _2 : _b518 }) →
              { _1 : Optional _b517, _2 : Optional _b518 }
        }
    , Text :
        { concat : _s1989
        , concatMap :
            ∀(_b521 : Type) →
              let _s1993 = ∀(_b524 : List _b521) → Text

              let _s1994 = ∀(_b523 : ∀(_b522 : _b521) → Text) → _s1993

              in  _s1994
        , concatMapSep :
            ∀(_b525 : Text) →
            ∀(_b521 : Type) →
              let _s1993 = ∀(_b524 : List _b521) → Text

              let _s1994 = ∀(_b523 : ∀(_b522 : _b521) → Text) → _s1993

              in  _s1994
        , concatSep : ∀(_b530 : Text) → _s1989
        , default : ∀(_b532 : Optional Text) → Text
        , defaultMap :
            ∀(_b533 : Type) →
            ∀(_b535 : ∀(_b534 : _b533) → Text) →
            ∀(_b536 : Optional _b533) →
              Text
        , lowerASCII : _s1715
        , replace : ∀(_b538 : Text) → ∀(_b456 : Text) → _s1715
        , replicate : ∀(_b541 : Natural) → _s1715
        , shell-escape : _s1715
        , show : _s1715
        , spaces : ∀(_b388 : Natural) → Text
        , upperASCII : _s1715
        }
    , Time : { show : ∀(_b547 : Time) → Text }
    , TimeZone : { show : ∀(_b548 : TimeZone) → Text }
    , XML :
        { Type : Type
        , attribute : _s258
        , element :
            ∀ ( _b556
              : { attributes : _s2040, content : List _s2059, name : Text }
              ) →
              _s2059
        , emptyAttributes : _s2040
        , leaf : ∀(_b562 : { attributes : _s2040, name : Text }) → _s2059
        , rawText : ∀(_b568 : Text) → _s2059
        , render : ∀(_b579 : _s2059) → Text
        , text : ∀(_b568 : Text) → _s2059
        }
    }
