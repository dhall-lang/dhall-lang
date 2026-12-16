let _s4 = { b : Natural }

let _s6 = Optional { a : _s4 }

let _s7 = Optional _s4

let _s8 = { a : _s7 }

let _s9 = Optional _s8

in  { _1 : Optional { a : Natural }
    , _2 : _s6
    , _3 : _s6
    , _4 : _s9
    , _5 : _s9
    , _6 : _s9
    , _7 : _s9
    , _8 : _s9
    , _9 : Optional { x : Natural }
    }
