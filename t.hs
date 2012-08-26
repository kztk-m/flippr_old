import Examples.Defs
import WadlerPpr 

x <+ y = x 

pprMain x =
    _ppr__C0_CR x

_ifParens__11 _x9 _x10 =
    _ppr__C1_CL _x9
    <> line0 <> text "/" <> line0 <> _ppr__C2_CR _x10

_ifParens__16 _x14 _x15 =
    _parens__17 _x14 _x15

_ifParens__27 _x24 _x25 _x26 =
    text "if"
    <> whites
       <> _ppr__C0_CR _x24
          <> whites
             <> text "then"
                <> whites1 <> _ppr__C0_CR _x25
                   <> whites1
                      <> text "nest"
                         <> whites1 <> _ppr__C0_CR _x26

_ifParens__34
    _x31
    _x32
    _x33 =
    _parens__35 _x31 _x32 _x33

_ifParens__4 _x2 _x3 =
    _ppr__C0_CL _x2
    <> line0 <> text "-" <> line0 <> _ppr__C1_CR _x3

_ifParens__43 _x41 _x42 =
    _parens__44 _x41 _x42

_parens__17 _x14 _x15 =
    text "("
    <> whites
       <> _ppr__C0_CL _x14 <> line0 <> text "-" <> line0 <> _ppr__C1_CR _x15
          <> whites <> text ")"

_parens__28 _x18 =
    text "(" <> whites <> _parenses__19 _x18 <> whites <> text ")"

_parens__35
    _x31
    _x32
    _x33 =
    text "("
    <> whites
       <> text "if"
          <> whites
             <> _ppr__C0_CR _x31
                <> whites
                   <> text "then"
                      <> whites1 <> _ppr__C0_CR _x32
                         <> whites1
                            <> text "nest" <> whites1 <> _ppr__C0_CR _x33
          <> whites <> text ")"

_parens__36 _x12 =
    text "(" <> whites <> _parenses__13 _x12 <> whites <> text ")"

_parens__44
    _x41
    _x42 =
    text "("
    <> whites
       <> _ppr__C1_CL _x41 <> line0 <> text "/" <> line0 <> _ppr__C2_CR _x42
          <> whites <> text ")"

_parens__48 _x37 =
    text "(" <> whites <> _parenses__38 _x37 <> whites <> text ")"

_parens__52
    _x5 =
    text "(" <> whites <> _parenses__6 _x5 <> whites <> text ")"

_parens__58
    _x0 =
    text "(" <> whites <> _parenses__1 _x0 <> whites <> text ")"

_parenses__1
    _x0 =
    _ppr'__C0_CR _x0 <+ _parens__58 _x0

_parenses__13 _x12 =
    _ppr'__C1_CL _x12 <+ _parens__36 _x12

_parenses__19 _x18 =
    _ppr'__C1_CR _x18 <+ _parens__28 _x18

_parenses__38 _x37 =
    _ppr'__C2_CR _x37 <+ _parens__48 _x37

_parenses__6 _x5 =
    _ppr'__C0_CL _x5 <+ _parens__52 _x5

_ppr'__C0_CL (One ) =
    text "1"

_ppr'__C0_CL (Zero ) =
    text "0"

_ppr'__C0_CL (Minus _x7 _x8) =
    _ifParens__4 _x7 _x8

_ppr'__C0_CL (Div _x9 _x10) =
    _ifParens__11 _x9 _x10

_ppr'__C0_CL (IfZ _x49 _x50 _x51) =
    _ifParens__34 _x49 _x50 _x51

_ppr'__C0_CR (One ) =
    text "1"

_ppr'__C0_CR (Zero ) =
    text "0"

_ppr'__C0_CR (Minus _x2 _x3) =
    _ifParens__4 _x2 _x3

_ppr'__C0_CR (Div _x53 _x54) =
    _ifParens__11 _x53 _x54

_ppr'__C0_CR (IfZ _x55 _x56 _x57) =
    _ifParens__27 _x55 _x56 _x57

_ppr'__C1_CL (One ) =
    text "1"

_ppr'__C1_CL (Zero ) =
    text "0"

_ppr'__C1_CL (Minus _x14 _x15) =
    _ifParens__16 _x14 _x15

_ppr'__C1_CL (Div _x29 _x30) =
    _ifParens__11 _x29 _x30

_ppr'__C1_CL (IfZ _x31 _x32 _x33) =
    _ifParens__34 _x31 _x32 _x33

_ppr'__C1_CR (One ) =
    text "1"

_ppr'__C1_CR (Zero ) =
    text "0"

_ppr'__C1_CR (Minus _x20 _x21) =
    _ifParens__16 _x20 _x21

_ppr'__C1_CR (Div _x22 _x23) =
    _ifParens__11 _x22 _x23

_ppr'__C1_CR (IfZ _x24 _x25 _x26) =
    _ifParens__27 _x24 _x25 _x26

_ppr'__C2_CR (One ) =
    text "1"

_ppr'__C2_CR (Zero ) =
    text "0"

_ppr'__C2_CR (Minus _x39 _x40) =
    _ifParens__16 _x39 _x40

_ppr'__C2_CR (Div _x41 _x42) =
    _ifParens__43 _x41 _x42

_ppr'__C2_CR (IfZ _x45 _x46 _x47) =
    _ifParens__27 _x45 _x46 _x47

_ppr__C0_CL _x5 =
    _parenses__6 _x5

_ppr__C0_CR _x0 =
    _parenses__1 _x0

_ppr__C1_CL _x12 =
    _parenses__13 _x12

_ppr__C1_CR _x18 =
    _parenses__19 _x18

_ppr__C2_CR _x37 =
    _parenses__38 _x37

line0  =
    whites1 <+ text ""

white  =
    text " " <+ text "\n" <+ text "\r" <+ text "\t"

whites  =
    text "" <+ whites1

whites1  =
    white <> whites
