(* ::Package:: *)

Needs["MaximilienTirard`OrderRelations`"];

(* === Inertness =========================================== *)

VerificationTest[
  Covers[a, b],
  Covers[a, b],
  TestID -> "Covers/inert-binary"
];

VerificationTest[
  Covers[a, b, c],
  Covers[a, b, c],
  TestID -> "Covers/inert-variadic"
];

VerificationTest[
  CoveredBy[a, b],
  CoveredBy[a, b],
  TestID -> "CoveredBy/inert-binary"
];

VerificationTest[
  CoveredBy[a, b, c],
  CoveredBy[a, b, c],
  TestID -> "CoveredBy/inert-variadic"
];

(* === Display: flat RowBox of operands riffled with the glyph,
       wrapped in InterpretationBox with SyntaxForm hint.        *)

VerificationTest[
  MakeBoxes[Covers[a, b], StandardForm],
  InterpretationBox[
    RowBox[{"a", "\:22d6", "b"}],
    Covers[a, b],
    SyntaxForm -> "a==b"
  ],
  TestID -> "Covers/MakeBoxes-binary"
];

VerificationTest[
  MakeBoxes[Covers[a, b, c], StandardForm],
  InterpretationBox[
    RowBox[{"a", "\:22d6", "b", "\:22d6", "c"}],
    Covers[a, b, c],
    SyntaxForm -> "a==b"
  ],
  TestID -> "Covers/MakeBoxes-variadic"
];

VerificationTest[
  MakeBoxes[CoveredBy[a, b], StandardForm],
  InterpretationBox[
    RowBox[{"a", "\:22d7", "b"}],
    CoveredBy[a, b],
    SyntaxForm -> "a==b"
  ],
  TestID -> "CoveredBy/MakeBoxes-binary"
];

VerificationTest[
  MakeBoxes[CoveredBy[a, b, c], StandardForm],
  InterpretationBox[
    RowBox[{"a", "\:22d7", "b", "\:22d7", "c"}],
    CoveredBy[a, b, c],
    SyntaxForm -> "a==b"
  ],
  TestID -> "CoveredBy/MakeBoxes-variadic"
];

(* Single-argument Covers/CoveredBy MUST NOT pick up a MakeBoxes
   rule \[LongDash] there is no chain to render. *)

VerificationTest[
  FreeQ[MakeBoxes[Covers[a], StandardForm], InterpretationBox],
  True,
  TestID -> "Covers/no-MakeBoxes-rule-for-unary"
];

(* === Parse: chained ⋖ / ⋗ glyphs map back to the heads.    *)

VerificationTest[
  MakeExpression[RowBox[{"a", "\:22d6", "b"}], StandardForm],
  HoldComplete[Covers[a, b]],
  TestID -> "Covers/MakeExpression-binary"
];

VerificationTest[
  MakeExpression[RowBox[{"a", "\:22d6", "b", "\:22d6", "c"}], StandardForm],
  HoldComplete[Covers[a, b, c]],
  TestID -> "Covers/MakeExpression-variadic"
];

VerificationTest[
  MakeExpression[RowBox[{"a", "\:22d7", "b"}], StandardForm],
  HoldComplete[CoveredBy[a, b]],
  TestID -> "CoveredBy/MakeExpression-binary"
];

VerificationTest[
  MakeExpression[RowBox[{"a", "\:22d7", "b", "\:22d7", "c"}], StandardForm],
  HoldComplete[CoveredBy[a, b, c]],
  TestID -> "CoveredBy/MakeExpression-variadic"
];

(* === Non-invasiveness: the MakeExpression rules must not    *)
(* intercept any RowBox that isn't a homogeneous cover chain. *)

VerificationTest[
  MakeExpression[RowBox[{"a", "+", "b"}], StandardForm],
  HoldComplete[a + b],
  TestID -> "MakeExpression/passthrough-Plus"
];

VerificationTest[
  MakeExpression[RowBox[{"a", "\[Precedes]", "b"}], StandardForm],
  HoldComplete[Precedes[a, b]],
  TestID -> "MakeExpression/passthrough-Precedes"
];

VerificationTest[
  MakeExpression[RowBox[{"a", "\:22d6", "b", "\:22d7", "c"}], StandardForm],
  HoldComplete[ToExpression["a \:22d6 b \:22d7 c", StandardForm, HoldComplete]],
  SameTest -> (FreeQ[#1, Covers] && FreeQ[#1, CoveredBy] &),
  TestID -> "MakeExpression/no-intercept-mixed-chain"
];

(* === Round-trip: render then parse returns the original head. *)

VerificationTest[
  MakeExpression[MakeBoxes[Covers[a, b, c], StandardForm], StandardForm],
  HoldComplete[Covers[a, b, c]],
  TestID -> "Covers/round-trip-variadic"
];

VerificationTest[
  MakeExpression[MakeBoxes[CoveredBy[a, b], StandardForm], StandardForm],
  HoldComplete[CoveredBy[a, b]],
  TestID -> "CoveredBy/round-trip-binary"
];
