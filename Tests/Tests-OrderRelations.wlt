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

(* === Variadic-chain flattening at evaluation time.            *)
(* Notation`InfixNotation produces left-associated binary nests *)
(* like Covers[Covers[a, b], c]; our DownValue flattens those.  *)

VerificationTest[
  Covers[Covers[a, b], c],
  Covers[a, b, c],
  TestID -> "Covers/flatten-left-associated"
];

VerificationTest[
  Covers[a, Covers[b, c]],
  Covers[a, b, c],
  TestID -> "Covers/flatten-right-associated"
];

VerificationTest[
  Covers[Covers[a, b], Covers[c, d]],
  Covers[a, b, c, d],
  TestID -> "Covers/flatten-both-sides"
];

VerificationTest[
  Covers[Covers[Covers[a, b], c], d],
  Covers[a, b, c, d],
  TestID -> "Covers/flatten-deep-nesting"
];

VerificationTest[
  CoveredBy[CoveredBy[a, b], c],
  CoveredBy[a, b, c],
  TestID -> "CoveredBy/flatten-left-associated"
];

(* Cross-head nesting MUST NOT flatten: Covers[CoveredBy[a, b], c]
   stays as-is because the inner head is a different operator. *)

VerificationTest[
  Covers[CoveredBy[a, b], c],
  Covers[CoveredBy[a, b], c],
  TestID -> "Covers/no-cross-head-flatten"
];

(* === Space-padded RowBox parsing.                             *)
(* The FE may insert " " tokens between elements when the user  *)
(* types literal spaces; our rule must still fire.              *)

VerificationTest[
  MakeExpression[
    RowBox[{"a", " ", "\:22d6", " ", "b"}], StandardForm],
  HoldComplete[Covers[a, b]],
  TestID -> "Covers/MakeExpression-space-padded"
];

VerificationTest[
  MakeExpression[
    RowBox[{"a", " ", "\:22d6", " ", "b", " ", "\:22d6", " ", "c"}],
    StandardForm],
  HoldComplete[Covers[a, b, c]],
  TestID -> "Covers/MakeExpression-space-padded-variadic"
];

VerificationTest[
  MakeExpression[
    RowBox[{"a", " ", "\:22d7", " ", "b"}], StandardForm],
  HoldComplete[CoveredBy[a, b]],
  TestID -> "CoveredBy/MakeExpression-space-padded"
];

(* === Text-parser integration: with-spaces case.               *)
(* `a \:22d6 b` tokenizes the space as a separator, producing the   *)
(* tight RowBox our MakeExpression rule catches \[LongDash] so this works *)
(* even without Notation`InfixNotation (i.e. headless).         *)

VerificationTest[
  ToExpression["a \:22d6 b", StandardForm, HoldComplete],
  HoldComplete[Covers[a, b]],
  TestID -> "Covers/text-parser-with-spaces"
];

VerificationTest[
  ToExpression["a \:22d6 b \:22d6 c", StandardForm, HoldComplete],
  HoldComplete[Covers[a, b, c]],
  TestID -> "Covers/text-parser-with-spaces-chained"
];

VerificationTest[
  ToExpression["a \:22d7 b", StandardForm, HoldComplete],
  HoldComplete[CoveredBy[a, b]],
  TestID -> "CoveredBy/text-parser-with-spaces"
];

(* The no-spaces text-parser case (`a\:22d6b`) requires             *)
(* Notation`InfixNotation, which is FE-only \[LongDash] not testable     *)
(* headlessly. Manual verification in the FE:                   *)
(*                                                              *)
(*   In[]:= a\:22d6b\:22d6c // FullForm                             *)
(*   Out[]= Covers[a, b, c]                                     *)
(*                                                              *)
(* If FullForm shows the symbol `a\:22d6b\:22d6c` instead, Notation`   *)
(* registration did not take effect \[LongDash] check that the paclet   *)
(* loaded with a FE attached.                                   *)
