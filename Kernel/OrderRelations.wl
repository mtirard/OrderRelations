(* ::Package:: *)
(* OrderRelations: inert cover-relation heads with round-trip typesetting
   and operator-class registration so \[LessDot] / \[GreaterDot] parse
   and tokenize like first-class infix operators (e.g. \[Precedes]). *)

BeginPackage["MaximilienTirard`OrderRelations`"];

Covers::usage =
  "Covers[x, y] is an inert relation meaning x covers y (x is an \
immediate predecessor of y in some order). Typesets as x \:22d6 y and \
parses from the same glyph. Variadic: a \:22d6 b \:22d6 c parses as \
Covers[a, b, c], the structural carrier for the conjunction \
(a \:22d6 b) \[And] (b \:22d6 c) by the standard chained-relation \
convention.";

CoveredBy::usage =
  "CoveredBy[x, y] is an inert relation meaning x is covered by y. \
Typesets as x \:22d7 y and parses from the same glyph. Variadic in \
the same way as Covers.";

Begin["`Private`"];

(* =========================================================== *)
(* Variadic-chain normalization.                                *)
(* Notation`InfixNotation is binary, so a \:22d6 b \:22d6 c parses *)
(* left-associatively to Covers[Covers[a, b], c]. The DownValue *)
(* below flattens that to Covers[a, b, c] at evaluation time \[LongDash]   *)
(* unlike the Flat attribute, this does not change pattern-     *)
(* matching semantics on Covers itself.                         *)
(* =========================================================== *)

Covers[a___, Covers[b__], c___] := Covers[a, b, c];
CoveredBy[a___, CoveredBy[b__], c___] := CoveredBy[a, b, c];

(* =========================================================== *)
(* Display: variadic MakeBoxes wrapped in InterpretationBox so  *)
(* what we render parses back without any extra rule. The       *)
(* SyntaxForm hint pins precedence to the relational class so   *)
(* the FE groups larger expressions correctly.                  *)
(* InterpretationBox is HoldAllComplete \[LongDash] the box contents    *)
(* must be pre-computed in a With[] before being spliced in.    *)
(* =========================================================== *)

Covers /:
  MakeBoxes[Covers[a_, b__], form : StandardForm | TraditionalForm] :=
  With[
    {riffled = Riffle[Map[MakeBoxes[#, form] &, {a, b}], "\:22d6"]},
    InterpretationBox[
      RowBox[riffled],
      Covers[a, b],
      SyntaxForm -> "a==b"
    ]
  ];

CoveredBy /:
  MakeBoxes[CoveredBy[a_, b__], form : StandardForm | TraditionalForm] :=
  With[
    {riffled = Riffle[Map[MakeBoxes[#, form] &, {a, b}], "\:22d7"]},
    InterpretationBox[
      RowBox[riffled],
      CoveredBy[a, b],
      SyntaxForm -> "a==b"
    ]
  ];

(* =========================================================== *)
(* Parse: homogeneous glyph chains in a RowBox.                 *)
(* Robust to optional " " space tokens between elements (the FE *)
(* sometimes inserts these when the user types literal spaces). *)
(* Non-invasive: cannot match any RowBox that, after space      *)
(* removal, isn't a homogeneous cover-relation chain.           *)
(* =========================================================== *)

stripSpaces[boxes_List] :=
  DeleteCases[boxes, " " | "\[ThinSpace]" | "\[InvisibleSpace]"];

chainedOpQ[boxes_List, op_String] :=
  Length[boxes] >= 3 && OddQ[Length[boxes]] &&
    AllTrue[boxes[[2 ;; ;; 2]], # === op &];

MakeExpression[
  RowBox[boxes_List /;
    Module[{s = stripSpaces[boxes]}, chainedOpQ[s, "\:22d6"]]],
  form_
] :=
  With[{stripped = stripSpaces[boxes]},
    MakeExpression[
      RowBox[{"Covers", "[",
              RowBox[Riffle[stripped[[1 ;; ;; 2]], ","]], "]"}],
      form
    ]
  ];

MakeExpression[
  RowBox[boxes_List /;
    Module[{s = stripSpaces[boxes]}, chainedOpQ[s, "\:22d7"]]],
  form_
] :=
  With[{stripped = stripSpaces[boxes]},
    MakeExpression[
      RowBox[{"CoveredBy", "[",
              RowBox[Riffle[stripped[[1 ;; ;; 2]], ","]], "]"}],
      form
    ]
  ];

(* =========================================================== *)
(* Operator-class registration via Notation`.                   *)
(* Without this, the FE/parser does not know \:22d6 / \:22d7 are     *)
(* operators and treats `a\:22d6b` as a single Symbol named         *)
(* literally "a\:22d6b". Registering through InfixNotation makes    *)
(* the glyph behave like \[Precedes]: parses without spaces,    *)
(* tokenizes correctly, syntax-colors operands separately.      *)
(* Gated on $Notebooks because InfixNotation calls FE-only      *)
(* primitives (FrontEndObject) and errors noisily in headless   *)
(* mode. Once[] keeps registration idempotent across reloads.   *)
(* AutoLoadNotationPalette is suppressed so loading the paclet  *)
(* does not pop a palette in the user's session.                *)
(* =========================================================== *)

If[TrueQ[$Notebooks],
  Once[
    Quiet @ Block[{Notation`AutoLoadNotationPalette = False},
      Needs["Notation`"]
    ];
    Notation`InfixNotation[Notation`ParsedBoxWrapper["\:22d6"], Covers];
    Notation`InfixNotation[Notation`ParsedBoxWrapper["\:22d7"], CoveredBy];
  ]
];

(* =========================================================== *)
(* Input aliases (FE-only).                                     *)
(* "lessdot" \[Rule] \:22d6, "gtrdot" \[Rule] \:22d7 on $FrontEndSession *)
(* so the user can type Esc lessdot Esc and get the glyph. *)
(* =========================================================== *)

$inputAliases = {
  "lessdot" -> "\:22d6",
  "gtrdot"  -> "\:22d7"
};

registerInputAliases[] := Module[{cur},
  cur = CurrentValue[$FrontEndSession, "InputAliases"];
  cur = Which[
    AssociationQ[cur], Normal[cur],
    ListQ[cur],        cur,
    True,              {}
  ];
  CurrentValue[$FrontEndSession, "InputAliases"] =
    DeleteDuplicatesBy[Join[$inputAliases, cur], First]
];

If[TrueQ[$Notebooks], registerInputAliases[]];

End[];
EndPackage[];
