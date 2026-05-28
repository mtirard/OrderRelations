(* ::Package:: *)
(* OrderRelations: inert cover-relation heads with round-trip typesetting. *)

BeginPackage["MaximilienTirard`OrderRelations`"];

Covers::usage =
  "Covers[x, y] is an inert relation meaning x covers y (x is an \
immediate predecessor of y in some order). Typesets as x \[ThinSpace]\
\:22d6\[ThinSpace] y. Chains: Covers[a, b, c] typesets as a \:22d6 b \
\:22d6 c and, by the standard convention for chained relations, is \
the structural carrier for (a\[ThinSpace]\:22d6\[ThinSpace]b) \[And] \
(b\[ThinSpace]\:22d6\[ThinSpace]c).";

CoveredBy::usage =
  "CoveredBy[x, y] is an inert relation meaning x is covered by y (y \
is an immediate predecessor of x in some order, read right-to-left). \
Typesets as x \[ThinSpace]\:22d7\[ThinSpace] y. Chains: CoveredBy[a, \
b, c] typesets as a \:22d7 b \:22d7 c.";

Begin["`Private`"];

(* A flat RowBox of operands separated by op is the FE's canonical
   representation for a chained relational operator (matches what
   ToBoxes[Precedes[a, b, c]] produces). *)
chainedOpQ[boxes_List, op_String] :=
  Length[boxes] >= 3 && OddQ[Length[boxes]] &&
    AllTrue[boxes[[2 ;; ;; 2]], # === op &];

(* =========================================================== *)
(* Display: variadic MakeBoxes wrapped in InterpretationBox so  *)
(* what we render parses back without any extra rule. The       *)
(* SyntaxForm hint pins precedence to the relational class so   *)
(* the FE groups larger expressions correctly.                  *)
(* =========================================================== *)

(* InterpretationBox is HoldAllComplete, so the box contents must be
   pre-computed in a With[] before being spliced in \[LongDash] otherwise the
   Riffle[Map[\[Ellipsis]]] sits there unevaluated. *)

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
(* Parse: user-typed glyph chains.                              *)
(* Only fires when EVERY operator slot is the same cover glyph, *)
(* so this is non-invasive: it cannot intercept any RowBox that *)
(* doesn't already look like a homogeneous cover-relation chain.*)
(* =========================================================== *)

MakeExpression[
  RowBox[boxes_List /; chainedOpQ[boxes, "\:22d6"]],
  form_
] :=
  MakeExpression[
    RowBox[{"Covers", "[", RowBox[Riffle[boxes[[1 ;; ;; 2]], ","]], "]"}],
    form
  ];

MakeExpression[
  RowBox[boxes_List /; chainedOpQ[boxes, "\:22d7"]],
  form_
] :=
  MakeExpression[
    RowBox[{"CoveredBy", "[", RowBox[Riffle[boxes[[1 ;; ;; 2]], ","]], "]"}],
    form
  ];

(* =========================================================== *)
(* Input aliases (FE-only).                                     *)
(* Register "lessdot" \[Rule] \:22d6 and "gtrdot" \[Rule] \:22d7    *)
(* on $FrontEndSession when the paclet is loaded with a FE      *)
(* attached. Session-scoped so the user's persistent $FrontEnd  *)
(* InputAliases are not mutated. DeleteDuplicatesBy[..., First] *)
(* makes our entries win over any pre-existing alias of the     *)
(* same name (and is idempotent across reloads).                *)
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
