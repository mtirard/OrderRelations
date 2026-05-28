(* ::Package:: *)
(* OrderRelations: inert cover-relation heads with round-trip typesetting.

   Input notes: \:22d6 and \:22d7 are not in WL's UnicodeCharacters.tr,
   so the FE tokenizer treats them as letterlike and `a\:22d6b` (no
   spaces) parses as a single Symbol literally named `a\:22d6b`.
   Workarounds available today:
     - Write `a \:22d6 b` with spaces \[LongDash] the FE then builds a RowBox  *)
(*       and our MakeExpression rule maps it to Covers[a, b].          *)
(*     - Write Covers[a, b] directly \[LongDash] InterpretationBox renders it *)
(*       as `a \:22d6 b` and round-trips on in-place edit.             *)
(*   The durable fix is for \[LessDot] / \[GreaterDot] to be added     *)
(*   to UnicodeCharacters.tr natively (see CONTEXT.md action item).    *)

BeginPackage["MaximilienTirard`OrderRelations`"];

Covers::usage =
  "Covers[x, y] is an inert relation meaning x covers y (x is an \
immediate predecessor of y in some order). Renders as x \:22d6 y. \
Variadic: Covers[a, b, c] renders as a \:22d6 b \:22d6 c. Type with \
spaces (`a \:22d6 b`) so the FE builds the right box structure \[LongDash] \
without spaces \:22d6 is treated as letterlike and a\:22d6b parses as \
a single symbol.";

CoveredBy::usage =
  "CoveredBy[x, y] is an inert relation meaning x is covered by y. \
Renders as x \:22d7 y. Variadic in the same way as Covers, and the \
same spacing requirement applies.";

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
(* Why no Notation`InfixNotation registration here.             *)
(*                                                              *)
(* InfixNotation works only for characters present in WL's      *)
(* UnicodeCharacters.tr; \:22d6 and \:22d7 are not. Even with the *)
(* kernel-side internalCharacterInformation table patched, the  *)
(* FE tokenizer (which reads UnicodeCharacters.tr at startup)   *)
(* still treats `a\:22d6b` as a single letterlike token \[LongDash] no   *)
(* RowBox is built, so neither InfixNotation nor our            *)
(* MakeExpression rule above ever fires for the no-space case.  *)
(*                                                              *)
(* Path to native support: add \[LessDot] / \[GreaterDot] to    *)
(* UnicodeCharacters.tr (see CONTEXT.md). Once that lands, this *)
(* file should grow a Notation`InfixNotation block to match     *)
(* \[Precedes]'s behavior.                                      *)
(* =========================================================== *)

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
