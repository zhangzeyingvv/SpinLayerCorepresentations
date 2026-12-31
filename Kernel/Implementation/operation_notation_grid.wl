(* ::Package:: *)

BeginPackage["SpinLayerOperationNotationGrid`"];

CorepresentationOperationGrid::usage =
  "CorepresentationOperationGrid[data] displays operation columns as {S T|R|t}, with Cartesian spin rotations and fractional-coordinate spatial rotations.";

OperationNotationTeX::usage =
  "OperationNotationTeX[column] returns LaTeX for an operation in {S T|R|t} notation.";

OperationNotationBox::usage =
  "OperationNotationBox[column] formats one symmetry operation as {S T|R|t}, using Cartesian spin axes and fractional-coordinate spatial axes.";

Begin["`Private`"];

zeroArrayQ[array_] := If[ArrayQ[array, _, NumericQ],
  Max[Abs[N[Flatten[array]]]] < 10^-10,
  AllTrue[Flatten[array], TrueQ[PossibleZeroQ[#]] &]
];

identityMatrixQ[matrix_] :=
  MatrixQ[matrix] && zeroArrayQ[
    matrix - IdentityMatrix[Length[matrix]]
  ];

minusIdentityMatrixQ[matrix_] :=
  MatrixQ[matrix] && zeroArrayQ[
    matrix + IdentityMatrix[Length[matrix]]
  ];

matrixOrder[matrix_, maximum_: 48] := SelectFirst[
  Range[maximum],
  identityMatrixQ[MatrixPower[N[matrix], #]] &,
  Missing["NotFiniteOrder"]
];

primitiveIntegerVector[vector_List] := Module[
  {rational, scale, integers, nonzero, divisor, first},
  rational = Together /@ vector;
  (* Cartesian spin axes need not have rational direction ratios. *)
  If[!VectorQ[rational, MatchQ[#, _Integer | _Rational]&],
    first = SelectFirst[rational, Abs[N[#]] > 10^-10 &];
    Return[If[N[first] < 0, -rational, rational]]
  ];
  scale = Apply[LCM, Denominator /@ rational];
  integers = Round[scale rational];
  nonzero = DeleteCases[Abs[integers], 0];
  If[nonzero === {}, Return[integers]];
  divisor = Fold[GCD, First[nonzero], Rest[nonzero]];
  integers = integers/divisor;
  first = First @ Select[integers, # != 0 &];
  If[first < 0, -integers, integers]
];

axisDirection[matrix_] := Module[{basis},
  basis = NullSpace[matrix - IdentityMatrix[Length[matrix]]];
  If[basis === {}, Missing["NoAxis"], primitiveIntegerVector[First[basis]]]
];

mirrorNormal[matrix_] := Module[{basis},
  basis = NullSpace[
    Transpose[matrix] + IdentityMatrix[Length[matrix]]
  ];
  If[basis === {}, Missing["NoNormal"],
    primitiveIntegerVector[First[basis]]]
];

signedInteger[value_ /; !IntegerQ[value]] := TraditionalForm[value];
signedInteger[value_Integer] := If[value >= 0,
  ToString[value], "-" <> ToString[Abs[value]]
];

integerVectorBox[vector_List, left_String, right_String] := Row[{
  left,
  Row[Riffle[signedInteger /@ vector, " "]],
  right
}];

cartesianAxisBox[vector_List] := Lookup[
  <|
    {1, 0, 0} -> "x", {0, 1, 0} -> "y", {0, 0, 1} -> "z",
    {1, 1, 0} -> "x+y", {1, -1, 0} -> "x-y",
    {1, 0, 1} -> "x+z", {1, 0, -1} -> "x-z",
    {0, 1, 1} -> "y+z", {0, 1, -1} -> "y-z"
  |>,
  Key[vector],
  integerVectorBox[vector, "[", "]"]
];

axisBox[vector_List, "Cartesian"] := cartesianAxisBox[vector];
axisBox[vector_List, "Fractional"] :=
  integerVectorBox[vector, "[", "]"];

planeBox[vector_List] := integerVectorBox[vector, "(", ")"];

orientationSign[matrix_, axis_List] := Module[
  {basis, determinants, nonzero},
  basis = IdentityMatrix[Length[matrix]];
  determinants = Det[Transpose[{#, matrix.#, axis}]] & /@ basis;
  nonzero = Select[determinants, Abs[N[#]] > 10^-10 &];
  If[nonzero === {}, 0, Sign[N[First[nonzero]]]]
];

(* The angle can also be 2 or 3 times the primitive one, e.g. C5^2. *)
rotationPower[matrix_, order_, axis_] := If[order <= 2 || !ListQ[axis], 1,
  orientationSign[matrix, axis] Round[order ArcCos[Clip[Re[(Tr[N[matrix]]-1)/2],{-1,1}]]/(2 Pi)]
];

rotationBox[matrix_, coordinateSystem_String] := Module[
  {order, axis, subscript, symbol},
  order = matrixOrder[matrix];
  If[order === 1, Return[Style["E", Italic]]];
  If[MissingQ[order], Return[Row[{Style["R", Italic], MatrixForm[matrix]}]]];
  axis = axisDirection[matrix];
  subscript = If[MissingQ[axis], order,
    Row[{order, axisBox[axis, coordinateSystem]}]
  ];
  symbol = Subscript[Style["C", Italic], subscript];
  With[{power = rotationPower[matrix, order, axis]},
    If[power === 1, symbol, Superscript[symbol, power]]]
];

mirrorBox[matrix_] := Module[{normal},
  normal = mirrorNormal[matrix];
  If[MissingQ[normal],
    Style["m", Italic],
    Subscript[Style["m", Italic], planeBox[normal]]
  ]
];

rotoinversionBox[matrix_, coordinateSystem_String] := Module[
  {proper, order, axis, subscript, symbol},
  proper = -matrix;
  order = matrixOrder[proper];
  axis = axisDirection[proper];
  If[MissingQ[order], Return[Row[{Style["R", Italic], MatrixForm[matrix]}]]];
  subscript = If[MissingQ[axis], order,
    Row[{order, axisBox[axis, coordinateSystem]}]
  ];
  symbol = Subscript[Overscript[Style["C", Italic], "_"], subscript];
  With[{power = rotationPower[proper, order, axis]},
    If[power === 1, symbol, Superscript[symbol, power]]]
];

pointOperationBox[matrix_, coordinateSystem_String] := Module[
  {determinant, order},
  determinant = FullSimplify[Det[matrix]];
  order = matrixOrder[matrix];
  Which[
    identityMatrixQ[matrix], Style["E", Italic],
    TrueQ[PossibleZeroQ[determinant - 1]],
      rotationBox[matrix, coordinateSystem],
    minusIdentityMatrixQ[matrix], Style["I", Italic],
    TrueQ[PossibleZeroQ[determinant + 1]] && order === 2,
      mirrorBox[matrix],
    TrueQ[PossibleZeroQ[determinant + 1]],
      rotoinversionBox[matrix, coordinateSystem],
    True, Row[{Style["R", Italic], MatrixForm[matrix]}]
  ]
];

continuousZRotationBox[theta_] :=
  Subscript[Style["C", Italic], Row[{"z", "(", theta, ")"}]];

doubleCentralElementBox[] := Overscript[Style["E", Italic], "_"];

spinOperationBox[column_Association] := Module[
  {finiteSpin, spin, theta},
  finiteSpin = pointOperationBox[column["SpinMatrix"], "Cartesian"];
  spin = If[
    KeyExistsQ[column, "Element"] && AssociationQ[column["Element"]],
    theta = column["Element"]["Theta"];
    If[identityMatrixQ[column["SpinMatrix"]],
      continuousZRotationBox[theta],
      Row[{finiteSpin, " ", continuousZRotationBox[theta]}]
    ],
    If[TrueQ[column["BarredQ"]],
      Row[{finiteSpin, " ", doubleCentralElementBox[]}],
      finiteSpin
    ]
  ];
  If[TrueQ[column["AntiunitaryQ"]],
    Row[{spin, " ", Style["T", Italic, Darker[Red]]}],
    spin
  ]
];

translationBox[translation_List] := Row[{
  "(",
  Row[Riffle[(TraditionalForm[#] &) /@ translation, ","]],
  ")"
}];

operationNotationBox[column_Association] := Row[{
  "{ ",
  spinOperationBox[column],
  " | ",
  pointOperationBox[column["SpaceMatrix"], "Fractional"],
  " | ",
  translationBox[column["Translation"]],
  " }"
}];

OperationNotationBox[column_Association] := operationNotationBox[column];

integerVectorTeX[vector_List, left_String, right_String] := StringJoin[
  left,
  StringRiffle[If[IntegerQ[#], signedInteger[#], expressionTeX[#]] & /@ vector, "\\,"],
  right
];

cartesianAxisTeX[vector_List] := Lookup[
  <|
    {1, 0, 0} -> "x", {0, 1, 0} -> "y", {0, 0, 1} -> "z",
    {1, 1, 0} -> "x+y", {1, -1, 0} -> "x-y",
    {1, 0, 1} -> "x+z", {1, 0, -1} -> "x-z",
    {0, 1, 1} -> "y+z", {0, 1, -1} -> "y-z"
  |>,
  Key[vector],
  integerVectorTeX[vector, "[", "]"]
];

axisTeX[vector_List, "Cartesian"] := cartesianAxisTeX[vector];
axisTeX[vector_List, "Fractional"] :=
  integerVectorTeX[vector, "[", "]"];

rotationTeX[matrix_, coordinateSystem_String] := Module[
  {order, axis, subscript, symbol},
  order = matrixOrder[matrix];
  If[order === 1, Return["E"]];
  If[MissingQ[order], Return["R"]];
  axis = axisDirection[matrix];
  subscript = ToString[order] <> If[
    MissingQ[axis], "", axisTeX[axis, coordinateSystem]
  ];
  symbol = "C_{" <> subscript <> "}";
  With[{power = rotationPower[matrix, order, axis]},
    If[power === 1, symbol, symbol <> "^{" <> ToString[power] <> "}"]]
];

mirrorTeX[matrix_] := Module[{normal},
  normal = mirrorNormal[matrix];
  If[MissingQ[normal],
    "m",
    "m_{" <> integerVectorTeX[normal, "(", ")"] <> "}"
  ]
];

rotoinversionTeX[matrix_, coordinateSystem_String] := Module[
  {proper, order, axis, subscript, symbol},
  proper = -matrix;
  order = matrixOrder[proper];
  axis = axisDirection[proper];
  If[MissingQ[order], Return["R"]];
  subscript = ToString[order] <> If[
    MissingQ[axis], "", axisTeX[axis, coordinateSystem]
  ];
  symbol = "\\overline{C}_{" <> subscript <> "}";
  With[{power = rotationPower[proper, order, axis]},
    If[power === 1, symbol, symbol <> "^{" <> ToString[power] <> "}"]]
];

pointOperationTeX[matrix_, coordinateSystem_String] := Module[
  {determinant, order},
  determinant = FullSimplify[Det[matrix]];
  order = matrixOrder[matrix];
  Which[
    identityMatrixQ[matrix], "E",
    TrueQ[PossibleZeroQ[determinant - 1]],
      rotationTeX[matrix, coordinateSystem],
    minusIdentityMatrixQ[matrix], "I",
    TrueQ[PossibleZeroQ[determinant + 1]] && order === 2,
      mirrorTeX[matrix],
    TrueQ[PossibleZeroQ[determinant + 1]],
      rotoinversionTeX[matrix, coordinateSystem],
    True, "R"
  ]
];

expressionTeX[expression_] := ToString[TeXForm[expression], OutputForm];

spinOperationTeX[column_Association] := Module[
  {finiteSpin, spin, theta},
  finiteSpin = pointOperationTeX[column["SpinMatrix"], "Cartesian"];
  spin = If[
    KeyExistsQ[column, "Element"] && AssociationQ[column["Element"]],
    theta = expressionTeX[column["Element"]["Theta"]];
    If[identityMatrixQ[column["SpinMatrix"]],
      "C_{z}(" <> theta <> ")",
      finiteSpin <> "\\,C_{z}(" <> theta <> ")"
    ],
    If[TrueQ[column["BarredQ"]],
      finiteSpin <> "\\,\\overline{E}",
      finiteSpin
    ]
  ];
  If[TrueQ[column["AntiunitaryQ"]], spin <> "\\,T", spin]
];

translationTeX[translation_List] := StringJoin[
  "\\left(",
  StringRiffle[expressionTeX /@ translation, ","],
  "\\right)"
];

OperationNotationTeX[column_Association] := StringJoin[
  "\\left\\{",
  spinOperationTeX[column],
  "\\,\\middle|\\,",
  pointOperationTeX[column["SpaceMatrix"], "Fractional"],
  "\\,\\middle|\\,",
  translationTeX[column["Translation"]],
  "\\right\\}"
];

operationIndexBox[column_Association] := If[
  TrueQ[column["BarredQ"]],
  Overscript[column["BaseIndex"], "_"],
  column["BaseIndex"]
];

caseColor[case_] := Switch[
  case,
  "a", Lighter[Green, .91],
  "b", Lighter[Blue, .91],
  "c", Lighter[Orange, .89],
  _, Lighter[Gray, .9]
];

shortCase[case_] := If[MemberQ[{"a", "b", "c"}, case], case, "-"];

collinearDataQ[data_Association] := Module[{rows},
  rows = Lookup[data, "Rows", {}];
  rows =!= {} && KeyExistsQ[First[rows], "FamilyNo"]
];

Options[CorepresentationOperationGrid] = {
  "DetailedOperationHeaders" -> True,
  "ShowBranchColumn" -> False,
  "ShowWeightColumn" -> False
};

CorepresentationOperationGrid[data_Association,
    OptionsPattern[]] := Module[
  {columns, rows, collinearQ, showBranchQ, showWeightQ,
   metadataHeaders, metadataCount, spans, headerRows, headerCount,
   metadataValues, body, rowBackgrounds, headerBackgrounds},
  columns = data["OperationColumns"];
  rows = data["Rows"];
  collinearQ = collinearDataQ[data];
  showBranchQ = collinearQ && TrueQ[OptionValue["ShowBranchColumn"]];
  showWeightQ = collinearQ && TrueQ[OptionValue["ShowWeightColumn"]];
  metadataHeaders = Join[
    {Style["No.", Bold], Style["corep", Bold]},
    If[showBranchQ, {Style["branch", Bold]}, {}],
    If[showWeightQ, {Style["m / weight", Bold]}, {}],
    {Style["case", Bold], Style["dim", Bold]}
  ];
  metadataCount = Length[metadataHeaders];
  spans = ConstantArray[SpanFromLeft, metadataCount - 1];
  headerRows = If[TrueQ[OptionValue["DetailedOperationHeaders"]],
    {
      Join[{Style["Index", Bold]}, spans,
        Style[operationIndexBox[#], Bold] & /@ columns],
      Join[{Style["spin S (Cartesian)", Bold]}, spans,
        MatrixForm[#1["SpinMatrix"]] & /@ columns],
      Join[{Style["space R (fractional)", Bold]}, spans,
        MatrixForm[#1["SpaceMatrix"]] & /@ columns],
      Join[{Style["t (fractional)", Bold]}, spans,
        #1["Translation"] & /@ columns],
      Join[metadataHeaders,
        Style[
          operationNotationBox[#], Bold, LineBreakWithin -> False
        ] & /@ columns]
    },
    {Join[metadataHeaders,
      Style[
        operationNotationBox[#], Bold, LineBreakWithin -> False
      ] & /@ columns]}
  ];
  headerCount = Length[headerRows];
  body = MapIndexed[
    Function[{row, position},
      metadataValues = If[collinearQ,
        Join[
          {
            First[position],
            Subscript[Style["D", Italic],
              Row[{row["FamilyNo"], ",", row["WeightParameter"]}]]
          },
          If[showBranchQ, {row["Branch"]}, {}],
          If[showWeightQ,
            {Column[{
              Row[{Style["m = ", Bold], row["WeightParameter"]}],
              Row[{Style["weight = ", Bold], row["Weight"]}],
              Style[row["ParameterDomain"], Smaller]
            }, Alignment -> Center]},
            {}
          ],
          {shortCase[row["Case"]], row["Dimension"]}
        ],
        {
          First[position],
          Subscript[Style["D", Italic], row["RepresentationIndex"]],
          shortCase[row["Case"]],
          row["Dimension"]
        }
      ];
      Join[
        metadataValues,
        MatrixForm[#1["Matrix"]] & /@ row["Entries"]
      ]
    ],
    rows
  ];
  rowBackgrounds = MapIndexed[
    (First[#2] + headerCount) -> caseColor[#1["Case"]] &,
    rows
  ];
  headerBackgrounds = Table[
    index -> Lighter[Yellow, .9], {index, headerCount}
  ];
  Grid[
    Join[headerRows, body],
    Frame -> All,
    Alignment -> {Center, Center},
    Spacings -> {1.2, 1.0},
    Background -> {None, Join[headerBackgrounds, rowBackgrounds]},
    Dividers -> {All, All},
    ItemSize -> Automatic
  ]
];

End[];
EndPackage[];
