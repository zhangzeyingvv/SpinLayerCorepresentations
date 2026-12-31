(* ::Package:: *)

(*
  Complete matrix corepresentations for the continuous collinear backend.

  This file is intentionally separate from the legacy notebooks.  A group
  element is represented by

      <|"Finite" -> f, "Theta" -> theta|>  ==  f c_theta .

  Its operator is M(g) K^nu(g).  Hence the corepresentation algebra is

      M(g h) = M(g) Conjugate[M(h)]   if g is antiunitary,
      M(g h) = M(g) M(h)              otherwise.

  For Double, the lifted finite representatives obey X^2=T^2=c_(2 Pi),
  while (X T)^2=E.  The resulting 2 Pi cocycle is retained explicitly in
  the continuous angle.
*)

If[! MemberQ[$Packages, "CollinearCInfinityOptimized`"],
  Get[FileNameJoin[{
    DirectoryName[$InputFileName], "collinear_cinfty_optimized.wl"
  }]]
];

BeginPackage[
  "CollinearCInfinityCorepMatrices`",
  {"CollinearCInfinity`", "CollinearCInfinityOptimized`"}
];

CInfinityGroupElement::usage =
  "CInfinityGroupElement[finite,theta] represents the collinear element finite.c_theta.";

CInfinityElementMultiply::usage =
  "CInfinityElementMultiply[g,h,kind] multiplies two lifted Single or Double C_infinity elements.";

CInfinityElementInverse::usage =
  "CInfinityElementInverse[g,kind] returns the lifted inverse of a C_infinity element.";

CInfinityElementAntiunitaryQ::usage =
  "CInfinityElementAntiunitaryQ[g] tests whether the element is antiunitary.";

CInfinityFindIntertwiner::usage =
  "CInfinityFindIntertwiner[delta,barDelta] returns a unitary N satisfying delta[[i]].N == N.barDelta[[i]].";

BuildCollinearCorepresentation::usage =
  "BuildCollinearCorepresentation[prepared,kind,familyNo,m] constructs a complete Wigner corepresentation model, including its intertwiner.";

CollinearCorepMatrix::usage =
  "CollinearCorepMatrix[model,element] returns the coefficient matrix M(element); the represented operator is M K^nu.";

CollinearCorepOperator::usage =
  "CollinearCorepOperator[model,element] returns the corepresentation coefficient matrix and a separate antiunitary flag.";

CollinearCorepFiniteMatrixTable::usage =
  "CollinearCorepFiniteMatrixTable[model,theta] lists complete matrices for every finite quotient representative at the specified angle.";

CollinearCorepresentationTableData::usage =
  "CollinearCorepresentationTableData[prepared,kind] returns rows for all requested C_infinity corepresentations and columns for the finite symmetry-operation representatives. Use the WeightParameters, Theta, and OperationIndices options to choose the displayed part of the infinite group.";

CollinearCorepresentationGrid::usage =
  "CollinearCorepresentationGrid[prepared,kind] displays corepresentations as a matrix table: rows are corepresentations and columns are symmetry operations. Antiunitarity is shown in a separate header row. It can also be called as CollinearCorepresentationGrid[name,k,kind,db,finiteMap,structureCache].";

ClearCollinearCorepresentationTableCache::usage =
  "ClearCollinearCorepresentationTableCache[] clears memoized collinear table data without deleting packaged data.";

CollinearCorepresentationTableCacheInformation::usage =
  "CollinearCorepresentationTableCacheInformation[] reports memoized collinear table-data entries.";

VerifyCollinearCorepresentationAlgebra::usage =
  "VerifyCollinearCorepresentationAlgebra[model] exhaustively checks M(gh)=M(g) M(h)^(*) on the finite quotient and an angle grid.";

Begin["`Private`"];

$matrixTolerance = 10^-7;
$tableDataCache = <||>;
$maxTableDataCacheEntries = 16;

CInfinityGroupElement[finite_, theta_: 0] := <|
  "Finite" -> finite,
  "Theta" -> theta
|>;

spinBits[finite_] := Module[{spin, x, t},
  spin = finite[[1]];
  x = If[TrueQ[Det[spin[[;; 2, ;; 2]]] < 0], 1, 0];
  t = If[TrueQ[Det[spin] < 0], 1, 0];
  {x, t}
];

angleActionSign[finite_] := (-1)^First[spinBits[finite]];

CInfinityElementAntiunitaryQ[element_Association] :=
  Last[spinBits[element["Finite"]]] == 1;

rawFiniteMultiply[f_, g_] := {
  FullSimplify[f[[1]].g[[1]]],
  FullSimplify[f[[2]].g[[2]]],
  FullSimplify[f[[2]].g[[3]] + f[[3]]]
};

rawFiniteInverse[f_] := With[{r = FullSimplify[Inverse[f[[2]]]]},
  {FullSimplify[Inverse[f[[1]]]], r, FullSimplify[-r.f[[3]]]}
];

reduceFinite[finite_] := {
  finite[[1]], finite[[2]], Mod[FullSimplify[finite[[3]]], 1, 0]
};

liftCocycleAngle[f_, g_, "Single"] := 0;
liftCocycleAngle[f_, g_, "Double"] := Module[{bf, bg},
  bf = spinBits[f];
  bg = spinBits[g];
  2 Pi Mod[bf.bg, 2]
];

CInfinityElementMultiply[g_Association, h_Association, kind_String] :=
  CInfinityGroupElement[
    rawFiniteMultiply[g["Finite"], h["Finite"]],
    FullSimplify[
      angleActionSign[h["Finite"]] g["Theta"] + h["Theta"] +
        liftCocycleAngle[g["Finite"], h["Finite"], kind]
    ]
  ];

CInfinityElementInverse[g_Association, kind_String] := Module[
  {finiteInverse, cocycle},
  finiteInverse = rawFiniteInverse[g["Finite"]];
  cocycle = liftCocycleAngle[g["Finite"], finiteInverse, kind];
  CInfinityGroupElement[
    finiteInverse,
    FullSimplify[-angleActionSign[finiteInverse] g["Theta"] - cocycle]
  ]
];

sameFiniteQ[g_, h_] := Module[{index},
  index = CollinearCInfinity`Private`operationIndex[g, {h}];
  ! MissingQ[index]
];

finiteIndex[op_, elements_List] :=
  CollinearCInfinity`Private`operationIndex[reduceFinite[op], elements];

inFiniteSetQ[op_, elements_List] := ! MissingQ[finiteIndex[op, elements]];

lookupFiniteValue[association_Association, op_, k_List] := Module[
  {keys, reduced, lattice, phase, index},
  reduced = reduceFinite[op];
  lattice = op[[3, ;; Length[k]]] - reduced[[3, ;; Length[k]]];
  (* Keep symbolic q coordinates in the returned corepresentation matrix. *)
  phase = Exp[-2 Pi I k.lattice];
  If[KeyExistsQ[association, reduced],
    Return[FullSimplify[phase association[reduced]]]
  ];
  keys = Keys[association];
  index = CollinearCInfinity`Private`operationIndex[reduced, keys];
  If[MissingQ[index], Return[Missing["FiniteOperation", op]]];
  FullSimplify[phase Values[association][[index]]]
];

finiteIdentity[structure_Association] := Module[{all, candidate},
  (* Canonical representatives contain the exact identity. Keep the
     tolerance-based fallback for externally supplied operation sets. *)
  candidate = {IdentityMatrix[3], IdentityMatrix[3], {0, 0, 0}};
  If[MemberQ[structure["Lambda1"], candidate], Return[candidate]];
  all = structure["UnitaryFinitePart"];
  candidate = SelectFirst[
    structure["Lambda1"],
    Function[e,
      AllTrue[all, sameFiniteQ[CollinearMultiply[e, #], #] &]
    ],
    Missing["Identity"]
  ];
  If[MissingQ[candidate], First[structure["Lambda1"]], candidate]
];

weightValue[kind_, m_] := If[kind === "Double", m + 1/2, m];

zeroBlock[d_Integer] := ConstantArray[0, {d, d}];

blockDiagonal[a_, b_] := ArrayFlatten[{
  {a, ConstantArray[0, {Length[a], Length[b]}]},
  {ConstantArray[0, {Length[b], Length[a]}], b}
}];

baseSubgroupMatrix[prepared_Association, family_Association, kind_String, m_,
    element_Association] := Module[{finiteMatrices, value},
  finiteMatrices = family["FiniteRepresentation"]["Matrices"];
  value = lookupFiniteValue[
    finiteMatrices, element["Finite"], prepared["k"]
  ];
  If[MissingQ[value], Return[value]];
  FullSimplify[
    Exp[-I weightValue[kind, m] element["Theta"]] value
  ]
];

inducedUnitaryMatrix[prepared_Association, family_Association,
    kind_String, m_, element_Association] := Module[
  {structure, identity, r, representatives, d, blocks, transformed},
  structure = prepared["Structure"];
  identity = finiteIdentity[structure];
  r = First[structure["Lambda2"]];
  representatives = {
    CInfinityGroupElement[identity, 0],
    CInfinityGroupElement[r, 0]
  };
  d = family["FiniteDimension"];
  blocks = Table[
    transformed = CInfinityElementMultiply[
      CInfinityElementMultiply[
        CInfinityElementInverse[representatives[[i]], kind],
        element,
        kind
      ],
      representatives[[j]],
      kind
    ];
    If[inFiniteSetQ[transformed["Finite"], structure["Lambda1"]],
      baseSubgroupMatrix[prepared, family, kind, m, transformed],
      zeroBlock[d]
    ],
    {i, 2}, {j, 2}
  ];
  ArrayFlatten[blocks]
];

unitaryIrrepMatrix[prepared_Association, family_Association,
    kind_String, m_, element_Association] := Module[
  {finiteMatrices},
  If[CInfinityElementAntiunitaryQ[element],
    Return[Missing["AntiunitaryElement"]]
  ];
  Switch[family["MatrixConstructor"],
    "DirectCInfinityMatrix",
      baseSubgroupMatrix[prepared, family, kind, m, element],
    "DirectFinitePart",
      finiteMatrices = family["FiniteRepresentation"]["Matrices"];
      lookupFiniteValue[
        finiteMatrices, element["Finite"], prepared["k"]
      ],
    "InducedCInfinityMatrix",
      inducedUnitaryMatrix[prepared, family, kind, m, element],
    _,
      Missing["UnknownMatrixConstructor", family["MatrixConstructor"]]
  ]
];

numericMatrixResidual[matrix_] := Module[{numeric},
  (* Generic rational q values are used only for a stable numerical residual.
     The matrix stored in the model is never changed by this substitution. *)
  numeric = Quiet @ N[CollinearCInfinity`Private`automaticGenericPoint[matrix]];
  If[! MatrixQ[numeric, NumericQ], Infinity,
    Max[Append[Abs @ Flatten[numeric], 0]]
  ]
];

intertwinerResidual[n_, delta_List, barDelta_List] := Max[
  Append[
    MapThread[numericMatrixResidual[#1.n - n.#2] &, {delta, barDelta}],
    0
  ]
];

CInfinityFindIntertwiner::none =
  "No unitary intertwiner was found for the supplied representations.";
CInfinityFindIntertwiner::nonunitary =
  "The A.3-A.5 intertwiner has residual `1` and unitarity residual `2`.";

CInfinityFindIntertwiner[delta_List, barDelta_List] := Module[
  {pair = checkedIntertwiner[delta, barDelta]},
  If[pair === $Failed, $Failed, First[pair]]
];

(* Keep the residual for the model; do not repeat the full intertwining test. *)
checkedIntertwiner[delta_List, barDelta_List] := Module[
  {d, len, t, normSquared, n1t, n, residual, unitaryResidual},
  If[Length[delta] =!= Length[barDelta] || delta === {}, Return[$Failed]];
  len = Length[delta];
  d = Length[First[delta]];
  If[d == 1, Return[{{{1}}, intertwinerResidual[{{1}}, delta, barDelta]}]];
  (* Eq. (A.4): find a nonzero |N_(1,t)|^2. *)
  t = SelectFirst[
    Range[d],
    Function[index,
      normSquared = FullSimplify[
        d/len Total[
          Conjugate[delta[[All, 1, 1]]] barDelta[[All, index, index]]
        ]
      ];
      TrueQ[Abs[Quiet @ N[
        CollinearCInfinity`Private`automaticGenericPoint[normSquared]
      ]] > $matrixTolerance]
    ],
    Missing["NoNonzeroEntry"]
  ];
  If[MissingQ[t], Message[CInfinityFindIntertwiner::none]; Return[$Failed]];
  (* SelectFirst leaves normSquared at the successful pivot. *)
  n1t = FullSimplify[Sqrt[normSquared]];
  (* Eq. (A.5), with k=1 and i=t in the notation of the derivation. *)
  n = FullSimplify @ Table[
    d/(len Conjugate[n1t]) Total[
      Conjugate[delta[[All, 1, l]]] barDelta[[All, t, j]]
    ],
    {l, d}, {j, d}
  ];
  residual = intertwinerResidual[n, delta, barDelta];
  unitaryResidual = numericMatrixResidual[
    n.ConjugateTranspose[n] - IdentityMatrix[d]
  ];
  If[residual >= $matrixTolerance || unitaryResidual >= $matrixTolerance,
    Message[
      CInfinityFindIntertwiner::nonunitary, residual, unitaryResidual
    ];
    Return[$Failed]
  ];
  {n, residual}
];

validWeightQ[family_, kind_, m_] := Which[
  ! IntegerQ[m], False,
  kind === "Single" && family["Branch"] === "ZeroWeight", m == 0,
  kind === "Single" && MemberQ[
    {"NonzeroWeight", "PairedWeights"}, family["Branch"]
  ], m != 0,
  True, True
];

BuildCollinearCorepresentation::weight =
  "Weight parameter `1` is invalid for branch `2` of a `3` representation.";
BuildCollinearCorepresentation::family =
  "Family number `1` is outside the available range 1..`2`.";
BuildCollinearCorepresentation::intertwiner =
  "The Wigner indicator requires an intertwiner, but it could not be constructed.";

BuildCollinearCorepresentation[prepared_Association, kind_String,
    familyNo_Integer, m_Integer] := Module[{families},
  families = CollinearCorepRecordsPrepared[prepared, kind];
  If[families === $Failed, Return[$Failed]];
  BuildCollinearCorepresentation[
    prepared, kind, familyNo, m, families
  ]
];

BuildCollinearCorepresentation[prepared_Association, kind_String,
    familyNo_Integer, m_Integer, families_List] := Module[
  {family, structure, tau, antiFinite, a, unitaryElements,
   delta, barDelta, aInverse, conjugated, n, a2, da2, squareSign,
   checked, intertwinerCheck, squareCheck},
  If[familyNo < 1 || familyNo > Length[families],
    Message[BuildCollinearCorepresentation::family, familyNo, Length[families]];
    Return[$Failed]
  ];
  family = families[[familyNo]];
  If[! validWeightQ[family, kind, m],
    Message[BuildCollinearCorepresentation::weight, m, family["Branch"], kind];
    Return[$Failed]
  ];
  structure = prepared["Structure"];
  tau = family["CorepIndicator"];
  antiFinite = Join[structure["Lambda3"], structure["Lambda4"]];
  If[antiFinite === {} || tau === "x",
    Return[<|
      "Prepared" -> prepared,
      "ValueKind" -> kind,
      "WeightParameter" -> m,
      "FamilyNo" -> familyNo,
      "Family" -> family,
      "Indicator" -> "x",
      "Case" -> "UnitaryOnly",
      "Intertwiner" -> Missing["NotApplicable"],
      "IntertwinerMethod" -> Missing["NotApplicable"],
      "AntiunitaryRepresentative" -> Missing["NotApplicable"],
      "IntertwinerResidual" -> 0,
      "SquareResidual" -> 0
    |>]
  ];
  a = CInfinityGroupElement[First[antiFinite], 0];
  (* Case c uses the two inequivalent blocks directly, without N. *)
  If[MemberQ[{1, -1}, tau],
    aInverse = CInfinityElementInverse[a, kind];
    unitaryElements = CInfinityGroupElement[#, 0] & /@
      structure["UnitaryFinitePart"];
    delta = unitaryIrrepMatrix[prepared, family, kind, m, #] & /@
      unitaryElements;
    barDelta = Table[
      conjugated = CInfinityElementMultiply[
        CInfinityElementMultiply[aInverse, h, kind], a, kind
      ];
      Conjugate @ unitaryIrrepMatrix[
        prepared, family, kind, m, conjugated
      ],
      {h, unitaryElements}
    ];
    checked = checkedIntertwiner[delta, barDelta];
    If[checked === $Failed,
      Message[BuildCollinearCorepresentation::intertwiner]; Return[$Failed]
    ];
    {n, intertwinerCheck} = checked;
    a2 = CInfinityElementMultiply[a, a, kind];
    da2 = unitaryIrrepMatrix[prepared, family, kind, m, a2];
    squareSign = If[tau === -1, -1, 1];
    squareCheck = numericMatrixResidual[n.Conjugate[n] - squareSign da2],
    n = Missing["InequivalentRepresentations"];
    intertwinerCheck = squareCheck = 0
  ];
  <|
    "Prepared" -> prepared,
    "ValueKind" -> kind,
    "WeightParameter" -> m,
    "FamilyNo" -> familyNo,
    "Family" -> family,
    "Indicator" -> tau,
    "Case" -> Switch[tau, 1, "a", -1, "b", 0, "c", _, tau],
    "Intertwiner" -> n,
    "IntertwinerMethod" -> If[
      MatrixQ[n], "Appendix A, Eqs. (A.3)-(A.5)",
      Missing["InequivalentRepresentations"]
    ],
    "AntiunitaryRepresentative" -> a,
    "IntertwinerResidual" -> intertwinerCheck,
    "SquareResidual" -> squareCheck
  |>
];

transformedUnitaryMatrix[model_Association, h_Association] := Module[
  {prepared, family, kind, m, a, conjugated},
  prepared = model["Prepared"];
  family = model["Family"];
  kind = model["ValueKind"];
  m = model["WeightParameter"];
  a = model["AntiunitaryRepresentative"];
  conjugated = CInfinityElementMultiply[
    CInfinityElementMultiply[
      CInfinityElementInverse[a, kind], h, kind
    ],
    a,
    kind
  ];
  Conjugate @ unitaryIrrepMatrix[
    prepared, family, kind, m, conjugated
  ]
];

caseCRepresentativeMatrix[model_Association] := Module[
  {a, a2, dA2, d, zero},
  a = model["AntiunitaryRepresentative"];
  a2 = CInfinityElementMultiply[a, a, model["ValueKind"]];
  dA2 = unitaryIrrepMatrix[
    model["Prepared"], model["Family"], model["ValueKind"],
    model["WeightParameter"], a2
  ];
  d = Length[dA2];
  zero = zeroBlock[d];
  ArrayFlatten[{{zero, dA2}, {IdentityMatrix[d], zero}}]
];

CollinearCorepMatrix[model_Association, element_Association] := Module[
  {prepared, family, kind, m, tau, d, da, a, h, n, x, zero, w},
  prepared = model["Prepared"];
  family = model["Family"];
  kind = model["ValueKind"];
  m = model["WeightParameter"];
  tau = model["Indicator"];
  If[! CInfinityElementAntiunitaryQ[element],
    d = unitaryIrrepMatrix[prepared, family, kind, m, element];
    Return[Switch[
      tau,
      -1, blockDiagonal[d, d],
       0, blockDiagonal[d, transformedUnitaryMatrix[model, element]],
       _, d
    ]]
  ];
  If[tau === "x", Return[Missing["ElementOutsideUnitaryGroup"]]];
  a = model["AntiunitaryRepresentative"];
  h = CInfinityElementMultiply[
    element,
    CInfinityElementInverse[a, kind],
    kind
  ];
  n = model["Intertwiner"];
  Switch[tau,
    1,
      FullSimplify[
        unitaryIrrepMatrix[prepared, family, kind, m, h].n
      ],
    -1,
      x = FullSimplify[
        unitaryIrrepMatrix[prepared, family, kind, m, h].n
      ];
      zero = zeroBlock[Length[x]];
      ArrayFlatten[{{zero, -x}, {x, zero}}],
    0,
      w = caseCRepresentativeMatrix[model];
      FullSimplify[
        blockDiagonal[
          unitaryIrrepMatrix[prepared, family, kind, m, h],
          transformedUnitaryMatrix[model, h]
        ].w
      ],
    _,
      Missing["UnknownIndicator", tau]
  ]
];

CollinearCorepOperator[model_Association, element_Association] := Module[
  {anti = CInfinityElementAntiunitaryQ[element], matrix},
  matrix = CollinearCorepMatrix[model, element];
  <|
    "Element" -> element,
    "Matrix" -> matrix,
    "AntiunitaryQ" -> anti,
    "Operator" -> MatrixForm[matrix]
  |>
];

allFiniteRepresentatives[model_Association] := Module[{structure},
  structure = model["Prepared"]["Structure"];
  Join[
    structure["UnitaryFinitePart"],
    Join[structure["Lambda3"], structure["Lambda4"]]
  ]
];

CollinearCorepFiniteMatrixTable[model_Association, theta_: 0] :=
  MapIndexed[
    Join[
      <|"OperationNo" -> First[#2]|>,
      CollinearCorepOperator[
        model, CInfinityGroupElement[#1, theta]
      ]
    ] &,
    allFiniteRepresentatives[model]
  ];

automaticFamilyWeights[family_Association, kind_String] := Switch[
  family["Branch"],
  "ZeroWeight", {0},
  "NonzeroWeight" | "PairedWeights", {1},
  "HalfIntegerWeight" | "PairedHalfIntegerWeights", {0},
  _, If[kind === "Single", {0}, {0}]
];

symbolicWeightSpecificationQ[specification_] :=
  specification === Automatic || specification === "Symbolic" ||
    MatchQ[Unevaluated[specification], _Symbol];

symbolicFamilyWeight[family_Association, specification_] := If[
  family["Branch"] === "ZeroWeight",
  0,
  Which[
    MatchQ[Unevaluated[specification], _Symbol], specification,
    True, Symbol["Global`m"]
  ]
];

tableParameterAssumptions[family_Association, kind_String, m_, theta_] :=
  And[
    If[IntegerQ[m], True,
      Element[m, Integers] && If[
        kind === "Single" && MemberQ[
          {"NonzeroWeight", "PairedWeights"}, family["Branch"]
        ],
        m != 0,
        True
      ]
    ],
    If[NumericQ[theta], True, Element[theta, Reals]]
  ];

familyWeights[family_Association, kind_String, familyNo_Integer,
    specification_] := Module[{candidates},
  candidates = Which[
    specification === Automatic,
      automaticFamilyWeights[family, kind],
    IntegerQ[specification],
      {specification},
    ListQ[specification],
      specification,
    AssociationQ[specification],
      Lookup[
        specification, familyNo,
        Lookup[specification, family["Branch"], {}]
      ],
    True,
      {}
  ];
  If[IntegerQ[candidates], candidates = {candidates}];
  Select[
    DeleteDuplicates @ Cases[candidates, _Integer],
    validWeightQ[family, kind, #] &
  ]
];

Options[CollinearCorepresentationTableData] = {
  "WeightParameters" -> Automatic,
  "Theta" -> Automatic,
  "OperationIndices" -> All,
  "ExpandDoubleGroup" -> True
};

collinearTableDataCacheKey[
    prepared_Association, kind_String, families_List, weightParameters_, theta_,
    operationIndices_, expandDoubleGroup_] := {
  prepared["SLG"],
  prepared["k"], kind, Hash[{prepared["Structure"], families}],
  HoldComplete[
    weightParameters, theta, operationIndices, expandDoubleGroup
  ]
};

ClearCollinearCorepresentationTableCache[] :=
  ($tableDataCache = <||>; Null);

CollinearCorepresentationTableCacheInformation[] := <|
  "EntryCount" -> Length[$tableDataCache],
  "Keys" -> Keys[$tableDataCache],
  "MaxEntryCount" -> $maxTableDataCacheEntries
|>;

storeCollinearTableData[cacheKey_, data_] := Module[{},
  If[Length[$tableDataCache] >= $maxTableDataCacheEntries,
    KeyDropFrom[$tableDataCache, First[Keys[$tableDataCache]]]
  ];
  $tableDataCache[cacheKey] = data
];

CollinearCorepresentationTableData::indices =
  "OperationIndices must be All or a list of integers between 1 and `1`.";

CollinearCorepresentationTableData[prepared_Association, kind_String,
    OptionsPattern[]] := Module[{families},
  families = CollinearCorepRecordsPrepared[prepared, kind];
  If[families === $Failed, Return[$Failed]];
  CollinearCorepresentationTableData[
    prepared, kind, families,
    "WeightParameters" -> OptionValue["WeightParameters"],
    "Theta" -> OptionValue["Theta"],
    "OperationIndices" -> OptionValue["OperationIndices"],
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
  ]
];

CollinearCorepresentationTableData[
    prepared_Association, kind_String, families_List,
    OptionsPattern[]] := Module[
  {cacheKey, finite, indices, theta, elements, weightSpecification,
   symbolicMode, rows, weights, model, displayModel, displayM,
   buildM, assumptions, makeRow, operationColumns, baseElements,
   baseOperationColumns, expandDoubleQ, barredElement, data},
  cacheKey = collinearTableDataCacheKey[
    prepared, kind, families,
    OptionValue["WeightParameters"],
    OptionValue["Theta"],
    OptionValue["OperationIndices"],
    OptionValue["ExpandDoubleGroup"]
  ];
  If[KeyExistsQ[$tableDataCache, cacheKey],
    Return[$tableDataCache[cacheKey]]
  ];
  finite = Join[
    prepared["Structure"]["UnitaryFinitePart"],
    prepared["Structure"]["Lambda3"],
    prepared["Structure"]["Lambda4"]
  ];
  indices = OptionValue["OperationIndices"];
  indices = If[indices === All, Range[Length[finite]], indices];
  If[
    ! ListQ[indices] ||
      ! AllTrue[indices, IntegerQ[#] && 1 <= # <= Length[finite] &],
    Message[CollinearCorepresentationTableData::indices, Length[finite]];
    Return[$Failed]
  ];
  theta = Replace[
    OptionValue["Theta"],
    Automatic :> Symbol["Global`\[Theta]"]
  ];
  baseElements = CInfinityGroupElement[finite[[#]], theta] & /@ indices;
  baseOperationColumns = MapThread[
    Function[{element, index},
      Module[{finiteOperation, anti},
        finiteOperation = element["Finite"];
        anti = CInfinityElementAntiunitaryQ[element];
        <|
          "Index" -> index,
          "BaseIndex" -> index,
          "BarredQ" -> False,
          "Element" -> element,
          "SpinMatrixRaw" -> finiteOperation[[1]],
          "SpinMatrix" -> If[anti, -finiteOperation[[1]], finiteOperation[[1]]],
          "SpaceMatrix" -> finiteOperation[[2]],
          "Translation" -> finiteOperation[[3]],
          "AntiunitaryQ" -> anti,
          "AntiLabel" -> If[anti, "anti", ""]
        |>
      ]
    ],
    {baseElements, indices}
  ];
  expandDoubleQ = kind === "Double" &&
    TrueQ[OptionValue["ExpandDoubleGroup"]];
  barredElement[element_Association] := CInfinityGroupElement[
    element["Finite"], FullSimplify[element["Theta"] + 2 Pi]
  ];
  operationColumns = If[expandDoubleQ,
    Join[
      baseOperationColumns,
      Join[
        #,
        <|"BarredQ" -> True, "Element" -> barredElement[#Element]|>
      ] & /@ baseOperationColumns
    ],
    baseOperationColumns
  ];
  elements = Lookup[operationColumns, "Element"];
  weightSpecification = OptionValue["WeightParameters"];
  symbolicMode = symbolicWeightSpecificationQ[weightSpecification];
  makeRow[familyNo_, buildWeight_, shownWeight_] := Module[
    {family, entries, baseEntries},
    family = families[[familyNo]];
    model = BuildCollinearCorepresentation[
      prepared, kind, familyNo, buildWeight, families
    ];
    If[! AssociationQ[model], Return[Nothing]];
    displayModel = Join[
      model, <|"WeightParameter" -> shownWeight|>
    ];
    assumptions = tableParameterAssumptions[
      family, kind, shownWeight, theta
    ];
    baseEntries = MapThread[
      Function[{element, column},
        <|
          "OperationIndex" -> column["Index"],
          "BaseIndex" -> column["BaseIndex"],
          "BarredQ" -> False,
          "Matrix" -> FullSimplify[
            CollinearCorepMatrix[displayModel, element], assumptions
          ],
          "AntiunitaryQ" -> column["AntiunitaryQ"]
        |>
      ],
      {baseElements, baseOperationColumns}
    ];
    entries = If[expandDoubleQ,
      Join[
        baseEntries,
        Join[#,
          <|
            "BarredQ" -> True,
            "Matrix" -> FullSimplify[-#Matrix, assumptions]
          |>
        ] & /@ baseEntries
      ],
      baseEntries
    ];
    <|
      "FamilyNo" -> familyNo,
      "FiniteRepIndex" ->
        Lookup[family, "FiniteRepIndex", Missing["NotAvailable"]],
      "Branch" -> family["Branch"],
      "ParameterDomain" -> family["ParameterDomain"],
      "WeightParameter" -> shownWeight,
      "Weight" -> weightValue[kind, shownWeight],
      "Indicator" -> model["Indicator"],
      "Case" -> model["Case"],
      "Dimension" -> family["CorepDimension"],
      "Model" -> displayModel,
      "ConstructionModel" -> model,
      "Assumptions" -> assumptions,
      "Entries" -> entries
    |>
  ];
  rows = If[symbolicMode,
    Table[
      buildM = First @ automaticFamilyWeights[
        families[[familyNo]], kind
      ];
      displayM = symbolicFamilyWeight[
        families[[familyNo]], weightSpecification
      ];
      makeRow[familyNo, buildM, displayM],
      {familyNo, Length[families]}
    ],
    Flatten @ Table[
      weights = familyWeights[
        families[[familyNo]], kind, familyNo, weightSpecification
      ];
      Table[makeRow[familyNo, m, m], {m, weights}],
      {familyNo, Length[families]}
    ]
  ];
  data = <|
    "SLG" -> prepared["SLG"],
    "k" -> prepared["k"],
    "ValueKind" -> kind,
    "Theta" -> theta,
    "ThetaDomain" -> If[expandDoubleQ,
      "theta in [0,2 Pi), with explicit barred partners",
      If[kind === "Double", "theta in [0,4 Pi)",
        "theta in [0,2 Pi)"]
    ],
    "DoubleGroupExpandedQ" -> expandDoubleQ,
    "PhysicalOperationCount" -> Length[baseOperationColumns],
    "DisplayedOperationCount" -> Length[operationColumns],
    "OperationIndices" -> indices,
    "Elements" -> elements,
    "OperationColumns" -> operationColumns,
    "Rows" -> rows
  |>;
  storeCollinearTableData[cacheKey, data];
  data
];

CollinearCorepresentationTableData[name_String, k_List, kind_String,
    db_Association, finiteMap_Association, structureCache_Association,
    OptionsPattern[]] := Module[{prepared},
  prepared = PrepareCollinearKData[
    name, k, db, finiteMap, structureCache
  ];
  If[prepared === $Failed, Return[$Failed]];
  CollinearCorepresentationTableData[
    prepared, kind,
    "WeightParameters" -> OptionValue["WeightParameters"],
    "Theta" -> OptionValue["Theta"],
    "OperationIndices" -> OptionValue["OperationIndices"],
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
  ]
];

operationGridName[column_Association] := Module[{finiteLabel},
  finiteLabel = Subscript[Style["g", Italic], column["BaseIndex"]];
  If[TrueQ[column["BarredQ"]],
    finiteLabel = Overscript[finiteLabel, "_"]
  ];
  Row[{
    finiteLabel, " ",
    Subscript[Style["c", Italic],
      If[TrueQ[column["BarredQ"]],
        column["Element"]["Theta"] - 2 Pi,
        column["Element"]["Theta"]
      ]
    ]
  }]
];

corepGridEntry[entry_Association] := MatrixForm[entry["Matrix"]];

corepCaseColor[case_] := Switch[
  case,
  "a", Lighter[Green, .91],
  "b", Lighter[Blue, .91],
  "c", Lighter[Orange, .89],
  "UnitaryOnly", Lighter[Gray, .9],
  _, White
];

Options[CollinearCorepresentationGrid] = Join[
  Options[CollinearCorepresentationTableData],
  {
    "DetailedOperationHeaders" -> True,
    "ShowBranchColumn" -> False,
    "ShowWeightColumn" -> False
  }
];

CollinearCorepresentationGrid[prepared_Association, kind_String,
    opts : OptionsPattern[]] := Module[
  {families = CollinearCorepRecordsPrepared[prepared, kind]},
  If[families === $Failed, Return[$Failed]];
  CollinearCorepresentationGrid[prepared, kind, families, opts]
];

CollinearCorepresentationGrid[prepared_Association, kind_String,
    families_List, OptionsPattern[]] := Module[
  {data, detailedQ, showBranchQ, showWeightQ, metadataHeaders,
   metadataValues, metadataCount, spans, operationColumns, headerRows,
   headerCount, body, rowBackgrounds, headerBackgrounds, shortCase},
  data = CollinearCorepresentationTableData[
    prepared, kind, families,
    "WeightParameters" -> OptionValue["WeightParameters"],
    "Theta" -> OptionValue["Theta"],
    "OperationIndices" -> OptionValue["OperationIndices"],
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
  ];
  If[data === $Failed, Return[$Failed]];
  detailedQ = OptionValue["DetailedOperationHeaders"];
  showBranchQ = TrueQ[OptionValue["ShowBranchColumn"]];
  showWeightQ = TrueQ[OptionValue["ShowWeightColumn"]];
  metadataHeaders = Join[
    {Style["No.", Bold], Style["corep", Bold]},
    If[showBranchQ, {Style["branch", Bold]}, {}],
    If[showWeightQ, {Style["m / weight", Bold]}, {}],
    {Style["case", Bold], Style["dim", Bold]}
  ];
  metadataCount = Length[metadataHeaders];
  spans = ConstantArray[SpanFromLeft, metadataCount - 1];
  operationColumns = data["OperationColumns"];
  headerRows = If[TrueQ[detailedQ],
    {
      Join[{Style["Index", Bold]}, spans,
        Style[#1["Index"], Bold] & /@ operationColumns],
      Join[{Style["Element", Bold]}, spans,
        Style[operationGridName[#1], Bold, 14] & /@ operationColumns],
      Join[{Style["spin S", Bold]}, spans,
        MatrixForm[#1["SpinMatrix"]] & /@ operationColumns],
      Join[{Style["space R", Bold]}, spans,
        MatrixForm[#1["SpaceMatrix"]] & /@ operationColumns],
      Join[{Style["t", Bold]}, spans,
        #1["Translation"] & /@ operationColumns],
      Join[{Style["anti", Bold]}, spans,
        If[#1["AntiunitaryQ"], Style["anti", Red, Bold], ""] & /@
          operationColumns],
      Join[metadataHeaders,
        Style[operationGridName[#1], Bold] & /@ operationColumns]
    },
    {Join[metadataHeaders,
      Style[operationGridName[#1], Bold] & /@ operationColumns]}
  ];
  headerCount = Length[headerRows];
  shortCase[case_] := If[MemberQ[{"a", "b", "c"}, case], case, "-"];
  body = MapIndexed[
    Function[{row, position},
      metadataValues = Join[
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
      ];
      Join[
        metadataValues,
        corepGridEntry /@ row["Entries"]
      ]
    ],
    data["Rows"]
  ];
  rowBackgrounds = MapIndexed[
    (First[#2] + headerCount) -> corepCaseColor[#1["Case"]] &,
    data["Rows"]
  ];
  headerBackgrounds = Table[
    index -> Lighter[Yellow, .9], {index, headerCount}
  ];
  Grid[
    Join[headerRows, body],
    Frame -> All,
    Alignment -> {Center, Center},
    Spacings -> {1.2, 1.0},
    Background -> {
      None, Join[headerBackgrounds, rowBackgrounds]
    },
    Dividers -> {All, All},
    ItemSize -> All
  ]
];

CollinearCorepresentationGrid[name_String, k_List, kind_String,
    db_Association, finiteMap_Association, structureCache_Association,
    OptionsPattern[]] := Module[{prepared},
  prepared = PrepareCollinearKData[
    name, k, db, finiteMap, structureCache
  ];
  If[prepared === $Failed, Return[$Failed]];
  CollinearCorepresentationGrid[
    prepared, kind,
    "WeightParameters" -> OptionValue["WeightParameters"],
    "Theta" -> OptionValue["Theta"],
    "OperationIndices" -> OptionValue["OperationIndices"],
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"],
    "DetailedOperationHeaders" -> OptionValue["DetailedOperationHeaders"],
    "ShowBranchColumn" -> OptionValue["ShowBranchColumn"],
    "ShowWeightColumn" -> OptionValue["ShowWeightColumn"]
  ]
];

Options[VerifyCollinearCorepresentationAlgebra] = {
  "Angles" -> {0, Pi/7},
  "Tolerance" -> 10^-7,
  "MaxFailures" -> 20
};

VerifyCollinearCorepresentationAlgebra[model_Association,
    OptionsPattern[]] := Module[
  {angles, tolerance, maxFailures, finite, elements, k, anti, matrices,
   matrixAt, products = <||>, failureCount = 0, failures = {}, g, h,
   rawProduct, reducedProduct, lattice, blochPhase, rhs, lhs, residual,
   category, categories, residualLists, categoryReports, maxResidual, passQ},
  angles = OptionValue["Angles"];
  tolerance = OptionValue["Tolerance"];
  maxFailures = OptionValue["MaxFailures"];
  k = model["Prepared"]["k"];
  finite = If[model["Indicator"] === "x",
    model["Prepared"]["Structure"]["UnitaryFinitePart"],
    allFiniteRepresentatives[model]
  ];
  elements = Flatten[
    Table[CInfinityGroupElement[f, theta], {f, finite}, {theta, angles}],
    1
  ];
  (* Cache only within this model. Keep the complete angle, including
     the 2 Pi lift in Double, as part of the reduced product key. *)
  matrixAt[e_] := If[KeyExistsQ[products, e], products[e],
    products[e] = CollinearCorepMatrix[model, e]];
  anti = CInfinityElementAntiunitaryQ /@ elements;
  matrices = matrixAt /@ elements;
  categories = {"OO", "OA", "AO", "AA"};
  residualLists = Association[Reap[Do[
    g = elements[[i]];
    h = elements[[j]];
    category = categories[[1 + 2 Boole[anti[[i]]] + Boole[anti[[j]]]]];
    rawProduct = CInfinityElementMultiply[g, h, model["ValueKind"]];
    reducedProduct = CInfinityGroupElement[
      reduceFinite[rawProduct["Finite"]], rawProduct["Theta"]
    ];
    lattice = rawProduct["Finite"][[3, ;; Length[k]]] -
      reducedProduct["Finite"][[3, ;; Length[k]]];
    blochPhase = Exp[-2 Pi I k.lattice];
    (* Same four-branch convention as check[] in
       lsgcorepv2double-mat.nb: conjugate the right matrix exactly when
       the left operation is antiunitary.  Raw translations are retained
       in rawProduct and then converted to the explicit Bloch-phase
       correction used by the legacy check function.  The sign follows the
       present paper convention D({R|t}) proportional to Exp[-I k.t]. *)
    lhs = matrices[[i]].If[anti[[i]], Conjugate[matrices[[j]]], matrices[[j]]];
    rhs = blochPhase matrixAt[reducedProduct];
    residual = numericMatrixResidual[lhs - rhs];
    Sow[residual, category];
    If[! TrueQ[residual < tolerance],
      failureCount++;
      If[Length[failures] < maxFailures,
        AppendTo[failures, <|
          "Category" -> category,
          "Left" -> g,
          "Right" -> h,
          "RawProduct" -> rawProduct,
          "ReducedProduct" -> reducedProduct,
          "LatticeTranslation" -> lattice,
          "BlochPhase" -> blochPhase,
          "Residual" -> residual
        |>]
      ]
    ],
    {i, Length[elements]}, {j, Length[elements]}
  ], Alternatives @@ categories, Rule][[2]]];
  categoryReports = Association @ Table[
    With[{values = Lookup[residualLists, category, {}]},
      category -> <|
        "PairCount" -> Length[values],
        "MaxResidual" -> If[values === {}, 0., Max[values]],
        "Residuals" -> Sort @ DeleteDuplicates[Chop[values, tolerance]],
        "PassQ" -> AllTrue[values, # < tolerance &]
      |>
    ],
    {category, categories}
  ];
  maxResidual = Max[0., Lookup[Values[categoryReports], "MaxResidual"]];
  passQ = failureCount == 0 && maxResidual < tolerance &&
    model["IntertwinerResidual"] < tolerance &&
    model["SquareResidual"] < tolerance;
  <|
    "PassQ" -> passQ,
    "PairCount" -> Total[Lookup[Values[categoryReports], "PairCount"]],
    "ElementCount" -> Length[elements],
    "MaxResidual" -> maxResidual,
    "FailureCount" -> failureCount,
    "Failures" -> failures,
    "Categories" -> categoryReports,
    "CheckConvention" ->
      "OO/OA: M(g)M(h); AO/AA: M(g)Conjugate[M(h)]",
    "TranslationConvention" ->
      "Legacy phase-corrected check; D({R|t}) uses Exp[-I k.t]",
    "IntertwinerResidual" -> model["IntertwinerResidual"],
    "SquareResidual" -> model["SquareResidual"],
    "IntertwinerMethod" -> "Appendix A, Eqs. (A.3)-(A.5)"
  |>
];

End[];
EndPackage[];
