(* ::Package:: *)

(*
  Continuous-spin backend for collinear spin layer groups.

  This file replaces the finite C4z/C2z spin-only proxies used by the old
  notebooks.  It keeps only the finite non-trivial part of the little group
  and represents C_infinity (or its double cover) by an integer-labelled
  character family.

  The notation follows Paper/SLG.tex, especially Eqs. (9), (10), and the
  section "Small coreps of collinear SLGs".
*)

BeginPackage["CollinearCInfinity`"];

CollinearLittleStructure::usage =
  "CollinearLittleStructure[slg,k] constructs Lambda1,...,Lambda4 and the finite part U'_k for a collinear SLG association. CollinearLittleStructure[name,k,db] looks up name in db.";

CollinearStructureSignature::usage =
  "CollinearStructureSignature[structure] gives the non-emptiness pattern of Lambda1,...,Lambda4.";

ValidateCollinearStructures::usage =
  "ValidateCollinearStructures[db,hspdb] scans all listed k strata and summarizes the Lambda_i patterns.";

CollinearWeight::usage =
  "CollinearWeight[\"Single\",m] is m; CollinearWeight[\"Double\",m] is m+1/2.";

CInfinityCharacter::usage =
  "CInfinityCharacter[kind,m,theta] gives exp(-I j theta), with j=m for Single and j=m+1/2 for Double.";

CollinearRepresentationFamilies::usage =
  "CollinearRepresentationFamilies[structure,kind] returns the parameterized direct/induced representation branches required for C_infinity.";

DirectCInfinityMatrix::usage =
  "DirectCInfinityMatrix[finiteRep,u,theta,kind,m] evaluates D'(u) exp(-I j theta). finiteRep may be an Association or a function.";

InducedCInfinityMatrix::usage =
  "InducedCInfinityMatrix[finiteRep,r,u,theta,coset,kind,m] evaluates the induced matrix in the semidirect case. coset is \"V\" or \"rV\".";

CollinearMultiply::usage =
  "CollinearMultiply[g,h] multiplies two stored spin-space operations {S,R,t}, reducing translations modulo one.";

CollinearInverse::usage =
  "CollinearInverse[g] gives the inverse of a stored spin-space operation.";

CorepDimensionFromIndicator::usage =
  "CorepDimensionFromIndicator[d,tau] returns the corep dimension obtained from a d-dimensional unitary rep and Wigner indicator tau. tau may be 1, 0, -1, or \"x\".";

LegacyCorepDimensions::usage =
  "LegacyCorepDimensions[result] extracts the distinct matrix dimensions from an old lsgcorep result association.";

CompareCollinearDimensions::usage =
  "CompareCollinearDimensions[legacy,newDims] compares the distinct old corep dimensions with newDims.";

FiniteProjectiveDescriptor::usage =
  "FiniteProjectiveDescriptor[elements,k] builds the {multiplication table,cocycle table,central order,extension order} key used by the existing msetmap database.";

FiniteSmallRepresentations::usage =
  "FiniteSmallRepresentations[elements,k,msetmap] returns the finite small representations and dimensions reused by the C_infinity construction.";

CollinearCorepRecords::usage =
  "CollinearCorepRecords[structure,kind,msetmap] constructs parameterized C_infinity corep records, including Wigner indicators and dimensions.";

CInfinityDimensionSignature::usage =
  "CInfinityDimensionSignature[records] gives the distinct corep dimensions represented by a list of C_infinity family records.";

CollinearCInfinityCorep::usage =
  "CollinearCInfinityCorep[name,k,kind,db,msetmap] is the continuous-spin replacement for the collinear branch of lsgcorep. It returns the Lambda_i structure, parameterized corep records, and dimension signature.";

Begin["`Private`"];

$spinE = IdentityMatrix[3];
$spinC2x = DiagonalMatrix[{1, -1, -1}];
$spinC2xT = -$spinC2x;
$spinT = -IdentityMatrix[3];

CollinearLittleStructure::badslg =
  "The SLG data must be an Association containing the keys \"H\" and \"Q\".";
CollinearLittleStructure::badname =
  "SLG `1` is not present in the supplied database.";
CollinearLittleStructure::badk =
  "k must be a two- or three-component reciprocal-coordinate vector.";

Options[CollinearLittleStructure] = {
  "GenericPointRules" -> Automatic
};

automaticGenericPoint[k_] := k /. s_Symbol :> Switch[
  SymbolName[Unevaluated[s]],
  "q1", 1/17,
  "q2", 1/19,
  "q3", 1/23,
  _, s
];

evaluationK[k_, Automatic] := automaticGenericPoint[k];
evaluationK[k_, None] := k;
evaluationK[k_, rules_List] := k /. rules;

sameReciprocalPointQ[x_, y_] := TrueQ[
  FullSimplify[Mod[x - y, 1, 0]] == ConstantArray[0, Length[x]]
];

nontrivialElements[slg_Association] := DeleteDuplicates @ Flatten[
  Table[
    {
      q[[1]],
      q[[2]].h[[1]],
      Mod[q[[2]].h[[2]] + q[[3]], 1, 0]
    },
    {h, slg["H"]}, {q, slg["Q"]}
  ],
  1
];

reciprocalAction[op_, k_] :=
  Transpose[Inverse[op[[2]]]][[;; Length[k], ;; Length[k]]].k;

spinParity[op_] := Sign[FullSimplify[Det[op[[1]]]]];

canonicalElement[spin_, op_] := {spin, op[[2]], op[[3]]};

sector[ops_, parity_, targetSign_, k_, spin_] :=
  DeleteDuplicates[
    canonicalElement[spin, #] & /@ Select[
      ops,
      spinParity[#] == parity &&
        sameReciprocalPointQ[reciprocalAction[#, k], targetSign k] &
    ]
  ];

CollinearLittleStructure[name_String, k_List, db_Association, opts : OptionsPattern[]] :=
  If[
    MissingQ[db[name]],
    Message[CollinearLittleStructure::badname, name]; $Failed,
    CollinearLittleStructure[db[name], k, opts]
  ];

CollinearLittleStructure[slg_Association, k_List, OptionsPattern[]] := Module[
  {keval, ops, lambda1, lambda2, lambda3, lambda4, unitary, antiunitary},
  If[! AllTrue[{"H", "Q"}, KeyExistsQ[slg, #] &],
    Message[CollinearLittleStructure::badslg]; Return[$Failed]
  ];
  If[! MemberQ[{2, 3}, Length[k]],
    Message[CollinearLittleStructure::badk]; Return[$Failed]
  ];

  keval = evaluationK[k, OptionValue["GenericPointRules"]];
  ops = nontrivialElements[slg];

  (* Eq. (9): the four finite coset representatives. *)
  lambda1 = sector[ops,  1,  1, keval, $spinE];
  lambda2 = sector[ops, -1,  1, keval, $spinC2x];
  lambda3 = sector[ops,  1, -1, keval, $spinC2xT];
  lambda4 = sector[ops, -1, -1, keval, $spinT];

  unitary = Join[lambda1, lambda2];
  antiunitary = Join[lambda3, lambda4];

  <|
    "k" -> k,
    "EvaluationK" -> keval,
    "Lambda1" -> lambda1,
    "Lambda2" -> lambda2,
    "Lambda3" -> lambda3,
    "Lambda4" -> lambda4,
    "BaseSubgroup" -> lambda1,
    "UnitaryFinitePart" -> unitary,
    "AntiunitaryFinitePart" -> antiunitary,
    "SemidirectQ" -> (lambda2 =!= {}),
    "AntiunitaryQ" -> (antiunitary =!= {}),
    "FinitePartOrders" -> <|
      "Lambda1" -> Length[lambda1],
      "Lambda2" -> Length[lambda2],
      "Lambda3" -> Length[lambda3],
      "Lambda4" -> Length[lambda4],
      "UnitaryFinitePart" -> Length[unitary]
    |>
  |>
];

CollinearLittleStructure[___] := (
  Message[CollinearLittleStructure::badslg]; $Failed
);

CollinearStructureSignature[structure_Association] :=
  (# =!= {} & /@ Lookup[structure, {"Lambda1", "Lambda2", "Lambda3", "Lambda4"}]);

ValidateCollinearStructures[db_Association, hspdb_Association] := Module[
  {records, missingHSP, bad, signatures},
  missingHSP = Select[Keys[db], MissingQ[hspdb[#]] &];
  records = Reap[
    Do[
      If[! MissingQ[hspdb[name]],
        Do[
          Sow @ <|
            "SLG" -> name,
            "k" -> k,
            "Structure" -> CollinearLittleStructure[db[name], k]
          |>,
          {k, Flatten[Values[hspdb[name]], 1]}
        ]
      ],
      {name, Keys[db]}
    ]
  ];
  records = If[Length[records[[2]]] == 0, {}, First[records[[2]]]];
  bad = Select[records, #Structure === $Failed || #Structure["Lambda1"] === {} &];
  signatures = CollinearStructureSignature[#Structure] & /@ records;
  <|
    "SLGCount" -> Length[db],
    "KStratumCount" -> Length[records],
    "MissingHSPKeys" -> missingHSP,
    "InvalidRecords" -> bad,
    "SignatureCounts" -> Counts[signatures]
  |>
];

CollinearWeight["Single", m_] := m;
CollinearWeight["Double", m_] := m + 1/2;
CollinearWeight[kind_, _] := (Message[CollinearWeight::kind, kind]; $Failed);
CollinearWeight::kind = "Value kind must be \"Single\" or \"Double\", not `1`.";

CInfinityCharacter[kind_, m_, theta_] :=
  Exp[-I CollinearWeight[kind, m] theta];

weightBranch[kind_, "Zero"] := <|
  "Parameter" -> "m",
  "ParameterDomain" -> "m = 0",
  "Weight" -> If[kind === "Single", 0, Missing["NotApplicable"]]
|>;
weightBranch[kind_, "Nonzero"] := <|
  "Parameter" -> "m",
  "ParameterDomain" -> If[kind === "Single", "m in Integers, m != 0", "m in Integers"],
  "Weight" -> If[kind === "Single", "m", "m + 1/2"]
|>;

CollinearRepresentationFamilies::kind =
  "Value kind must be \"Single\" or \"Double\", not `1`.";

CollinearRepresentationFamilies[structure_Association, kind_String] := Module[
  {semidirect, anti, f1, f2, common, zero, nonzero},
  If[! MemberQ[{"Single", "Double"}, kind],
    Message[CollinearRepresentationFamilies::kind, kind]; Return[$Failed]
  ];
  semidirect = TrueQ[structure["SemidirectQ"]];
  anti = TrueQ[structure["AntiunitaryQ"]];
  f1 = structure["Lambda3"] =!= {};
  f2 = structure["Lambda4"] =!= {};
  common = <|
    "ValueKind" -> kind,
    "Product" -> If[semidirect, "Semidirect", "Direct"],
    "AntiunitaryQ" -> anti,
    "F1Q" -> f1,
    "F2Q" -> f2
  |>;

  If[! semidirect,
    (* D_{k,m}(u c_theta)=D'_k(u) Delta_m(c_theta). *)
    If[kind === "Single",
      zero = Join[common, weightBranch[kind, "Zero"], <|
        "Branch" -> "ZeroWeight",
        "FiniteRepresentationSource" -> "Lambda1",
        "UnitaryDimensionMultiplier" -> 1,
        "MatrixConstructor" -> "DirectCInfinityMatrix"
      |>];
      nonzero = Join[common, weightBranch[kind, "Nonzero"], <|
        "Branch" -> "NonzeroWeight",
        "FiniteRepresentationSource" -> "Lambda1",
        "UnitaryDimensionMultiplier" -> 1,
        "MatrixConstructor" -> "DirectCInfinityMatrix"
      |>];
      {zero, nonzero},
      {Join[common, weightBranch[kind, "Nonzero"], <|
        "Branch" -> "HalfIntegerWeight",
        "FiniteRepresentationSource" -> "Lambda1",
        "UnitaryDimensionMultiplier" -> 1,
        "MatrixConstructor" -> "DirectCInfinityMatrix"
      |>]}
    ],

    (* For m != 0, induce from V=[U']_k C_infinity. *)
    If[kind === "Single",
      zero = Join[common, weightBranch[kind, "Zero"], <|
        "Branch" -> "ZeroWeight",
        "FiniteRepresentationSource" -> "UnitaryFinitePart",
        "UnitaryDimensionMultiplier" -> 1,
        "MatrixConstructor" -> "DirectFinitePart"
      |>];
      nonzero = Join[common, weightBranch[kind, "Nonzero"], <|
        "Branch" -> "PairedWeights",
        "FiniteRepresentationSource" -> "Lambda1",
        "UnitaryDimensionMultiplier" -> 2,
        "MatrixConstructor" -> "InducedCInfinityMatrix"
      |>];
      {zero, nonzero},
      {Join[common, weightBranch[kind, "Nonzero"], <|
        "Branch" -> "PairedHalfIntegerWeights",
        "FiniteRepresentationSource" -> "Lambda1",
        "UnitaryDimensionMultiplier" -> 2,
        "MatrixConstructor" -> "InducedCInfinityMatrix"
      |>]}
    ]
  ]
];

CollinearMultiply[g_, h_] := {
  FullSimplify[g[[1]].h[[1]]],
  FullSimplify[g[[2]].h[[2]]],
  Mod[FullSimplify[g[[2]].h[[3]] + g[[3]]], 1, 0]
};

CollinearInverse[g_] := {
  FullSimplify[Inverse[g[[1]]]],
  FullSimplify[Inverse[g[[2]]]],
  Mod[FullSimplify[-Inverse[g[[2]]].g[[3]]], 1, 0]
};

sameOperationQ[g_, h_] := Module[{matrixError, translationError},
  matrixError = Max[Abs @ N @ Flatten[{g[[1]] - h[[1]], g[[2]] - h[[2]]}]];
  translationError = Max[Abs @ N @ Mod[g[[3]] - h[[3]], 1, -1/2]];
  TrueQ[matrixError < 10^-8 && translationError < 10^-8]
];

operationIndex[op_, elements_List] := Module[{position},
  position = SelectFirst[
    Range[Length[elements]],
    sameOperationQ[op, elements[[#]]] &,
    Missing["OperationNotFound", op]
  ];
  position
];

FiniteProjectiveDescriptor::notclosed =
  "The supplied finite elements are not closed; product (`1`,`2`) was not found.";

Options[FiniteProjectiveDescriptor] = Options[CollinearLittleStructure];

FiniteProjectiveDescriptor[elements_List, k_List, OptionsPattern[]] := Module[
  {keval, multiplication, factors, alpha, toIndex, missing},
  keval = evaluationK[k, OptionValue["GenericPointRules"]];
  multiplication = Table[
    operationIndex[CollinearMultiply[elements[[i]], elements[[j]]], elements],
    {i, Length[elements]}, {j, Length[elements]}
  ];
  missing = Position[multiplication, _Missing];
  If[missing =!= {},
    Message[FiniteProjectiveDescriptor::notclosed, Sequence @@ First[missing]];
    Return[$Failed]
  ];

  (* Same Bloch cocycle convention as findabsgroup in the old notebooks. *)
  factors = Table[
    Mod[
      -(Transpose[elements[[i, 2]]][[
          ;; Length[keval], ;; Length[keval]
        ]].keval - keval).elements[[j, 3, ;; Length[keval]]],
      1
    ],
    {i, Length[elements]}, {j, Length[elements]}
  ];
  alpha = Union[Flatten[factors]];
  toIndex = factors /. AssociationThread[alpha -> Range[0, Length[alpha] - 1]];
  {
    multiplication,
    toIndex,
    Length[alpha],
    Length[elements] Length[alpha]
  }
];

FiniteSmallRepresentations::missing =
  "The projective descriptor is absent from msetmap; descriptor orders are |G|=`1`, L=`2`, |G_ext|=`3`.";
FiniteSmallRepresentations::invalid =
  "The msetmap entry failed its stored consistency checks.";

FiniteSmallRepresentations[elements_List, k_List, msetmap_Association,
    opts : OptionsPattern[FiniteProjectiveDescriptor]] := Module[
  {descriptor, entry, rawMatrices, phases, matrices, characters},
  descriptor = FiniteProjectiveDescriptor[elements, k, opts];
  If[descriptor === $Failed, Return[$Failed]];
  If[MissingQ[msetmap[descriptor]],
    Message[
      FiniteSmallRepresentations::missing,
      Length[elements], descriptor[[3]], descriptor[[4]]
    ];
    Return[Missing["ProjectiveDescriptor", descriptor]]
  ];
  entry = msetmap[descriptor];
  If[Length[entry] < 5 || ! TrueQ[entry[[2]]] || ! TrueQ[entry[[3]]],
    Message[FiniteSmallRepresentations::invalid]; Return[$Failed]
  ];
  rawMatrices = entry[[5]];
  (* Generic rational values select the cached descriptor only.  Physical
     Bloch phases retain the caller's original symbolic q coordinates. *)
  phases = Exp[-2 Pi I k.#] & /@
    elements[[All, 3, ;; Length[k]]];
  matrices = Map[MapThread[#1 #2 &, {phases, #}] &, rawMatrices];
  characters = Map[Tr, matrices, {2}];
  MapIndexed[
    <|
      "Index" -> First[#2],
      "Dimension" -> Length[First[#1]],
      "Matrices" -> AssociationThread[elements -> #1],
      "Characters" -> AssociationThread[elements -> characters[[First[#2]]]],
      "Descriptor" -> descriptor
    |> &,
    matrices
  ]
];

multiplyRaw[g_, h_] := {
  FullSimplify[g[[1]].h[[1]]],
  FullSimplify[g[[2]].h[[2]]],
  FullSimplify[g[[2]].h[[3]] + g[[3]]]
};

inverseRaw[g_] := {
  FullSimplify[Inverse[g[[1]]]],
  FullSimplify[Inverse[g[[2]]]],
  FullSimplify[-Inverse[g[[2]]].g[[3]]]
};

actualProduct[factors_List] := Fold[multiplyRaw, First[factors], Rest[factors]];

characterLookup[characters_Association, op_] := Module[{keys, index},
  If[KeyExistsQ[characters, op], Return[characters[op]]];
  keys = Keys[characters];
  index = operationIndex[op, keys];
  If[MissingQ[index], index, Values[characters][[index]]]
];

actualProductCharacter[rep_Association, factors_List, k_] := Module[
  {raw, reduced, lattice, keval, character, evaluationCharacter},
  raw = actualProduct[factors];
  reduced = {raw[[1]], raw[[2]], Mod[raw[[3]], 1, 0]};
  character = characterLookup[rep["Characters"], reduced];
  If[MissingQ[character], Return[character]];
  lattice = raw[[3, ;; Length[k]]] - reduced[[3, ;; Length[k]]];
  keval = evaluationK[k, Automatic];
  (* The Wigner-class decision is discrete, so evaluate symbolic q values at
     the same generic rationals used to select the descriptor.  Stored matrices and
     all returned matrix expressions remain symbolic. *)
  evaluationCharacter = evaluationK[character, Automatic];
  FullSimplify[Exp[-2 Pi I keval.lattice] evaluationCharacter]
];

normalizedIndicator[value_] := Module[{numeric = Quiet @ N[value]},
  Which[
    NumericQ[numeric] && Abs[numeric - 1] < 10^-7, 1,
    NumericQ[numeric] && Abs[numeric] < 10^-7, 0,
    NumericQ[numeric] && Abs[numeric + 1] < 10^-7, -1,
    True, FullSimplify[value]
  ]
];

directIndicator[structure_, rep_, branch_, kind_] := Module[
  {lambda1, lambda3, lambda4, terms, zeroWeightQ},
  If[! TrueQ[structure["AntiunitaryQ"]], Return["x"]];
  lambda1 = structure["Lambda1"];
  lambda3 = structure["Lambda3"];
  lambda4 = structure["Lambda4"];
  zeroWeightQ = kind === "Single" && branch === "ZeroWeight";
  terms = Join[
    actualProductCharacter[rep, {#, #}, structure["k"]] & /@ lambda3,
    If[zeroWeightQ,
      actualProductCharacter[rep, {#, #}, structure["k"]] & /@ lambda4,
      {}
    ]
  ];
  normalizedIndicator[Total[terms]/Length[lambda1]]
];

semidirectZeroIndicator[structure_, rep_] := Module[{anti},
  If[! TrueQ[structure["AntiunitaryQ"]], Return["x"]];
  anti = Join[structure["Lambda3"], structure["Lambda4"]];
  normalizedIndicator[
    Total[actualProductCharacter[rep, {#, #}, structure["k"]] & /@ anti]/
      Length[structure["UnitaryFinitePart"]]
  ]
];

semidirectNonzeroIndicator[structure_, rep_] := Module[
  {lambda3, r, rinv, terms},
  If[! TrueQ[structure["AntiunitaryQ"]], Return["x"]];
  lambda3 = structure["Lambda3"];
  If[lambda3 === {}, Return[0]];
  r = First[structure["Lambda2"]];
  rinv = inverseRaw[r];
  terms = Table[
    actualProductCharacter[rep, {a, a}, structure["k"]] +
      actualProductCharacter[rep, {rinv, a, a, r}, structure["k"]],
    {a, lambda3}
  ];
  normalizedIndicator[Total[terms]/Length[structure["UnitaryFinitePart"]]]
];

recordFromFinite[family_, finiteRep_, indicator_] := Module[
  {unitaryDimension, corepDimension},
  unitaryDimension = family["UnitaryDimensionMultiplier"] finiteRep["Dimension"];
  corepDimension = CorepDimensionFromIndicator[unitaryDimension, indicator];
  Join[
    family,
    <|
      "FiniteRepIndex" -> finiteRep["Index"],
      "FiniteDimension" -> finiteRep["Dimension"],
      "UnitaryDimension" -> unitaryDimension,
      "CorepIndicator" -> indicator,
      "CorepDimension" -> corepDimension,
      "FiniteRepresentation" -> finiteRep
    |>
  ]
];

CollinearCorepRecords::finite =
  "A required finite projective-representation lookup failed for branch `1`.";

CollinearCorepRecords[structure_Association, kind_String,
    msetmap_Association] := Module[
  {families, records, source, finite, indicator},
  families = CollinearRepresentationFamilies[structure, kind];
  If[families === $Failed, Return[$Failed]];
  records = Reap[
    Do[
      source = family["FiniteRepresentationSource"];
      finite = FiniteSmallRepresentations[structure[source], structure["k"], msetmap];
      If[finite === $Failed || MissingQ[finite],
        Message[CollinearCorepRecords::finite, family["Branch"]]; Return[$Failed]
      ];
      Do[
        indicator = Which[
          family["Product"] === "Direct",
            directIndicator[structure, rep, family["Branch"], kind],
          family["Branch"] === "ZeroWeight",
            semidirectZeroIndicator[structure, rep],
          True,
            semidirectNonzeroIndicator[structure, rep]
        ];
        Sow[recordFromFinite[family, rep, indicator]],
        {rep, finite}
      ],
      {family, families}
    ]
  ];
  If[records === $Failed, Return[$Failed]];
  If[Length[records[[2]]] == 0, {}, First[records[[2]]]]
];

CInfinityDimensionSignature[records_List] :=
  Sort @ DeleteDuplicates @ Cases[Lookup[records, "CorepDimension"], _Integer];

CollinearCInfinityCorep[name_String, k_List, kind_String,
    db_Association, msetmap_Association] := Module[{structure, records},
  structure = CollinearLittleStructure[name, k, db];
  If[structure === $Failed, Return[$Failed]];
  records = CollinearCorepRecords[structure, kind, msetmap];
  If[records === $Failed, Return[$Failed]];
  <|
    "SLG" -> name,
    "k" -> k,
    "ValueKind" -> kind,
    "Structure" -> structure,
    "CorepFamilies" -> records,
    "DimensionSignature" -> CInfinityDimensionSignature[records]
  |>
];

finiteRepValue[rep_Association, u_] := rep[u];
finiteRepValue[rep_, u_] := rep[u];

DirectCInfinityMatrix[finiteRep_, u_, theta_, kind_, m_] :=
  CInfinityCharacter[kind, m, theta] finiteRepValue[finiteRep, u];

InducedCInfinityMatrix::coset =
  "coset must be \"V\" or \"rV\", not `1`.";

InducedCInfinityMatrix[finiteRep_, r_, u_, theta_, coset_String, kind_, m_] := Module[
  {plus, minus, rinv, a, b, zero},
  plus = CInfinityCharacter[kind, m, theta];
  minus = CInfinityCharacter[kind, -m - If[kind === "Double", 1, 0], theta];
  (* For Double, the partner of j=m+1/2 is -j=(-m-1)+1/2. *)
  rinv = CollinearInverse[r];
  Switch[coset,
    "V",
      a = finiteRepValue[finiteRep, u];
      b = finiteRepValue[finiteRep, CollinearMultiply[rinv, CollinearMultiply[u, r]]];
      zero = ConstantArray[0, Dimensions[a]];
      ArrayFlatten[{{plus a, zero}, {zero, minus b}}],
    "rV",
      a = finiteRepValue[finiteRep, CollinearMultiply[u, r]];
      b = finiteRepValue[finiteRep, CollinearMultiply[rinv, u]];
      zero = ConstantArray[0, Dimensions[a]];
      ArrayFlatten[{{zero, minus a}, {plus b, zero}}],
    _,
      Message[InducedCInfinityMatrix::coset, coset]; $Failed
  ]
];

CorepDimensionFromIndicator[d_Integer?Positive, tau_] := Which[
  tau === "x" || TrueQ[tau == 1], d,
  TrueQ[tau == 0] || TrueQ[tau == -1], 2 d,
  True, Missing["UnknownIndicator", tau]
];

matrixDimension[m_?MatrixQ] := Length[m];
matrixDimension[_] := Missing["NotAMatrix"];

LegacyCorepDimensions::bad =
  "The legacy result does not have the expected lsgcorep Association structure.";

LegacyCorepDimensions[result_Association] := Module[
  {coreps, dims},
  If[MissingQ[result["corep"]],
    Message[LegacyCorepDimensions::bad]; Return[$Failed]
  ];
  coreps = Values[result["corep"]];
  dims = Cases[
    coreps,
    rep_List :> Module[{unitary},
      unitary = First[rep];
      If[AssociationQ[unitary] && Length[unitary] > 0,
        matrixDimension[First[Values[unitary]]],
        Missing["NoUnitaryMatrices"]
      ]
    ]
  ];
  Sort @ DeleteDuplicates @ Cases[dims, _Integer]
];

CompareCollinearDimensions[legacy_Association, newDims_List] := Module[
  {oldDims, normalizedNew},
  oldDims = LegacyCorepDimensions[legacy];
  If[oldDims === $Failed, Return[$Failed]];
  normalizedNew = Sort @ DeleteDuplicates @ Cases[newDims, _Integer];
  <|
    "LegacyDimensions" -> oldDims,
    "CInfinityDimensions" -> normalizedNew,
    "MatchQ" -> (oldDims === normalizedNew),
    "OnlyLegacy" -> Complement[oldDims, normalizedNew],
    "OnlyCInfinity" -> Complement[normalizedNew, oldDims]
  |>
];

End[];
EndPackage[];
