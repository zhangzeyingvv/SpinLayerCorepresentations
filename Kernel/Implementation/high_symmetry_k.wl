(* ::Package:: *)

(*
  High-symmetry reciprocal-space strata in two and three dimensions.

  This is a dimension-independent rewrite of the Smith-decomposition method
  in Code/findhsp.nb.  It constructs the signed reciprocal action group,
  enumerates its subgroups in memory, and solves

      (A - I) k in Z^d

  for every subgroup.  Connected affine subtori are deduplicated by a
  Hermite-normal-form key, so the handwritten two-dimensional replacement
  table from the notebook is not needed.
*)

BeginPackage["SpinHighSymmetryK`"];

HighSymmetryKStrataFromActions::usage =
  "HighSymmetryKStrataFromActions[actions] finds all point/line/plane/volume representatives fixed modulo reciprocal lattice vectors by subgroups of a finite 2D or 3D integer action group.";

FindSpinSpaceGroupHighSymmetryK::usage =
  "FindSpinSpaceGroupHighSymmetryK[slg] constructs the signed reciprocal action from an H/Q spin-space-group association and returns its high-symmetry k strata. Use the Dimension and MagneticType options for custom data.";

ClearHighSymmetryKCache::usage =
  "ClearHighSymmetryKCache[] clears memoized finite action groups and subgroup lists.";

Begin["`Private`"];

$actionGroupCache = <||>;
$subgroupCache = <||>;
$strataCache = <||>;

HighSymmetryKStrataFromActions::dimension =
  "The action matrices must all be square integer matrices of dimension 2 or 3.";
HighSymmetryKStrataFromActions::grouporder =
  "The generated action group exceeded MaximumGroupOrder=`1`.";
HighSymmetryKStrataFromActions::subgroups =
  "Subgroup enumeration exceeded MaximumSubgroups=`1`.";
HighSymmetryKStrataFromActions::parameters =
  "ParameterSymbols must be Automatic or a list containing at least `1` symbols.";
FindSpinSpaceGroupHighSymmetryK::slg =
  "The input must contain nonempty H and Q operation lists.";
FindSpinSpaceGroupHighSymmetryK::parity =
  "A spin matrix determinant did not simplify numerically to +1 or -1.";

normalizeScalar[value_] := RootReduce @ Together @ Replace[
  Chop[value], real_Real :> Rationalize[real, 0]
];

normalizeActionMatrix[matrix_] := Map[normalizeScalar, matrix, {2}];

matrixKey[matrix_] := ToString[InputForm[matrix]];

validIntegerActionMatrixQ[matrix_, dimension_] :=
  Dimensions[matrix] === {dimension, dimension} &&
    MatrixQ[matrix, IntegerQ];

closeActionGroup[generators_List, dimension_Integer,
    maximumOrder_Integer] := Module[
  {cacheKey, known, current, products, new, identity, result},
  identity = IdentityMatrix[dimension];
  cacheKey = ToString[InputForm[Sort[matrixKey /@ generators]]];
  If[KeyExistsQ[$actionGroupCache, cacheKey],
    Return[$actionGroupCache[cacheKey]]
  ];
  known = <||>;
  Scan[(known[matrixKey[#]] = #) &,
    normalizeActionMatrix /@ Prepend[generators, identity]
  ];
  While[True,
    current = Values[known];
    products = DeleteDuplicatesBy[
      Flatten[
        Table[
          normalizeActionMatrix[left.right],
          {left, current}, {right, current}
        ],
        1
      ],
      matrixKey
    ];
    new = Select[products, ! KeyExistsQ[known, matrixKey[#]] &];
    If[new === {}, Break[]];
    Scan[(known[matrixKey[#]] = #) &, new];
    If[Length[known] > maximumOrder,
      Message[HighSymmetryKStrataFromActions::grouporder, maximumOrder];
      Return[$Failed]
    ];
  ];
  result = Values[known];
  result = Prepend[
    Select[result, # =!= identity &],
    identity
  ];
  $actionGroupCache[cacheKey] = result;
  result
];

multiplicationTable[group_List] := Module[{positions},
  positions = AssociationThread[matrixKey /@ group -> Range[Length[group]]];
  Table[
    Lookup[
      positions,
      matrixKey @ normalizeActionMatrix[group[[i]].group[[j]]],
      Missing["ProductNotFound", {i, j}]
    ],
    {i, Length[group]}, {j, Length[group]}
  ]
];

subgroupKey[indices_List] := StringRiffle[ToString /@ indices, ","];

allSubgroupIndices[multiplication_List, maximumSubgroups_Integer] := Module[
  {cacheKey, order, closeIndices, seen, queue, subgroups, current,
   candidate, generated, key},
  cacheKey = ToString[InputForm[multiplication]];
  If[KeyExistsQ[$subgroupCache, cacheKey],
    Return[$subgroupCache[cacheKey]]
  ];
  order = Length[multiplication];
  closeIndices[seed_List] := FixedPoint[
    Function[indices,
      Sort @ DeleteDuplicates @ Join[
        indices,
        Flatten[multiplication[[indices, indices]]]
      ]
    ],
    Sort @ DeleteDuplicates @ Prepend[seed, 1]
  ];
  seen = <|subgroupKey[{1}] -> True|>;
  queue = {{1}};
  subgroups = {{1}};
  While[queue =!= {},
    current = First[queue];
    queue = Rest[queue];
    Do[
      generated = closeIndices[Append[current, candidate]];
      key = subgroupKey[generated];
      If[! KeyExistsQ[seen, key],
        seen[key] = True;
        AppendTo[subgroups, generated];
        AppendTo[queue, generated];
        If[Length[subgroups] > maximumSubgroups,
          Message[
            HighSymmetryKStrataFromActions::subgroups,
            maximumSubgroups
          ];
          Return[$Failed]
        ]
      ],
      {candidate, Complement[Range[order], current]}
    ]
  ];
  subgroups = SortBy[subgroups, {Length, Identity}];
  $subgroupCache[cacheKey] = subgroups;
  subgroups
];

defaultParameterSymbols[dimension_Integer] := Table[
  Symbol["Global`q" <> ToString[index]],
  {index, dimension}
];

componentCanonicalData[v_, rank_Integer, fixed_List] := Module[
  {annihilator, transform, hermite, phase},
  If[rank === 0,
    Return[<|
      "ConstraintMatrix" -> {},
      "ConstraintPhase" -> {},
      "CanonicalKey" -> "{{},{}}"
    |>]
  ];
  annihilator = Take[Inverse[v], rank];
  {transform, hermite} = HermiteDecomposition[annihilator];
  phase = Mod[transform.fixed, 1];
  <|
    "ConstraintMatrix" -> hermite,
    "ConstraintPhase" -> phase,
    "CanonicalKey" -> ToString[InputForm[{hermite, phase}]]
  |>
];

invariantComponents[matrices_List, parameterSymbols_List] := Module[
  {dimension, stacked, left, smith, right, diagonal, rank,
   fixedChoices, freeSymbols, records, coordinates, representative,
   canonical},
  dimension = Length[First[matrices]];
  stacked = Join @@ ((# - IdentityMatrix[dimension]) & /@ matrices);
  {left, smith, right} = SmithDecomposition[stacked];
  diagonal = Abs @ Take[Diagonal[smith], dimension];
  rank = Count[diagonal, Except[0]];
  fixedChoices = If[
    rank === 0,
    {{}},
    Tuples[(Range[0, # - 1]/#) & /@ Take[diagonal, rank]]
  ];
  freeSymbols = Take[parameterSymbols, dimension - rank];
  records = Table[
    coordinates = Join[fixed, freeSymbols];
    representative = FullSimplify[right.coordinates];
    If[rank === dimension,
      representative = Mod[representative, 1]
    ];
    canonical = componentCanonicalData[right, rank, fixed];
    Join[
      <|
        "Dimension" -> dimension - rank,
        "Representative" -> representative
      |>,
      canonical
    ],
    {fixed, fixedChoices}
  ];
  records
];

stratumKeys[2] := {{0, "p"}, {1, "l"}, {2, "plane"}};
stratumKeys[3] := {
  {0, "p"}, {1, "l"}, {2, "plane"}, {3, "volume"}
};

Options[HighSymmetryKStrataFromActions] = {
  "ParameterSymbols" -> Automatic,
  "IncludeGeneric" -> True,
  "Detailed" -> False,
  "MaximumGroupOrder" -> 192,
  "MaximumSubgroups" -> 20000
};

HighSymmetryKStrataFromActions[actions_List, OptionsPattern[]] := Module[
  {dimension, normalized, parameters, group, multiplication, subgroups,
   components, records, key, current, includeGeneric, strata, pairs,
   cacheKey, result},
  If[actions === {} || ! MatrixQ[First[actions]],
    Message[HighSymmetryKStrataFromActions::dimension]; Return[$Failed]
  ];
  dimension = Length[First[actions]];
  normalized = normalizeActionMatrix /@ actions;
  If[
    ! MemberQ[{2, 3}, dimension] ||
      ! AllTrue[normalized, validIntegerActionMatrixQ[#, dimension] &],
    Message[HighSymmetryKStrataFromActions::dimension]; Return[$Failed]
  ];
  parameters = Replace[
    OptionValue["ParameterSymbols"],
    Automatic :> defaultParameterSymbols[dimension]
  ];
  If[! ListQ[parameters] || Length[parameters] < dimension ||
      ! AllTrue[Take[parameters, dimension], MatchQ[#, _Symbol] &],
    Message[HighSymmetryKStrataFromActions::parameters, dimension];
    Return[$Failed]
  ];
  parameters = Take[parameters, dimension];
  group = closeActionGroup[
    normalized, dimension, OptionValue["MaximumGroupOrder"]
  ];
  If[group === $Failed, Return[$Failed]];
  includeGeneric = TrueQ[OptionValue["IncludeGeneric"]];
  cacheKey = ToString @ InputForm[{
    matrixKey /@ group,
    parameters,
    includeGeneric,
    TrueQ[OptionValue["Detailed"]]
  }];
  If[KeyExistsQ[$strataCache, cacheKey],
    Return[$strataCache[cacheKey]]
  ];
  multiplication = multiplicationTable[group];
  If[! FreeQ[multiplication, _Missing], Return[$Failed]];
  subgroups = allSubgroupIndices[
    multiplication, OptionValue["MaximumSubgroups"]
  ];
  If[subgroups === $Failed, Return[$Failed]];
  components = <||>;
  Do[
    records = invariantComponents[group[[subgroup]], parameters];
    Do[
      key = record["CanonicalKey"];
      current = Lookup[components, key, Missing["NewComponent"]];
      If[
        MissingQ[current] ||
          Length[subgroup] > current["StabilizerOrder"],
        components[key] = Join[
          record,
          <|"StabilizerOrder" -> Length[subgroup]|>
        ]
      ],
      {record, records}
    ],
    {subgroup, subgroups}
  ];
  pairs = stratumKeys[dimension];
  strata = Association @ Map[
    Function[pair,
      Module[{selected},
        selected = SortBy[
          Select[
            Values[components],
            #Dimension === pair[[1]] &&
              (includeGeneric || pair[[1]] < dimension) &
          ],
          #Representative &
        ];
        pair[[2]] -> If[
          selected === {},
          {},
          Lookup[selected, "Representative"]
        ]
      ]
    ],
    pairs
  ];
  result = If[
    TrueQ[OptionValue["Detailed"]],
    <|
      "Dimension" -> dimension,
      "ActionGroup" -> group,
      "ActionGroupOrder" -> Length[group],
      "SubgroupCount" -> Length[subgroups],
      "Strata" -> strata,
      "Components" -> SortBy[Values[components], #CanonicalKey &]
    |>,
    strata
  ];
  $strataCache[cacheKey] = result;
  result
];

spinParity[spin_] := Module[{value},
  value = Quiet @ FullSimplify[Det[spin]];
  Which[
    TrueQ[value === 1] || TrueQ[value == 1], 1,
    TrueQ[value === -1] || TrueQ[value == -1], -1,
    NumericQ[Quiet @ N[value]] && Abs[N[value] - 1] < 10^-8, 1,
    NumericQ[Quiet @ N[value]] && Abs[N[value] + 1] < 10^-8, -1,
    True, Message[FindSpinSpaceGroupHighSymmetryK::parity]; $Failed
  ]
];

reciprocalBlock[rotation_, dimension_Integer] :=
  normalizeActionMatrix[
    Transpose[Inverse[rotation]][[
      ;; dimension, ;; dimension
    ]]
  ];

automaticSpinOnlySigns[magneticType_] := If[
  MemberQ[{"Collinear", "Coplanar"}, magneticType],
  {1, -1},
  {1}
];

Options[FindSpinSpaceGroupHighSymmetryK] = Join[
  {
    "Dimension" -> Automatic,
    "MagneticType" -> Automatic,
    "SpinOnlySigns" -> Automatic
  },
  Options[HighSymmetryKStrataFromActions]
];

FindSpinSpaceGroupHighSymmetryK[slg_Association,
    OptionsPattern[]] := Module[
  {dimension, magneticType, signs, hActions, qActions, parity, actions},
  If[
    ! AllTrue[{"H", "Q"}, KeyExistsQ[slg, #] &] ||
      slg["H"] === {} || slg["Q"] === {},
    Message[FindSpinSpaceGroupHighSymmetryK::slg]; Return[$Failed]
  ];
  dimension = Replace[
    OptionValue["Dimension"],
    Automatic :> Length[slg["H"][[1, 1]]]
  ];
  If[! MemberQ[{2, 3}, dimension],
    Message[HighSymmetryKStrataFromActions::dimension]; Return[$Failed]
  ];
  magneticType = OptionValue["MagneticType"];
  signs = Replace[
    OptionValue["SpinOnlySigns"],
    Automatic :> automaticSpinOnlySigns[magneticType]
  ];
  If[! ListQ[signs] || ! AllTrue[signs, MemberQ[{-1, 1}, #] &],
    Message[FindSpinSpaceGroupHighSymmetryK::parity]; Return[$Failed]
  ];
  hActions = reciprocalBlock[#[[1]], dimension] & /@ slg["H"];
  qActions = Reap[
    Do[
      parity = spinParity[q[[1]]];
      If[parity === $Failed, Return[$Failed]];
      Scan[
        Function[sign,
          Sow @ normalizeActionMatrix[
            sign parity reciprocalBlock[q[[2]], dimension]
          ]
        ],
        signs
      ],
      {q, slg["Q"]}
    ]
  ];
  qActions = If[qActions[[2]] === {}, {}, First[qActions[[2]]]];
  actions = DeleteDuplicatesBy[
    Flatten[
      Table[
        normalizeActionMatrix[h.q],
        {h, hActions}, {q, qActions}
      ],
      1
    ],
    matrixKey
  ];
  HighSymmetryKStrataFromActions[
    actions,
    "ParameterSymbols" -> OptionValue["ParameterSymbols"],
    "IncludeGeneric" -> OptionValue["IncludeGeneric"],
    "Detailed" -> OptionValue["Detailed"],
    "MaximumGroupOrder" -> OptionValue["MaximumGroupOrder"],
    "MaximumSubgroups" -> OptionValue["MaximumSubgroups"]
  ]
];

ClearHighSymmetryKCache[] := (
  $actionGroupCache = <||>;
  $subgroupCache = <||>;
  $strataCache = <||>;
  Null
);

End[];
EndPackage[];
