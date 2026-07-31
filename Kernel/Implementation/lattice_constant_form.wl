(* ::Package:: *)

(*
  Construct the two-dimensional lattice metric from fractional-coordinate
  spatial rotations.  If A has the primitive Cartesian lattice vectors as
  columns, G = Transpose[A].A and a fractional rotation R is compatible with
  the lattice exactly when

      Transpose[R].G.R == G.

  Spin rotations, time reversal, and translations do not enter this
  condition.  The implementation therefore only needs the spatial point
  part of each spin-layer-group operation.
*)

BeginPackage["SpinLayerLatticeMetric`"];

LatticeConstantFormFromRotations::usage =
  "LatticeConstantFormFromRotations[rotations,parameters] solves R^T G R=G for two-dimensional fractional-coordinate rotation matrices and returns the compatible Bravais-lattice form.";

LatticeConstantFormGrid::usage =
  "LatticeConstantFormGrid[data] displays the Association returned by LatticeConstantFormFromRotations.";

ClearLatticeConstantFormCache::usage =
  "ClearLatticeConstantFormCache[] clears the rotation-set metric cache.";

Begin["`Private`"];

LatticeConstantFormFromRotations::rotations =
  "Expected a nonempty list of 2 x 2 fractional-coordinate rotation matrices.";
LatticeConstantFormFromRotations::parameters =
  "The lattice parameters must be three distinct symbols {a,b,gamma}.";
LatticeConstantFormFromRotations::incompatible =
  "The supplied rotations admit no positive-definite two-dimensional lattice metric.";

$latticeFormCache = <||>;

normalizeScalar[value_] := RootReduce @ Together @ Replace[
  Chop[value], real_Real :> Rationalize[real, 0]
];

normalizeRotation[matrix_] := Map[normalizeScalar, matrix, {2}];

(* Accept exact symbolic algebraic entries as well as the integer matrices
   used by the packaged layer-group database. *)
exactMatrixQ[matrix_] := Dimensions[matrix] === {2, 2} &&
  MatrixQ[matrix, Function[x, FreeQ[x, _Real] && NumberQ[N[x]]]];

matrixKey[matrix_] := ToString[InputForm[matrix]];

impliedQ[conditions_, variables_List, relation_] := TrueQ @ FullSimplify[
  Implies[conditions, relation], Element[variables, Reals]
];

classify2DLattice[conditions_, {a_, b_, gamma_}] := Module[
  {equalLengths, rightAngle, sixtyDegrees, oneTwentyDegrees},
  equalLengths = impliedQ[conditions, {a, b, gamma}, a == b];
  rightAngle = impliedQ[conditions, {a, b, gamma}, gamma == Pi/2];
  sixtyDegrees = impliedQ[conditions, {a, b, gamma}, gamma == Pi/3];
  oneTwentyDegrees = impliedQ[
    conditions, {a, b, gamma}, gamma == 2 Pi/3
  ];
  Which[
    equalLengths && rightAngle,
      <|
        "LatticeSystem" -> "Square",
        "Relations" -> {b == a, gamma == Pi/2},
        "CanonicalRules" -> {b -> a, gamma -> Pi/2},
        "IndependentParameters" -> {a}
      |>,
    equalLengths && (sixtyDegrees || oneTwentyDegrees),
      With[{angle = If[sixtyDegrees, Pi/3, 2 Pi/3]},
        <|
          "LatticeSystem" -> "Hexagonal",
          "Relations" -> {b == a, gamma == angle},
          "CanonicalRules" -> {b -> a, gamma -> angle},
          "IndependentParameters" -> {a}
        |>
      ],
    rightAngle,
      <|
        "LatticeSystem" -> "Rectangular",
        "Relations" -> {gamma == Pi/2},
        "CanonicalRules" -> {gamma -> Pi/2},
        "IndependentParameters" -> {a, b}
      |>,
    equalLengths,
      <|
        "LatticeSystem" ->
          "Centered rectangular (rhombic primitive basis)",
        "Relations" -> {b == a},
        "CanonicalRules" -> {b -> a},
        "IndependentParameters" -> {a, gamma}
      |>,
    True,
      <|
        "LatticeSystem" -> "Oblique",
        "Relations" -> {},
        "CanonicalRules" -> {},
        "IndependentParameters" -> {a, b, gamma}
      |>
  ]
];

LatticeConstantFormFromRotations[rotations_List, parameters_List] := Module[
  {normalized, unique, a, b, gamma, variables, generalMetric,
   vectorMatrix, domain, residuals, equations, conditions,
   classification, rules, metric, latticeMatrix, basisVectors,
   invariantQ, cacheKey, result},
  If[
    Length[parameters] =!= 3 || ! DuplicateFreeQ[Unevaluated[parameters]] ||
      ! AllTrue[Unevaluated[parameters], MatchQ[Unevaluated[#], _Symbol] &],
    Message[LatticeConstantFormFromRotations::parameters]; Return[$Failed]
  ];
  If[rotations === {} || ! AllTrue[rotations, MatrixQ],
    Message[LatticeConstantFormFromRotations::rotations]; Return[$Failed]
  ];
  normalized = normalizeRotation /@ rotations;
  If[
    ! AllTrue[normalized, exactMatrixQ] ||
      ! AllTrue[normalized,
        TrueQ[PossibleZeroQ[Abs[Det[#]] - 1]] &],
    Message[LatticeConstantFormFromRotations::rotations]; Return[$Failed]
  ];
  unique = DeleteDuplicatesBy[
    Prepend[normalized, IdentityMatrix[2]], matrixKey
  ];
  cacheKey = ToString[InputForm[{unique, parameters}]];
  If[KeyExistsQ[$latticeFormCache, cacheKey],
    Return[$latticeFormCache[cacheKey]]
  ];
  {a, b, gamma} = Unevaluated[parameters];
  variables = {a, b, gamma};
  generalMetric = {
    {a^2, a b Cos[gamma]},
    {a b Cos[gamma], b^2}
  };
  vectorMatrix = {
    {a, b Cos[gamma]},
    {0, b Sin[gamma]}
  };
  domain = a > 0 && b > 0 && 0 < gamma < Pi;
  residuals = FullSimplify[
    Transpose[#].generalMetric.# - generalMetric
  ] & /@ unique;
  equations = DeleteCases[
    DeleteDuplicates @ Flatten[
      Thread[Flatten[#] == 0] & /@ residuals
    ],
    True
  ];
  conditions = FullSimplify @ Reduce[
    And @@ Join[{domain}, equations], variables, Reals
  ];
  If[conditions === False,
    Message[LatticeConstantFormFromRotations::incompatible]; Return[$Failed]
  ];
  classification = classify2DLattice[conditions, variables];
  rules = classification["CanonicalRules"];
  metric = FullSimplify[generalMetric /. rules];
  latticeMatrix = FullSimplify[vectorMatrix /. rules];
  basisVectors = Transpose[latticeMatrix];
  invariantQ = AllTrue[
    unique,
    TrueQ @ FullSimplify[
      Transpose[#].generalMetric.# == generalMetric,
      conditions
    ] &
  ];
  result = Join[
    <|
      "Dimension" -> 2,
      "RotationGroupOrder" -> Length[unique],
      "RotationMatrices" -> unique,
      "GeneralMetricTensor" -> generalMetric,
      "MetricInvarianceEquations" -> equations,
      "LatticeConstantConditions" -> conditions
    |>,
    KeyTake[classification, {
      "LatticeSystem", "Relations", "IndependentParameters"
    }],
    <|
      "MetricTensor" -> metric,
      "LatticeMatrix" -> latticeMatrix,
      "CartesianBasisVectors" -> basisVectors,
      "InvariantQ" -> invariantQ
    |>
  ];
  $latticeFormCache[cacheKey] = result;
  result
];

ClearLatticeConstantFormCache[] := ($latticeFormCache = <||>; Null);

LatticeConstantFormGrid[data_Association] := Module[
  {title, relations},
  title = Lookup[data, "SLG", "Spatial rotation input"];
  relations = Lookup[data, "Relations", {}];
  Grid[
    {
      {Style[title, Bold, 15], SpanFromLeft},
      {Style["Bravais lattice", Bold], data["LatticeSystem"]},
      {Style["spatial point-group order", Bold],
        data["RotationGroupOrder"]},
      {Style["lattice-constant relations", Bold],
        If[relations === {}, "none", TraditionalForm[relations]]},
      {Style["independent parameters", Bold],
        TraditionalForm[data["IndependentParameters"]]},
      {Style["Cartesian basis (columns)", Bold],
        MatrixForm[data["LatticeMatrix"]]}
    },
    Frame -> All,
    Alignment -> {{Left, Center}, Center},
    Background -> {None, {1 -> Lighter[Blue, .92]}},
    Spacings -> {1.2, 1.0}
  ]
];

End[];
EndPackage[];
