(* ::Package:: *)

BeginPackage["SpinLayerCorepresentations`"];

LoadSpinLayerData::usage =
  "LoadSpinLayerData[type] loads the cached data for Collinear, Coplanar, Noncoplanar, Noncollinear, or All. No GAP process is started.";

SpinLayerDatabaseSummary::usage =
  "SpinLayerDatabaseSummary[] reports the available group counts, cache sizes, and current lazy-loading state.";

SpinLayerGroupType::usage =
  "SpinLayerGroupType[name] returns Collinear, Coplanar, or Noncoplanar.";

SpinLayerGroupNames::usage =
  "SpinLayerGroupNames[type] lists the stored SLG names of the requested type in natural numerical order. type may also be Noncollinear or All.";

SpinLayerGroupNamesGrid::usage =
  "SpinLayerGroupNamesGrid[type] displays a paged Grid of naturally ordered SLG names and their magnetic types.";

SpinLayerHighSymmetryK::usage =
  "SpinLayerHighSymmetryK[name] returns the stored high-symmetry k strata for a spin layer group.";

SpinLayerFindHighSymmetryK::usage =
  "SpinLayerFindHighSymmetryK[name] recomputes the 2D high-symmetry k points, lines, and generic plane directly from the group's reciprocal actions. SpinLayerFindHighSymmetryK[slg] accepts custom H/Q data; set Dimension->3 to obtain points, lines, planes, and the generic volume in 3D.";

SpinLayerSymmetryOperations::usage =
  "SpinLayerSymmetryOperations[name] returns structured non-trivial-spin-group representatives and representatives expanded by the full spin-only factor: C_infinity+(C2x T)C_infinity for collinear groups and {E,C2z T} for coplanar groups.";

SpinLayerSymmetryOperationGrid::usage =
  "SpinLayerSymmetryOperationGrid[name] displays the spin-only group above a table of non-trivial-spin-group elements. Element writes each operation as {S T|R|t}; the following columns retain the explicit spin matrix S, fractional-coordinate space matrix R, and translation t.";

SpinLayerLatticeConstantForm::usage =
  "SpinLayerLatticeConstantForm[name] constructs the compatible two-dimensional lattice-constant form from the spin layer group's fractional-coordinate spatial rotations by solving Transpose[R].G.R==G. It returns the Bravais type, relations among {a,b,gamma}, metric tensor, and Cartesian primitive basis. A list of 2 x 2 rotation matrices may be supplied directly.";

SpinLayerLatticeConstantGrid::usage =
  "SpinLayerLatticeConstantGrid[name] displays the result of SpinLayerLatticeConstantForm[name] as a compact Grid.";

ComputeSpinLayerCorepresentations::usage =
  "ComputeSpinLayerCorepresentations[name,k,kind] automatically dispatches to the continuous C_infinity collinear backend or the finite coplanar/noncoplanar backend. The default projection method is Cache; set \"ProjectionMethod\"->\"GAP\" only for an explicit forced GAP calculation.";

ComputeSpinLayerCorepresentationsWithGAP::usage =
  "ComputeSpinLayerCorepresentationsWithGAP[name,k,kind] forcibly regenerates every required finite projective representation with GAP, passes those matrices through the same corepresentation pipeline, and optionally verifies them against the packaged cache without overwriting it. \"GAPImplementation\" may be Optimized (default) or Legacy.";

SpinLayerGAPInformation::usage =
  "SpinLayerGAPInformation[] reports the GAP executable, version, SONATA/RepnDecomp availability, selected GAP implementation, and both packaged helper paths.";

SpinLayerCorepresentationTableData::usage =
  "SpinLayerCorepresentationTableData[result] returns the final corepresentation rows and symmetry-operation columns. Double-valued results explicitly include barred partners by default. It also accepts name,k,kind directly.";

SpinLayerCorepresentationGrid::usage =
  "SpinLayerCorepresentationGrid[result] displays the final matrix table. Double-valued tables explicitly display g and barred g columns by default. It also accepts name,k,kind directly and automatically selects the collinear or noncollinear table implementation.";

SpinLayerCorepresentationOperationGrid::usage =
  "SpinLayerCorepresentationOperationGrid[result] displays the final matrix table with operation names {S T|R|t}. S is identified in Cartesian spin coordinates, R and t in fractional coordinates, and T is written only for antiunitary operations. The existing SpinLayerCorepresentationGrid is unchanged.";

SpinLayerBuildCorepresentation::usage =
  "SpinLayerBuildCorepresentation[name,k,kind,familyNo,m] builds one complete continuous collinear corepresentation model for algebra checks.";

SpinLayerVerifyCorepresentationAlgebra::usage =
  "SpinLayerVerifyCorepresentationAlgebra[object] checks OO/OA/AO/AA multiplication. For collinear groups pass a model from SpinLayerBuildCorepresentation; for coplanar/noncoplanar groups pass the computed result.";

SpinLayerClearCache::usage =
  "SpinLayerClearCache[] clears all in-memory calculation, symmetry-operation, table-data, and lazy projection-bucket caches without deleting packaged data.";

SpinLayerCacheInformation::usage =
  "SpinLayerCacheInformation[] reports prepared, result, symmetry-operation, and table-data cache entry counts.";

SpinLayerPackageInformation::usage =
  "SpinLayerPackageInformation[] returns the package version, paths, backend contexts, and GAP execution policy.";

Begin["`Private`"];

$packageVersion = "0.3.0";
$kernelDirectory = DirectoryName[$InputFileName];
$pacletDirectory = DirectoryName[$kernelDirectory];
$implementationDirectory = FileNameJoin[{$kernelDirectory, "Implementation"}];
$resourceDirectory = FileNameJoin[{$pacletDirectory, "Resources"}];
$dataDirectory = FileNameJoin[{$resourceDirectory, "Data"}];

Scan[
  Get,
  FileNameJoin[{$implementationDirectory, #}] & /@ {
    "collinear_cinfty.wl",
    "collinear_cinfty_optimized.wl",
    "collinear_cinfty_corep_matrices.wl",
    "high_symmetry_k.wl",
    "lattice_constant_form.wl",
    "gap_projection_backend.wl",
    "noncollinear_corep.wl",
    "operation_notation_grid.wl"
  }
];

$groupTypeIndex = Missing["NotLoaded"];
$groupNamesCache = <||>;
$highSymmetryDatabase = Missing["NotLoaded"];
$symmetryOperationDatabases = <||>;
$symmetryOperationCache = <||>;
$latticeConstantCache = <||>;
$collinearDatabase = <||>;
$collinearProjectionMap = <||>;
$collinearStructureCache = <||>;
$collinearLoaded = False;
$noncollinearLoaded = False;
$preparedCache = <||>;
$resultCache = <||>;

dataPath[parts__String] :=
  FileNameJoin[Join[{$dataDirectory}, {parts}]];

resourcePath[parts__String] :=
  FileNameJoin[Join[{$resourceDirectory}, {parts}]];

loadAssociation[path_String] := Module[{value = Import[path]},
  If[AssociationQ[value], value, Association[value]]
];

loadGroupTypeIndex[] := Module[{path},
  If[AssociationQ[$groupTypeIndex], Return[True]];
  path = resourcePath["Data", "group_type_index.mx"];
  If[! FileExistsQ[path], Return[False]];
  $groupTypeIndex = loadAssociation[path];
  AssociationQ[$groupTypeIndex]
];

loadHighSymmetryDatabase[] := Module[{path},
  If[AssociationQ[$highSymmetryDatabase], Return[True]];
  path = dataPath["ssgdb", "refinehsp.mx"];
  If[! FileExistsQ[path], Return[False]];
  $highSymmetryDatabase = loadAssociation[path];
  AssociationQ[$highSymmetryDatabase]
];

loadCollinearData[] := Module[{paths},
  If[TrueQ[$collinearLoaded], Return[True]];
  paths = <|
    "Database" -> dataPath["ssgdb", "colinearslg.mx"],
    "ProjectionMap" -> dataPath["proj", "msetmap-cinfty-slim.mx"],
    "StructureCache" -> dataPath["cache", "collinear_k_structures.mx"]
  |>;
  If[! AllTrue[Values[paths], FileExistsQ], Return[False]];
  $collinearDatabase = loadAssociation[paths["Database"]];
  $collinearProjectionMap = loadAssociation[paths["ProjectionMap"]];
  $collinearStructureCache = loadAssociation[paths["StructureCache"]];
  $collinearLoaded = And[
    AssociationQ[$collinearDatabase],
    AssociationQ[$collinearProjectionMap],
    AssociationQ[$collinearStructureCache]
  ];
  $collinearLoaded
];

loadNoncollinearData[] := Module[{summary},
  If[TrueQ[$noncollinearLoaded], Return[True]];
  summary = NoncollinearCorep`LoadNoncollinearCorepBackend[
    $dataDirectory, False
  ];
  $noncollinearLoaded = AssociationQ[summary];
  $noncollinearLoaded
];

LoadSpinLayerData::type =
  "Data type `1` must be Collinear, Coplanar, Noncoplanar, Noncollinear, or All.";
LoadSpinLayerData::failed =
  "The packaged data for `1` could not be loaded.";

LoadSpinLayerData[type_: All] := Module[{targets, status},
  targets = Switch[type,
    All | "All", {"Collinear", "Noncollinear"},
    "Collinear", {"Collinear"},
    "Coplanar" | "Noncoplanar" | "Noncollinear", {"Noncollinear"},
    _, Message[LoadSpinLayerData::type, type]; Return[$Failed]
  ];
  status = Association @ Table[
    target -> If[target === "Collinear",
      loadCollinearData[], loadNoncollinearData[]
    ],
    {target, targets}
  ];
  If[! And @@ Values[status],
    Message[LoadSpinLayerData::failed, type]; Return[$Failed]
  ];
  status
];

SpinLayerGroupType::unknown =
  "Spin layer group `1` is not present in the packaged databases.";

SpinLayerGroupType[name_String] := Module[{type},
  If[! loadGroupTypeIndex[], Return[$Failed]];
  type = Lookup[$groupTypeIndex, name, Missing["UnknownSLG", name]];
  If[MissingQ[type], Message[SpinLayerGroupType::unknown, name]];
  type
];

SpinLayerGroupNames[type_String: "All"] := Module[{types, names},
  If[! loadGroupTypeIndex[], Return[$Failed]];
  If[KeyExistsQ[$groupNamesCache, type], Return[$groupNamesCache[type]]];
  types = Switch[type,
    "All", {"Collinear", "Coplanar", "Noncoplanar"},
    "Noncollinear", {"Coplanar", "Noncoplanar"},
    "Collinear" | "Coplanar" | "Noncoplanar", {type},
    _, Return[{}]
  ];
  (* group_type_index.mx is generated in natural numerical order. *)
  names = Keys @ Select[$groupTypeIndex, MemberQ[types, #] &];
  $groupNamesCache[type] = names
];

Options[SpinLayerGroupNamesGrid] = {
  "Page" -> 1,
  "PageSize" -> 50
};

SpinLayerGroupNamesGrid::page =
  "Page must be an integer between 1 and `1`.";
SpinLayerGroupNamesGrid::pagesize =
  "PageSize must be a positive integer or All.";

SpinLayerGroupNamesGrid[type_String: "All", OptionsPattern[]] := Module[
  {names, total, page, pageSize, pageCount, first, last, selected,
   titleRow, pageRow, headerRow, body},
  names = SpinLayerGroupNames[type];
  If[names === $Failed, Return[$Failed]];
  total = Length[names];
  page = OptionValue["Page"];
  pageSize = OptionValue["PageSize"];
  If[pageSize =!= All && (! IntegerQ[pageSize] || pageSize < 1),
    Message[SpinLayerGroupNamesGrid::pagesize];
    Return[$Failed]
  ];
  pageSize = If[pageSize === All, Max[total, 1], pageSize];
  pageCount = Max[1, Ceiling[total/pageSize]];
  If[! IntegerQ[page] || ! 1 <= page <= pageCount,
    Message[SpinLayerGroupNamesGrid::page, pageCount];
    Return[$Failed]
  ];
  first = If[total == 0, 0, (page - 1) pageSize + 1];
  last = Min[page pageSize, total];
  selected = If[first == 0, {}, Take[names, {first, last}]];
  titleRow = {
    Style[Row[{type, " spin layer groups   (", total, " total)"}],
      Bold, 15],
    SpanFromLeft,
    SpanFromLeft
  };
  pageRow = {
    Style[Row[{"page ", page, " / ", pageCount, "   rows ", first,
      If[first == last, "", Row[{"-", last}]]}], 12],
    SpanFromLeft,
    SpanFromLeft
  };
  headerRow = {
    Style["Index", Bold], Style["SLG", Bold], Style["Type", Bold]
  };
  body = MapIndexed[
    {first + First[#2] - 1, #1, Lookup[$groupTypeIndex, #1]} &,
    selected
  ];
  Grid[
    Join[{titleRow, pageRow, headerRow}, body],
    Frame -> All,
    Alignment -> {Center, Center},
    Spacings -> {1.5, .8},
    Background -> {
      None,
      {
        1 -> Lighter[Blue, .92],
        2 -> Lighter[Blue, .96],
        3 -> Lighter[Yellow, .9]
      }
    },
    Dividers -> {All, All},
    ItemSize -> All
  ]
];

SpinLayerHighSymmetryK[name_String] := Module[{entry},
  If[! loadHighSymmetryDatabase[], Return[$Failed]];
  entry = Lookup[$highSymmetryDatabase, name, Missing["UnknownSLG", name]];
  If[MissingQ[entry], entry, DeleteDuplicates @ Flatten[Values[entry], 1]]
];

Options[SpinLayerFindHighSymmetryK] =
  Options[SpinHighSymmetryK`FindSpinSpaceGroupHighSymmetryK];

SpinLayerFindHighSymmetryK::data =
  "The symmetry-operation database entry for spin layer group `1` could not be loaded.";

SpinLayerFindHighSymmetryK[slg_Association, opts : OptionsPattern[]] :=
  SpinHighSymmetryK`FindSpinSpaceGroupHighSymmetryK[slg, opts];

SpinLayerFindHighSymmetryK[name_String, OptionsPattern[]] := Module[
  {type, database, entry, dimension, magneticType},
  type = SpinLayerGroupType[name];
  If[MissingQ[type] || type === $Failed, Return[$Failed]];
  database = loadSymmetryOperationDatabase[type];
  If[database === $Failed || ! KeyExistsQ[database, name],
    Message[SpinLayerFindHighSymmetryK::data, name]; Return[$Failed]
  ];
  entry = database[name];
  dimension = Replace[OptionValue["Dimension"], Automatic -> 2];
  magneticType = Replace[
    OptionValue["MagneticType"], Automatic -> type
  ];
  SpinHighSymmetryK`FindSpinSpaceGroupHighSymmetryK[
    entry,
    "Dimension" -> dimension,
    "MagneticType" -> magneticType,
    "SpinOnlySigns" -> OptionValue["SpinOnlySigns"],
    "ParameterSymbols" -> OptionValue["ParameterSymbols"],
    "IncludeGeneric" -> OptionValue["IncludeGeneric"],
    "Detailed" -> OptionValue["Detailed"],
    "MaximumGroupOrder" -> OptionValue["MaximumGroupOrder"],
    "MaximumSubgroups" -> OptionValue["MaximumSubgroups"]
  ]
];

symmetryDatabaseFile["Collinear"] := "colinearslg.mx";
symmetryDatabaseFile["Coplanar"] := "coplanarslgm.mx";
symmetryDatabaseFile["Noncoplanar"] := "nocoplanarslg.mx";

loadSymmetryOperationDatabase[type_String] := Module[{path, database},
  If[KeyExistsQ[$symmetryOperationDatabases, type],
    Return[$symmetryOperationDatabases[type]]
  ];
  path = dataPath["ssgdb", symmetryDatabaseFile[type]];
  If[! FileExistsQ[path], Return[$Failed]];
  database = loadAssociation[path];
  If[! AssociationQ[database], Return[$Failed]];
  $symmetryOperationDatabases[type] = database;
  database
];

rawSpinLayerOperation[q_, h_] := {
  q[[1]],
  FullSimplify[q[[2]].h[[1]]],
  Mod[FullSimplify[q[[2]].h[[2]] + q[[3]]], 1, 0]
};

rawSpinLayerMultiply[g_, h_] := {
  FullSimplify[g[[1]].h[[1]]],
  FullSimplify[g[[2]].h[[2]]],
  Mod[FullSimplify[g[[2]].h[[3]] + g[[3]]], 1, 0]
};

spinOnlyCosetRepresentatives[type_String] := Module[
  {identity = IdentityMatrix[3], zero = {0, 0, 0}},
  Switch[type,
    "Collinear",
      {
        <|"Name" -> "E", "Element" -> {identity, identity, zero}|>,
        <|"Name" -> "C2xT", "Element" -> {
          DiagonalMatrix[{-1, 1, 1}], identity, zero
        }|>
      },
    "Coplanar",
      {
        <|"Name" -> "E", "Element" -> {identity, identity, zero}|>,
        <|"Name" -> "C2zT", "Element" -> {
          DiagonalMatrix[{1, 1, -1}], identity, zero
        }|>
      },
    "Noncoplanar",
      {<|"Name" -> "E", "Element" -> {identity, identity, zero}|>},
    _,
      {}
  ]
];

spinOnlyGroupData[type_String, representatives_List] := <|
  "GroupExpression" -> Switch[type,
    "Collinear", "CInfinity + (C2x T) CInfinity",
    "Coplanar", "{E, C2z T}",
    "Noncoplanar", "{E}",
    _, Missing["UnknownType", type]
  ],
  "FiniteCosetRepresentativeNames" -> Lookup[representatives, "Name"],
  "FiniteCosetRepresentatives" -> Lookup[representatives, "Element"],
  "ContinuousQ" -> (type === "Collinear")
|>;

expandSpinOnlyQ[type_String, q_List] := Module[{spinOnly},
  spinOnly = spinOnlyCosetRepresentatives[type];
  Flatten[
    Table[
      <|
        "Element" -> rawSpinLayerMultiply[
          spinOnly[[spinOnlyIndex, "Element"]], q[[qIndex]]
        ],
        "QIndex" -> qIndex,
        "SpinOnlyIndex" -> spinOnlyIndex,
        "SpinOnlyElementName" -> spinOnly[[spinOnlyIndex, "Name"]]
      |>,
      {qIndex, Length[q]},
      {spinOnlyIndex, Length[spinOnly]}
    ],
    1
  ]
];

antiSpinMatrixQ[spin_] := TrueQ[Chop[N[Det[spin]]] < 0];

symmetryOperationRecord[operation_, index_Integer, hIndex_Integer,
    qIndex_Integer, spinOnlyIndex_Integer,
    spinOnlyElementName_String] := Module[{spinRaw, anti},
  spinRaw = operation[[1]];
  anti = antiSpinMatrixQ[spinRaw];
  <|
    "Index" -> index,
    "HIndex" -> hIndex,
    "QIndex" -> qIndex,
    "SpinOnlyIndex" -> spinOnlyIndex,
    "SpinOnlyElementName" -> spinOnlyElementName,
    "Element" -> operation,
    "SpinMatrixRaw" -> spinRaw,
    "SpinMatrix" -> If[anti, -spinRaw, spinRaw],
    "SpaceMatrix" -> operation[[2]],
    "Translation" -> operation[[3]],
    "AntiunitaryQ" -> anti,
    "AntiLabel" -> If[anti, "anti", ""]
  |>
];

SpinLayerSymmetryOperations::data =
  "The symmetry-operation database entry for spin layer group `1` could not be loaded.";

SpinLayerSymmetryOperations[name_String] := Module[
  {type, database, entry, expandedQ, indexed, unique, records,
   nontrivialIndexed, nontrivialUnique, nontrivialRecords,
   spinOnlyRepresentatives, spinOnlyGroup, continuous, data},
  If[KeyExistsQ[$symmetryOperationCache, name],
    Return[$symmetryOperationCache[name]]
  ];
  type = SpinLayerGroupType[name];
  If[MissingQ[type] || type === $Failed, Return[$Failed]];
  database = loadSymmetryOperationDatabase[type];
  If[database === $Failed || ! KeyExistsQ[database, name],
    Message[SpinLayerSymmetryOperations::data, name]; Return[$Failed]
  ];
  entry = database[name];
  spinOnlyRepresentatives = spinOnlyCosetRepresentatives[type];
  spinOnlyGroup = spinOnlyGroupData[type, spinOnlyRepresentatives];
  expandedQ = expandSpinOnlyQ[type, entry["Q"]];
  indexed = Flatten[
    Table[
    <|
      "Element" -> rawSpinLayerOperation[
        expandedQ[[expandedIndex, "Element"]], entry["H"][[hIndex]]
      ],
      "HIndex" -> hIndex,
      "QIndex" -> expandedQ[[expandedIndex, "QIndex"]],
      "SpinOnlyIndex" -> expandedQ[[expandedIndex, "SpinOnlyIndex"]],
      "SpinOnlyElementName" ->
        expandedQ[[expandedIndex, "SpinOnlyElementName"]]
    |>,
    {hIndex, Length[entry["H"]]},
    {expandedIndex, Length[expandedQ]}
    ],
    1
  ];
  unique = DeleteDuplicatesBy[indexed, #Element &];
  records = MapIndexed[
    symmetryOperationRecord[
      #1["Element"], First[#2], #1["HIndex"], #1["QIndex"],
      #1["SpinOnlyIndex"], #1["SpinOnlyElementName"]
    ] &,
    unique
  ];
  nontrivialIndexed = Flatten[
    Table[
      <|
        "Element" -> rawSpinLayerOperation[
          entry["Q"][[qIndex]], entry["H"][[hIndex]]
        ],
        "HIndex" -> hIndex,
        "QIndex" -> qIndex,
        "SpinOnlyIndex" -> 1,
        "SpinOnlyElementName" -> "E"
      |>,
      {hIndex, Length[entry["H"]]},
      {qIndex, Length[entry["Q"]]}
    ],
    1
  ];
  nontrivialUnique = DeleteDuplicatesBy[
    nontrivialIndexed, #Element &
  ];
  nontrivialRecords = MapIndexed[
    symmetryOperationRecord[
      #1["Element"], First[#2], #1["HIndex"], #1["QIndex"],
      #1["SpinOnlyIndex"], #1["SpinOnlyElementName"]
    ] &,
    nontrivialUnique
  ];
  continuous = If[type === "Collinear",
    <|
      "Group" -> "CInfinity",
      "ParameterizedElement" -> "c_theta",
      "ParameterDomain" -> "theta in [0,2 Pi)",
      "FullElementConvention" -> "f_i c_theta",
      "InfiniteQ" -> True
    |>,
    Missing["NotApplicable"]
  ];
  data = <|
    "SLG" -> name,
    "MagneticType" -> type,
    "SpinOnlyGroup" -> spinOnlyGroup,
    "NontrivialRepresentativeCount" -> Length[nontrivialRecords],
    "NontrivialRepresentatives" -> nontrivialRecords,
    "FiniteRepresentativeCount" -> Length[records],
    "OperationCardinality" -> If[type === "Collinear", Infinity,
      Length[records]],
    "ContinuousSpinPart" -> continuous,
    "FiniteRepresentatives" -> records
  |>;
  $symmetryOperationCache[name] = data;
  data
];

Options[SpinLayerSymmetryOperationGrid] = {
  "OperationIndices" -> All
};

SpinLayerSymmetryOperationGrid::indices =
  "OperationIndices must be All or a list of integers between 1 and `1`.";

SpinLayerSymmetryOperationGrid[name_String, OptionsPattern[]] := Module[
  {data, records, indices, selected, type, spinOnlyLabel,
   notationColumn, metadataRows, headerRow, body},
  data = SpinLayerSymmetryOperations[name];
  If[data === $Failed, Return[$Failed]];
  records = data["NontrivialRepresentatives"];
  indices = OptionValue["OperationIndices"];
  indices = If[indices === All, Range[Length[records]], indices];
  If[! ListQ[indices] || ! AllTrue[
      indices, IntegerQ[#] && 1 <= # <= Length[records] &],
    Message[SpinLayerSymmetryOperationGrid::indices, Length[records]];
    Return[$Failed]
  ];
  selected = records[[indices]];
  type = data["MagneticType"];
  spinOnlyLabel = Switch[type,
    "Collinear", Row[{
      Subscript[Style["C", Italic], "\[Infinity]"], " + (",
      Subscript[Style["C", Italic], "2x"], " ", Style["T", Italic], ") ",
      Subscript[Style["C", Italic], "\[Infinity]"]
    }],
    "Coplanar", Row[{"{E, ", Subscript[Style["C", Italic], "2z"],
      " ", Style["T", Italic], "}"}],
    "Noncoplanar", "{E}"
  ];
  notationColumn[record_] := <|
    "SpinMatrix" -> record["SpinMatrix"],
    "SpaceMatrix" -> record["SpaceMatrix"],
    "Translation" -> record["Translation"],
    "AntiunitaryQ" -> record["AntiunitaryQ"],
    "BarredQ" -> False
  |>;
  metadataRows = {
    Join[
      {Style[Row[{data["SLG"], "   (", type, ")"}], Bold, 15]},
      ConstantArray[SpanFromLeft, 4]
    ],
    Join[
      {Style[Row[{"spin-only group:  ", spinOnlyLabel}], 12]},
      ConstantArray[SpanFromLeft, 4]
    ]
  };
  headerRow = {
    Style["Index", Bold],
    Style["Element  {S (T) | R | t}", Bold],
    Style["spin S", Bold],
    Style["space R", Bold],
    Style["t", Bold]
  };
  body = ({
      #Index,
      SpinLayerOperationNotationGrid`OperationNotationBox[
        notationColumn[#]
      ],
      MatrixForm[#SpinMatrix],
      MatrixForm[#SpaceMatrix],
      #Translation
    } & /@ selected);
  Grid[
    Join[metadataRows, {headerRow}, body],
    Frame -> All,
    Alignment -> {Center, Center},
    Spacings -> {1.2, 1.0},
    Background -> {
      None,
      {
        1 -> Lighter[Blue, .92],
        2 -> Lighter[Blue, .96],
        3 -> Lighter[Yellow, .9]
      }
    },
    Dividers -> {All, All},
    ItemSize -> {{4.5, Automatic, Automatic, Automatic, Automatic},
      Automatic}
  ]
];

Options[SpinLayerLatticeConstantForm] = {
  "LatticeParameters" -> Automatic
};

SpinLayerLatticeConstantForm::parameters =
  "LatticeParameters must be Automatic or three distinct unassigned symbols {a,b,gamma}.";

latticeParameterSymbols[Automatic] := {
  Symbol["Global`a"], Symbol["Global`b"], Symbol["Global`\\[Gamma]"]
};
latticeParameterSymbols[parameters_List] := parameters;
latticeParameterSymbols[_] := $Failed;

SpinLayerLatticeConstantForm[rotations_List, OptionsPattern[]] := Module[
  {parameters},
  parameters = latticeParameterSymbols[OptionValue["LatticeParameters"]];
  If[parameters === $Failed,
    Message[SpinLayerLatticeConstantForm::parameters]; Return[$Failed]
  ];
  SpinLayerLatticeMetric`LatticeConstantFormFromRotations[
    rotations, parameters
  ]
];

SpinLayerLatticeConstantForm[name_String, OptionsPattern[]] := Module[
  {operationData, records, rotations, parameters, result, cacheKey},
  parameters = latticeParameterSymbols[OptionValue["LatticeParameters"]];
  If[parameters === $Failed,
    Message[SpinLayerLatticeConstantForm::parameters]; Return[$Failed]
  ];
  cacheKey = ToString[InputForm[{name, parameters}]];
  If[KeyExistsQ[$latticeConstantCache, cacheKey],
    Return[$latticeConstantCache[cacheKey]]
  ];
  operationData = SpinLayerSymmetryOperations[name];
  If[operationData === $Failed, Return[$Failed]];
  records = operationData["NontrivialRepresentatives"];
  rotations = DeleteDuplicates[
    #[[1 ;; 2, 1 ;; 2]] & /@
      Lookup[records, "SpaceMatrix", {}]
  ];
  result = SpinLayerLatticeMetric`LatticeConstantFormFromRotations[
    rotations, parameters
  ];
  If[result === $Failed, Return[$Failed]];
  result = Join[
    <|
      "SLG" -> name,
      "MagneticType" -> operationData["MagneticType"],
      "RotationSource" ->
        "fractional-coordinate spatial parts of non-trivial spin-group representatives"
    |>,
    result
  ];
  $latticeConstantCache[cacheKey] = result;
  result
];

Options[SpinLayerLatticeConstantGrid] =
  Options[SpinLayerLatticeConstantForm];

SpinLayerLatticeConstantGrid[input_, OptionsPattern[]] := Module[{data},
  data = SpinLayerLatticeConstantForm[
    input,
    "LatticeParameters" -> OptionValue["LatticeParameters"]
  ];
  If[data === $Failed, Return[$Failed]];
  SpinLayerLatticeMetric`LatticeConstantFormGrid[data]
];

SpinLayerDatabaseSummary[] := Module[{counts, index},
  If[! loadGroupTypeIndex[], Return[$Failed]];
  index = $groupTypeIndex;
  counts = Counts[Values[index]];
  <|
    "CollinearSLGCount" -> Lookup[counts, "Collinear", 0],
    "CoplanarSLGCount" -> Lookup[counts, "Coplanar", 0],
    "NoncoplanarSLGCount" -> Lookup[counts, "Noncoplanar", 0],
    "TotalSLGCount" -> Length[index],
    "CollinearProjectionCacheBytes" ->
      FileByteCount[dataPath["proj", "msetmap-cinfty-slim.mx"]],
    "NoncollinearProjectionCacheBytes" ->
      Total[
        FileByteCount /@ FileNames[
          "order-*.zip", dataPath["proj", "msetmap-buckets"]
        ]
      ],
    "DataLoaded" -> <|
      "Collinear" -> $collinearLoaded,
      "Noncollinear" -> $noncollinearLoaded,
      "HighSymmetryK" -> AssociationQ[$highSymmetryDatabase]
    |>,
    "PreparedCacheEntries" -> Length[$preparedCache],
    "ResultCacheEntries" -> Length[$resultCache],
    "SymmetryOperationCacheEntries" -> Length[$symmetryOperationCache],
    "GAPExecutionQ" -> False,
    "DefaultProjectionMethod" -> "Cache",
    "GAPExecutionPolicy" -> "ExplicitOnly",
    "DefaultGAPImplementation" -> "Optimized",
    "ForcedGAPMethodAvailableQ" -> True
  |>
];

SpinLayerCacheInformation[] := <|
  "Prepared" -> <|
    "EntryCount" -> Length[$preparedCache],
    "Keys" -> Keys[$preparedCache]
  |>,
  "Results" -> <|
    "EntryCount" -> Length[$resultCache],
    "Keys" -> Keys[$resultCache]
  |>,
  "SymmetryOperations" -> <|
    "EntryCount" -> Length[$symmetryOperationCache],
    "Keys" -> Keys[$symmetryOperationCache]
  |>,
  "LatticeConstants" -> <|
    "EntryCount" -> Length[$latticeConstantCache],
    "Keys" -> Keys[$latticeConstantCache]
  |>,
  "CollinearTableData" ->
    CollinearCInfinityCorepMatrices`CollinearCorepresentationTableCacheInformation[],
  "Noncollinear" -> If[
    TrueQ[$noncollinearLoaded],
    NoncollinearCorep`NoncollinearCorepCacheInformation[],
    <|"EntryCount" -> 0, "Keys" -> {},
      "TableDataEntryCount" -> 0|>
  ]
|>;

validKindQ[kind_] := MemberQ[{"Single", "Double"}, kind];

preparedKey[name_String, k_List] :=
  {name, ToString[Unevaluated[k], InputForm]};

resultKey[name_String, k_List, kind_String] :=
  {kind, name, ToString[Unevaluated[k], InputForm]};

getCollinearPrepared[name_String, k_List] := Module[{key, prepared},
  If[loadCollinearData[] =!= True, Return[$Failed]];
  key = preparedKey[name, k];
  If[KeyExistsQ[$preparedCache, key], Return[$preparedCache[key]]];
  prepared = CollinearCInfinityOptimized`PrepareCollinearKData[
    name, k, $collinearDatabase, $collinearProjectionMap,
    $collinearStructureCache
  ];
  If[prepared === $Failed, Return[$Failed]];
  $preparedCache[key] = prepared;
  prepared
];

ComputeSpinLayerCorepresentations::kind =
  "Value kind `1` must be Single or Double.";
ComputeSpinLayerCorepresentations::method =
  "ProjectionMethod `1` must be Cache or GAP.";
ComputeSpinLayerCorepresentationsWithGAP::compare =
  "The regenerated GAP projection representation disagrees with the packaged cache for at least one descriptor.";

computeCachedSpinLayerCorepresentations[
    name_String, k_List, kind_String] := Module[
  {key, type, prepared, result},
  If[! validKindQ[kind],
    Message[ComputeSpinLayerCorepresentations::kind, kind]; Return[$Failed]
  ];
  type = SpinLayerGroupType[name];
  If[MissingQ[type] || type === $Failed, Return[$Failed]];
  key = resultKey[name, k, kind];
  If[KeyExistsQ[$resultCache, key], Return[$resultCache[key]]];
  result = Switch[type,
    "Collinear",
      prepared = getCollinearPrepared[name, k];
      If[prepared === $Failed, Return[$Failed]];
      Join[
        CollinearCInfinityOptimized`CollinearCInfinityCorepPrepared[
          prepared, kind
        ],
        <|"MagneticType" -> "Collinear", "GAPExecutedQ" -> False|>
      ],
    "Coplanar" | "Noncoplanar",
      If[loadNoncollinearData[] =!= True, Return[$Failed]];
      NoncollinearCorep`ComputeNoncollinearCorepresentations[name, k, kind]
  ];
  If[! AssociationQ[result], Return[$Failed]];
  $resultCache[key] = result;
  result
];

Options[ComputeSpinLayerCorepresentationsWithGAP] = {
  "GAPExecutable" -> Automatic,
  "GAPImplementation" -> "Optimized",
  "TimeConstraint" -> Infinity,
  "KeepTemporaryFiles" -> False,
  "ProgressReporting" -> True,
  "VerifyAgainstCache" -> True,
  "Tolerance" -> 10^-8
};

collinearPreparedStructure[name_String, k_List] := Module[
  {key, preparedStructure},
  If[loadCollinearData[] =!= True, Return[$Failed]];
  key = CollinearCInfinityOptimized`CollinearStructureCacheKey[
    name, k
  ];
  preparedStructure = Lookup[
    $collinearStructureCache, key,
    Missing["NotCached"]
  ];
  If[MissingQ[preparedStructure],
    preparedStructure =
      CollinearCInfinityOptimized`PrepareCollinearKStructure[
        name, k, $collinearDatabase
      ]
  ];
  preparedStructure
];

ComputeSpinLayerCorepresentationsWithGAP[
    name_String, k_List, kind_String: "Single",
    OptionsPattern[]] := Module[
  {type, preparedStructure, descriptors, gapRun, gapMap, prepared,
   result, comparisons, tolerance, agreementQ, verifyQ},
  If[! validKindQ[kind],
    Message[ComputeSpinLayerCorepresentations::kind, kind];
    Return[$Failed]
  ];
  type = SpinLayerGroupType[name];
  If[MissingQ[type] || type === $Failed, Return[$Failed]];
  If[MemberQ[{"Coplanar", "Noncoplanar"}, type],
    If[loadNoncollinearData[] =!= True, Return[$Failed]];
    Return[
      NoncollinearCorep`ComputeNoncollinearCorepresentationsWithGAP[
          name, k, kind,
          "GAPExecutable" -> OptionValue["GAPExecutable"],
          "GAPImplementation" ->
            OptionValue["GAPImplementation"],
          "TimeConstraint" -> OptionValue["TimeConstraint"],
          "KeepTemporaryFiles" -> OptionValue["KeepTemporaryFiles"],
          "ProgressReporting" -> OptionValue["ProgressReporting"],
          "VerifyAgainstCache" ->
            OptionValue["VerifyAgainstCache"],
          "Tolerance" -> OptionValue["Tolerance"]
        ]
    ]
  ];
  preparedStructure = collinearPreparedStructure[name, k];
  If[preparedStructure === $Failed, Return[$Failed]];
  descriptors = DeleteDuplicates @ Values[
    preparedStructure["ProjectiveDescriptors"]
  ];
  gapRun = SpinLayerGAPBackend`RunGAPProjectiveRepresentations[
    descriptors,
    "GAPExecutable" -> OptionValue["GAPExecutable"],
    "GAPImplementation" -> OptionValue["GAPImplementation"],
    "TimeConstraint" -> OptionValue["TimeConstraint"],
    "KeepTemporaryFiles" -> OptionValue["KeepTemporaryFiles"],
    "ProgressReporting" -> OptionValue["ProgressReporting"]
  ];
  If[gapRun === $Failed, Return[$Failed]];
  gapMap = gapRun["Entries"];
  tolerance = OptionValue["Tolerance"];
  comparisons = Association @ Map[
    Function[descriptor,
      descriptor -> If[
        KeyExistsQ[$collinearProjectionMap, descriptor],
        SpinLayerGAPBackend`CompareGAPProjectionEntries[
          gapMap[descriptor], $collinearProjectionMap[descriptor],
          "Tolerance" -> tolerance
        ],
        <|
          "EquivalentQ" -> Missing["NoCachedReference"],
          "DirectMatrixAgreementQ" -> Missing["NoCachedReference"]
        |>
      ]
    ],
    descriptors
  ];
  agreementQ = AllTrue[
    Values[comparisons],
    TrueQ[Lookup[#, "EquivalentQ", False]] &
  ];
  verifyQ = TrueQ[OptionValue["VerifyAgainstCache"]];
  If[verifyQ && ! agreementQ,
    Message[ComputeSpinLayerCorepresentationsWithGAP::compare];
    Return[$Failed]
  ];
  prepared =
    CollinearCInfinityOptimized`AttachCollinearFiniteRepresentations[
      preparedStructure, gapMap
    ];
  If[prepared === $Failed, Return[$Failed]];
  result =
    CollinearCInfinityOptimized`CollinearCInfinityCorepPrepared[
      prepared, kind
    ];
  If[! AssociationQ[result], Return[$Failed]];
  Join[result, <|
    "MagneticType" -> "Collinear",
    "ProjectionSource" -> "GAP",
    "GAPImplementation" -> OptionValue["GAPImplementation"],
    "GAPExecutedQ" -> True,
    "GAPDescriptorCount" -> Length[descriptors],
    "GAPRunReports" -> {gapRun["Report"]},
    "GAPCacheComparison" -> comparisons,
    "GAPCacheAgreementQ" -> agreementQ
  |>]
];

Options[ComputeSpinLayerCorepresentations] = Join[
  {"ProjectionMethod" -> "Cache"},
  Options[ComputeSpinLayerCorepresentationsWithGAP]
];

ComputeSpinLayerCorepresentations[
    name_String, k_List, kind_String: "Single",
    OptionsPattern[]] := Switch[OptionValue["ProjectionMethod"],
  "Cache",
    computeCachedSpinLayerCorepresentations[name, k, kind],
  "GAP",
    ComputeSpinLayerCorepresentationsWithGAP[
      name, k, kind,
      "GAPExecutable" -> OptionValue["GAPExecutable"],
      "GAPImplementation" -> OptionValue["GAPImplementation"],
      "TimeConstraint" -> OptionValue["TimeConstraint"],
      "KeepTemporaryFiles" -> OptionValue["KeepTemporaryFiles"],
      "ProgressReporting" -> OptionValue["ProgressReporting"],
      "VerifyAgainstCache" -> OptionValue["VerifyAgainstCache"],
      "Tolerance" -> OptionValue["Tolerance"]
    ],
  other_,
    Message[ComputeSpinLayerCorepresentations::method, other];
    $Failed
];

Options[SpinLayerGAPInformation] = {
  "GAPExecutable" -> Automatic,
  "GAPImplementation" -> "Optimized"
};

SpinLayerGAPInformation[OptionsPattern[]] :=
  SpinLayerGAPBackend`GAPProjectionEnvironment[
    "GAPExecutable" -> OptionValue["GAPExecutable"],
    "GAPImplementation" -> OptionValue["GAPImplementation"]
  ];

Options[SpinLayerCorepresentationTableData] = {
  "WeightParameters" -> Automatic,
  "Theta" -> Automatic,
  "OperationIndices" -> All,
  "ExpandDoubleGroup" -> True
};

SpinLayerCorepresentationTableData[result_Association,
    OptionsPattern[]] := Switch[Lookup[result, "MagneticType", Missing[]],
  "Collinear",
    CollinearCInfinityCorepMatrices`CollinearCorepresentationTableData[
      result["PreparedData"], result["ValueKind"], result["CorepFamilies"],
      "WeightParameters" -> OptionValue["WeightParameters"],
      "Theta" -> OptionValue["Theta"],
      "OperationIndices" -> OptionValue["OperationIndices"],
      "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
    ],
  "Coplanar" | "Noncoplanar",
    NoncollinearCorep`NoncollinearCorepresentationTableData[
      result,
      "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
    ],
  _, $Failed
];

SpinLayerCorepresentationTableData[name_String, k_List, kind_String: "Single",
    OptionsPattern[]] := Module[{result},
  result = ComputeSpinLayerCorepresentations[name, k, kind];
  If[result === $Failed, Return[$Failed]];
  SpinLayerCorepresentationTableData[
    result,
    "WeightParameters" -> OptionValue["WeightParameters"],
    "Theta" -> OptionValue["Theta"],
    "OperationIndices" -> OptionValue["OperationIndices"],
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
  ]
];

Options[SpinLayerCorepresentationGrid] = Join[
  Options[SpinLayerCorepresentationTableData],
  {
    "DetailedOperationHeaders" -> True,
    "ShowBranchColumn" -> False,
    "ShowWeightColumn" -> False
  }
];

SpinLayerCorepresentationGrid[result_Association,
    OptionsPattern[]] := Switch[Lookup[result, "MagneticType", Missing[]],
  "Collinear",
    CollinearCInfinityCorepMatrices`CollinearCorepresentationGrid[
      result["PreparedData"], result["ValueKind"],
      "WeightParameters" -> OptionValue["WeightParameters"],
      "Theta" -> OptionValue["Theta"],
      "OperationIndices" -> OptionValue["OperationIndices"],
      "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"],
      "DetailedOperationHeaders" -> OptionValue["DetailedOperationHeaders"],
      "ShowBranchColumn" -> OptionValue["ShowBranchColumn"],
      "ShowWeightColumn" -> OptionValue["ShowWeightColumn"]
    ],
  "Coplanar" | "Noncoplanar",
    NoncollinearCorep`NoncollinearCorepresentationGrid[
      result,
      "DetailedOperationHeaders" -> OptionValue["DetailedOperationHeaders"],
      "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
    ],
  _, $Failed
];

SpinLayerCorepresentationGrid[name_String, k_List, kind_String: "Single",
    OptionsPattern[]] := Module[{result},
  result = ComputeSpinLayerCorepresentations[name, k, kind];
  If[result === $Failed, Return[$Failed]];
  SpinLayerCorepresentationGrid[
    result,
    "WeightParameters" -> OptionValue["WeightParameters"],
    "Theta" -> OptionValue["Theta"],
    "OperationIndices" -> OptionValue["OperationIndices"],
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"],
    "DetailedOperationHeaders" -> OptionValue["DetailedOperationHeaders"],
    "ShowBranchColumn" -> OptionValue["ShowBranchColumn"],
    "ShowWeightColumn" -> OptionValue["ShowWeightColumn"]
  ]
];

Options[SpinLayerCorepresentationOperationGrid] =
  Options[SpinLayerCorepresentationGrid];

SpinLayerCorepresentationOperationGrid[result_Association,
    OptionsPattern[]] := Module[{data},
  data = SpinLayerCorepresentationTableData[
    result,
    "WeightParameters" -> OptionValue["WeightParameters"],
    "Theta" -> OptionValue["Theta"],
    "OperationIndices" -> OptionValue["OperationIndices"],
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
  ];
  If[data === $Failed, Return[$Failed]];
  SpinLayerOperationNotationGrid`CorepresentationOperationGrid[
    data,
    "DetailedOperationHeaders" -> OptionValue["DetailedOperationHeaders"],
    "ShowBranchColumn" -> OptionValue["ShowBranchColumn"],
    "ShowWeightColumn" -> OptionValue["ShowWeightColumn"]
  ]
];

SpinLayerCorepresentationOperationGrid[
    name_String, k_List, kind_String: "Single",
    OptionsPattern[]] := Module[{result},
  result = ComputeSpinLayerCorepresentations[name, k, kind];
  If[result === $Failed, Return[$Failed]];
  SpinLayerCorepresentationOperationGrid[
    result,
    "WeightParameters" -> OptionValue["WeightParameters"],
    "Theta" -> OptionValue["Theta"],
    "OperationIndices" -> OptionValue["OperationIndices"],
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"],
    "DetailedOperationHeaders" -> OptionValue["DetailedOperationHeaders"],
    "ShowBranchColumn" -> OptionValue["ShowBranchColumn"],
    "ShowWeightColumn" -> OptionValue["ShowWeightColumn"]
  ]
];

SpinLayerBuildCorepresentation::type =
  "SpinLayerBuildCorepresentation is used only for continuous collinear groups; `1` is `2`.";

SpinLayerBuildCorepresentation[name_String, k_List, kind_String,
    familyNo_Integer, m_Integer] := Module[{type, prepared},
  type = SpinLayerGroupType[name];
  If[type =!= "Collinear",
    Message[SpinLayerBuildCorepresentation::type, name, type]; Return[$Failed]
  ];
  prepared = getCollinearPrepared[name, k];
  If[prepared === $Failed, Return[$Failed]];
  CollinearCInfinityCorepMatrices`BuildCollinearCorepresentation[
    prepared, kind, familyNo, m
  ]
];

Options[SpinLayerVerifyCorepresentationAlgebra] = {
  "Angles" -> {0, Pi/7},
  "Tolerance" -> 10^-7,
  "MaxFailures" -> 20
};

SpinLayerVerifyCorepresentationAlgebra::model =
  "A computed collinear family list is not a single matrix model. First call SpinLayerBuildCorepresentation[name,k,kind,familyNo,m].";

SpinLayerVerifyCorepresentationAlgebra[object_Association,
    OptionsPattern[]] := Which[
  KeyExistsQ[object, "Prepared"] && KeyExistsQ[object, "FamilyNo"],
    CollinearCInfinityCorepMatrices`VerifyCollinearCorepresentationAlgebra[
      object,
      "Angles" -> OptionValue["Angles"],
      "Tolerance" -> OptionValue["Tolerance"],
      "MaxFailures" -> OptionValue["MaxFailures"]
    ],
  MemberQ[{"Coplanar", "Noncoplanar"},
      Lookup[object, "MagneticType", Missing[]]],
    NoncollinearCorep`VerifyNoncollinearCorepresentationAlgebra[
      object, "Tolerance" -> OptionValue["Tolerance"]
    ],
  Lookup[object, "MagneticType", Missing[]] === "Collinear",
    Message[SpinLayerVerifyCorepresentationAlgebra::model]; $Failed,
  True,
    $Failed
];

SpinLayerVerifyCorepresentationAlgebra[name_String, k_List,
    kind_String: "Single", OptionsPattern[]] := Module[{result, type},
  type = SpinLayerGroupType[name];
  If[type === "Collinear",
    Message[SpinLayerVerifyCorepresentationAlgebra::model]; Return[$Failed]
  ];
  result = ComputeSpinLayerCorepresentations[name, k, kind];
  If[result === $Failed, Return[$Failed]];
  SpinLayerVerifyCorepresentationAlgebra[
    result, "Tolerance" -> OptionValue["Tolerance"]
  ]
];

SpinLayerVerifyCorepresentationAlgebra[name_String, k_List, kind_String,
    familyNo_Integer, m_Integer, OptionsPattern[]] := Module[{model},
  model = SpinLayerBuildCorepresentation[name, k, kind, familyNo, m];
  If[model === $Failed, Return[$Failed]];
  SpinLayerVerifyCorepresentationAlgebra[
    model,
    "Angles" -> OptionValue["Angles"],
    "Tolerance" -> OptionValue["Tolerance"],
    "MaxFailures" -> OptionValue["MaxFailures"]
  ]
];

SpinLayerClearCache[] := Module[{},
  $preparedCache = <||>;
  $resultCache = <||>;
  $symmetryOperationCache = <||>;
  $latticeConstantCache = <||>;
  SpinLayerLatticeMetric`ClearLatticeConstantFormCache[];
  SpinHighSymmetryK`ClearHighSymmetryKCache[];
  CollinearCInfinityCorepMatrices`ClearCollinearCorepresentationTableCache[];
  If[TrueQ[$noncollinearLoaded],
    NoncollinearCorep`ClearNoncollinearCorepCache[]
  ];
  Null
];

SpinLayerPackageInformation[] := <|
  "Name" -> "SpinLayerCorepresentations",
  "Version" -> $packageVersion,
  "PacletDirectory" -> $pacletDirectory,
  "ImplementationDirectory" -> $implementationDirectory,
  "DataDirectory" -> $dataDirectory,
  "BackendContexts" -> {
    "CollinearCInfinity`",
    "CollinearCInfinityOptimized`",
    "CollinearCInfinityCorepMatrices`",
    "SpinHighSymmetryK`",
    "SpinLayerLatticeMetric`",
    "NoncollinearCorep`",
    "SpinLayerGAPBackend`"
  },
  "GAPExecutionQ" -> False,
  "DefaultProjectionMethod" -> "Cache",
  "GAPExecutionPolicy" -> "ExplicitOnly",
  "DefaultGAPImplementation" -> "Optimized",
  "ForcedGAPMethod" -> ComputeSpinLayerCorepresentationsWithGAP
|>;

End[];
EndPackage[];
