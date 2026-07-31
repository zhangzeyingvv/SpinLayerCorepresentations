(* ::Package:: *)

(*
  Coplanar and noncoplanar finite-group corepresentations.

  The established finite little-group and Wigner-corepresentation definitions
  are stored in a compact pre-extracted bundle.  Projection representations
  are partitioned by extension-group order and loaded on demand, so a normal
  calculation never materializes the complete legacy msetmapall.mx database.
  Results are memoized by (SLG,k,value-kind).  The default path never executes
  GAP; a separate explicit function temporarily replaces the cached lookup by
  the packaged GAP backend.
*)

If[! MemberQ[$Packages, "SpinLayerGAPBackend`"],
  Get[FileNameJoin[{
    DirectoryName[$InputFileName], "gap_projection_backend.wl"
  }]]
];

BeginPackage["NoncollinearCorep`", {"SpinLayerGAPBackend`"}];

LoadNoncollinearCorepBackend::usage =
  "LoadNoncollinearCorepBackend[dataDir] initializes the order-partitioned cached projection backend without running GAP; individual projection buckets and group databases are loaded on demand.";

NoncollinearDatabaseSummary::usage =
  "NoncollinearDatabaseSummary[] reports the coplanar/noncoplanar SLG and cached projection-representation counts.";

NoncollinearSLGType::usage =
  "NoncollinearSLGType[name] returns Coplanar or Noncoplanar according to the existing databases.";

NoncollinearHighSymmetryK::usage =
  "NoncollinearHighSymmetryK[name] returns the stored high-symmetry k strata for a coplanar or noncoplanar SLG.";

NoncollinearSLGNames::usage =
  "NoncollinearSLGNames[type] returns the stored Coplanar or Noncoplanar SLG names.";

ComputeNoncollinearCorepresentations::usage =
  "ComputeNoncollinearCorepresentations[name,k,kind] computes Single or Double finite-group corepresentations using the packaged order-partitioned projection cache. Repeated calls reuse an in-memory result cache.";

ComputeNoncollinearCorepresentationsWithGAP::usage =
  "ComputeNoncollinearCorepresentationsWithGAP[name,k,kind] forcibly regenerates the required finite projective representation with GAP, then uses the same legacy Wigner-corepresentation algebra. It never overwrites the packaged cache.";

ClearNoncollinearCorepCache::usage =
  "ClearNoncollinearCorepCache[] clears the in-memory result, derived table-data, and loaded projection-bucket caches.";

NoncollinearCorepCacheInformation::usage =
  "NoncollinearCorepCacheInformation[] reports the number and keys of memoized corepresentation results.";

NoncollinearCorepresentationTableData::usage =
  "NoncollinearCorepresentationTableData[result] returns all finite corepresentations as rows and all symmetry operations as columns.";

NoncollinearCorepresentationGrid::usage =
  "NoncollinearCorepresentationGrid[result] displays the final coplanar/noncoplanar corepresentation matrix table.";

VerifyNoncollinearCorepresentationAlgebra::usage =
  "VerifyNoncollinearCorepresentationAlgebra[result] runs the legacy OO/OA/AO/AA multiplication check and returns a structured report.";

Begin["`Private`"];

$backendLoaded = False;
$singleLegacyLoaded = False;
$doubleLegacyLoaded = False;
$dataDirectory = Missing["NotLoaded"];
$coplanarDatabase = Missing["NotLoaded"];
$noncoplanarDatabase = Missing["NotLoaded"];
$highSymmetryDatabase = Missing["NotLoaded"];
$projectionIndex = Missing["NotLoaded"];
$projectionBucketCache = <||>;
$projectionBucketLRU = {};
$maxProjectionBucketCacheEntries = 4;
$legacyDefinitionBundle = Missing["NotLoaded"];
$resultCache = <||>;
$tableDataCache = <||>;
$maxTableDataCacheEntries = 16;
$forcedGAPEntries = <||>;
$forcedGAPReports = {};
$forcedGAPConfiguration = <||>;

LoadNoncollinearCorepBackend::dir =
  "Required file `1` does not exist under `2`.";
LoadNoncollinearCorepBackend::cache =
  "The order-partitioned projection-cache index could not be loaded.";
LoadNoncollinearCorepBackend::definitions =
  "The pre-extracted legacy definition bundle could not be loaded.";
LoadNoncollinearCorepBackend::bucket =
  "Projection-cache bucket `1` could not be loaded from `2`.";

requiredPath[parts__String] := FileNameJoin[{$dataDirectory, parts}];

loadAssociation[path_String] := Module[{value},
  value = Import[path];
  If[AssociationQ[value], value, Association[value]]
];

spinIndex[name_String] := ToExpression[StringSplit[name, "."][[2]]];

backendLoadResult[] := <|
  "Loaded" -> True,
  "ProjectionCacheEntryCount" ->
    Lookup[$projectionIndex, "EntryCount", 0],
  "LoadedProjectionOrders" -> Keys[$projectionBucketCache],
  "GAPExecutionQ" -> False
|>;

LoadNoncollinearCorepBackend[
    dataDir_: Automatic, detailedSummary_: True] := Module[
  {directory, required},
  directory = ExpandFileName @ Replace[
    dataDir,
    Automatic :> FileNameJoin[{
      DirectoryName[$InputFileName], "..", "..", "Resources", "Data"
    }]
  ];
  If[TrueQ[$backendLoaded] && directory === $dataDirectory,
    Return[If[TrueQ[detailedSummary],
      NoncollinearDatabaseSummary[], backendLoadResult[]
    ]]
  ];
  $dataDirectory = directory;
  required = {
    requiredPath["ssgdb", "coplanarslgm.mx"],
    requiredPath["ssgdb", "nocoplanarslg.mx"],
    requiredPath["ssgdb", "refinehsp.mx"],
    requiredPath["proj", "msetmap-index.mx"],
    requiredPath["legacy_noncollinear_definitions.mx"]
  };
  Do[
    If[! FileExistsQ[path],
      Message[LoadNoncollinearCorepBackend::dir, path, directory];
      Return[$Failed]
    ],
    {path, required}
  ];
  $coplanarDatabase = Missing["NotLoaded"];
  $noncoplanarDatabase = Missing["NotLoaded"];
  $projectionIndex = Import[required[[4]]];
  If[
    ! AssociationQ[$projectionIndex] ||
      Lookup[$projectionIndex, "FormatVersion", Missing[]] =!= 1 ||
      ! AssociationQ[Lookup[$projectionIndex, "Orders", Missing[]]],
    Message[LoadNoncollinearCorepBackend::cache]; Return[$Failed]
  ];
  $highSymmetryDatabase = Missing["NotLoaded"];
  $projectionBucketCache = <||>;
  $projectionBucketLRU = {};
  $legacyDefinitionBundle = Missing["NotLoaded"];
  $backendLoaded = True;
  $singleLegacyLoaded = False;
  $doubleLegacyLoaded = False;
  $resultCache = <||>;
  $tableDataCache = <||>;
  If[TrueQ[detailedSummary],
    NoncollinearDatabaseSummary[], backendLoadResult[]
  ]
];

ensureBackend[] := If[
  TrueQ[$backendLoaded], True,
  LoadNoncollinearCorepBackend[] =!= $Failed
];

loadBackendHighSymmetryDatabase[] := Module[{path},
  If[AssociationQ[$highSymmetryDatabase], Return[True]];
  path = requiredPath["ssgdb", "refinehsp.mx"];
  If[! FileExistsQ[path], Return[False]];
  $highSymmetryDatabase = loadAssociation[path];
  AssociationQ[$highSymmetryDatabase]
];

projectionOrderCounts[] := Lookup[$projectionIndex, "Orders", <||>];

projectionOrderStatistics[] := Module[{orders = projectionOrderCounts[]},
  <|
    "MaximumCachedExtensionOrder" ->
      If[orders === <||>, Missing["NotAvailable"], Max[Keys[orders]]],
    "Order2048CacheEntryCount" -> Lookup[orders, 2048, 0]
  |>
];

projectionBucketNames[order_Integer] := Module[{baseName},
  baseName = "order-" <> ToString[order];
  {
    requiredPath["proj", "msetmap-buckets", baseName <> ".zip"],
    baseName <> ".mx"
  }
];

touchProjectionBucket[order_Integer] := (
  $projectionBucketLRU = Append[
    DeleteCases[$projectionBucketLRU, order], order
  ];
  Null
);

loadProjectionBucket[order_Integer] := Module[
  {names, archive, innerFile, bucket, evictedOrder},
  If[KeyExistsQ[$projectionBucketCache, order],
    touchProjectionBucket[order];
    Return[$projectionBucketCache[order]]
  ];
  If[! KeyExistsQ[projectionOrderCounts[], order],
    Return[Missing["UnknownExtensionOrder", order]]
  ];
  names = projectionBucketNames[order];
  {archive, innerFile} = names;
  If[! FileExistsQ[archive],
    Message[LoadNoncollinearCorepBackend::bucket, order, archive];
    Return[Missing["ProjectionBucketFile", order]]
  ];
  bucket = Quiet @ Check[
    Import[archive, {"ZIP", innerFile}],
    $Failed
  ];
  If[! AssociationQ[bucket],
    Message[LoadNoncollinearCorepBackend::bucket, order, archive];
    Return[Missing["ProjectionBucketImport", order]]
  ];
  $projectionBucketCache[order] = bucket;
  touchProjectionBucket[order];
  While[Length[$projectionBucketLRU] > $maxProjectionBucketCacheEntries,
    evictedOrder = First[$projectionBucketLRU];
    KeyDropFrom[$projectionBucketCache, evictedOrder];
    $projectionBucketLRU = Rest[$projectionBucketLRU]
  ];
  bucket
];

cachedProjectionEntry[descriptor_] := Module[{order, bucket},
  If[! MatchQ[descriptor, {_List, _List, _Integer, _Integer}],
    Return[Missing["MalformedProjectionDescriptor", descriptor]]
  ];
  order = Last[descriptor];
  bucket = loadProjectionBucket[order];
  If[MissingQ[bucket], Return[bucket]];
  If[
    KeyExistsQ[bucket, descriptor],
    bucket[descriptor],
    Missing["ProjectionDescriptor", descriptor]
  ]
];

loadNoncollinearDatabase[type_String] := Module[{symbol, path},
  symbol = Switch[type,
    "Coplanar", $coplanarDatabase,
    "Noncoplanar", $noncoplanarDatabase,
    _, Return[False]
  ];
  If[AssociationQ[symbol], Return[True]];
  path = requiredPath[
    "ssgdb",
    If[type === "Coplanar", "coplanarslgm.mx", "nocoplanarslg.mx"]
  ];
  If[! FileExistsQ[path], Return[False]];
  If[type === "Coplanar",
    $coplanarDatabase = loadAssociation[path],
    $noncoplanarDatabase = loadAssociation[path]
  ];
  AssociationQ[
    If[type === "Coplanar", $coplanarDatabase, $noncoplanarDatabase]
  ]
];

noncollinearTypeFromName[name_String] := If[
  StringContainsQ[name, ".P."], "Coplanar", "Noncoplanar"
];

NoncollinearDatabaseSummary[] := If[
  ! TrueQ[$backendLoaded],
  Missing["BackendNotLoaded"],
  If[
    ! loadNoncollinearDatabase["Coplanar"] ||
      ! loadNoncollinearDatabase["Noncoplanar"],
    Return[$Failed]
  ];
  If[! loadBackendHighSymmetryDatabase[], Return[$Failed]];
  <|
    "CoplanarSLGCount" -> Length[$coplanarDatabase],
    "CoplanarIkAtMost8Count" -> Count[
      Keys[$coplanarDatabase], name_ /; spinIndex[name] <= 8
    ],
    "NoncoplanarSLGCount" -> Length[$noncoplanarDatabase],
    "NoncoplanarIkAtMost8Count" -> Count[
      Keys[$noncoplanarDatabase], name_ /; spinIndex[name] <= 8
    ],
    "HighSymmetrySLGCount" -> Length[$highSymmetryDatabase],
    "ProjectionCacheEntryCount" ->
      Lookup[$projectionIndex, "EntryCount", 0],
    "MaximumCachedExtensionOrder" ->
      projectionOrderStatistics[]["MaximumCachedExtensionOrder"],
    "Order2048CacheEntryCount" ->
      projectionOrderStatistics[]["Order2048CacheEntryCount"],
    "ProjectionCacheFile" -> requiredPath["proj", "msetmap-index.mx"],
    "ProjectionCacheDirectory" ->
      requiredPath["proj", "msetmap-buckets"],
    "LoadedProjectionOrders" -> Keys[$projectionBucketCache],
    "GAPExecutionQ" -> False
  |>
];

NoncollinearSLGType[name_String] := Module[{},
  If[! ensureBackend[], Return[$Failed]];
  With[{type = noncollinearTypeFromName[name]},
    If[! loadNoncollinearDatabase[type], Return[$Failed]];
    If[
      KeyExistsQ[
        If[type === "Coplanar",
          $coplanarDatabase, $noncoplanarDatabase
        ],
        name
      ],
      type,
      Missing["UnknownSLG", name]
    ]
  ]
];

NoncollinearHighSymmetryK[name_String] := Module[{entry},
  If[! ensureBackend[], Return[$Failed]];
  If[! loadBackendHighSymmetryDatabase[], Return[$Failed]];
  entry = Lookup[$highSymmetryDatabase, name, Missing["UnknownSLG", name]];
  If[MissingQ[entry], entry, DeleteDuplicates @ Flatten[Values[entry], 1]]
];

NoncollinearSLGNames[type_String] := Module[{},
  If[! ensureBackend[], Return[$Failed]];
  Switch[type,
    "Coplanar",
      If[! loadNoncollinearDatabase[type], Return[$Failed]];
      Keys[$coplanarDatabase],
    "Noncoplanar",
      If[! loadNoncollinearDatabase[type], Return[$Failed]];
      Keys[$noncoplanarDatabase],
    _, {}
  ]
];

legacyContext["Single"] := "NoncollinearLegacySingle`";
legacyContext["Double"] := "NoncollinearLegacyDouble`";

loadLegacyDefinitionBundle[] := Module[{bundle, definitions},
  If[AssociationQ[$legacyDefinitionBundle], Return[True]];
  bundle = Quiet @ Check[
    Import[requiredPath["legacy_noncollinear_definitions.mx"]],
    $Failed
  ];
  definitions = If[AssociationQ[bundle],
    Lookup[bundle, "Definitions", Missing[]], Missing[]
  ];
  If[
    ! AssociationQ[bundle] ||
      Lookup[bundle, "FormatVersion", Missing[]] =!= 1 ||
      ! AssociationQ[definitions] ||
      ! AllTrue[
        {"Single", "Double"},
        Function[kind,
          AssociationQ[Lookup[definitions, kind, Missing[]]] &&
          ListQ[Lookup[definitions[kind], "Boxes", Missing[]]] &&
          IntegerQ[Lookup[
            definitions[kind], "ImportPosition", Missing[]
          ]]
        ]
      ],
    Message[LoadNoncollinearCorepBackend::definitions];
    Return[False]
  ];
  $legacyDefinitionBundle = bundle;
  True
];

setLegacyValue[context_String, name_String, value_] := With[
  {symbol = Symbol[context <> name]},
  symbol = value
];

clearLegacyContext[context_String] := Module[{names},
  names = Names[context <> "*"];
  Scan[ToExpression["ClearAll[" <> # <> "]"] &, names];
  Null
];

lookupNoncollinearGroup[name_String] := Lookup[
  If[
    loadNoncollinearDatabase[noncollinearTypeFromName[name]],
    If[
      noncollinearTypeFromName[name] === "Coplanar",
      $coplanarDatabase,
      $noncoplanarDatabase
    ],
    <||>
  ],
  name,
  Missing["UnknownSLG", name]
];

installLegacyGroupLookup[context_String] := Module[{definition, symbol},
  symbol = Symbol[context <> "allslg"];
  ClearAll @@ {symbol};
  definition = context <> "allslg[name_String] := " <>
    "NoncollinearCorep`Private`lookupNoncollinearGroup[name]";
  Block[
    {$Context = context,
     $ContextPath = {context, "NoncollinearCorep`Private`", "System`"}},
    ToExpression[definition]
  ]
];

releaseParsedCell[parsed_] := If[
  Head[parsed] === List,
  ReleaseHold /@ Cases[parsed, _HoldComplete, {1}],
  ReleaseHold[parsed]
];

evaluateLegacyCell[box_, context_String, replaceImportQ_: False] := Module[
  {parsed, sharedSymbol},
  parsed = Block[
    {$Context = context, $ContextPath = {context, "System`"}},
    ToExpression[box, StandardForm, HoldComplete]
  ];
  If[TrueQ[replaceImportQ],
    sharedSymbol = Symbol[context <> "$SharedProjectionMap"];
    parsed = parsed /. HoldPattern[Import[___]] :> sharedSymbol
  ];
  releaseParsedCell[parsed]
];

numericResidual[value_] := Module[{numeric},
  numeric = Quiet @ N[value];
  If[FreeQ[numeric, _?NumericQ], Infinity,
    Max[Append[Abs @ Flatten[numeric], 0]]
  ]
];

finiteFindIntertwiner[delta_, barDelta_] := Module[
  {deltaList, barList, d, len, t, normSquared, n1t, n,
   residual, unitaryResidual},
  deltaList = If[AssociationQ[delta], Values[delta], delta];
  barList = If[AssociationQ[barDelta], Values[barDelta], barDelta];
  If[! ListQ[deltaList] || deltaList === {} ||
      Length[deltaList] =!= Length[barList], Return[$Failed]];
  d = Length[First[deltaList]];
  If[d == 1, Return[{{1}}]];
  len = Length[deltaList];
  t = SelectFirst[
    Range[d],
    Function[index,
      normSquared = FullSimplify[
        d/len Total[
          Conjugate[deltaList[[All, 1, 1]]] barList[[All, index, index]]
        ]
      ];
      TrueQ[Abs[Quiet @ N[normSquared]] > 10^-8]
    ],
    Missing["NoNonzeroEntry"]
  ];
  If[MissingQ[t], Return[$Failed]];
  normSquared = FullSimplify[
    d/len Total[
      Conjugate[deltaList[[All, 1, 1]]] barList[[All, t, t]]
    ]
  ];
  n1t = FullSimplify[Sqrt[normSquared]];
  n = FullSimplify @ Table[
    d/(len Conjugate[n1t]) Total[
      Conjugate[deltaList[[All, 1, l]]] barList[[All, t, j]]
    ],
    {l, d}, {j, d}
  ];
  residual = Max @ Append[
    MapThread[numericResidual[#1.n - n.#2] &, {deltaList, barList}], 0
  ];
  unitaryResidual = numericResidual[
    n.ConjugateTranspose[n] - IdentityMatrix[d]
  ];
  If[residual < 10^-7 && unitaryResidual < 10^-7, n, $Failed]
];

installDefiniteIntertwiner[context_String] := Module[{definition},
  definition = context <>
    "findMatrixN[delta_,barDelta_] := " <>
    "NoncollinearCorep`Private`finiteFindIntertwiner[delta,barDelta]";
  Block[
    {$Context = context,
     $ContextPath = {context, "NoncollinearCorep`Private`", "System`"}},
    ToExpression[definition]
  ];
];

initializeLegacy[kind_String] := Module[
  {loadedSymbol, context, definition, boxes, importPosition},
  If[! MemberQ[{"Single", "Double"}, kind], Return[$Failed]];
  loadedSymbol = If[kind === "Single", $singleLegacyLoaded,
    $doubleLegacyLoaded];
  If[TrueQ[loadedSymbol], Return[True]];
  If[! loadLegacyDefinitionBundle[], Return[$Failed]];
  context = legacyContext[kind];
  definition = $legacyDefinitionBundle["Definitions"][kind];
  boxes = definition["Boxes"];
  importPosition = definition["ImportPosition"];
  clearLegacyContext[context];
  setLegacyValue[context, "dir", $dataDirectory];
  installLegacyGroupLookup[context];
  setLegacyValue[context, "$SharedProjectionMap", <||>];
  Quiet[
    MapIndexed[
      evaluateLegacyCell[
        #1, context, First[#2] === importPosition
      ] &,
      boxes
    ],
    {General::shdw}
  ];
  installDefiniteIntertwiner[context];
  installLegacyCachedProjectionLookup[context];
  If[kind === "Single", $singleLegacyLoaded = True,
    $doubleLegacyLoaded = True];
  True
];

legacyK[k_List, kind_String] := Module[{context = legacyContext[kind]},
  k /. symbol_Symbol :> Switch[
    SymbolName[Unevaluated[symbol]],
    "q1", Symbol[context <> "q1"],
    "q2", Symbol[context <> "q2"],
    _, symbol
  ]
];

cacheKey[name_String, k_List, kind_String] :=
  {kind, name, ToString[Unevaluated[k], InputForm]};

ComputeNoncollinearCorepresentations::kind =
  "Value kind must be Single or Double, not `1`.";
ComputeNoncollinearCorepresentations::slg =
  "SLG `1` is absent from both the coplanar and noncoplanar databases.";
ComputeNoncollinearCorepresentations::failed =
  "The cached finite-group calculation failed for `1` at k=`2` (`3`).";
ComputeNoncollinearCorepresentationsWithGAP::failed =
  "The forced GAP finite-group calculation failed for `1` at k=`2` (`3`).";
ComputeNoncollinearCorepresentationsWithGAP::compare =
  "The regenerated GAP projection representation disagrees with the packaged cache for at least one descriptor.";

ComputeNoncollinearCorepresentations[name_String, k_List,
    kind_String: "Single"] := Module[
  {key, context, function, value, category},
  If[! MemberQ[{"Single", "Double"}, kind],
    Message[ComputeNoncollinearCorepresentations::kind, kind];
    Return[$Failed]
  ];
  If[! ensureBackend[], Return[$Failed]];
  category = NoncollinearSLGType[name];
  If[MissingQ[category],
    Message[ComputeNoncollinearCorepresentations::slg, name];
    Return[$Failed]
  ];
  key = cacheKey[name, k, kind];
  If[KeyExistsQ[$resultCache, key], Return[$resultCache[key]]];
  If[initializeLegacy[kind] =!= True, Return[$Failed]];
  context = legacyContext[kind];
  function = Symbol[context <> "lsgcorep"];
  value = CheckAbort[
    Quiet @ Check[
      function[name, legacyK[k, kind]],
      $Failed
    ],
    $Failed
  ];
  If[! AssociationQ[value],
    Message[ComputeNoncollinearCorepresentations::failed, name, k, kind];
    Return[$Failed]
  ];
  value = Join[value, <|
    "SLG" -> name,
    "k" -> k,
    "ValueKind" -> kind,
    "MagneticType" -> category,
    "ProjectionSource" -> requiredPath["proj", "msetmap-index.mx"],
    "ProjectionStorage" -> "OrderPartitionedCache",
    "GAPExecutedQ" -> False
  |>];
  $resultCache[key] = value;
  value
];

forcedGAPProjectionEntry[descriptor_] := Module[{run, entry},
  If[KeyExistsQ[$forcedGAPEntries, descriptor],
    Return[$forcedGAPEntries[descriptor]]
  ];
  run = SpinLayerGAPBackend`RunGAPProjectiveRepresentations[
    {descriptor},
    "GAPExecutable" ->
      Lookup[$forcedGAPConfiguration, "GAPExecutable", Automatic],
    "GAPImplementation" ->
      Lookup[$forcedGAPConfiguration, "GAPImplementation", "Optimized"],
    "TimeConstraint" ->
      Lookup[$forcedGAPConfiguration, "TimeConstraint", Infinity],
    "KeepTemporaryFiles" ->
      Lookup[$forcedGAPConfiguration, "KeepTemporaryFiles", False],
    "ProgressReporting" ->
      Lookup[$forcedGAPConfiguration, "ProgressReporting", True]
  ];
  If[run === $Failed, Return[Missing["GAPProjectionFailure"]]];
  AppendTo[$forcedGAPReports, run["Report"]];
  entry = run["Entries"][descriptor];
  $forcedGAPEntries[descriptor] = entry;
  entry
];

clearLegacySymbol[context_String, name_String] := Block[
  {$Context = context, $ContextPath = {context, "System`"}},
  ToExpression["ClearAll[" <> context <> name <> "]"]
];

installLegacyCachedProjectionLookup[context_String] := Module[{definition},
  clearLegacySymbol[context, "msetmap"];
  definition = context <> "msetmap[key_] := " <>
    "NoncollinearCorep`Private`cachedProjectionEntry[key]";
  Block[
    {$Context = context,
     $ContextPath = {context, "NoncollinearCorep`Private`", "System`"}},
    ToExpression[definition]
  ]
];

installLegacyForcedProjectionLookup[context_String] := Module[{definition},
  clearLegacySymbol[context, "msetmap"];
  definition = context <> "msetmap[key_] := " <>
    "NoncollinearCorep`Private`forcedGAPProjectionEntry[key]";
  Block[
    {$Context = context,
     $ContextPath = {context, "NoncollinearCorep`Private`", "System`"}},
    ToExpression[definition]
  ]
];

restoreLegacyCachedProjectionLookup[context_String] :=
  installLegacyCachedProjectionLookup[context];

Options[ComputeNoncollinearCorepresentationsWithGAP] = {
  "GAPExecutable" -> Automatic,
  "GAPImplementation" -> "Optimized",
  "TimeConstraint" -> Infinity,
  "KeepTemporaryFiles" -> False,
  "ProgressReporting" -> True,
  "VerifyAgainstCache" -> True,
  "Tolerance" -> 10^-8
};

ComputeNoncollinearCorepresentationsWithGAP[
    name_String, k_List, kind_String: "Single",
    OptionsPattern[]] := Module[
  {context, function, value, category, comparisons, verifyQ,
   tolerance, agreementQ},
  If[! MemberQ[{"Single", "Double"}, kind],
    Message[ComputeNoncollinearCorepresentations::kind, kind];
    Return[$Failed]
  ];
  If[! ensureBackend[], Return[$Failed]];
  category = NoncollinearSLGType[name];
  If[MissingQ[category],
    Message[ComputeNoncollinearCorepresentations::slg, name];
    Return[$Failed]
  ];
  If[initializeLegacy[kind] =!= True, Return[$Failed]];
  context = legacyContext[kind];
  function = Symbol[context <> "lsgcorep"];
  $forcedGAPEntries = <||>;
  $forcedGAPReports = {};
  $forcedGAPConfiguration = <|
    "GAPExecutable" -> OptionValue["GAPExecutable"],
    "GAPImplementation" -> OptionValue["GAPImplementation"],
    "TimeConstraint" -> OptionValue["TimeConstraint"],
    "KeepTemporaryFiles" -> OptionValue["KeepTemporaryFiles"],
    "ProgressReporting" -> OptionValue["ProgressReporting"]
  |>;
  installLegacyForcedProjectionLookup[context];
  value = CheckAbort[
    Check[
      function[name, legacyK[k, kind]],
      $Failed
    ],
    $Failed
  ];
  restoreLegacyCachedProjectionLookup[context];
  If[! AssociationQ[value],
    Message[
      ComputeNoncollinearCorepresentationsWithGAP::failed,
      name, k, kind
    ];
    Return[$Failed]
  ];
  tolerance = OptionValue["Tolerance"];
  comparisons = Association @ KeyValueMap[
    Function[{descriptor, generated},
      With[{reference = cachedProjectionEntry[descriptor]},
        descriptor -> If[
          MissingQ[reference],
          <|
            "EquivalentQ" -> Missing["NoCachedReference"],
            "DirectMatrixAgreementQ" -> Missing["NoCachedReference"]
          |>,
          SpinLayerGAPBackend`CompareGAPProjectionEntries[
            generated, reference,
            "Tolerance" -> tolerance
          ]
        ]
      ]
    ],
    $forcedGAPEntries
  ];
  verifyQ = TrueQ[OptionValue["VerifyAgainstCache"]];
  agreementQ = AllTrue[
    Values[comparisons],
    TrueQ[Lookup[#, "EquivalentQ", False]] &
  ];
  If[verifyQ && ! agreementQ,
    Message[ComputeNoncollinearCorepresentationsWithGAP::compare];
    Return[$Failed]
  ];
  Join[value, <|
    "SLG" -> name,
    "k" -> k,
    "ValueKind" -> kind,
    "MagneticType" -> category,
    "ProjectionSource" -> "GAP",
    "GAPImplementation" -> OptionValue["GAPImplementation"],
    "GAPExecutedQ" -> True,
    "GAPDescriptorCount" -> Length[$forcedGAPEntries],
    "GAPRunReports" -> $forcedGAPReports,
    "GAPCacheComparison" -> comparisons,
    "GAPCacheAgreementQ" -> agreementQ
  |>]
];

ClearNoncollinearCorepCache[] := (
  $resultCache = <||>;
  $tableDataCache = <||>;
  $projectionBucketCache = <||>;
  $projectionBucketLRU = {};
  Null
);

NoncollinearCorepCacheInformation[] := <|
  "EntryCount" -> Length[$resultCache],
  "Keys" -> Keys[$resultCache],
  "TableDataEntryCount" -> Length[$tableDataCache],
  "TableDataMaxEntryCount" -> $maxTableDataCacheEntries,
  "LoadedProjectionOrders" -> Keys[$projectionBucketCache],
  "LoadedProjectionBucketCount" -> Length[$projectionBucketCache],
  "ProjectionBucketMaxEntryCount" -> $maxProjectionBucketCacheEntries
|>;

operationSpinMatrix[operation_, "Single"] := operation[[1]];
operationSpinMatrix[operation_, "Double"] := operation[[1, 1]];

antiSpinQ[spin_] := TrueQ[Chop[N[Det[spin]]] < 0];

operationColumn[index_, operation_, source_, kind_] := Module[
  {spinRaw, anti},
  spinRaw = operationSpinMatrix[operation, kind];
  anti = antiSpinQ[spinRaw];
  <|
    "Index" -> index,
    "BaseIndex" -> index,
    "BarredQ" -> False,
    "Operation" -> operation,
    "Source" -> source,
    "SpinMatrixRaw" -> spinRaw,
    "SpinMatrix" -> If[anti, -spinRaw, spinRaw],
    "SpaceMatrix" -> operation[[2]],
    "Translation" -> operation[[3]],
    "AntiunitaryQ" -> anti,
    "AntiLabel" -> If[anti, "anti", ""]
  |>
];

physicalOperationKey[column_Association] := {
  Chop @ N[column["SpinMatrixRaw"]],
  column["SpaceMatrix"],
  column["Translation"],
  column["AntiunitaryQ"]
};

annotateDoubleColumns[columns_List] := Flatten @ MapIndexed[
  Function[{pair, groupPosition},
    MapIndexed[
      Join[
        #1,
        <|
          "BaseIndex" -> First[groupPosition],
          "BarredQ" -> (First[#2] > 1)
        |>
      ] &,
      pair
    ]
  ],
  GatherBy[columns, physicalOperationKey]
];

caseLabel[value_] := Which[
  value === "x", "-",
  TrueQ[Chop[N[value] - 1] == 0], "a",
  TrueQ[Chop[N[value] + 1] == 0], "b",
  TrueQ[Chop[N[value]] == 0], "c",
  True, value
];

Options[NoncollinearCorepresentationTableData] = {
  "ExpandDoubleGroup" -> True
};

noncollinearTableDataCacheKey[result_Association, expandDoubleGroup_] := {
  result["ValueKind"],
  result["SLG"],
  ToString[InputForm[result["k"]]],
  TrueQ[expandDoubleGroup]
};

storeNoncollinearTableData[cacheKey_, data_] := Module[{},
  If[Length[$tableDataCache] >= $maxTableDataCacheEntries,
    KeyDropFrom[$tableDataCache, First[Keys[$tableDataCache]]]
  ];
  $tableDataCache[cacheKey] = data
];

NoncollinearCorepresentationTableData[result_Association,
    OptionsPattern[]] := Module[
  {cacheKey, kind, unitaryRules, antiRules, columns, coreps, types, rows,
   unitaryMatrices, antiMatrices, entries, firstMatrix, rawColumns,
   annotatedColumns, expandDoubleQ, physicalOperationCount, data},
  cacheKey = noncollinearTableDataCacheKey[
    result, OptionValue["ExpandDoubleGroup"]
  ];
  If[KeyExistsQ[$tableDataCache, cacheKey],
    Return[$tableDataCache[cacheKey]]
  ];
  kind = result["ValueKind"];
  unitaryRules = SortBy[Normal[result["op"]], First];
  antiRules = SortBy[Normal[result["aop"]], First];
  rawColumns = Join[
    operationColumn[First[#], Last[#], "Unitary", kind] & /@ unitaryRules,
    operationColumn[First[#], Last[#], "Antiunitary", kind] & /@ antiRules
  ];
  annotatedColumns = If[kind === "Double",
    annotateDoubleColumns[rawColumns],
    MapIndexed[
      Join[#1, <|"BaseIndex" -> First[#2], "BarredQ" -> False|>] &,
      rawColumns
    ]
  ];
  physicalOperationCount = Count[
    annotatedColumns, column_ /; ! TrueQ[column["BarredQ"]]
  ];
  expandDoubleQ = kind === "Double" &&
    TrueQ[OptionValue["ExpandDoubleGroup"]];
  columns = If[
    kind === "Double" && ! expandDoubleQ,
    Select[annotatedColumns, ! TrueQ[#BarredQ] &],
    annotatedColumns
  ];
  coreps = result["corep"];
  types = result["type"];
  rows = MapIndexed[
    Function[{repIndex, position},
      unitaryMatrices = coreps[repIndex][[1]];
      antiMatrices = coreps[repIndex][[2]];
      entries = Map[
        Function[column,
          <|
            "OperationIndex" -> column["Index"],
            "BaseIndex" -> column["BaseIndex"],
            "BarredQ" -> column["BarredQ"],
            "Matrix" -> If[
              column["Source"] === "Unitary",
              unitaryMatrices[column["Index"]],
              antiMatrices[column["Index"]]
            ],
            "AntiunitaryQ" -> column["AntiunitaryQ"]
          |>
        ],
        columns
      ];
      firstMatrix = First[entries]["Matrix"];
      <|
        "RowNo" -> First[position],
        "RepresentationIndex" -> repIndex,
        "Case" -> caseLabel[types[repIndex]],
        "Indicator" -> types[repIndex],
        "Dimension" -> Length[firstMatrix],
        "Entries" -> entries
      |>
    ],
    Keys[coreps]
  ];
  data = <|
    "SLG" -> result["SLG"],
    "k" -> result["k"],
    "MagneticType" -> result["MagneticType"],
    "ValueKind" -> kind,
    "DoubleGroupExpandedQ" -> expandDoubleQ,
    "PhysicalOperationCount" -> physicalOperationCount,
    "DisplayedOperationCount" -> Length[columns],
    "OperationColumns" -> columns,
    "Rows" -> rows
  |>;
  storeNoncollinearTableData[cacheKey, data];
  data
];

noncollinearOperationName[column_Association] := Module[{label},
  label = Subscript[Style["g", Italic], column["BaseIndex"]];
  If[TrueQ[column["BarredQ"]], Overscript[label, "_"], label]
];

noncollinearCaseColor[case_] := Switch[
  case,
  "a", Lighter[Green, .91],
  "b", Lighter[Blue, .91],
  "c", Lighter[Orange, .89],
  _, Lighter[Gray, .9]
];

Options[NoncollinearCorepresentationGrid] = {
  "DetailedOperationHeaders" -> True,
  "ExpandDoubleGroup" -> True
};

NoncollinearCorepresentationGrid[result_Association,
    OptionsPattern[]] := Module[
  {data, columns, metadataHeaders, metadataCount, spans, headerRows,
   headerCount, body, rowBackgrounds, headerBackgrounds},
  data = NoncollinearCorepresentationTableData[
    result,
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
  ];
  columns = data["OperationColumns"];
  metadataHeaders = {
    Style["No.", Bold], Style["corep", Bold],
    Style["case", Bold], Style["dim", Bold]
  };
  metadataCount = Length[metadataHeaders];
  spans = ConstantArray[SpanFromLeft, metadataCount - 1];
  headerRows = If[TrueQ[OptionValue["DetailedOperationHeaders"]],
    {
      Join[{Style["Index", Bold]}, spans,
        Style[#1["Index"], Bold] & /@ columns],
      Join[{Style["Element", Bold]}, spans,
        Style[noncollinearOperationName[#1], Bold, 14] & /@ columns],
      Join[{Style["spin S", Bold]}, spans,
        MatrixForm[#1["SpinMatrix"]] & /@ columns],
      Join[{Style["space R", Bold]}, spans,
        MatrixForm[#1["SpaceMatrix"]] & /@ columns],
      Join[{Style["t", Bold]}, spans,
        #1["Translation"] & /@ columns],
      Join[{Style["anti", Bold]}, spans,
        If[#1["AntiunitaryQ"], Style["anti", Red, Bold], ""] & /@ columns],
      Join[metadataHeaders,
        Style[noncollinearOperationName[#1], Bold] & /@ columns]
    },
    {Join[metadataHeaders,
      Style[noncollinearOperationName[#1], Bold] & /@ columns]}
  ];
  headerCount = Length[headerRows];
  body = Map[
    Function[row,
      Join[
        {
          row["RowNo"],
          Subscript[Style["D", Italic], row["RepresentationIndex"]],
          row["Case"],
          row["Dimension"]
        },
        MatrixForm[#1["Matrix"]] & /@ row["Entries"]
      ]
    ],
    data["Rows"]
  ];
  rowBackgrounds = MapIndexed[
    (First[#2] + headerCount) -> noncollinearCaseColor[#1["Case"]] &,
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
    Background -> {None, Join[headerBackgrounds, rowBackgrounds]},
    Dividers -> {All, All},
    ItemSize -> All
  ]
];

NoncollinearCorepresentationGrid[name_String, k_List, kind_String: "Single",
    OptionsPattern[]] := Module[{result},
  result = ComputeNoncollinearCorepresentations[name, k, kind];
  If[result === $Failed, Return[$Failed]];
  NoncollinearCorepresentationGrid[
    result,
    "DetailedOperationHeaders" -> OptionValue["DetailedOperationHeaders"],
    "ExpandDoubleGroup" -> OptionValue["ExpandDoubleGroup"]
  ]
];

Options[VerifyNoncollinearCorepresentationAlgebra] = {
  "Tolerance" -> 10^-7
};

VerifyNoncollinearCorepresentationAlgebra[result_Association,
    OptionsPattern[]] := Module[
  {kind, context, function, raw, reports, tolerance, categories,
   allResiduals, unitaryCount, antiCount, representationCount},
  kind = result["ValueKind"];
  If[initializeLegacy[kind] =!= True, Return[$Failed]];
  context = legacyContext[kind];
  function = Symbol[context <> "check"];
  raw = Quiet @ function[result, legacyK[result["k"], kind]];
  tolerance = OptionValue["Tolerance"];
  categories = {"OO", "OA", "AO", "AA"};
  reports = Association @ Map[
    Function[rule,
      First[rule] -> Association @ MapThread[
        Function[{category, residuals},
          category -> <|
            "Residuals" -> residuals,
            "MaxResidual" -> numericResidual[residuals],
            "PassQ" -> numericResidual[residuals] < tolerance
          |>
        ],
        {categories, Last[rule]}
      ]
    ],
    raw
  ];
  allResiduals = Cases[
    reports, Rule["MaxResidual", value_] :> value, Infinity
  ];
  unitaryCount = Length[result["op"]];
  antiCount = Length[result["aop"]];
  representationCount = Length[result["corep"]];
  <|
    "PassQ" -> AllTrue[allResiduals, # < tolerance &],
    "MaxResidual" -> Max[Append[allResiduals, 0]],
    "RepresentationCount" -> representationCount,
    "OperationCount" -> unitaryCount + antiCount,
    "PairCount" -> representationCount (unitaryCount + antiCount)^2,
    "CategoryPairCounts" -> <|
      "OO" -> representationCount unitaryCount^2,
      "OA" -> representationCount unitaryCount antiCount,
      "AO" -> representationCount antiCount unitaryCount,
      "AA" -> representationCount antiCount^2
    |>,
    "Representations" -> reports,
    "IntertwinerMethod" -> "Appendix A, Eqs. (A.3)-(A.5)",
    "GAPExecutedQ" -> False
  |>
];

End[];
EndPackage[];
