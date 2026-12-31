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

If[! ValueQ[SpinLayerGroupData`$catalogues],
  Get[FileNameJoin[{DirectoryName[$InputFileName], "group_data.wl"}]]
];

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
$defaultDataDirectory = ExpandFileName @ FileNameJoin[{
  DirectoryName[$InputFileName], "..", "..", "Resources", "Data"
}];
$projectionIndex = Missing["NotLoaded"];
$projectionBucketCache = <||>;
$projectionBucketLRU = {};
$maxProjectionBucketCacheEntries = 4;
$legacyDefinitionBundle = Missing["NotLoaded"];
$resultCache = <||>;
$tableDataCache = <||>;
$maxTableDataCacheEntries = 16;
$projectionLookup = cachedProjectionEntry;

LoadNoncollinearCorepBackend::dir =
  "Required file `1` does not exist under `2`.";
LoadNoncollinearCorepBackend::cache =
  "The order-partitioned projection-cache index could not be loaded.";
LoadNoncollinearCorepBackend::definitions =
  "The pre-extracted legacy definition bundle could not be loaded.";
LoadNoncollinearCorepBackend::bucket =
  "Projection-cache bucket `1` could not be loaded from `2`.";

requiredPath[parts__String] := FileNameJoin[{$dataDirectory, parts}];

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
  {directory, required, missing, index},
  directory = ExpandFileName @ Replace[dataDir, Automatic -> $defaultDataDirectory];
  If[TrueQ[$backendLoaded] && directory === $dataDirectory,
    Return[If[TrueQ[detailedSummary],
      NoncollinearDatabaseSummary[], backendLoadResult[]
    ]]
  ];
  required = Join[
    SpinLayerGroupData`cataloguePath[directory, #] & /@
      {"Coplanar", "Noncoplanar", "HighSymmetryK"},
    {FileNameJoin[{directory, "proj", "msetmap-index.mx"}],
     FileNameJoin[{directory, "legacy_noncollinear_definitions.mx"}]}
  ];
  missing = SelectFirst[required, ! FileExistsQ[#] &];
  If[! MissingQ[missing],
    Message[LoadNoncollinearCorepBackend::dir, missing, directory];
    Return[$Failed]
  ];
  index = Import[required[[4]]];
  If[! AssociationQ[index] || index["FormatVersion"] =!= 1 ||
      ! AssociationQ[index["Orders"]],
    Message[LoadNoncollinearCorepBackend::cache]; Return[$Failed]
  ];
  (* Do not invalidate a working backend on a failed directory change. *)
  $dataDirectory = directory;
  $projectionIndex = index;
  ClearNoncollinearCorepCache[];
  $legacyDefinitionBundle = Missing["NotLoaded"];
  $backendLoaded = True;
  $singleLegacyLoaded = False;
  $doubleLegacyLoaded = False;
  If[TrueQ[detailedSummary],
    NoncollinearDatabaseSummary[], backendLoadResult[]
  ]
];

ensureBackend[] := If[
  TrueQ[$backendLoaded], True,
  LoadNoncollinearCorepBackend[Automatic, False] =!= $Failed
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

groupDatabase[type_String] :=
  SpinLayerGroupData`catalogue[$dataDirectory, type];

noncollinearTypeFromName[name_String] := If[
  StringContainsQ[name, ".P."], "Coplanar", "Noncoplanar"
];

NoncollinearDatabaseSummary[] := Module[{coplanar, noncoplanar, hsp},
  If[! TrueQ[$backendLoaded], Return[Missing["BackendNotLoaded"]]];
  coplanar = groupDatabase["Coplanar"];
  noncoplanar = groupDatabase["Noncoplanar"];
  hsp = groupDatabase["HighSymmetryK"];
  If[! AllTrue[{coplanar, noncoplanar, hsp}, AssociationQ], Return[$Failed]];
  <|
    "CoplanarSLGCount" -> Length[coplanar],
    "CoplanarIkAtMost8Count" -> Count[Keys[coplanar], name_ /; spinIndex[name] <= 8],
    "NoncoplanarSLGCount" -> Length[noncoplanar],
    "NoncoplanarIkAtMost8Count" -> Count[Keys[noncoplanar], name_ /; spinIndex[name] <= 8],
    "HighSymmetrySLGCount" -> Length[hsp],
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

NoncollinearSLGType[name_String] := Module[{type, group},
  If[! ensureBackend[], Return[$Failed]];
  type = noncollinearTypeFromName[name];
  group = lookupNoncollinearGroup[name, type];
  If[AssociationQ[group], type, group]
];

NoncollinearHighSymmetryK[name_String] := If[ensureBackend[],
  SpinLayerGroupData`highSymmetryK[$dataDirectory, name], $Failed
];

NoncollinearSLGNames[type_String] := Module[{db},
  If[! ensureBackend[], Return[$Failed]];
  If[! MemberQ[{"Coplanar", "Noncoplanar"}, type], Return[{}]];
  db = groupDatabase[type];
  If[AssociationQ[db], Keys[db], $Failed]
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

lookupNoncollinearGroup[name_String, type_String] := Module[{db = groupDatabase[type]},
  If[db === $Failed, $Failed, Lookup[db, name, Missing["UnknownSLG", name]]]
];

lookupNoncollinearGroup[name_String] :=
  lookupNoncollinearGroup[name, noncollinearTypeFromName[name]];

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
  (* The original Single notebook resamples the entire corep after it has
     restored exp(-2 Pi I k.t). Drop just this last assignment, before
     cocht is formed. Keep the little-group sampling and Wigner logic. *)
  If[context === legacyContext["Single"],
    parsed = parsed /. HoldPattern[Set[NoncollinearLegacySingle`corep,
      ReplaceAll[NoncollinearLegacySingle`corep, {
        NoncollinearLegacySingle`q1 -> NoncollinearLegacySingle`q1num,
        NoncollinearLegacySingle`q2 -> NoncollinearLegacySingle`q2num
      }]]] :> Null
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
  (* SelectFirst leaves normSquared at the successful pivot. *)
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

kParameters[k_List] := DeleteDuplicates @ Cases[k,
  s_Symbol /; MemberQ[{"q1", "q2"}, SymbolName[s]], Infinity
];

(* Preserve the caller's actual symbols, including their contexts. Never
   replace rational constants: a literal 1/17 or 1/19 can be physical. *)
legacyCorep[function_, name_String, k_List, kind_String] := Module[
  {parameters = kParameters[k], value},
  value = function[name, legacyK[k, kind]];
  If[parameters === {}, value,
    value /. Thread[legacyK[parameters, kind] -> parameters]
  ]
];

cacheKey[name_String, k_List, kind_String] := {kind, name, k};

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
  {key, value},
  key = cacheKey[name, k, kind];
  If[KeyExistsQ[$resultCache, key], Return[$resultCache[key]]];
  value = computeFiniteCorep[name, k, kind, False];
  If[value === $Failed, Return[$Failed]];
  value = Join[value, <|
    "ProjectionSource" -> requiredPath["proj", "msetmap-index.mx"],
    "ProjectionStorage" -> "OrderPartitionedCache",
    "GAPExecutedQ" -> False
  |>];
  $resultCache[key] = value;
  value
];

(* Both projection sources run exactly the same little-group calculation.
   Block limits the forced lookup and its temporary entries to one call. *)
computeFiniteCorep[name_, k_, kind_, forced_] := Module[
  {category, function, value},
  If[! MemberQ[{"Single", "Double"}, kind],
    Message[ComputeNoncollinearCorepresentations::kind, kind]; Return[$Failed]
  ];
  category = NoncollinearSLGType[name];
  If[category === $Failed, Return[$Failed]];
  If[MissingQ[category],
    Message[ComputeNoncollinearCorepresentations::slg, name]; Return[$Failed]
  ];
  If[initializeLegacy[kind] =!= True, Return[$Failed]];
  function = Symbol[legacyContext[kind] <> "lsgcorep"];
  value = CheckAbort[If[forced,
    Check[legacyCorep[function, name, k, kind], $Failed],
    Quiet @ Check[legacyCorep[function, name, k, kind], $Failed]
  ], $Failed];
  If[! AssociationQ[value],
    If[forced,
      Message[ComputeNoncollinearCorepresentationsWithGAP::failed, name, k, kind],
      Message[ComputeNoncollinearCorepresentations::failed, name, k, kind]
    ];
    Return[$Failed]
  ];
  Join[value, <|"SLG" -> name, "k" -> k, "ValueKind" -> kind,
    "MagneticType" -> category|>]
];

forcedGAPProjectionEntry[descriptor_] := Module[{run, entry},
  If[KeyExistsQ[$forcedGAPEntries, descriptor],
    Return[$forcedGAPEntries[descriptor]]
  ];
  run = SpinLayerGAPBackend`RunGAPProjectiveRepresentations[
    {descriptor}, Sequence @@ $forcedGAPConfiguration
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
    "NoncollinearCorep`Private`$projectionLookup[key]";
  Block[
    {$Context = context,
     $ContextPath = {context, "NoncollinearCorep`Private`", "System`"}},
    ToExpression[definition]
  ]
];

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
    OptionsPattern[]] := Block[
  {$projectionLookup = forcedGAPProjectionEntry, $forcedGAPEntries = <||>,
   $forcedGAPReports = {}, $forcedGAPConfiguration, value, report},
  $forcedGAPConfiguration = {
    "GAPExecutable" -> OptionValue["GAPExecutable"],
    "GAPImplementation" -> OptionValue["GAPImplementation"],
    "TimeConstraint" -> OptionValue["TimeConstraint"],
    "KeepTemporaryFiles" -> OptionValue["KeepTemporaryFiles"],
    "ProgressReporting" -> OptionValue["ProgressReporting"]
  };
  value = computeFiniteCorep[name, k, kind, True];
  If[value === $Failed, Return[$Failed]];
  report = SpinLayerGAPBackend`GAPCacheReport[
    $forcedGAPEntries, cachedProjectionEntry, OptionValue["VerifyAgainstCache"],
    OptionValue["Tolerance"]
  ];
  If[report["GAPCacheAgreementQ"] === False,
    Message[ComputeNoncollinearCorepresentationsWithGAP::compare];
    Return[$Failed]
  ];
  Join[value, <|
    "ProjectionSource" -> "GAP",
    "GAPImplementation" -> OptionValue["GAPImplementation"],
    "GAPExecutedQ" -> True,
    "GAPDescriptorCount" -> Length[$forcedGAPEntries],
    "GAPRunReports" -> $forcedGAPReports
  |>, report]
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
  result["k"],
  Hash[KeyTake[result, {"op", "aop", "type", "corep"}]],
  result["ValueKind"] === "Double" && TrueQ[expandDoubleGroup]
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
      antiMatrices = If[antiRules === {}, <||>, coreps[repIndex][[2]]];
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
  {kind, context, function, raw, reports, tolerance, categories, sample,
   allResiduals, unitaryCount, antiCount, representationCount},
  kind = result["ValueKind"];
  If[initializeLegacy[kind] =!= True, Return[$Failed]];
  context = legacyContext[kind];
  function = Symbol[context <> "check"];
  (* The legacy check samples k. Evaluate parameterized matrices at the
     same point, without changing the symbolic result returned to users. *)
  sample = Map[
    Function[s, s -> If[SymbolName[s] === "q1", 1/17, 1/19]],
    kParameters[result["k"]]
  ];
  raw = Quiet @ function[result /. sample, result["k"] /. sample];
  tolerance = OptionValue["Tolerance"];
  categories = {"OO", "OA", "AO", "AA"};
  unitaryCount = Length[result["op"]];
  antiCount = Length[result["aop"]];
  representationCount = Length[result["corep"]];
  If[! MatchQ[raw, {(_Rule)..}] ||
      (First /@ raw) =!= Keys[result["corep"]] ||
      ! AllTrue[Last /@ raw, MatchQ[#, {_List, _List, _List, _List}] &],
    Return[$Failed]
  ];
  reports = Association @ Map[
    Function[rule,
      First[rule] -> Association @ MapThread[
        Function[{category, residuals}, Module[{maximum},
          maximum = Which[
            residuals === {} && category =!= "OO" && antiCount == 0, 0,
            residuals === {} || ! VectorQ[residuals, NumericQ], Infinity,
            True, numericResidual[residuals]
          ];
          category -> <|
            "Residuals" -> residuals,
            "MaxResidual" -> maximum,
            "PassQ" -> TrueQ[maximum < tolerance]
          |>
        ]],
        {categories, Last[rule]}
      ]
    ],
    raw
  ];
  allResiduals = Flatten[Lookup[Values[#], "MaxResidual"] & /@ Values[reports]];
  <|
    "PassQ" -> Length[allResiduals] == 4 representationCount &&
      AllTrue[allResiduals, TrueQ[# < tolerance] &],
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
    "IntertwinerMethod" -> Lookup[result, "IntertwinerMethod", "Appendix A, Eqs. (A.3)-(A.5)"],
    "GAPExecutedQ" -> False
  |>
];

End[];
EndPackage[];
