(* ::Package:: *)

(*
  Explicit GAP projection-representation backend.

  This backend is never used implicitly.  It writes one temporary GAP input,
  starts GAP once for a batch of descriptors, parses the returned exact
  cyclotomic matrices, and removes the temporary files unless requested
  otherwise.  Packaged MX caches are neither changed nor overwritten.
*)

BeginPackage["SpinLayerGAPBackend`"];

GAPProjectionEnvironment::usage =
  "GAPProjectionEnvironment[] reports the GAP executable, version, required package availability, and bundled projection script.";

RunGAPProjectiveRepresentations::usage =
  "RunGAPProjectiveRepresentations[descriptors] forcibly calculates the supplied finite projective-representation descriptors with GAP and returns <|\"Entries\"->association,\"Report\"->association|>.";

CompareGAPProjectionEntries::usage =
  "CompareGAPProjectionEntries[generated,reference] compares consistency flags, characters, and matrices while ignoring the bookkeeping value in entry position 1.";

GAPCacheReport::usage =
  "GAPCacheReport[entries,lookup,verify,tolerance] compares generated descriptors with cached references, or skips all lookups when verify is False.";

ResolveGAPExecutable::usage =
  "ResolveGAPExecutable[requested] returns the resolved absolute GAP executable path, or $Failed when GAP cannot be found.";

Begin["`Private`"];

$gapLegacyHelperFile = FileNameJoin[{
  DirectoryName[$InputFileName], "gap", "GapProjFunction.g"
}];
$gapOptimizedHelperFile = FileNameJoin[{
  DirectoryName[$InputFileName], "gap",
  "GapProjFunctionOptimized.g"
}];

RunGAPProjectiveRepresentations::gap =
  "No usable GAP executable was found. Set \"GAPExecutable\" to its absolute path.";
RunGAPProjectiveRepresentations::helper =
  "The bundled GAP helper file `1` is missing.";
RunGAPProjectiveRepresentations::implementation =
  "GAPImplementation `1` must be Optimized or Legacy.";
RunGAPProjectiveRepresentations::descriptor =
  "At least one supplied projective descriptor is malformed.";
RunGAPProjectiveRepresentations::failed =
  "GAP exited with code `1`; temporary directory: `2`.";
RunGAPProjectiveRepresentations::timeout =
  "GAP exceeded the time constraint `1`; temporary directory: `2`.";
RunGAPProjectiveRepresentations::parse =
  "The GAP output could not be parsed into `1` projection entries.";

Options[GAPProjectionEnvironment] = {
  "GAPExecutable" -> Automatic,
  "GAPImplementation" -> "Optimized"
};

Options[RunGAPProjectiveRepresentations] = {
  "GAPExecutable" -> Automatic,
  "GAPImplementation" -> "Optimized",
  "TimeConstraint" -> Infinity,
  "KeepTemporaryFiles" -> False,
  "ProgressReporting" -> True
};

pathSeparator[] := If[$OperatingSystem === "Windows", ";", ":"];

resolveGAPExecutable[requested_] := Module[{candidates},
  If[StringQ[requested] && FileExistsQ[requested],
    Return[ExpandFileName[requested]]
  ];
  If[requested =!= Automatic, Return[$Failed]];
  candidates = FileNameJoin[{#, "gap"}] & /@
    StringSplit[Replace[Environment["PATH"], Except[_String] -> ""],
      pathSeparator[]];
  SelectFirst[candidates, FileExistsQ, $Failed]
];

ResolveGAPExecutable[requested_: Automatic] :=
  resolveGAPExecutable[requested];

gapProgress[enabled_, text_String] := If[
  TrueQ[enabled],
  Print["[SpinLayerCorepresentations/GAP] " <> text]
];

gapNotFoundText[Automatic] :=
  "GAP executable not found: no executable named gap was found in PATH.";
gapNotFoundText[requested_] :=
  "GAP executable not found: " <>
    ToString[requested, InputForm];

resolveGAPImplementation[requested_] := Switch[requested,
  "Optimized", <|
    "Name" -> "Optimized",
    "HelperFile" -> $gapOptimizedHelperFile
  |>,
  "Legacy", <|
    "Name" -> "Legacy",
    "HelperFile" -> $gapLegacyHelperFile
  |>,
  _, $Failed
];

gapString[value_String] := "\"" <> StringReplace[
  value, {"\\" -> "\\\\", "\"" -> "\\\""}
] <> "\"";

descriptorQ[descriptor_] := MatchQ[
  descriptor,
  {_List, _List, _Integer, _Integer}
];

toGAPInput[descriptors_List] := Module[{text},
  text = ToString[InputForm[descriptors]];
  text = StringReplace[
    text,
    {"{" -> "[", "}," -> "],\n", "}" -> "]"}
  ];
  "mset:=" <> text <> ";;"
];

parseGAPOutput[text_String] := Module[{normalized},
  normalized = StringReplace[text, {
    "\r" -> "",
    "\n" -> "",
    "[" -> "{",
    "]" -> "}",
    "true" -> "True",
    "false" -> "False",
    RegularExpression["E\\((\\d+)\\)"] :>
      ("Exp[2 Pi I/" <> "$1" <> "]")
  }];
  Quiet @ Check[ToExpression[normalized, InputForm], $Failed]
];

cleanupRunDirectory[directory_, keepQ_] := If[
  ! TrueQ[keepQ] && StringQ[directory] && DirectoryQ[directory],
  DeleteDirectory[directory, DeleteContents -> True]
];

GAPProjectionEnvironment[OptionsPattern[]] := Module[
  {gap, implementation, helperFile, code, process, fields},
  implementation = resolveGAPImplementation[
    OptionValue["GAPImplementation"]
  ];
  If[implementation === $Failed,
    Return[<|
      "AvailableQ" -> False,
      "Reason" -> "InvalidGAPImplementation",
      "SelectedImplementation" ->
        OptionValue["GAPImplementation"],
      "OptimizedHelperFile" -> $gapOptimizedHelperFile,
      "LegacyHelperFile" -> $gapLegacyHelperFile
    |>]
  ];
  helperFile = implementation["HelperFile"];
  gap = resolveGAPExecutable[OptionValue["GAPExecutable"]];
  If[gap === $Failed,
    Return[<|
      "AvailableQ" -> False,
      "GAPExecutable" -> Missing["NotFound"],
      "SelectedImplementation" -> implementation["Name"],
      "HelperFile" -> helperFile,
      "OptimizedHelperFile" -> $gapOptimizedHelperFile,
      "LegacyHelperFile" -> $gapLegacyHelperFile
    |>]
  ];
  code = StringRiffle[{
    "Print(GAPInfo.Version,\"|\");",
    "Print(LoadPackage(\"SONATA\"),\"|\");",
    "Print(LoadPackage(\"RepnDecomp\"),\"\\n\");",
    "QUIT;"
  }, ""];
  process = Quiet @ RunProcess[{gap, "-q", "-c", code}];
  fields = StringSplit[StringTrim[process["StandardOutput"]], "|"];
  <|
    "AvailableQ" -> (
      process["ExitCode"] === 0 &&
        Length[fields] >= 3 &&
        fields[[-2 ;;]] === {"true", "true"} &&
        FileExistsQ[helperFile]
    ),
    "GAPExecutable" -> gap,
    "SelectedImplementation" -> implementation["Name"],
    "GAPVersion" -> If[fields === {}, Missing["Unknown"], First[fields]],
    "SONATAAvailableQ" -> If[Length[fields] >= 2,
      fields[[-2]] === "true", False],
    "RepnDecompAvailableQ" -> If[Length[fields] >= 1,
      Last[fields] === "true", False],
    "HelperFile" -> helperFile,
    "HelperFileExistsQ" -> FileExistsQ[helperFile],
    "OptimizedHelperFile" -> $gapOptimizedHelperFile,
    "OptimizedHelperFileExistsQ" ->
      FileExistsQ[$gapOptimizedHelperFile],
    "LegacyHelperFile" -> $gapLegacyHelperFile,
    "LegacyHelperFileExistsQ" ->
      FileExistsQ[$gapLegacyHelperFile],
    "ExitCode" -> process["ExitCode"]
  |>
];

RunGAPProjectiveRepresentations[descriptors_List,
    OptionsPattern[]] := Module[
  {unique, gap, implementation, helperFile, limit, keepQ,
   directory, inputFile, outputFile, gapCode, process, seconds,
   parsed, entries, report, finish, timedOutQ = False, progressQ,
   extensionOrders, maximumExtensionOrder},
  unique = DeleteDuplicates[descriptors];
  progressQ = TrueQ[OptionValue["ProgressReporting"]];
  If[! AllTrue[unique, descriptorQ],
    Message[RunGAPProjectiveRepresentations::descriptor];
    Return[$Failed]
  ];
  gap = resolveGAPExecutable[OptionValue["GAPExecutable"]];
  If[gap === $Failed,
    gapProgress[
      progressQ, gapNotFoundText[OptionValue["GAPExecutable"]]
    ];
    Message[RunGAPProjectiveRepresentations::gap]; Return[$Failed]
  ];
  gapProgress[progressQ, "GAP executable: " <> gap];
  implementation = resolveGAPImplementation[
    OptionValue["GAPImplementation"]
  ];
  If[implementation === $Failed,
    Message[
      RunGAPProjectiveRepresentations::implementation,
      OptionValue["GAPImplementation"]
    ];
    Return[$Failed]
  ];
  helperFile = implementation["HelperFile"];
  If[! FileExistsQ[helperFile],
    gapProgress[
      progressQ, "GAP helper file not found: " <> helperFile
    ];
    Message[RunGAPProjectiveRepresentations::helper, helperFile];
    Return[$Failed]
  ];
  gapProgress[
    progressQ,
    "Starting " <> implementation["Name"] <> " calculation; " <>
      "projective descriptors: " <> ToString[Length[unique]] <> "."
  ];
  extensionOrders = If[
    unique === {}, {}, unique[[All, 4]]
  ];
  If[extensionOrders =!= {},
    maximumExtensionOrder = Max[extensionOrders];
    gapProgress[
      progressQ,
      "Extension-group orders: " <>
        ToString[extensionOrders, InputForm] <> "; maximum: " <>
        ToString[maximumExtensionOrder] <> "."
    ];
    gapProgress[
      progressQ,
      "Runtime note: extension-group order 2048 may require about " <>
        "10 hours (hardware dependent)."
    ]
  ];
  limit = OptionValue["TimeConstraint"];
  keepQ = TrueQ[OptionValue["KeepTemporaryFiles"]];
  directory = CreateDirectory[
    FileNameJoin[{
      $TemporaryDirectory,
      "spinlayer-gap-" <> CreateUUID[]
    }]
  ];
  finish[value_] := Module[{},
    cleanupRunDirectory[directory, keepQ];
    value
  ];
  If[unique === {},
    Return @ finish[<|
      "Entries" -> <||>,
      "Report" -> <|
        "GAPExecutedQ" -> False,
        "DescriptorCount" -> 0,
        "TemporaryDirectory" -> If[keepQ, directory,
          Missing["Removed"]]
      |>
    |>]
  ];
  inputFile = FileNameJoin[{directory, "mset.in"}];
  outputFile = FileNameJoin[{directory, "result.out"}];
  Export[inputFile, toGAPInput[unique], "Text"];
  gapCode = StringRiffle[{
    "SetInfoLevel(InfoWarning,0);",
    "Read(" <> gapString[helperFile] <> ");",
    "Read(\"mset.in\");",
    "result:=List([1..Size(mset)],i->projrep(i));;",
    "PrintTo(\"result.out\",result);",
    "QUIT;"
  }, " "];
  {seconds, process} = AbsoluteTiming[
    If[limit === Infinity,
      RunProcess[
        {gap, "-r", "-b", "-q", "-c", gapCode},
        ProcessDirectory -> directory
      ],
      TimeConstrained[
        RunProcess[
          {gap, "-r", "-b", "-q", "-c", gapCode},
          ProcessDirectory -> directory
        ],
        limit,
        timedOutQ = True; $Aborted
      ]
    ]
  ];
  If[TrueQ[timedOutQ] || process === $Aborted,
    gapProgress[
      progressQ,
      "GAP calculation timed out after " <> ToString[limit] <>
        " seconds."
    ];
    Message[
      RunGAPProjectiveRepresentations::timeout, limit, directory
    ];
    Return @ finish[$Failed]
  ];
  If[
    ! AssociationQ[process] ||
      process["ExitCode"] =!= 0 ||
      ! FileExistsQ[outputFile],
    gapProgress[progressQ, "GAP calculation failed."];
    Message[
      RunGAPProjectiveRepresentations::failed,
      If[AssociationQ[process], process["ExitCode"], Missing["Unknown"]],
      directory
    ];
    Return @ finish[$Failed]
  ];
  parsed = parseGAPOutput[Import[outputFile, "Text"]];
  If[! ListQ[parsed] || Length[parsed] =!= Length[unique],
    gapProgress[progressQ, "GAP output parsing failed."];
    Message[
      RunGAPProjectiveRepresentations::parse, Length[unique]
    ];
    Return @ finish[$Failed]
  ];
  entries = AssociationThread[unique -> parsed];
  report = <|
    "GAPExecutedQ" -> True,
    "GAPExecutable" -> gap,
    "GAPImplementation" -> implementation["Name"],
    "DescriptorCount" -> Length[unique],
    "DescriptorOrders" -> unique[[All, {3, 4}]],
    "MaximumExtensionOrder" -> Max[unique[[All, 4]]],
    "ElapsedSeconds" -> seconds,
    "ExitCode" -> process["ExitCode"],
    "StandardOutput" -> StringTrim[process["StandardOutput"]],
    "StandardErrorLineCount" ->
      Length @ Select[
        StringSplit[process["StandardError"], {"\r\n", "\n", "\r"}],
        StringLength[#] > 0 &
      ],
    "TemporaryDirectory" -> If[keepQ, directory, Missing["Removed"]],
    "HelperFile" -> helperFile
  |>;
  gapProgress[
    progressQ,
    "GAP calculation completed in " <>
      ToString[NumberForm[seconds, {Infinity, 3}]] <> " seconds."
  ];
  finish[<|"Entries" -> entries, "Report" -> report|>]
];

numericResidual[value_] := Module[{numeric},
  numeric = Quiet @ Check[N[value], $Failed];
  If[NumericQ[numeric], Abs[numeric], Infinity]
];

treeResidual[a_, b_] /; SameQ[a, b] := 0;
treeResidual[a_List, b_List] := If[
  Length[a] =!= Length[b],
  Infinity,
  Max[Append[MapThread[treeResidual, {a, b}], 0]]
];
treeResidual[a_, b_] := numericResidual[a - b];

Options[CompareGAPProjectionEntries] = {
  "Tolerance" -> 10^-8
};

CompareGAPProjectionEntries[
    generated_List, reference_List, OptionsPattern[]] := Module[
  {tolerance, flagsQ, characterResidual, matrixResidual,
   representationDimensionsGenerated,
   representationDimensionsReference},
  tolerance = OptionValue["Tolerance"];
  If[Length[generated] < 5 || Length[reference] < 5,
    Return[<|"EquivalentQ" -> False, "Reason" -> "MalformedEntry"|>]
  ];
  flagsQ = generated[[{2, 3}]] === reference[[{2, 3}]];
  characterResidual = treeResidual[generated[[4]], reference[[4]]];
  matrixResidual = treeResidual[generated[[5]], reference[[5]]];
  representationDimensionsGenerated =
    Length[First[#]] & /@ generated[[5]];
  representationDimensionsReference =
    Length[First[#]] & /@ reference[[5]];
  <|
    "EquivalentQ" -> (
      flagsQ &&
        representationDimensionsGenerated ===
          representationDimensionsReference &&
        characterResidual < tolerance
    ),
    "DirectMatrixAgreementQ" -> matrixResidual < tolerance,
    "ExactEntryAgreementQ" ->
      Rest[generated] === Rest[reference],
    "ConsistencyFlagsAgreementQ" -> flagsQ,
    "GeneratedDimensions" -> representationDimensionsGenerated,
    "ReferenceDimensions" -> representationDimensionsReference,
    "CharacterResidual" -> characterResidual,
    "MatrixResidual" -> matrixResidual,
    "Tolerance" -> tolerance
  |>
];

GAPCacheReport[entries_Association, lookup_, verify_, tolerance_] := Module[
  {comparisons},
  If[verify === False,
    Return[<|"GAPCacheComparison" -> <||>,
      "GAPCacheAgreementQ" -> Missing["NotChecked"]|>]
  ];
  comparisons = Association @ KeyValueMap[
    Function[{descriptor, generated},
      With[{reference = lookup[descriptor]},
        descriptor -> If[MissingQ[reference],
          <|"EquivalentQ" -> Missing["NoCachedReference"],
            "DirectMatrixAgreementQ" -> Missing["NoCachedReference"]|>,
          CompareGAPProjectionEntries[generated, reference, "Tolerance" -> tolerance]
        ]
      ]
    ], entries
  ];
  <|"GAPCacheComparison" -> comparisons,
    "GAPCacheAgreementQ" -> AllTrue[Values[comparisons], TrueQ[#["EquivalentQ"]] &]|>
];

End[];
EndPackage[];
