(* ::Package:: *)

(*
  Optimized prepared-data pipeline for collinear C_infinity coreps.

  The original notebooks and collinear_cinfty.wl are intentionally left
  unchanged.  This layer computes the k-dependent finite structure once and
  reuses it for:

    - single-valued m=0 and m!=0 families;
    - double-valued half-integer families;
    - dimension, character, and matrix queries.

  In particular, no second k -> abstract-group pass is performed after the
  finite projective representations have been obtained.
*)

If[! MemberQ[$Packages, "CollinearCInfinity`"],
  Get[FileNameJoin[{DirectoryName[$InputFileName], "collinear_cinfty.wl"}]]
];

BeginPackage["CollinearCInfinityOptimized`", {"CollinearCInfinity`"}];

PrepareCollinearKData::usage =
  "PrepareCollinearKData[name,k,db,msetmap] computes the Lambda_i structure and every required finite projective representation exactly once.";

PrepareCollinearKStructure::usage =
  "PrepareCollinearKStructure[name,k,db] performs the k -> Lambda_i -> abstract-group/descriptor stage without reading representation matrices.";

AttachCollinearFiniteRepresentations::usage =
  "AttachCollinearFiniteRepresentations[preparedStructure,msetmap] attaches cached GAP representations using stored descriptors, without rebuilding an abstract group.";

BuildCollinearStructureCache::usage =
  "BuildCollinearStructureCache[requests,db] prepares each distinct (SLG,k) structure once. An optional third argument exports the cache to an MX file.";

CollinearStructureCacheKey::usage =
  "CollinearStructureCacheKey[name,k] gives the stable key used by a prepared structure cache.";

CollinearCorepRecordsPrepared::usage =
  "CollinearCorepRecordsPrepared[prepared,kind] constructs Single or Double C_infinity families without rebuilding the little group or abstract group.";

CollinearCInfinityCorepPrepared::usage =
  "CollinearCInfinityCorepPrepared[prepared,kind] returns the optimized corep result. An overload accepts name,k,kind,db,msetmap directly.";

PrepareCollinearBatch::usage =
  "PrepareCollinearBatch[{{name1,k1},...},db,msetmap] prepares each distinct (SLG,k) pair once and returns records in input order.";

PreparedDimensionSignature::usage =
  "PreparedDimensionSignature[prepared,kind] returns the distinct corep dimensions using the prepared data.";

Begin["`Private`"];

PrepareCollinearKData::finite =
  "Finite projective representations could not be prepared for source `1`.";

CollinearStructureCacheKey[name_String, k_List] :=
  name <> "|" <> ToString[InputForm[k]];

PrepareCollinearKStructure[name_String, k_List, db_Association] := Module[
  {structureTiming, structure, sources, descriptorTiming, descriptors},

  {structureTiming, structure} = AbsoluteTiming[
    CollinearLittleStructure[name, k, db]
  ];
  If[structure === $Failed, Return[$Failed]];

  sources = If[
    TrueQ[structure["SemidirectQ"]],
    {"Lambda1", "UnitaryFinitePart"},
    {"Lambda1"}
  ];

  {descriptorTiming, descriptors} = AbsoluteTiming[
    Association @ Table[
      source -> FiniteProjectiveDescriptor[structure[source], k],
      {source, sources}
    ]
  ];

  <|
    "SLG" -> name,
    "k" -> k,
    "Structure" -> structure,
    "FiniteSources" -> sources,
    "ProjectiveDescriptors" -> descriptors,
    "PreparationTiming" -> <|
      "LittleStructure" -> structureTiming,
      "ProjectiveDescriptors" -> descriptorTiming,
      "Total" -> structureTiming + descriptorTiming
    |>
  |>
];

finiteFromStoredDescriptor[elements_List, k_List, descriptor_,
    msetmap_Association] := Module[
  {entry, rawMatrices, phases, matrices, characters},
  If[descriptor === $Failed || MissingQ[msetmap[descriptor]],
    Return[Missing["ProjectiveDescriptor", descriptor]]
  ];
  entry = msetmap[descriptor];
  If[Length[entry] < 5 || ! TrueQ[entry[[2]]] || ! TrueQ[entry[[3]]],
    Return[$Failed]
  ];
  rawMatrices = entry[[5]];
  (* The descriptor was selected with generic rational q values.  Restore
     the original symbolic k in every physical Bloch phase. *)
  phases = Exp[-2 Pi I k.#] & /@
    elements[[All, 3, ;; Length[k]]];
  matrices = Map[MapThread[#1 #2 &, {phases, #}] &, rawMatrices];
  characters = Map[Tr, matrices, {2}];
  MapIndexed[
    <|
      "Index" -> First[#2],
      "Dimension" -> Length[First[#1]],
      "Matrices" -> AssociationThread[elements -> #1],
      "Characters" -> AssociationThread[
        elements -> characters[[First[#2]]]
      ],
      "Descriptor" -> descriptor
    |> &,
    matrices
  ]
];

AttachCollinearFiniteRepresentations[preparedStructure_Association,
    msetmap_Association] := Module[
  {sources, structure, descriptors, finiteTiming, finite},
  sources = preparedStructure["FiniteSources"];
  structure = preparedStructure["Structure"];
  descriptors = preparedStructure["ProjectiveDescriptors"];
  {finiteTiming, finite} = AbsoluteTiming[
    Association @ Table[
      source -> finiteFromStoredDescriptor[
        structure[source], preparedStructure["k"], descriptors[source], msetmap
      ],
      {source, sources}
    ]
  ];
  Do[
    If[finite[source] === $Failed || MissingQ[finite[source]],
      Message[PrepareCollinearKData::finite, source]; Return[$Failed]
    ],
    {source, sources}
  ];
  Join[
    preparedStructure,
    <|
      "FiniteRepresentations" -> finite,
      "AttachmentTiming" -> finiteTiming
    |>
  ]
];

PrepareCollinearKData[name_String, k_List, db_Association,
    msetmap_Association] := Module[{preparedStructure},
  preparedStructure = PrepareCollinearKStructure[name, k, db];
  If[preparedStructure === $Failed, Return[$Failed]];
  AttachCollinearFiniteRepresentations[preparedStructure, msetmap]
];

PrepareCollinearKData[name_String, k_List, db_Association,
    msetmap_Association, structureCache_Association] := Module[
  {key, preparedStructure},
  key = CollinearStructureCacheKey[name, k];
  preparedStructure = If[
    MissingQ[structureCache[key]],
    PrepareCollinearKStructure[name, k, db],
    structureCache[key]
  ];
  If[preparedStructure === $Failed, Return[$Failed]];
  AttachCollinearFiniteRepresentations[preparedStructure, msetmap]
];

BuildCollinearStructureCache[requests_List, db_Association,
    output_: None] := Module[{unique, cache},
  unique = DeleteDuplicates[requests];
  cache = Association @ Map[
    Function[request,
      CollinearStructureCacheKey[request[[1]], request[[2]]] ->
        PrepareCollinearKStructure[request[[1]], request[[2]], db]
    ],
    unique
  ];
  If[StringQ[output], Export[output, cache]];
  cache
];

preparedIndicator[structure_, family_, rep_, kind_] := Which[
  family["Product"] === "Direct",
    CollinearCInfinity`Private`directIndicator[
      structure, rep, family["Branch"], kind
    ],
  family["Branch"] === "ZeroWeight",
    CollinearCInfinity`Private`semidirectZeroIndicator[structure, rep],
  True,
    CollinearCInfinity`Private`semidirectNonzeroIndicator[structure, rep]
];

preparedRecord[family_, finiteRep_, indicator_] := Module[
  {unitaryDimension},
  unitaryDimension =
    family["UnitaryDimensionMultiplier"] finiteRep["Dimension"];
  Join[
    family,
    <|
      "FiniteRepIndex" -> finiteRep["Index"],
      "FiniteDimension" -> finiteRep["Dimension"],
      "UnitaryDimension" -> unitaryDimension,
      "CorepIndicator" -> indicator,
      "CorepDimension" -> CorepDimensionFromIndicator[
        unitaryDimension, indicator
      ],
      "FiniteRepresentation" -> finiteRep
    |>
  ]
];

CollinearCorepRecordsPrepared::bad =
  "The supplied object is not a valid prepared collinear record.";

CollinearCorepRecordsPrepared[prepared_Association, kind_String] := Module[
  {structure, finiteBySource, families, records, source, reps, indicator},
  If[
    ! And @@ KeyExistsQ[prepared, #] & /@
      {"Structure", "FiniteRepresentations"},
    Message[CollinearCorepRecordsPrepared::bad]; Return[$Failed]
  ];

  structure = prepared["Structure"];
  finiteBySource = prepared["FiniteRepresentations"];
  families = CollinearRepresentationFamilies[structure, kind];
  If[families === $Failed, Return[$Failed]];

  records = Reap[
    Do[
      source = family["FiniteRepresentationSource"];
      reps = finiteBySource[source];
      Do[
        indicator = preparedIndicator[structure, family, rep, kind];
        Sow[preparedRecord[family, rep, indicator]],
        {rep, reps}
      ],
      {family, families}
    ]
  ];

  If[Length[records[[2]]] == 0, {}, First[records[[2]]]]
];

CollinearCInfinityCorepPrepared[prepared_Association, kind_String] := Module[
  {records},
  records = CollinearCorepRecordsPrepared[prepared, kind];
  If[records === $Failed, Return[$Failed]];
  <|
    "SLG" -> prepared["SLG"],
    "k" -> prepared["k"],
    "ValueKind" -> kind,
    "Structure" -> prepared["Structure"],
    "CorepFamilies" -> records,
    "DimensionSignature" -> CInfinityDimensionSignature[records],
    "PreparedData" -> prepared
  |>
];

CollinearCInfinityCorepPrepared[name_String, k_List, kind_String,
    db_Association, msetmap_Association] := Module[{prepared},
  prepared = PrepareCollinearKData[name, k, db, msetmap];
  If[prepared === $Failed, Return[$Failed]];
  CollinearCInfinityCorepPrepared[prepared, kind]
];

PrepareCollinearBatch[requests_List, db_Association,
    msetmap_Association] := Module[{unique, preparedByRequest},
  unique = DeleteDuplicates[requests];
  preparedByRequest = Association @ Map[
    Function[request,
      request -> PrepareCollinearKData[
        request[[1]], request[[2]], db, msetmap
      ]
    ],
    unique
  ];
  preparedByRequest /@ requests
];

PrepareCollinearBatch[requests_List, db_Association,
    msetmap_Association, structureCache_Association] := Module[
  {unique, preparedByRequest},
  unique = DeleteDuplicates[requests];
  preparedByRequest = Association @ Map[
    Function[request,
      request -> PrepareCollinearKData[
        request[[1]], request[[2]], db, msetmap, structureCache
      ]
    ],
    unique
  ];
  preparedByRequest /@ requests
];

PreparedDimensionSignature[prepared_Association, kind_String] := Module[
  {records = CollinearCorepRecordsPrepared[prepared, kind]},
  If[records === $Failed, $Failed, CInfinityDimensionSignature[records]]
];

End[];
EndPackage[];
