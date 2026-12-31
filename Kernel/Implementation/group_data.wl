(* Read each immutable catalogue once per data directory. Both the
   operation viewer and the calculation backends use this store. *)
Begin["SpinLayerGroupData`"];

$catalogues = <||>;
$files = <|
  "Collinear" -> "colinearslg.mx",
  "Coplanar" -> "coplanarslgm.mx",
  "Noncoplanar" -> "nocoplanarslg.mx",
  "HighSymmetryK" -> "refinehsp.mx"
|>;

cataloguePath[dir_String, type_String] :=
  FileNameJoin[{dir, "ssgdb", $files[type]}];

loadedQ[dir_String, type_String] := KeyExistsQ[$catalogues, {dir, type}];

catalogue[dir_String, type_String] := Module[{path, data},
  If[loadedQ[dir, type], Return[$catalogues[{dir, type}]]];
  If[! KeyExistsQ[$files, type], Return[$Failed]];
  path = cataloguePath[dir, type];
  If[! FileExistsQ[path], Return[$Failed]];
  data = Import[path];
  If[ListQ[data], data = Association[data]];
  If[! AssociationQ[data], Return[$Failed]];
  $catalogues[{dir, type}] = data
];

highSymmetryK[dir_String, name_String] := Module[{db, entry},
  db = catalogue[dir, "HighSymmetryK"];
  If[db === $Failed, Return[$Failed]];
  entry = Lookup[db, name, Missing["UnknownSLG", name]];
  If[MissingQ[entry], entry, DeleteDuplicates @ Flatten[Values[entry], 1]]
];

End[];
