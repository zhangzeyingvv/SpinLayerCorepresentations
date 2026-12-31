# SpinLayerCorepresentations user guide

[README](../README.md) · [Example notebook](Examples.nb) · [Changelog](../CHANGELOG.md)

## Install and load

Download [SpinLayerCorepresentations-0.5.0.paclet](https://github.com/zhangzeyingvv/SpinLayerCorepresentations/releases/download/0.5.0/SpinLayerCorepresentations-0.5.0.paclet)
and set `pacletFile` to the downloaded file.

```wl
pacletFile = "/absolute/path/to/SpinLayerCorepresentations-0.5.0.paclet";
installed = PacletInstall[pacletFile];
installed["Location"]
```

Start a fresh kernel and load the package:

```wl
Needs["SpinLayerCorepresentations`"]
SpinLayerPackageInformation[]["Version"]  (* "0.5.0" *)
```

[Download the example notebook](https://raw.githubusercontent.com/zhangzeyingvv/SpinLayerCorepresentations/main/Resources/Examples.nb)
or open the installed copy:

```wl
SystemOpen[FileNameJoin[{SpinLayerPackageInformation[]["PacletDirectory"],
  "Resources", "Examples.nb"}]]
```

## Find a spin layer group

The Layer2D catalogue covers $1 \le I_k \le 8$: 448 collinear, 4,394 coplanar
and 23,425 noncoplanar groups. Use a grid to browse or a list for batch work.

```wl
SpinLayerGroupNamesGrid["All", "Page" -> 1, "PageSize" -> 12]
names = SpinLayerGroupNames["Collinear"];
Length[names]  (* 448 *)
```

A name has the form `G.Q.i` with suffix `.L`
(collinear), `.P` (coplanar) or no suffix (noncoplanar). G is the layer
group number, Q the quotient group and i the index within that type.

Look up the native Layer2D ID, the 0.4.0 ID and the 3D parent group:

```wl
ids = SpinLayerGroupIDs["72.C2.3.L"];
{ids["Layer2DID"], ids["LegacyID"], ids["SSG"]}
(* {"72.2_1.3.L", "164.1.2.1.L.1", "164.C2.3.L"} *)

SpinLayerGroupIDs["8.D5.2"]["LegacyID"]  (* Missing["New"] *)
```

## Inspect operations, lattice constraints and k points

```wl
SpinLayerSymmetryOperationGrid["1.C3.1.P"]
SpinLayerLatticeConstantGrid["72.C2.3.L"]
```

The operation grid lists the spin-only group above the table. In
$\{S T \mid R \mid t\}$, $S$ acts on Cartesian spin coordinates, while
$R$ and $t$ use fractional spatial coordinates. Only antiunitary operations
carry $T$. Use `SpinLayerSymmetryOperations[name]` for the underlying data.

Read the stored high-symmetry wave vectors or derive the points, lines and
generic plane from the group's action in reciprocal space:

```wl
SpinLayerHighSymmetryK["69.C1.1.L"]
SpinLayerFindHighSymmetryK["69.C1.1.L"]
```

## Compute and extract matrices

Use `"Single"` or `"Double"` for single- or double-valued corepresentations.
Enter the wave vector in the reciprocal basis of the selected group ID,
using exact fractions where possible.

```wl
r = ComputeSpinLayerCorepresentations["8.D5.2", {0, 0}, "Double"];
SpinLayerCorepresentationOperationGrid[r]
SpinLayerVerifyCorepresentationAlgebra[r]["PassQ"]  (* True *)
```

The table shows one corepresentation per row. Double-valued tables include
barred partners by default. To hide them, use
`SpinLayerCorepresentationOperationGrid[r, "ExpandDoubleGroup" -> False]`.

To use a matrix in another calculation, extract it from the table data.
Here the first index selects a corepresentation and the second selects an
operation:

```wl
rows = SpinLayerCorepresentationTableData[r]["Rows"];
Length[rows]  (* 4 *)
rows[[1]]["Entries"][[1]]["Matrix"]  (* {{1}} *)
```

## Collinear families

For collinear groups, the package retains the continuous spin rotation
$C_\infty$. Display the weight parameter $m$ and rotation angle $\theta$
explicitly:

```wl
Clear[m, \[Theta]];
result = ComputeSpinLayerCorepresentations[
  "69.C1.1.L",
  {2/3, 2/3},
  "Double"
];

SpinLayerCorepresentationOperationGrid[
  result,
  "WeightParameters" -> m,
  "Theta" -> \[Theta],
  "OperationIndices" -> All
]
```

To check multiplication, choose a specific family and an integer value for
its parameter. Here the last two arguments select family 1 and $m=0$:

```wl
SpinLayerVerifyCorepresentationAlgebra[
  "69.C1.1.L", {2/3, 2/3}, "Double", 1, 0
]["PassQ"]  (* True *)
```

## Symbolic wave vectors

For a generic wave vector, substitute into the returned result to evaluate
the matrices and check their multiplication at another generic point:

```wl
Clear[q1, q2];
sym = ComputeSpinLayerCorepresentations["5.C2.1.P", {q1, q2}, "Single"];
sym["corep"][1][[1]][2]  (* {{Exp[-I Pi q1]}} *)
atK = sym /. {q1 -> 1/5, q2 -> 2/7};
SpinLayerVerifyCorepresentationAlgebra[atK]["PassQ"]
```

At a special point where the little group changes, call
`ComputeSpinLayerCorepresentations` again with the new coordinates.

## Recompute with GAP

The default calculation uses stored projective representations. To
recompute them, install GAP with `SONATA` and `RepnDecomp` and check that
the package can find them:

```wl
SpinLayerGAPInformation[]
gapResult = ComputeSpinLayerCorepresentationsWithGAP["8.D8.5", {0, 1/2}, "Double"];
gapResult["GAPCacheAgreementQ"]
```

The GAP calculation compares the new representations with the packaged
cache by default and leaves the cache unchanged. Set
`"VerifyAgainstCache" -> False` to skip the comparison. In that case,
`"GAPCacheAgreementQ"` returns `Missing["NotChecked"]`.

For a 3D example with custom group data, see **Optional: a 3D spin space
group with GAP** in [Examples.nb](Examples.nb).

## Migrating older IDs

### From 0.4.0 to Layer2D

Calculation and display functions keep the same syntax. A 0.4.0 ID selects
the original cell, symmetry operations and projection cache. To list all
39,912 groups in that catalogue, use:

```wl
legacyNames = SpinLayerGroupNames["All", "0.4.0"];
SpinLayerGroupNamesGrid["All", "Numbering" -> "0.4.0"]
```

`SpinLayerGroupIDs` maps group names but does not convert coordinates. Enter k in the basis of the selected
group ID. Among the 27,392 groups common to both catalogues, 11,879 keep
the same in-plane basis and 15,513 use a different basis for the same lattice.

For example, `164.1.2.1.L.1` and `72.C2.3.L` use the same k coordinates.
For `1.2.1.1.L.1` → `1.C2.1.L`, the two axes swap. These calls describe the
same wave vector:

```wl
ComputeSpinLayerCorepresentations["1.2.1.1.L.1", {1/2, 0}, "Double"]
ComputeSpinLayerCorepresentations["1.C2.1.L",    {0, 1/2}, "Double"]
```

### From 0.3.x to 0.4.0

Version 0.4.0 merges 175 duplicate entries within the same 3D parent and
renumbers four surviving entries. The 39,912 legacy SLGs include 448 collinear,
6,041 coplanar and 33,423 noncoplanar groups. Only the final layer suffix changes.

Pass the original 0.3.x ID and momentum to `SpinLayerMigrateGroup` once:

```wl
migration = SpinLayerMigrateGroup["16.1.4.1.2", {q1, q2}];
{migration["SLG"], migration["k"]}  (* {"16.1.4.1.1", {-q2, q1}} *)
```

The four labels `16.1.4.1.2`, `16.1.4.1.P.2`, `47.1.4.6.P.2` and
`47.1.4.17.2` now refer to the former `.3` entries. Their old `.2` entries
merge into `.1`. Use the returned ID and momentum to recompute the matrices.
