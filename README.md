# SpinLayerCorepresentations

`SpinLayerCorepresentations` is a Wolfram Language paclet for computing and
displaying small corepresentations of collinear, coplanar, and noncoplanar spin
layer groups.

## Data sources

Version 0.5.0 uses Layer2D for the two-dimensional catalogue and SSGCorep
(v19) for the three-dimensional parent group IDs returned by
`SpinLayerGroupIDs[name]["SSG"]`. The SSGCorep database is described in
[Physical Science Data Express (2026)](https://doi.org/10.3724/psde-20260003).

[zine-phy/MOM2SSG](https://github.com/zine-phy/MOM2SSG) is the original
3D source for the legacy catalogue.

## Requirements

- Wolfram Language 13.3 or later.
- Optional: GAP with `SONATA` and `RepnDecomp` to recompute projective
  representations.

## Installation

Download [SpinLayerCorepresentations-0.5.0.paclet](https://github.com/zhangzeyingvv/SpinLayerCorepresentations/releases/download/0.5.0/SpinLayerCorepresentations-0.5.0.paclet)
and set `pacletFile` to the downloaded file. For changes since 0.3.0, see the
[changelog](CHANGELOG.md).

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

## Layer2D catalogue (0.5.0)

Version 0.5.0 adds 875 groups: 120 coplanar and 755 noncoplanar.
The default catalogue covers 28,267 SLGs with $1 \le I_k \le 8$:
448 collinear, 4,394 coplanar and 23,425 noncoplanar.

A name has the form `G.Q.i` with suffix `.L`
(collinear), `.P` (coplanar) or no suffix (noncoplanar). G is the layer
group number, Q the quotient group and i the index within that type.

```wl
SpinLayerGroupIDs["72.C2.3.L"]         (* also accepts "72.2_1.3.L" and "164.1.2.1.L.1" *)
SpinLayerGroupIDs["8.D5.2"]["LegacyID"] (* Missing["New"] *)
SpinLayerHighSymmetryK["8.D5.2"]
r = ComputeSpinLayerCorepresentations["8.D5.2", {0,0}, "Double"];
SpinLayerCorepresentationOperationGrid[r]
SpinLayerVerifyCorepresentationAlgebra[r]["PassQ"]
```

### Using 0.4.0 IDs and k points

Calculation and display functions keep the same syntax. A 0.4.0 ID selects
the original cell, symmetry operations and projection cache. To list all
39,912 groups in that catalogue, use:

```wl
SpinLayerGroupNames["All", "0.4.0"]
SpinLayerGroupNamesGrid["All", "Numbering" -> "0.4.0"]
```

`SpinLayerGroupIDs` maps group names. Enter k in the basis of the selected
group ID. Among the 27,392 groups common to both catalogues, 11,879 keep
the same in-plane basis and 15,513 use a different basis for the same lattice.

For example, `164.1.2.1.L.1` and `72.C2.3.L` use the same k coordinates.
For `1.2.1.1.L.1` → `1.C2.1.L`, the two axes swap. These calls describe the
same wave vector:

```wl
ComputeSpinLayerCorepresentations["1.2.1.1.L.1", {1/2, 0}, "Double"]
ComputeSpinLayerCorepresentations["1.C2.1.L",    {0, 1/2}, "Double"]
```

### Computing corepresentations

By default, the package assembles finite corepresentations from stored
projective matrices and intertwiners. Collinear families combine the finite
representations with continuous spin rotations. Use exact fractions or
symbolic coordinates in `q1` and `q2`.

`ComputeSpinLayerCorepresentationsWithGAP` regenerates the finite matrices,
matches irreps by character and computes the intertwiner in the new basis.

## Migrating IDs from 0.3.x to the 0.4.0 legacy catalogue

Version 0.4.0 merges 175 duplicate entries within the same 3D parent and
renumbers four surviving entries. The 39,912 legacy SLGs include 448 collinear,
6,041 coplanar and 33,423 noncoplanar groups. Only the final layer suffix changes.

Pass the original 0.3.x ID and momentum to `SpinLayerMigrateGroup` once:

```wl
m = SpinLayerMigrateGroup["16.1.4.1.2", {q1, q2}];
{m["SLG"], m["k"]}  (* {"16.1.4.1.1", {-q2, q1}} *)
```

The four labels `16.1.4.1.2`, `16.1.4.1.P.2`, `47.1.4.6.P.2` and
`47.1.4.17.2` now refer to the former `.3` entries. Their old `.2` entries
merge into `.1`. Use the returned ID and momentum to recompute the matrices.

## Earlier updates

Version 0.3.3 shares group data across queries and reuses collinear matrices
while checking every ordered pair. Forced GAP runs still verify against the
cache by default. With `"VerifyAgainstCache" -> False`, comparison is skipped
and `"GAPCacheAgreementQ"` is `Missing["NotChecked"]`.

Version 0.3.2 preserves the input symbols in coplanar and noncoplanar
corepresentation matrices and characters for both value kinds.

Version 0.3.1 corrects the spin matrices of 246 coplanar groups. For spins
in the $xy$ plane, the mirror quotient acts by $M_x$, and $M_z$ belongs to
the spin-only group.

## Examples

List spin layer groups:

```wl
SpinLayerGroupNamesGrid[
  "All",
  "Page" -> 1,
  "PageSize" -> 12
]
```

Inspect symmetry operations and lattice constraints:

```wl
SpinLayerSymmetryOperationGrid["1.C3.1.P"]
SpinLayerLatticeConstantGrid["72.C2.3.L"]
```

Find representative high-symmetry momenta:

```wl
SpinLayerFindHighSymmetryK["69.C1.1.L"]
```

Compute and display double-valued corepresentation matrices:

```wl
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

For a generic wave vector, substitute into the returned result to evaluate
the matrices and check their multiplication at another generic point:

```wl
Clear[q1, q2];
r = ComputeSpinLayerCorepresentations["5.C2.1.P", {q1, q2}, "Single"];
r["corep"][1][[1]][2]  (* {{Exp[-I Pi q1]}} *)
atK = r /. {q1 -> 1/5, q2 -> 2/7};
SpinLayerVerifyCorepresentationAlgebra[atK]["PassQ"]
```

At a special point where the little group changes, call
`ComputeSpinLayerCorepresentations` again with the new coordinates.

[Download the example notebook](https://raw.githubusercontent.com/zhangzeyingvv/SpinLayerCorepresentations/main/Resources/Examples.nb)
or open the installed copy:

```wl
SystemOpen[FileNameJoin[{SpinLayerPackageInformation[]["PacletDirectory"],
  "Resources", "Examples.nb"}]]
```

## Citation

If you use SpinLayerCorepresentations in your research, please cite the following **Physical Review B** article:

> Zeying Zhang, Gui-Bin Liu, Mu Tian, Run-Wu Zhang, Zhi-Ming Yu, and Yugui Yao,
> *Spin layer groups and their corepresentations*,
> [Phys. Rev. B **114**, 324413 (2026)](https://doi.org/10.1103/17hj-2cr2).

DOI: [10.1103/17hj-2cr2](https://doi.org/10.1103/17hj-2cr2) · Preprint: [arXiv:2605.25484](https://arxiv.org/abs/2605.25484)

<details>
<summary>BibTeX</summary>

```bibtex
@article{Zhang2026SpinLayerGroups,
  author  = {Zhang, Zeying and Liu, Gui-Bin and Tian, Mu and Zhang, Run-Wu and Yu, Zhi-Ming and Yao, Yugui},
  title   = {Spin layer groups and their corepresentations},
  journal = {Phys. Rev. B},
  volume  = {114},
  number  = {32},
  pages   = {324413},
  year    = {2026},
  doi     = {10.1103/17hj-2cr2}
}
```

</details>
