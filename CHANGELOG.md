# SpinLayerCorepresentations changelog

## 0.5.0 — Layer2D catalogue and precomputed representations

The spin layer groups were independently re-enumerated from all 80 layer
groups, and their corepresentations were recalculated. The corresponding
3D parent groups were identified using [SSGCorep](https://doi.org/10.3724/psde-20260003).

Version 0.5.0 makes this new catalogue (Layer2D) the default. It adds 875
spin layer groups, adopts layer-group-based IDs and uses precomputed matrices.
The calculation and display functions keep their 0.4.0 call syntax.

### Group lists

`SpinLayerGroupNames[]` and `SpinLayerGroupNamesGrid[]` now list Layer2D
groups. To repeat a batch calculation over the full 0.4.0 catalogue, pass
`"0.4.0"` when selecting the groups.

```wl
SpinLayerGroupNames[]                                (* Layer2D: 28,267 *)
SpinLayerGroupNames["All", "0.4.0"]                  (* Legacy: 39,912 *)
SpinLayerGroupNamesGrid["All", "Numbering" -> "0.4.0"]
```

### Catalogue and numbering

Layer2D covers all 80 layer groups. The table compares both catalogues
over $1 \le I_k \le 8$.

| Magnetic type | 0.4.0 | Added | 0.5.0 Layer2D |
| --- | ---: | ---: | ---: |
| Collinear | 448 | 0 | 448 |
| Coplanar | 4,274 | 120 | 4,394 |
| Noncoplanar | 22,670 | 755 | 23,425 |
| **Total** | **27,392** | **875** | **28,267** |

The 875 added groups come from three sources:

- 300 from new 3D parent groups in v19.
- 260 from known 3D parents that first appear in the layer catalogue in 0.5.0.
- 315 from additional layer orientations of parents already used in 0.4.0.

### Group IDs

- New IDs use `G.Q.i`, where `G` is the layer group number, `Q` the abstract
  quotient group and `i` the index within that type. The suffix is `.L` for
  collinear groups, `.P` for coplanar groups and empty for noncoplanar groups.
- `SpinLayerGroupIDs[name]` connects the current ID, native Layer2D ID,
  0.4.0 ID and v19 parent SSG. It accepts any of the three layer group IDs.
- `SpinLayerDatabaseSummary[]` reports Layer2D totals by default. Use
  `"LegacySLGCount"` and `"NewSLGCount"` for the legacy and added counts.

```wl
SpinLayerGroupIDs["164.1.2.1.L.1"]["SLG"]  (* "72.C2.3.L" *)
SpinLayerGroupIDs["72.C2.3.L"]["Layer2DID"] (* "72.2_1.3.L" *)
SpinLayerGroupIDs["8.D5.2"]["LegacyID"]      (* Missing["New"] *)
SpinLayerHighSymmetryK["72.C2.3.L"]
```

### Primitive cells and k coordinates

The input ID selects the coordinate convention. A 0.4.0 ID uses the original
cell, operations and projection cache. The two Layer2D forms, such as
`72.C2.3.L` and `72.2_1.3.L`, use the same Layer2D cell.

Of the 27,392 groups shared with 0.4.0, 11,879 retain the same in-plane
basis and 15,513 use a
different primitive basis for the same lattice. These counts follow the
change of basis recorded by Layer2D.

| 0.4.0 ID | 0.5.0 ID | Layer2D coordinates for an old point $(q_1,q_2)$ |
| --- | --- | --- |
| `1.2.1.1.L.1` | `1.C2.1.L` | $(q_2,q_1)$ |
| `156.1.1.1.L.1` | `69.C1.1.L` | $(q_1,q_2)$ |
| `164.1.2.1.L.1` | `72.C2.3.L` | $(q_1,q_2)$ |

`SpinLayerGroupIDs` returns the matching IDs. Supply the k coordinates in
the basis selected by the ID. For the first row, the following calls refer
to the same physical wave vector:

```wl
ComputeSpinLayerCorepresentations["1.2.1.1.L.1", {1/2, 0}, "Double"]
ComputeSpinLayerCorepresentations["1.C2.1.L",    {0, 1/2}, "Double"]
```

### Calculation and display

- The package reads shared projective matrices and intertwiners from WXF
  tables and assembles finite corepresentations on demand. Collinear families
  retain the continuous spin angle and weight.
- Forced GAP calculations match regenerated irreps by character and compute
  the intertwiner in the new basis.
- Operation labels now preserve irrational Cartesian spin-axis ratios and
  distinguish rotations such as C₅ and C₅² in grids and LaTeX output.

### Validation

- Compared all 875 added groups and 120 sampled groups with Layer2D at the
  database evaluation points. Across 86,478 single- and double-valued
  corepresentations, the largest absolute matrix-entry difference was
  approximately 1.14 × 10⁻¹⁵.
- Matched dimensions and multiplicities for 34,446 collinear families across
  all 448 collinear groups.
- Checked multiplication laws and forced GAP calculations for selected groups,
  including single- and double-valued results at (0, 1/2) for `8.D8.5`.

## 0.4.0 — Duplicate removal and ID migration

- Merged 175 equivalent entries within their respective 3D parent groups
  and renumbered four surviving entries, leaving 39,912 groups.
- Added `SpinLayerMigrateGroup[oldID, k]` to convert a 0.3.x ID and its
  reciprocal coordinates to 0.4.0. Apply it once to the original input.
  Four IDs were reused: `16.1.4.1.2`, `16.1.4.1.P.2`, `47.1.4.6.P.2` and
  `47.1.4.17.2`. The former `.2` entries merged into `.1`; the former `.3`
  entries now use `.2`. See the [migration example](Resources/Usage.md#migrating-older-ids).

## 0.3.3 — Cache reuse and algebra checks

- Shared group data across queries and reused collinear matrices while
  checking every ordered pair of operations.
- Forced GAP runs compare with the cache by default. With
  `"VerifyAgainstCache" -> False`, the agreement status is `Missing["NotChecked"]`.

## 0.3.2 — Symbolic momenta

- Preserved the input momentum symbols in coplanar and noncoplanar matrices
  and characters for both single- and double-valued representations.

## 0.3.1 — Coplanar mirror correction

- Corrected the spin matrices of 246 coplanar entries. For spins in
  the $xy$ plane, the mirror quotient uses $M_x$; $M_z$ remains a spin-only
  operation. Recompute affected results saved with 0.3.0.

## 0.3.0 — Unified paclet

- Provided a common interface for collinear, coplanar and noncoplanar
  calculations, including symmetry operations, high-symmetry momenta,
  corepresentation tables, multiplication checks and optional GAP runs.
