# SpinLayerCorepresentations

`SpinLayerCorepresentations` is a Wolfram Language paclet for computing and
displaying small corepresentations of collinear, coplanar, and noncoplanar spin
layer groups.

The theory and spin-layer-group data are described in
[arXiv:2605.25484](https://arxiv.org/abs/2605.25484). The 3D spin-space-group
data source is [zine-phy/MOM2SSG](https://github.com/zine-phy/MOM2SSG).

## Requirements

- Wolfram Language 13.3 or later.
- GAP with the `SONATA` and `RepnDecomp` packages only when projective
  representations are explicitly recomputed with GAP.

## Installation

```wl
pacletFile = "/absolute/path/to/SpinLayerCorepresentations-0.3.0.paclet";
installed = PacletInstall[pacletFile];
installed["Location"]

Needs["SpinLayerCorepresentations`"]
```

If the same version is already installed, uninstall it before reinstalling:

```wl
PacletUninstall["SpinLayerCorepresentations"]
```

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
SpinLayerSymmetryOperationGrid["1.3.1.1.P.1"]
SpinLayerLatticeConstantGrid["164.1.2.1.L.1"]
```

Find representative high-symmetry momenta:

```wl
SpinLayerFindHighSymmetryK["156.1.1.1.L.1"]
```

Compute and display double-valued corepresentation matrices:

```wl
result = ComputeSpinLayerCorepresentations[
  "156.1.1.1.L.1",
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

Packaged projection data are used by default. Explicit GAP calculations are
available through `ComputeSpinLayerCorepresentationsWithGAP`.

See [Resources/Examples.nb](Resources/Examples.nb) for a complete executable
notebook.

Developer utilities and regression tests are stored in the repository's
top-level `Scripts` and `Tests` directories and are not included in the
installed paclet.
