# SpinLayerCorepresentations

A Wolfram Language paclet for computing and displaying small corepresentations
of spin layer groups.

[User guide](Resources/Usage.md) · [Example notebook](Resources/Examples.nb) · [Changelog](CHANGELOG.md)

## Features

- Browse 28,267 collinear, coplanar and noncoplanar groups across all 80 layer groups ($1 \le I_k \le 8$).
- Inspect symmetry operations, lattice constraints and high-symmetry **k** points.
- Compute single- and double-valued corepresentations, including continuous $C_\infty$ rotations for collinear groups.
- Display matrices by symmetry operation and check the corepresentation multiplication rules.

## Quick start

[Download version 0.5.0](https://github.com/zhangzeyingvv/SpinLayerCorepresentations/releases/download/0.5.0/SpinLayerCorepresentations-0.5.0.paclet).
In Mathematica 13.3 or later, run this once and select the downloaded file:

```wl
PacletInstall[SystemDialogInput["FileOpen"]]
```

In a fresh kernel, browse the spin layer group (SLG) IDs and magnetic types:

```wl
Needs["SpinLayerCorepresentations`"]
SpinLayerGroupNamesGrid["All", "Page" -> 1]
```

Choose an ID from the **SLG** column. For example, inspect the symmetry
operations and high-symmetry **k** points of `2.C2.1.P`:

```wl
slg = "2.C2.1.P";
SpinLayerSymmetryOperationGrid[slg]
SpinLayerHighSymmetryK[slg]
```

Choose a **k** point from the list, here $\Gamma = (0, 0)$, and display its
double-valued corepresentations:

```wl
k = {0, 0};
r = ComputeSpinLayerCorepresentations[slg, k, "Double"];
SpinLayerCorepresentationOperationGrid[r]
```

Each row is a corepresentation and each column is a symmetry operation.
Use `"Single"` for single-valued corepresentations. GAP is optional.

## Data sources

The 2D catalogue comes from Layer2D. The 3D parent group IDs come from
[SSGCorep v19](https://doi.org/10.3724/psde-20260003) for the current catalogue
and [MOM2SSG](https://github.com/zine-phy/MOM2SSG) for the legacy catalogue.

## Citation

If you use SpinLayerCorepresentations in your research, please cite this **Physical Review B** article:

> Zeying Zhang, Gui-Bin Liu, Mu Tian, Run-Wu Zhang, Zhi-Ming Yu, and Yugui Yao,
> *Spin layer groups and their corepresentations*,
> [Phys. Rev. B **114**, 324413 (2026)](https://doi.org/10.1103/17hj-2cr2).

Preprint: [arXiv:2605.25484](https://arxiv.org/abs/2605.25484)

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
