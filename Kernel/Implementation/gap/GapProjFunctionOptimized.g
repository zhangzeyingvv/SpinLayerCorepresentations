# Optimized, standalone successor to GapProjFunction.lua.
#
# The legacy file is intentionally retained unchanged.  This implementation
# uses the same central-extension construction and returns the same five-part
# result:
#   [descriptor index, extension check, completeness check, characters,
#    matrices]
#
# Low-risk optimizations:
#   * declare all per-descriptor variables local;
#   * inspect only a generator of the cyclic center;
#   * unitarize only irreps with the required central character;
#   * omit unused CharacterTable/Irr work in the PC-group branch;
#   * use the actual identity position in the completeness check.

if LoadPackage("SONATA") = fail then
    Error("SpinLayer GAP backend requires the SONATA package");
fi;

if LoadPackage("RepnDecomp") = fail then
    Error("SpinLayer GAP backend requires the RepnDecomp package");
fi;

SpinLayerGAPImplementation := "OptimizedV1";
mset := fail;

# Multiplication and inversion are GAP methods, so these two values must be
# visible to the methods while one extension is being constructed.  All
# projrep calls are sequential; every other working value is function-local.
SpinLayerCocycleDictionary := fail;
SpinLayerCocycleModulus := 1;

DeclareCategory(
    "IsSpinLayerExtensionElement",
    IsObject
);

DeclareRepresentation(
    "IsSpinLayerExtensionElementListRep",
    IsPositionalObjectRep,
    [1]
);

SpinLayerExtensionElementType := NewType(
    NewFamily("SpinLayerExtensionElementFamily"),
    IsSpinLayerExtensionElement and
        IsSpinLayerExtensionElementListRep
);

SpinLayerExtensionElement := value -> Objectify(
    SpinLayerExtensionElementType,
    [Immutable(value)]
);

InstallMethod(
    ViewObj,
    "for a spin-layer central-extension element",
    [
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep
    ],
    function(element)
        Print("<", element![1], ">");
    end
);

InstallMethod(
    PrintObj,
    "for a spin-layer central-extension element",
    [
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep
    ],
    function(element)
        Print("SpinLayerExtensionElement(", element![1], ")");
    end
);

InstallTrueMethod(
    IsMultiplicativeElement,
    IsSpinLayerExtensionElement
);

InstallMethod(
    \*,
    "for two spin-layer central-extension elements",
    [
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep,
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep
    ],
    function(left, right)
        return SpinLayerExtensionElement([
            left![1][1] * right![1][1],
            (
                left![1][2] + right![1][2] +
                LookupDictionary(
                    SpinLayerCocycleDictionary,
                    [left![1][1], right![1][1]]
                )
            ) mod SpinLayerCocycleModulus
        ]);
    end
);

InstallMethod(
    \=,
    "for two spin-layer central-extension elements",
    [
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep,
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep
    ],
    function(left, right)
        return left![1] = right![1];
    end
);

InstallMethod(
    \<,
    "for two spin-layer central-extension elements",
    [
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep,
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep
    ],
    function(left, right)
        return left![1] < right![1];
    end
);

InstallTrueMethod(
    IsMultiplicativeElementWithInverse,
    IsSpinLayerExtensionElement
);

InstallMethod(
    OneOp,
    "for a spin-layer central-extension element",
    [
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep
    ],
    element -> SpinLayerExtensionElement([
        One(element![1][1]),
        0
    ])
);

InstallMethod(
    InverseOp,
    "for a spin-layer central-extension element",
    [
        IsSpinLayerExtensionElement and
            IsSpinLayerExtensionElementListRep
    ],
    function(element)
        return SpinLayerExtensionElement([
            Inverse(element![1][1]),
            (
                -element![1][2] -
                LookupDictionary(
                    SpinLayerCocycleDictionary,
                    [
                        element![1][1],
                        Inverse(element![1][1])
                    ]
                )
            ) mod SpinLayerCocycleModulus
        ]);
    end
);

# Rebuild the type after installing the true-method implications.  GAP types
# cache filter information at creation time; without this refresh, Group may
# not recognize newly created objects as multiplicative elements with inverse.
SpinLayerExtensionElementType := NewType(
    NewFamily("SpinLayerExtensionElementFamily"),
    IsSpinLayerExtensionElement and
        IsSpinLayerExtensionElementListRep
);

SpinLayerScalarFromMatrix := function(matrix)
    return Trace(matrix) / DimensionsMat(matrix)[1];
end;

projrep := function(descriptorIndex)
    local multiplicationTable, cocycle, cocycleModulus,
        expectedExtensionOrder, baseGroup, baseElements,
        baseSmallGroupIndex, baseSmallGroup, baseIsomorphism,
        i, j, liftedElements, centerElements, extensionGroup,
        extensionOrderCheck, extensionSmallGroupIndex,
        extensionSmallGroup, extensionIsomorphism, extensionPcGroup,
        irreducibleRepresentations, requiredCentralScalar,
        centralScalars, projectiveIrrepPositions,
        selectedUnitaryRepresentations, projectiveMatrices,
        projectiveCharacters, identityPosition, completenessCheck;

    multiplicationTable := mset[descriptorIndex, 1];
    cocycle := mset[descriptorIndex, 2];
    cocycleModulus := mset[descriptorIndex, 3];
    expectedExtensionOrder := mset[descriptorIndex, 4];

    baseGroup := GroupByMultiplicationTable(multiplicationTable);
    baseElements := Elements(baseGroup);
    baseSmallGroupIndex := IdSmallGroup(baseGroup);
    baseSmallGroup := SmallGroup(baseSmallGroupIndex);
    baseIsomorphism := IsomorphismGroups(
        baseGroup,
        baseSmallGroup
    );

    SpinLayerCocycleModulus := cocycleModulus;
    SpinLayerCocycleDictionary := NewDictionary(
        false,
        true,
        [0 .. (cocycleModulus - 1)]
    );

    for i in [1 .. Size(baseGroup)] do
        for j in [1 .. Size(baseGroup)] do
            AddDictionary(
                SpinLayerCocycleDictionary,
                [
                    Image(baseIsomorphism, baseElements[i]),
                    Image(baseIsomorphism, baseElements[j])
                ],
                cocycle[i, j]
            );
        od;
    od;

    liftedElements := List(
        baseElements,
        element -> SpinLayerExtensionElement([
            Image(baseIsomorphism, element),
            0
        ])
    );

    centerElements := List(
        [0 .. (cocycleModulus - 1)],
        exponent -> SpinLayerExtensionElement([
            Image(baseIsomorphism, One(baseGroup)),
            exponent
        ])
    );

    extensionGroup := Group(liftedElements);
    extensionOrderCheck :=
        expectedExtensionOrder = Size(extensionGroup);

    if not extensionOrderCheck then
        return [
            descriptorIndex,
            false,
            false,
            [],
            []
        ];
    fi;

    if SmallGroupsAvailable(expectedExtensionOrder) and
        not (expectedExtensionOrder = 512) then
        extensionSmallGroupIndex := IdSmallGroup(extensionGroup);
        extensionSmallGroup := SmallGroup(
            extensionSmallGroupIndex
        );
        extensionIsomorphism := IsomorphismGroups(
            extensionGroup,
            extensionSmallGroup
        );
        irreducibleRepresentations :=
            IrreducibleRepresentations(extensionSmallGroup);
    else
        extensionIsomorphism := IsomorphismPcGroup(
            extensionGroup
        );
        extensionPcGroup := Image(extensionIsomorphism);
        irreducibleRepresentations :=
            IrreducibleRepresentations(extensionPcGroup);
    fi;

    if cocycleModulus = 1 then
        projectiveIrrepPositions :=
            [1 .. Length(irreducibleRepresentations)];
    else
        requiredCentralScalar := E(cocycleModulus);
        centralScalars := List(
            irreducibleRepresentations,
            representation -> SpinLayerScalarFromMatrix(
                Image(
                    representation,
                    Image(extensionIsomorphism, centerElements[2])
                )
            )
        );
        projectiveIrrepPositions := Positions(
            centralScalars,
            requiredCentralScalar
        );
    fi;

    if IsBound(extensionSmallGroupIndex) and
        extensionSmallGroupIndex = [1, 1] then
        selectedUnitaryRepresentations := List(
            projectiveIrrepPositions,
            position -> irreducibleRepresentations[position]
        );
    else
        selectedUnitaryRepresentations := List(
            projectiveIrrepPositions,
            position -> UnitaryRepresentation(
                irreducibleRepresentations[position]
            ).unitary_rep
        );
    fi;

    projectiveMatrices := List(
        selectedUnitaryRepresentations,
        representation -> List(
            liftedElements,
            element -> Image(
                representation,
                Image(extensionIsomorphism, element)
            )
        )
    );

    projectiveCharacters := List(
        projectiveMatrices,
        matrices -> List(matrices, matrix -> Trace(matrix))
    );

    identityPosition := Position(
        baseElements,
        One(baseGroup)
    );
    completenessCheck := Sum(
        List(
            projectiveCharacters,
            character -> character[identityPosition]^2
        )
    ) = expectedExtensionOrder / cocycleModulus;

    return [
        descriptorIndex,
        extensionOrderCheck,
        completenessCheck,
        projectiveCharacters,
        projectiveMatrices
    ];
end;
