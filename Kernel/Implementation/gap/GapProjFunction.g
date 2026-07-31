# Packaged GAP helper derived from Code/proj/GapProjFunction.lua.
# The original file has a .lua suffix but contains GAP source code.

LoadPackage("SONATA");
LoadPackage("RepnDecomp");

DeclareCategory("IsMyObject", IsObject);
DeclareRepresentation(
    "IsMyObjectListRep",
    IsPositionalObjectRep,
    [1]
);

MyType := NewType(
    NewFamily("MyFamily"),
    IsMyObject and IsMyObjectListRep
);

MyObject := val -> Objectify(MyType, [Immutable(val)]);

InstallMethod(
    ViewObj,
    "for object in `IsMyObject'",
    [IsMyObject and IsMyObjectListRep],
    function(obj)
        Print("<", obj![1], ">");
    end
);

InstallMethod(
    PrintObj,
    "for object in `IsMyObject'",
    [IsMyObject and IsMyObjectListRep],
    function(obj)
        Print("MyObject(", obj![1], ")");
    end
);

InstallTrueMethod(IsMultiplicativeElement, IsMyObject);

InstallMethod(
    \*,
    "for two objects in `IsMyObject'",
    [
        IsMyObject and IsMyObjectListRep,
        IsMyObject and IsMyObjectListRep
    ],
    function(a, b)
        return MyObject([
            a![1][1] * b![1][1],
            (
                a![1][2] + b![1][2] +
                LookupDictionary(dict, [a![1][1], b![1][1]])
            ) mod L
        ]);
    end
);

InstallMethod(
    \=,
    "for two objects in `IsMyObject'",
    [
        IsMyObject and IsMyObjectListRep,
        IsMyObject and IsMyObjectListRep
    ],
    function(a, b)
        return a![1] = b![1];
    end
);

InstallMethod(
    \<,
    "for two objects in `IsMyObject'",
    [
        IsMyObject and IsMyObjectListRep,
        IsMyObject and IsMyObjectListRep
    ],
    function(a, b)
        return a![1] < b![1];
    end
);

InstallTrueMethod(
    IsMultiplicativeElementWithInverse,
    IsMyObject
);

InstallMethod(
    OneOp,
    "for an object in `IsMyObject'",
    [IsMyObject and IsMyObjectListRep],
    a -> MyObject([One(a![1][1]), 0])
);

InstallMethod(
    InverseOp,
    "for an object in `IsMyObject'",
    [IsMyObject and IsMyObjectListRep],
    a -> MyObject([
        Inverse(a![1][1]),
        (
            -a![1][2] -
            LookupDictionary(
                dict,
                [a![1][1], Inverse(a![1][1])]
            )
        ) mod L
    ])
);

MyType := NewType(
    NewFamily("MyFamily"),
    IsMyObject and IsMyObjectListRep
);;

sclar := function(mat)
    return Trace(mat) / DimensionsMat(mat)[1];
end;

projrep := function(absn)
    m := mset[absn, 1];
    rho := mset[absn, 2];
    L := mset[absn, 3];
    extL := mset[absn, 4];

    g := GroupByMultiplicationTable(m);
    melm := Elements(g);;
    smindex := IdSmallGroup(g);;
    sgroup := SmallGroup(smindex);;
    iso := IsomorphismGroups(g, sgroup);;

    dict := NewDictionary(false, true, [0 .. (L - 1)]);
    for i in [1 .. Size(g)] do
        for j in [1 .. Size(g)] do
            AddDictionary(
                dict,
                [iso(melm[i]), iso(melm[j])],
                rho[i, j]
            );
        od;
    od;

    gen := List(melm, x -> MyObject([iso(x), 0]));;
    eye := List(
        [0 .. (L - 1)],
        x -> MyObject([iso(One(g)), x])
    );;
    eg := Group(gen);;
    Size(eg);;
    check := extL = Size(eg);
    Print([extL, check]);

    if SmallGroupsAvailable(extL) and not (extL = 512) then
        smindex := IdSmallGroup(eg);;
        sgroup := SmallGroup(smindex);;
        exiso := IsomorphismGroups(eg, sgroup);;

        tbl := IrreducibleRepresentations(sgroup);;
        eyeirr := List(
            tbl,
            i -> List(
                eye,
                op -> sclar(Image(i, exiso(op)))
            )
        );
        projeye := List([0 .. (L - 1)], x -> E(L)^x);
        projirrind := List(eyeirr, i -> i = projeye);
        projirrind := Positions(projirrind, true);

        if smindex = [1, 1] then
            uirr := tbl;
        else
            uirr := List(
                tbl,
                irr -> UnitaryRepresentation(irr).unitary_rep
            );;
        fi;
        projmat := List(
            projirrind,
            i -> List(gen, op -> Image(uirr[i], exiso(op)))
        );
        projmatchi := List(
            projmat,
            i -> List(i, j -> Trace(j))
        );
    else
        exiso := IsomorphismPcGroup(eg);;
        extpc := Image(exiso);;
        cht := CharacterTable(extpc);
        irr := Irr(cht);;

        tbl := IrreducibleRepresentations(extpc);;
        eyeirr := List(
            tbl,
            i -> List(
                eye,
                op -> sclar(Image(i, exiso(op)))
            )
        );
        projeye := List([0 .. (L - 1)], x -> E(L)^x);
        projirrind := List(eyeirr, i -> i = projeye);
        projirrind := Positions(projirrind, true);

        uirr := List(
            tbl,
            irr -> UnitaryRepresentation(irr).unitary_rep
        );;
        projmat := List(
            projirrind,
            i -> List(gen, op -> Image(uirr[i], exiso(op)))
        );
        projmatchi := List(
            projmat,
            i -> List(i, j -> Trace(j))
        );
    fi;

    return [
        absn,
        check,
        Sum(List(projmatchi, i -> i[1]^2)) = (extL / L),
        projmatchi,
        projmat
    ];
end;
