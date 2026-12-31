(* Layer2D: a compact projection dictionary, Wigner bindings and primitive cells.
   Loaded inside SpinLayerCorepresentations`Private`; the legacy catalogues
   retain their own origin, spin axes and reciprocal coordinates. *)
nativeTable[file_String] := nativeTable[file] =
  Import[dataPath["Layer2D", file <> ".wxf"], "WXF"];
(* Keep internal affine coordinates independent of user symbol assignments. *)
nativeKTable[] := nativeKTable[] = Block[{Global`q1, Global`q2},
  Import[dataPath["Layer2D", "K.wxf"], "WXF"] /. {Global`q1->kParam1,Global`q2->kParam2}];

nativeIndex[] := nativeIndex[] = With[{rows = nativeTable["Names"]},
  Join[AssociationThread[rows[[All, 1]], Range[Length[rows]]],
       AssociationThread[rows[[All, 2]], Range[Length[rows]]]]];
nativeID[name_String] := Lookup[nativeIndex[], name, 0];
nativeRow[id_Integer] := nativeTable["Names"][[id]];
nativeTypes[] := nativeTypes[] = With[{r = SortBy[nativeTable["Names"],
    FromDigits /@ Take[StringSplit[#[[2]], {".","_"}],4]&]},
  AssociationThread[r[[All, 1]], r[[All, 5]]]];
oldToNative[] := oldToNative[] = With[{r = Select[nativeTable["Names"], #[[3]] != "" &]},
  AssociationThread[r[[All, 3]], r[[All, 1]]]];
SpinLayerGroupIDs[name_String] := Module[{id, row},
  id = nativeID[Lookup[oldToNative[], name, name]];
  If[id == 0, Return[Missing["NotInLayer2D",name]]];
  row = nativeRow[id];
  AssociationThread[{"SLG", "Layer2DID", "LegacyID", "SSG", "MagneticType"},
    ReplacePart[row, 3 -> Replace[row[[3]], "" -> Missing["New"]]]]
];

nativeLines[id_] := With[{ends=nativeTable["Bindings"][[1,id]]},
  nativeTable["Bindings"][[2,ends[[1]];;ends[[2]]]]];
nativeK[i_] := Take[nativeKTable[][[i]],2];
nativeHSP[id_] := (nativeK /@ nativeLines[id][[All,1]]) /.
  {kParam1->Global`q1,kParam2->Global`q2};

(* A stratum is a point, a primitive integer direction through a rational
   origin, or the whole 2-torus. Return a lift on that affine plane, not the
   sampled point. The smallest matching dimension determines the little group. *)
nativeAffine[i_] := nativeAffine[i] = Module[{k=nativeK[i],v,origin,normal,g},
  origin=k /. {kParam1->0,kParam2->0};
  If[!FreeQ[k,kParam2], Return[{2,origin}]];
  v=Coefficient[k,kParam1];
  If[v==={0,0}, Return[{0,origin}]];
  normal={-v[[2]],v[[1]]};
  {g,v}=ExtendedGCD@@normal;
  {1,origin,normal/g,v}
];
nativeIntegralQ[x_] := IntegerQ[x] || (NumericQ[x] && TrueQ[Abs[N[x]-Round[x]] < 10^-9]);
nativeMatch[id_,k_,kind_] := Module[{a,delta,offset,shift,found,lines=nativeLines[id]},
  If[Length[k]!=2 || !VectorQ[k,Function[x,With[
      {v=x/. {s_Symbol /; MemberQ[{"q1","q2"},SymbolName[s]] :> 0}},
      NumericQ[v] && TrueQ[Im[N[v]]==0]]]],
    Message[SpinLayerMigrateGroup::k,k];Return[$Failed]];
  found=Catch[Do[
    a=nativeAffine[line[[1]]]; delta=Expand[k-a[[2]]];
    Switch[a[[1]],
      0, If[!AllTrue[delta,nativeIntegralQ],Continue[]]; shift=Round[delta],
      1, offset=Expand[a[[3]].delta];If[!nativeIntegralQ[offset],Continue[]];
         shift=Round[offset] a[[4]],
      2, shift={0,0}];
    Throw[{a[[2]],k-shift,If[kind==="Single",line[[2;;4]],line[[5;;7]]]}],
    {line,SortBy[lines,nativeAffine[First[#]][[1]]&]}];$Failed];
  found
];

nativeSpin[i_] := nativeSpin[i] = Partition[
  (Cos[Pi #[[1]]/#[[2]]]& /@ nativeTable["Geometry"][[4,i]]),3];
nativeLift[i_] := nativeLift[i] = With[{a=nativeTable["Geometry"][[5,i]]},a[[1]]+I a[[2]]];
nativeSpatial[row_,den_] := {Partition[Take[row,9],3],Take[row,-3]/den};
nativeCell[id_] := Module[{cell,spin},
  {cell,spin}=nativeTable["Geometry"][[1,id]];
  {nativeTable["Geometry"][[2,cell]],nativeTable["Geometry"][[3,spin]]}
];
nativeHQ[id_] := Module[{cell,sp,h,q,step},
  {cell,sp}=nativeCell[id];step=If[nativeRow[id][[5]]==="Noncoplanar",1,2];
  h=nativeSpatial[#,cell[[1]]]&/@cell[[2]];
  q=MapThread[Prepend[nativeSpatial[#1,cell[[1]]],nativeSpin[#2]]&,
    {cell[[3]],sp[[1,1;;-1;;step]]}];
  <|"H"->h,"Q"->q|>
];

(* Reference order is quotient, H element, spin-only decoration.  A minus
   sign in a finite reference is the central double-cover element. *)
nativeOps[id_,refs_,dual_] := Module[{hq,cell,sp,nh,step,ops,indices},
  hq=nativeHQ[id]; {cell,sp}=nativeCell[id];nh=Length[hq["H"]];
  step=If[nativeRow[id][[5]]==="Noncoplanar",1,2];
  indices=Function[x,With[{j=Abs[x]-1},
    {Quotient[j,nh step]+1,Mod[Quotient[j,step],nh]+1,
     step Quotient[j,nh step]+Mod[j,step]+1,Sign[x]}]]/@refs;
  ops=Map[Function[idx,Module[{a,u,s},
    a=rawSpinLayerOperation[hq["Q"][[idx[[1]]]],hq["H"][[idx[[2]]]]];
    u=sp[[1,idx[[3]]]]; s=nativeSpin[u];
    ReplacePart[a,1->If[dual,{s,idx[[4]] nativeLift[u]},s]]
  ]],indices];
  {ops,indices[[All,3]] indices[[All,4]],sp[[2]]}
];

nativeMatrix[pool_,i_] := nativeMatrix[pool,i] = Module[{indices,coeff},
  indices=nativeTable[pool][[i]];
  coeff=nativeTable[pool<>"Coefficients"];
  Partition[coeff[[Flatten[indices]]],Length[indices]]
];
nativeProjection[desc_] := Module[{sequences,limits},
  sequences=nativeTable["Sequences"][[3,desc]];
  Table[
    limits=nativeTable["Sequences"][[2,sid]];
    nativeMatrix["D",#]& /@ nativeTable["Sequences"][[1,limits[[1]];;limits[[2]]]],
    {sid,sequences}]
];

(* Multiplication in the signed spin section and Seitz space. Keep the
   unreduced translation to recover the integral Bloch remainder. *)
nativeProduct[a_,b_,tab_,dual_] := Module[{i=a[[1]],j=b[[1]],v},
  v=tab[[Abs[i],Abs[j]]];
  {If[dual,Sign[i j] v,Abs[v]],a[[2]].b[[2]],a[[2]].b[[3]]+a[[3]]}
];
nativeReduced[a_] := ReplacePart[a,3->Mod[a[[3]],1]];
nativeWigner[els_,nu_,tab_,dual_] := Module[
  {unit=Take[els,nu],anti=Drop[els,nu],a,ai,idx,mul,position,inverse},
  a=First[anti];idx=AssociationThread[unit,Range[nu]];
  mul[x_,y_]:=nativeProduct[x,y,tab,dual];
  position[o_]:=With[{u=idx[nativeReduced[o]]},{u,Take[o[[3]]-unit[[u,3]],2]}];
  inverse=SelectFirst[anti,nativeReduced[mul[a,#]]==={1,IdentityMatrix[3],{0,0,0}}&];
  If[MissingQ[inverse],Throw[$Failed,"Layer2D"]];
  ai=ReplacePart[inverse,3->-Inverse[a[[2]]].a[[3]]];
  {position[mul[ai,mul[#,a]]]&/@unit,position[mul[#,a]]&/@anti,
   position[mul[ai,#]]&/@anti,position[mul[#,ai]]&/@anti}
];

nativePhase[k_,t_] := Exp[-2 Pi I k.Take[t,2]];
nativePair[x_,y_] := ArrayFlatten[{{x,0},{0,y}}];
nativeOff[x_,y_] := ArrayFlatten[{{0,x},{y,0}}];

nativeAssemble[recipe_,seed_,w_,phases_,k0_,forced_] := Module[
  {ind=recipe[[2]],left,right,anti,n,delta},
  left=MapThread[Times,{phases,seed[[recipe[[1]]]]}];
  If[ind===2,Return[left]];
  delta[rec_]:=nativePhase[k0,rec[[2]]] left[[rec[[1]]]];
  If[ind===0 || forced,right=Conjugate[delta/@w[[1]]]];
  If[ind===0,Return[Join[MapThread[nativePair,{left,right}],
    MapThread[nativeOff,{delta/@w[[2]],Conjugate[delta/@w[[3]]]}]]]];
  n=If[forced,NoncollinearCorep`Private`finiteFindIntertwiner[left,right],
    nativeMatrix["N",recipe[[3]]]];
  If[n===$Failed,Throw[$Failed,"Layer2D"]];
  anti=(delta[#].n& /@ w[[4]]);
  If[ind===1,Join[left,anti],Join[nativePair[#,#]&/@left,nativeOff[-#,#]&/@anti]]
];

(* Forced GAP uses the same ordered operations as the stored projection.
   The character rows identify equivalent irreps even when GAP returns a
   different basis or order. Never use the cached N in a regenerated basis. *)
nativeDescriptor[els_,tab_,dual_,k0_] := Module[{idx,mt,factors,modulus},
  idx=AssociationThread[els,Range[Length[els]]];
  mt=Table[idx[nativeReduced[nativeProduct[a,b,tab,dual]]],{a,els},{b,els}];
  factors=Table[Mod[-(Transpose[a[[2,1;;2,1;;2]]].k0-k0).Take[b[[3]],2],1],{a,els},{b,els}];
  modulus=Apply[LCM,Denominator[Flatten[factors]]];
  {mt,modulus factors,modulus,Length[els] modulus}
];
nativeGap[descriptors_,references_,opts_] := Module[
  {run,generated,position,matrices,cmp,results,verify,tol},
  verify="VerifyAgainstCache"/.opts;tol="Tolerance"/.opts;
  run=SpinLayerGAPBackend`RunGAPProjectiveRepresentations[descriptors,
    Sequence@@FilterRules[opts,Options[SpinLayerGAPBackend`RunGAPProjectiveRepresentations]]];
  If[!AssociationQ[run],Throw[$Failed,"Layer2D"]];
  results=MapThread[Function[{desc,ref},Module[{chars,held,entry},
    generated=run["Entries"][desc];
    If[!TrueQ[generated[[2]]&&generated[[3]]],Throw[$Failed,"Layer2D"]];
    chars=N[generated[[4]]];held=Map[Tr,ref,{2}];
    position=Table[SelectFirst[Range[Length[chars]],Max[Abs[chars[[#]]-N[c]]]<tol&],{c,held}];
    If[!VectorQ[position,IntegerQ]||Sort[position]=!=Range[Length[chars]],
      Message[ComputeSpinLayerCorepresentationsWithGAP::compare];Throw[$Failed,"Layer2D"]];
    matrices=generated[[5,position]];
    entry=ReplacePart[generated,{4->generated[[4,position]],5->matrices}];
    cmp=If[TrueQ[verify],SpinLayerGAPBackend`CompareGAPProjectionEntries[
      entry,{0,True,True,held,ref},"Tolerance"->tol],Missing["NotChecked"]];
    If[TrueQ[verify]&&!TrueQ[cmp["EquivalentQ"]],Throw[$Failed,"Layer2D"]];
    {matrices,cmp}
  ]],{descriptors,references}];
  {results[[All,1]],<|"ProjectionSource"->"GAP","GAPExecutedQ"->True,
    "GAPImplementation"->("GAPImplementation"/.opts),"GAPRunReports"->{run["Report"]},
    "GAPDescriptorCount"->Length[run["Entries"]],
    "GAPCacheComparison"->If[TrueQ[verify],AssociationThread[descriptors,results[[All,2]]],<||>],
    "GAPCacheAgreementQ"->If[TrueQ[verify],True,Missing["NotChecked"]]|>}
];

nativeFinite[id_,kind_,match_,opts_] := Module[
  {k0,k1,sel,dual=kind==="Double",nu,refs,ops,spin,tab,els,seed,phases,variation,
   recipes,rows,types,w,raw,meta=<||>,forced=ListQ[opts],a,b,keys,all},
  {k0,k1,sel}=match;
  {nu,refs}=nativeTable["Bindings"][[3,sel[[1]]]];
  recipes=nativeTable["Bindings"][[4,sel[[3]]]];
  {ops,spin,tab}=nativeOps[id,refs,dual];
  els=MapThread[ReplacePart[#1,1->#2]&,{ops,spin}];
  seed=nativeProjection[sel[[2]]];
  If[forced,
    {all,meta}=nativeGap[{nativeDescriptor[Take[els,nu],tab,dual,k0]},{seed},opts];
    seed=First[all]];
  phases=nativePhase[k0,#]& /@ ops[[1;;nu,3]];
  variation=nativePhase[k1-k0,#]& /@ ops[[All,3]];
  If[nu<Length[ops],w=nativeWigner[els,nu,tab,dual]];
  {a,b}={Range[nu],Range[nu+1,Length[ops]]};
  keys=Range[Length[recipes]];
  types=AssociationThread[keys,Replace[recipes[[All,2]],2->"x",{1}]];
  rows=AssociationThread[keys,Table[
    raw=MapThread[Times,{variation,nativeAssemble[recipe,seed,w,phases,k0,forced]}];
    {AssociationThread[a,Take[raw,nu]],
     If[b==={},Nothing,AssociationThread[b,Drop[raw,nu]]]},
    {recipe,recipes}]];
  Join[<|"op"->AssociationThread[a,Take[ops,nu]],"aop"->AssociationThread[b,Drop[ops,nu]],
    "type"->types,"corep"->rows,"cht"->((Tr/@First[#])&/@rows),
    "IntertwinerMethod"->If[forced,"Appendix A, Eqs. (A.3)-(A.5)","Layer2D exact N"]|>,meta]
];

(* Retain the continuous C-infinity induction and the package's family API.
   The stored seeds are in Layer2D operation order, not legacy H-Q order. *)
nativeCollinear[id_,kind_,match_,opts_] := Module[
  {k0,k1,sel,sources,seeds,elements,structure,descs,projs,meta=<||>,map,prepared,
   name=nativeRow[id][[1]],result},
  {k0,k1,sel}=match;
  seeds=nativeTable["Bindings"][[3,sel[[1]]]];
  sources=Take[{"Lambda1","UnitaryFinitePart"},Length[seeds]];
  structure=CollinearCInfinity`CollinearLittleStructure[nativeHQ[id],k1];
  elements=First[nativeOps[id,#[[2]],False]]&/@seeds;
  If[!And@@MapThread[Sort[#1]===Sort[structure[#2]]&,{elements,sources}],
    Throw[$Failed,"Layer2D"]];
  structure=Join[structure,AssociationThread[sources,elements]];
  descs=If[ListQ[opts],CollinearCInfinity`FiniteProjectiveDescriptor[#,k0]&/@elements,
    seeds[[All,1]]];
  projs=nativeProjection/@seeds[[All,1]];
  If[ListQ[opts],{projs,meta}=nativeGap[descs,projs,opts]];
  map=AssociationThread[descs,({0,True,True,Map[Tr,#,{2}],#}&/@projs)];
  prepared=CollinearCInfinityOptimized`AttachCollinearFiniteRepresentations[
    <|"SLG"->name,"k"->k1,"Structure"->structure,"FiniteSources"->sources,
      "ProjectiveDescriptors"->AssociationThread[sources,descs]|>,map];
  If[!AssociationQ[prepared],Throw[$Failed,"Layer2D"]];
  result=CollinearCInfinityOptimized`CollinearCInfinityCorepPrepared[prepared,kind];
  If[AssociationQ[result],Join[result,meta],$Failed]
];

nativeCalculate[id_,k_,kind_,opts_:None] := Catch[Module[
  {match,row=nativeRow[id],result},
  match=nativeMatch[id,k,kind];
  If[match===$Failed,Return[$Failed]];
  result=If[row[[5]]==="Collinear",
    nativeCollinear[id,kind,match,opts],nativeFinite[id,kind,match,opts]];
  If[!AssociationQ[result],Return[$Failed]];
  Join[<|"ProjectionSource"->"Layer2D","ProjectionStorage"->"SharedExactWXF",
    "GAPExecutedQ"->False|>,result,SpinLayerGroupIDs[row[[1]]],
    <|"k"->k,"AssemblyK"->match[[2]],"ValueKind"->kind|>]
],"Layer2D"];
