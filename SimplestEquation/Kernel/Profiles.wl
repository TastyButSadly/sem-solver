(* A free centred cubic, or an even quartic followed by a square,
   gives Y^2=4(X-b)^3/L-L g(X-b)-L^2 h. Work in X, not in a
   particular root of that cubic. Every complex cubic has a root B.
   Substituting X=B+L q^2 lifts it to a monic even quartic.
   A Riccati lift requires a double root, hence the discriminant test. *)
profileCubic[p_, scale_, singular_, count_] := Module[
 {x,v,b,g,h,phase,poly,derive,r,eqs,vars,gb,guard,wp,parameters,condition,proof,values},
 {b,g,h,phase}=Unique /@ {"offset","invariant","invariant","shift"};
 poly=4 (x-b)^3/scale-scale g (x-b)-scale^2 h;
 derive[e_] := PolynomialRemainder[Expand[v D[e,x]+D[poly,x] D[e,v]/2],v^2-poly,v];
 r=Expand[substituteJets[p["Original"],p["OriginalTarget"],p["Variable"],x,derive]];
 If[!PolynomialQ[r,{x,v}],Return[$Failed]];
 r=PolynomialRemainder[r,v^2-poly,v];
 eqs=Last /@ CoefficientRules[Expand[r],{x,v}];
 vars=DeleteDuplicates@Join[{g,h,b},constantSymbols[eqs]];
 If[!AllTrue[eqs,PolynomialQ[#,vars] && AllTrue[Last /@ CoefficientRules[#,vars],
       MatchQ[#, _Integer | _Rational]&]&],Return[$Failed]];
 gb=If[eqs==={},{},GroebnerBasis[eqs,vars]];
 If[!ListQ[gb] || MemberQ[gb,1],Return[$Failed]];
 (* All variables, including target parameters, are polynomial variables.
    Inverting a target parameter would lose its zero stratum. *)
 proof=If[gb==={},eqs==={},AllTrue[eqs,Last[PolynomialReduce[#,gb,vars]]===0&]];
 If[!TrueQ[proof],Return[$Failed]];
 (* Keep the singular stratum as a discriminant. Eliminating g from it
    creates high-degree equations even for a short profile law. *)
 {values,guard}=profileCoordinates[(Times@@(First /@ Rest[FactorList[#]])&)/@gb,{g,h,b}];
 If[singular,guard=guard && First[values]^3==27 values[[2]]^2];
 If[guard===False,Return[$Failed]];
 wp=WeierstrassP[p["Variable"]-phase,Take[values,2]];
 parameters=Append[Intersection[{b,g,h},constantSymbols[values]],phase];
 condition=p["Assumptions"]&&guard;
 <|"Source"->"OriginalCubic","Status"->"ResidualVerified","Checks"->{True,True},
   "VerificationMethod"->"PolynomialRemainder","Formula"->Last[values]+scale wp,
   "Conditions"->condition,"DomainCondition"->Element[wp,Complexes],"RealityCondition"->True,
   "DomainExistence"->"NotEstablished","CoefficientRules"->{},
   "IntegrationConstants"->parameters,"AuxiliaryConstants"->parameters,
   "ProfileScale"->scale,"ProfileParameters"->RotateRight[values],"ProfileBasis"->gb,
   "SourceCount"->count,"SingularOnly"->singular|>
];

compactPolynomialProfiles[p_, dynamic_, result_] := Module[
 {w = p["AuxiliaryTarget"], z = p["Variable"], a, poly, q, v, aux, rel, free, mode,
  groups, key, rows, scale, shifted, slot, restAssump, leadSym, auxLeadCoeff, normScale},
 If[dynamic === {} || p["Domain"] =!= Complexes || p["Autonomy"] =!= "Autonomous" ||
    MissingQ[p["Auxiliary"]] || KeyExistsQ[p["AuxiliaryInput"], "States"] ||
    Lookup[result, "Unresolved", {None}] =!= {} ||
    Lookup[Lookup[result, "Reconstruction", <||>], "Coverage", None] =!= "CompleteForRegisteredAuxiliary" ||
    !AllTrue[p["InputDenominators"], NumberQ[#] && TrueQ[# != 0] &], Return[dynamic]];
 a = Expand[p["Auxiliary"] /. {D[w, z] -> v, w -> q}];
 If[!PolynomialQ[a, {q, v}], Return[dynamic]];
 mode = Which[
   NumberQ[Coefficient[a, v, 2]] && Coefficient[a, v, 2] =!= 0 && Exponent[a, q] === 3, "Cubic",
   NumberQ[Coefficient[a, v, 2]] && Coefficient[a, v, 2] =!= 0 && Exponent[a, q] === 4, "Even",
   NumberQ[Coefficient[a, v, 1]] && Coefficient[a, v, 1] =!= 0 && Exponent[a, q] === 2, "Riccati",
   True, Return[dynamic]];
 auxLeadCoeff = Coefficient[a, v, If[mode === "Riccati", 1, 2]];
 poly = Expand[v^If[mode === "Riccati", 1, 2] - a / auxLeadCoeff];
 If[!FreeQ[poly, v | z] || !PolynomialQ[p["Relation"], w], Return[dynamic]];
 aux = CoefficientList[poly, q]; rel = CoefficientList[p["Relation"], w];
 (* Accept BOTH centered/monic canonical auxiliaries AND full free-coefficient polynomials! *)
 If[!Switch[mode,
   "Cubic", (MatchQ[aux, {_Symbol, _Symbol, 0, 4}] || MatchQ[aux, {_Symbol, _Symbol, _Symbol, _Symbol}]) && Length[rel] === 2,
   "Even", (MatchQ[aux, {_Symbol, _Symbol, _Symbol, 0, 1}] || MatchQ[aux, {_Symbol, _Symbol, _Symbol, _Symbol, _Symbol}]) && MemberQ[{2, 3}, Length[rel]],
   "Riccati", (MatchQ[aux, {_Symbol, 0, -1 | 1}] || MatchQ[aux, {_Symbol, _Symbol, _Symbol}]) && Length[rel] === 3],
  Return[dynamic]];
 leadSym = If[MatchQ[Last[aux], _Symbol], Last[aux], None];
 If[leadSym =!= None && !TrueQ[Quiet[TimeConstrained[Simplify[leadSym != 0, p["Assumptions"]], 0.15, False]]],
  Return[dynamic]];
 restAssump = If[leadSym =!= None, stripLeadingGuard[p["Assumptions"], leadSym], p["Assumptions"]];
 free = Join[DeleteCases[rel, 0], Cases[aux, _Symbol]];
 If[!MatchQ[free, {__Symbol}] || !DuplicateFreeQ[free] ||
    !MatchQ[First[rel], _Symbol] || !MatchQ[Last[rel], _Symbol] ||
    Sort[DeleteCases[rel, 0]] =!= Sort[p["Coefficients"]] ||
    !FreeQ[{p["Original"], restAssump}, Alternatives @@ free] ||
    !FreeQ[p["Relation"] /. w -> slot, z | Head[w]], Return[dynamic]];
 (* Compute the normalized leading scale L invariant under q -> alpha*q + beta:
    - Cubic (p3 q^3): L = 4 a1 / p3 (when aux = {..., 4}, L = a1)
    - Even quartic (p4 q^4): affine L_scale = p4 / a1^2; quadratic L = a2 / p4
    - Riccati (p2 q^2): quadratic L = a2 / p2^2 (for p2 = +-1, L = a2) *)
 key[f_] := Module[{rules = Lookup[f, "CoefficientRules", {}], l, pLead, linTerm, oddLin},
   If[Lookup[f, "Source", None] =!= "ClassicalSEM" || FreeQ[f["Formula"], z] ||
      Lookup[f, "Checks", {}] =!= {True, True}, Return[None]];
   l = Last[rel] /. rules;
   pLead = Last[aux] /. rules;
   If[mode === "Even" && Length[rel] === 2,
     normScale = Quiet[Together[pLead / l^2]];
     Return[If[MatchQ[normScale, _Integer | _Rational] && normScale =!= 0, {"Affine", normScale}, None]]];
   normScale = Switch[mode,
     "Cubic", Quiet[Together[4 l / pLead]],
     "Even", Quiet[Together[l / pLead]],
     "Riccati", Quiet[Together[l / pLead^2]]];
   If[!MatchQ[normScale, _Integer | _Rational] || normScale === 0, Return[None]];
   If[mode === "Even",
     linTerm = Quiet[Together[(rel[[2]] - 2 Last[rel] aux[[4]] / (4 pLead)) /. rules]];
     If[linTerm =!= 0,
       Return[If[TrueQ[Quiet[Simplify[linTerm != 0, Lookup[f, "Conditions", True], TimeConstraint -> 0.04]]],
         {"OddCubic", normScale}, None]]];
     oddLin = Quiet[Together[(aux[[2]] - aux[[3]] aux[[4]] / (2 pLead) + aux[[4]]^3 / (8 pLead^2)) /. rules]];
     If[oddLin =!= 0,
       Return[If[TrueQ[Quiet[Simplify[oddLin != 0, Lookup[f, "Conditions", True], TimeConstraint -> 0.04]]],
         {"OddLinear", normScale}, None]]]];
   If[mode === "Riccati",
     linTerm = Quiet[Together[(rel[[2]] - Last[rel] aux[[2]] / pLead) /. rules]];
     If[linTerm =!= 0, Return[None]]];
   {"Cubic", normScale}];
 groups = GatherBy[dynamic, key];
 Flatten[Table[scale = key[rows[[1]]];
   If[scale === None, rows,
    shifted = Quiet@TimeConstrained[
      If[First[scale] === "Cubic", {profileCubic[p, Last[scale], mode === "Riccati", Length[rows]]},
       profileQuartic[p, Last[scale], First[scale], Length[rows]]], 3, $Failed];
    If[ListQ[shifted] && shifted =!= {} && AllTrue[shifted, AssociationQ], shifted, rows]], {rows, groups}], 1]
];

(* Eliminate only variables with a nonzero constant pivot. No division
   by a parameter, no choice of root and no generically valid Solve rule. *)
profileCoordinates[eqs_,coordinates_] := Module[{polys,values=coordinates,pivot,rule},
 polys=DeleteCases[Expand[eqs],0];
 Do[
   pivot=SelectFirst[polys,Exponent[#,k]===1 && NumberQ[Coefficient[#,k]] &&
      TrueQ[Coefficient[#,k]!=0]&,None];
   If[pivot=!=None,
     rule=k->Together[-(pivot/.k->0)/Coefficient[pivot,k]];
     values=values/.rule;
     polys=DeleteCases[Expand[polys/.rule],0]],
   {k,coordinates}];
 {values,And@@(#==0&/@polys)}
];

(* Vertex coordinates U=B+L w^2 remove the linear ansatz term.
   The inverse translation depresses the quartic. In the affine case
   work in U directly. A time-reversal invariant equation admits both
   signs even on the polynomial-square locus. *)
profileQuartic[p_,scale_,kind_,count_] := Module[
 {x,v,b,c,d,e,f,poly,derive,r,params,eqs,vars,gb,extra,nonzero,sat,guard,values,
  form,base,coef,branches,phase,row,condition,slope,den,free,affine=kind==="Affine"},
 {b,c,d,e,f}=Unique /@ {"offset","cubic","quadratic","linear","constant"};
 slope=If[affine,scale,1];
 params=If[affine,{f,e,d,c},{b,f,e,d,c}];
 poly=slope x^4+c x^3+d x^2+e x+f;
 derive[y_] := PolynomialRemainder[Expand[v D[y,x]+D[poly,x] D[y,v]/2],v^2-poly,v];
 form=If[affine,x,b+scale x^2];
 r=Expand[substituteJets[p["Original"],p["OriginalTarget"],p["Variable"],form,derive]];
 If[!PolynomialQ[r,{x,v}],Return[$Failed]];
 r=PolynomialRemainder[r,v^2-poly,v];
 If[!FreeQ[r,v] && Expand[r+(r/.v->-v)]=!=0,Return[$Failed]];
 eqs=Last /@ CoefficientRules[r,{x,v}];
 If[kind==="OddLinear",AppendTo[eqs,c]];
 nonzero=Switch[kind,"OddLinear",e,"OddCubic",c,_,1];
 vars=DeleteDuplicates@Join[params,constantSymbols[eqs]];
 If[!AllTrue[eqs,PolynomialQ[#,vars] && AllTrue[Last /@ CoefficientRules[#,vars],
       MatchQ[#, _Integer | _Rational]&]&],Return[$Failed]];
 gb=If[nonzero===1,GroebnerBasis[eqs,vars],
    GroebnerBasis[Append[eqs,sat nonzero-1],vars,{sat},MonomialOrder->EliminationOrder]];
 If[!ListQ[gb] || !FreeQ[gb,sat],Return[$Failed]];
 (* Elimination order need not match the order used by PolynomialReduce. *)
 gb=GroebnerBasis[gb,vars,MonomialOrder->Lexicographic];
 If[!ListQ[gb] || gb==={} || MemberQ[gb,1] ||
    !AllTrue[eqs,Last[PolynomialReduce[#,gb,vars]]===0&],Return[$Failed]];
 (* Replacing a power by its base preserves the zero set. Repeat after
    elimination to expose linear pivots hidden by repeated factors. *)
 gb=FixedPoint[Function[polys,GroebnerBasis[
    (Times@@(First /@ Rest[FactorList[#]])&)/@polys,vars]],gb,4];
 (* A factor may vanish on the entire variety, including the locus where
    its cofactor vanishes. Require a power-membership certificate. *)
 extra=Select[DeleteDuplicates[Flatten[(First /@ Rest[FactorList[#]]&)/@gb]],
     Function[factor,!MemberQ[gb,factor] &&
       AnyTrue[{2,3,4},Last[PolynomialReduce[Expand[factor^#],gb,vars]]===0&]]];
 If[extra=!={},gb=GroebnerBasis[Join[gb,extra],vars]];
 If[nonzero=!=1 && GroebnerBasis[Append[gb,nonzero],vars]==={1},nonzero=1];
 {values,guard}=profileCoordinates[gb,params];
 base=Thread[params->values];
 condition=p["Assumptions"]&&guard&&(nonzero/.base)!=0;
 If[condition===False,Return[$Failed]];
 free=Intersection[params,constantSymbols[values]];
 coef={f,e,d,c,slope}/.base;
 branches=quarticPoleCandidates[coef,p["Variable"],condition];
 Table[
   phase=First[row["Constants"]];
   den=Denominator[row["Formula"]];
   <|"Source"->"OriginalQuartic","Status"->"ResidualVerified","Checks"->{True,True},
     "VerificationMethod"->"PolynomialRemainder","Formula"->((form/.base)/.x->row["Formula"]),
     "Conditions"->condition,"DomainCondition"->(den!=0&&Element[row["Formula"],Complexes]),
     "RealityCondition"->True,"DomainExistence"->"NotEstablished","CoefficientRules"->{},
     "IntegrationConstants"->Append[free,phase],"AuxiliaryConstants"->Append[free,phase],
     "ProfileScale"->scale,"ProfileParameters"->values,"ProfileBasis"->gb,
     "ProfileKind"->kind,"SourceCount"->count|>,{row,branches}]
];
