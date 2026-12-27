(* For a scalar autonomous equation u'' + F(u) == 0 the invariant is
   u'^2 + 2 Integrate[F(u),u]. Preserve its source guard and phase. *)
conservativePotential[orig_] := Module[
 {u=orig["Target"],z=orig["Variable"],res,x,v,force,mass},
 If[Lookup[orig,"Assumptions",True]=!=True ||
    DeleteCases[Lookup[orig,"InputDenominators",{}],_?NumberQ]=!={} ||
    KeyExistsQ[orig,"OriginalPDE"] || Lookup[orig,"Domain",Complexes]=!=Complexes,
    Return[None]];
 res=Expand[residual[Lookup[orig,"Residual",Lookup[orig,"Equation"]]] /.
    {D[u,{z,2}]->v,u->x}];
 If[!FreeQ[res,z] || !PolynomialQ[res,{x,v}] || Exponent[res,v]=!=1,Return[None]];
 mass=Coefficient[res,v];
 If[!NumberQ[mass] || mass===0,Return[None]];
 force=Expand[(res/.v->0)/mass];
 With[{potential=2 Sum[Coefficient[force,x,j] x^(j+1)/(j+1),
     {j,0,Max[0,Exponent[force,x]]}]},
  <|"Variable"->x,"Potential"->potential,"Force"->force|>]
];

energyReduce[expr_] := Module[{fraction=Together[TrigToExp[expr]],den},
 den=ellipticReduce[Denominator[fraction]];
 If[den===0,Return[Indeterminate]];
 Factor[Cancel[ellipticReduce[Numerator[fraction]]/den]]
];

(* Distinct parameterizations may lie on the same level. Keep their guards. *)
energyCertificate[model_Association,{formula_,{eqs_,_}},z_] := Module[
 {x=model["Variable"],potential=model["Potential"],rules,value,energy,
  force=model["Force"],a,b,critical,tag},
 rules=Cases[eqs,Equal[l_Symbol,r_]/;l=!=z && FreeQ[r,l|z]:>(l->r)];
 value=formula/.rules;
 If[FreeQ[value,z],Return[<|"kind"->"equilibrium"|>]];
 a=Coefficient[force,x]; b=-Coefficient[force,x,3];
 energy=energyReduce[(D[value,z]^2+(potential/.x->value))/.rules];
 If[!FreeQ[energy,z] && (b/.rules)=!=0,
   critical=Factor[(a/.rules)^2/(2 (b/.rules))];
   If[FreeQ[critical,Indeterminate|_DirectedInfinity] &&
      Expand[Numerator[Together[energy-critical]]]===0,energy=critical]];
 If[!FreeQ[energy,z|Indeterminate|_DirectedInfinity],Return[None]];
 tag="level";

 If[Expand[force-a x+b x^3]===0,
    critical=Factor[2 (b/.rules) energy-(a/.rules)^2];
    tag=Which[TrueQ[(b/.rules)===0],"linear",
      energy===0 && TrueQ[(a/.rules)===0],"pole",
      energy===0,"zero-energy",critical===0,"double-root",True,"level"]];
 <|"kind"->tag,"value"->ToString[energy,InputForm]|>
];
energyCertificate[_,_,_]:=None;

(* Return the normal form parameters only when the reduction is exact. *)
quarticParameters[model_Association] := Module[
 {x=model["Variable"],force=model["Force"],a,b},
 a=Coefficient[force,x]; b=-Coefficient[force,x,3];
 If[Expand[force-a x+b x^3]===0 && b=!=0,{a,b},None]];
quarticParameters[_]:=None;
