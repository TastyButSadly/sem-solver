(* Simple representatives for an affine Riccati search. Work in the original
   dependent variable and check the polynomial identity after substitution.
   This view is supplementary. It never replaces the complete branch ledger. *)
readingProfiles[orig_, aux_, plan_List] := Module[
 {z=orig["Variable"],u=orig["Target"],w=aux["Target"],res,x,v,a,k,h,p,t,
  jet,poly,eqs,roots,guard,rows={},add,frequency,amplitude,phase,vars,flow,sign,profile,
  constants,coeffs,valid,base,check,drift},
 If[KeyExistsQ[orig,"OriginalPDE"] || Lookup[orig,"Domain",Complexes]=!=Complexes || Lookup[orig,"Assumptions",True]=!=True ||
    !MemberQ[Lookup[plan,"Monomials"],{1,w}],Return[{}]];
 flow = Expand[residual[aux["Equation"]] /. {D[w,z]->v,w->x}];
 If[!PolynomialQ[flow,{x,v}] || !MatchQ[Coefficient[flow,v],1|-1] ||
    !MatchQ[CoefficientList[Expand[(flow /. v->0)/Coefficient[flow,v]],x],{-_Symbol,0,1}],Return[{}]];
 res=Expand[residual[Lookup[orig,"Residual",Lookup[orig,"Equation"]]]];
 If[!FreeQ[res,Symbol["SEMUser`z0"]] || !FreeQ[res,x],Return[{}]];
 phase=z-Symbol["SEMUser`z0"];
 add[kind_,values_,g_,d_] := If[!TrueQ[g===False], AppendTo[rows,
   <|"Kind"->kind,"Values"->values,"Guard"->g,"Domain"->d|>]];
 base=Expand[res /. {D[u,{z,2}]->v,u->x}];
 If[!FreeQ[base,Power[_Symbol,_?Negative]] || !FreeQ[base,z] || !PolynomialQ[base,{x,v}] || Exponent[base,v]=!=1 ||
    !NumberQ[Coefficient[base,v]] || Exponent[base,x]>4,Return[{}]];
 constants=base /. v->0;
 (* Match coefficients for two normalized Riccati coordinates. *)
 Do[
   drift=If[kind==="wave",k (1-t^2),-t^2];
   jet=drift D[drift,t];
   poly=Expand[base /. {x->a t,v->a jet}];
   If[!TrueQ[(poly /. a->0)===0],Continue[]];
   p=Expand[poly/a] /. {a^2->h,k^2->x};
   If[!FreeQ[p,a|k],Continue[]];
   vars=If[kind==="wave",{h,x},{h}];
   coeffs=DeleteCases[CoefficientList[p,t],0];
   eqs=Select[coeffs,!FreeQ[#,Alternatives@@vars]&];
   If[Length[eqs]<Length[vars] || !AllTrue[eqs,PolynomialQ[#,vars]&],Continue[]];
   roots=Quiet[Solve[Thread[eqs==0],vars,Complexes]];
   If[!ListQ[roots],Continue[]];
   Do[
     amplitude=Together[h /. rules]; frequency=If[kind==="wave",Together[x /. rules],1];
     If[!FreeQ[{amplitude,frequency},h|x|_ConditionalExpression|_Root|_Real],Continue[]];
     valid=And@@(Numerator[Together[#]]!=0 && Denominator[Together[#]]!=0 & /@ {amplitude,frequency});
     guard=Simplify[valid && And@@(#==0& /@ (coeffs /. rules))];
     If[guard===False,Continue[]];
     Do[
       profile=Switch[shape,"tanh",Tanh[Sqrt[frequency] phase],
         "coth",Coth[Sqrt[frequency] phase],"pole",1/phase];
       check=And@@Table[TrueQ[FullSimplify[TrigToExp[base /.
        {x->sign Sqrt[amplitude] profile,v->D[sign Sqrt[amplitude] profile,{z,2}]}]==0,guard]],{sign,{-1,1}}];
       If[check,add[shape,{Sqrt[amplitude] profile,-Sqrt[amplitude] profile},guard,
         Switch[shape,"tanh",Cosh[Sqrt[frequency] phase]!=0,"coth",Sinh[Sqrt[frequency] phase]!=0,"pole",phase!=0]]],
       {shape,If[kind==="wave",{"tanh","coth"},{"pole"}]}],
     {rules,roots}],
   {kind,{"wave","pole"}}];
 If[Exponent[constants,x]>0,
   roots=Quiet[Solve[constants==0,x,Complexes]];
   If[ListQ[roots],Do[
     profile=Together[x /. rule];
     If[FreeQ[profile,x|_Root|_ConditionalExpression] && TrueQ[Together[constants /. rule]===0],
       guard=Simplify[And@@Cases[profile,Power[b_,n_?Negative]:>b!=0,{0,Infinity}]];
       add["constant",{profile},guard,True]],{rule,roots}]]];
 (* Lower-degree linear stratum, checked against the original residual. *)
 If[FreeQ[base, Symbol["SEMUser`c1"]|Symbol["SEMUser`c2"]],
   With[{c1=Symbol["SEMUser`c1"],c2=Symbol["SEMUser`c2"]},
     frequency=Together[Coefficient[constants,x]/Coefficient[base,v]];
     valid=And@@(#==0& /@ CoefficientList[Expand[constants-Coefficient[constants,x] x],x]);
     Do[
       guard=Simplify[valid && If[shape==="linear",frequency==0,frequency!=0]];
       If[guard===False,Continue[]];
       profile=If[shape==="linear",c1+c2 z,c1 Cos[Sqrt[frequency] z]+c2 Sin[Sqrt[frequency] z]];
       If[TrueQ[FullSimplify[(base /. {x->profile,v->D[profile,{z,2}]})==0,guard]],
          add[shape,{profile},guard,True]],{shape,{"harmonic","linear"}}]]];
 DeleteDuplicates[rows]
];
