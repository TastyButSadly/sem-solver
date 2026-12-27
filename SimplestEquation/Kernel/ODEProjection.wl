(* Exact projection of polynomial systems onto designated dependent coordinates.
   The parameter complement is never pivoted. Each node represents a union of
   graphs; a zero leading coefficient lowers the degree on a separate node. *)
odeProject[polys_,vars_,guard_:True] := Module[{visit,nodes=0,leaf,clearGuard},
 (* At each linear pivot the new denominator is guarded separately. Keep
    previous inequalities polynomial so later zero strata are safe to visit. *)
 clearGuard[expr_]:=expr/.{
   HoldPattern[Unequal[l_,r_]]:>(Numerator[Together[l-r]]!=0),
   HoldPattern[Equal[l_,r_]]:>(Numerator[Together[l-r]]==0)};
 leaf[es_,xs_,g_,rules_]:=Module[{cond,rr,zeros},
   cond=g && And@@(#==0& /@ es);
   cond=TimeConstrained[Simplify[cond],0.1,cond];
   If[cond===False,Return[{}]];
   zeros=Cases[If[Head[cond]===And,List@@cond,{cond}],HoldPattern[Equal[t_Symbol,0]]:>(t->0)];
   (* Back substitution must test the denominator before evaluating a quotient.
      Earlier pivots may become singular on a later zero-dimensional component. *)
   rr={};
   Do[With[{frac=Together[Last[r]]},
     With[{den=Denominator[frac]/.rr/.zeros},
       If[TrueQ[den==0],rr=$Failed;Break[]];
       PrependTo[rr,First[r]->((Numerator[frac]/.rr/.zeros)/den)]]],
     {r,Reverse[rules]}];
   If[rr===$Failed,Return[{}]];
   {<|"Rules"->rr,"Condition"->cond,"Remaining"->xs,
     "Unresolved"->Intersection[xs,constantSymbols[cond]]|>}];
 visit[ps_,xs_,g_,rules_]:=Module[{es,pivots,e,x,n,c,d,b,rest,roots,lower,split,known,score,scale,reduced,scales},
   If[g===False,Return[{}]];
   es=DeleteDuplicates[DeleteCases[Factor/@ps,0]];
   If[AnyTrue[es,NumberQ],Return[{}]];
   If[xs==={}||es==={}||++nodes>400,Return[leaf[es,xs,g,rules]]];
   known=Flatten[(profileFactors[Numerator[Together[#]]]&)/@Cases[If[Head[g]===And,List@@g,{g}],Unequal[t_,0]:>t]];
   es=DeleteDuplicates[Map[Function[t,Times@@Complement[profileFactors[t],known]],es]];
   If[MemberQ[es,1],Return[{}]];
   (* Reduce the other equations modulo a pure quadratic scale before
      branching. A nonzero constant term forces the leading coefficient. *)
   scale=SelectFirst[Flatten[Table[{f,v},{f,es},{v,xs}],1],
     Function[p,With[{f=p[[1]],v=p[[2]]},
       Exponent[f,v]===2 && Coefficient[f,v,1]===0 &&
       NumberQ[f/.v->0] && (f/.v->0)=!=0 &&
       AnyTrue[DeleteCases[es,f],Exponent[#,v]>=2&]]],None];
   If[scale=!=None,
     {e,x}=scale;c=Coefficient[e,x,2];
     reduced=Numerator[Together[PolynomialRemainder[Expand[#],Expand[e],x]]]& /@ DeleteCases[es,e];
     Return[visit[Prepend[reduced,e],xs,g&&c!=0,rules]]];
   score[f_,v_,k_]:=With[{lc=Coefficient[f,v,k]},
     Which[NumberQ[lc]||Complement[profileFactors[lc],known]==={},0,
      NumberQ[f/.v->0] && (f/.v->0)=!=0 && (k===1||Coefficient[f,v,1]===0),1,True,2]];
   (* Leave pure scale variables until the other coordinates have been
      solved. This avoids imposing incidental restrictions on ODE parameters. *)
   scales=Select[xs,Function[v,AnyTrue[es,Function[f,Exponent[f,v]===2 &&
     Coefficient[f,v,1]===0 && NumberQ[f/.v->0] && (f/.v->0)=!=0 &&
     Intersection[constantSymbols[Coefficient[f,v,2]],xs]==={}]]]];
   pivots=Flatten[Table[If[PolynomialQ[f,v]&&MemberQ[{1,2},Exponent[f,v]],
     With[{k=Exponent[f,v]},{{k,score[f,v,k],LeafCount[f],f,v}}],{}],
     {v,xs},{f,es}],2];
   If[pivots==={},Return[leaf[es,xs,g,rules]]];
   {n,split,d,e,x}=First@MinimalBy[pivots,Function[t,{If[MemberQ[scales,Last[t]],1,0],If[MemberQ[scales,Last[t]],-First[t],First[t]],t[[2]],t[[3]]}]];
   c=Coefficient[e,x,n];d=Coefficient[e,x,0];b=Coefficient[e,x,1];rest=DeleteCases[es,e];
   lower=If[split===1||NumberQ[c]||Complement[profileFactors[c],known]==={}, {},
     visit[Join[rest,{c,Expand[e-c x^n]}],xs,g&&c==0,rules]];
   roots=If[n===1,{Cancel[-d/c]},DeleteDuplicates[(-b+# Sqrt[Factor[b^2-4c d]])/(2c)& /@ {-1,1}]];
   Join[lower,Flatten[Map[Function[r,With[{sub=x->r},
     If[n===2,
      leaf[rest/.sub,DeleteCases[xs,x],(g&&c!=0)/.sub,Append[rules,sub]],
      visit[Numerator[Together[#]]& /@ (rest/.sub),DeleteCases[xs,x],clearGuard[(g&&c!=0)/.sub],Append[rules,sub]]]]],roots],1]]];
 DeleteDuplicates[visit[polys,vars,guard,{}]]];

odeChartBranches[chart_,u_,limit_:30] := Module[{coords,raw,build,timedOut,failed},
 coords=Intersection[u["Coordinates"],constantSymbols[chart]];
 build[bs_]:=Map[Function[br,With[{r=br["Rules"]},
   Join[br,<|"Profile"->Collect[chart["Relation"]/.r,u["States"],Factor],
    "Flow"->(chart["Flow"]/.r),"Domain"->(chart["Domain"]/.r),
    "Squared"->chart["Squared"],"ChartID"->chart["ChartID"]|>]]],bs];
 raw=TimeConstrained[Check[odeProject[chart["Equations"],coords,chart["Guard"]],$Failed,{Power::infy,Infinity::indet}],limit,$Aborted];
 timedOut=raw===$Aborted;failed=raw===$Failed;
 If[timedOut||raw===$Failed,raw={<|"Rules"->{},"Condition"->(chart["Guard"]&&And@@(#==0& /@ chart["Equations"])),
 "Remaining"->coords,"Unresolved"->coords|>}];
 Map[Function[br,Module[{un=br["Unresolved"],guardOnly,status},
   guardOnly=un=!={} && FreeQ[br["Condition"],_Not|_Implies|_Equivalent] &&
      AllTrue[Cases[br["Condition"],_Equal,{0,Infinity}],Intersection[constantSymbols[#],un]==={}&] &&
      FreeQ[br["Condition"],_Less|_Greater|_GreaterEqual|_LessEqual|_Inequality] &&
      AllTrue[un,Function[v,!FreeQ[Cases[br["Condition"],_Unequal,{0,Infinity}],v]]];
   status=Which[timedOut,"Timeout",failed,"ArithmeticFailure",un==={},"Explicit",
    guardOnly,"RestrictedParameters",True,"ResidualConditions"];
   Join[br,<|"Status"->status,"Unresolved"->If[guardOnly,{},un],
    "RestrictedParameters"->If[guardOnly,un,{}]|>]]],build[raw]]];

(* Project a displayed formula together with its guard. Symbols occurring in
   the formula are coordinates of the solution and must remain visible. *)
projectSolutionGuard[guard_,keep_,domain_] := Replace[
 projectGuardResult[guard,keep,domain],_Failure->$Failed];

(* Over an infinite field a finite union of proper polynomial zero sets
   cannot cover the whole affine space. Preserve every coefficient stratum. *)
projectOpenGuard[query_,variables_] := Module[{parts=guardAtoms[query],open,fixed},
 open=Select[parts,!FreeQ[#,Alternatives@@variables]&];
 If[!AllTrue[open,MatchQ[#,Unequal[_,0]|Unequal[0,_]]&],Return[$Failed]];
 fixed=Complement[parts,open];
 And@@Join[fixed,Map[Function[condition,
   Or@@Map[Last[#]!=0&,CoefficientRules[Expand[Subtract@@(List@@condition)],variables]]],open]]
];

(* Remove monic linear pivots before calling quantifier elimination. The
   coefficient can be any exact nonzero number. A real pivot retains a
   reality condition on its value. No parameter stratum is split. *)
projectLinearPivots[query_,variables_,domain_] := Module[{result=query,active=variables,pivot,eq,x,value},
 While[active=!={} && result=!=False,
   pivot=SelectFirst[
      Tuples[{Cases[guardAtoms[result],_Equal],active}],
      Function[pair,With[{p=Subtract@@(List@@First[pair]),v=Last[pair]},
        Exponent[p,v]===1 && NumberQ[Coefficient[p,v]] && Coefficient[p,v]=!=0]],
      None];
   If[pivot===None,Break[]];
   {eq,x}=pivot;
   With[{p=Subtract@@(List@@eq)},
     value=Expand[-(p/.x->0)/Coefficient[p,x]]];
   result=And@@(DeleteCases[guardAtoms[result],eq]/.(x->value));
   If[domain===Reals,result=result && Element[value,Reals]];
   active=DeleteCases[active,x]];
 result
];

projectGuardResult[guard_,keep_,domain_] := Module[
 {variables, clauses, active, fixed, polynomial, denominators, query, result,
  encode, decode={}, forms, atoms, relations, quantify},
 If[!MemberQ[{Complexes,Reals},domain],Return[Failure["Domain",<||>]]];
 variables=Complement[constantSymbols[guard],keep];
 If[variables==={},Return[guard]];
 clauses=guardAtoms[guard] /. e:Element[t_,d_] /;
    (d===domain || (domain===Reals && d===Complexes)) &&
    (MatchQ[t,_Symbol] || (Head[t]===Alternatives && VectorQ[List@@t,MatchQ[#,_Symbol]&])) :> True;
 active=Select[clauses,!FreeQ[#,Alternatives@@variables]&];
 fixed=Complement[clauses,active];
 If[active==={},Return[And@@fixed]];
 relations=If[domain===Reals,Equal|Unequal|Less|LessEqual|Greater|GreaterEqual,Equal|Unequal];
 atoms=DeleteDuplicates[Cases[active,c:(_Equal|_Unequal|_Less|_LessEqual|_Greater|_GreaterEqual) :> c,{0,Infinity}]];
 If[!AllTrue[atoms,MatchQ[Head[#],relations] && Length[#]===2&] ||
    !FreeQ[active,_Not|_Implies|_Equivalent|_Xor] ||
    !AllTrue[active /. Thread[atoms->True],BooleanQ],
   Return[Failure["Predicate",<||>]]];
 polynomial=Together[Subtract@@(List@@#)]& /@ atoms;
 denominators=MapThread[DeleteDuplicates[Join[{Denominator[#2]},
   Cases[#1,Power[t_,n_Integer?Negative]:>t,Infinity]]]&,{atoms,polynomial}];
 (* Treat functions of retained parameters as coefficients. Their values
    remain linked by substituting the original expressions after Reduce. *)
 encode[e_] /; Head[e]===Symbol || NumberQ[e] := e;
 encode[e_] /; FreeQ[e,Alternatives@@variables] := encode[e]=With[{c=Unique[]},AppendTo[decode,c->e];c];
 encode[e_Plus]:=Plus@@(encode/@(List@@e));
 encode[e_Times]:=Times@@(encode/@(List@@e));
 encode[Power[e_,n_Integer?NonNegative]]:=encode[e]^n;
 encode[e_]:=e;
 forms=encode /@ Join[Numerator /@ polynomial,Flatten[denominators]];
 If[!AllTrue[forms,PolynomialQ[#,constantSymbols[#]] && FreeQ[#,_Real] &&
      AllTrue[Variables[#],MatchQ[#,_Symbol]||NumberQ[#]&]&],
   Return[Failure["NonPolynomial",<||>]]];
 query=And@@active /. Thread[atoms->MapThread[
   Function[{atom,fraction,numerator,poles},
    With[{head=Head[atom],den=encode[Denominator[fraction]]},
      (And@@(#!=0& /@ (encode/@poles))) &&
       If[MemberQ[{Equal,Unequal},head],head[numerator,0],head[numerator den,0]]]],
    {atoms,polynomial,Take[forms,Length[atoms]],denominators}]];
 query=projectLinearPivots[query,variables,domain];
 quantify=Intersection[variables,constantSymbols[query]];
 result=If[quantify==={},query,projectOpenGuard[query,quantify]];
 If[result===$Failed,
   result=Quiet[TimeConstrained[Reduce[Exists[Evaluate[quantify],query],{},domain],1,$Aborted]]];
 If[result===$Aborted,Return[Failure["Timeout",<||>]]];
 If[!FreeQ[result,_Reduce|_Exists|Alternatives@@variables],Return[Failure["Unresolved",<||>]]];
 And@@Join[fixed,{result/.decode}]
];

projectedSolution[orig_,view_] := Replace[projectedSolutionResult[orig,view],_Failure->None];

projectedSolutionResult[orig_,view_] := Module[{z=orig["Variable"],keep,formula,guard},
 formula=First[view]; clauses=Flatten[Last[view],1];
 keep=constantSymbols[{Lookup[orig,"Residual",Lookup[orig,"Equation"]],
   Lookup[orig,"Assumptions",True],Lookup[orig,"WaveSubstitution",{}],
   Lookup[orig,"PDEVariables",{}],formula,z,Select[clauses,!FreeQ[#,z]&]}];
 guard=projectGuardResult[And@@clauses,keep,Lookup[orig,"Domain",Complexes]];
 If[FailureQ[guard],Return[guard]];
 <|"Formula"->formula,"Condition"->guard|>
];
