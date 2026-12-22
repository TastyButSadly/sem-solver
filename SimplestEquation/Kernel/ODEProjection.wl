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
