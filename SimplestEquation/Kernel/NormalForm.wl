(* Exact parameter charts for rational functions of a common generator.
   Never divide by a leading coefficient. A zero leading term is admissible.
   The original domain, including holes, is part of every chart. *)
normalFraction[expr_,vars_] := Module[{walk,placeholder,restore={}},
 placeholder[e_]:=placeholder[e]=With[{c=Unique[]},AppendTo[restore,c->e];c];
 walk[e_] /; FreeQ[e,Alternatives@@vars]:=With[{c=If[NumberQ[e]||Head[e]===Symbol,e,placeholder[e]]},{c,1,c}];
 walk[e_Plus]:=Module[{pairs=walk/@(List@@e),factors,common},
   factors=Map[Function[d,Association[Map[
     Function[t,If[MatchQ[t,Power[_,_Integer?Positive]],First[t]->Last[t],t->1]],
     If[Head[d]===Times,List@@d,{d}]]]],pairs[[All,2]]];
   common=Merge[factors,Max];
   {Total[MapThread[Function[{pair,fac},First[pair] Times@@KeyValueMap[
      Function[{base,n},base^(n-Lookup[fac,base,0])],common]],{pairs,factors}]],
    Times@@KeyValueMap[Power,common],Total[pairs[[All,3]]]}];
 walk[e_Times]:=Times@@(walk/@(List@@e));
 walk[Power[e_,n_Integer]]:=With[{a=walk[e]},
   Append[If[n<0,Reverse[Take[a,2]],Take[a,2]]^Abs[n],a[[3]]^n]];
 walk[e_]:={e,1,e};
 {walk[expr],restore}
];

generatorChart[expr_,z_,encode_] := Module[
 {x,v,trig,ell,args,arg,rate,kind,vars,body,basis,frac,coeff,back,restore,keys,original,base,exps,normalized=expr},
 If[FreeQ[expr,z],Return[<|"kind"->"constant","basis"->{},"terms"->{{{{0},encode[expr]}},{{{0},"1"}}}|>]];
 trig=DeleteDuplicates[Cases[expr,t:(Sinh|Cosh|Coth|Csch|Tanh|Sech|Cos|Sin|Cot|Tan)[a_]/;!FreeQ[a,z]:>t,Infinity]];
 ell=DeleteDuplicates[Cases[expr,t:(WeierstrassP|WeierstrassPPrime)[a_,_]/;!FreeQ[a,z]:>t,Infinity]];
 exps=DeleteDuplicates[Cases[expr,E^a_/;!FreeQ[a,z]:>a,Infinity]];
 vars={x};
 Which[
  trig=!={},
   args=DeleteDuplicates[First/@trig];
   If[Length[args]>1,
     (* Different expansion depths can change the spelling of the same
        radicand. Compare arguments exactly, retaining all original holes. *)
     If[Length[DeleteDuplicates[Together /@ args]]!=1,Return[Null]];
     normalized=expr/.(Function[t,t->First[args]]/@Rest[args])];
   arg=First[args];rate=If[FreeQ[trig,_Cos|_Sin|_Cot|_Tan],1,I];
   If[rate===I && !FreeQ[trig,_Sinh|_Cosh|_Coth|_Csch|_Tanh|_Sech],Return[Null]];
   If[!PolynomialQ[arg,z] || Exponent[arg,z]!=1,Return[Null]];
   body=normalized/.{Sinh[arg]->(x^2-1)/(2 x),Cosh[arg]->(x^2+1)/(2 x),
    Coth[arg]->(x^2+1)/(x^2-1),Csch[arg]->2 x/(x^2-1),
    Tanh[arg]->(x^2-1)/(x^2+1),Sech[arg]->2 x/(x^2+1),
    Cos[arg]->(x^2+1)/(2 x),Sin[arg]->(x^2-1)/(2 I x),
    Cot[arg]->I (x^2+1)/(x^2-1),Tan[arg]->(x^2-1)/(I (x^2+1))};
   kind="exponential";basis={Exp[rate arg]},
  Length[exps]===1 && PolynomialQ[First[exps],z] && Exponent[First[exps],z]===1,
   basis={Exp[First[exps]]};body=expr/.First[basis]->x;kind="exponential",
  ell=!={},
   args=DeleteDuplicates[List@@@ell];
   If[Length[args]>1 && Length[DeleteDuplicates[Together /@ args]]!=1,Return[Null]];
   basis={WeierstrassP@@First[args],WeierstrassPPrime@@First[args]};
   vars={x,v};body=expr/.(Function[t,t->If[Head[t]===WeierstrassP,x,v]]/@ell);kind="elliptic",
  True,body=expr/.z->x;basis={z};kind="rational"];
 If[!FreeQ[body,z],Return[Null]];
 {frac,restore}=normalFraction[body,vars];
 original=Last[frac];frac=Take[frac,2];base=vars;
 If[!AllTrue[frac,PolynomialQ[#,vars]&] || Last[frac]===0,Return[Null]];
 coeff=CoefficientRules[#,vars]&/@frac;

 If[kind==="exponential",
  keys=Flatten[Keys/@coeff];
  If[keys==={},Return[Null]];
  coeff=Map[Function[r,{First[First[r]]-Min[keys]}->Last[r]],coeff,{2}];
  If[AllTrue[Flatten[Keys/@coeff],EvenQ],
    base={x^2};basis=basis^2;coeff=Map[Function[r,(First[r]/2)->Last[r]],coeff,{2}]]];
 (* Reverse the polynomial encoding and check equality before restoring the
    opaque coefficients. This proves the identity without assumptions on them. *)
 back=(FromCoefficientRules[#,vars]/.Thread[vars->base])&/@coeff;
 If[TrueQ[Last[back]===0] || Together[First[back]-original Last[back]]=!=0,Return[Null]];
 <|"kind"->kind,"basis"->(encode/@basis),
   "terms"->Map[Function[r,{First[r],encode[Last[r]/.restore]}],coeff,{2}]|>
];

(* Keys apply to complete conjunctions. Keep disjunctions as opaque clauses.
   Never use a projection onto ODE parameters to discard a solution. *)
guardAtoms[guard_] := If[Head[guard]===And,List@@guard,If[guard===True,{},{guard}]];
guardKeys[guard_] := Sort[DeleteDuplicates[
   ToString[displayClauseKey[#],InputForm]& /@ Flatten[displayGuardParts[guard],1]]];
sourceGuard[f_] := And@@Lookup[f,{"Conditions","ParameterCondition","ParameterDomainCondition"},True];
fullGuard[f_] := sourceGuard[f] && Lookup[f,"DomainCondition",True] && Lookup[f,"RealityCondition",True];

(* Each definition remains in its own conjunction. Opaque alternatives are
   not distributed. On timeout, use the original conjunction. *)
reducedGuardKeys[guard_,z_] := Module[{parts},
 parts=Last[compactDisplay[0,guard,z]];
 Sort[DeleteDuplicates[ToString[displayClauseKey[#],InputForm]& /@ Flatten[parts,1]]]
];

(* Factor repeated subexpressions after verification. The local names are
   presentation only. The original formula and guards remain authoritative. *)
compactDefinitions[expression_,reservedNames_List] := Module[
 {body=expression,definitions={},counts,candidate,name,serial=0,gain,expand},
 (* A definition must not move any term outside its variable scope. *)
 If[!FreeQ[expression,_Function|_Slot|_SlotSequence|_Root|_Integrate|_Sum|_Product|
     _Limit|_Inactive|_Module|_Block|_With|_Pattern|_Derivative],Return[None]];
 gain[term_,count_]:=(LeafCount[term]-1)(count-1)-3;
 While[True,
   counts=Counts[Cases[body,e:(Plus[__]|Times[__]|Power[_,_]|_Symbol[__]) /;
     LeafCount[e]>4 :> e,{1,Infinity}]];
   candidate=SelectFirst[
     SortBy[Keys[counts],-gain[#,counts[#]]&],
     gain[#,counts[#]]>0&,None];
   If[candidate===None,Break[]];
   name=NestWhile[
      ("F"<>ToString[++serial])&,"",
      #==="" || MemberQ[reservedNames,#] || MemberQ[reservedNames,"semNamed"<>#] || MemberQ[reservedNames,
        StringInsert[#,"_",2]]&];
   With[{local=Symbol["SimplestEquation`Private`semNamed"<>name]},
     AppendTo[definitions,local->candidate];
     body=body/.(candidate->local)]];
 If[definitions==={},Return[None]];
 (* Remove definitions made unreachable by a later replacement. *)
 definitions=Reverse[Last[Fold[
   Function[{state,rule},If[FreeQ[First[state],First[rule]],state,
     {Append[First[state],Last[rule]],Append[Last[state],rule]}]],
   {{body},{}},Reverse[definitions]]]];
 expand=Fold[ReplaceAll,body,Reverse[definitions]];
 If[expand=!=expression ||
    LeafCount[body]+Total[LeafCount/@definitions]>=LeafCount[expression],Return[None]];
 <|"Formula"->body,"Definitions"->definitions|>
];

(* Symbolic normalization of a formula and its presentation conditions. *)
(* Presentation only. Normalize a polynomial up to a nonzero rational
   scalar. For rational functions keep the denominator and only swap sides.
   Never combine clauses across alternatives or divide by a parameter. *)
displayClauseKey[c_] := Module[{lhs,rhs,p,vars},
 If[!MatchQ[c,_Equal|_Unequal] || Length[c]!=2,Return[c]];
 {lhs,rhs}=List@@c;
 If[LeafCount[c]<100 && FreeQ[c,_Real] &&
    FreeQ[c,Power[_,n_]/;!IntegerQ[n]||n<0||n>20],
   vars=Variables[{lhs,rhs}];
   If[vars=!={} && AllTrue[vars,Head[#]===Symbol&] && PolynomialQ[lhs,vars] && PolynomialQ[rhs,vars],
     p=TimeConstrained[Last[FactorTermsList[lhs-rhs]],.2,$Failed];
     If[p=!=$Failed,Return[{Head[c],Sort[{p,Expand[-p]}]}]]]];
 {Head[c],Sort[{lhs,rhs}]}];
displayClauses[cond_And] := DeleteDuplicatesBy[DeleteCases[List@@cond,True],displayClauseKey];

(* A product or quotient is finite and nonzero only if all its factors
   are nonzero. Apply this only to explicit zero exclusions, never to sums. *)
displayNonzero[x_Times] := Flatten[displayNonzero /@ (List@@x)];
displayNonzero[Power[x_,n_]] /; (IntegerQ[n] || Head[n]===Rational) && n!=0 := displayNonzero[x];
displayNonzero[x_] := {x!=0};
displayGuardParts[condition_] := Module[{parts,params},
 parts=If[Head[condition]===And,List@@condition,{condition}];
 parts=Flatten[Replace[parts,{Unequal[x_,0]:>displayNonzero[x],
    Unequal[0,x_]:>displayNonzero[x]},{1}]];
 parts=DeleteDuplicatesBy[DeleteCases[parts,True],displayClauseKey];
 params=Select[parts,Head[#]===Equal&];
 {params,Select[parts,Head[#]=!=Equal&]}];

(* Triangular elimination is local to one conjunction. A definition is
   retained while its right hand side is propagated through the other rows.
   No division by an unknown coefficient and no choice of a root. *)
displayDefinition[eq_Equal,z_] /; Length[eq]==2 := Module[{a=First[eq],b=Last[eq]},
 Which[Head[a]===Symbol && a=!=z && FreeQ[b,a|z],a->b,
       Head[b]===Symbol && b=!=z && FreeQ[a,b|z],b->a,
       True,Nothing]];
displayDefinition[_,_]:=Nothing;

displayReduction[formula_,cond_,z_] := Module[
 {parts,defs={},opts,rule,res,den,base,eqs,domain,updated},
 base={formula,displayGuardParts[cond]};
 If[LeafCount[{formula,cond}]>2400 || !FreeQ[cond,_Or|_Piecewise|_ConditionalExpression],Return[base]];
 parts=Join@@Last[base];
 den=Cases[{formula,parts},Power[x_,n_?Negative]:>x!=0,Infinity];
 parts=DeleteDuplicates[Join[parts,den]];
 While[True,
   opts=displayDefinition[#,z]& /@ parts;
   If[opts==={},Break[]];
   rule=First@MinimalBy[opts,LeafCount[Last[#]]&];
   If[LeafCount[Last[rule]]>45,Break[]];
   updated=Quiet[{parts,defs}/.rule];
   If[LeafCount[updated]>4000 || !FreeQ[updated,Indeterminate|_DirectedInfinity|False],Return[base]];
   {parts,defs}=updated;
   parts=DeleteCases[parts,True];
   AppendTo[defs,rule]];
 res=Quiet[formula/.defs];
 If[!FreeQ[res,Indeterminate|_DirectedInfinity],Return[base]];
 {eqs,domain}=displayGuardParts[And@@parts];
 {res,{Join[Equal@@@defs,eqs],domain}}];
compactDisplay[formula_,cond_,z_] := TimeConstrained[
 displayReduction[formula,cond,z],2,{formula,displayGuardParts[cond]}];

(* The structural renderer skips broad simplification. Bounded factoring
   still keeps exact, moderately sized zero equations readable. *)
factorDisplayEquality[expr_] := Module[{factored},
 If[LeafCount[expr]>240 || FreeQ[expr,_Plus] || !FreeQ[expr,_Real] ||
   !FreeQ[expr,Power[_,exponent_?Negative]],Return[expr]];
 factored=Quiet[TimeConstrained[Factor[expr],.15,expr]];
 If[LeafCount[factored]<LeafCount[expr],factored,expr]
];

(* Rename only local ansatz coordinates. The same simultaneous substitution
   is used for the formula, its whole guard and definitions. *)
presentationLocal[expression_,protected_] := DeleteDuplicates[Cases[expression,s_Symbol /;
   StringMatchQ[SymbolName[s],"semA"~~DigitCharacter..~~RepeatedNull["x"]] &&
   !MemberQ[protected,SymbolName[s]] :> s,{0,Infinity}]];

presentationCoordinateRules[formula_,parts_,protected_] := Module[
 {formulaSlots,otherSlots,reserved,targets,displaced,spare,context},
 formulaSlots=presentationLocal[formula,protected];
 If[formulaSlots==={},Return[{}]];
 context=Context[Evaluate[First[formulaSlots]]];
 If[!AllTrue[formulaSlots,Context[#]===context&],Return[{}]];
 otherSlots=Complement[presentationLocal[parts,protected],formulaSlots];
 reserved=Join[protected,SymbolName /@ Select[otherSlots,Context[#]=!=context&]];
 targets=Take[DeleteCases[Table["semA"<>ToString[i],{i,Length[formulaSlots]+Length[reserved]}],
   Alternatives@@reserved],Length[formulaSlots]];
 targets=Symbol[context<>#]& /@ targets;
 displaced=Intersection[otherSlots,targets];
 spare=Complement[formulaSlots,targets];
 Join[Thread[formulaSlots->targets],Thread[displaced->Take[spare,Length[displaced]]]]
];

(* A candidate pair shares an unsigned expression tree. The signed result
   is accepted only if both substitutions recover the original trees. *)
presentationUnsigned[e_] := Which[
 MatchQ[e,_Integer|_Rational|_Real] && TrueQ[e<0],-e,
 Head[e]===Times && MatchQ[First[e],_Integer|_Rational|_Real] && TrueQ[First[e]<0],-e,
 True,e
];
presentationSignShape[e_] := With[{u=presentationUnsigned[e]},
 If[AtomQ[u],u,
   With[{h=Head[u],children=presentationSignShape /@ (List@@u)},
     {h,If[MemberQ[Attributes[h],Orderless],Sort[children],children]}]]];
presentationSignMerge[a_,b_,sign_] := Module[{walk,result},
 walk[x_,y_] /; x===y := x;
 walk[x_,y_] /; x===-y := sign x;
 walk[x_,y_] := Module[{head=Head[x],u,v},
   If[AtomQ[x]||AtomQ[y]||head=!=Head[y]||Length[x]=!=Length[y],Throw[$Failed]];
   {u,v}=List@@@{x,y};
   If[MemberQ[Attributes[head],Orderless],{u,v}=SortBy[#,presentationSignShape]& /@ {u,v}];
   Apply[head,MapThread[walk,{u,v}]]
 ];
 result=Catch[walk[a,b]];
 If[result=!=$Failed && !FreeQ[result,sign] && (result/.sign->1)===a && (result/.sign->-1)===b,
   result,$Failed]
];
