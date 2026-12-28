(* A real coefficient solution is the complex algebraic solution intersected
   with real coordinates. Quantified seed conditions are resolved beforehand. *)
(* A discrete parameter assumption such as k^2==2 && k>0 determines k.
   Substituting the determined value before Reduce avoids solving a
   higher-dimensional system with a parameter that has only one point. *)
discreteParameterRules[assumptions_, variables_, domain_: Reals] := Module[
 {candidates, rules, equalities},
 equalities = Cases[assumptions, _Equal, {0, Infinity}];
 If[equalities === {}, Return[{}, Module]];
 candidates = Intersection[variables,
   DeleteDuplicates[Cases[equalities, s_Symbol /; Context[s] =!= "System`", {0, Infinity}]]];
 If[candidates === {}, Return[{}, Module]];
 rules = Quiet[TimeConstrained[Solve[assumptions, candidates, domain], $semLimits["Discrete"], $TimedOut]];
 If[!ListQ[rules] || rules === {} ||
    !FreeQ[rules, _ConditionalExpression | _Root | _Solve | $TimedOut | $Aborted],
   Return[{}, Module]];
 rules = Select[rules, ListQ[#] && # =!= {} && AllTrue[#, MatchQ[#, _Rule] &] &];
 If[Length[rules] =!= 1, Return[{}, Module]];
 If[Quiet[TimeConstrained[Reduce[assumptions && !(And @@ (First[rules] /. Rule -> Equal)),
     candidates, Complexes], $semLimits["Discrete"], $TimedOut]] =!= False,
  Return[{}, Module]];
 rules
];

(* The leading coefficient equations of an SEM identity often factor into
   alternatives such as a == 0 or a == -12 p^2. Split those alternatives
   before calling Reduce and use only linear pivots known to be nonzero. *)
coefficientFactors[polynomial_, variables_] := Module[{factors, numeric},
 If[!PolynomialQ[polynomial, variables], Return[$Failed, Module]];
 factors = FactorList[polynomial];
 If[!MatchQ[factors, {{_, _Integer} ..}], Return[$Failed, Module]];
 factors = First /@ factors;
 numeric = Select[factors, NumericQ];
 If[!AllTrue[numeric, MatchQ[#, _Integer | _Rational] && # =!= 0 &], Return[$Failed, Module]];
 Complement[factors, numeric]
];

coefficientSystems[source_, variables_] := Module[{visit, terms, difference, pivot, isNonzero},
 terms[condition_] := If[Head[condition] === And, List @@ condition, {condition}];
 difference[relation_] := Together[Subtract @@ (List @@ relation)];
 isNonzero[coefficient_, vars_, known_] := Module[{fs},
   If[coefficient === 0, Return[False, Module]];
   fs = coefficientFactors[coefficient, vars];
   ListQ[fs] && Complement[fs, known] === {}
 ];
 pivot[eq_, vars_, known_] := Module[{v, coefficient, constTerm, candidates, forced = None},
   candidates = Cases[Intersection[vars, Variables[eq]], x_ /; Exponent[eq, x] === 1];
   Do[
     coefficient = Coefficient[eq, v];
     If[isNonzero[coefficient, vars, known],
       Return[{v -> Cancel[-(eq /. v -> 0)/coefficient], {}}, Module]];
     (* Forced-nonzero pivot: if c*v + d == 0 and d is already known nonzero,
        then c == 0 is impossible, so every factor of c must be nonzero! *)
     If[forced === None,
       constTerm = Expand[eq /. v -> 0];
       If[isNonzero[constTerm, vars, known] && PolynomialQ[coefficient, vars],
         With[{cfs = coefficientFactors[coefficient, vars]},
           If[ListQ[cfs] && cfs =!= {},
             forced = {v -> Cancel[-constTerm/coefficient], cfs}]]]],
     {v, candidates}];
   If[forced =!= None, forced, None]
 ];
 visit[False, _, _, _] := {};
 visit[condition_, vars_, rules_, depth_] := Module[{atoms, ordered, index, rest, known, frac, eq, fs, piv, rule, extraNZ, pivIdx},
   atoms = terms[condition];
   known = DeleteDuplicates[Flatten[DeleteCases[
     (coefficientFactors[Numerator[difference[#]], vars] & /@ Cases[atoms, HoldPattern[Unequal[_, _]]]), $Failed]]];
   ordered = SortBy[Select[Range[Length[atoms]], MatchQ[atoms[[#]], HoldPattern[Equal[_, _]]] &],
     LeafCount[atoms[[#]]] &];
   Do[
     frac = difference[atoms[[index]]];
     If[!isNonzero[Denominator[frac], vars, known], Continue[]];
     eq = Numerator[frac];
     rest = And @@ Delete[atoms, index];
     If[eq === 0, Return[visit[rest, vars, rules, depth], Module]];
     fs = coefficientFactors[eq, vars];
     If[fs === $Failed, Continue[]];
     fs = SortBy[Complement[fs, known], LeafCount];
     If[fs === {}, Return[{}, Module]];
     If[Length[fs] === 1,
       piv = pivot[First[fs], vars, known];
       If[piv =!= None,
         {rule, extraNZ} = piv;
         Return[visit[(rest /. rule) && (And @@ (# != 0 & /@ extraNZ)),
           DeleteCases[vars, First[rule]], Append[rules, rule], depth], Module]],
       (* Earlier factors are nonzero on later branches. Prefer splitting when a factor has a linear pivot,
          and cap recursion depth/branch count to prevent exponential blowup on deeply factored parametric systems. *)
       If[depth < 5 && Length[fs] <= 8,
         pivIdx = FirstPosition[fs, f_ /; pivot[f, vars, known] =!= None, Missing[], {1}, Heads -> False];
         If[!MissingQ[pivIdx],
           fs = Prepend[Delete[fs, First[pivIdx]], fs[[First[pivIdx]]]];
           Return[Flatten[MapIndexed[Function[{factor, position},
             visit[rest && factor == 0 && (And @@ (# != 0 & /@ Take[fs, First[position] - 1])), vars, rules, depth + 1]], fs], 1], Module]]]],
     {index, ordered}];
   {{condition, vars, rules}}
 ];
 visit[source, variables, {}, 0]
];

(* On a square chart the witnesses are exactly the coefficients of R with
   R^2 == P. At each possible degree, the leading coefficient has two
   choices and the next coefficients follow by matching descending powers. *)
projectSquareWitnesses[condition_, witnesses_, polynomial_, state_] := Module[
 {coefficients, degree, leading, guard, root, sign, k, rules, branches},
 coefficients = CoefficientList[polynomial, state];
 branches = Table[
   leading = Coefficient[polynomial, state, 2 degree];
   guard = leading != 0 && And @@ (# == 0 & /@ Drop[coefficients, UpTo[2 degree + 1]]);
   If[guard === False, False,
     root = Sqrt[leading] state^degree;
     Do[root += state^k Cancel[(Coefficient[polynomial, state, degree + k] -
       Coefficient[Expand[root^2], state, degree + k])/(2 Sqrt[leading])], {k, degree - 1, 0, -1}];
     guard && Or @@ Table[
       rules = Thread[witnesses -> Table[sign Coefficient[root, state, k], {k, 0, Length[witnesses] - 1}]];
       condition /. rules, {sign, {1, -1}}]],
   {degree, Length[witnesses] - 1, 0, -1}];
 Or @@ Append[branches, (And @@ (# == 0 & /@ coefficients)) && (condition /. Thread[witnesses -> 0])]
];

(* Replace only exact rational polynomial conjuncts. Keep inequalities and
   domain tests intact, and quantify the inverse used to enforce nonzero factors. *)
groebnerCondition[source_,vars_]:=Module[
 {terms,polynomialQ,eq,neq,inv,polys,basis,condition,order},
 If[vars==={}||!VectorQ[vars,Head[#]===Symbol&],Return[source]];
 terms=If[Head[source]===And,List@@source,{source}];
 polynomialQ[t_]:=Length[t]===2 && PolynomialQ[Subtract@@t,vars] &&
   AllTrue[Last/@CoefficientRules[Subtract@@t,vars],MatchQ[#,_Integer|_Rational]&];
 eq=Select[terms,Head[#]===Equal&&polynomialQ[#]&];
 If[eq==={},Return[source]];
 neq=Select[terms,Head[#]===Unequal&&polynomialQ[#]&];
 polys=Subtract@@@eq;order=Reverse[vars];
 If[neq=!={},AppendTo[polys,inv (Times@@(Subtract@@@neq))-1];PrependTo[order,inv]];
 basis=GroebnerBasis[polys,order,MonomialOrder->DegreeReverseLexicographic];
 If[!ListQ[basis],Return[source]];
 condition=And@@((#==0&)/@basis);
 If[neq=!={},condition=With[{f=condition},Exists[inv,f]]];
 condition && And@@Complement[terms,eq]
];

coefficientReduction[equations_,seed_,assumptions_,variables_,domain_,strategy_,seconds_]:=Module[
 {deadline=AbsoluteTime[]+seconds,remaining,resolved,source,algebra,groups,realGroups={},pending={},
  answer,timing,timings=<||>,condition,discrete,discreteRules={},reducedVariables=variables,systems,reduceSystem},
 remaining[]:=Max[0.001,deadline-AbsoluteTime[]];
 If[strategy==="GroebnerBasis",
  (* Reduce before projecting the seed. Specializing the seed with explicit
     equalities avoids quantifier elimination over free curve invariants. *)
  {timing,condition}=AbsoluteTiming[TimeConstrained[Module[{base,parts,check},
    base=Reduce[groebnerCondition[equations&&assumptions,variables],variables,domain];
    If[!FreeQ[base,_Reduce|_Exists|_ForAll],Return[$TimedOut,Module]];
    parts=If[Head[base]===Or,List@@base,{base}];
    check[part_]:=Module[{terms,rules},
      terms=If[Head[part]===And,List@@part,{part}];
      rules=Cases[terms,HoldPattern[Equal[x_Symbol,y_]]/;MemberQ[variables,x]&&NumberQ[y]:>(x->y)];
      part&&Resolve[seed/.rules,domain]];
    Reduce[Or@@(check/@parts),variables,domain]],remaining[],$TimedOut]];
  timings["GroebnerBasis"]=timing;
  If[!FreeQ[condition,$TimedOut|$Aborted|$Failed|_Reduce|_Resolve|_Exists|_ForAll],condition=$TimedOut];
  Return[<|"Condition"->condition,"Timings"->timings,"Variables"->variables|>,Module]];
 {timing,resolved}=AbsoluteTiming[Quiet[TimeConstrained[Resolve[seed,domain],remaining[],$TimedOut]]];
 timings["Seed"]=timing;source=equations&&assumptions&&resolved;
 If[!FreeQ[resolved,$TimedOut|$Aborted|_Resolve|_Exists|_ForAll],
  Return[<|"Condition"->$TimedOut,"Timings"->timings,"SeedCondition"->resolved|>,Module]];
 discrete=discreteParameterRules[assumptions,variables,domain];
 If[discrete=!={},
  With[{rules=First[discrete]},
   timing=First[AbsoluteTiming[source=source/.rules;
     reducedVariables=DeleteCases[reducedVariables,Alternatives@@Keys[rules]]]];
   timings["DiscreteAssumptions"]=timing;discreteRules=rules]];
 If[strategy==="Direct",
  {timing,condition}=AbsoluteTiming[Quiet[TimeConstrained[Reduce[source,reducedVariables,domain],remaining[],$TimedOut]]];
  timings["Direct"]=timing;
  If[!FreeQ[condition,$TimedOut|$Aborted|_Reduce],
   Return[<|"Condition"->$TimedOut,"Timings"->timings,"SeedCondition"->resolved|>,Module]];
  If[discreteRules=!={},condition=condition&&And@@((#[[1]]==#[[2]])&/@discreteRules)];
  Return[<|"Condition"->condition,"Timings"->timings,"SeedCondition"->resolved,"Variables"->variables|>,Module]];
 {timing,systems}=AbsoluteTiming[Quiet[TimeConstrained[
   coefficientSystems[source,reducedVariables],Min[1,remaining[]/4],$Failed]]];
 timings["LinearElimination"]=timing;
 If[systems===$Failed,systems={{source,reducedVariables,{}}}];
 reduceSystem[{system_,vars_,rules_}]:=Module[{r,budget},
  budget=Max[0.05,remaining[]/Max[1,Length[systems]]];
  r=Quiet[TimeConstrained[Reduce[system,vars,Complexes],budget,$TimedOut]];
  If[!FreeQ[r,$TimedOut|$Aborted|_Reduce],$TimedOut,r&&And@@(Equal@@@rules)]];
 {timing,algebra}=AbsoluteTiming[Module[{branchResults},
  branchResults=reduceSystem/@systems;
  If[AnyTrue[branchResults,#===$TimedOut&],
   $TimedOut,
   Or@@branchResults]]];
 timings["Algebraic"]=timing;
 If[!FreeQ[algebra,$TimedOut|$Aborted|_Reduce],
  Return[<|"Condition"->$TimedOut,"Timings"->timings,"SeedCondition"->resolved,"AlgebraicCondition"->algebra,"Variables"->variables|>,Module]];
 groups=If[Head[algebra]===Or,List@@algebra,{algebra}];
 If[domain===Complexes,realGroups=groups,
  timing=First[AbsoluteTiming[Do[
   answer=Quiet[TimeConstrained[Reduce[g&&Element[reducedVariables,Reals],reducedVariables,Complexes],Min[$semLimits["RealGroup"],remaining[]],$TimedOut]];
   If[!FreeQ[answer,$TimedOut|$Aborted|_Reduce],
    AppendTo[pending,g];AppendTo[realGroups,g&&Element[reducedVariables,Reals]],AppendTo[realGroups,answer]],{g,groups}]]];
  timings["RealIntersection"]=timing];
 condition=Or@@realGroups;
 If[discreteRules=!={},condition=condition&&And@@((#[[1]]==#[[2]])&/@discreteRules)];
 <|"Condition"->condition,"SeedCondition"->resolved,"AlgebraicCondition"->algebra,
   "ConditionGroups"->realGroups,"PendingRealGroups"->pending,"Timings"->timings,
   "Variables"->variables|>
];

(* Rules are an aid to reconstruction; the full original branch condition is retained.
   No Solve call can silently discard conditions on otherwise free parameters. *)
coefficientBranches[condition_,variables_]:=Module[{expanded,branches},
 expanded=LogicalExpand[condition];branches=If[Head[expanded]===Or,List@@expanded,{expanded}];
 SortBy[Map[Function[branch,Module[{rules,normalized},
  (* Only unconditional conjuncts define substitutions. An equality inside a
     Piecewise value or another predicate does not constrain the branch. *)
  rules=DeleteDuplicatesBy[Cases[If[Head[branch]===And,List@@branch,{branch}],Equal[l_,r_]:>Which[
    MemberQ[variables,l]&&FreeQ[r,l],l->r,MemberQ[variables,r]&&FreeQ[l,r],r->l,True,Nothing]],First];
  normalized=Function[rule,First[rule]->FixedPoint[Function[value,value/.rules],Last[rule],Length[variables]+1]]/@rules;
  normalized=Select[normalized,FreeQ[Last[#],First[#]]&];
  <|"Condition"->branch,"Rules"->normalized|>]],DeleteCases[branches,False]],
  Length[Complement[variables,First/@#["Rules"]]]&]
];
