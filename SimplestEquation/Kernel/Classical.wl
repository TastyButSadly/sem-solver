(* Classical SEM: substitute, reduce derivatives, collect coefficients, Reduce, reconstruct, verify. *)
Options[SolveProblem]={"TimeLimit"->300,"Reconstruct"->True,"PoleAnalysis"->True,"CoefficientStrategy"->"AlgebraicFirst","DomainCertification"->"Full","ProgressFunction"->None,"GaugeNormalize"->False};
Options[IdentityConditions]={"TimeLimit"->300,"CoefficientStrategy"->"AlgebraicFirst"};

firstFailure[l_List] := First[Select[l, FailureQ]];
problemRuleKeys = {"Original", "Auxiliary", "AuxiliaryInput", "Relation", "Assumptions", "InputDenominators"};
familyStatusRank = <|"Verified" -> 0, "ResidualVerified" -> 1, "Unresolved" -> 2, "Rejected" -> 3|>;
registeredCoverageQ[families_List] :=
 AnyTrue[Lookup[families,"AuxiliaryMethod",Missing[]],
   MemberQ[{"QuadraticLinearization","Bernoulli"},#]&] &&
 AllTrue[families, Lookup[#,"Source",None]==="Equilibrium" ||
   MemberQ[{"QuadraticLinearization","Bernoulli"},Lookup[#,"AuxiliaryMethod",None]]&];
(* The scalar charts come from the input auxiliary equation, before any
   specialization. Every possible degree drop stays in the reconstruction. *)
complexPolynomialCoverageQ[p_, charts_, families_] := Module[{chart,q,v},
 If[p["Domain"]=!=Complexes || KeyExistsQ[p["AuxiliaryInput"],"States"],Return[False,Module]];
 chart=First[charts];
 If[chart["ID"]==="flow",Return[Length[chart["States"]]===1 &&
   Exponent[First[chart["Field"]],First[chart["States"]]]<=2,Module]];
 If[Lookup[chart,"Component",None]=!="WholeCurve",Return[False,Module]];
 {q,v}=chart["States"];
 Exponent[v^2-First[chart["Constraints"]],q]<=4 && AllTrue[families,
  Lookup[#,"Source",None]==="Equilibrium" || MemberQ[
    {"QuadraticLinearization","CubicWeierstrass","QuarticWeierstrass","SimpleRootWeierstrass","SquaredLinearFlow"},
    Lookup[#,"AuxiliaryMethod",None]]&]
];
(* A common expression may have several lifts with different excluded points.
   Prefer a better certificate only for the same lift and the same domain. *)
familyKey[f_] := Lookup[f, {"Formula", "CoefficientRules", "Conditions",
 "DomainCondition", "RealityCondition", "AuxiliaryFormula", "ParameterCondition"}, None];
deduplicateFamilies[fams_] := Map[
  First@SortBy[#, Function[f, Lookup[familyStatusRank, Lookup[f, "Status", None], 9]]] &,
  GatherBy[fams, familyKey]];

zCoefficientEquations[expr_, z_] := Module[{num},
 If[expr === True, Return[{}, Module]];
 If[expr === False, Return[{False}, Module]];
 num = Numerator[Together[expr]];
 If[num === 0, Return[{}, Module]];
 If[!PolynomialQ[Expand[num], z],
  Return[Failure["UnsupportedVariableCoefficient", <|"Expression" -> expr|>], Module]];
 (# == 0 &) /@ (Last /@ CoefficientRules[Expand[num], {z}])
];

coefficientEquations[e_, states_, extra_: {}] := Module[{coeffs, equations},
 If[e === True, Return[{}, Module]];
 If[e === False, Return[{False}, Module]];
 coeffs = Last /@ CoefficientRules[Expand[e], states];
 If[extra === {}, Return[(# == 0 &) /@ coeffs, Module]];
 equations = zCoefficientEquations[#, First[extra]] & /@ coeffs;
 If[AnyTrue[equations, FailureQ], Return[firstFailure[equations], Module]];
 Flatten[equations, 1]
];
normalForm[e_, chart_] := If[chart["MonicRelations"] === {}, Expand[e],
 Numerator[Together[Fold[PolynomialRemainder[#1, First[#2], Last[#2]] &, Expand[e], chart["MonicRelations"]]]]];
semVariables[chart_]:=Module[{p=chart["Problem"],priority},
 priority=Intersection[chart["Parameters"],constantSymbols[Cases[p["Assumptions"],_Equal,{0,Infinity}]]];
 DeleteDuplicates[Join[priority,p["Coefficients"],p["Parameters"],chart["Parameters"]]]];

CompileConditions[chart_Association]:=Module[
 {p=chart["Problem"],num,eq,domain,source,variables=semVariables[chart],constant,seed=True,realEquations={},
  zVars,
  constraintEquations,numEquations,realFields},
 zVars={p["Variable"]};
 constant=chart["ID"]==="equilibria";num=normalForm[Numerator[chart["Residual"]],chart];
 domain=And@@(#!=0&/@Lookup[chart,"DomainFactors",{}]);
 constraintEquations=Flatten[zCoefficientEquations[#,First[zVars]]& /@ chart["Constraints"],1];
 If[AnyTrue[constraintEquations,FailureQ],Return[firstFailure[constraintEquations],Module]];
 numEquations=zCoefficientEquations[num,First[zVars]];
 If[FailureQ[numEquations],Return[numEquations,Module]];
 If[constant,
  eq=Join[constraintEquations,numEquations];source=And@@eq&&domain&&p["Assumptions"]&&Element[chart["States"],p["Domain"]];
  variables=Join[variables,chart["States"]];source=source&&Element[variables,p["Domain"]],
  eq=coefficientEquations[num,chart["States"],zVars];
  If[FailureQ[eq],Return[eq,Module]];
  seed=domain&&(And@@constraintEquations)&&lie[chart["Value"],chart["States"],chart["Field"]]!=0;
 source=And@@eq&&p["Assumptions"]&&With[{s=chart["States"],f=seed},Exists[s,f]]];
 If[!constant&&p["Domain"]===Reals,
  realFields=If[chart["ID"]==="squared-flow",
   Join[chart["Field"],{Last[chart["States"]]^2-First[chart["Constraints"]]}],
   chart["Field"]];
  realEquations=Flatten[coefficientEquations[ComplexExpand[Im[#]],chart["States"],zVars]& /@ realFields,1];
  If[AnyTrue[realEquations,FailureQ],Return[firstFailure[realEquations],Module]]];
 eq=Join[Lookup[chart,"ParameterEquations",{}],realEquations,eq];
 source=source&&And@@Join[Lookup[chart,"ParameterEquations",{}],realEquations];
 <|"Chart"->chart,"Kind"->If[constant,"Equilibria","CoefficientIdentity"],"Remainder"->num,
   "RemainderEquations"->numEquations,
   "Equations"->eq,"Variables"->variables,"SourceCondition"->source,"Seed"->seed,"DomainCondition"->domain|>
];

IdentityConditions[chart_Association,OptionsPattern[]]:=Module[
 {p=chart["Problem"],compiled,num,eq,source,condition,variables,constant,seed,roots,reduction=<||>,witnesses,joint,
  remainderEquations,classification,deadline,remaining,projectionTime},
 If[!MemberQ[{"AlgebraicFirst","Direct","GroebnerBasis"},OptionValue["CoefficientStrategy"]],Return[Failure["UnknownCoefficientStrategy",<||>],Module]];
 If[!(OptionValue["TimeLimit"]===Infinity || (NumericQ[OptionValue["TimeLimit"]] && OptionValue["TimeLimit"]>0)),
  Return[Failure["InvalidTimeLimit",<|"Value"->OptionValue["TimeLimit"]|>],Module]];
 deadline=AbsoluteTime[]+OptionValue["TimeLimit"];remaining[]:=Max[0.001,deadline-AbsoluteTime[]];
 compiled=CompileConditions[chart];If[FailureQ[compiled],Return[compiled,Module]];
 {num,eq,source,variables,seed}=Lookup[compiled,{"Remainder","Equations","SourceCondition","Variables","Seed"}];
 remainderEquations=Lookup[compiled,"RemainderEquations",{num==0}];
 constant=compiled["Kind"]==="Equilibria";
 condition=If[constant,
  roots=Quiet[TimeConstrained[Reduce[And@@(#==0&/@chart["Constraints"])&&compiled["DomainCondition"],chart["States"],p["Domain"]],Min[$semLimits["Equilibria"],remaining[]],$TimedOut]];
  If[roots===$TimedOut,$TimedOut,
   roots&&And@@remainderEquations&&p["Assumptions"]&&Element[variables,p["Domain"]]],
  reduction=coefficientReduction[And@@eq,With[{s=chart["States"],f=seed},Exists[s,f]],p["Assumptions"],
   variables,p["Domain"],OptionValue["CoefficientStrategy"],remaining[]];reduction["Condition"]];
 joint=condition;witnesses=Lookup[chart,"WitnessVariables",{}];
 If[witnesses=!={}&&!MemberQ[{$TimedOut,$Aborted,$Failed},joint],
  {projectionTime,condition}=AbsoluteTiming[Quiet[TimeConstrained[
    If[OptionValue["CoefficientStrategy"]==="AlgebraicFirst" && p["Domain"]===Complexes && KeyExistsQ[chart,"SquarePolynomial"],
      projectSquareWitnesses[joint,witnesses,chart["SquarePolynomial"],First[chart["States"]]],
      With[{s=witnesses,f=joint},Resolve[Exists[s,f],p["Domain"]]]],remaining[],$TimedOut]]];
  reduction["Timings"]=Append[Lookup[reduction,"Timings",<||>],"WitnessProjection"->projectionTime]];
 classification=If[
  FreeQ[condition,$TimedOut|$Aborted|$Failed|_Reduce|_Resolve|_Exists|_ForAll]&&
   Lookup[reduction,"PendingRealGroups",{}]==={},
  "CompleteForChart","Unfinished"];
 Join[compiled,reduction,<|"Condition"->condition,"ReconstructionCondition"->joint,
   "CoefficientClassification"->classification|>]
];

(* A univariate polynomial over C splits v^2-P iff P is a polynomial square.
   Unknown square coefficients retain every parameter specialization, including
   degree drops. The full-curve identity is also valid on the square strata;
   keeping it avoids quantifier-heavy exclusions and merely overlaps families. *)
semComponents[chart_] := Module[{v, q, poly, s, root, equations, degree},
 If[chart["ID"] =!= "squared-flow", Return[{chart}, Module]];
 {q, v} = chart["States"];
 poly = Together[v^2 - First[First[chart["MonicRelations"]]]];
 If[!PolynomialQ[poly, q], Return[{Join[chart, <|"Component" -> "WholeCurve"|>]}, Module]];
 poly = Expand[poly];
 degree = Max[0, Exponent[poly, q]]; s = Table[Unique["squareCoefficient"], {Floor[degree/2] + 1}];
 root = s . Table[q^k, {k, 0, Floor[degree/2]}]; equations = coefficientEquations[Expand[poly - root^2], {q}];
 {Join[chart, <|"Component" -> "WholeCurve"|>],
  Join[chart, <|"Component" -> "PolynomialSquare", "Constraints" -> {v - root}, "MonicRelations" -> {{v - root, v}},
    "ParameterEquations" -> equations, "SquarePolynomial" -> poly, "WitnessVariables" -> s, "Parameters" -> Join[chart["Parameters"], s]|>]}
];

relationJets[chart_Association] := Module[
 {p = chart["Problem"], states = chart["States"], field = chart["Field"],
  orders, maxOrder},
 orders = Cases[p["Original"],
   Derivative[k_Integer][h_][arg_] /; h === Head[p["OriginalTarget"]] && arg === p["Variable"] :> k,
   {0, Infinity}];
 maxOrder = Max[Prepend[orders, 0]];
 NestList[totalDerivative[#, states, field, p["Variable"]] &, chart["Relation"], maxOrder]
];

(* The compiled remainder vanishes identically for an exact identity.  The
   cheap expansion decides the common case; FullSimplify is only a fallback and
   is bounded tightly, because the check runs once per branch. *)
IdentityRemainderZeroQ[remainder_, assumptions_] :=
 Expand[remainder] === 0 ||
  TrueQ[TimeConstrained[FullSimplify[Expand[remainder] == 0, assumptions],
    $semLimits["IdentitySimplify"], False]];

(* Divide by a monomial in the abstract state before replacing the
   state by a long formula. No symbolic leading coefficient is inverted. *)
compactChartOutput[formula_,{state_}] := Module[{num,den,degree,scale,parts},
 {num,den}={Numerator[formula],Denominator[formula]};
 If[!AllTrue[{num,den},PolynomialQ[#,state]&],Return[formula]];
 degree=Exponent[den,state];scale=Coefficient[den,state,degree];
 If[!IntegerQ[degree] || degree<1 || !NumberQ[scale] ||
    den=!=scale state^degree,Return[formula]];
 parts=PolynomialQuotientRemainder[num,den,state];
 First[parts]+Last[parts]/den
];
compactChartOutput[formula_,_] := formula;

chartVerificationProof[chart_] := <|"States"->chart["States"],"DomainFactors"->chart["DomainFactors"],
 "OutputFormula"->compactChartOutput[chart["Relation"],chart["States"]],
 "OutputDerivative"->totalDerivative[chart["Relation"],chart["States"],chart["Field"],chart["Problem"]["Variable"]]|>;

buildSteps[p_, analyses_, families_, open_] := <|
 "1.SubstitutedRelation" -> (Function[analysis,
   <|"Chart" -> analysis["Chart"]["ID"],
     "Component" -> Lookup[analysis["Chart"], "Component", None],
     "Original" -> p["Original"],
     "Relation" -> analysis["Chart"]["Relation"],
     "Jets" -> relationJets[analysis["Chart"]],
     "DomainFactors" -> analysis["Chart"]["DomainFactors"]|>] /@ analyses),
 "2.Residual" -> (Function[analysis,
   <|"Chart" -> analysis["Chart"]["ID"],
     "Component" -> Lookup[analysis["Chart"], "Component", None],
     "Residual" -> analysis["Chart"]["Residual"]|>] /@ analyses),
 "3.CoefficientSystem" -> (Function[analysis,
   <|"Chart" -> analysis["Chart"]["ID"],
     "Equations" -> Lookup[analysis, "Equations", Missing["NotComputed"]],
     "Variables" -> Lookup[analysis, "Variables", Missing["NotComputed"]],
     "Remainder" -> Lookup[analysis, "Remainder", Missing["NotComputed"]],
     "SourceCondition" -> Lookup[analysis, "SourceCondition", Missing["NotComputed"]],
     "Seed" -> Lookup[analysis, "Seed", Missing["NotComputed"]],
     "DomainCondition" -> Lookup[analysis, "DomainCondition", Missing["NotComputed"]]|>] /@ analyses),
 "4.CoefficientSolution" -> (Function[analysis,
   <|"Chart" -> analysis["Chart"]["ID"],
     "Condition" -> Lookup[analysis, "Condition", Missing["NotComputed"]],
     "ReconstructionCondition" -> Lookup[analysis, "ReconstructionCondition", Missing["NotComputed"]],
     "AlgebraicCondition" -> Lookup[analysis, "AlgebraicCondition", Missing["NotComputed"]],
     "ConditionGroups" -> Lookup[analysis, "ConditionGroups", Missing["NotComputed"]],
     "Classification" -> Lookup[analysis, "CoefficientClassification", Missing["NotComputed"]],
     "Timings" -> Lookup[analysis, "Timings", <||>]|>] /@ analyses),
 "5.Reconstruction" -> <|"Families" -> families, "Unresolved" -> open|>
|>;

(* Recover the signed square root polynomial from its highest surviving
   coefficient and successive coefficients of its square. Each nonzero
   degree has precisely two choices over C; the zero polynomial has one. *)
squareWitnessAssignments[poly_, variable_, witnesses_] := Module[
 {max = Length[witnesses] - 1, lead, root, rules, cases = {}},
 Do[
   lead = Coefficient[poly, variable, 2 degree];
   If[lead === 0, Continue[]];
   Do[
     root = signed Sqrt[lead] variable^degree;
     Do[root += Together[(Coefficient[poly, variable, degree + k] -
         Coefficient[Expand[root^2], variable, degree + k])/(2 signed Sqrt[lead])] variable^k,
       {k, degree - 1, 0, -1}];
     rules = Thread[witnesses -> Table[Coefficient[root, variable, k], {k, 0, max}]];
     AppendTo[cases, {rules, lead != 0 &&
       And @@ (# == 0 & /@ Drop[PadRight[CoefficientList[poly, variable], 2 max + 1], 2 degree + 1])}],
     {signed, {1, -1}}],
   {degree, max, 0, -1}];
 Append[cases, {Thread[witnesses -> ConstantArray[0, Length[witnesses]]],
   And @@ (# == 0 & /@ CoefficientList[poly, variable])}]
];

(* Prefer a linear recovery from a declared coefficient. This avoids a
   square-root choice when the stored branch already fixes its sign. *)
recoverSquareWitnesses[rules_, witnesses_] := Module[
 {unknown = witnesses, recovered = {}, candidates, right, linear, witness, chosen},
 While[unknown =!= {},
   candidates = rules /. recovered;
   chosen = SelectFirst[candidates, Function[rule,
     right = Last[rule];
     witness = Select[unknown, !FreeQ[right, #] &];
     FreeQ[First[rule], Alternatives @@ unknown] && Length[witness] === 1 &&
       PolynomialQ[right, First[witness]] && Exponent[right, First[witness]] === 1 &&
       TrueQ[NumberQ[linear = Coefficient[right, First[witness]]] && linear != 0]],
     Missing["NoLinearRecovery"]];
   If[MissingQ[chosen], Break[]];
   witness = First[witness];
   AppendTo[recovered, witness -> Together[(First[chosen] - (right /. witness -> 0))/linear]];
   unknown = DeleteCases[unknown, Verbatim[witness]]];
 recovered
];

normalizeSquareFamily[family_, chart_] := Module[
 {witnesses, witnessPattern, rules, known, recovered, variable, poly, assignments, base,
  items, rank, substitutions, condition, parameterCondition, replacement, retained, assumptions, clauses},
 witnesses = Lookup[chart, "WitnessVariables", {}];
 witnessPattern = Alternatives @@ witnesses;
 If[witnesses === {} || FreeQ[family, witnessPattern], Return[{family}]];
 rules = Lookup[family, "CoefficientRules", {}];
 known = Select[rules, MatchQ[First[#], witnessPattern] && FreeQ[Last[#], witnessPattern] &];
 retained = Select[rules, FreeQ[First[#], witnessPattern] &];
 recovered = Join[known, recoverSquareWitnesses[Select[retained, !FreeQ[chart["SquarePolynomial"], First[#]] &] /. known,
   Complement[witnesses, First /@ known]]];
 variable = First[chart["States"]];
 assumptions = Lookup[Lookup[chart, "Problem", <||>], "Assumptions", True];
 poly = Expand[chart["SquarePolynomial"] /. Select[retained, FreeQ[Last[#], witnessPattern] &]];
 assignments = If[Length[recovered] === Length[witnesses], {{recovered, True}},
   squareWitnessAssignments[poly, variable, witnesses]];
 base = Join[family, <|"IntegrationConstants" ->
   Select[Lookup[family, "IntegrationConstants", {}], FreeQ[#, witnessPattern] &],
   "CoefficientRules" -> retained|>];
 items = Table[
   {substitutions, rank} = assignment;
   parameterCondition = Quiet[assumptions && rank &&
     (((And @@ (Equal @@@ rules)) && Lookup[family, "ParameterCondition", True]) /. substitutions),
     {Power::infy, Infinity::indet}];
   condition = Quiet[parameterCondition && (Lookup[family, "Conditions", True] /. substitutions),
     {Power::infy, Infinity::indet}];
   clauses = If[Head[condition] === And, List @@ condition, {condition}];
   condition = If[Intersection[clauses, Not /@ clauses] =!= {}, False,
     Quiet[TimeConstrained[Simplify[condition, TimeConstraint -> .06], .08, condition]]];
   If[condition === False, Nothing,
     replacement = Quiet[base /. substitutions, {Power::infy, Infinity::indet}];
     If[!FreeQ[Lookup[replacement, {"Formula", "AuxiliaryFormula"}], _DirectedInfinity | Indeterminate], Nothing,
       Join[replacement, <|"Conditions" -> condition,
         "ParameterCondition" -> parameterCondition,
         "CoefficientRules" -> Select[replacement["CoefficientRules"], FreeQ[Last[#], First[#]] &]|>]]],
   {assignment, assignments}];
 DeleteDuplicates[Select[items, AssociationQ]]
];

normalizeSquareFamilies[result_Association] := Module[{charts},
 charts = Select[Lookup[result["Analyses"], "Chart", {}],
   Lookup[#, "Component", None] === "PolynomialSquare" &];
 Fold[Function[{families, chart}, Flatten[normalizeSquareFamily[#, chart] & /@ families, 1]],
   result["Families"], charts]
];

(* Reduce describes an equilibrium by a union of indexed roots. Before
   inserting radicals, restore the equivalent univariate equation and the
   original domain restriction. Radical ordering need not match Root. *)
restoreEquilibriumGuard[family_, analysis_] := Module[{clauses, old, current, source},
 If[!AssociationQ[analysis], Return[family]];
 clauses[e_] := If[Head[e] === And, List @@ e, {e}];
 old = clauses[analysis["Condition"]];
 current = clauses[family["Conditions"]];
 source = Lookup[analysis, "SourceCondition", Missing["NotAvailable"]];
 If[MissingQ[source] || Complement[old, current] =!= {}, Return[family]];
 Join[family, <|"Conditions" -> (source && And @@ Complement[current, old])|>]
];

(* Project a verified algebraic witness onto the declared coefficients.
   Its verification and domain guards are transported by the same substitution. *)
replaceAuxiliaryWitness[family_, witness_, value_, rank_, free_: False] := Module[
 {updated, constants, clauses, facts, condition},
 updated = Quiet[family /. (witness -> value), {Power::infy, Infinity::indet}];
 constants = DeleteCases[Lookup[family, "IntegrationConstants", {}], Verbatim[witness]];
 If[free, constants = Union[constants, {value}]];
 clauses = If[Head[rank] === And, List @@ rank, {rank}];
 facts = DeleteDuplicates@Flatten[Map[Function[clause,
   Replace[clause, {
     Equal[x_, 0] :> {x == 0, -x == 0},
     Unequal[x_, 0] :> {x != 0, -x != 0},
     other_ :> {other}}]], clauses]];
 facts = DeleteCases[facts, True | False];
 condition = rank && (updated["Conditions"] /. Join[
   (Verbatim[#] -> True & /@ facts), (Verbatim[Not[#]] -> False & /@ facts),
   (Verbatim[Replace[#, {Equal[x_, y_] :> Unequal[x, y], Unequal[x_, y_] :> Equal[x, y]}]] -> False & /@ facts)]);
 If[TrueQ[condition === False ||
    !FreeQ[Lookup[updated, {"Formula", "AuxiliaryFormula"}], _DirectedInfinity | Indeterminate]],
   Return[Nothing, Module]];
 Join[updated, <|"Conditions" -> condition,
   "IntegrationConstants" -> constants|>]
];

normalizeAlgebraicFamily[family_, problem_, analysis_: None] := Module[
 {method, equilibrium, witness, polynomial, relations, coefficients, rank, reduced, values, output, base, roots,
  z = problem["Variable"], target = problem["AuxiliaryTarget"], rules},
 equilibrium = Lookup[family, "Source", None] === "Equilibrium";
 method = Lookup[family, "AuxiliaryMethod", None];
 If[MissingQ[problem["Auxiliary"]] || !(equilibrium || method === "SimpleRootWeierstrass"), Return[{family}]];
 base = KeyDrop[If[equilibrium, restoreEquilibriumGuard[family, analysis], family], "AuxiliaryAlgebraicRoot"];
 witness = If[equilibrium, Lookup[family, "AuxiliaryRoot", family["AuxiliaryFormula"]],
   Lookup[family, "AuxiliaryAlgebraicRoot",
     (* Checkpoints written before the reconstructor recorded the root explicitly. *)
     SelectFirst[Lookup[family, "IntegrationConstants", {}],
       MatchQ[#, _Symbol] && StringMatchQ[SymbolName[#], "simpleRoot" ~~ DigitCharacter ..] &, None]]];
 If[witness === None || !MatchQ[witness, _Symbol] ||
    MemberQ[Join[problem["Parameters"], problem["Coefficients"]], witness],
   roots = DeleteDuplicates@Cases[base, _Root, {0, Infinity}];
   Return[{base /. Thread[roots -> (numericAuxiliaryRadical /@ roots)]}]];
 rules = Lookup[family, "CoefficientRules", {}];
 polynomial = Numerator[Together[substituteJets[problem["Auxiliary"] /. rules, target, z,
   witness, Function[expression, D[expression, z]]]]];
 If[!FreeQ[polynomial, z | Head[target]] || !PolynomialQ[polynomial, witness], Return[{family}]];
 coefficients = CoefficientList[polynomial, witness];
 relations = Select[
   If[Head[base["Conditions"]] === And, List @@ base["Conditions"], {base["Conditions"]}],
   MatchQ[#, _Equal] && MemberQ[{Expand[polynomial], Expand[-polynomial]},
     Expand[Numerator[Together[Subtract @@ List @@ #]]]] &];
 base = Join[base, <|"Conditions" -> (base["Conditions"] /. (Verbatim[#] -> True & /@ relations))|>];
 output = Flatten[Table[
   rank = coefficients[[degree + 1]] != 0 && And @@ (# == 0 & /@ Drop[coefficients, degree + 1]);
   If[rank === False || (!equilibrium && degree =!= 4) ||
      TrueQ[Quiet[Simplify[rank, problem["Assumptions"], TimeConstraint -> .05]] === False], Nothing,
    values = If[degree <= 4, auxiliaryRadicals[Take[coefficients, degree + 1]],
      reduced = FromDigits[Reverse[Take[coefficients, degree + 1]], Slot[1]];
      Table[Root[Function[Evaluate[reduced]], index], {index, degree}]];
    (replaceAuxiliaryWitness[base, witness, #, rank] &) /@ values],
   {degree, Length[coefficients] - 1, 1, -1}], 1];
 If[equilibrium,
   rank = And @@ (# == 0 & /@ coefficients);
   If[rank =!= False && !TrueQ[Quiet[Simplify[rank, problem["Assumptions"], TimeConstraint -> .05]] === False], output = Join[output,
     {replaceAuxiliaryWitness[base, witness, target /. z -> 0, rank, True]}]]];
 DeleteDuplicates[output]
];

normalizeResultFamilies[result_Association] := Module[{equilibria},
 equilibria = Select[Lookup[result, "Analyses", {}], Lookup[#, "Kind", None] === "Equilibria" &];
 Flatten[Function[family, normalizeAlgebraicFamily[family, result["Problem"],
   SelectFirst[equilibria, #["Chart"]["Value"] === family["AuxiliaryFormula"] &, None]]] /@
   normalizeSquareFamilies[result], 1]
];

(* Preserve the complete parameter condition while specializing displayed
   formulas to values that hold in every branch of that condition. *)
specializeFamilyParameters[family_Association, problem_Association] := Module[
 {conditions, clauses, parameters, equalities, counts, rules, keys, updated, candidate},
 conditions = Lookup[family, "Conditions", True] && Lookup[family, "ParameterCondition", True];
 clauses = If[Head[conditions] === And, List @@ conditions, {conditions}];
 parameters = Lookup[problem, "Parameters", {}];
 equalities = DeleteDuplicates[Cases[clauses, Equal[left_, right_] :> {left, right}]];
 equalities = Select[equalities, MemberQ[parameters, First[#]] && NumberQ[Last[#]] &&
   FreeQ[Last[#], _Real] &];
 counts = Counts[First /@ equalities];
 equalities = Select[equalities, Lookup[counts, First[#], 0] === 1 &];
 rules = Rule @@@ equalities;
 If[rules === {}, Return[family]];
 keys = {"Formula", "AuxiliaryFormula", "DomainCondition", "RealityCondition", "OutputConstantCondition", "PresentationRelation"};
 updated = AssociationMap[Function[key,
   candidate = Quiet[Lookup[family, key] /. rules];
   If[FreeQ[candidate, Indeterminate | _DirectedInfinity], candidate, family[key]]],
   Select[keys, KeyExistsQ[family, #] &]];
 Join[family, updated]
];

SolveProblem[p_Association,OptionsPattern[]]:=Block[
 {$Assumptions=True,$semFeasibilityCache=<||>,$semFeasibilityCalls=0,$semFeasibilityHits=0},Module[
 {deadline,compiled,charts,analyses={},families={},open={},analysis,cond,rule,sp,ass,auxiliaries,
  solved,aux,verified,remaining,constants,balance=None,branchCondition=True,branchRecords,auxCache=<||>,cacheKey,before,stage="Compile",auxAss,otherVariables,
  addFamily,identityVerified,branchChart,proof,method,component,verificationPath,equilibriaCovered=False,coefficientsComplete,
  progress=OptionValue["ProgressFunction"],report,branchIndex=0,domainOption=OptionValue["DomainCertification"],domainCertificateMode,steps,coverage,
  gaugeInfo=None,workP=p,verificationCache=<||>,verificationCalls=0,verificationHits=0,
  verificationSeconds=0,verifyCandidate,rawAux},
 If[TrueQ[OptionValue["GaugeNormalize"]],
  gaugeInfo = GaugeNormalizeProblem[p];
  If[TrueQ[Lookup[gaugeInfo, "Normalized", False]], workP = gaugeInfo["Problem"]]];
 verifyCandidate[problem_,raw_,candidate_,conditions_,path_,certificate_] := Module[{key,result,seconds},
   key=With[{mode=domainCertificateMode},HoldComplete[problem,raw,conditions,mode,path,certificate]];
   If[KeyExistsQ[verificationCache,key],verificationHits++;Return[verificationCache[key]]];
   verificationCalls++;
   {seconds,result}=AbsoluteTiming[verifySolution[problem,candidate,conditions,domainCertificateMode,path,certificate]];
   verificationSeconds+=seconds;
   If[AssociationQ[result] && MemberQ[{"Verified","ResidualVerified","Rejected"},result["Status"]],
     AssociateTo[verificationCache,key->result]];
   result];
 addFamily[f_]:=Scan[Function[item, With[{specialized = specializeFamilyParameters[item, workP]},
   AppendTo[families,specialized]; report["FamilyVerified",specialized]]],
   Flatten[normalizeAlgebraicFamily[#, workP, analysis] & /@ normalizeSquareFamily[f, chart], 1]];
 report[s_,details_]:=If[progress=!=None,progress[<|"Stage"->s,"BranchIndex"->branchIndex,"Details"->details|>]];
 If[!(OptionValue["TimeLimit"]===Infinity || (NumericQ[OptionValue["TimeLimit"]] && OptionValue["TimeLimit"]>0)),Return[Failure["InvalidTimeLimit",<|"Value"->OptionValue["TimeLimit"]|>],Module]];
 If[!MemberQ[{"Full","Basic"},domainOption],Return[Failure["InvalidDomainCertification",<|"Value"->domainOption|>],Module]];
 If[!MemberQ[{True,False},OptionValue["Reconstruct"]],Return[Failure["InvalidReconstruct",<|"Value"->OptionValue["Reconstruct"]|>],Module]];
 If[!MemberQ[{True,False},OptionValue["PoleAnalysis"]],Return[Failure["InvalidPoleAnalysis",<|"Value"->OptionValue["PoleAnalysis"]|>],Module]];
 If[progress=!=None&&!MatchQ[progress,_Function|_Symbol],Return[Failure["InvalidProgressFunction",<|"Value"->progress|>],Module]];
 domainCertificateMode=If[domainOption==="Full",Automatic,False];
 deadline=AbsoluteTime[]+OptionValue["TimeLimit"];compiled=CompileProblem[workP];If[FailureQ[compiled],Return[compiled,Module]];
 charts=compiled["Charts"];
 If[TrueQ[OptionValue["PoleAnalysis"]]&&Lookup[workP,"Autonomy","Autonomous"]==="Autonomous",
  balance=PoleBalance[workP["Original"],workP["OriginalTarget"],workP["Variable"]]];
 TimeConstrained[Do[
  remaining=deadline-AbsoluteTime[];If[remaining<=0,AppendTo[open,<|"Operation"->"ContinueSEM","Reason"->"TimeLimit"|>];Break[]];
  AppendTo[analyses,<|"Chart"->chart,"Condition"->$TimedOut,"Operation"->"CoefficientReduction"|>];
  stage="CoefficientReduction";
  analysis=IdentityConditions[chart,"TimeLimit"->Max[0.001,remaining-$semLimits["DeadlineMargin"]],"CoefficientStrategy"->OptionValue["CoefficientStrategy"]];
  If[FailureQ[analysis],Return[analysis,Module]];analyses[[-1]]=analysis;cond=analysis["Condition"];
  report["CoefficientReduction",Lookup[analysis,"Timings",<||>]];
  If[MemberQ[{$TimedOut,$Aborted,$Failed},cond]||!FreeQ[cond,_Reduce],AppendTo[open,analysis];Continue[]];
  ,{chart,charts}];
 Do[analysis=item;chart=analysis["Chart"];cond=analysis["Condition"];
  If[!FreeQ[cond,$TimedOut|$Aborted|$Failed|_Reduce|_Resolve|_Exists|_ForAll],Continue[]];
  If[!TrueQ[OptionValue["Reconstruct"]],Continue[]];
  If[analysis["Kind"]==="Equilibria",
   If[cond===False,equilibriaCovered=True;Continue[]];
   stage="VerifyEquilibrium";
   verified=VerifySolution[workP,chart["Value"],cond,"DomainCertificate"->domainCertificateMode];
   Which[
    MemberQ[{"Verified","ResidualVerified"},verified["Status"]],
     equilibriaCovered=analysis["CoefficientClassification"]==="CompleteForChart";
     addFamily[Join[verified,<|"Source"->"Equilibrium","CoefficientRules"->{},
       "AuxiliaryRoot"->chart["Value"],
       "AuxiliaryRootCondition"->If[MissingQ[workP["Auxiliary"]], Missing["NotAvailable"],
         substituteJets[workP["Auxiliary"], workP["AuxiliaryTarget"], workP["Variable"],
           chart["Value"], Function[expression, D[expression, workP["Variable"]]]] == 0],
       "IntegrationConstants"->DeleteCases[Lookup[verified,"IntegrationConstants",{}],
         Verbatim[chart["Value"]]]|>]],
    verified["Status"]==="Rejected"&&MemberQ[{"EmptyConditions","EmptyFunctionDomain"},verified["Reason"]],
     equilibriaCovered=analysis["CoefficientClassification"]==="CompleteForChart",
    verified["Status"]==="Unresolved",
     AppendTo[open,<|"Operation"->"VerifyEquilibrium","Result"->verified,"Condition"->cond|>],
    True,Null];
   Continue[]];
  If[cond===False,Continue[]];
  If[MissingQ[workP["Auxiliary"]],
   Module[{ai = workP["AuxiliaryInput"], st, fld, val, cns},
    st = Lookup[ai, "States", {}]; fld = Lookup[ai, "Field", {}];
    val = Lookup[ai, "Value", None]; cns = Lookup[ai, "Constraints", {}];
    If[!(Length[st] === 1 && val === First[st] && cns === {}),
     AppendTo[open, <|"Operation" -> "AuxiliarySolution", "Condition" -> cond,
       "Reason" -> "Provide the original scalar auxiliary equation for reconstruction."|>];
     Continue[]]]];
  branchRecords=coefficientBranches[Lookup[analysis,"ReconstructionCondition",cond],analysis["Variables"]];
  branchRecords = Join[branchRecords, Flatten[linearRepeatedRootBranches[workP, #] & /@ branchRecords, 1]];
  Do[branchIndex++;rule=record["Rules"];branchCondition=record["Condition"];before=Length[families];report["Branch",record];
   sp=Join[workP,AssociationMap[(workP[#]/.rule)&,problemRuleKeys]];
   If[MissingQ[sp["Auxiliary"]] && KeyExistsQ[sp["AuxiliaryInput"], "States"] &&
      Length[sp["AuxiliaryInput"]["States"]] === 1 &&
      sp["AuxiliaryInput"]["Value"] === First[sp["AuxiliaryInput"]["States"]] &&
      Lookup[sp["AuxiliaryInput"], "Constraints", {}] === {},
    sp["Auxiliary"] = Together[D[sp["AuxiliaryTarget"], sp["Variable"]] -
      (First[sp["AuxiliaryInput"]["Field"]] /. First[sp["AuxiliaryInput"]["States"]] -> sp["AuxiliaryTarget"])]];
   stage="BranchConditions";ass=Simplify[branchCondition/.rule];sp["Auxiliary"]=Together[sp["Auxiliary"]];
   branchChart=Append[chart/.rule,"EquilibriaCovered"->equilibriaCovered];component=Lookup[chart,"Component",None];
   (* The classified conjunction already implies every remainder coefficient
      and every chart equation, including P=R^2 for the square chart. *)
   identityVerified=!KeyExistsQ[workP["AuxiliaryInput"],"States"] &&
    ((workP["Domain"]===Complexes && analysis["CoefficientClassification"]==="CompleteForChart") ||
    (TrueQ[Quiet[IdentityRemainderZeroQ[analysis["Remainder"]/.rule,ass&&sp["Assumptions"]]]] &&
    (component=!="PolynomialSquare" || AllTrue[branchChart["ParameterEquations"],
      TrueQ[#] || (MatchQ[#,_Equal] && TrueQ[Quiet[IdentityRemainderZeroQ[
        Subtract@@List@@#,ass&&sp["Assumptions"]]]]) &])));
   proof=If[identityVerified,chartVerificationProof[branchChart],None];
   stage="ReconstructAuxiliary";
   auxiliaries=reconstructAuxiliary[sp,branchChart];
   If[auxiliaries==={},
    otherVariables=Complement[analysis["Variables"],constantSymbols[sp["Auxiliary"]]];
    auxAss=With[{v=otherVariables,f=ass},Quiet[Resolve[Exists[v,f],workP["Domain"]]]];
    cacheKey=With[{equation=sp["Auxiliary"],condition=auxAss},HoldComplete[equation,condition]];
    solved=Lookup[auxCache,cacheKey,Missing["NotComputed"]];
    If[MissingQ[solved],stage="AuxiliarySolution";solved=Quiet[DSolve[sp["Auxiliary"]==0,workP["AuxiliaryTarget"],workP["Variable"],IncludeSingularSolutions->True,Assumptions->auxAss]];
     AssociateTo[auxCache,cacheKey->solved]];
    If[ListQ[solved],auxiliaries=(<|"Formula"->(workP["AuxiliaryTarget"]/.#),"Conditions"->True|>&)/@solved]];
   If[auxiliaries==={},AppendTo[open,<|"Operation"->"AuxiliarySolution","Equation"->sp["Auxiliary"],"Condition"->cond,"Rules"->rule|>]];
   Do[rawAux=candidate["Formula"];aux=rawAux;constants=DeleteDuplicates[Cases[aux,C[_Integer],Infinity]];
    aux=aux/.Thread[constants->Table[Unique["integration"],{Length[constants]}]];
    If[!FreeQ[aux,Head[workP["AuxiliaryTarget"]]]||!FreeQ[aux,_ConditionalExpression],
     AppendTo[open,<|"Operation"->"ExplicitAuxiliaryFormula","Formula"->aux,"Condition"->branchCondition|>];Continue[]];
    stage="Verification";report[stage,<|"AuxiliaryFormula"->aux,"Conditions"->ass&&candidate["Conditions"]|>];
    method=Lookup[candidate,"Method",None];
    (* The registered constructions certify the chart trajectory. For a
       polynomial square this includes the chosen sign v=R(q). *)
    verificationPath=Which[
      method==="EllipticEquilibrium" && component=!="PolynomialSquare" && FreeQ[aux,Alternatives@@chart["States"]],"AuxiliaryRoot",
      !identityVerified,False,
      MemberQ[{"QuadraticLinearization","Bernoulli"},method] ||
       (component==="WholeCurve" && MemberQ[{"CubicWeierstrass","QuarticWeierstrass","SimpleRootWeierstrass","SquaredLinearFlow"},method]),"Construction",
      component==="PolynomialSquare",False,
      chart["ID"]==="squared-flow","SquaredIdentity",
      True,"Identity"];
    verified=verifyCandidate[sp,rawAux,aux,ass&&candidate["Conditions"],verificationPath,proof];
    If[MemberQ[{"Verified","ResidualVerified"},verified["Status"]],addFamily[Join[verified,<|"Source"->"ClassicalSEM","CoefficientRules"->rule,"ParameterCondition"->branchCondition,
      "AuxiliaryMethod"->Lookup[candidate,"Method","DSolve"],"AuxiliaryInitialChart"->Lookup[candidate,"InitialChart",None],
      "AuxiliaryConstants"->Lookup[candidate,"Constants",{}]|>,
      If[KeyExistsQ[candidate,"AlgebraicRoot"],<|"AuxiliaryAlgebraicRoot"->candidate["AlgebraicRoot"]|>,<||>]]],
     If[verified["Status"]==="Unresolved",AppendTo[open,<|"Operation"->"VerifyFormula","Result"->verified,"Condition"->branchCondition|>]]],
    {candidate,auxiliaries}];
   If[Length[families]===before,AppendTo[open,<|"Operation"->"ReconstructBranch","Condition"->branchCondition,"Rules"->rule|>]],
   {record,branchRecords}],{item,SortBy[analyses,Which[Lookup[#,"Kind",None]==="Equilibria",0,
     Lookup[#["Chart"],"Component",None]==="PolynomialSquare",1,True,2]&]}],Max[0.001,deadline-AbsoluteTime[]],
   AppendTo[open,<|"Operation"->"ContinueSEM","Reason"->"TimeLimit","Stage"->stage,"BranchCondition"->branchCondition|>]];
 families=deduplicateFamilies[families];
 steps=buildSteps[workP,analyses,families,open];
 coefficientsComplete=Length[analyses]===Length[charts]&&
   AllTrue[analyses,Lookup[#,"CoefficientClassification",None]==="CompleteForChart"&];
 coverage=If[open=!={},"Incomplete",
  If[families==={},"NoFamilies",
   If[coefficientsComplete&&(registeredCoverageQ[families] ||
     (equilibriaCovered&&complexPolynomialCoverageQ[workP,charts,families])),"CompleteForRegisteredAuxiliary","NotEstablished"]]];
 Join[<|"Method"->"ClassicalSEM","Problem"->workP,"PoleBalance"->balance,"Analyses"->analyses,"Families"->families,
   "Steps"->steps,
   "Status"->Which[families=!={},"SolutionsFound",open=!={},"Unfinished",True,"CoefficientConditionsComputed"],
   "CoefficientClassification"-><|"Status"->Which[!coefficientsComplete,"Unfinished",
     MissingQ[workP["Auxiliary"]]||AnyTrue[charts,#["ID"]==="flow"&&Length[#["States"]]>1&],"SufficientIdentitiesOnly",True,"CompleteForSelectedAnsatz"],
     "Scope"->"Supplied rational relation, scalar polynomial flow or squared polynomial slope; constant auxiliary roots are retained."|>,
   "Reconstruction"-><|"Status"->If[TrueQ[OptionValue["Reconstruct"]],If[open==={},"CandidatesComputed","Unfinished"],"NotRequested"],"Coverage"->coverage,
     "CoverageScope"->"Registered quadratic and Bernoulli flows, and complex scalar squared flows of polynomial degree at most four with classified equilibria. Generic DSolve has no completeness guarantee."|>,
   "VerificationWork"-><|"calls"->verificationCalls,"exact_reuses"->verificationHits,"seconds"->verificationSeconds,
     "feasibility_calls"->$semFeasibilityCalls,"feasibility_reuses"->$semFeasibilityHits|>,
   "Verification"-><|"ResidualsVerified"->Count[Lookup[families,"Status"],"Verified"|"ResidualVerified"],
     "LocalDomainsEstablished"->Count[Lookup[families,"Status"],"Verified"]|>,
   "Unresolved"->open,"Claim"->"SEM identities and checked formulas on recorded domains; no claim of all original-ODE solutions."|>,
   If[AssociationQ[gaugeInfo], <|"OriginalProblem" -> p, "GaugeNormalization" -> gaugeInfo|>, <||>]]
]];
Options[SearchIdentities]=Options[SolveProblem];
SearchIdentities[p_Association,opts:OptionsPattern[]]:=SolveProblem[p,opts];
SearchIdentities[___]:=Failure["InvalidProblem",<|"Reason"->"SearchIdentities requires a PolynomialSEMProblem association."|>];
SolveProblem[___]:=Failure["InvalidProblem",<|"Reason"->"SolveProblem requires a PolynomialSEMProblem association."|>];

SemSteps[p_Association,opts:OptionsPattern[]]:=Module[{result=SolveProblem[p,opts]},
 If[FailureQ[result],result,result["Steps"]]];
SemSteps[result_Failure,___]:=result;

PrintSemSteps[result_Association]:=Module[{steps=Lookup[result,"Steps",Missing["NoSteps"]],chartLabel,familyList,openList},
 If[MissingQ[steps],Print["No five-step record: ",InputForm[result]];Return[result]];
 Print["1. Substituted relation and derivatives"];
 Do[chartLabel=If[Lookup[item,"Component",None]===None,item["Chart"],item["Chart"]<>" / "<>ToString[item["Component"]]];
  Print["  Chart ",chartLabel,": u = ",InputForm[item["Relation"]]];
  Print["    z-derivatives: ",InputForm[item["Jets"]]],
  {item,steps["1.SubstitutedRelation"]}];
 Print["2. Residual after the auxiliary equation"];
 Do[Print["  Chart ",item["Chart"],": ",InputForm[item["Residual"]]],{item,steps["2.Residual"]}];
 Print["3. Coefficient system"];
 Do[Print["  Chart ",item["Chart"],": variables ",InputForm[item["Variables"]]];
  Print["    equations: ",InputForm[item["Equations"]]],
  {item,steps["3.CoefficientSystem"]}];
 Print["4. Full conditional coefficient solution"];
 Do[Print["  Chart ",item["Chart"],": ",InputForm[item["Condition"]]],
  {item,steps["4.CoefficientSolution"]}];
 Print["5. Reconstruction and independent checks"];
 familyList=steps["5.Reconstruction"]["Families"];
 openList=steps["5.Reconstruction"]["Unresolved"];
 If[familyList==={},Print["  No reconstructed families."],
  Do[Print["  Family ",k,": ",InputForm[familyList[[k]]["Formula"]]];
   Print["    coefficients: ",InputForm[Lookup[familyList[[k]],"CoefficientRules",{}]]];
   Print["    conditions: ",InputForm[familyList[[k]]["Conditions"]]];
   Print["    domain: ",InputForm[familyList[[k]]["DomainCondition"]]," status: ",familyList[[k]]["Status"]];
   Print["    checks: ",InputForm[familyList[[k]]["Checks"]]],
   {k,Length[familyList]}]];
 If[openList=!={},Print["  Unresolved operations: ",Length[openList]]];
 result
];
PrintSemSteps[result_Failure]:=(Print["No five-step record: ",result];result);

CertifyFamily[p_Association,family_Association]:=Module[{rules,sp,verified},
 rules=Lookup[family,"CoefficientRules",{}];
 If[!ListQ[rules],Return[Failure["InvalidFamily",<||>],Module]];
 If[!AllTrue[{"AuxiliaryFormula","Conditions"},KeyExistsQ[family,#]&],
  Return[Failure["InvalidFamily",<|"MissingKeys"->Select[{"AuxiliaryFormula","Conditions"},!KeyExistsQ[family,#]&]|>],Module]];
 sp=Join[p,AssociationMap[(p[#]/.rules)&,problemRuleKeys]];
 If[!MissingQ[sp["Auxiliary"]],sp["Auxiliary"]=Together[sp["Auxiliary"]]];
 verified=VerifySolution[sp,family["AuxiliaryFormula"],family["Conditions"],"DomainCertificate"->Automatic];
 If[FailureQ[verified],verified,Join[family,verified]]
];
CertifyFamily[_,family_Failure]:=family;

(* A generic upper bound at an auxiliary pole. Exclude rational ansatzes
   because zeros of their denominators can introduce additional poles. *)
poleCompatibility[p_, balances_] := Module[{charts, chart, states, degree, order, relation, maximum},
 If[!ListQ[balances] || balances==={} || KeyExistsQ[p["AuxiliaryInput"],"States"], Return[None]];
 charts=auxiliaryCharts[p]; If[!ListQ[charts],Return[None]];
 chart=First[charts]; states=chart["States"];
 Switch[chart["ID"],
  "flow", If[Length[states]=!=1,Return[None]];
    degree=Exponent[First[chart["Field"]],First[states]];
    If[!IntegerQ[degree]||degree<=1,Return[None]]; order=1/(degree-1),
  "squared-flow", degree=Exponent[Last[states]^2-First[chart["Constraints"]],First[states]];
    If[!IntegerQ[degree]||degree<=2,Return[None]]; order=2/(degree-2),
  _,Return[None]];
 relation=substituteJets[p["Relation"],p["AuxiliaryTarget"],p["Variable"],chart["Value"],
   Function[e,totalDerivative[e,states,chart["Field"],p["Variable"]]]];
 If[chart["ID"]==="squared-flow" && PolynomialQ[relation,states],relation=normalForm[relation,chart]];
 If[!PolynomialQ[relation,states],Return[None]];
 maximum=Max[Prepend[(If[Length[states]===1,{order},{order,order+1}].# & /@
    (First /@ CoefficientRules[Expand[relation],states])),0]];
 <|"AuxiliaryOrder"->order,"MaximumOrder"->maximum,"TargetOrders"->Lookup[balances,"Order"]|>
];

PainleveTest[p_Association] := TimeConstrained[painleveLaurent[p], 5,
 <|"Status"->"Timeout", "Branches"->{}|>];

painleveLaurent[p_] := Module[{f,u,z,t,jets,n,poly,terms,balances},
 If[Lookup[p,"Autonomy",None]=!="Autonomous" || Lookup[p,"InputDenominators",{}]=!={},
  Return[<|"Status"->"Unsupported","Branches"->{}|>]];
 {f,u,z}=Lookup[p,{"Original","OriginalTarget","Variable"}];
 n=Max[Prepend[Cases[f,Derivative[k_Integer][h_][arg_] /; h===Head[u]&&arg===z:>k,{0,Infinity}],0]];
 jets=Table[Unique["jet"],{n+1}];
 poly=f/.Thread[Prepend[Table[D[u,{z,k}],{k,n}],u]->jets];
 If[n==0 || !FreeQ[poly,z] || !PolynomialQ[poly,jets],
  Return[<|"Status"->"Unsupported","Branches"->{}|>]];
 balances=PoleBalance[f,u,z];
 If[!ListQ[balances] || balances==={},
  Return[<|"Status"->"NoBalance","Branches"->{}|>]];
 terms=First /@ CoefficientRules[poly,jets];
 <|"Status"->"Analyzed","Branches"->Flatten[Function[bal,Module[
   {order=bal["Order"],amp=bal["Amplitude"], amplitudes,weight,index=bal["ResonanceVariable"]},
   If[!IntegerQ[order],Return[{<|"Order"->order,"Status"->"FractionalOrder","Resonances"->{}|>},Module]];
   amplitudes=Quiet[Solve[bal["LeadingEquation"] && amp!=0,amp,Complexes]];
   If[!ListQ[amplitudes] || amplitudes==={} || !AllTrue[amplitudes,MatchQ[#,{_Rule}]&],
    Return[{<|"Order"->order,"Status"->"Undecided","Resonances"->{}|>},Module]];
   weight=Max[(Range[order,order+n].#&)/@terms];
   Function[rule,Module[{roots,resonances,series,coefficient,eq,linear,check,checks={},flag="Compatible",ass},
    ass=p["Assumptions"] && (amp!=0/.rule);
    roots=Quiet[Solve[bal["ResonanceEquation"]/.rule,index,Complexes]];
    If[!ListQ[roots] || !AllTrue[roots,MatchQ[#,{_Rule}]&],
     Return[<|"Order"->order,"Status"->"Undecided","Resonances"->{}|>,Module]];
    resonances=Sort[DeleteDuplicates[index/.roots]];
    If[!VectorQ[resonances,IntegerQ] || !MemberQ[resonances,-1] ||
       AnyTrue[DeleteCases[resonances,-1],#<=0&] || Length[resonances]!=n ||
       Max[resonances]>40,
     Return[<|"Order"->order,"Amplitude"->(amp/.rule),"Status"->"UnresolvedResonances","Resonances"->resonances|>,Module]];
    series=(amp/.rule)t^-order;
    Do[
     coefficient=Unique["laurent"];
     eq=Expand[SeriesCoefficient[
       t^weight (poly/.Thread[jets->Table[D[series+coefficient t^(j-order),{t,k}],{k,0,n}]]),
       {t,0,j}]];
     If[MemberQ[resonances,j],
      check=FullSimplify[eq==0,ass];
      AppendTo[checks,<|"Index"->j,"Condition"->check|>];
      Which[check===False,flag="Incompatible";Break[],
       check=!=True,flag="Conditional";Break[]];
      series+=coefficient t^(j-order),
      linear=FullSimplify[Coefficient[eq,coefficient],ass];
      If[!PolynomialQ[eq,coefficient] || Exponent[eq,coefficient]>1,flag="Undecided";Break[]];
      If[!TrueQ[FullSimplify[linear!=0,ass]],flag="Undecided";Break[]];
      series-=Together[(eq/.coefficient->0)/linear] t^(j-order)],
     {j,Max[0,Max[resonances]]}];
    <|"Order"->order,"Amplitude"->(amp/.rule),"Status"->flag,
      "Resonances"->resonances,"Checks"->checks|>
   ]] /@ amplitudes
  ]] /@ balances,1]|>
];

PoleBalance[original_, target_, z_] := Module[
 {expr, n, jets, rules, num, terms, powers, weights, pole, amp, index, res,
  candidates, cancelCandidates, weightGroups, indices, leading, values, descWeights,
  records, leadPoly, resPoly, lead2, res2, fuchs, roots, chosenWeight,
  leadExpr, resExpr},
 (* Accept both a residual and an equation.  CoefficientRules on an Equal
    used to fail silently and return an empty list. *)
 expr = If[MatchQ[original, _Equal], Subtract @@ List @@ original, original];
 n = Max[Prepend[Cases[expr, Derivative[k_Integer][h_][arg_] /; h === Head[target] && arg === z :> k, {0, Infinity}], 0]];
 jets = Table[Unique["uJet"], {n + 1}];
 rules = Join[{target -> First[jets]}, Table[Derivative[k][Head[target]][z] -> jets[[k + 1]], {k, 1, n}]];
 num = Expand[Numerator[Together[expr]] /. rules];
 If[!PolynomialQ[num, jets], Return[Failure["UnsupportedResidual", <|"Residual" -> expr|>], Module]];
 terms = CoefficientRules[num, jets]; powers = First /@ terms;
 weights = (Total[#] pole + Range[0, n] . # &) /@ powers;
 (* 1. Pairwise intersections of distinct weight lines. *)
 candidates = DeleteDuplicates[Flatten[Table[
   Cases[Quiet[Solve[weights[[i]] == weights[[j]] && pole > 0, pole, Reals]],
     Rule[pole, x_?NumericQ] :> x, Infinity],
   {i, Length[terms]}, {j, i + 1, Length[terms]}]]];
 (* 2. Cancellation roots of equal-weight groups (e.g. u u''' - 3 u' u'' at pole = 1). *)
 weightGroups = Select[GatherBy[Range[Length[terms]], weights[[#]] &], Length[#] >= 2 &];
 cancelCandidates = DeleteDuplicates[Flatten[Function[grp, Module[{symVals, grpCoeff},
   symVals = Table[(-1)^k Pochhammer[pole, k], {k, 0, n}];
   grpCoeff = Expand[Total[Function[idx,
     Last[terms[[idx]]] * Product[symVals[[k + 1]]^powers[[idx, k + 1]], {k, 0, n}]] /@ grp]];
   If[grpCoeff === 0 || FreeQ[grpCoeff, pole], {},
     Cases[Quiet[Solve[grpCoeff == 0 && pole > 0, pole, Reals]],
       Rule[pole, x_?NumericQ] :> x, Infinity]]
 ]] /@ weightGroups]];
 candidates = Sort[DeleteDuplicates[Join[
   Select[candidates, Count[weights /. pole -> #, Max[weights /. pole -> #]] >= 2 &],
   Select[cancelCandidates, Module[{wVals = weights /. pole -> #, mx},
     mx = Max[wVals];
     AnyTrue[weightGroups, Length[#] >= 2 && (weights[[First[#]]] /. pole -> #) === mx &]] &]
 ]]];
 records = Table[
   values = weights /. pole -> order;
   descWeights = Reverse[Sort[DeleteDuplicates[values]]];
   values = Table[amp (-1)^k Pochhammer[order, k], {k, 0, n}];
   leadPoly = 0; chosenWeight = None;
   Do[
     indices = Flatten[Position[weights /. pole -> order, wLvl]];
     leading = Total[(Last[terms[[#]]] Times @@ MapThread[Power, {jets, powers[[#]]}] &) /@ indices];
     leadExpr = Expand[leading /. Thread[jets -> values]];
     If[leadExpr =!= 0, leadPoly = leadExpr; chosenWeight = wLvl; Break[]],
     {wLvl, descWeights}];
   (* Compute resonance polynomial from the highest weight level with non-vanishing linear perturbation. *)
   res = 0;
   Do[
     indices = Flatten[Position[weights /. pole -> order, wLvl]];
     leading = Total[(Last[terms[[#]]] Times @@ MapThread[Power, {jets, powers[[#]]}] &) /@ indices];
     resExpr = Expand[Total[Table[
       (D[leading, jets[[k + 1]]] /. Thread[jets -> values]) Product[index - order - j, {j, 0, k - 1}],
       {k, 0, n}]]];
     If[resExpr =!= 0, res = resExpr; Break[]],
     {wLvl, descWeights}];
   If[chosenWeight === None,
     (* All weight levels cancelled identically for every amp (exact scaling balance, amp free). *)
     If[res === 0, Nothing,
       res2 = res; While[res2 =!= 0 && Expand[res2 /. amp -> 0] === 0, res2 = Expand[res2/amp]];
       roots = DeleteDuplicates[Quiet[Solve[res2 == 0, index]]];
       <|"Order" -> order, "Amplitude" -> amp, "LeadingEquation" -> True,
         "ResonanceVariable" -> index, "ResonanceEquation" -> (Factor[res] == 0),
         "FuchsPolynomial" -> Factor[res2], "FuchsIndices" -> roots,
         "Scope" -> "Generic dominant balance (free leading amplitude after exact cancellation). Not the full Painleve compatibility test."|>],
     lead2 = leadPoly; While[lead2 =!= 0 && Expand[lead2 /. amp -> 0] === 0, lead2 = Expand[lead2/amp]];
     If[FreeQ[lead2, amp], Nothing,
       res2 = res; While[res2 =!= 0 && Expand[res2 /. amp -> 0] === 0, res2 = Expand[res2/amp]];
       fuchs = If[res2 === 0, 0, Factor[Resultant[lead2, res2, amp]]];
       roots = If[fuchs === 0, {}, DeleteDuplicates[Quiet[Solve[fuchs == 0, index]]]];
       <|"Order" -> order, "Amplitude" -> amp, "LeadingEquation" -> (leadPoly == 0),
         "ResonanceVariable" -> index, "ResonanceEquation" -> (Factor[res] == 0),
         "FuchsPolynomial" -> fuchs, "FuchsIndices" -> roots,
         "Scope" -> "Generic dominant balance; Fuchs indices are obtained after eliminating the leading amplitude. Not the full Painleve compatibility test."|>]],
   {order, candidates}];
 DeleteCases[records, Nothing]
];
