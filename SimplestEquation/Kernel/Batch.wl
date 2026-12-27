(* Each search uses the original ODE, with no substitution of parameter values. *)
PlannedProblem[orig_Association, aux_Association, row_Association] := Module[
 {o=orig, relation=KeyTake[row,{"Relation","Coefficients","InputDenominators"}]},
 o["Assumptions"] = Lookup[o,"Assumptions",True] && Lookup[row,"Guard",True];
 CreateProblem[o,aux,relation]
];

(* Keep the branch equations together with the verification conditions.
   Reality is reported separately for complex-domain problems. *)
(* Only bijective changes of the integration constants are allowed here.
   Preserve branch, domain and reality guards under the same inverse map. *)
constantChart[formula_, c_] := Module[{parts, part, offset},
 parts = Cases[formula, e : (_Plus | _Times) /; !FreeQ[e,c] &&
    PolynomialQ[e,c] && Exponent[e,c] === 1 &&
    MatchQ[Coefficient[e,c],_Integer|_Rational], {0,Infinity}];
 If[parts === {},Return[{0,1}]];
 part = First[MaximalBy[parts,LeafCount]];
 offset = If[Head[part]===Plus,Total[Cases[List@@part,_Integer|_Rational]],0];
 {offset,Coefficient[part,c]}
];

canonicalBatchFamily[f_, reserved_] := Module[
 {constants=Lookup[f,"IntegrationConstants",{}], names, targets, inverse, inverseRule, keys, fresh, result},
 If[constants === {} || !VectorQ[constants,MatchQ[#,_Symbol]&] || !DuplicateFreeQ[constants],
    Return[f]];
 keys = {"Formula","Conditions","ParameterCondition","DomainCondition","RealityCondition","AuxiliaryFormula",
    "ParameterDomainCondition","CoefficientRules","ConstantCondition","PresentationRelation"};
 names = SymbolName /@ Cases[{reserved,KeyTake[f,keys]},_Symbol,Infinity,Heads->True];
 fresh[i_] := Symbol["SimplestEquation`Private`" <>
    NestWhile[#<>"x"&, "semC"<>ToString[i], MemberQ[names,#]&]];
 targets = Array[fresh,Length[constants]];
 inverseRule[c_,new_] := With[{ab=constantChart[f["Formula"],c]},
   c -> (new-First[ab])/Last[ab]];
 inverse = MapThread[inverseRule,{constants,targets}];
 result=Join[f,KeyTake[f,keys] /. inverse];
 (* Expand only affine changes of constants. Expanding unrelated radicands
    or curve invariants can split identical function arguments. *)
 result["Formula"] = result["Formula"] /. t:Times[_Integer|_Rational,_Plus] :>
    Expand[t,Alternatives@@targets];
 Join[result,<|"IntegrationConstants"->targets,"InverseConstantRules"->inverse|>]
];

Options[BatchFamilies]={"Canonical"->True};
BatchFamilies[result_Association, OptionsPattern[]] := Module[{families,original},
 families = Map[Function[f,Append[f,"Conditions" ->
   (Lookup[f,"ParameterCondition",True] && Lookup[f,"Conditions",True])]],Lookup[result,"Families",{}]];
 original = Lookup[result,"Problem",<||>];
 If[TrueQ[OptionValue["Canonical"]], canonicalBatchFamily[#,original]& /@ families, families]
];

batchUnion[runs_, original_: None] := Module[{records, view, merge, z, protected},
 records = Flatten[MapIndexed[Function[{run,id},
   If[AssociationQ[run["Result"]],
    MapIndexed[Function[{family,idx},Append[family,"Origin"->Join[id,idx]]],
      BatchFamilies[run["Result"]]],{}]],runs],1];
 If[AssociationQ[original],
   z = original["Variable"];
   protected = SymbolName /@ constantSymbols[original];
   view[f_] := Module[{formula, parts, valueCoordinate, guard, rules},
     {formula, parts} = compactDisplay[f["Formula"], fullGuard[f], z];
     rules = presentationCoordinateRules[formula, parts, protected];
     {formula, parts} = {formula, parts} /. rules;
     {formula, parts, valueCoordinate} = canonicalPresentation[formula, parts, z, protected,
       Lookup[f,"IntegrationConstants",{}], Lookup[original,"Domain",Complexes]];
     guard = And @@ Flatten[parts,1];
     Join[f,<|"Formula"->formula,"Conditions"->guard,"DomainCondition"->True,
       "RealityCondition"->True,
       "IntegrationConstants"->If[valueCoordinate,{},Lookup[f,"IntegrationConstants",{}]]|>]
   ];
   records = view /@ records];
 merge[group_] := <|"Formula"->First[group]["Formula"],
   "IntegrationConstants"->Lookup[First[group],"IntegrationConstants",{}],
   "Status"->First[group]["Status"],
   "Alternatives"->(KeyTake[#,
     {"Conditions","DomainCondition","RealityCondition","Origin"}]& /@ group),
   "Condition"->Or @@ (Function[f,f["Conditions"] && Lookup[f,"DomainCondition",True] && Lookup[f,"RealityCondition",True]] /@ group)|>;
 merge /@ GatherBy[records, {#["Formula"],Lookup[#,"IntegrationConstants",{}],#["Status"]}&]
];

Options[ScanSolutions] = Options[SolveProblem];
ScanSolutions[orig_Association, auxiliaries_List, opts:OptionsPattern[]] := Module[
 {run, scan, runs},
 run[aux_,row_] := Module[{p=PlannedProblem[orig,aux,row]},
   <|"Auxiliary"->aux,"Plan"->row,"Result"->If[FailureQ[p],p,SolveProblem[p,opts]]|>];
 scan[aux_] := Module[{plan=AnsatzPlan[orig,aux]},
   Which[FailureQ[plan],{<|"Auxiliary"->aux,"Result"->plan|>},
    plan === {},{<|"Auxiliary"->aux,"Result"->Failure["NoBasis",<||>]|>},
    True,run[aux,#]& /@ plan]];
 runs = Flatten[scan /@ auxiliaries,1];
 <|"Runs"->runs,"Union"->batchUnion[runs],"CompactUnion"->batchUnion[runs,orig]|>
];
