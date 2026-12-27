Options[VerifySolution] = {"DomainCertificate" -> Automatic};

VerifySolution[p_Association, auxiliaryFormula_, conditions_: True, opts:OptionsPattern[]] :=
 verifySolution[p, auxiliaryFormula, conditions, OptionValue["DomainCertificate"], False];

(* Within one solve, the same parameter region can recur for several
   formula branches. The feasibility query has no dependence on the formula
   once its parameter restrictions have been included. *)
verificationFeasibility[assumptions_,symbols_] := Module[{active,key,result},
 active=Select[symbols,!FreeQ[assumptions,#]&];
 key=With[{vars=active},HoldComplete[assumptions,vars,Complexes]];
 If[AssociationQ[$semFeasibilityCache] && KeyExistsQ[$semFeasibilityCache,key],
   $semFeasibilityHits++;Return[$semFeasibilityCache[key]]];
 If[AssociationQ[$semFeasibilityCache],$semFeasibilityCalls++];
 result=Quiet[TimeConstrained[Reduce[assumptions,active,Complexes],$semLimits["Feasible"],$TimedOut]];
 If[AssociationQ[$semFeasibilityCache] && FreeQ[result,$TimedOut|$Aborted|$Failed|_Reduce|_Exists|_ForAll],
   AssociateTo[$semFeasibilityCache,key->result]];
 result
];

verifySolution[p_, auxiliaryFormula_, conditions_, certificateMode_, composed_, chartProof_:None] := Block[{$Assumptions = True}, Module[
 {z = p["Variable"], w = p["AuxiliaryTarget"], u = p["OriginalTarget"], ordinary, formula, original, auxiliary,
  domain, checks, symbols, feasible, reality, recordedDomain,originalDomains,localDomain,verification,
  parameterAssumptions,integrationConstants,domainFactors,parameterDomainCondition,cheapDomain,compose,auxiliaryIdentity,chartRules,
  auxiliaryRoot,constantCondition,compiledOutput,relationView=None},
 If[!FreeQ[conditions, z | Head[w] | Head[u]], Return[Failure["NonParameterConditions", <||>], Module]];
 If[!MemberQ[{Automatic, False}, certificateMode],
   Return[Failure["InvalidDomainCertificateOption", <|"Value" -> certificateMode|>], Module]];
 domain = p["Domain"]; ordinary[e_] := D[e, z];
 formula = substituteJets[p["Relation"], w, z, auxiliaryFormula, ordinary];
 If[!FreeQ[{formula, auxiliaryFormula}, _DirectedInfinity | Indeterminate | _Interval | _Around], Return[<|"Status" -> "Rejected", "Reason" -> "UndefinedOrSetValuedFormula"|>, Module]];
 auxiliaryRoot = composed === "AuxiliaryRoot";
 compose = composed === "Construction" || (MemberQ[{"Identity","SquaredIdentity"},composed] &&
   TrueQ[Quiet[TimeConstrained[
     auxiliaryIdentity = p["Auxiliary"];
     If[composed === "SquaredIdentity",
      (* Check the differentiated flow even at a constant root. *)
      auxiliaryIdentity = {auxiliaryIdentity,
        Cancel[D[auxiliaryIdentity,z]/D[w,z]]}];
     And @@ (TrueQ[FullSimplify[
       ellipticReduce[Together[TrigToExp[substituteJets[#, w, z, auxiliaryFormula, ordinary]]]] == 0,
       conditions && p["Assumptions"] && Element[z, domain]]]& /@ Flatten[{auxiliaryIdentity}]),
     $semLimits["ResidualSimplify"], False]]]);
 If[compose, {original, auxiliary} = {0, 0},
  If[!auxiliaryRoot, formula = Together[TrigToExp[formula]]];
  original = Together[TrigToExp[substituteJets[p["Original"], u, z, formula, ordinary]]];
  (* The registered constant-root constructor checks P(root)==0; never trust it if a state symbol leaked or the residual is nonzero. *)
  auxiliary = Which[
    auxiliaryRoot && FreeQ[auxiliaryFormula, Head[w]] && !MissingQ[p["Auxiliary"]],
     With[{auxRes = Quiet[TimeConstrained[FullSimplify[
       Together[TrigToExp[substituteJets[p["Auxiliary"], w, z, auxiliaryFormula, ordinary]]] == 0,
       conditions && p["Assumptions"]], 0.25, Automatic]]},
       If[auxRes === True, 0,
         If[auxRes === False, 1,
           Together[TrigToExp[substituteJets[p["Auxiliary"], w, z, auxiliaryFormula, ordinary]]]]]],
    auxiliaryRoot, 1,
    MissingQ[p["Auxiliary"]],
     If[KeyExistsQ[p["AuxiliaryInput"], "States"] && Length[p["AuxiliaryInput"]["States"]] === 1 &&
        p["AuxiliaryInput"]["Value"] === First[p["AuxiliaryInput"]["States"]] &&
        Lookup[p["AuxiliaryInput"], "Constraints", {}] === {},
      Together[TrigToExp[D[auxiliaryFormula, z] -
        (First[p["AuxiliaryInput"]["Field"]] /. First[p["AuxiliaryInput"]["States"]] -> auxiliaryFormula)]],
      Missing["ExplicitFlowNeedsStateFormula"]],
    True, Together[TrigToExp[substituteJets[p["Auxiliary"], w, z, auxiliaryFormula, ordinary]]]]];
 (* Non-blocking fast contradiction spot-check on compact non-elliptic composed constructions. *)
 If[compose && composed === "Construction" && LeafCount[formula] <= 120 &&
    FreeQ[{formula, auxiliaryFormula}, _WeierstrassP | _WeierstrassPPrime],
  Module[{spotOrig, spotAux, spotAss = conditions && p["Assumptions"] && Element[z, domain]},
   spotOrig = Quiet[TimeConstrained[FullSimplify[
     Together[TrigToExp[substituteJets[p["Original"], u, z, formula, ordinary]]] == 0,
     spotAss, TimeConstraint -> 0.04], 0.06, Automatic]];
   spotAux = If[MissingQ[p["Auxiliary"]], Automatic, Quiet[TimeConstrained[FullSimplify[
     Together[TrigToExp[substituteJets[p["Auxiliary"], w, z, auxiliaryFormula, ordinary]]] == 0,
     spotAss, TimeConstraint -> 0.04], 0.06, Automatic]]];
   If[spotOrig === False || spotAux === False,
    Return[<|"Status" -> "Rejected", "Reason" -> "ResidualNotZero",
      "Checks" -> {spotOrig =!= False, spotAux =!= False}|>, Module]]]];
 If[compose && AssociationQ[chartProof],
  chartRules=Thread[chartProof["States"] -> NestList[ordinary,auxiliaryFormula,Length[chartProof["States"]]-1]];
  originalDomains=chartProof["DomainFactors"]/.chartRules,
  originalDomains=substituteJets[substituteJets[Lookup[p,"InputDenominators",{}],u,z,formula,ordinary],w,z,auxiliaryFormula,ordinary]];
 domainFactors=DeleteDuplicates[Join[formulaDomainFactors[{formula,auxiliaryFormula},z],originalDomains]];
 (* Reuse the already reduced relation after a successful construction
    proof. Record all guards from the original parameterization first. *)
 If[compose && AssociationQ[chartProof] && KeyExistsQ[chartProof,"OutputFormula"],
  compiledOutput=Quiet[chartProof["OutputFormula"]/.chartRules];
  If[FreeQ[compiledOutput,Alternatives@@chartProof["States"]] &&
     FreeQ[compiledOutput,_DirectedInfinity|Indeterminate] &&
     LeafCount[compiledOutput]<LeafCount[formula],
   domainFactors=DeleteDuplicates[Join[domainFactors,formulaDomainFactors[{compiledOutput},z]]];
   formula=compiledOutput;
   relationView={chartProof["OutputFormula"],chartRules}]];

 parameterDomainCondition=And@@(#!=0&/@Select[domainFactors,FreeQ[#,z]&]);
 symbols = Complement[Union[constantSymbols[{conditions, formula, auxiliaryFormula}], p["Parameters"], p["Coefficients"]], {z}];
 If[AssociationQ[chartProof] && KeyExistsQ[chartProof, "States"] &&
    !FreeQ[{formula, auxiliaryFormula}, Alternatives @@ chartProof["States"]],
   Return[<|"Status" -> "Rejected", "Reason" -> "LeakedStateSymbol"|>, Module]];
 integrationConstants=DeleteDuplicates@Join[Complement[symbols,Join[p["Parameters"],p["Coefficients"]]],
   Cases[{conditions,formula,auxiliaryFormula},C[_Integer],{0,Infinity}]];
 parameterAssumptions=conditions&&p["Assumptions"]&&parameterDomainCondition&&Element[Join[p["Parameters"],p["Coefficients"]],domain];
 feasible = verificationFeasibility[parameterAssumptions,symbols];
 If[feasible === False, Return[<|"Status" -> "Rejected", "Reason" -> "EmptyConditions"|>, Module]];
 If[!FreeQ[{formula, auxiliaryFormula}, _DirectedInfinity | Indeterminate | _Interval | _Around], Return[<|"Status" -> "Rejected", "Reason" -> "UndefinedOrSetValuedFormula"|>, Module]];
 checks = If[compose, {True, True}, Map[
   Function[expression,
    Module[{fast, reduced},
     If[expression === 0, Return[True, Module]];
     fast = Quiet[TimeConstrained[
       FullSimplify[expression == 0, parameterAssumptions && Element[z, domain]],
       $semLimits["ResidualSimplify"], $TimedOut]];
     If[fast === True || fast === False, Return[fast, Module]];
     If[FreeQ[expression, z],
      reduced = Quiet[TimeConstrained[
        Reduce[parameterAssumptions && expression != 0, symbols, domain],
        $semLimits["ResidualReduce"], $TimedOut]];
      If[reduced === False, Return[True, Module]];
      If[reduced === True, Return[False, Module]]];
     fast]],
   Quiet[ellipticReduce /@ {original, auxiliary},
     {PolynomialReduction::poly2, Power::infy}]]];
 recordedDomain = And@@(#!=0&/@domainFactors);
 If[domain===Reals,recordedDomain=Simplify[recordedDomain,conditions&&p["Assumptions"]&&parameterDomainCondition,TimeConstraint->$semLimits["DomainSimplify"]]];
 reality = If[domain === Reals, Quiet[FullSimplify[And@@(ComplexExpand[Im[#],integrationConstants]==0&/@{formula,auxiliaryFormula}),
   parameterAssumptions && Element[z, Reals],TimeConstraint->$semLimits["RealitySimplify"]], FullSimplify::time], True];
 If[reality === False || recordedDomain === False, Return[<|"Status" -> "Rejected", "Reason" -> "EmptyFunctionDomain"|>, Module]];
 cheapDomain=Quiet[TimeConstrained[
     FullSimplify[recordedDomain&&reality,parameterAssumptions&&Element[z,domain],TimeConstraint->$semLimits["CheapDomain"]],
     $semLimits["CheapDomain"],$TimedOut],FullSimplify::time];
   localDomain=Which[
   MemberQ[{True,False},cheapDomain],cheapDomain,
   certificateMode === False,Missing["Deferred"],
   FreeQ[feasible,$TimedOut|$Aborted|$Failed|_Reduce|_Exists|_ForAll]&&
     supportedLocalFormulaQ[TrigToExp[{formula,auxiliaryFormula}]],
   TimeConstrained[localDomainCertificate[recordedDomain&&reality,z,parameterAssumptions,domain,domain===Reals&&reality=!=True],$semLimits["Certificate"],Missing["NotEstablished"]],
   True, Missing["NotEstablished"]];
 If[localDomain===False,Return[<|"Status"->"Rejected","Reason"->"EmptyFunctionDomain"|>,Module]];
 verification=Which[
   MemberQ[checks, False], "Rejected",
   checks=!={True,True}, "Unresolved",
   TrueQ[localDomain], "Verified",
   True, "ResidualVerified"];
 constantCondition = If[FreeQ[formula,z], True, Quiet[TimeConstrained[
   If[compose && AssociationQ[chartProof], chartProof["OutputDerivative"] /. chartRules, D[formula,z]]==0,
   $semLimits["CheapDomain"],Missing["NotEstablished"]]]];
 If[!MissingQ[constantCondition] && !MemberQ[{True,False},constantCondition],
  constantCondition=Quiet[TimeConstrained[FullSimplify[constantCondition,parameterAssumptions,
    TimeConstraint->$semLimits["CheapDomain"]],$semLimits["CheapDomain"],constantCondition],FullSimplify::time]];
 <|"Status" -> verification,
   "Reason" -> If[verification === "Rejected", "ResidualNotZero", None],
   "Formula" -> formula, "AuxiliaryFormula" -> auxiliaryFormula,
   "PresentationRelation" -> relationView,
   "Conditions" -> (conditions && p["Assumptions"] && parameterDomainCondition),
   "Checks" -> checks, "VerificationMethod" -> If[compose, "CompiledIdentity", "DirectSubstitution"],
   "OriginalResidual" -> original, "AuxiliaryResidual" -> auxiliary,
   "DomainCondition" -> recordedDomain, "ParameterDomainCondition" -> parameterDomainCondition,
   "RealityCondition" -> reality,
   "ParameterDomain"->domain,"IntegrationConstants"->integrationConstants,"IntegrationConstantDomain"->Complexes,
   "Guarantee" -> If[verification==="Verified","ResidualsAndNonemptyLocalDomain","ResidualsOnRecordedDomain"],
   "DomainExistence" -> Which[TrueQ[localDomain],"Established",localDomain===False,"Empty",True,"NotEstablished"],
   "LocalDomainCertificate"->localDomain,"DomainCertificateMode"->If[certificateMode===False,"Deferred","Automatic"],
   "OutputConstantCondition"->constantCondition|>
]];

supportedLocalFormulaQ[expressions_]:=Complement[
 DeleteDuplicates[Cases[expressions,h_[___]:>h,{0,Infinity}]],{List,Plus,Times,Power,Exp,Complex,Rational}]==={};

(* Rational domains admit exact quantifier elimination. For other formulas an
   admissible regular point is a sufficient certificate, never a completeness
   test: failure to certify a point must not discard a family. *)
localDomainCertificate[domain_,z_,assumptions_,field_,requireInterval_:False]:=Module[{answer,points,center,radius},
 answer=Quiet[FullSimplify[domain,assumptions&&Element[z,field],TimeConstraint->$semLimits["LocalDomainSimplify"]],FullSimplify::time];
 If[MemberQ[{True,False},answer],Return[answer,Module]];
 If[TrueQ[requireInterval],
  center=Unique["center"];radius=Unique["radius"];
  answer=Quiet[TimeConstrained[With[{x=z,c=center,r=radius,f=answer},
    Resolve[Exists[{c,r},r>0&&ForAll[x,Implies[c-r<x<c+r,f]]],Reals]],$semLimits["IntervalResolve"],$TimedOut]];
  Return[If[FreeQ[answer,$TimedOut|_Resolve|_Exists|_ForAll],FullSimplify[answer,assumptions,TimeConstraint->$semLimits["DomainSimplify"]],Missing["NotEstablished"]],Module]];
 points=Quiet[FullSimplify[domain/.z->#,assumptions,TimeConstraint->$semLimits["PointCheck"]]&/@{0,1,-1}];
 If[MemberQ[points,True],Return[True,Module]];
 If[FreeQ[domain,Exp|Log|Sin|Cos|Sinh|Cosh|WeierstrassP|WeierstrassPPrime]&&
   FreeQ[domain,Power[b_,e_]/;!IntegerQ[e]&&!FreeQ[b,z]],
  answer=Quiet[TimeConstrained[With[{x=z,f=domain},Resolve[Exists[x,f],field]],$semLimits["IntervalResolve"],$TimedOut]];
  If[FreeQ[answer,$TimedOut|_Resolve|_Exists],Return[FullSimplify[answer,assumptions,TimeConstraint->$semLimits["DomainSimplify"]],Module]]];
 Missing["NotEstablished"]
];

(* A positive fractional power of a parameter can vanish without creating
   a singularity in z. The corresponding z-dependent power can branch. *)
formulaDomainFactors[expressions_, z_] := DeleteDuplicates@Join[
 Cases[expressions, Power[b_, e_] /; !(TrueQ[e>0] &&
   (IntegerQ[e] || (MatchQ[e,_Rational] && FreeQ[b,z]))) :> b, {0, Infinity}],
 Cases[expressions, Log[b_] :> b, {0, Infinity}],
 Cases[expressions, (Coth|Csch)[b_] :> Sinh[b], {0, Infinity}],
 Cases[expressions, (Tanh|Sech)[b_] :> Cosh[b], {0, Infinity}],
 Cases[expressions, (Cot|Csc)[b_] :> Sin[b], {0, Infinity}],
 Cases[expressions, (Tan|Sec)[b_] :> Cos[b], {0, Infinity}]];

(* The monic Weierstrass identity applies for all invariants, including zero discriminant.
   https://mathworld.wolfram.com/WeierstrassEllipticFunction.html *)
