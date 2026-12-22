VerificationTest[
 SimplestEquation`Private`registeredCoverageQ[{
   <|"Source" -> "ClassicalSEM", "AuxiliaryMethod" -> "QuadraticLinearization"|>,
   <|"Source" -> "ClassicalSEM", "AuxiliaryMethod" -> "DSolve"|>}],
 False, TestID -> "DSolve branch prevents a registered-reconstructor coverage claim"]

VerificationTest[
 SimplestEquation`Private`registeredCoverageQ[{
   <|"Source" -> "Equilibrium"|>,
   <|"Source" -> "ClassicalSEM", "AuxiliaryMethod" -> "QuadraticLinearization"|>}],
 True, TestID -> "An equilibrium branch does not invalidate registered reconstruction"]
VerificationTest[Module[{u,q,z,p,r,families,check},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u''[z]-1/2-2u[z]^3,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->q'[z]^2==q[z]+q[z]^4,"Target"->q[z]|>,
  <|"Relation"->q[z],"Coefficients"->{}|>];
 r=SimplestEquation`SolveProblem[p,"TimeLimit"->10];
 families=Select[r["Families"],Lookup[#,"AuxiliaryMethod",None]==="QuarticWeierstrass"&&
   #["VerificationMethod"]==="CompiledIdentity"&];
 If[families==={},False,
  With[{f=First[SortBy[families,LeafCount[#["AuxiliaryFormula"]]&]]},
   check=SimplestEquation`VerifySolution[p,f["AuxiliaryFormula"],f["Conditions"],"DomainCertificate"->False];
   f["Checks"]==={True,True}&&check["Checks"]==={True,True}&&
    r["Reconstruction"]["Coverage"]==="CompleteForRegisteredAuxiliary"&&
    NoneTrue[r["Families"],Lookup[#,"AuxiliaryMethod",None]==="EllipticEquilibrium"&]]]],
 True,TestID->"Constructive elliptic verification agrees with fresh substitution"]

VerificationTest[Module[{u,q,z,p,r},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u''[z]+2u[z]-2u[z]^3,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->q'[z]^2==(1-q[z]^2)^2,"Target"->q[z]|>,
  <|"Relation"->1/q[z],"Coefficients"->{}|>];
 r=SimplestEquation`SolveProblem[p,"TimeLimit"->10];
 AnyTrue[r["Families"],Lookup[#,"AuxiliaryMethod",None]==="QuadraticLinearization"&&
  #["VerificationMethod"]==="CompiledIdentity"&&#["Checks"]==={True,True}&&
  !FreeQ[#["DomainCondition"],#["AuxiliaryFormula"]]&]],
 True,TestID->"Composed verification on a polynomial square retains a rational ansatz guard"]

VerificationTest[Module[{q,z,a,candidates,elliptic,lower,shift,init,subs,w,wp},
 candidates=SimplestEquation`Private`complexSquaredCandidates[a q^4+q,q,z,True];
 elliptic=SelectFirst[candidates,#["Method"]==="QuarticWeierstrass"&];
 lower=SelectFirst[candidates,#["Method"]==="SquaredLinearFlow"&];
 {shift}=elliptic["Constants"];
 init=lower["Constants"];subs=Join[{a->0},Thread[init->{1,1}]];
 w=WeierstrassP[z,{0,-1/8}]; wp=WeierstrassPPrime[z,{0,-1/8}];
 {elliptic["Conditions"]/.a->2,
  Together[(elliptic["Formula"]/.{a->2,shift->0}) - 2 w^2/(1/2-Sqrt[2] wp)]===0,
  lower["Conditions"]/.subs,Expand[lower["Formula"]/.subs]===1+z+z^2/4}],
 {True,True,True,True},
 TestID->"The quartic pole formula and its degree-drop flow both have exact specializations"]

VerificationTest[Module[{u,q,z,a,p,f},
 p=SimplestEquation`CreateProblem[
  <|"Residual"->u'[z]-1,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->q'[z]==1,"Target"->q[z]|>,<|"Relation"->q[z]|>];
 f=SimplestEquation`VerifySolution[p,z+Sqrt[a],a==0,"DomainCertificate"->False];
 {f["Checks"],f["ParameterDomainCondition"]}],
 {{True,True},True},TestID->"A vanishing fractional-power parameter preserves a regular solution"]

VerificationTest[Module[{q, k0, k1, k2, k3, k4, r0, r1, r2, polynomial, assignments, roots},
 polynomial = k0 + k1 q + k2 q^2 + k3 q^3 + k4 q^4;
 assignments = SimplestEquation`Private`squareWitnessAssignments[polynomial, q, {r0,r1,r2}];
 roots[coefficients_] := Module[{specialized},
   specialized = Quiet[assignments /. Thread[{k0,k1,k2,k3,k4} -> coefficients]];
   Sort[({r0,r1,r2} /. First[#]) & /@ Select[specialized, TrueQ[Last[#]] &]]];
 {roots[{16,24,25,12,4}], roots[{16,24,9,0,0}], roots[{0,0,0,0,0}]}],
 {{{-4,-3,-2},{4,3,2}},{{-4,-3,0},{4,3,0}},{{0,0,0}}},
 TestID -> "Square-coefficient recovery retains both signs and degree drops"]

VerificationTest[Module[{q, k, r, family, normalized},
 family = <|"Formula" -> r, "AuxiliaryFormula" -> r q,
   "CoefficientRules" -> {k -> -2 r}, "Conditions" -> r != 0,
   "IntegrationConstants" -> {r}|>;
 normalized = SimplestEquation`Private`normalizeSquareFamily[family,
   <|"SquarePolynomial" -> k, "States" -> {q}, "WitnessVariables" -> {r}|>];
 {Length[normalized], FreeQ[normalized, r], First[normalized]["Formula"] /. k -> 2,
   First[normalized]["Conditions"] /. k -> 2, First[normalized]["Conditions"] /. k -> 0}],
 {1, True, -1, True, False},
 TestID -> "Determined square coefficients are recovered from declared parameters"]

VerificationTest[Module[{a,b,q,z,p,f,result,singular},
 p=<|"Parameters"->{a,b}|>;
 f=<|"Formula"->a q[z]+b,"AuxiliaryFormula"->q[z]+a,
   "Conditions"->(a==1&&b==0),"ParameterCondition"->(a==1&&b==0),
   "DomainCondition"->(q[z]+a!=0)|>;
 result=SimplestEquation`Private`specializeFamilyParameters[f,p];
 singular=SimplestEquation`Private`specializeFamilyParameters[
   <|"Formula"->1/a,"AuxiliaryFormula"->1,"Conditions"->(a==0)|>,p];
 {result["Formula"]===q[z],result["AuxiliaryFormula"]===q[z]+1,
   result["Conditions"]===(a==1&&b==0),singular["Formula"]===1/a}],
 {True,True,True,True},
 TestID -> "Fixed parameters specialize output without removing conditions or creating singular formulas"]

VerificationTest[Module[{u,q,z,a,b,p,r,families,at},
 p=SimplestEquation`CreateProblem[
   <|"Residual"->u'[z],"Target"->u[z],"Variable"->z|>,
   <|"Equation"->q'[z]==a q[z]^2+b q[z],"Target"->q[z]|>,
   <|"Relation"->q[z],"Coefficients"->{}|>];
 r=SimplestEquation`SolveProblem[p,"TimeLimit"->15];
 families=Select[r["Families"],#["Source"]==="Equilibrium"&];
 at[values_]:=Union[Lookup[Select[families,
    TrueQ[Quiet[#["Conditions"]/.Thread[{a,b}->values]]]&],
   "Formula"] /. Thread[{a,b}->values]];
 {at[{1,2}],at[{0,2}],FreeQ[families,s_Symbol /; StringMatchQ[SymbolName[s],"q"~~DigitCharacter..]],
  AnyTrue[families, #["Formula"]===q[0] && MemberQ[#["IntegrationConstants"],q[0]]&],r["Unresolved"]}],
 {{-2,0},{0},True,True,{}},
 TestID->"Equilibrium outputs eliminate the state witness and preserve degree drops and free initial data"]

VerificationTest[Module[{q,z,a,shift,witness,p,f,normalized,specialized},
 p=<|"Auxiliary"->q'[z]^2-1-a q[z]^4,"AuxiliaryTarget"->q[z],"Variable"->z,
   "Assumptions"->a!=0,"Parameters"->{a},"Coefficients"->{}|>;
 f=<|"Source"->"ClassicalSEM","AuxiliaryMethod"->"SimpleRootWeierstrass",
   "AuxiliaryAlgebraicRoot"->witness,"Formula"->witness+z-shift,"AuxiliaryFormula"->witness+z-shift,
   "Conditions"->(a!=0&&1+a witness^4==0&&4 a witness^3!=0),
   "IntegrationConstants"->{witness,shift}|>;
 normalized=SimplestEquation`Private`normalizeAlgebraicFamily[f,p];
 specialized=normalized/.a->-1;
 {FreeQ[normalized, witness | _Root],Union[Lookup[specialized,"Formula"]/.{z->0,shift->0}] === Union[{-1,1,-I,I}],
   Lookup[specialized,"Conditions"],Union[Lookup[normalized,"IntegrationConstants"]] === {{shift}}}],
 {True,True,{True,True,True,True},True},
 TestID->"Elliptic root witnesses become explicit radicals while the phase remains free"]

VerificationTest[Module[{q, coefficients, symbolic, check},
 check[values_] := Module[{roots, polynomial, expected},
   coefficients = Table[Unique["coefficient"], {Length[values]}];
   symbolic = SimplestEquation`Private`auxiliaryRadicals[coefficients];
   roots = RootReduce[Quiet[symbolic /. Thread[coefficients -> values]]];
   polynomial = values . Table[q^i, {i, 0, Length[values] - 1}];
   expected = RootReduce[q /. Solve[polynomial == 0, q, Cubics -> False, Quartics -> False]];
   FreeQ[symbolic, _Root] && Union[roots] === Union[expected]];
 And @@ (check /@ {{-8,0,0,1}, {0,0,0,1}, {2,3,0,1}, {1,0,-2,0,1},
    {0,4,0,0,1}, {2,-3,5,2,1}, {3+I,2-I,1,0,1}})],
 True, TestID -> "Cardano and Ferrari preserve cubic and quartic roots across specializations"]

VerificationTest[Module[{q, z, root, p, f, normalized},
 root = Root[#^4 + # - 1 &, 2];
 p = <|"Auxiliary" -> q'[z]^2 - q[z]^4 - q[z] + 1,
   "AuxiliaryTarget" -> q[z], "Variable" -> z, "Parameters" -> {}, "Coefficients" -> {}|>;
 f = <|"Source" -> "ClassicalSEM", "AuxiliaryMethod" -> "SimpleRootWeierstrass",
   "Formula" -> z + root, "AuxiliaryFormula" -> z + root, "Reason" -> None|>;
 normalized = SimplestEquation`Private`normalizeAlgebraicFamily[f, p];
 {Length[normalized], First[normalized]["Reason"], FreeQ[normalized, _Root],
  RootReduce[First[normalized]["Formula"] /. z -> 0] === root}],
 {1, None, True, True},
 TestID -> "Already selected numeric roots keep their branch and become radicals"]

VerificationTest[Module[{u,q,z,a,k,p,r,f},
 p=SimplestEquation`CreateProblem[
   <|"Residual"->u'[z]+u[z]^2-4,"Target"->u[z],"Variable"->z,"Assumptions"->k!=0|>,
   <|"Equation"->q'[z]^2==k q[z]^4+1,"Target"->q[z]|>,
   <|"Relation"->a+q[z],"Coefficients"->{a}|>];
 r=SimplestEquation`SolveProblem[p,"TimeLimit"->15];
 f=Select[SimplestEquation`SolutionFamilies[r],#["Source"]==="OriginalEquilibrium"&];
 {Union[Lookup[f,"Formula"]],Union[Lookup[f,"Conditions"]] === {k != 0},FreeQ[Lookup[f,"Formula"],a|k|_Root],
  AnyTrue[r["Families"],#["Source"]==="Equilibrium"&]}],
 {{-2,2},True,True,True},
 TestID -> "A free ansatz offset lets the kernel present constants in the original variable"]

VerificationTest[Module[{u,q,z,a,b,c0,c1,mu,k0,k1,k2,k3,k4,p,raw,f},
 p=SimplestEquation`CreateProblem[
   <|"Residual"->u''[z]+2 u[z]^3-mu u'[z]-c0 u[z]+c1,"Target"->u[z],
     "Variable"->z,"Assumptions"->k4!=0|>,
   <|"Equation"->q'[z]^2==k0+k1 q[z]+k2 q[z]^2+k3 q[z]^3+k4 q[z]^4,"Target"->q[z]|>,
   <|"Relation"->a+b q[z],"Coefficients"->{a,b}|>];
 raw={<|"Source"->"ClassicalSEM"|>};
 f=SimplestEquation`Private`affineCubicForceFamilies[p,raw,
   <|"Unresolved"->{}, "Reconstruction"-><|"Coverage"->"CompleteForRegisteredAuxiliary"|>|>];
 {Length[f],Count[Lookup[f,"Formula"],s_ /; !FreeQ[s,_WeierstrassP]],
   FreeQ[Lookup[f,{"Formula","Conditions","DomainCondition"}],a|b|k0|k1|k2|k3|k4|_Root],
   AllTrue[f, Length[#["AuxiliaryLift"]] === 7 &],
   MissingQ[SimplestEquation`Private`affineCubicForceFamilies[
     Join[p,<|"Assumptions"->(k4!=0&&k0==0)|>],raw,
     <|"Unresolved"->{}, "Reconstruction"-><|"Coverage"->"CompleteForRegisteredAuxiliary"|>|>]]}],
 {6,2,True,True,True},
 TestID -> "Affine cubic-force projection detects parameter freedom without equation identifiers"]
