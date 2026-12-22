VerificationTest[Module[{u,z,b,a,r},
 b=SimplestEquation`PoleBalance[u''[z]-6u[z]^2,u[z],z];a=b[[1]]["Amplitude"];r=b[[1]]["ResonanceVariable"];
 {b[[1]]["Order"],Simplify[b[[1]]["LeadingEquation"]/.a->1],Sort[r/.Solve[b[[1]]["ResonanceEquation"]/.a->1,r]]}],
 {2,True,{-1,6}},TestID->"Pole balance and resonances of u''=6u^2"]

VerificationTest[Module[{u,z,b},b=SimplestEquation`PoleBalance[Derivative[4][u][z]-u[z]^2,u[z],z];b[[1]]["Order"]],
 4,TestID->"Pole balance differentiates fourth-order ODE correctly"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==w[z]^2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->10];
 {s["Method"],AnyTrue[s["Families"],!FreeQ[#["Formula"],z]&],AllTrue[s["Families"],#["Checks"]==={True,True}&]}],
 {"ClassicalSEM",True,True},TestID->"Selected sign of squared auxiliary survives coefficient collection"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]+u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==w[z]^2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->10];AnyTrue[s["Families"],!FreeQ[#["Formula"],z]&]],
 True,TestID->"Opposite component of squared auxiliary also survives"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]^2==w[z],"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->10];
 AnyTrue[s["Families"],#["Source"]==="Equilibrium"&&Simplify[#["Formula"]==0,#["Conditions"]]===True&]],
 True,TestID->"Simple constant root is not lost by differentiating squared equation"]

VerificationTest[Module[{u,w,z,a,p,s,condition,q},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==a w[z],"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"Reconstruct"->False];condition=Last[s["Analyses"]]["Condition"];q=First[Last[s["Analyses"]]["Chart"]["States"]];
 With[{vars={a,q},cond=condition,expected=(a==0||q==0)},Resolve[ForAll[vars,Equivalent[cond,expected]],Reals]]],
 True,TestID->"Zero auxiliary parameter and arbitrary constant are retained"]

VerificationTest[Module[{u,w,z,a0,a1,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u''[z]+3u[z]u'[z]+u[z]^3-u[z],"Target"->u[z],"Variable"->z,"Assumptions"->a1!=0|>,
  <|"Equation"->w'''[z]-w'[z]==0,"Target"->w[z]|>,<|"Relation"->a0+a1 w'[z]/w[z],"Coefficients"->{a0,a1}|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->15];
 {Simplify[First[s["Analyses"]]["Condition"]/.{a0->0,a1->1}],AnyTrue[s["Families"],!FreeQ[#["Formula"],z]&]}],
 {True,True},TestID->"STO: direct rational link and original linear third-order auxiliary"]

VerificationTest[Module[{u,w,z,a0,a1,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u''[z]+3u[z]u'[z]+u'[z]+u[z]^3+u[z]^2+u[z]/4,"Target"->u[z],"Variable"->z,"Assumptions"->a1!=0|>,
  <|"Equation"->w'''[z]+w''[z]+w'[z]/4==0,"Target"->w[z]|>,<|"Relation"->a0+a1 w'[z]/w[z],"Coefficients"->{a0,a1}|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->15];
 {Simplify[First[s["Analyses"]]["Condition"]/.{a0->0,a1->1}],AnyTrue[s["Families"],!FreeQ[#["Formula"],z]&]}],
 {True,True},TestID->"Burgers-Huxley: repeated roots are solved in original linear auxiliary"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-Sqrt[2]u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==Sqrt[2]w[z],"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->10];AnyTrue[s["Families"],!FreeQ[#["Formula"],z]&]],
 True,TestID->"Exact algebraic coefficients are accepted throughout SEM"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==0,"Target"->w[z]|>,<|"Relation"->w[z]/w[z]|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->10];
 {Length[p["InputDenominators"]]>0,AnyTrue[s["Families"],#["Formula"]===1&]}],
 {True,True},TestID->"Cancelled denominator is captured before evaluation"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->Derivative[8][u][z]-u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==w[z],"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"Reconstruct"->False];First[s["Analyses"]]["Condition"]],
 True,TestID->"High original derivative order uses the same substitution"]

VerificationTest[Module[{u,w,z,p},
 p=SimplestEquation`CreateProblem[<|"Residual"->u''[z]-2u[z]^3+2u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==1-w[z]^2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 SimplestEquation`VerifySolution[p,2Tanh[z]]["Status"]==="Verified"],False,TestID->"Wrong explicit profile is not accepted"]

VerificationTest[Module[{u,w,z,p,s},
 p=SimplestEquation`CreateProblem[<|"Residual"->u[z]^2+1,"Target"->u[z],"Variable"->z,"Domain"->Reals|>,
  <|"Equation"->w'[z]==0,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 s=SimplestEquation`SolveProblem[p,"TimeLimit"->10];Length[s["Families"]]],
 0,TestID->"Impossible real constant is rejected without vacuous verification"]

VerificationTest[Module[{u,w,z,a,b,p,v},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==0,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 v=SimplestEquation`VerifySolution[p,a^b];
 {v["Status"]==="Verified",TrueQ[v["DomainCondition"]],TrueQ[v["Conditions"]],v["Checks"]}],
 {True,False,False,{True,True}},TestID->"Symbolic power records a nonzero-base condition"]

VerificationTest[Module[{u,w,z,p,r},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==0,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 r=Block[{SimplestEquation`VerifySolution=Function[Null,<|"Status"->"Unresolved","Reason"->"controlled probe"|>]},
  SimplestEquation`SolveProblem[p,"TimeLimit"->10,"Reconstruct"->True]];
 {r["Status"],Length[r["Unresolved"]]>0,r["Reconstruction"]["Status"]}],
 {"Unfinished",True,"Unfinished"},TestID->"Unresolved equilibrium verification is not dropped"]

VerificationTest[Module[{u,w,z,a0,a1,p,r},
 p=SimplestEquation`CreateProblem[<|"Residual"->u''[z]-2u[z]^3+2u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==1-w[z]^2,"Target"->w[z]|>,
  <|"Relation"->a0+a1 w[z],"Coefficients"->{a0,a1}|>];
 r=SimplestEquation`SolveProblem[p,"TimeLimit"->15];
 {Keys[r["Steps"]],Length[r["Steps"]["1.SubstitutedRelation"]],Length[r["Steps"]["2.Residual"]],
  Length[r["Steps"]["3.CoefficientSystem"]],Length[r["Steps"]["4.CoefficientSolution"]],
  Head[r["Steps"]["5.Reconstruction"]]}],
 {{"1.SubstitutedRelation","2.Residual","3.CoefficientSystem","4.CoefficientSolution","5.Reconstruction"},
  2,2,2,2,Association},TestID->"Five readable calculation stages are recorded"]

VerificationTest[Module[{u,w,z,p,v},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==0,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 v=SimplestEquation`VerifySolution[p,1];
 {v["Status"],v["Reason"]}],
 {"Rejected","ResidualNotZero"},TestID->"Explicit nonzero residual is rejected, not unresolved"]

VerificationTest[Module[{k,rules},
 rules=SimplestEquation`Private`discreteParameterRules[k^2==2&&k>0,{k}];
 {Length[rules],rules[[1,1,1]]===k,rules[[1,1,2]]===Sqrt[2]}],
 {1,True,True},TestID->"Discrete parameter assumption is substituted before Reduce"]

VerificationTest[Module[{u,w,z,a0,a1,p,r},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-u[z]-u[z]^4,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==w[z]+w[z]^4,"Target"->w[z]|>,
  <|"Relation"->a0+a1 w[z],"Coefficients"->{a0,a1}|>];
 r=SimplestEquation`SolveProblem[p,"TimeLimit"->20];
 {r["Status"],AnyTrue[r["Families"],#["CoefficientRules"]==={a0->0,a1->1}&&#["Checks"]==={True,True}&],r["Unresolved"]}],
 {"SolutionsFound",True,{}},TestID->"Bernoulli flow reconstructs and verifies its general solution"]

VerificationTest[Module[{u,w,z,a0,a1,p,r},
 p=SimplestEquation`CreateProblem[<|"Residual"->u''[z]-2u[z]^3+2u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==w[z],"Target"->w[z]|>,
  <|"Relation"->a0+a1 w[z],"Coefficients"->{a0,a1}|>];
 r=SimplestEquation`SolveProblem[p,"TimeLimit"->20];
 {p["Autonomy"],Length[r["PoleBalance"]]>0,r["Status"]}],
 {"Autonomous",True,"SolutionsFound"},TestID->"Autonomous equation is classified and pole-balanced"]

VerificationTest[Module[{u,w,z,p,r},
 p=SimplestEquation`CreateProblem[<|"Residual"->z^2 u''[z]-2z u'[z]+2u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==1,"Target"->w[z]|>,
  <|"Relation"->z (a0+a1 w[z]),"Coefficients"->{a0,a1}|>];
 r=SimplestEquation`SolveProblem[p,"TimeLimit"->20];
 {p["Autonomy"],r["Status"],AllTrue[r["Families"],#["Checks"]==={True,True}&],r["Unresolved"]}],
 {"ExplicitVariable","SolutionsFound",True,{}},TestID->"Explicit variable coefficients and z-dependent relation are supported"]

VerificationTest[Module[{u,z,b,c0,a3,a4},
 b=SimplestEquation`PoleBalance[D[u[z] u'[z],z]+c0 u'[z]+a3 u[z]^3+a4 u[z]^4==0,u[z],z];
 {Length[b],b[[1]]["Order"],Sort[b[[1]]["ResonanceVariable"]/.b[[1]]["FuchsIndices"]]}],
 {1,1,{-1,6}},TestID->"PoleBalance accepts an equation and returns Fuchs indices"]

VerificationTest[Module[{u,w,z,x,p},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z],"Target"->Sin[z],"Variable"->z|>,
  <|"Equation"->w'[z]==w[z],"Target"->w[z]|>,<|"Relation"->x,"Coefficients"->{x}|>];
 Head[p]===Failure&&p[[1]]==="InvalidTargets"],
 True,TestID->"System-head target is rejected"]

VerificationTest[Module[{u,v,w,z,x,p},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]==v[z]==0,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==w[z],"Target"->w[z]|>,<|"Relation"->x,"Coefficients"->{x}|>];
 Head[p]===Failure&&p[[1]]==="InvalidEquation"],
 True,TestID->"Chained Equal is rejected as an equation"]

VerificationTest[Module[{f,u,w,z,x,p},
 f[z_][t_]:=t;
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-f[z][1]u[z],"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==w[z],"Target"->w[z]|>,<|"Relation"->x,"Coefficients"->{x}|>];
 Head[p]===Failure&&p[[1]]==="DefinedSymbols"],
 True,TestID->"SubValues-defined symbols are rejected"]

VerificationTest[Module[{x},
 Head[SimplestEquation`PolynomialAnsatz[{x},-1]]===Failure&&
  SimplestEquation`PolynomialAnsatz[{x},-1][[1]]==="InvalidAnsatz"],
 True,TestID->"Invalid PolynomialAnsatz is an explicit Failure"]

VerificationTest[Module[{},
 Head[SimplestEquation`CompileProblem[42]]===Failure&&
  SimplestEquation`CompileProblem[42][[1]]==="InvalidProblem"],
 True,TestID->"CompileProblem rejects non-association input"]

VerificationTest[Module[{a,b,c,r},
 a=<|"Formula"->f,"CoefficientRules"->{x->1},"Conditions"->True,"Status"->"ResidualVerified"|>;
 b=<|"Formula"->f,"CoefficientRules"->{x->1},"Conditions"->True,"Status"->"Verified"|>;
 c=<|"Formula"->f,"CoefficientRules"->{x->1},"Conditions"->False,"Status"->"Verified"|>;
 r=SimplestEquation`Private`deduplicateFamilies[{a,b,c}];
 {Length[r],Sort[Lookup[r,"Status"]],Count[r,_? (Lookup[#,"Conditions"]===True&)]}],
 {2,{"Verified","Verified"},1},TestID->"Family deduplication keeps the best status per formula and conditions"]
