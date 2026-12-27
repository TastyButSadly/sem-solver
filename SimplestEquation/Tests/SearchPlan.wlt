VerificationTest[Module[{u,z,a,b,fs},
 fs=SimplestEquation`PoleStrata[u''[z]+a u[z]^3+b u[z]^2,u[z],z];
 Resolve[ForAll[{a,b},Equivalent[Or@@Lookup[Select[fs,#["Order"]==2&],"Guard"],
    a==0 && b!=0]],Complexes]],True,TestID->"Lower dominant face retains parameter guard"]

VerificationTest[Module[{u,z,q,a,k,orig,aux,plan},
 orig=<|"Residual"->u''[z]+a u[z]^3,"Target"->u[z],"Variable"->z|>;
 aux=<|"Target"->q[z],"Equation"->(q'[z]^2==4q[z]^3+k)|>;
 plan=SimplestEquation`AnsatzPlan[orig,aux];
 {MemberQ[Lookup[plan,"Monomials"],{1,q'[z]/q[z]}],
  FreeQ[Lookup[plan,"Monomials"],{1,q[z]}],
  AllTrue[plan,AssociationQ[SimplestEquation`PlannedProblem[orig,aux,#]]&]}],
 {True,True,True},TestID->"Rational pole allowed but no affine cubic for order one"]

VerificationTest[Module[{u,z,q,a,b,k,orig,aux,plan},
 orig=<|"Residual"->u''''[z]+a u[z] u'''[z]+b u[z]^3,"Target"->u[z],"Variable"->z|>;
 aux=<|"Target"->q[z],"Equation"->(q'[z]==k-q[z]^2)|>;
 plan=Lookup[SimplestEquation`AnsatzPlan[orig,aux],"Monomials"];
 And@@(MemberQ[plan,#]& /@ {{1,q[z]},{1,q[z],q[z]^2,q[z]^3}})],
 True,TestID->"Search both admissible pole orders"]

VerificationTest[Module[{u,z,q,a,k,batch},
 batch=SimplestEquation`ScanSolutions[<|"Residual"->u'[z]-a u[z],"Target"->u[z],"Variable"->z|>,
   {<|"Target"->q[z],"Equation"->(q'[z]==k q[z])|>},"TimeLimit"->10];
 Length[batch["Runs"]]==1 && AnyTrue[batch["Union"],!FreeQ[#["Formula"],z]&]],
 True,TestID->"Pole-free flow returns a nonconstant family"]

VerificationTest[Module[{a,b,x,y,z,f,rows,merged},
 f=<|"Formula"->z,"Status"->"Verified"|>;
 rows={<|"Result"-><|"Families"->{Join[f,<|"ParameterCondition"->a,"DomainCondition"->x|>],
    Join[f,<|"ParameterCondition"->b,"DomainCondition"->y|>]}|>|>};
 merged=SimplestEquation`Private`batchUnion[rows];
 Length[merged]==1 && TautologyQ[Equivalent[First[merged]["Condition"],(a&&x)||(b&&y)]]],
 True,TestID->"Union cannot exchange domain guards between branches"]

VerificationTest[Module[{u,z,q,a,k,orig,aux,bases},
 orig=<|"Residual"->u''[z]+a u[z]^2,"Target"->u[z],"Variable"->z|>;
 aux=<|"Target"->q[z],"Equation"->(q'[z]^2==q[z]^3+k q[z])|>;
 bases=Lookup[SimplestEquation`AnsatzPlan[orig,aux],"Monomials"];
 MemberQ[bases,{1/q[z],1,q[z]}] && !MemberQ[bases,q[z]^(-2),{2}]],
 True,TestID->"A simple flow root gives a double zero of the squared-flow profile"]

VerificationTest[Module[{u,z,q,a,orig,aux,bases},
 orig=<|"Residual"->u''[z]+a u[z]^2,"Target"->u[z],"Variable"->z|>;
 aux=<|"Target"->q[z],"Equation"->(q'[z]==q[z]^3+q[z])|>;
 bases=Lookup[SimplestEquation`AnsatzPlan[orig,aux],"Monomials"];
 MemberQ[bases,{1,q[z],q[z]^2,q[z]^3,q[z]^4}]],
 True,TestID->"Fractional auxiliary weight produces an integer target order"]

VerificationTest[Module[{k,j,z,f,g,r,c},
 f=<|"Formula"->Sin[z+2 k+3],"IntegrationConstants"->{k},"DomainCondition"->k!=0,
     "ParameterCondition"->k>0,"RealityCondition"->k<5,"Status"->"Verified"|>;
 g=<|"Formula"->Sin[z+j],"IntegrationConstants"->{j},"Status"->"Verified"|>;
 r=SimplestEquation`BatchFamilies[<|"Families"->{f,g}|>];
 c=First[First[r]["IntegrationConstants"]];
 {SameQ@@Lookup[r,"Formula"],Simplify[Equivalent[First[r]["Conditions"] && First[r]["DomainCondition"] &&
    First[r]["RealityCondition"],3<c<13],Element[c,Reals]]}],
 {True,True},TestID->"Affine integration parameter change transports all guards"]

VerificationTest[Module[{k,j,z,fs},
 fs=SimplestEquation`BatchFamilies[<|"Families"->{
    <|"Formula"->z+k^2,"IntegrationConstants"->{k}|>,<|"Formula"->z+j,"IntegrationConstants"->{j}|>}|>];
 UnsameQ@@Lookup[fs,"Formula"]],True,TestID->"No silent nonlinear identification"]

VerificationTest[Module[{u,z,rows,merged},
 rows={<|"Result"-><|"Families"->{
    <|"Formula"->0,"Status"->"Verified","DomainCondition"->z!=0|>,
    <|"Formula"->1,"Status"->"Verified","DomainCondition"->z!=1|>}|>|>};
 merged=SimplestEquation`Private`batchUnion[rows,<|"Variable"->z,"Target"->u[z]|>];
 Length[merged]===1 && With[{c=First[merged]["Formula"]},
   TautologyQ[Equivalent[First[merged]["Condition"],(c==0&&z!=0)||(c==1&&z!=1)]]]],
 True,TestID->"Compact Wolfram union keeps domains tied to each constant"]
