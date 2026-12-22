VerificationTest[Module[{a,b,x,z},
 a=<|"Formula"->z,"DomainCondition"->z!=0,"Status"->"Verified"|>;
 b=Join[a,<|"DomainCondition"->z!=1|>];
 Length[SimplestEquation`Private`deduplicateFamilies[{a,b,a,Join[a,<|"RealityCondition"->x>0|>]}]]],
 3,TestID->"Distinct domains and reality constraints survive deduplication"]

VerificationTest[Module[{a,b,x},
 First[SimplestEquation`Private`coefficientBranches[x==Piecewise[{{2,a==1}},b],{x,a,b}]]["Rules"][[All,1]]==={x}],
 True,TestID->"Nested equalities cannot specialize a free parameter"]

VerificationTest[Module[{u,w,z,p,c,f,r,k,t},
 p=SimplestEquation`CreateProblem[<|"Residual"->u'[z]-1+u[z]^2,"Target"->u[z],"Variable"->z|>,
  <|"Equation"->w'[z]==1-w[z]^2,"Target"->w[z]|>,<|"Relation"->w[z]|>];
 c=SimplestEquation`Private`reconstructAuxiliary[p];
 {f,r}=Select[c,#["Method"]==="QuadraticLinearization"&];
 k=First[f["Constants"]];
 {r["Constants"],Simplify[r["Formula"]==Coth[z]],
 Together[(f["Formula"]/.k->1/t)-First[Select[SimplestEquation`Private`quadraticCandidates[p],
 #["InitialChart"]==="Reciprocal"&] /. a_Association:>(a["Formula"]/.First[a["Constants"]]->t)]]===0}],
 {{},True,True},TestID->"Riccati finite chart covers reciprocal overlap and leaves one pole"]
VerificationTest[Module[{u,q,z,p,a,b,k0,k1,k2,f,s},
 p=SimplestEquation`CreateProblem[
   <|"Residual"->u''[z]-2u[z]^3,"Target"->u[z],"Variable"->z,"Assumptions"->k2!=0|>,
   <|"Equation"->q'[z]==k0+k1 q[z]+k2 q[z]^2,"Target"->q[z]|>,
   <|"Relation"->a+b q[z],"Coefficients"->{a,b}|>];
 f=SimplestEquation`Private`affineCubicForceFamilies[p,{<|"Source"->"ClassicalSEM"|>},
   <|"Unresolved"->{}, "Reconstruction"-><|"Coverage"->"CompleteForRegisteredAuxiliary"|>|>];
 {Length[f],AllTrue[f,Length[#["IntegrationConstants"]]===1&],
  Sort[(Cancel[(z-s) (#["Formula"]/.First[#["IntegrationConstants"]]->s)]&)/@f]==={-1,1}}],
 {2,True,True},TestID->"Projected double-root Riccati flow has one phase and both residues"]

VerificationTest[Module[{a,b,z,p,f},
 p=<|"Domain"->Complexes,"Parameters"->{b},"Coefficients"->{a}|>;
 f=<|"CoefficientRules"->{a->1/2},"Conditions"->(2a==1&&b!=0),"DomainCondition"->(z!=0)|>;
 Reduce[Xor[SimplestEquation`Private`presentationGuard[p,f],a==1/2&&b!=0&&z!=0],{a,b,z},Complexes]],
 False,TestID->"Presentation retains coefficient graph and exclusions"]
