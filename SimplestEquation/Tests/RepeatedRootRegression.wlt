(* The repeated characteristic root produces w=z and u=1/z.
   This test checks the original equations independently of reconstruction. *)
VerificationTest[
 Module[{u,w,z,p},
  p=SimplestEquation`CreateProblem[
   <|"Residual"->u''[z]+3 u[z] u'[z]+u'[z]+u[z]^3+u[z]^2,
     "Target"->u[z],"Variable"->z|>,
   <|"Equation"->(w'''[z]+w''[z]==0),"Target"->w[z]|>,
   <|"Relation"->w'[z]/w[z],"Coefficients"->{}|>];
  Lookup[SimplestEquation`VerifySolution[p,z],"Checks"]],
 {True,True},TestID->"Repeated linear root: w=z yields u=1/z in both original equations"]

VerificationTest[
 Module[{u,w,z,a,b,c,g,s,a0,a1,p,result,qualifies},
  p=SimplestEquation`CreateProblem[
   <|"Residual"->u''[z]+3 u[z] u'[z]-s u'[z]+u[z]^3+u[z]^2+g u[z],
     "Target"->u[z],"Variable"->z|>,
   <|"Equation"->(w'''[z]+a w''[z]+b w'[z]+c w[z]==0),"Target"->w[z]|>,
   <|"Relation"->a0+a1 w'[z]/w[z],"Coefficients"->{a0,a1}|>];
  result=SimplestEquation`SolveProblem[p,"TimeLimit"->90];
  If[!AssociationQ[result],Return[False,Module]];
  qualifies[family_]:=Module[{rules,aux,constants,eq,solved},
   rules=Lookup[family,"CoefficientRules",{}];
   If[!TrueQ[Simplify[(And@@(Equal@@@rules))/.{a->1,b->0,c->0,g->0,s->-1,a0->0,a1->1}]],
     Return[False,Module]];
   aux=Simplify[family["AuxiliaryFormula"]/.{a->1,b->0,c->0,g->0,s->-1,a0->0,a1->1}];
   constants=DeleteDuplicates[Cases[aux,x_Symbol /;
     StringMatchQ[SymbolName[x],"integration"~~DigitCharacter..],Infinity]];
   If[constants==={},Return[False,Module]];
   eq=Thread[({aux,D[aux,z],D[aux,{z,2}]}/.z->0)=={0,1,0}];
   solved=Quiet[Solve[eq,constants]];
   ListQ[solved]&&solved=!={}
  ];
  AnyTrue[result["Families"],qualifies]
 ],
 True,TestID->"Burgers-Huxley parameter specialization reconstructs w=z"]
