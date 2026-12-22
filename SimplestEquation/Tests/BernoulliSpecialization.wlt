VerificationTest[
 Module[{u,w,z,a,b,p,candidates,zeroA,zeroB,formula,constant},
  p=SimplestEquation`CreateProblem[
    <|"Residual"->u'[z]-u[z]^3,"Target"->u[z],"Variable"->z|>,
    <|"Equation"->(w'[z]==a w[z]+b w[z]^3),"Target"->w[z]|>,
    <|"Relation"->w[z],"Coefficients"->{}|>];
  candidates=SimplestEquation`Private`bernoulliCandidates[p];
  zeroA=Select[candidates,TrueQ[Simplify[#["Conditions"]/.{a->0,b->1}]]&];
  zeroB=Select[candidates,TrueQ[Simplify[#["Conditions"]/.{a->2,b->0}]]&];
  If[Length[zeroA]=!=2||Length[zeroB]=!=1,Return[False,Module]];
  formula=First[zeroA]["Formula"]/.{a->0,b->1};
  constant=First[First[zeroA]["Constants"]];
  AllTrue[zeroA, Function[cand, With[{f = cand["Formula"]/.{a->0,b->1}, c = First[cand["Constants"]]},
    TrueQ[Simplify[(D[f,z]-f^3)/.c->0,z<0]==0]]]] &&
   TrueQ[Simplify[(D[First[zeroB]["Formula"],z]-2 First[zeroB]["Formula"])/.{a->2,b->0}]==0]
 ],
 True,TestID->"Bernoulli symbolic coefficients retain zero-a and zero-b specializations"]
