VerificationTest[
 Module[{x,a,b,h,original,result},
  h=Exp[a x]+Cos[b x]+Sin[x];
  original=h^3/(1+h)+h^4;
  result=SimplestEquation`Private`compactDefinitions[original,{"F1"}];
  AssociationQ[result] &&
    Fold[ReplaceAll,result["Formula"],Reverse[result["Definitions"]]]===original &&
    FreeQ[First/@result["Definitions"],SimplestEquation`Private`semNamedF1]],
 True,TestID->"compact-definitions-invert-and-avoid-collisions"]

VerificationTest[
 Module[{x,u,v,p,result,row,aux,direct},
  p=u'[x]+u[x]^2+7 u[x];
  result=SimplestEquation`LogDerivativeReduction[D[p,x]+5 p+11,u[x],x,v[x]];
  row=SelectFirst[result,TrueQ[#["Condition"]]&];
  aux=row["Auxiliary"];
  direct=v''[x]+7 v'[x]+(11/5-row["LevelConstant"] Exp[-5x])v[x];
  Expand[Subtract@@(List@@aux)-direct]===0],
 True,TestID->"automatic-logarithmic-reduction-order-two"]

VerificationTest[
 Module[{x,u,v,p,row},
  p=u''[x]+3 u[x] u'[x]+u[x]^3;
  row=First[SimplestEquation`LogDerivativeReduction[D[p,x]+2,u[x],x,v[x]]];
  row["Condition"]===True && row["Rate"]===0 &&
    Expand[(Subtract@@(List@@row["Auxiliary"]))-
      (Derivative[3][v][x]+(2x-row["LevelConstant"])v[x])]===0],
 True,TestID->"zero-rate-keeps-nonzero-source"]
