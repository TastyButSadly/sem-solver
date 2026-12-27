(* Detect an integrating factor and a logarithmic derivative by coefficient
   comparison. Bell expressions arise from V^(j)/V for y = V'/V. *)
LogDerivativeReduction[equation_,target_,variable_,auxiliary_] := Module[
 {jets,indices,n,x,poly,lead,monic,derive,bell,remaining,rate,coefficients,
  current,coefficient,c,constant,conditions,branches},
 If[!MatchQ[target,_Symbol[_Symbol]] || !MatchQ[auxiliary,_Symbol[_Symbol]] ||
    First[target]=!=variable || First[auxiliary]=!=variable || Head[target]===Head[auxiliary],
   Return[Failure["InvalidTargets",<||>]]];
 indices=Cases[equation,Derivative[j_Integer][h_][v_] /;
    h===Head[target] && v===variable :> j,{0,Infinity}];
 n=Max[Prepend[indices,0]];
 If[n<2,Return[{}]];
 jets=Table[Unique["logJet"],{n+1}];
 x=First[jets];
 poly=Expand[residual[equation]/.
   Join[{target->x},Table[Derivative[j][Head[target]][variable]->jets[[j+1]],{j,n}]]];
 If[!FreeQ[poly,variable|Head[target]|Head[auxiliary]] || !PolynomialQ[poly,jets],Return[{}]];
 lead=Coefficient[poly,Last[jets]];
 If[lead===0 || !FreeQ[lead,Alternatives@@jets],Return[{}]];
 monic=Expand[poly/lead];
 derive[f_]:=Expand[Total[MapThread[D[f,#1] #2&,{Most[jets],Rest[jets]}]]];
 bell=NestList[derive[#]+x #&,1,n];
 remaining=Expand[monic-derive[Last[bell]]];
 rate=Coefficient[remaining,x,n]/.Thread[Rest[jets]->0];
 remaining=Expand[remaining-rate Last[bell]];
 coefficients=ConstantArray[0,n-1];
 Do[
    coefficient=Coefficient[remaining,jets[[j+1]]]/.Thread[Most[jets]->0];
    current=bell[[j+1]];
    coefficients[[j]]=coefficient;
    remaining=Expand[remaining-coefficient (derive[current]+rate current)],
    {j,n-1,1,-1}];
 constant=remaining/.Thread[jets->0];
 conditions=lead!=0 && And@@(Unequal[#,0]& /@
   DeleteDuplicates[Cases[poly,Power[base_,k_Integer?Negative]:>base,{0,Infinity}]]) &&
   And@@(#==0& /@ Values[CoefficientRules[Expand[remaining-constant],jets]]);
 branches=DeleteCases[Join[
    If[rate===0,{},{{conditions && rate!=0,rate,constant/rate-c Exp[-rate variable]}}],
    {{conditions && rate==0,0,constant variable-c}}],{False,_,_}];
 Map[Function[branch,
   <|"Condition"->First[branch],"Rate"->branch[[2]],
     "Relation"->D[auxiliary,variable]/auxiliary,
     "Nonzero"->auxiliary!=0,
     "Auxiliary"->(D[auxiliary,{variable,n}]+
       coefficients . Table[D[auxiliary,{variable,j}],{j,n-1}]+
       Last[branch] auxiliary==0),
     "LevelConstant"->c|>],branches]
];
