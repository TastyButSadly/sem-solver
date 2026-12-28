Get[FileNameJoin[{DirectoryName[$InputFileName],"..","Kernel","SimplestEquation.wl"}]];
Do[
 {eq,seed,ass,vars,dom}=test;
 calc[str_]:=SimplestEquation`Private`coefficientReduction[eq,seed,ass,vars,dom,str,10]["Condition"];
 old=calc["Direct"]; new=calc["GroebnerBasis"];
 If[!FreeQ[{old,new},$TimedOut|$Aborted|_Failure]||Reduce[Xor[old,new],vars,dom]=!=False,
 Print["Mismatch ",test,old,new];Exit[1]],
 {test,{{a b==0,True,b!=0,{a,b},Complexes},{a^2==1,Exists[{x},a x==1&&x>0],True,{a},Reals},
 {a^2==1,True,a!=1&&a!=-1,{a},Complexes},{a^2+1==0,True,True,{a},Reals},
 {a^2+1==0,True,True,{a},Complexes},{a==Sqrt[2],True,True,{a},Reals},
 {a b==0,True,True,{a,b},Complexes},{a==0,Exists[{x},a x==1],True,{a},Complexes}}}];
Print["Eight strategy comparisons passed."];

(* Exercise the public solver with both coefficients and invariants unknown. *)
Do[
  {power,residual,expected} = item;
  pr = Apply[CreateProblem,{
    <|"Residual" -> residual, "Target" -> u[z], "Variable" -> z,
      "Assumptions" -> b != 0|>,
    <|"Equation" -> q'[z]^2 == 4 q[z]^3 - g q[z] - h, "Target" -> q[z]|>,
    <|"Relation" -> a + b/(q[z]^power-c), "Coefficients" -> {a,b,c,g,h}|>}];
  result = SolveProblem[pr, "CoefficientStrategy" -> "GroebnerBasis"];
  If[!AssociationQ[result] || result["Unresolved"] =!= {}, Print[pr,result]; Exit[2]];
  analysis = First[result["Analyses"]];
  If[!KeyExistsQ[analysis["Timings"], "GroebnerBasis"] ||
     Reduce[Xor[analysis["Condition"], expected], {a,b,c,g,h}, Complexes] =!= False ||
     !MemberQ[Lookup[result["Families"], "Status"], "ResidualVerified"],
     Print["Unexpected branches: ", analysis["Condition"]]; Exit[3]],
  {item, {
    {2, u'[z]^4-u[z]^2 (u[z]^2-1)^3,
      a^2==1 && 32 b==a && 64 c==1 && 16 g==-1 && h==0},
    {3, 7 u'[z]^6+27 u[z]^5 (u[z]-4)^3 (u[z]+3)^4,
      a==0 && 7 b==3 && 7 c==1 && g==0 && h==1}
  }}];
Print["Both elliptic coefficient systems passed."];
