
SetDirectory[DirectoryName[DirectoryName[$InputFileName]]];
Get["SimplestEquation/Kernel/SimplestEquation.wl"];
Get["benchmarks/kudryashov-2026/Cases.wl"];
eqs=KudryashovSEMBenchmark`EquationGroups[];
Do[
 f=eqs[[i]]["Residual"]/.s_Symbol/;Context[s]==="KudryashovSEMBenchmark`Private`":>Symbol["Global`"<>SymbolName[s]];
 orig=<|"Residual"->f,"Target"->y[z],"Variable"->z|>;
 aux=<|"Target"->q[z],"Equation"->If[i==6,q'[z]==k q[z],q'[z]^2==4q[z]^3+d q[z]+p]|>;
 ans=SimplestEquation`AnsatzPlan[orig,aux];
 Print[i," ",Lookup[ans,"Monomials"]];
 aa=SelectFirst[ans,#["Monomials"]==={1,q[z]}&];
 {u,v}=aa["Coefficients"];
 problem=SimplestEquation`PlannedProblem[Append[orig,"Assumptions"->(v!=0)],aux,aa];
 If[FailureQ[problem],Print[problem]]; r=SimplestEquation`SolveProblem[problem,"TimeLimit"->30,"PoleAnalysis"->False];
 If[!AssociationQ[r],Print[r];Exit[1]];
 actual=First[r["Analyses"]]["Condition"];
 expected=v!=0 && Switch[i,
 6,k!=0 && a==-4 b k && c0==k-2 b u k+k^3+k^2 sigma,
 7,delta==0 && beta v==-6 && 12 u==v(1+mu) && a==-alpha && sigma==0 && c0==0,
 14,delta==0 && alpha==0 && b v==-6 && 12 u==v && a==2 b sigma && c0==-sigma];
 vars=Union[problem["Parameters"],{u,v}];
 same=With[{vs=vars,bad=Xor[expected,actual]},Resolve[Exists[vs,bad],Complexes]===False];
 fam=Select[r["Families"],!FreeQ[#["Formula"],z] && #["Checks"]==={True,True}&];
 Print[actual];Print["Equivalent: ",same,"; verified profiles: ",Length[fam],"; unresolved: ",Length[r["Unresolved"]]];
 Print[KeyTake[#,{"Formula","ParameterCondition","Conditions"}]& /@fam];
 If[!same || fam==={} || r["Unresolved"]=!={},Exit[1]],
 {i,{6,7,14}}]



