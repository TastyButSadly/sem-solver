(* Run with the directory of raw benchmark JSON files and an output directory. *)
{input,output}=Take[$ScriptCommandLine,-2];
Get[FileNameJoin[{DirectoryName[DirectoryName[$InputFileName]],"SimplestEquation","Kernel","SimplestEquation.wl"}]];
If[!DirectoryQ[output],CreateDirectory[output]];
str[t_]:=ToString[t,InputForm];
files=FileNames["ode-*.json",input];
If[files==={},Exit[2]];
benchmark=FileNameJoin[{DirectoryName[input],"Cases.wl"}];
Get[benchmark];
problems=Association[(#["ID"]->#["Problem"])& /@ KudryashovSEMBenchmark`BenchmarkCases[]];
baseline=Environment["SEM_PROJECTION_BASELINE"];
If[!StringQ[baseline],baseline=""];
Do[
 rows=Import[file,"RawJSON"]["records"];
 priorPath=FileNameJoin[{baseline,"forms-"<>FileNameTake[file]}];
 prior=If[baseline=!="" && FileExistsQ[priorPath],Import[priorPath,"RawJSON"],{}];
 problem=problems[FileBaseName[file]];
 orig=<|"Variable"->problem["Variable"],"Residual"->problem["Original"],
   "Assumptions"->Lookup[problem,"OriginalAssumptions",True],"Domain"->Complexes|>;
 out=Table[row=rows[[i]];
   old=If[Length[prior]===Length[rows],prior[[i]],Null];
   If[AssociationQ[old]&&AssociationQ[old["projected"]],old,
   (* Only run on trusted local Wolfram benchmark exports. *)
   f=ToExpression[row["Formula"]];
   vars=DeleteDuplicates[Cases[f,s_Symbol/;SymbolName[s]==="z",Infinity]];
   If[Length[vars]>1 || row["Checks"]=!="{True, True}",Exit[3]];
   z=First[vars,Unique[]];
   fields=Map[ToExpression,KeyTake[row,{"Conditions","ParameterCondition","ParameterDomainCondition","DomainCondition","RealityCondition"}]];
   canonical=SimplestEquation`Private`canonicalBatchFamily[
     Join[fields,<|"Formula"->f,"IntegrationConstants"->ToExpression[Lookup[row,"IntegrationConstants","{}"]]|>],{}];
   f=canonical["Formula"];fields=KeyTake[canonical,Keys[fields]];
   parameters=SimplestEquation`Private`sourceGuard[fields];
   full=SimplestEquation`Private`fullGuard[fields];
   If[vars==={},z=First[Cases[full,s_Symbol/;SymbolName[s]==="z",Infinity],z]];
   chart=If[AssociationQ[old],KeyTake[old,{"kind","basis","terms"}],TimeConstrained[SimplestEquation`Private`generatorChart[f,z,str],5,Null]];
   view=SimplestEquation`Private`compactDisplay[f,full,orig["Variable"]];
   projected=TimeConstrained[SimplestEquation`Private`projectedSolutionResult[orig,view],3,Failure["Timeout",<||>]];
   If[AssociationQ[chart],Join[
    If[AssociationQ[old],old,Join[chart,<|
      "inverse"->str[Lookup[canonical,"InverseConstantRules",{}]],
      "parameters"->SimplestEquation`Private`guardKeys[parameters],
      "guard"->SimplestEquation`Private`guardKeys[full],
      "simplified"->SimplestEquation`Private`reducedGuardKeys[full,z],
      "parameterSimplified"->SimplestEquation`Private`reducedGuardKeys[parameters,z],
      "rawCount"->Total[Length[SimplestEquation`Private`guardAtoms[#]]&/@Values[fields]]|>]],
    <|"projected"->If[AssociationQ[projected],Append[Map[str,projected],"ConditionKeys"->SimplestEquation`Private`guardKeys[projected["Condition"]]],Null],
      "projectionFailure"->If[FailureQ[projected],First[projected],Null]|>],Null]
   ],{i,Length[rows]}];
 If[!AllTrue[out,AssociationQ],Print[file," failed ",Position[out,Null,{1}]];Exit[1]];
 Print[FileNameTake[file]," ",Counts[Lookup[out,"kind"]]];
 Export[FileNameJoin[{output,"forms-"<>FileNameTake[file]}],out,"RawJSON"],
 {file,files}];
