(* Audit the saved, trusted result for u'' + alpha u - beta u^3 == 0 over Complexes.
   Usage: wolframscript -file scripts/audit-first-integral.wls input.json audit.json
   The JSON contains Wolfram expressions emitted by our solver. *)
args=Rest[$ScriptCommandLine];
Get[FileNameJoin[{DirectoryName[DirectoryName[$InputFileName]],"SimplestEquation","Kernel","SimplestEquation.wl"}]];
data=Import[First[args],"RawJSON"];
parse[s_]:=Block[{$Context="AuditInput`",$ContextPath={"System`"}},ToExpression[s]];
z=parse["z"];a=parse["alpha"];b=parse["beta"];
er[e_]:=Module[{x=Together[TrigToExp[e]],reduce=SimplestEquation`Private`ellipticReduce}, Cancel[reduce[Numerator[x]]/reduce[Denominator[x]]]];
check[f_]:=Module[{u,g,p,energy,eqs,rules,k,constant,raw,critical,tag,radical,radicand,formal,back,angles,angle,jet,candidate},
 p=f["presentation"];
 u=parse[p["formula"]];
 eqs=parse /@ Lookup[First[p["parts"]],"key",{}];
 rules=Cases[eqs,Equal[l_Symbol,r_]/;FreeQ[r,l]:>(l->r)];
 u=u/.rules;
 g=And@@(parse /@ Lookup[Last[p["parts"]],"key",{}]);
 energy=Factor[er[(D[u,z]^2+a u^2-b u^4/2)/.rules]];
 If[!FreeQ[energy,z],
   radical=DeleteDuplicates[Cases[u,Power[x_Symbol,1/2]:>x,Infinity]];
   radical=Union[radical,Cases[u,Power[Times[-1,x_Symbol],1/2]:>-x,Infinity]];
   If[Length[radical]==1,
     radicand=First[radical]; formal=Unique["radical"];
     back=If[Head[radicand]===Symbol,radicand->formal^2,Last[radicand]->-formal^2];
     raw=((D[u,z]^2+a u^2-b u^4/2)/.rules) /. Sqrt[radicand]->formal;
     raw=Factor[er[raw/.back]];
     If[FreeQ[raw,z],energy=raw/.formal->Sqrt[radicand]]]];
 If[!FreeQ[energy,z],
   angles=DeleteDuplicates[Cases[u,(Sinh|Cosh)[x_]:>x,Infinity]];
   If[Length[angles]==1 && FreeQ[D[First[angles],z],z],
     angle=First[angles]; formal=Unique["exp"];
     raw=u/.{Sinh[angle]->(formal-1/formal)/2,Cosh[angle]->(formal+1/formal)/2};
     If[FreeQ[raw,z],
       jet=D[angle,z];
       If[Length[radical]==1,
         With[{base=radicand,root=Unique["root"]},
           back=If[Head[base]===Symbol,base->root^2,Last[base]->-root^2];
           raw=Cancel[Refine[raw/.back,root>0]];
           jet=Refine[jet/.back,root>0];
           raw=(D[raw,formal] formal jet)^2+
             ((a/.rules)/.back) raw^2-((b/.rules)/.back) raw^4/2;
           candidate=Cancel[raw/.formal->1];
           If[FreeQ[candidate,Indeterminate|_DirectedInfinity] &&
              Expand[Numerator[Together[raw-candidate]]]===0,raw=candidate];
           raw=raw /. root->Sqrt[base]],
         raw=Factor[Cancel[((D[raw,formal] formal jet)^2+a raw^2-b raw^4/2)/.rules]]];
       If[FreeQ[raw,formal],energy=raw]]]];
 If[!FreeQ[energy,z],
   energy=Quiet[FullSimplify[energy,g && And@@(eqs/.rules),TimeConstraint->10]]];
 constant=FreeQ[u,z];
 critical=Factor[2 (b/.rules) energy-(a/.rules)^2];
 tag=Which[constant,"equilibrium",TrueQ[(b/.rules)===0],"linear",
   !FreeQ[energy,z],"undetermined",TrueQ[energy===0],"zero-energy",
   TrueQ[critical===0],"double-root",True,"energy-parameter"];
 If[tag==="double-root",energy=Factor[(a/.rules)^2/(2 (b/.rules))]];
 k=If[FreeQ[energy,z],StringReplace[ToString[energy,InputForm],"AuditInput`"->""],Null];
 <|"energy"->k,"class"->tag,"constant"->constant,"elliptic"->!FreeQ[u,_WeierstrassP|_WeierstrassPPrime]|>
 ];
rows=Table[
 cases=Flatten[Table[{r,i}=source;
  f=SelectFirst[data["runs"][[r,"families"]],#["index"]==i&];
  Join[<|"source"->{r,i},"guard"->KeyTake[f,{"conditions","domain_condition","reality_condition"}],"formula"->f["formula"],"verification"->f["status"]|>,
   Quiet[TimeConstrained[check[f],25,<|"energy"->Null|>]]],
  {c,row["alternatives"]},{source,c["sources"]}],1];
 Print[row["index"]," ",Count[Lookup[cases,"energy"],_String],"/",Length[cases]];
 <|"index"->row["index"],"cases"->cases|>,
 {row,data["families"]}];
Export[Last[args],rows,"RawJSON"];
allCases=Flatten[Lookup[rows,"cases"],1];
If[AnyTrue[allCases, !StringQ[#["energy"]] ||
    !MemberQ[{"Verified","ResidualVerified"},#["verification"]]&],Exit[1]];
