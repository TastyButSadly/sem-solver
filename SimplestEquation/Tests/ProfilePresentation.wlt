VerificationTest[Module[{x,y,z,eq,parts},
 eq={x y,Expand[(x+y+z)^6-(x+y)^6]};
 parts=SimplestEquation`Private`profileCases[eq];
 {Length[parts]>1,Resolve[ForAll[{x,y,z},Equivalent[And@@(#==0&/@eq),
 Or@@(Function[b,And@@(#==0&/@b)]/@parts)]],Complexes]}],{True,True},TestID->"factor-branches-preserve-intersection"]

VerificationTest[Module[{x,y,z,p},
 p=SimplestEquation`Private`profileCompactChart[<|"Type"->"Test","Flow"->z,"Relation"->y z,
 "Equations"->{x y},"Nonzero"->1,"Guard"->True|>,{y},4];
 {p["Condition"]/.x->0,p["Condition"]/.{x->1,y->2}}],{True,False},TestID->"nonunit-pivot"]

VerificationTest[Module[{src=<|"Variants"->{{0,1},{2}},"Destinations"->{"A","B","A"}|>,r},
 r=SimplestEquation`ProfileSourceGroups[<|"s"->src|>];
 {Length[r["s"]],FailureQ[SimplestEquation`ProfileSourceGroups[<|"s"->Append[src,"Variants"->{{0,1},{1}}]|>]]}],{2,True},TestID->"combined-source-variants"]
