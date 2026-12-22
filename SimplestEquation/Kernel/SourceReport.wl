(* Keep each original problem as a separate source even when the target ODE repeats. *)
ToLaTeXContent[ps:{__Association},opts:OptionsPattern[]] := Module[
 {ru=ToLowerCase[OptionValue["Language"]]==="ru",meta=OptionValue["Metadata"],
  aliases=OptionValue["Aliases"],chapters,chapter,section,cache=<||>,key,raw,fmt},
 chapters=GatherBy[ps,Lookup[#,{"Chapter","Original","OriginalTarget","Variable"}]&];
 fmt[expr_,p_]:=FormatEquationLaTeX[expr,p["OriginalTarget"],p["Variable"],"Aliases"->aliases];
 section[p_,number_]:=Module[{z=p["Variable"],w=p["AuxiliaryTarget"],target=Head[p["OriginalTarget"]],flow,ans,heading,un,desc,text},
   desc=unionInput[p];
   If[desc===$Failed,Return[Failure["UnsupportedSource",<|"Section"->number|>]]];
   heading=If[ru,"Простейшее уравнение","Auxiliary equation"]<>
    If[KeyExistsQ[p,"SourceNumber"]," ("<>ToString[p["SourceNumber"]]<>")",""];
   flow=Switch[{desc["FlowOrder"],desc["AuxDegree"]},
     {1,2},"q'=p_0-q^2",
     {2,4},"(q')^2=q^4+p_2q^2+p_1q+p_0",
     {2,3},If[desc["Kind"]==="Log","(q')^2=4q^3+p_2q^2+p_1q+p_0","(q')^2=4q^3-p_1q-p_0"],
     _, "q'=p_1q-q^{"<>ToString[desc["AuxDegree"]]<>"}"];
   ans=Switch[desc["Kind"],"Log","A_0+Lq'/q","Mixed","A_0+A_1q+Lq'",
     _,StringRiffle[Table["A_{"<>ToString[j]<>"}"<>Switch[j,0,"",1,"q",_,"q^{"<>ToString[j]<>"}"],{j,0,desc["AnsatzDegree"]}],"+"]];
   key=KeyDrop[p,{"Chapter","SourceNumber","HeadingTeX"}];
   If[!KeyExistsQ[cache,key],
    un=ProfileUnion[{p}];If[FailureQ[un],Return[un]];un=Append[un,"SourceDegree"->desc["AuxDegree"]];
    text=ToLaTeXContent[un,"SourceOnly"->True,"IncludeConstants"->False,
     "IncludeNotation"->False,"Metadata"-><||>,opts];
    AssociateTo[cache,key->text]];
   If[StringEndsQ[number,".1"],"","\\clearpage"]<>"\\subsection*{"<>number<>". "<>heading<>"}\n"<>
   semDisplay[flow<>",\\qquad "<>semSymbolTeX[target,aliases]<>"="<>ans]<>
   If[desc["ODEAssumptions"]===True,"",semDisplay[FormatConditionLaTeX[desc["ODEAssumptions"],"Aliases"->aliases]]]<>
   If[desc["Kind"]==="Log",semDisplay[semSymbolTeX[Head[w],aliases]<>"\\ne0"],""]<>If[desc["AuxDegree"]===4,"{\\small "<>cache[key]<>"\\par}",cache[key]]];
 chapter[group_,idx_]:=Module[{p=First[group],title,body,un,params,parts,z,target},
   un=ProfileUnion[{p}];If[FailureQ[un],Return[un]];
   title=ToString[Lookup[p,"Chapter",idx]];
   target=semSymbolTeX[Head[p["OriginalTarget"]],aliases];
   params=semSymbolTeX[#,aliases]& /@ un["ODEParameters"];
   body="\\section*{"<>If[ru,"Уравнение ","Equation "]<>title<>"}\n"<>
     Lookup[p,"HeadingTeX",""]<>semDisplay[fmt[p["Original"],p]];
   If[params=!={},body=body<>If[ru,"Параметры ОДУ — ","ODE parameters are "]<>"$"<>StringRiffle[params,", "]<>"$.\\par\n"];
   parts=MapIndexed[section[#1,title<>"."<>ToString[First[#2]]]&,group];
   If[AnyTrue[parts,FailureQ],Return[SelectFirst[parts,FailureQ]]];
   body<>StringJoin[parts]<>If[TrueQ[OptionValue["IncludeConstants"]],
     "\\par\\medskip\\textbf{"<>semTextLabels[OptionValue["Language"]]["ConstHead"]<>"}"<>
     semFormatConstants[un["Equilibrium"],un["Value"],target,aliases,semTextLabels[OptionValue["Language"]]],""]];
 raw=MapIndexed[chapter[#1,First[#2]]&,chapters];
 If[AnyTrue[raw,FailureQ],Return[SelectFirst[raw,FailureQ]]];
 semTextLabels[OptionValue["Language"]]["Notation"]<>"\\par\n"<>Lookup[meta,"IntroductionTeX",""]<>
 If[ru,"\\par Простейшие уравнения записаны в каноническом виде. Индекс $j$ в $p_j$ обозначает степень $q$. У каждого уравнения свои коэффициенты.\\par",""]<>
 If[AnyTrue[raw,StringContainsQ[#,"\\mathcal R"]&],
  semDisplay["\\mathcal R(w,h)=\\begin{cases}\\sqrt h\\,\\tanh(\\sqrt h\\,w), & h\\ne0,\\\\ 1/w,&h=0.\\end{cases}"]<>
  If[ru,"При $h<0$ получаем $-\\sqrt{-h}\\tan(\\sqrt{-h}\\,w)$. Параметр $h$ равен второму аргументу функции.\\par","For $h<0$ this gives $-\\sqrt{-h}\\tan(\\sqrt{-h}\\,w)$.\\par"],""]<>
 StringRiffle[raw,"\\clearpage\n"]];
