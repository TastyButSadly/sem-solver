(* Known holes for polynomial denominator factors and nonzero guards.
   Keep the factor from before cancellation, including removable holes. *)
plotExclusions[formula_,guard_,z_] := Module[{factors,polynomials,roots},
 factors=Join[
   Cases[formula,Power[t_,n_?Negative]:>t,{0,Infinity}],
   Cases[guardAtoms[guard],Unequal[l_,r_]:>Subtract[l,r]]];
 polynomials=Select[DeleteDuplicates[factors],Function[p,
   !FreeQ[p,z] && PolynomialQ[p,z] && Exponent[p,z]<=12 &&
   AllTrue[CoefficientList[p,z],NumberQ]]];
 roots=Flatten[Function[p,z/.Quiet[Solve[p==0,z,Reals]]]/@polynomials];
 Select[N[roots],NumberQ[#]&&TrueQ[Im[#]==0]&]
];

(* Find real zero crossings of non-polynomial denominator factors. Plot's
   symbolic exclusions may miss these after complex parameter specialization. *)
numericPlotExclusions[formula_,guard_,z_,left_,right_] := Module[
 {factors,grid,roots,find},
 factors=Join[
   Cases[formula,Power[t_,n_?Negative]:>t,{0,Infinity}],
   Cases[formula,(Tan|Sec)[t_]:>Cos[t],{0,Infinity}],
   Cases[formula,(Cot|Csc)[t_]:>Sin[t],{0,Infinity}],
   Cases[guardAtoms[guard],Unequal[l_,r_]:>Subtract[l,r]]];
 factors=Select[DeleteDuplicates[factors],!FreeQ[#,z]&&!PolynomialQ[#,z]&];
 grid=Subdivide[N[left],N[right],192];
 find[factor_] := Module[{at,component,ys},
   at[x_?NumericQ]:=at[x]=Quiet[N[factor/.z->x]];
   Flatten[Table[
     component[x_?NumericQ]:=part[at[x]];
     ys=component /@ grid;
     MapThread[Function[{a,b,fa,fb},
       Which[
         !NumberQ[fa]||!NumberQ[fb],Nothing,
         TrueQ[fa==0] && TrueQ[fb!=0] && TrueQ[Abs[at[a]]<=10^-7 Abs[at[b]]],a,
         TrueQ[fb==0] && TrueQ[fa!=0] && TrueQ[Abs[at[b]]<=10^-7 Abs[at[a]]],b,
         TrueQ[fa fb<0],
           With[{root=Quiet[Check[z/.FindRoot[component[z]==0,{z,a,b},Method->"Brent"],None]]},
             If[NumberQ[root]&&TrueQ[Abs[at[root]]<=10^-7 Max[Abs[at[a]],Abs[at[b]]]],root,Nothing]],
         True,Nothing]],
       {Most[grid],Rest[grid],Most[ys],Rest[ys]}],
     {part,{Re,Im}}]]];
 roots=Flatten[find /@ factors];
 DeleteDuplicates[Sort[roots],Abs[#1-#2]<10^-8&]
];

(* A plot is one specialization of a recorded family on a real slice.
   Conditions are checked against the original expressions at every point. *)
plotSample[formula_,guard_,z_,field_,encode_] := Module[
 {view,definitions,rules,free,candidates,valid,value,anchor,instance,
  span=4,variables,condition,domain,conditionAt,formulaAt,useful,anchors,exclusions,
  witness,center,expression,imaginary,curves,chart,svg},
 view=compactDisplay[formula,guard,z];
 definitions=First[Last[view]];
 rules=Cases[definitions,Equal[l_Symbol,r_] /; l=!=z && FreeQ[r,z|l] :> (l->r)];
 free=Complement[constantSymbols[{formula,guard,rules}],{z},First/@rules];
 (* Substitute the parameter witness once. Point evaluations then touch only z. *)
 conditionAt[r_]:=conditionAt[r]=Quiet[guard/.r];
 formulaAt[r_]:=formulaAt[r]=Quiet[formula/.r];
 valid[r_,x_]:=Module[{test=Quiet[conditionAt[r]/.z->x]},
   If[TrueQ[test],Return[True]];
   TrueQ[Quiet[test /. Unequal[l_,r0_] :> With[{v=N[l-r0,35]},
     NumberQ[v] && TrueQ[Abs[v]>10^-20]]]]
 ];
 value[r_,x_]:=Module[{v},
   If[!valid[r,x],Return[Null]];
   v=Quiet[Check[N[formulaAt[r]/.z->x],Indeterminate]];
   If[NumberQ[v]&&TrueQ[Abs[v]<10^12],{N[x],Re[v],Im[v]},Null]];
 useful[r_,x_]:=Module[{a=value[r,x],b=value[r,x+1/5]},
   a=!=Null && (FreeQ[formula,z] || (b=!=Null && Norm[Rest[a]-Rest[b]]>10^-9))];
 candidates=Table[With[{sub=Thread[free->(Take[RotateLeft[pattern0,n],Length[free]])]},
   Join[(rules/.sub),sub]],
   {pattern0,{Table[If[EvenQ[j],-1,1],{j,Length[free]+3}],
              ConstantArray[1,Length[free]+3],ConstantArray[2,Length[free]+3],Table[j/(j+1),{j,Length[free]+3}]}},{n,0,1}];
 candidates=DeleteDuplicates[Flatten[candidates,1]];
 anchors={0,1,-1,2,-2,1/2,-1/2};
 anchor=SelectFirst[Tuples[{candidates,anchors}],useful@@#&,None];
 If[anchor===None,
   (* First solve the parameter conditions without trigonometric restrictions
      in z. Point checks below still use the full original guard. *)
   condition=And@@Select[guardAtoms[guard],FreeQ[#,z]&];
   variables=DeleteDuplicates[constantSymbols[{formula,condition}]];
   variables=DeleteCases[variables,z];
   Do[
     instance=Quiet[TimeConstrained[FindInstance[condition,variables,domain,4],3,{}]];
     If[ListQ[instance],
       anchor=SelectFirst[Tuples[{instance,anchors}],useful@@#&,None]];
     If[anchor=!=None,Break[]],
     {domain,DeleteDuplicates[{Reals,field}]}]];
 If[anchor===None || value@@anchor===Null,Return[None]];
 {witness,center}=anchor;
 expression=formulaAt[witness];
 exclusions=Join[plotExclusions[expression,conditionAt[witness],z],
   numericPlotExclusions[expression,conditionAt[witness],z,center-span,center+span]];
 imaginary=AnyTrue[value[witness,#]& /@ (center+{-2,-1,-1/3,0,1/5,1,2}),
   MatchQ[#,{_,_,_?(Abs[#]>10^-8&)}]&];
 curves=If[imaginary,{Re[expression],Im[expression]},{Re[expression]}];
 chart=Quiet[Plot[Evaluate[curves],{z,center-span,center+span},
   RegionFunction->Function[{x,y},valid[witness,x]],
   Exclusions->Join[{"Discontinuities"},exclusions],PerformanceGoal->"Speed",
   PlotPoints->45,MaxRecursion->5,PlotRange->Automatic,
   PlotStyle->{RGBColor[.29,.25,.61],RGBColor[.68,.33,.12]},
   PlotLegends->If[imaginary,{"Re","Im"},None],
   Frame->True,Axes->False,FrameLabel->{encode[z],None},
   GridLines->Automatic,GridLinesStyle->Directive[GrayLevel[.9],Thin],
   ImageSize->900,AspectRatio->.5,Background->White]];
 If[FreeQ[chart,_Line],Return[None]];
 svg=Quiet[ExportString[chart,"SVG"]];
 If[!StringQ[svg],Return[None]];
 <|"svg"->svg,"parameters"->(encode[Equal@@#]& /@
   Select[witness,NumericQ[Last[#]]&&!FreeQ[{formula,guard},First[#]]&])|>
];
