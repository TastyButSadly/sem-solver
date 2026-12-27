VerificationTest[
 Module[{z,u,w,a,b,k,orig,aux,plan,read,rows},
  orig=<|"Variable"->z,"Target"->u[z],"Equation"->(u''[z]-b u[z]^3+a u[z]==0)|>;
  aux=<|"Target"->w[z],"Equation"->(w'[z]==k-w[z]^2)|>;
  plan={<|"Monomials"->{1,w[z]}|>};
  read[o_]:=SimplestEquation`Private`readingProfiles[o,aux,plan];
  rows=read[orig];
  {Sort[Lookup[rows,"Kind"]],And@@(TrueQ[Simplify[Equivalent[#["Guard"],a==0&&b!=0]]]& /@ Select[rows,#["Kind"]=="pole"&]),
   read[Append[orig,"OriginalPDE"->True]],read[Append[orig,"Assumptions"->(a>0)]],read[Append[orig,"Domain"->Reals]]}],
 {{"constant","constant","constant","coth","harmonic","linear","pole","tanh"},True,{},{},{}},
 TestID->"reading-profiles-preserve-strata-and-skip-unsupported-input"]
