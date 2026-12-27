VerificationTest[
 Module[{u,z,b,m,orig,model},
  orig=<|"Target"->u[z],"Variable"->z,"Residual"->u''[z]-b u[z]^3|>;
  model=SimplestEquation`Private`conservativePotential[orig];
  SimplestEquation`Private`energyCertificate[model,{m/z,{{b==2/m^2},{m!=0,z!=0}}},z]],
 <|"kind"->"pole","value"->"0"|>,TestID->"rational-energy"]

VerificationTest[
 Module[{u,z,orig},
  orig=<|"Target"->u[z],"Variable"->z,"Residual"->u''[z]+u[z]^3|>;
  SimplestEquation`Private`conservativePotential /@ (Join[orig,#]& /@ {
    <|"Residual"->u''[z]+u'[z]|>,<|"Residual"->u'''[z]|>,
    <|"Assumptions"->z>0|>,<|"Domain"->Reals|>,<|"InputDenominators"->{z}|>})],
 ConstantArray[None,5],TestID->"restricted-models"]
