(* ::Package:: *)

(* ::Input:: *)
(*(* =========================================================*)
(*Title: Structural stability of a (polynomial-reducible) nonlinear system using Algebraic Capacity *)
(*Author:Amit Kumar*)
(*Date:August 2026*)
(*Publication:arXiv:2604.12930v2*)
(*=========================================================*)*)


(* ::Input:: *)
(*GroebnerBasis[{x^3-2 x +5,y-x},{x,y},MonomialOrder->DegreeReverseLexicographic]*)


(* ::Input:: *)
(*AnalyzeVectorField[equations_,vars_]:=Module[{gb,leaders,rawRoots,distinctPoints,maxDegree,allMonomials,basis,multiplicity,stabilityCheck},(*1. Compute Groebner Basis*)gb=GroebnerBasis[equations,vars,MonomialOrder->DegreeReverseLexicographic];*)
(*(*2. Solve and COUNT DISTINCT GEOMETRIC ROOTS*)rawRoots=Solve[Thread[equations==0],vars];*)
(*(*FIX IS HERE:We extract the point coordinates and remove duplicates*)distinctPoints=DeleteDuplicates[vars/. rawRoots];*)
(*If[Length[rawRoots]==Infinity,Return[<|"System"->equations,"Status"->"Degenerate (Infinite Solutions)"|>]];*)
(*(*3. Extract Leading Monomials*)leaders=Flatten[First[MonomialList[#,vars,DegreeReverseLexicographic]]&/@gb];*)
(*(*4. Generate Basis*)maxDegree=Total[Flatten[Exponent[#,vars]&/@equations]];*)
(*allMonomials=Flatten[Table[MonomialList[Total[vars]^k],{k,0,maxDegree}]];*)
(*allMonomials=DeleteDuplicates[allMonomials];*)
(*basis={};*)
(*Do[If[AllTrue[leaders,Last[PolynomialReduce[m,{#},vars,MonomialOrder->DegreeReverseLexicographic]]=!=0&],AppendTo[basis,m]],{m,allMonomials}];*)
(*multiplicity=Length[basis];*)
(*(*5. STABILITY CHECK:Capacity vs Distinct Spots*)(*If Capacity (3)>Distinct Spots (1),it is UNSTABLE*)stabilityCheck=(multiplicity==Length[distinctPoints]);*)
(*<|"System"->equations,"Distinct Geometric Roots"->Length[distinctPoints],"Algebraic Capacity (Multiplicity)"->multiplicity,"Is Stable Unfolding?"->stabilityCheck,"Global Basis"->basis,"Verdict"->If[stabilityCheck,"STABLE. (Geometric roots match algebraic capacity)","UNSTABLE. (Degenerate roots detected. 'Ghost' capacity exists)"]|>]*)
(**)
(*(*NEW:Sweep function that returns table for ListPlot*)*)
(*SweepStability[equations_,vars_,param_,paramValues_]:=Module[{results},results=Table[Module[{analysis},analysis=AnalyzeVectorField[equations/. param->val,vars];*)
(*{val,analysis["Distinct Geometric Roots"],analysis["Algebraic Capacity (Multiplicity)"]}],{val,paramValues}];*)
(*results]*)
(**)
(*(*Quick plotting helper*)*)
(*PlotSweep[sweepTable_]:=ListPlot[{sweepTable[[All,{1,2}]],sweepTable[[All,{1,3}]]},PlotLegends->{"Geometric Roots","Algebraic Capacity"},PlotStyle->{{Blue,Thick},{Red,Dashed,Thick}},Joined->True,Mesh->All,PlotMarkers->Automatic,FrameLabel->{"Parameter Value","Count"},PlotLabel->"Stability Analysis",Frame->True,GridLines->Automatic,ImageSize->Large]*)


(* ::Input:: *)
(*Print[AnalyzeVectorField[{5-2 x+x^3},{x}]]*)


(* ::Input:: *)
(*eqs={x^3-v*x+5};*)


(* ::Input:: *)
(*(*Test 3:Through SweepStability*)Print["Test 3 - Sweep result:"];*)
(*table=SweepStability[eqs,{x},v,{-5,-4,-3,-3,-2,-1,0,1,2,3,4,5}];*)
(*Print[table]*)


(* ::Input:: *)
(*(*Define system with parameter v*)eqs={x^3-1x+5};*)
(**)
(*(*Get table:{v value,geometric roots,algebraic capacity}*)*)
(*table=SweepStability[eqs,{x},v,Range[-5,5,1/5]]*)


(* ::Input:: *)
(*(*Define system with parameter v*)eqs={x^3-1 x+5};*)
(**)
(*(*Get table:{v value,geometric roots,algebraic capacity}*)*)
(*table=SweepStability[eqs,{x},v,Range[-5,5,1/5]]*)
(**)
(*(*The table looks like:{{-5.0,3,3},{-4.8,3,3},... {0,1,3},... {5.0,1,3}}*)*)
(**)
(*(*Plot it*)*)
(*PlotSweep[table]*)
(**)
(*(*Or use ListPlot directly*)*)
(*Show[{ListPlot[{table[[All,{1,2}]]}],ListPlot[table[[All,{1,3}]] ]},PlotLegends->{"Roots","Capacity"}]*)
(**)
(*(*Just the table data*)*)
(*table//TableForm;*)


(* ::Input:: *)
(*Show[{ListLinePlot[{table[[All,{1,2}]]},PlotStyle->Red],ListPlot[table[[All,{1,3}]] ]},PlotLegends->{"Roots","Capacity"}]*)


(* ::Input:: *)
(*{-(x/(20+x))+v (1/20+x^2/(100+x^2))-(3 x (1/20+y^2/(100+y^2)))/(20+x)+( y(1/20+x^2/(100+x^2)))/(20+y),-(( y(1/20+x^2/(100+x^2)))/(20+y))-y/(20+y)+(3 x (1/20+y^2/(100+y^2)))/(20+x)} // Together// Numerator*)


(* ::Input:: *)
(*resultGeneral=AnalyzeVectorField[{400000-210000 x+84000 x^2+1900 x^3+30000 y-10000 x y+6300 x^2 y+200 x^3 y+4000 y^2-8100 x y^2+840 x^2 y^2-41 x^3 y^2+300 y^3-400 x y^3+63 x^2 y^3-x^3 y^3,300000 x+3000 x^3-2100000 y-90000 x y-41000 x^2 y-1900 x^3 y+63000 x y^2+630 x^3 y^2-21000 y^3+2100 x y^3-410 x^2 y^3+11 x^3 y^3},{x,y}];*)
(*Print[resultGeneral];*)


(* ::Input:: *)
(*(*Define system with parameter v*)eqs={4000000 v-4600000 x+200000 v x+840000 v x^2-46000 x^3+42000 v x^3+200000 y+200000 v y-220000 x y+10000 v x y+42000 x^2 y+42000 v x^2 y-200 x^3 y+2100 v x^3 y+40000 v y^2-166000 x y^2+2000 v x y^2+8400 v x^2 y^2-1660 x^3 y^2+420 v x^3 y^2+2000 y^3+2000 v y^3-8200 x y^3+100 v x y^3+420 x^2 y^3+420 v x^2 y^3-62 x^3 y^3+21 v x^3 y^3,300000 x+3000 x^3-2100000 y-90000 x y-41000 x^2 y-1900 x^3 y+63000 x y^2+630 x^3 y^2-21000 y^3+2100 x y^3-410 x^2 y^3+11 x^3 y^3};*)
(**)
(*(*Get table:{v value,geometric roots,algebraic capacity}*)*)
(*table=SweepStability[eqs,{x,y},v,Range[1/10,5,1/5]]*)
(**)
(*(*The table looks like:{{-5.0,3,3},{-4.8,3,3},... {0,1,3},... {5.0,1,3}}*)*)
(**)
(*(*Plot it*)*)
(*PlotSweep[table]*)
(**)
(*(*Or use ListPlot directly*)*)
(*Show[{ListPlot[{table[[All,{1,2}]]}],ListPlot[table[[All,{1,3}]] ]},PlotLegends->{"Roots","Capacity"}]*)
(**)
(*(*Just the table data*)*)
(*table//TableForm;*)


(* ::Input:: *)
(*pk=Show[{ListLinePlot[{table[[All,{1,2}]]},PlotLegends->Placed[Style[#,18,Black]&/@{"No. of distinct roots"},{0.5,0.8}],PlotStyle->{{Red,Dashed,Thick}},PlotMarkers->Automatic,Frame-> True,FrameStyle->Thick,PlotTheme->"Scientific",FrameTicks->{{{0,10,20,30}, None}, {Automatic, None}},FrameLabel->{Row[{Style["Influx rate",FontFamily->"Heveletica"],Style[", v",FontFamily->"Times",FontSlant->"Italic"]}],Row[{Style["Root count",FontFamily->"Heveletica"],Style[", \!\(\*SubscriptBox[\(r\), \(N\)]\)",FontFamily->"Times",FontSlant->"Italic"]}]},LabelStyle->Directive[Black,28],ImageSize->400],ListPlot[table[[All,{1,3}]][[1;; ;;2]],PlotLegends->Placed[Style[#,18,Black]&/@{"Algebraic capacity"},{0.49,0.68}],PlotStyle->{{Hue[0.654, 0.6990000000000001, 0.9550000000000001, 0.9500000000000001],Thick}},Mesh->All,PlotMarkers->Automatic,LabelStyle->Directive[Black,28],ImageSize->400 ]},Epilog->{Style[Text["\!\(\*SubscriptBox[\(r\), \(N\)]\)=18",{2.5,15}],18,Black,FontFamily->"Times",Background->Directive[White,Opacity[0.3]]]}]*)


(* ::Input:: *)
(*Export["alg_capacity1.pdf",pk,ImageResolution->1600, Background->None]*)
