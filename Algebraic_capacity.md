```wl
In[]:= (* =========================================================
 Title: Structural stability of a (polynomial-reducible) nonlinear system using Algebraic Capacity 
 Author:Amit Kumar
 Date:August 2026
 Publication:arXiv:2604.12930v2
 =========================================================*)
```

```wl
In[]:= GroebnerBasis[{x^3 - 2 x + 5, y - x}, {x, y}, MonomialOrder -> DegreeReverseLexicographic]
```

```wl
Out[]= {x - y, 5 - 2 y + y^3}
```

```wl
In[]:= AnalyzeVectorField[equations_, vars_] := Module[{gb, leaders, rawRoots, distinctPoints, maxDegree, allMonomials, basis, multiplicity, stabilityCheck},(*1. Compute Groebner Basis*)gb = GroebnerBasis[equations, vars, MonomialOrder -> DegreeReverseLexicographic]; 
    (*2. Solve and COUNT DISTINCT GEOMETRIC ROOTS*) rawRoots = Solve[Thread[equations == 0], vars]; 
    (*FIX IS HERE:We extract the point coordinates and remove duplicates*) distinctPoints = DeleteDuplicates[vars /. rawRoots]; 
     If[Length[rawRoots] == Infinity, Return[<|"System" -> equations, "Status" -> "Degenerate (Infinite Solutions)"|>]]; 
    (*3. Extract Leading Monomials*) leaders = Flatten[First[MonomialList[#, vars, DegreeReverseLexicographic]] & /@ gb]; 
    (*4. Generate Basis*) maxDegree = Total[Flatten[Exponent[#, vars] & /@ equations]]; 
     allMonomials = Flatten[Table[MonomialList[Total[vars]^k], {k, 0, maxDegree}]]; 
     allMonomials = DeleteDuplicates[allMonomials]; 
     basis = {}; 
     Do[If[AllTrue[leaders, Last[PolynomialReduce[m, {#}, vars, MonomialOrder -> DegreeReverseLexicographic]] =!= 0 &], AppendTo[basis, m]], {m, allMonomials}]; 
     multiplicity = Length[basis]; 
    (*5. STABILITY CHECK:Capacity vs Distinct Spots*)(*If Capacity (3)>Distinct Spots (1),it is UNSTABLE*) stabilityCheck = (multiplicity == Length[distinctPoints]); 
     <|"System" -> equations, "Distinct Geometric Roots" -> Length[distinctPoints], "Algebraic Capacity (Multiplicity)" -> multiplicity, "Is Stable Unfolding?" -> stabilityCheck, "Global Basis" -> basis,"Verdict" -> If[stabilityCheck, "STABLE. (Geometric roots match algebraic capacity)", "UNSTABLE. (Degenerate roots detected. 'Ghost' capacity exists)"]|>] 
   
  (*NEW:Sweep function that returns table for ListPlot*)
 SweepStability[equations_, vars_, param_, paramValues_] := Module[{results}, results = Table[Module[{analysis}, analysis = AnalyzeVectorField[equations /. param -> val, vars]; 
        {val, analysis["Distinct Geometric Roots"], analysis["Algebraic Capacity (Multiplicity)"]}], {val, paramValues}]; 
     results] 
   
  (*Quick plotting helper*)
 PlotSweep[sweepTable_] := ListPlot[{sweepTable[[All, {1, 2}]], sweepTable[[All, {1, 3}]]}, PlotLegends -> {"Geometric Roots", "Algebraic Capacity"}, PlotStyle -> {{Blue, Thick}, {Red, Dashed, Thick}}, Joined -> True, Mesh -> All, PlotMarkers -> Automatic, FrameLabel -> {"Parameter Value", "Count"}, PlotLabel -> "Stability Analysis", Frame -> True, GridLines -> Automatic, ImageSize -> Large]
```

```wl
In[]:= Print[AnalyzeVectorField[{5 - 2 x + x^3}, {x}]]
```

```wl
Out[]= <|"System" -> {5 - 2 x + x^3}, "Distinct Geometric Roots" -> 3, "Algebraic Capacity (Multiplicity)" -> 3, "Is Stable Unfolding?" -> True, "Global Basis" -> {1, x, x^2}, "Verdict" -> "STABLE. (Geometric roots match algebraic capacity)"|>
```

```wl
In[]:= eqs = {x^3 - v*x + 5};
```

```wl
In[]:= (*Test 3:Through SweepStability*)Print["Test 3 - Sweep result:"]; 
   table = SweepStability[eqs, {x}, v, {-5, -4, -3, -3, -2, -1, 0, 1, 2, 3, 4, 5}]; 
   Print[table]
```

```wl
Out[]= "Test 3 - Sweep result:"
```

```wl
Out[]= {{-5, 3, 3}, {-4, 3, 3}, {-3, 3, 3}, {-3, 3, 3}, {-2, 3, 3}, {-1, 3, 3}, {0, 3, 3}, {1, 3, 3}, {2, 3, 3}, {3, 3, 3}, {4, 3, 3}, {5, 3, 3}}
```

```wl
In[]:= (*Define system with parameter v*)eqs = {x^3 - 1 x + 5}; 
   
  (*Get table:{v value,geometric roots,algebraic capacity}*) 
   table = SweepStability[eqs, {x}, v, Range[-5, 5, 1/5]]
```

![1ttorb7yokrkb](img/1ttorb7yokrkb.png)

```wl
In[]:= (*Define system with parameter v*)eqs = {x^3 - 1 x + 5}; 
   
  (*Get table:{v value,geometric roots,algebraic capacity}*) 
   table = SweepStability[eqs, {x}, v, Range[-5, 5, 1/5]] 
   
  (*The table looks like:{{-5.0,3,3},{-4.8,3,3},... {0,1,3},... {5.0,1,3}}*) 
   
  (*Plot it*) 
   PlotSweep[table] 
   
  (*Or use ListPlot directly*) 
   Show[{ListPlot[{table[[All, {1, 2}]]}], ListPlot[table[[All, {1, 3}]] ]}, PlotLegends -> {"Roots", "Capacity"}] 
   
  (*Just the table data*) 
   table // TableForm;
```

![0e44q0f27n7sf](img/0e44q0f27n7sf.png)

![0xzewb4gj120l](img/0xzewb4gj120l.png)

![0z56vk0tibfgc](img/0z56vk0tibfgc.png)

```wl
In[]:= Show[{ListLinePlot[{table[[All, {1, 2}]]}, PlotStyle -> Red], ListPlot[table[[All, {1, 3}]] ]}, PlotLegends -> {"Roots", "Capacity"}]
```

![1y1xf2lqyobfw](img/1y1xf2lqyobfw.png)

![0hgobu47s8rfs](img/0hgobu47s8rfs.png)

```wl
Out[]= {4000000 v - 4600000 x + 200000 v x + 840000 v x^2 - 46000 x^3 + 42000 v x^3 + 200000 y + 200000 v y - 220000 x y + 10000 v x y + 42000 x^2 y + 42000 v x^2 y - 200 x^3 y + 2100 v x^3 y + 40000 v y^2 - 166000 x y^2 + 2000 v x y^2 + 8400 v x^2 y^2 - 1660 x^3 y^2 + 420 v x^3 y^2 + 2000 y^3 + 2000 v y^3 - 8200 x y^3 + 100 v x y^3 + 420 x^2 y^3 + 420 v x^2 y^3 - 62 x^3 y^3 + 21 v x^3 y^3, 300000 x + 3000 x^3 - 2100000 y - 90000 x y - 41000 x^2 y - 1900 x^3 y + 63000 x y^2 + 630 x^3 y^2 - 21000 y^3 + 2100 x y^3 - 410 x^2 y^3 + 11 x^3 y^3}
```

```wl
In[]:= resultGeneral = AnalyzeVectorField[{400000 - 210000 x + 84000 x^2 + 1900 x^3 + 30000 y - 10000 x y + 6300 x^2 y + 200 x^3 y + 4000 y^2 - 8100 x y^2 + 840 x^2 y^2 - 41 x^3 y^2 + 300 y^3 - 400 x y^3 + 63 x^2 y^3 - x^3 y^3, 300000 x + 3000 x^3 - 2100000 y - 90000 x y - 41000 x^2 y - 1900 x^3 y + 63000 x y^2 + 630 x^3 y^2 - 21000 y^3 + 2100 x y^3 - 410 x^2 y^3 + 11 x^3 y^3}, {x, y}];
 Print[resultGeneral];
```

```wl
Out[]= <|"System" -> {400000 - 210000 x + 84000 x^2 + 1900 x^3 + 30000 y - 10000 x y + 6300 x^2 y + 200 x^3 y + 4000 y^2 - 8100 x y^2 + 840 x^2 y^2 - 41 x^3 y^2 + 300 y^3 - 400 x y^3 + 63 x^2 y^3 - x^3 y^3, 300000 x + 3000 x^3 - 2100000 y - 90000 x y - 41000 x^2 y - 1900 x^3 y + 63000 x y^2 + 630 x^3 y^2 - 21000 y^3 + 2100 x y^3 - 410 x^2 y^3 + 11 x^3 y^3}, "Distinct Geometric Roots" -> 18, "Algebraic Capacity (Multiplicity)" -> 18, "Is Stable Unfolding?" -> True, "Global Basis" -> {1, x, y, x^2, 2 x y, y^2, x^3, 3 x^2 y, 3 x y^2, y^3, x^4, 4 x^3 y, 6 x^2 y^2, 4 x y^3, y^4, 10 x^2 y^3, 5 x y^4, y^5}, "Verdict" -> "STABLE. (Geometric roots match algebraic capacity)"|>
```

```wl
In[]:= (*Define system with parameter v*)eqs = {4000000 v - 4600000 x + 200000 v x + 840000 v x^2 - 46000 x^3 + 42000 v x^3 + 200000 y + 200000 v y - 220000 x y + 10000 v x y + 42000 x^2 y + 42000 v x^2 y - 200 x^3 y + 2100 v x^3 y + 40000 v y^2 - 166000 x y^2 + 2000 v x y^2 + 8400 v x^2 y^2 - 1660 x^3 y^2 + 420 v x^3 y^2 + 2000 y^3 + 2000 v y^3 - 8200 x y^3 + 100 v x y^3 + 420 x^2 y^3 + 420 v x^2 y^3 - 62 x^3 y^3 + 21 v x^3 y^3, 300000 x + 3000 x^3 - 2100000 y - 90000 x y - 41000 x^2 y - 1900 x^3 y + 63000 x y^2 + 630 x^3 y^2 - 21000 y^3 + 2100 x y^3 - 410 x^2 y^3 + 11 x^3 y^3}; 
   
  (*Get table:{v value,geometric roots,algebraic capacity}*) 
   table = SweepStability[eqs, {x, y}, v, Range[1/10, 5, 1/5]] 
   
  (*The table looks like:{{-5.0,3,3},{-4.8,3,3},... {0,1,3},... {5.0,1,3}}*) 
   
  (*Plot it*) 
   PlotSweep[table] 
   
  (*Or use ListPlot directly*) 
   Show[{ListPlot[{table[[All, {1, 2}]]}], ListPlot[table[[All, {1, 3}]] ]}, PlotLegends -> {"Roots", "Capacity"}] 
   
  (*Just the table data*) 
   table // TableForm;
```

![022x91mc3es64](img/022x91mc3es64.png)

![1ul4480fqxy0x](img/1ul4480fqxy0x.png)

![1rx57maogcxsp](img/1rx57maogcxsp.png)

![1ukimjinz8cee](img/1ukimjinz8cee.png)

![1byahm8t1g8kk](img/1byahm8t1g8kk.png)

```wl
In[]:= Export["alg_capacity1.pdf", pk, ImageResolution -> 1600, Background -> None]
```

```wl
Out[]= "alg_capacity1.pdf"
```