<|"Source" -> "bosons_non_ordered.md", "SnegVersion" -> "2.2.1", 
 "Results" -> 
  {<|"Code" -> "snegbosonoperators[a];\ncommutator[a[AN], a[AN] + a[CR]]", 
    "Reset" -> True, "InLabel" -> "In[1]:=", 
    "Cells" -> {{"Output", "1", "Out[2]="}}|>, 
   <|"Code" -> "snegOrderedQ[x1 : op_[___], x2 : op_[___]] /; bosonQ[op] := \
True;\ncommutator[a[AN], a[AN] + a[CR]]", "Reset" -> False, 
    "InLabel" -> "In[3]:=", "Cells" -> 
     {{"Output", RowBox[{RowBox[{"-", RowBox[{"(", RowBox[
              {TagBox[StyleBox[TemplateBox[{"a", "\"\[Dagger]\""}, 
                  "Superscript", SyntaxForm -> SuperscriptBox], 
                 ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
                DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
                 RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
                  {"a", "\"\""}, "Superscript", SyntaxForm -> 
                   SuperscriptBox], ScriptSizeMultipliers -> 1, 
                 ScriptBaselineShifts -> {1, 1}], DisplayForm]}], ")"}]}], 
         "+", RowBox[{TagBox[StyleBox[TemplateBox[{"a", "\"\""}, 
              "Superscript", SyntaxForm -> SuperscriptBox], 
             ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
            DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
             RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
              {"a", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
               SuperscriptBox], ScriptSizeMultipliers -> 1, 
             ScriptBaselineShifts -> {1, 1}], DisplayForm]}]}], 
       "Out[4]="}}|>, 
   <|"Code" -> "snegbosonoperators[b];\nordering[b] = NONE;\nnc[b[AN], \
b[CR]]", "Reset" -> False, "InLabel" -> "In[5]:=", 
    "Cells" -> {{"Output", RowBox[{TagBox[StyleBox[TemplateBox[{"b", "\"\""}, 
            "Superscript", SyntaxForm -> SuperscriptBox], 
           ScriptSizeMultipliers -> 1, ScriptBaselineShifts -> {1, 1}], 
          DisplayForm], StyleBox["\[CenterDot]", FontColor -> 
           RGBColor[0, 1, 0]], TagBox[StyleBox[TemplateBox[
            {"b", "\"\[Dagger]\""}, "Superscript", SyntaxForm -> 
             SuperscriptBox], ScriptSizeMultipliers -> 1, 
           ScriptBaselineShifts -> {1, 1}], DisplayForm]}], "Out[7]="}}|>}|>
