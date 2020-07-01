Local aDir:= Directory("*.")
aEval(aDir,{|aFile| Reparte(aFile[1]) })
Return

Function Reparte(f)
local ff
f:= alltrim(f)
ff:= right(f,2)
if val(f)<>0
   frename(f,ff+"\"+f)
endif
Return
