Local aDir:= Directory("C:\*.*","D")
aEval(aDir,{|aFile| QOUT(lower(aFile[1])) })
Return
