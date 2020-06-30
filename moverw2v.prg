
adir:= directory("*.vox")
for i:= 1 to len(aDir)
   arch:= strtran(upper(aDir[i,1]),".VOX","")
   run ("cmd /c mover "+arch)
endfor
