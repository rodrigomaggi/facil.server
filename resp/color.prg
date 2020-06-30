
carred()

setblink(.f.)
cls

for fg:= 0 to 15
   for bg:= 0 to 15
      xsay(str(fg,2)+str(bg,2),fg,bg*5,fg,bg)
   endfor
endfor

ninkey(0)

