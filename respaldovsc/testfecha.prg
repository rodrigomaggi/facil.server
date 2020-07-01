
procedure main()

carred()

? date(),ctod('01/12/16'),ctod('01/12/2016')
? year(ctod('01/12/16')),year(ctod('01/12/2016'))
xvencnue:= strtran(str(month(Date()),2)+"/"+str(year(Date())+2,4)," ","0")
? xvencnue
xvencnue:= lstday(ctod("01/"+xvencnue))
? xvencnue
? dtoc(xvencnue),year(xvencnue)



return