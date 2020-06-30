procedure main()
Local aDir
while .t.

   aDir:= Directory("*.zip")
   if len(aDir)>0
      aDir:= aSort(aDir,,,{|x,y| val(left(x[1],8))<val(left(y[1],8))})
      for i:= 1 to len(aDir)
         azip := aDir[i,1]
         __run("./qpr.sh "+azip+" > "+azip+".res")
         buff:= memoread(azip+".res")
         if "transferido"$buff
            ferase(azip)
            ferase(azip+".res")
	 endif
      endfor
   endif
   
   aDir:= Directory("*.txt")
   if len(aDir)>0
      aDir:= aSort(aDir,,,{|x,y| val(left(x[1],8))<val(left(y[1],8))})
      sarch:= ""
      fa:= 0
      for i:= 1 to len(aDir)
          buff:= memoread(aDir[i,1])
	  if right(buff,3)=="EOF"
	     sarch+= aDir[i,1]+" "
	     fa:= i
	  endif      
      endfor
      if fa>0
         azip := strtran(aDir[fa,1],".txt",".zip")
         __run("zip "+azip+" -m "+sarch)
         __run("./qpr.sh "+azip+" > "+azip+".res")
         buff:= memoread(azip+".res")
         if "transferido"$buff
            ferase(azip)
            ferase(azip+".res")
	 endif
      endif
   endif
   hb_idlestate()
enddo
return

