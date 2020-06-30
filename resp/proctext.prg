

Procedure Procesa(pFuente,aParam)
Local texto:= ''
Local xposini
Local xposfin
Texto:= MemoRead(pFuente)
While !Empty(Texto)
   //los parrafos terminan en /&
   xPosfin:= xAt("/&",Texto)
   if xPosFin==0
      xPosFin:= len(Texto)
   else
      xPosFin--
   endif
   Parrafo:= Left(Texto,xPosFin)
   Texto:= SubStr(Texto,xPosFin+3)
   PrintParrafo(Parrafo,aParam)
EndDo
Return

Procedure PrintParrafo(Parrafo,aParam)
Local xPos
Local xLinea
Local xLen
/*
   los parametros de letra van con
   %N pongo negrita %n fin negrita
   %C pongo comprimido %c fin comprimido
   %E pongo expandido %e fin expandido
   %S pongo subrayado %s fin subrayado
   %I pongo italico %i fin italico
   las variables van con %V y terminan con %v
   */
   //busco parametro
   xLinea:= ""
   For xPos:= 1 to Len(Parrafo)
      Letra:= SubStr(Parrafo,xpos,1)
      LetraSig:= SubStr(Parrafo,xpos+1,1)
      If Letra=="%"
         //es un parametro
         if LetraSig=="V"
            //es una variable
            xLen:= At("%",SubStr(Parrafo,xPos+2))
            if xLen==0
               //error en variable
               xLinea+= "ERROR EN VARIABLE"
               xPos+= 1
            else
               variable:= SubStr(Parrafo,xPos+2,xLen-1)
               xP:= aScan(aParam,{|x| upper(x[1])==upper(variable)})
               if xP==0
                  xLinea+= "ERROR EN VARIABLE"
               else
                  xLinea+= aParam[xP,2]
               endif
               xPos+= xlen+2
            endif
         Else
            xLinea+= Letra
         Endif
      else
         xLinea+= Letra
      endif
   EndFor
   Parrafo:= AllTrim(xLinea)
   xLinea:= ""
   xCanLetras:= 0
   For xPos:= 1 to Len(Parrafo)
      Letra:= SubStr(Parrafo,xpos,1)
      LetraSig:= SubStr(Parrafo,xpos+1,1)
      If Letra=="%"
         //es un parametro de Tipo de Letra
         if LetraSig$"NnCcEeSsIi"
            xCanLetras--
         else
            xCanLetras++
         endif
      else
         xCanLetras++
      endif
      xLinea+= Letra
   EndFor
Return
