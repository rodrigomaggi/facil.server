#include "Directry.ch"
cls
@ 5,1 say ""
text



           ESTE PROGRAMA SIRVE PARA ACTUALIZAR LOS ARCHIVOS DEL SEVEN

           **********************************************************

           IMPORTANTE: LOS ARCHIVOS ACTUALIZADOS DEBEN ESTAR EN EL
                       SUBDIRECTORIO SEVEN.




endtext
//controlar archivo moroso adherent y moroso1.ntx
//
ActuArch("MOROSO.DBF")
ActuArch("MOROSO1.NTX","MORA2.NTX")
if ActuArch("ADHERENT.DBF")
   ? "reindexando adherentes"
   use adherent new exclusive
   index on adh to adheren1
   use
endif
Return

Function ActuArch(nVie,nNue)
Local ok:= .t.
Local aDirVie
Local aDirNue
Local xposVie,xPosNue
if nNue==nil
   nNue:= nVie
endif
aDirVie:= Directory(NVIE)
aDirNue:= Directory("SEVEN\"+NNUE)
nant:= SUBSTR(NVIE,1,AT(".",NVIE))+"ANT"
xposVie:= aScan(aDirVie,{|x| x[1]==NVIE})
xposNue:= aScan(aDirNue,{|x| x[F_NAME]==NNUE})
if xPosNue==0
   //no hay archivo en directorio nuevo
   ? "Falta copiar "+NNUE+" en subdirectorio seven    "
   ok:= .f.
else
   if xPosVie==0
      ? "Actualizando "+NVIE
      frename("Seven\"+NNUE,NVIE)
      if ferror()==0
         ? "Archivo "+NVIE+" actualizado"
      else
         ? "Error actualizando Archivo "+NVIE
         ok:= .f.
      endif
   else
      if dtos(aDirVie[xPosVie,F_DATE])+aDirVie[xPosVie,F_TIME] < dtos(aDirNue[xPosNue,F_DATE])+aDirNue[xPosNue,F_TIME]
         fErase(NANT)
         ? "Renombrando "+NVIE+" POR "+NANT
         frename(NVIE,NANT)
         if fError()<>0
            ? "Error Renombrando "+NANT
         endif
         ? "Actualizando "+NVIE
         frename("Seven\"+NNUE,NVIE)
         if fError()==0
            ? "Archivo "+NVIE+" actualizado"
         else
            ? "Error actualizando Archivo "+NVIE
            ok:= .f.
         endif
      else
         ? "El archivo "+NNUE+" en subdirectorio seven es mas antigÅo   "
         ok:= .f.
      endif
   endif
endif
return ok
