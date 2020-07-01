#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"

Procedure arresald(ppfec)

pfec:= ppfec

Private Gstation:=Right(Netname(),8)

tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2
Telef     :='Tel. 627-6989'
Direcc    :='Belgrano 70-Moron-Bs.As.'
empresa   :='SOLUCIONES PRESTAMOS PERSONALES S.A.'
mcuit     :='30-54283422-2'
mingbru   :='9042342518'
sucur     :=val(GetEnv("SUC"))
Carred(.f.)
if pfec==nil
   pfec:= date()
   h:= fopen("fecha.txt")
   dat:= freadstr(h,8)
   fclose(h)
   xxfecha:= ctod(dat)
else
   xxfecha:= ctod(pFec)
endif
StrFec    :=Str(Day(xxfecha),2)+' de '+AllTrim(tMes(Month(xxfecha)))+' de '+Str(year(xxfecha),4)+'.'
Colores()
BorraAux()
@ 0,0,maxrow(),maxcol() Box Replicate('²',9) Color nGetColor(8)
Close Data
use salcaja new exclusive
zap
index on str(suc)+str(cta)+dtos(fecha) to salcaja1
close data
cajab()
MenDesde()
Close Data
MenHasta()
Cls
Return

*****************************
Procedure cajab()

Local Buf:=SaveScreen(),astru:= {},tmp,tmpntx

Private Hoja:=1

SELE 1
nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1","Car_Caj2","Car_Caj3","Car_Caj4"},.T.)
//odbf("salcaja")

      Select Car_Caja
      DbSetOrder(3)
      dbGoTop()
      While !Eof()
         codaux:= codigo
         @ 5,5 Say codaux
         xdebe1:= 0
         xhaber1:= 0
         xdebe2:= 0
         xhaber2:= 0
         While !Eof() .and. codigo==codaux
            xfec1:= fecha
            @ 6,5 Say xfec1
            xsuc1:= .f.
            xsuc2:= .f.
            While !Eof() .and. codigo==codaux .and. fecha==xfec1
               if sucursal==2
                  xdebe2+= debe
                  xhaber2+= haber
                  xsuc2:= .t.
               else
                  xdebe1+= debe
                  xhaber1+= haber
                  xsuc1:= .t.
               endif
               Skip
            Enddo
            if xsuc1
               salcaja->(ndbappend())
               salcaja->suc:= 1
               salcaja->cta:= codaux
               salcaja->fecha:= xfec1
               salcaja->debe:= xdebe1
               salcaja->haber:= xhaber1
            endif
            if xsuc2
               salcaja->(ndbappend())
               salcaja->suc:= 2
               salcaja->cta:= codaux
               salcaja->fecha:= xfec1
               salcaja->debe:= xdebe2
               salcaja->haber:= xhaber2
            endif
         EndDo
      EndDo
Return


