#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Procedure Main(ft)
Local Op:=0

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif


//variables fijas de cuentas de caja
_icp:= 850
_ccp:= 851
_actas:= 670
_cuentadolar:= 667
_cajaadm:= 500
_hono20:= 456
_hono30:= 461 //457
_hono23:= 461
_comiabo:= 764

_pf  := 857
_igpf:= 858
_rgpf:= 859

_bpf  := 830
_bigpf:= 831
_brgpf:= 859

_bpfd  := 832
_bigpfd:= 833
_brgpfd:= 834

_pfc  := 852
_igpfc:= 853

_pfd  := 861
_igpfd:= 862
_rgpfd:= 863
_FondoGar:= 70
_DPC:= 428 //recupero por compras
_ap:= 700
_vtamp:= 856
_comerapagar:= 979
_comganadacom:= 489
_intfccom:= 181
_retgan:= 381
_retiva:= 382
_retibr:= 383
_impucheq:= 458

_deudfincc:= 12
_intergan:= 477
_ivadebito:= 222
_deudfinsuc:= 13
_selladocc := 426
_selladosuc:= 427
_cargocc := 550
_cargosuc:= 551
_segurocc:= 552
_segurosuc:= 552

_deudfindol:= 2
_intergandol:= 3  
_ivadebitodol:= 4 
_selladodol:= 5
_cargodol:= 6
_segurodol:= 7

_recgastdol:= 8
_intpunidol:= 30
_descotordol:= 31 

_recgastcc:= 422
_recgastsu:= 423
_intpunicc:= 65
_intpunisu:= 66
_descotorcc:= 87
_descotorsu:= 877
_deudbccc:= 15
_deudbcsuc:= 14
_rgastbccc:= 424
_rgastbcsuc:= 425
_ipunibccc:= 67
_ipunibcsuc:= 68
_abog_sw:= 16
_abog_as:= 61
_abog_nu:= 62
_abog_ef:= 63
_abog_ejt:= 67
_abog_ma:= 64
_abog_ot:= 63
_impu_bc:= 94
_intbccc:= 18
_intbcsu:= 19
_comercios:= 32
_vad:= 29
_vadpend:= 893
_cgm:= 488
_RecGas:= 430
_GasCHD:= 912
_AV:= 914
_CPP:= 898
_difm:= 93
_compag:= 97
_Fal:= 20
_Sob:= 21
_chtr:= 897
_movbco:= 902
_antiabog:= 470
_anticred:= 450

//_gasjud:= {52,53,54,55,910,909}
_gasjud:= {52,54,909,55,909,909,53,53,909,910,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909,909}
_difcotiza:= 892

Private Gstation:=Right(Netname(),8)
tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2
Telef     :='Tel. 351-5551330'
Direcc    :='Olmos 20 2§ Sub - Cba.'
empresa   :='FACIL S.A.'
mcuit     :=''
mingbru   :=''
EMPRESA2:="PRESTAMOS PERSONALES"

StrFec :=Str(Day(Date()),2)+' de '+AllTrim(tMes(Month(date())))+' de '+Str(year(date()),4)+'.'
Carred(.f.)

if ft<>nil
   ft:= substr(ft,5,2)+'/'+substr(ft,3,2)+'/20'+left(ft,2)
   ft:= ctod(ft)-1
endif

pLaser:= "brother"
prnDef(pLaser)

Colores()
BorraAux()
Setfec()
Setcal()
SetBlankScr()
Set Confirm ON
@ 0,0,maxrow(),maxcol() Box Replicate('-',9) Color nGetColor(8)
if empty(val(getEnv("SUC")))
   Error("Estaci¢n no valida para operar","verifique!!!")
   Cls
   Return
endif
Close Data
if ft<>nil
    if ctrlproc->(dbseek("TRASPASO       ",.f.))
      ctrlproc->(nrlock())
      ctrlproc->fecha:= date()
      ctrlproc->hora:= time()
      ctrlproc->iniciado:= "S"
      ctrlproc->terminado:= " "
      ctrlproc->(dbunlock())
      ctrlproc->(dbcommit())
    endif
    arreglo_saldo(ft)
    Close Data
    trcred(ft)
    cls
    Close Data
    Lstcaja2(ft)
    cls
    if ctrlproc->(dbseek("TRASPASO       ",.f.))
	    ctrlproc->(nrlock())
	    ctrlproc->terminado:= "S"
	    ctrlproc->(dbunlock())
	    ctrlproc->(dbcommit())
    endif
    
    return
endif


addmenubar("Traspasos a Caja")
addmenuitem(">/Traspaso de Creditos          ",101,"Traspaso de Creditos.")
addmenuitem(">/Anulacion de Traspaso         ",102,"Anulacion de Traspaso.")
addmenuitem(">/reimprime planilla            ",103,"Reimpresion de planilla.")
addmenuitem(">/Salida del Sistema (F10)      ",999,"Salida del Sistema.",K_F10)

menuPrin(@op)

MenDesde()
Close Data
MenHasta()
Cls
Return

**********
Function menuPrin(op)
local Scr:= SaveScreen()
MenuTit("Menu General")
While .T.
  // MODIFICAR PARA QUE NO SE CIERREN LAS BASES MAS USADAS
  Close Data
  DispKey()
  ActiveMenuBar(4,.t.,.t.,0)
  If Lastkey()==K_ESC
    Op:=0
  Else
    Op:=GetCurValue()
  EndIf
  Do Case

  // Archivos       
  Case op==101
    MenuTit("Traspaso de Creditos")
    trcred()
  Case op==102
    MenuTit("Anulacion de Traspasos")
    AnulaTrasp()
  Case op==103
    MenuTit("Reimpresion de Planilla")
    ReimprimePlanilla()

  Case op==999
    exit
  EndCase
  dbunlockall()
  dbcommitall()
EndDo
Restore Screen From scr
Return

Function DispKey()
Local aKey:= {{'F10' ,'Salir'  }}
Local I
SetPos(maxRow()-1,0)
For I:= 1 to Len(aKey)
   @ row(),col() Say aKey[i,1]     Color nGetColor(5)
   @ row(),col() Say '-'+aKey[i,2]+' ' Color nGetColor(6)
EndFor
Return

FUNCTION menuTit(Str)
nRecu(00,00,3,maxCol())
Say(PadC(Str,maxCol()-2,"-"),00,01,nGetColor(1))
@ 01,01 Say empresa                    color nGetColor(6)
@ 01,65 Say 'SUCURSAL:'                color nGetColor(6)
@ 01,75 Say ' '+GetEnv('Suc')+' '      color nGetColor(12)
@ 02,01 Say direcc+' '+telef           color nGetColor(6)
@ 0,63 SAY DTOC(DATE())+" "+TIME() COLOR "I"
Return
