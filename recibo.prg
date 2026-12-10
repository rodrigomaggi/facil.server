#include "print.ch"
#include "inkey.ch"

function print_recibo(xrecibo,xfecha,cobdni)
    local rc:= chr(10)
    local buff:= "<?php"+rc
    local dbuff := "$deta2 = ["+rc
    local descu_ppc:= 0
    local tbuff := "$deta = array ("+rc  
    local comillas := '"'
    local xpos
    local aCuotas
    local totalabona
    local xformapago:= 2 //efectivo
    local _tiva:= 0
    local _tneto:= 0
    local _texento:= 0
    local _ttotal:= 0
    local _CAE:= ""
    local _CAEFchVto:= ""
    local _Fch:= ""
    local _pvta:= ""
    local _tipocomp:= "06"
    local _cbtedesde:= ""
    local _tipodoc:= "96"
    local _codbar:= ""
    local _dni:= alltrim(str(cobdni))
    local _letra:= "B"
    local _cuit:= '30694291674'
    local _rec:= ""
    local aMon
    local enDolares:= .f.

    //para los recibos en dolares
    //rec_fac en pesos viene el monto de los "pesos" que entran y en "dolar" el monto de dolares que entran y en "total" es el total en dolares

    //aMon:= GetMoneda(xrecibo,xfecha) //{benpun,tp,td,fpp,fpd,fpb} //nuevo para los recibos en dolares

    //GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
    //GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')


    //solo sirve para reimprimir el ultimo recibo   

    mae_cli->(cmpreturn(cobdni,,1,.f.))
	if !empty(mae_cli->email) .and. "@"$mae_cli->email
		tienemail:= .t.
	else
		tienemail:= .f.
	endif

    buff += "//viene del modulo de impresion print_recibo de f8"+rc
    buff += "$tipo = 'RECIBO';"+rc
    buff += "$fecha = '"+dtoc(xfecha)+"';"+rc
    buff += "$dni = '"+alltrim(str(cobdni,8))+"';"+rc
    buff += "$nombre = "+comillas+ctrlchar(alltrim(mae_cli->nombre))+comillas+";"+rc
    buff += "$domicilio = "+comillas+ctrlchar(alltrim(mae_cli->domicilio))+comillas+";"+rc
    buff += "$recibo2 = "+comillas+alltrim(xrecibo)+comillas+";"+rc
    totalabona:= 0

    if rec_fac->(dbseek(dtos(xfecha)+xrecibo,.f.))
        if !empty(rec_fac->codop)
            if mae_oper->(cmpReturn(rec_fac->codop,,1,.f.))
		        enDolares:= mae_oper->moneda==2
            endif
        endif
        while rec_fac->(!eof() .and. fecha==xfecha .and. recibo==xrecibo)
            if rec_fac->banco=="810"
                xformapago:= 3
            endif
            if rec_fac->banco=="840"
                xformapago:= 4
            endif

            if (empty(_rec))
                if !empty(rec_fac->FISCAL)               
                    _Fch:= substr(rec_fac->FECHAPROC,7,4)+"-"+substr(rec_fac->FECHAPROC,4,2)+"-"+substr(rec_fac->FECHAPROC,1,2)
                    _CAE:= rec_fac->CAE
                    _CAEFchVto:= rec_fac->CAEVTO
                    
                    _pvta:= SubStr(rec_fac->FISCAL,2,4)
                    _cbtedesde:= SubStr(rec_fac->FISCAL,7,8)

                    _rec:= rec_fac->FISCAL

                    _codbar:= rec_fac->CODBAR
                else
                    _rec := rec_fac->provisorio
                    _Fch:= substr(rec_fac->FECHAPROC,7,4)+"-"+substr(rec_fac->FECHAPROC,4,2)+"-"+substr(rec_fac->FECHAPROC,1,2)
                    _CAE:= rec_fac->CAE
                    _CAEFchVto:= rec_fac->CAEVTO
                endif
            endif
        
            //esto esta siempre en pesos
            _tneto+= rec_fac->neto
            _tiva+= rec_fac->iva
            _texento+= rec_fac->exento
            if enDolares .and. empty(rec_fac->fiscal) .and. !empty(rec_fac->provisorio)
                // El provisorio no tiene importes fiscales: usar la cotizacion del cobro.
                if rec_fac->cotiza<=0
                    Error("Sin cotizacion registrada",alltrim(xrecibo))
                    return nil
                endif
                _ttotal+= round(rec_fac->total*rec_fac->cotiza,2)
            else
                _ttotal+= rec_fac->neto+rec_fac->iva+rec_fac->exento
            endif

            //esto esta en pesos en los creditos en pesos... y en dolares en los creditos en dolares
            totalabona+= rec_fac->total

            if !empty(rec_fac->codop)
                if mae_cred->(cmpreturn(rec_fac->(codop+str(nrocred)),,3,.f.))
					dbuff += "['"+alltrim(rec_fac->codop)+"-"+alltrim(str(rec_fac->nrocred,10))+" $"+alltrim(str(rec_fac->total,16,2))+"','CAP','INT.','PUN','GTOS','DESC.','TOTAL','SEGURO'],"+rc
                    aCuotas:= {}
                    impupago->(dbsetorder(2))
                    impupago->(cmpreturn(dtos(xfecha)+xrecibo,,2,.f.))
                    while impupago->(!eof() .and. fecha==xfecha .and. recibo==xrecibo)
                        if impupago->codop==rec_fac->codop .and. impupago->nrocred==rec_fac->nrocred
                            xpos:= aScan(aCuotas,{|x| x[6]==impupago->cuota })
                            if xpos==0
                                aAdd(aCuotas,{Impupago->CAPITAL,Impupago->INTERES,Impupago->PUNITORIOS,Impupago->GASTOSREC,Impupago->DESCUENTOS,impupago->CUOTA})
                                xpos:= len(aCuotas)
                            else
                                aCuotas[xpos,1]+= Impupago->CAPITAL
                                aCuotas[xpos,2]+= Impupago->INTERES
                                aCuotas[xpos,3]+= Impupago->PUNITORIOS
                                aCuotas[xpos,4]+= Impupago->GASTOSREC
                                aCuotas[xpos,5]+= Impupago->DESCUENTOS
                            endif
                        endif
                        impupago->(dbskip())
                    enddo
                    impupago->(dbsetorder(1))

                    for xpos:= 1 to len(aCuotas)   

                        _seg:= 0
                        _saldoseg:= saldoseguro(aCuotas[xpos,6],xrecibo,@_seg)
        
                        //calcular el saldo
                        __seguro:= ""
                        if _seg>0
                            if round(_saldoseg,2)<=0
                                __seguro:= "Seg.Cta "+alltrim(str(aCuotas[xpos,6]+1,2))+" $"+alltrim(str(_seg,12,2))+" Pagado"
                            else
                                __seguro:= "Seg.Cta "+alltrim(str(aCuotas[xpos,6]+1,2))+" $"+alltrim(str(_seg,12,2))+" Pago a cuenta"
                            endif								
                        endif

                        if saldocuota(aCuotas[xpos,6])>=0.01
                            _obs:= "A CUENTA "+str(aCuotas[xpos,6],2)+"/"+str(mae_cred->cuotas,2)
                        else
                            _obs:= "CUOTA "+str(aCuotas[xpos,6],2)+"/"+str(mae_cred->cuotas,2)
                        endif
                        if rec_fac->codop=="PPC" .and. aCuotas[xpos,5]<>0
                            descu_ppc+= aCuotas[xpos,5]
                        endif
                        dbuff += "['"+alltrim(rec_fac->codop)+"-"+alltrim(str(rec_fac->nrocred,10))+" "+_obs+"',"+alltrim(str(aCuotas[xpos,1]))+","+alltrim(str(aCuotas[xpos,2]))+","+alltrim(str(aCuotas[xpos,3]))+","+alltrim(str(aCuotas[xpos,4]))+","+alltrim(str(-aCuotas[xpos,5]))+","+alltrim(str(aCuotas[xpos,1]+aCuotas[xpos,2]+aCuotas[xpos,3]+aCuotas[xpos,4]-aCuotas[xpos,5]))+",'"+__seguro+"'],"+rc
                    endfor   
                endif
            endif        
            rec_fac->(dbskip())
        enddo

        tbuff += ");"+rc
        dbuff += "];"+rc

        buff += dbuff
        buff += tbuff

        if descu_ppc<>0
            buff += "$descu_ppc1 = '(*) Beneficio Premio Cuota Puntual Ref.Liq. "+alltrim(mae_cred->factura)+"';"+rc
            buff += "$descu_ppc2 = '    Total del Premio Otorgado en este comprobante: $"+alltrim(str(descu_ppc,16,2))+"';"+rc
        endif

        if enDolares
            buff += "$total = '$"+alltrim(str(_ttotal,16,2))+"';"+rc
        else
            buff += "$total = '$"+alltrim(str(totalabona,16,2))+"';"+rc
        endif
        do case
        case xformapago==2
            buff += "$formapago = 'Efectivo';"+rc
        case xformapago==3
            buff += "$formapago = 'Dep/Transf Bco Macro"+if(tienemail,""," (Sin Mail)")+"';"+rc
        case xformapago==4
            buff += "$formapago = 'Dep/Transf Bco Roela"+if(tienemail,""," (Sin Mail)")+"';"+rc
        endcase

        buff += "$enDolares = "+iif(enDolares,"true","false")+";"+rc

        if enDolares
            aMon:= GetMoneda(xrecibo,xfecha) //{benpun,tp,td,fpp,fpd,fpb} //nuevo para los recibos en dolares
            r1:= r2:= r3:= ""
            GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
            buff += "$pesos = "+alltrim(str(aMon[4]))+";"+rc
            buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
            buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
            buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc
            d1:= d2:= d3:= ""
            GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
            buff += "$dolares = "+alltrim(str(aMon[5]))+";"+rc
            buff += "$dolares1 = 'USD"+alltrim(d1)+"';"+rc
            buff += "$dolares2 = 'USD"+alltrim(d2)+"';"+rc
            buff += "$dolares3 = 'USD"+alltrim(d3)+"';"+rc
        else
            r1:= r2:= r3:= ""
            GetNumLet(totalabona,2,75,75,75,'*',@r1,@r2,@r3,'')
            buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
            buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
            buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc
        endif

        if _tiva<0.01 .and. _tneto>0
            _tiva:= 0
            _texento+= _tneto
            _tneto:= 0
        endif

        buff += "$neto = '"+str(_tneto,16,2)+"';"+rc
        buff += "$iva = '"+str(_tiva,16,2)+"';"+rc
        buff += "$exento = '"+str(_texento,16,2)+"';"+rc

        //si fue por fiscal
        if !empty(_codbar)
            buff += "$qfecha = '"+_Fch+"';"+rc //aaaa-mm-dd
            buff += "$qpv = "+alltrim(str(val(_pvta)))+";"+rc  //numero
            buff += "$qtc = "+alltrim(str(val(_tipocomp)))+";"+rc //numero
            buff += "$qnro = "+alltrim(str(val(_cbtedesde)))+";"+rc //numero
            buff += "$qtotal = "+alltrim(str(_tneto+_tiva+_texento,15,2))+";"+rc
            buff += "$qcont = "+_tipodoc+";"+rc

            buff += "$cae = '"+_CAE+"';"+rc
            buff += "$vtocae = '"+_CAEFchVto+"';"+rc
            buff += "$codbar = '"+_codbar+"';"+rc
        endif

        buff += "$recibo = '"+alltrim(_rec)+"';"+rc //ojo aca va el oficial
        buff += "?>"

        ferase('/srv/sistema/fe/'+alltrim(_rec)+'.php')
        fh:= fcreate('/srv/sistema/fe/'+alltrim(_rec)+'.php')
        fwrite(fh,buff)
        fclose(fh)

        __run('php -f /srv/sistema/fe/recibo.php '+alltrim(_rec)+'.php')

        if file('/srv/sistema/fe/'+alltrim(_rec)+'.pdf')
            _opt:= " -o inputslot=MPTRAY " 
            __run('lp -d '+pFactE+' -n 1 '+_opt+' -t '+alltrim(_rec)+' /srv/sistema/fe/'+alltrim(_rec)+'.pdf')
        else
            Error("ocurrio un error","se facturo, pero no se genero el pdf",_rec)
        endif

    endif

return
