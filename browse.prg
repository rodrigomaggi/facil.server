#include "print.ch"
#include "inkey.ch"
#include "setcurs.ch"

static bInsToggle := {|| SetCursor( if( ReadInsert( !ReadInsert() ), ;
                                        SC_NORMAL, SC_INSERT ))      }
static SecRefresh := 5

function abmTabla( nTop, nLeft, nBottom, nRight, aDatos , Congelado, BloqueBaja, Indices, whenAlta, filtro ,bBloque)

local oB, oCol, n, lMore, cScrSave,;
      nKey, nCursSave, lGotKey, bKeyBlock, lSeekMode,;
      Search:= '',CurOrd:= 1, nBusIni, KeyVal, nRec, rta, AltaOk, Cargo,;
      li:= indexlst(),or:= indexord(),ntxaux,rn,lk13:= 0,keyaux:= 0

      private ffiltro:= filtro
      private wcondi,fcondi,icondi

        if ( !Used() )
           // no database in use
           return (.f.)
        end


        ifnil(@congelado,0)
        ifnil(@nTop,1)
        ifnil(@nLeft,0)
        ifnil(@nBottom,maxrow())
        ifnil(@nRight,maxcol())
        ifnil(@filtro,{|| .T. })
        ifnil(@whenAlta,{|| Confirm("SELECCIONE",{"AGREGAR","CANCELAR"})==1 })

	cScrSave := saveScreen(nTop, nLeft, nBottom, nRight)

	// frame window
        nRecu(nTop,nLeft,nBottom,nRight)

	// create a TBrowse object for a database
        //oB:=Rod__TBrowseDB(nTop + 1, nLeft + 1, nBottom - 2, nRight - 1)
        oB:=TBrowseDB(nTop + 1, nLeft + 1, nBottom - 2, nRight - 1)
        oB:headSep := "--"
        oB:colSep := "¦"
        oB:footSep := "--"
        oB:skipBlock := {|x| Skipped(x, oB)}
        oB:Cargo:= {Indices,whenAlta,Filtro,Nil}
        oB:Cargo[4]:= .f.
        if nIsColor()==1
           oB:colorSpec := "N/W,N/BG,B/W,B/BG,B/W,B/BG,R/W,B/R"
        else
           oB:colorSpec := "W/N,W/W+,W/N,W/W+,B/W,B/BG,R/W,B/R"
        endif

	// add one column for each field
        for n := 1 to len(aDatos)
            do Case
            Case aDatos[n,2]=='M'
                 if type(aDatos[n,3])=='L'
                    oCol:= TBColumnNew(aDatos[n,1], GetBloqueL(@aDatos,n))
                 else
                    oCol:= TBColumnNew(aDatos[n,1], FieldWBlock(aDatos[n,3],Select()))
                 endif
            Case aDatos[n,2]=='V'
                 oCol:= TBColumnNew(aDatos[n,1], GetBloqueV(aDatos,n) )
            Case aDatos[n,2]=='F'
                 oCol:= TBColumnNew(aDatos[n,1], GetBloqueF(aDatos,n) )
            OtherWise
                 Error("Error en definición de array de datos")
                 return
            EndCase
            oCol:Cargo:= aDatos[n]
            oCol:defColor := { 3, 4 }
            oB:AddColumn(oCol)

	next

        oB:freeze:=congelado
        if ffiltro!=nil
           rn:= recno()
           ntxaux:= getnomdbfAux("tmp",OrdBagExt())
           ORDSETFOCUS(ffiltro[1])
           DbSeek(ffiltro[2],.T.)
           wcondi:=ffiltro[3]
           fcondi:=ffiltro[4]
           icondi:=ffiltro[5]
           Index On &icondi To (ntxaux) While &wcondi For &fcondi // additive
           close index
           For n:=1 to len(li)
               ldbSetIndex(li[n])
           endFor
           ldbSetIndex(ntxaux)
           ORDSETFOCUS(len(li)+1)
        endif
        if indices!=nil
           ORDSETFOCUS(indices[1,2])
        endif
        dbGoTop()
	// init
        lSeekMode:= .F.
	nCursSave := SetCursor(0)
        oB:ForceStable()
        MoveFstColumn(oB)
        oB:ForceStable()

	if ( LastRec() == 0 )
            // empty file..force append mode
            nKey := K_DOWN
            lGotKey := .t.
	else
            lGotKey := .f.
	end

	lMore := .t.
	while (lMore)

            if ( !lGotKey )
                // stabilization will be interrupted by any keystroke
                while ( !oB:stabilize() )
                    if ( (nKey := nInkey()) != 0 )
                       lGotKey := .t.
                       exit
                    end
                end
            end

            if bBloque<>nil

               eval(bBloque,oB)

            endif
            if ( !lGotKey )
                // the TBrowse object is stable
                if lk13==0 .and. ( oB:hitBottom )
                    AltaOk:= .f.
                    if oB:Cargo[4]
                       AltaOk:= .t.
                    else
                       if Eval(whenAlta,ob)
                          AltaOk:= .t.
                       endif
                    endif
                    if AltaOk
                       if ( !oB:Cargo[4] .or. (RecNo() != LastRec()+1) )
                           if ( oB:Cargo[4] )
                               // continue appending..restore color to current row
                               oB:refreshCurrent()
                               ob:ForceStable()
                                // ensure bottom of file without refresh
                               go bottom
                               oB:down()
                               MoveFstColumn(oB)
                               oB:ForceStable()
                           else
                               // begin append mode
                               oB:Cargo[4] := .f.
                               // turn the cursor on
                               SetCursor( if(ReadInsert(), SC_INSERT, SC_NORMAL) )
                               nDBappend()
                               ReplaceDefault(oB)
                               FreshOrder(oB)
                               MoveFstColumn(oB)
                               oB:ForceStable()
                           end
                       end
                    else
                       oB:Cargo[4] := .f.
                       FreshOrder(oB)
                       MoveFstColumn(oB)
                       oB:ForceStable()
//                       oB:GoBottom()
//                       oB:ForceStable()
                    endif
                end

                oB:ForceStable()
                 // idle
                While .t.
                   StatLine(oB,nLeft,nTop,nRight,nBottom,lSeekMode,Indices,curOrd,Search)
                   if lk13>0
                      nkey:= 13 //lk13
                      keyaux:= lk13
                      lk13:= 0
                   else
                      nKey := nInkey(SecRefresh)
                   endif
                   if nKey==0
                      Search:= ''
                      if !( oB:Cargo[4] )
                         oB:RefreshAll()
                         oB:ForceStable()
                         Loop
                      else
                         Loop
                      endif
                   else
                      exit
                   endIf
                EndDo
            else
                // reset for next loop
                lGotKey := .f.
            end

            do case
            case ( nKey == K_DOWN )
                    Search:= ''
                    oB:down()
                    if oB:Cargo[4]
                       oB:Cargo[4] := .f.
                       oB:ForceStable()
                    endif
            case ( nKey == K_UP )
                    Search:= ''
                    oB:up()
                    if oB:Cargo[4]
                       oB:Cargo[4] := .f.
                       oB:ForceStable()
                    endif
            case ( nKey == K_PGDN )
                    Search:= ''
                    oB:pageDown()
                    if oB:Cargo[4]
                       oB:Cargo[4] := .f.
                       oB:ForceStable()
                    endif
            case ( nKey == K_PGUP )
                    Search:= ''
                    oB:pageUp()
                    if oB:Cargo[4]
                       oB:Cargo[4] := .f.
                       oB:ForceStable()
                    endif
            case ( nKey == K_CTRL_PGUP )
                    Search:= ''
                    oB:goTop()
                    if oB:Cargo[4]
                       oB:Cargo[4] := .f.
                       oB:ForceStable()
                    endif
            case ( nKey == K_CTRL_PGDN )
                    Search:= ''
                    oB:goBottom()
                    if oB:Cargo[4]
                       oB:Cargo[4] := .f.
                       oB:ForceStable()
                    endif
            case ( nKey == K_RIGHT )
                    moveRight(ob)
            case ( nKey == K_LEFT )
                    moveLeft(ob)
            case ( nKey == K_HOME )
                    oB:home()
            case ( nKey == K_END )
                    oB:end()
            case ( nKey == K_CTRL_LEFT )
                    oB:panLeft()
            case ( nKey == K_CTRL_RIGHT )
                    oB:panRight()
            case ( nKey == K_CTRL_HOME )
                    oB:panHome()
            case ( nKey == K_CTRL_END )
                    oB:panEnd()
            case ( nKey == K_BS )
                    search:= Left(search,len(search)-1)
            case ( nKey == K_INS )
                    // toggle insert mode and cursor if append mode
                    if ( oB:Cargo[4] )
                        Eval(bInsToggle)
                    end
            case ( nKey == K_DEL )
                    Search:= ''
                    lGotKey:= .f.
                    if BloqueBaja==Nil
                       Baja(oB)
                    Else
                       if ( !(RecNo() >= LastRec()+1) )
                          if Eval(BloqueBaja, oB)
                             nRLock()
                             delete
                             ndbunlock()
                             oB:RefreshAll()
                             oB:ForceStable()
                             oB:RefreshAll()
                          end
                       endif
                    EndIf
            case ( nKey == K_RETURN )
                    lSeekMode:= .f.
                    Search:= ''
                    StatLine(oB,nLeft,nTop,nRight,nBottom,lSeekMode,Indices,curOrd,Search)
                    // edit
                    if ( oB:Cargo[4] .or. (RecNo() != LastRec()+1) )
                        nKey := DoGet(oB,keyaux)
                        keyaux:= 0
                         // use returned value as next key if not zero
                        lGotKey := ( nKey != 0 )
                    else
                        // begin append mode
                        nKey := K_DOWN
                        lGotKey := .t.
                    end
            case ( nKey == K_ALT_A ) .and. !( oB:Cargo[4] )
                    ob:GoBottom()
                    ob:ForceStable()
                    ob:Down()
            case ( nKey == K_ALT_H )
                    AyudaBrowse()
            case ( nKey == K_ALT_O ) .and. Indices!=Nil .and. !( oB:Cargo[4] )
                    Search:= ''
                    curOrd++
                    if curOrd>Len(Indices)
                       curOrd:=1
                    endif
                    ORDSETFOCUS(Indices[curOrd,2])
                    FreshOrder(oB)
            case ( nKey == K_ALT_B ) .and. Indices!=Nil .and. !( oB:Cargo[4] )
                    lSeekMode:= .t.
                    Search:= ''
            case ( nKey == K_ESC )
                    // exit browse
                    lMore := .f.
            otherwise
                    if lSeekMode
                       nRec:= recno()
                       Rta:= 1
                       // busquedas
                       If IndexOrd()!=0
                          Do Case
                          Case ValType(&(IndexKey()))=="C"
                             if type('Indices[curOrd,3]')=='C'
                                nBusIni:= Indices[curOrd,3]
                             else
                                nBusIni:= ''
                             endif
                             dBSeek(Upper(nBusIni+Search+Chr(nKey)),.T.)
                             KeyVal:= &(IndexKey())
                             If Upper(Left(KeyVal,Len(nBusIni+Search+Chr(nKey))))==Upper(nBusIni+Search+Chr(nKey))
                                Search+=Chr(nKey)
                                Rta:= 2
                             Else
                                Tone(300)
                                Go nRec
                             EndIf
                          Case ValType(&(IndexKey()))=="N"
                             Rta:= 1
                             KeyVal:=&(IndexKey())
                             For I:= 1 To Len(Str(KeyVal))
                               dBSeek(Val(Search+Chr(nKey)+Replicate("0",I-1)),.T.)
                               KeyVal:=&(IndexKey())
                               If Left(Alltrim(Str(KeyVal)),Len(Search+Chr(nKey)))==Search+Chr(nKey)
                                  Search+=Chr(nKey)
                                  Rta:= 2
                                  Exit
                               Endif
                             Endfor
                             if Rta==1
                                Tone(300)
                                Go nRec
                             EndIf
                          OtherWise
                             Tone(300)
                          EndCase
                       Else
                          Tone(300)
                       EndIf
                       if Rta==2
                          FreshOrder(oB)
                       endif
                       // fin de busquedas
                    else
                       oCol := oB:getColumn(oB:colPos)
                       Cargo:= oCol:Cargo
                       if ( nKey >= 32 .and. nKey <= 255 ) .and. (Cargo[2]=='M')
                           // begin edit and supply the first character
                           lk13:= nkey
                           //KEYBOARD Chr(K_RETURN) + Chr(nKey)
                           //HB_KEYPUT(K_RETURN)
                           //HB_KEYPUT(nKey)
                       end
                    end
            end

	end

        if ffiltro!=nil
           close index
           For n:= 1 to len(li)
               ldbSetIndex(li[n])
           EndFor
           ORDSETFOCUS(or)
           fErase(ntxaux)
           go rn
        endif

	// restore
	SetCursor(nCursSave)
	restScreen(nTop, nLeft, nBottom, nRight, cScrSave)

return (.t.)

Function ReplaceDefault(oB)
Local cargo,oCol,n
for n := 1 to oB:ColCount
    oCol:= oB:GetColumn(n)
    cargo:= oCol:Cargo
    if cargo[7]!=nil
       replace &(cargo[3]) with &(cargo[7])
    endif
next
dbCommit()
Return Nil

Static Func AyudaBrowse()
Local Scr:= saveScreen(), r:= 1,c:= maxCol()-20
nRecu(r,c,r+4,c+19)
say("<Alt+O> Orden     ",r+1,c+1)
say("<Alt+B> Buscar    ",r+2,c+1)
say("<Alt+A> Agregar   ",r+3,c+1)
nInkey(0)
Restore Screen From Scr
Return

Static Func StatLine(oB,nLeft,nTop,nRight,nBottom,lSeekMode,Indices,curOrd,Search)
Local AyudaMsg:= "¦<Alt+H> Ayuda+"
if Indices<>Nil
   if lSeekMode
      Say(PadR(''+Indices[curOrd,1]+' '+Search,nRight-nLeft-1),nBottom-1,nLeft+1)
   else
      Search:= ''
      Say(PadR(' '+Indices[curOrd,1]+' <Alt+B> Buscar.',nRight-nLeft-1),nBottom-1,nLeft+1)
   endif
EndIf
Say(ayudaMsg,nTop,nLeft+1)
Return (NIL)

Static Func GetBloqueV(matriz,x)
Local rta,bBloq
if type(matriz[x,3])=='UI'
   bBloq:= &('{|| '+matriz[x,3]+' }')
   rta:= ({|| xx:=Eval(bBloq), Transform(xx,matriz[x,4])})
else
   if FieldPos(matriz[x,3])>0
      rta:= ({|| Transform(FieldGet(FieldPos(matriz[x,3])),matriz[x,4])})
   else
      bBloq:= &('{|| '+matriz[x,3]+' }')
      rta:= ({|| xx:=Eval(bBloq), Transform(xx,matriz[x,4])})
   endif
endif
Return rta

Static Func GetBloqueL(matriz,x)
Local rta,xSi,xNo,xAux,bBloq
if FieldPos(matriz[x,3])>0
   xSi:= subStr(matriz[x,6],1,1)
   xNo:= subStr(matriz[x,6],2,1)
   xAux:= '__Get:= GetActive(), __Get:Buffer$"'+xSi+xNo+'"'
   rta:= &('{|val| if(val==NIL,If('+matriz[x,3]+',"'+xSi+'","'+xNo+'"),If(auxFunc("'+xSi+xNo+'"),Field->'+matriz[x,3]+':= val=="'+xSi+'"," "))}')
   matriz[x,6]:= xAux
else
   bBloq:= &('{|| '+matriz[x,3]+' }')
   rta:= ({|| xx:=Eval(bBloq), Transform(xx,matriz[x,4])})
endif
Return rta

Func auxfunc(str)
Local oGet:= GetActive()
Return oGet:buffer$str

Function Baja(oB)
     // delete key..toggle deleted() flag
     if Confirm("Confirma baja:",{"Si","No"})==1
        if ( !(RecNo() >= LastRec()+1) )
           nRLock()
           delete
           ndbunlock()
           oB:RefreshAll()
           oB:ForceStable()
           oB:RefreshAll()
        end
     endif
Return

Static Func GetBloqueF(matriz,x)
Local rta,bBloq
if type(matriz[x,3])=='UI'
   bBloq:= &('{|| '+matriz[x,3]+' }')
   rta:= ({|| xx:=Eval(bBloq), Transform(xx,matriz[x,4])})
else
   if FieldPos(matriz[x,3])>0
      rta:= ({|| Transform(FieldGet(FieldPos(matriz[x,3])),matriz[x,4])})
   else
      bBloq:= &('{|| '+matriz[x,3]+' }')
      rta:= ({|| xx:=Eval(bBloq), Transform(xx,matriz[x,4])})
   endif
endif
Return rta



/***
*
*	DoGet()
*
*	Edit the current field
*
*/
static func DoGet( oB ,keyaux)

local bInsSave, lScoreSave, lExitSave
local oCol, oGet, nKey, cExpr, xEval
local lFresh, nCursSave, mGetVar
local cForCond,Cargo,xField,op
local lWhen:= .t.

   if keyaux>0
      HB_KEYPUT(keyaux)
   endif
	// make sure the display is correct
	oB:hitTop := .f.
   oB:ForceStable()

	// save state
	lScoreSave := Set(_SET_SCOREBOARD, .f.)
	lExitSave := Set(_SET_EXIT, .t.)

	// set insert key to toggle insert mode and cursor
	bInsSave := SetKey(K_INS, bInsToggle)

	// turn the cursor on
	nCursSave := SetCursor( if(ReadInsert(), SC_INSERT, SC_NORMAL) )

	// get the controlling index key
	cExpr := IndexKey(0)
	if ( !Empty(cExpr) )
            // expand key expression for later comparison
            xEval := &cExpr
	end

	// get column object from browse
	oCol := oB:getColumn(oB:colPos)

        Cargo:= oCol:Cargo

        if Cargo[2]=='M'

           oGet := GetNew(Row(), Col(), oCol:Block,Cargo[3],Cargo[4], oB:colorSpec)

           if !Empty(Cargo[5])
              oGet:preBlock := &('{|| '+Cargo[5]+' }')
           endif
           if !Empty(Cargo[6])
              oGet:postBlock:= &('{|| '+Cargo[6]+' }')
           endif
           oGet:Cargo:= {Cargo[3]}
           // refresh flag
           lFresh := .f.
           // new data has been entered
           nRLock()
           xField:= FieldGet(FieldPos(Cargo[3]))
           // read it
           While .t.
              ReadModal( {oGet} )
              if oGet:exitState == 8 //no entra por el when
                 lwhen:= .f.
              endif
              if LastKey()!=K_ESC
                  op:= KeyOk(oB,oGet)
                  if op>0
                     FieldPut(FieldPos(Cargo[3]),xField)
                     ob:RefreshCurrent()
                     ob:ForceStable()
                     if op==1
                        Error("No se permite datos nulos","Verifique")
                     else
                        Error("Dato Repetido","Verifique")
                     endif
                     Loop
                  endif
                  ndbunlock()
                  dbCommit()

                  // test for change in index order
                  // if ( !oB:Cargo[4] .and. !Empty(cExpr) )
                  if ( !Empty(cExpr) )
                     if ( xEval != &cExpr )
                        // change in index key eval
                        lFresh := .t.
                     end
                  end
              else
                  ndbunlock()
              end
              exit
           endDo
        else

           Eval(&('{|| '+Cargo[5]+' }'))
           lWhen:= .t.
           lFresh:= .t.

        end

	if ( lFresh )
            // record in new indexed order
            FreshOrder(oB)

            if lwhen
               nKey := ExitKey(oB)
            else
               keyboard Chr(0)
	            //HB_KEYPUT(0)
               ninkey(0.1)
               nKey := 0
            endif

	else
            // refresh the current row only
            oB:refreshCurrent()

            // certain keys move cursor after edit if no refresh
            if lwhen
               nKey := ExitKey(oB)
            else
               keyboard Chr(0)
               ninkey(0.1)
               nKey := 0
            endif
	end

	// restore state
	SetCursor(nCursSave)
	Set(_SET_SCOREBOARD, lScoreSave)
	Set(_SET_EXIT, lExitSave)
	SetKey(K_INS, bInsSave)

return (nKey)

Static Func KeyOk(oB,oGet)
Local I, rn:= recno(), expKey, cargo:= oGet:Cargo, Indices
Local rta:= 0
Indices:= oB:Cargo[1]
if Indices!=Nil
   For I:= 1 to len(Indices)
       expKey:= AllTrim(Upper(IndexKey(Indices[I,2])))
       if Indices[i,5] .and. isInKey(expKey,cargo[1])  // control de clave nula
          if Empty(FieldGet(FieldPos(alltrim(cargo[1]))))
             rta:= 1
             exit
          endif
       endif
       if Indices[i,4] .and. isInKey(expKey,cargo[1])  // control de clave repetida
          if CmpReturn(&(ExpKey),,Indices[I,2],.f.)
             if RecNo()!=Rn
                rta:= 2
                exit
             endif
          endif
       endif
   EndFor
else
   rta:= 0
endif
Go rn
Return rta

Function isInKey(expkey,campo)
local rta:= .f.,buff
campo:= upper(allTrim(campo))
expkey:= upper(allTrim(expkey))
rta:= campo$expkey
if rta
   while .t.
      buff:= SubStr(expkey,at(campo,expKey)+len(campo),1)
      if isDigit(buff) .or. isAlpha(buff) .or. buff$"_"
         expKey:=SubStr(expkey,at(campo,expKey)+len(campo))
         buff:= left(expkey,1)
         while isDigit(buff) .or. isAlpha(buff) .or. buff$"_"
              expkey:= subStr(expKey,2)
              buff:= left(expkey,1)
         endDo
         rta:= campo$expkey
         if !rta
            exit
         endif
         Loop
      else
         exit
      endif
   endDo
endif
Return rta



/***
*
*	ExitKey()
*
*	Determine the follow-up action after editing a field
*
*/
static func ExitKey(oB)

local nKey

	nKey := LastKey()
	if ( nKey == K_PGDN )
            // move down if not append mode
            if ( oB:Cargo[4] )
                nKey := 0
            else
                nKey := K_DOWN
            end

	elseif ( nKey == K_PGUP )
            // move up if not append mode
            if ( oB:Cargo[4] )
                nKey := 0
            else
                nKey := K_UP
            end

	elseif ( nKey == K_RETURN .or. (nKey >= 32 .and. nKey <= 255) )
            // return key or type out..move right
            nKey := K_RIGHT

	elseif ( nKey != K_UP .and. nKey != K_DOWN )
            // no other action
            nKey := 0
	end

return (nKey)



/***
*
*	FreshOrder()
*
*	Refresh respecting any change in index order
*
*/
static func FreshOrder(oB)

local nRec

	nRec := Recno()
	oB:refreshAll()

	// stabilize to see if TBrowse moves the record pointer
        oB:ForceStable()

	if ( nRec != LastRec() + 1 )
            // record pointer may move if bof is on screen
            while ( Recno() != nRec .AND. !BOF() )
                // falls through unless record is closer to bof than before
                oB:up()
                oB:ForceStable()
            end
	end

return (NIL)


static func Skipped( nRequest, oB )

local nCount

     nCount := 0
     if ( LastRec() != 0 )
          if ( nRequest == 0 )
             skip 0
          elseif ( nRequest > 0 .and. Recno() != LastRec() + 1 )
                 // forward
                 while ( nCount < nRequest )
                       skip 1
                       if ( Eof() )
                          if ( oB:Cargo[4] )
                             // eof record allowed if append mode
                             nCount++
                          else
                             // back to last actual record
                             skip -1
                          end

                          exit
                       end

                       nCount++
                 end

              elseif ( nRequest < 0 )
                     // backward
                     while ( nCount > nRequest )
                           skip -1
                           if ( Bof() )
                              exit
                           end

                           nCount--
                     end
              end
     end

return (nCount)

Static Func moveRight(oB)
local i,oCol,cargo,desp:= 0,lDesp:= .f.
For i := oB:ColPos+1 to oB:colCount
    oCol:= oB:GetColumn(I)
    cargo:= oCol:cargo
    if cargo[2]$'MF'
       lDesp:= .t.
       desp++
       exit
    else
       desp++
    endif
Next
if lDesp
   For i:= 1 to desp
       ob:right()
   Next
else
   // estamos en la ultima columna
   if LastKey()==K_RETURN
      if (oB:Cargo[4])
         oB:refreshCurrent()
         ob:ForceStable()
         if Eval(oB:Cargo[2],oB)
            // ensure bottom of file without refresh
            go bottom
            ob:Down()
            moveFstColumn(oB)
            ob:ForceStable()
         else
            oB:Cargo[4]:= .f.
            FreshOrder(oB)
         endif
      else
         ob:Down()
         moveFstColumn(oB)
         ob:ForceStable()
      endif
   endif
endif
Return Nil

Static Func moveLeft(oB)
local i,oCol,cargo,desp:= 0,lDesp:= .f.
For i := oB:ColPos-1 to 1 step -1
    oCol:= oB:GetColumn(I)
    cargo:= oCol:cargo
    if cargo[2]$'MF'
       lDesp:= .t.
       desp++
       exit
    else
       desp++
    endif
Next
if lDesp
   For i:= 1 to desp
       ob:left()
   Next
endif
Return Nil

Static Func moveFstColumn(oB)
Local oCol,Cargo

oCol:= oB:GetColumn(1)
cargo:= oCol:Cargo
oB:ColPos:= 1
if !Cargo[2]$'MF'
   moveRight(oB)
endif
Return

Static Func GetLstColumn(oB)
Local oCol,Cargo,ColAct:= oB:ColPos,Rta

oCol:= oB:GetColumn(oB:ColCount)
cargo:= oCol:Cargo
oB:ColPos:= oB:ColCount
if !Cargo[2]$'MF'
   moveLeft(oB)
endif
Rta:= oB:ColPos
oB:ColPos:= ColAct
Return Rta



// eof browse.prg

