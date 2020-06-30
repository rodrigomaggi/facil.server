#include "inkey.ch"
#include "getexit.ch"
#include "setcurs.ch"

#define GSV_KILLREAD       1
#define GSV_BUMPTOP        2
#define GSV_BUMPBOT        3
#define GSV_LASTEXIT       4
#define GSV_LASTPOS        5
#define GSV_ACTIVEGET      6
#define GSV_READVAR        7
#define GSV_READPROCNAME   8
#define GSV_READPROCLINE   9

#define GSV_COUNT          9

#define NTRIM(n)                ( LTrim(Str(n)) )

#define _GET_INSERT_ON   7     // "Ins"
#define _GET_INSERT_OFF  8     // "   "
#define _GET_INVD_DATE   9     // "Invalid Date"
#define _GET_RANGE_FROM  10    // "Range: "
#define _GET_RANGE_TO    11    // " - "

#define K_UNDO          K_CTRL_U

STATIC sbFormat
STATIC slUpdated := .F.
STATIC slKillRead
STATIC slBumpTop
STATIC slBumpBot
STATIC snLastExitState
STATIC snLastPos
STATIC soActiveGet
STATIC scReadProcName
STATIC snReadProcLine

***************
FUNCTION nGet(say,var,pic,valid,when,dbf,scolor,gcolor,dbfAyuda)
local oGet,nArea:= 0,lista,auxkey,pa:= select()
ifnil(@dbf,alias())
nArea:= Select (dbf)
select (pa)
do case
   case dbfAyuda!=nil
      // es un campo seleccion sobre tabla dbfAyuda
      if dbfayuda[8]==nil
         dbfayuda[8]:= var
         if nArea>0 .and. (nArea)->(fieldpos(var))>0
            dbfayuda[8]:= dbf+"->"+var
         endif
      endif
      if dbfAyuda[6]==nil
         dbfAyuda[6]:=(Select(dbfAyuda[3]))->(indexord())
      endif
      if nArea>0 .and. (nArea)->(fieldpos(var))>0
         oGet:= GetNew(len(GetList)+1,0,FieldWBlock(var,nArea),var,pic,gcolor)
      else
         oGet:= GetNew(len(GetList)+1,0,memVarBlock(var),var,pic,gcolor)
      endif
      oGet:postBlock := &('{|| SelectDbf() }')
      Select (dbfAyuda[3])
      select (pa)
      if (Select(dbfAyuda[3]))->(CmpReturn(&(dbfAyuda[8]),,dbfAyuda[6],.f.))
         pic:= (Select(dbfAyuda[3]))->(&(dbfAyuda[7]))
      else
         pic:= padr("<ENTER>",len((Select(dbfAyuda[3]))->(&(dbfAyuda[7]))))
      endif
   case valtype(pic)=="A"
      // es un campo seleccion
      if nArea>0 .and. (nArea)->(fieldpos(var))>0
         var:= dbf+"->"+var
      endif
      oGet:= GetNew(len(GetList)+1,0,{|| oGet:Buffer:= oGet:Cargo[2] },var,,gcolor)
      oGet:preBlock  := &('{|| SelectList() }')
      lista:= pic
      pic:= padr("<ENTER>",maxlen(lista))
      if rangos(&var,1,len(lista))
         pic:= padr(lista[&var],maxlen(lista))
      endif
      if valid==nil
         valid:= "lastkey()=="+AllTrim(Str(K_UP))+" .or. Rangos("+var+",1,"+alltrim(str(len(lista)))+")"
      endif
   case "("$var
      // es un campo funcion
      oGet:= GetNew(len(GetList)+1,0,{|| oGet:Buffer:= oGet:Cargo[2] },var,,gcolor)
      oGet:preBlock  := &('{|| '+var+' }')
   case nArea>0 .and. (nArea)->(fieldpos(var))>0
      oGet:= GetNew(len(GetList)+1,0,FieldWBlock(var,nArea),var,pic,gcolor)
   otherwise
      oGet:= GetNew(len(GetList)+1,0,memVarBlock(var),var,pic,gcolor)
endcase
if when!=nil
   oGet:preBlock  := &('{|| '+when+' }')
endif
if Valid!=nil
   oGet:postBlock := &('{|| '+Valid+' }')
endif
ifnil(@say,"")
oGet:Col:= len(say)+2
oGet:Cargo:={say,pic,lista,dbfAyuda}
AAdd(GetList,oGet)
Return

****************************
FUNCTION nRead(nTop,nLeft,nBottom,nRight,lBox)

Local oc
oc:= SetCursor(1)
nReadForm(GetList,nTop,nLeft,nBottom,nRight,lBox)
GetList:= {}
SetCursor(oc)
Clear TypeAhead
Return

STATIC FUNCTION nReadForm(getList,nTop,nLeft,nBottom,nRight,lBox)
Local rr,cc,ll,ww,n,oGet,oldColor
Local aSavGetSysVars,posMax,posMin,cargo,xCol,nPos:= 0

redibuja:= .f.

   if Empty(getList)
      SETPOS( MAXROW() - 1, 0 )
      RETURN (.F.)
   endif

   // Preserve state variables
   aSavGetSysVars := nClearGetSysVars()

   ww:= nRight-nLeft
   cc:= nLeft

   ll:= min(len(getList),nBottom-nTop-1)
   rr:= nTop
   posMin:= 1
   posMax:= ll
   if lBox
      nRecu(nTop,nLeft,nBottom,nRight)
   endif
   For n:= 1 to ll
       oGet:= getList[n]
       Cargo:=oGet:cargo
       @ rr+n,cc+1 Say Cargo[1] Color nGetColor(6)
       oGet:Row:= rr+n
       oGet:Col:= cc+Len(Cargo[1])+2
       oGet:Display()
       if oGet:Cargo[4]!=nil
          Say(oGet:Cargo[2],oGet:Row,col()+1)
       endif
   EndFor

   // Preserve state variables
   aSavGetSysVars := nClearGetSysVars()

   // Set these for use in SET KEYs
   scReadProcName := PROCNAME( 1 )
   snReadProcLine := PROCLINE( 1 )

   // Set initial GET to be read
   IF !( VALTYPE( nPos ) == "N" .AND. nPos > 0 )
      nPos := Settle( Getlist, 0 )
      if nPos!=0
         zPos:= nPos
      endif
   else
      snLastExitState:= GE_DOWN
   ENDIF
   if nPos>0 .and. (nPos>posMax .or. nPos<posMin)
      //Redibujar
      if nPos>posMax
         oldColor:=setColor(nGetColor(6))
         scroll(rr+1,cc+1,rr+ll,cc+ww-1,nPos-posMax)
         setColor(oldColor)
         rrr:= rr+ll+len(getlist)-nPos
         For n:= len(GetList) to 1 step -1
             oGet:= getList[n]
             oGet:Row:= rrr
             rrr--
         EndFor
         For n:= PosMax+1 to nPos
             oGet:= getList[n]
             Cargo:= oGet:Cargo
             @ oGet:Row,cc+1 Say Cargo[1] Color nGetColor(6)
             oGet:Col:= cc+Len(Cargo[1])+2
             oGet:Display()
             if oGet:Cargo[4]!=nil
                Say(oGet:Cargo[2],oGet:Row,col()+1)
             endif
         EndFor
         posMax:= nPos
         posMin:= posMax-ll+1
      else
         oldColor:=setColor(nGetColor(6))
         scroll(rr+1,cc+1,rr+ll,cc+ww-1,nPos-PosMin)
         setColor(oldColor)
         rrr:= rr-nPos+2
         For n:= 1 to len(GetList)
             oGet:= getList[n]
             oGet:Row:= rrr
             rrr++
         EndFor
         For n:= nPos to PosMin-1
             oGet:= getList[n]
             Cargo:= oGet:Cargo
             @ oGet:Row,cc+1 Say Cargo[1] Color nGetColor(6)
             oGet:Col:= cc+Len(Cargo[1])+2
             oGet:Display()
             if oGet:Cargo[4]!=nil
                Say(oGet:Cargo[2],oGet:Row,Col()+1)
             endif
         EndFor
         posMin:= nPos
         posMax:= posMin+ll-1
      endif
   endif

   WHILE !( nPos == 0 )

      // Get next GET from list and post it as the active GET
      PostActGet( oGet := GetList[ nPos ] )

      // Read the GET
      IF ( VALTYPE( oGet:reader ) == "B" )
         EVAL( oGet:reader, oGet )    // Use custom reader block
      ELSE
         nGetReader( oGet )            // Use standard reader
      ENDIF

      // Move to next GET based on exit condition
      nPos := Settle( GetList, nPos )
      if nPos!=0
         zPos:= nPos
      endif
      do case
      case nPos>0 .and. (nPos>posMax .or. nPos<posMin)
         //Redibujar
         if nPos>posMax
            oldColor:=setColor(nGetColor(6))
            scroll(rr+1,cc+1,rr+ll,cc+ww-1,nPos-posMax)
            setColor(oldColor)
            rrr:= rr+ll+len(getlist)-nPos
            For n:= len(GetList) to 1 step -1
                oGet:= getList[n]
                oGet:Row:= rrr
                rrr--
            EndFor
            For n:= PosMax+1 to nPos
                oGet:= getList[n]
                Cargo:= oGet:Cargo
                @ oGet:Row,cc+1 Say Cargo[1] Color nGetColor(6)
                oGet:Col:= cc+Len(Cargo[1])+2
                oGet:Display()
                if oGet:Cargo[4]!=nil
                   Say(oGet:Cargo[2],oGet:Row,Col()+1)
                endif
            EndFor
            posMax:= nPos
            posMin:= posMax-ll+1
         else
            oldColor:=setColor(nGetColor(6))
            scroll(rr+1,cc+1,rr+ll,cc+ww-1,nPos-PosMin)
            setColor(oldColor)
            rrr:= rr-nPos+2
            For n:= 1 to len(GetList)
                oGet:= getList[n]
                oGet:Row:= rrr
                rrr++
            EndFor
            For n:= nPos to PosMin-1
                oGet:= getList[n]
                Cargo:= oGet:Cargo
                @ oGet:Row,cc+1 Say Cargo[1] Color nGetColor(6)
                oGet:Col:= cc+Len(Cargo[1])+2
                oGet:Display()
                if oGet:Cargo[4]!=nil
                   Say(oGet:Cargo[2],oGet:Row,Col()+1)
                endif
            EndFor
            posMin:= nPos
            posMax:= posMin+ll-1
         endif
      case redibuja
         For n:= PosMin to PosMax
             oGet:= getList[n]
             Cargo:= oGet:Cargo
             @ oGet:Row,cc+1 Say Cargo[1] Color nGetColor(6)
             oGet:Col:= cc+Len(Cargo[1])+2
             oGet:Display()
             if oGet:Cargo[4]!=nil
                Say(oGet:Cargo[2],oGet:Row,Col()+1)
             endif
         EndFor
         redibuja:= .f.
      endcase
   ENDDO


   // Restore state variables
   nRestoreGetSysVars( aSavGetSysVars )

   // S'87 compatibility
   SETPOS( MAXROW() - 1, 0 )

   RETURN ( slUpdated )

*********************
FUNCTION SelectList()
local oGet:= GetActive()
local rta:= Confirm("",oGet:Cargo[3],oGet:Row+1,oGet:Col,"M",,&(oGet:name))
local b:= &('{|v| '+oGet:name+':= v }')
Eval(b,rta)
if rangos(rta,1,len(oGet:Cargo[3]))
   oGet:Cargo[2]:= padr(oGet:Cargo[3,rta],maxlen(oGet:Cargo[3]))
else
   oGet:Cargo[2]:= padr("<ENTER>",maxlen(oGet:Cargo[3]))
endif
oGet:Buffer:= oGet:Cargo[2]
Return

*********************
FUNCTION SelectDbf()
local oGet:= GetActive(),rn,rta:= .t.
local b:= &('{|v| '+oGet:name+':= v }')
rn:= (Select(oGet:Cargo[4,3]))->(recno())
if !lastkey()==K_UP
   if empty(&(oGet:name))
      if Ayuda2(oGet:Cargo[4,1],oGet:Cargo[4,2],,oGet:Cargo[4,3],oGet:Cargo[4,4])
         (Select(oGet:Cargo[4,3]))->(Eval(b,&(oGet:Cargo[4,5])))
         oGet:Cargo[2]:= (Select(oGet:Cargo[4,3]))->(&(oGet:Cargo[4,7]))
      else
         (Select(oGet:Cargo[4,3]))->(dbGoTo(rn))
         rta:= .f.
      endif
   else
      if (Select(oGet:Cargo[4,3]))->(CmpReturn(&(oGet:Cargo[4,8]),,oGet:Cargo[4,6],.f.))
         oGet:Cargo[2]:= (Select(oGet:Cargo[4,3]))->(&(oGet:Cargo[4,7]))
      else
         oGet:Cargo[2]:= padr("<ENTER>",len((Select(oGet:Cargo[4,3]))->(&(oGet:Cargo[4,7]))))
         rta:= .f.
      endif
   endif
endif
Say(oGet:Cargo[2],oGet:Row,oGet:Col+len(oGet:Buffer)+1)
Return rta

********************
STATIC FUNCTION Settle( GetList, nPos )

   LOCAL nExitState

   IF ( nPos == 0 )
      nExitState := GE_DOWN
   ELSE
      nExitState := GetList[ nPos ]:exitState
   ENDIF

   IF ( nExitState == GE_ESCAPE .or. nExitState == GE_WRITE )
      RETURN ( 0 )               // NOTE
   ENDIF

   IF !( nExitState == GE_WHEN )
      // Reset state info
      snLastPos := nPos
      slBumpTop := .F.
      slBumpBot := .F.
   ELSE
      // Re-use last exitState, do not disturb state info
      nExitState := snLastExitState
   ENDIF

   //
   // Move
   //
   DO CASE
   CASE ( nExitState == GE_UP )
      nPos--

   CASE ( nExitState == GE_DOWN )
      nPos++

   CASE ( nExitState == GE_TOP )
      nPos       := 1
      slBumpTop  := .T.
      nExitState := GE_DOWN

   CASE ( nExitState == GE_BOTTOM )
      nPos       := LEN( GetList )
      slBumpBot  := .T.
      nExitState := GE_UP

   CASE ( nExitState == GE_ENTER )
      nPos++

   CASE ( nExitState == GE_REDRAW )
      nExitState := GE_REDRAW
      Redibuja:= .t.

   ENDCASE

   //
   // Bounce
   //
   IF ( nPos == 0 )                       // Bumped top
      IF ( !ReadExit() .and. !slBumpBot )
         slBumpTop  := .T.
         nPos       := snLastPos
         nExitState := GE_DOWN
      ENDIF

   ELSEIF ( nPos == len( GetList ) + 1 )  // Bumped bottom
      IF ( !ReadExit() .and. !( nExitState == GE_ENTER ) .and. !slBumpTop )
          slBumpBot  := .T.
          nPos       := snLastPos
          nExitState := GE_UP
      ELSE
          nPos := 0
      ENDIF
   ENDIF

   // Record exit state
   snLastExitState := nExitState

   IF !( nPos == 0 )
      GetList[ nPos ]:exitState := nExitState
   ENDIF

   RETURN ( nPos )

******************
STATIC PROCEDURE PostActGet( oGet )

   GetActive( oGet )
   ReadVar( nGetReadVar( oGet ) )

   ShowScoreBoard()

   RETURN

******************
STATIC FUNCTION nGetReadVar( oGet )

   LOCAL cName := UPPER( oGet:name )
   LOCAL i

   // The following code includes subscripts in the name returned by
   // this FUNCTIONtion, if the get variable is an array element
   //
   // Subscripts are retrieved from the oGet:subscript instance variable
   //
   // NOTE: Incompatible with Summer 87
   //
   IF !( oGet:subscript == NIL )
      FOR i := 1 TO LEN( oGet:subscript )
     cName += "[" + LTRIM( STR( oGet:subscript[i] ) ) + "]"
      NEXT
   END

   RETURN ( cName )


*****************
STATIC FUNCTION nClearGetSysVars()

   LOCAL aSavSysVars[ GSV_COUNT ]

   // Save current sys vars
   aSavSysVars[ GSV_KILLREAD ]     := slKillRead
   aSavSysVars[ GSV_BUMPTOP ]      := slBumpTop
   aSavSysVars[ GSV_BUMPBOT ]      := slBumpBot
   aSavSysVars[ GSV_LASTEXIT ]     := snLastExitState
   aSavSysVars[ GSV_LASTPOS ]      := snLastPos
   aSavSysVars[ GSV_ACTIVEGET ]    := GetActive( NIL )
   aSavSysVars[ GSV_READVAR ]      := ReadVar( "" )
   aSavSysVars[ GSV_READPROCNAME ] := scReadProcName
   aSavSysVars[ GSV_READPROCLINE ] := snReadProcLine

   // Re-init old ones
   slKillRead      := .F.
   slBumpTop       := .F.
   slBumpBot       := .F.
   snLastExitState := 0
   snLastPos       := 0
   scReadProcName  := ""
   snReadProcLine  := 0
   slUpdated       := .F.

   RETURN ( aSavSysVars )


***************************
STATIC PROCEDURE nRestoreGetSysVars( aSavSysVars )

   slKillRead      := aSavSysVars[ GSV_KILLREAD ]
   slBumpTop       := aSavSysVars[ GSV_BUMPTOP ]
   slBumpBot       := aSavSysVars[ GSV_BUMPBOT ]
   snLastExitState := aSavSysVars[ GSV_LASTEXIT ]
   snLastPos       := aSavSysVars[ GSV_LASTPOS ]

   GetActive( aSavSysVars[ GSV_ACTIVEGET ] )

   ReadVar( aSavSysVars[ GSV_READVAR ] )

   scReadProcName  := aSavSysVars[ GSV_READPROCNAME ]
   snReadProcLine  := aSavSysVars[ GSV_READPROCLINE ]

   RETURN

*********************
STATIC PROCEDURE ShowScoreboard()

   LOCAL nRow
   LOCAL nCol

   IF ( SET( _SET_SCOREBOARD ) )
      nRow := ROW()
      nCol := COL()

      SETPOS( SCORE_ROW, SCORE_COL )
      DISPOUT( IF( SET( _SET_INSERT ), NationMsg(_GET_INSERT_ON),;
                   NationMsg(_GET_INSERT_OFF)) )
      SETPOS( nRow, nCol )
   ENDIF

   RETURN

********************
STATIC PROCEDURE nGetReader( oGet )

   // Read the GET if the WHEN condition is satisfied
   IF ( nGetPreValidate( oGet ) )

      Do Case
      Case !"("$oGet:name .and. oGet:Cargo[3]==nil .and. oGet:Cargo[4]==nil
         // Activate the GET for reading
         oGet:setFocus()

         WHILE ( oGet:exitState == GE_NOEXIT )

            // Check for initial typeout (no editable positions)
            IF ( oGet:typeOut )
               oGet:exitState := GE_ENTER
            ENDIF

            // Apply keystrokes until exit
            WHILE ( oGet:exitState == GE_NOEXIT )
               nGetApplyKey( oGet, nInkey( 0 ) )
            ENDDO

            // Disallow exit if the VALID condition is not satisfied
            IF ( !nGetPostValidate( oGet ) )
               oGet:exitState := GE_NOEXIT
            ENDIF
         ENDDO

         // De-activate the GET
         oGet:killFocus()

      Case oGet:Cargo[3]!=nil .or. "("$oGet:name

         // Activate the GET for reading
         oGet:setFocus()

         WHILE ( oGet:exitState == GE_NOEXIT )

            // Check for initial typeout (no editable positions)
            IF ( oGet:typeOut )
               oGet:exitState := GE_ENTER
            ENDIF

            // Apply keystrokes until exit
            WHILE ( oGet:exitState == GE_NOEXIT )
               fGetApplyKey( oGet, nInkey( 0 ) )
            ENDDO

            // Disallow exit if the VALID condition is not satisfied
            IF ( !nGetPostValidate( oGet ) )
               oGet:exitState := GE_NOEXIT
            ENDIF
         ENDDO

         // De-activate the GET
         oGet:killFocus()

      Case oGet:Cargo[4]!=nil

         // Activate the GET for reading
         oGet:setFocus()

         WHILE ( oGet:exitState == GE_NOEXIT )

            // Check for initial typeout (no editable positions)
            IF ( oGet:typeOut )
               oGet:exitState := GE_ENTER
            ENDIF

            // Apply keystrokes until exit
            WHILE ( oGet:exitState == GE_NOEXIT )
               aGetApplyKey( oGet, nInkey( 0 ) )
            ENDDO

            // Disallow exit if the VALID condition is not satisfied
            IF ( !nGetPostValidate( oGet ) )
               oGet:exitState := GE_NOEXIT
            ENDIF
         ENDDO

         // De-activate the GET
         oGet:killFocus()

      ENDCASE

   ENDIF

   RETURN

***************
STATIC PROCEDURE nGetApplyKey( oGet, nKey )

   LOCAL cKey
   LOCAL bKeyBlock
   LOCAL op

   // Check for SET KEY first
   IF !( ( bKeyBlock := setkey( nKey ) ) == NIL )
      nGetDoSetKey( bKeyBlock, oGet )
      RETURN                           // NOTE
   ENDIF

   DO CASE
   CASE ( nKey == K_UP )
      oGet:exitState := GE_UP

   CASE ( nKey == K_SH_TAB )
      oGet:exitState := GE_UP

   CASE ( nKey == K_DOWN )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_TAB )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_ENTER )
      oGet:exitState := GE_ENTER

   CASE ( nKey == K_ESC )
      IF ( SET( _SET_ESCAPE ) )

         oGet:undo()
         oGet:exitState := GE_ESCAPE

      ENDIF

   CASE ( nKey == K_CTRL_HOME )
      oGet:exitState := GE_TOP


   CASE ( nKey == K_CTRL_END )
      oGet:exitState := GE_BOTTOM

   CASE ( nKey == K_INS )
      SET( _SET_INSERT, !SET( _SET_INSERT ) )
      ShowScoreboard()

   CASE ( nKey == K_UNDO )
      oGet:undo()

   CASE ( nKey == K_HOME )
      oGet:home()

   CASE ( nKey == K_END )
      oGet:end()

   CASE ( nKey == K_RIGHT )
      oGet:right()

   CASE ( nKey == K_LEFT )
      oGet:left()

   CASE ( nKey == K_CTRL_RIGHT )
      oGet:wordRight()

   CASE ( nKey == K_CTRL_LEFT )
      oGet:wordLeft()

   CASE ( nKey == K_BS )
      oGet:backSpace()

   CASE ( nKey == K_DEL )
      oGet:delete()

   CASE ( nKey == K_CTRL_T )
      oGet:delWordRight()

   CASE ( nKey == K_CTRL_Y )
      oGet:delEnd()

   CASE ( nKey == K_CTRL_BS )
      oGet:delWordLeft()

   OTHERWISE

      IF ( nKey >= 32 .AND. nKey <= 255 )

         cKey := CHR( nKey )

         IF ( oGet:type == "N" .AND. ( cKey == "." .OR. cKey == "," ) )
            oGet:toDecPos()
         ELSE

           IF ( SET( _SET_INSERT ) )
              oGet:insert( cKey )
           ELSE
              oGet:overstrike( cKey )
           ENDIF

           IF ( oGet:typeOut )
              IF ( SET( _SET_BELL ) )
                 ?? CHR(7)
              ENDIF

              IF ( !SET( _SET_CONFIRM ) )
                 oGet:exitState := GE_ENTER
              ENDIF
           ENDIF

         ENDIF

      ENDIF

   ENDCASE

   RETURN

***************
STATIC PROCEDURE aGetApplyKey( oGet, nKey )

   LOCAL cKey
   LOCAL bKeyBlock
   LOCAL op

   // Check for SET KEY first
   IF !( ( bKeyBlock := setkey( nKey ) ) == NIL )
      nGetDoSetKey( bKeyBlock, oGet )
      RETURN                           // NOTE
   ENDIF

   DO CASE
   CASE ( nKey == K_UP )
      oGet:exitState := GE_UP

   CASE ( nKey == K_SH_TAB )
      oGet:exitState := GE_UP

   CASE ( nKey == K_DOWN )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_TAB )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_ENTER )

      oGet:exitState := GE_ENTER

   CASE ( nKey == K_ESC )
      IF ( SET( _SET_ESCAPE ) )

          oGet:undo()
          oGet:exitState := GE_ESCAPE

      ENDIF

   CASE ( nKey == K_CTRL_HOME )
      oGet:exitState := GE_TOP


   CASE ( nKey == K_CTRL_END )
      oGet:exitState := GE_BOTTOM


   CASE ( nKey == K_INS )
      SET( _SET_INSERT, !SET( _SET_INSERT ) )
      ShowScoreboard()

   CASE ( nKey == K_UNDO )
      oGet:undo()

   CASE ( nKey == K_HOME )
      oGet:home()

   CASE ( nKey == K_END )
      oGet:end()

   CASE ( nKey == K_RIGHT )
      oGet:right()

   CASE ( nKey == K_LEFT )
      oGet:left()

   CASE ( nKey == K_CTRL_RIGHT )
      oGet:wordRight()

   CASE ( nKey == K_CTRL_LEFT )
      oGet:wordLeft()

   CASE ( nKey == K_BS )
      oGet:backSpace()

   CASE ( nKey == K_DEL )
      oGet:delete()

   CASE ( nKey == K_CTRL_T )
      oGet:delWordRight()

   CASE ( nKey == K_CTRL_Y )
      oGet:delEnd()

   CASE ( nKey == K_CTRL_BS )
      oGet:delWordLeft()

   OTHERWISE

      IF ( nKey >= 32 .AND. nKey <= 255 )

         cKey := CHR( nKey )

         IF ( oGet:type == "N" .AND. ( cKey == "." .OR. cKey == "," ) )
            oGet:toDecPos()
         ELSE

           IF ( SET( _SET_INSERT ) )
              oGet:insert( cKey )
           ELSE
              oGet:overstrike( cKey )
           ENDIF

           IF ( oGet:typeOut )
              IF ( SET( _SET_BELL ) )
                 ?? CHR(7)
              ENDIF

              IF ( !SET( _SET_CONFIRM ) )
                 oGet:exitState := GE_ENTER
              ENDIF
           ENDIF

         ENDIF

      ENDIF

   ENDCASE

   RETURN

***************
STATIC PROCEDURE fGetApplyKey( oGet, nKey )

   LOCAL cKey
   LOCAL bKeyBlock
   LOCAL op

   // Check for SET KEY first
   IF !( ( bKeyBlock := setkey( nKey ) ) == NIL )
      nGetDoSetKey( bKeyBlock, oGet )
      RETURN                           // NOTE
   ENDIF

   DO CASE
   CASE ( nKey == K_UP )
      oGet:exitState := GE_UP

   CASE ( nKey == K_SH_TAB )
      oGet:exitState := GE_UP

   CASE ( nKey == K_DOWN )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_TAB )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_ENTER )

      EVAL( oGet:PreBlock, oGet )
      if lastkey()!=K_ESC //esto es para que no se vaya con un escape
         oGet:exitState := GE_ENTER
      else
         Eval(oGet:Block) //esto es para que redibuje el get luego del escape
         oGet:Display()
      endif

   CASE ( nKey == K_ESC )
      IF ( SET( _SET_ESCAPE ) )

          oGet:undo()
          oGet:exitState := GE_ESCAPE

      ENDIF

   CASE ( nKey == K_CTRL_HOME )
      oGet:exitState := GE_TOP


   CASE ( nKey == K_CTRL_END )
      oGet:exitState := GE_BOTTOM


   CASE ( nKey == K_INS )
      SET( _SET_INSERT, !SET( _SET_INSERT ) )
      ShowScoreboard()

   OTHERWISE

      Tone(300)

   ENDCASE

   RETURN


*******************
STATIC FUNCTION nGetPreValidate( oGet )

   LOCAL lSavUpdated
   LOCAL lWhen := .T.

   do Case
   Case !"("$oGet:name .and. oGet:Cargo[3]==nil .and. oGet:Cargo[4]==nil

      IF !( oGet:preBlock == NIL )

         lSavUpdated := slUpdated

         lWhen := EVAL( oGet:preBlock, oGet )

         oGet:display()

         ShowScoreBoard()
         slUpdated := lSavUpdated

      ENDIF

      IF ( slKillRead )

         lWhen := .F.
         oGet:exitState := GE_ESCAPE       // Provokes ReadModal() exit

      ELSEIF ( !lWhen )

         oGet:exitState := GE_WHEN         // Indicates failure

      ELSE

         oGet:exitState := GE_NOEXIT       // Prepares for editing

      END

      RETURN ( lWhen )

   Case "("$oGet:name .or. oGet:Cargo[3]!=nil

      lSavUpdated := slUpdated

      oGet:display()

      ShowScoreBoard()

      slUpdated := lSavUpdated

      IF ( slKillRead )

         lWhen := .F.
         oGet:exitState := GE_ESCAPE       // Provokes ReadModal() exit

      ELSEIF ( !lWhen )

         oGet:exitState := GE_WHEN         // Indicates failure

      ELSE

         oGet:exitState := GE_NOEXIT       // Prepares for editing

      END

      RETURN ( lWhen )

   Case oGet:Cargo[4]!=nil

      IF !( oGet:preBlock == NIL )

         lSavUpdated := slUpdated

         lWhen := EVAL( oGet:preBlock, oGet )

         oGet:display()
         if oGet:Cargo[4]!=nil
            Say(oGet:Cargo[2],oGet:Row,Col()+1)
         endif

         ShowScoreBoard()
         slUpdated := lSavUpdated

      ENDIF

      IF ( slKillRead )

         lWhen := .F.
         oGet:exitState := GE_ESCAPE       // Provokes ReadModal() exit

      ELSEIF ( !lWhen )

         oGet:exitState := GE_WHEN         // Indicates failure

      ELSE

         oGet:exitState := GE_NOEXIT       // Prepares for editing

      END

      RETURN ( lWhen )

   ENDCase

*************************
STATIC FUNCTION nGetPostValidate( oGet )

   LOCAL lSavUpdated
   LOCAL lValid := .T.


   IF ( oGet:exitState == GE_ESCAPE )
      RETURN ( .T. )                   // NOTE
   ENDIF

   IF ( oGet:badDate() )
      oGet:home()
      nDateMsg()
      ShowScoreboard()
      RETURN ( .F. )                   // NOTE
   ENDIF

   // If editing occurred, assign the new value to the variable
   IF ( oGet:changed )
      oGet:assign()
      slUpdated := .T.
   ENDIF

   // Reform edit buffer, set cursor to home position, redisplay
   oGet:reset()

   // Check VALID condition if specified
   IF !( oGet:postBlock == NIL )

      lSavUpdated := slUpdated

      // S'87 compatibility
      SETPOS( oGet:row, oGet:col + LEN( oGet:buffer ) )

      lValid := EVAL( oGet:postBlock, oGet )

      // Reset S'87 compatibility cursor position
      SETPOS( oGet:row, oGet:col )

      ShowScoreBoard()
      oGet:updateBuffer()

      slUpdated := lSavUpdated

      IF ( slKillRead )

         oGet:exitState := GE_ESCAPE      // Provokes ReadModal() exit
         lValid := .T.

      ENDIF
   ENDIF

   RETURN ( lValid )


****************************

STATIC PROCEDURE nGetDoSetKey( keyBlock, oGet )

   LOCAL lSavUpdated

   // If editing has occurred, assign variable
   IF ( oGet:changed )
      oGet:assign()
      slUpdated := .T.
   ENDIF

   lSavUpdated := slUpdated

   EVAL( keyBlock, scReadProcName, snReadProcLine, ReadVar() )

   ShowScoreboard()
   oGet:updateBuffer()

   slUpdated := lSavUpdated

   IF ( slKillRead )
      oGet:exitState := GE_ESCAPE      // provokes ReadModal() exit
   ENDIF

   RETURN

****************
STATIC PROCEDURE nDateMsg()

   LOCAL nRow
   LOCAL nCol

   IF ( SET( _SET_SCOREBOARD ) )

      nRow := ROW()
      nCol := COL()

      SETPOS( SCORE_ROW, SCORE_COL )
      DISPOUT( NationMsg(_GET_INVD_DATE) )
      SETPOS( nRow, nCol )

      WHILE ( NEXTKEY() == 0 )
      END

      SETPOS( SCORE_ROW, SCORE_COL )
      DISPOUT( SPACE( LEN( NationMsg(_GET_INVD_DATE) ) ) )
      SETPOS( nRow, nCol )

   ENDIF

   RETURN
