//////////////////////////////////////////////////////////////////////
//
//  BARCHART.PRG
//
//  Copyright:
//      Alaska Software Inc., (c) 1997. All rights reserved.
//
//  Contents:
//      This program draws a simple barchart.
//
//////////////////////////////////////////////////////////////////////
/*
 * Include files:
 */
#include "Gra.ch"
#include "AppEvent.ch"
#include "xbp.ch"


****************
PROCEDURE Main()

   /* Array containing values for chart     */
   LOCAL aValues
   /* Fill patterns                         */
   LOCAL aAttr

   LOCAL i, imax, nX
   LOCAL nEvent, mp1, mp2, oXbp

   /* Origin for x and y axis               */
   LOCAL nX0   := 10, nY0   := 30
   /* Relative max. values for x and y      */
   LOCAL nXmax := 580, nYmax := 350
   /* Relative x value for first bar        */
   LOCAL nStart:= 0
   /* X distance between two bars           */
   LOCAL nStep := 45
   /* Width of a bar                        */
   LOCAL nWidth:= 30
   /* Array with fill patterns              */
   LOCAL aSymbols := { GRA_SYM_DENSE1,    ;
                       GRA_SYM_DENSE2,    ;
                       GRA_SYM_DENSE3,    ;
                       GRA_SYM_DENSE4,    ;
                       GRA_SYM_DENSE5,    ;
                       GRA_SYM_DENSE6,    ;
                       GRA_SYM_DENSE7,    ;
                       GRA_SYM_DENSE8,    ;
                       GRA_SYM_VERT,      ;
                       GRA_SYM_HORIZ,     ;
                       GRA_SYM_DIAG1,     ;
                       GRA_SYM_DIAG2,     ;
                       GRA_SYM_DIAG3,     ;
                       GRA_SYM_DIAG4,     ;
                       GRA_SYM_NOSHADE,   ;
                       GRA_SYM_SOLID,     ;
                       GRA_SYM_HALFTONE,  ;
                       GRA_SYM_HATCH,     ;
                       GRA_SYM_DIAGHATCH, ;
                       GRA_SYM_BLANK      }


   /*
    * Enable handling of system shortcuts, eg. for ALT-F4
    */
   ow:= SetAppWindow():useShortcuts := .T.

   /* Fill window with pale gray            */
   SetColor( "N/W" )
   CLS

   /*
    * Value set for bars
    */

   aValues:= {}
   aColumn:= {}

   buff:= memoread("graph.dat")
   buff:= strtran(buff,chr(13)+chr(10),"")

   cpos:= at("#",buff)
   if cpos>0
      stit:= left(buff,cpos-1)
      buff:= substr(buff,cpos+1)
   else
      stit:= ""
   endif

   While !empty(buff)

      cpos:= at("~",buff)
      xdet:= left(buff,cpos-1)
      buff:= substr(buff,cpos+1)
      cpos:= at("~",buff)
      xval:= val(left(buff,cpos-1))
      buff:= substr(buff,cpos+1)
      aAdd(aValues,xval)
      aAdd(aColumn,xdet)

   enddo

   maxval:= 0
   nXMax:= nX0
   for i:= 1 to len(aValues)
      if aValues[i]>maxval
         maxval:= aValues[i]
      endif
      nWidth:= max(len(aColumn[i]),len(strtran(alltrim(str(aValues[i],15,2)),".00","")))*10
      nXMax+= nWidth+10
   endfor

   /*
    * Draw x and y axis
    */
   GraLine( NIL, {nX0, nY0}, {nX0+nXmax, nY0} )
   GraLine( NIL, {nX0, nY0}, {nX0      , nY0+nYMax+20} )

   aAttr := ARRAY( GRA_AM_COUNT )
   aAttr [ GRA_AM_SYMBOL ] := GRA_MARKSYM_PLUS
   GraSetAttrMarker( NIL, aAttr )

   aAttr := ARRAY( GRA_AS_COUNT )
   aAttr [ GRA_AS_HORIZALIGN ] := GRA_HALIGN_LEFT
   aAttr [ GRA_AS_VERTALIGN ]  := GRA_VALIGN_HALF
   GraSetAttrString( NIL, aAttr )

   GraStringAt( NIL, { nX0+(nXMax/2)-(len(stit)*10/2), nY0+nYMax+60 }, stit )

   /*
    * Draw vertical scale
    */
   ll:= len(alltrim(str(maxval,15,0)))
   i := 50
   ii:= maxval/7
   DO WHILE i < nY0 + nYmax
      GraMarker  ( NIL, { nX0   , i + nY0 } )
      //GraStringAt( NIL, { nX0-(ll*10), i + nY0 }, Str(ii,ll,0) )
      i += 50
      ii+= maxval/7
   ENDDO

   aAttr [ GRA_AS_HORIZALIGN ] := GRA_HALIGN_CENTER
   aAttr [ GRA_AS_VERTALIGN ]  := GRA_VALIGN_BOTTOM
   GraSetAttrString( NIL, aAttr )

   aAttr := Array( GRA_AA_COUNT )
   imax  := Len( aValues )

   nStep:= 0
   ii:= 1
   FOR i:=1 TO imax
      /*
       * Draw horizontal scale
       */
      xxval:= (nYmax/maxVal)*aValues[i]
      nWidth:= max(len(aColumn[i]),len(strtran(alltrim(str(aValues[i],15,2)),".00","")))*10
      nStep+= nWidth + 10
      nX := nX0 + nStep //( i*nStep )
      GraMarker  ( NIL, { nX-(nWidth/2), nY0 } )
      GraStringAt( NIL, { nX-(nWidth/2), nY0-25 }, ;
                   aColumn[i])
      /*
       * Draw bars using different fill patterns
       */
      aAttr [ GRA_AA_SYMBOL ] := aSymbols[ii]
      ii++
      if ii>20
         ii:= 1
      endif
      GraSetAttrArea( NIL, aAttr )


      GraStringAt( NIL, { nX-(nWidth/2), nY0+xxVal+10 }, ;
                   strtran(alltrim(str(aValues[i],15,2)),".00",""))
      GraBox( NIL, ;
              { nX-nWidth, nY0 }, ;
              { nX       , nY0 + xxval }, ;
              GRA_OUTLINEFILL )

   NEXT

   nEvent := xbeP_None
   DO WHILE nEvent != xbeP_Close .AND. nEvent != xbeK_ESC
       nEvent := AppEvent( @mp1, @mp2, @oXbp )
       oXbp:handleEvent( nEvent, mp1, mp2 )
   ENDDO

RETURN



****************************************************************************
* Function AppSys() to create default output devices
****************************************************************************
PROCEDURE AppSys()

#define DEF_ROWS       30
#define DEF_FONTHEIGHT 16
#define DEF_FONTWIDTH   8

  LOCAL oCrt, nAppType := AppType()
  LOCAL aSizeDesktop, aPos

  LOCAL nX0   := 40, nY0   := 30

  aValues:= {}
  aColumn:= {}

  buff:= memoread("graph.dat")
  buff:= strtran(buff,chr(13)+chr(10),"")
  cpos:= at("#",buff)
  if cpos>0
     stit:= left(buff,cpos-1)
     buff:= substr(buff,cpos+1)
  else
     stit:= ""
  endif
  While !empty(buff)

     cpos:= at("~",buff)
     xdet:= left(buff,cpos-1)
     buff:= substr(buff,cpos+1)
     cpos:= at("~",buff)
     xval:= val(left(buff,cpos-1))
     buff:= substr(buff,cpos+1)
     aAdd(aValues,xval)
     aAdd(aColumn,xdet)

  enddo
  maxval:= 0
  nXMax:= 10
  for i:= 1 to len(aValues)
     if aValues[i]>maxval
        maxval:= aValues[i]
     endif
     nWidth:= max(len(aColumn[i]),len(strtran(alltrim(str(aValues[i],15,2)),".00","")))
     nXMax+= nWidth+2
  endfor

  DEF_COLS := nXMax

  DO CASE

    // PM Mode: create an XbpCrt instance
    CASE nAppType == APPTYPE_PM

      // Compute window position (center window
      // on the Desktop)
      aSizeDesktop    := AppDesktop():currentSize()
      aPos            := { (aSizeDesktop[1]-(DEF_COLS * DEF_FONTWIDTH))  /2, ;
                           (aSizeDesktop[2]-(DEF_ROWS * DEF_FONTHEIGHT)) /2  }

      // Create XbpCRT object
      oCrt := XbpCrt():New ( NIL, NIL, aPos, DEF_ROWS, DEF_COLS )
      oCrt:FontWidth  := DEF_FONTWIDTH
      oCrt:FontHeight := DEF_FONTHEIGHT
      oCrt:title      := AppName()
#ifdef __OS2__
      oCrt:FontName   := "System VIO"
#endif
#ifdef __WIN32__
      oCrt:FontName   := "Alaska Crt"
#endif
      oCrt:Create()

      // Init Presentation Space
      oCrt:PresSpace()

      // XbpCrt gets active window and output device
      SetAppWindow ( oCrt )

    // VIO or NOVIO Mode: create a RootCrt instance
    CASE nAppType == APPTYPE_VIO .OR. nAppType == APPTYPE_NOVIO

      // Create RootCrt object
      oCrt := RootCrt():New():Create()

      // RootCrt gets active window and output device
      SetAppWindow ( oCrt )

  ENDCASE

RETURN

// EOF
