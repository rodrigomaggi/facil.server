// FiveWin Clipper Alert replacement

#include "FiveWin.ch"

//-----------------------------------------------------------------//

function Main()

   local nOption

   nOption = Alert( "take an option",;
                    { "&One", "&Two", "T&hree" },;
                    "Please, select" )

   MsgInfo( nOption )
   
   Another() // function located at one.prg
   
   MsgInfo( More() )  // More is located at two.c

return nil

//-----------------------------------------------------------------//

procedure AppSys  // XBase++ requirement

return
