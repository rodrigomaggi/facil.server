/*
 * xHarbour build 1.2.0 Intl. (SimpLex) (Rev. 6402)
 * Generated C source code from <ftp.prg>
 * Command: ftp 
 * Created: 2010.07.21 13:07:43 (GNU C 4.1.3 (32 bit))
 */

#include "hbvmpub.h"
#include "hbpcode.h"
#include "hbinit.h"

#define __PRG_SOURCE__ "ftp.prg"

HB_FUNC( FTP );
HB_FUNC( MAIN );

HB_FUNC_EXTERN( TIPCLIENT );

#undef HB_PRG_PCODE_VER
#define HB_PRG_PCODE_VER 10

#include "hbapi.h"

HB_INIT_SYMBOLS_BEGIN( hb_vm_SymbolInit_FTP )
{ "FTP", {HB_FS_PUBLIC | HB_FS_LOCAL | HB_FS_FIRST}, {HB_FUNCNAME( FTP )}, &ModuleFakeDyn },
{ "MAIN", {HB_FS_PUBLIC | HB_FS_LOCAL}, {HB_FUNCNAME( MAIN )}, &ModuleFakeDyn },
{ "NEW", {HB_FS_PUBLIC}, {NULL}, NULL },
{ "TIPCLIENT", {HB_FS_PUBLIC}, {HB_FUNCNAME( TIPCLIENT )}, NULL },
{ "OFTP", {HB_FS_PUBLIC}, {NULL}, NULL }
HB_INIT_SYMBOLS_END( hb_vm_SymbolInit_FTP )

#if defined(__ICL)
   #pragma warning(disable:177)
#endif

#if defined(HB_PRAGMA_STARTUP)
   #pragma startup hb_vm_SymbolInit_FTP
#elif defined(HB_MSC_STARTUP)
   #if defined( HB_OS_WIN_64 )
      #pragma section( HB_MSC_START_SEGMENT, long, read )
   #endif
   #pragma data_seg( HB_MSC_START_SEGMENT )
   static HB_$INITSYM hb_vm_auto_SymbolInit_FTP = hb_vm_SymbolInit_FTP;
   #pragma data_seg()
#endif

HB_FUNC( FTP )
{
   static const BYTE pcode[] =
   {
/* 00000 */ HB_P_BASELINE, 1, 0,	/* 1 */
	HB_P_ENDPROC
/* 00004 */
   };

   hb_vmExecute( pcode, symbols );
}

HB_FUNC( MAIN )
{
   static const BYTE pcode[] =
   {
/* 00000 */ HB_P_BASELINE, 4, 0,	/* 4 */
	HB_P_MESSAGE, 2, 0,	/* NEW */
	HB_P_PUSHSYMNEAR, 3,	/* TIPCLIENT */
	HB_P_PUSHNIL,
	HB_P_FUNCTIONSHORT, 0,
	HB_P_PUSHSTRSHORT, 8,	/* 8 */
	'p', 'p', 'p', '.', 'p', 'p', 'p', 0, 
	HB_P_PUSHNIL,
	HB_P_TRUE,
	HB_P_SENDSHORT, 3,
	HB_P_POPVARIABLE, 4, 0,	/* OFTP */
/* 00028 */ HB_P_LINEOFFSET, 2,	/* 6 */
	HB_P_ENDPROC
/* 00031 */
   };

   hb_vmExecute( pcode, symbols );
}

