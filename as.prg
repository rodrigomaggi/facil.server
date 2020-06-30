
CARRED(.F.)

USE A1813 INDEX A1813 NEW SHARED

use f:\seven\moroso index f:\seven\moroso1,tmp new shared

select moroso
dbSetorder(2)
dbSeek("1813",.f.)
While !Eof() .and. adh=="1813"
   xkey:= doc+cred
   if !a1813->(dbSeek(xkey,.f.))
      nrlock()
      dbDelete()
   else
      if moroso->quien<>a1813->codigo_cob
         nrlock()
         moroso->quien:= a1813->codigo_cob
      endif
   endif
   dbSkip()
enddo
select a1813
dbgotop()
while !eof()
   xkey:= adherente+nro_docume
   xerror:= .f.
   if !moroso->(dbSeek(xkey,.f.))
      xerror:= .t.
   else
      xerror:= .t.
      while moroso->(!Eof() .and. adh+doc==xkey)
         if moroso->cred==nro_credit
            xerror:= .f.
            exit
         endif
         moroso->(dbSkip())
      enddo
   endif
   if xerror
      moroso->(ndbappend())
      moroso->adh:= "1813"
      moroso->doc:= nro_docume
      moroso->cred:= nro_credit
      moroso->tipo:= "3"
      moroso->sexo:= sexo
      moroso->ape:= ayn
      moroso->dom:= "?"
      moroso->quien:= codigo_cob
      moroso->fecha:= fecha_ingr
      ? xkey
   endif
   dbSkip()
enddo
