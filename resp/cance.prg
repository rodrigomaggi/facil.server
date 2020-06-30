   carred(.f.)
   caj_tarj->(dbGoTop())
   while caj_tarj->(!Eof())
      jsaldo:= 0
      cod11:= .f.
      fup:= ctod('')
      Cta_Tarj->(ordSetFocus(1))
      Cta_Tarj->(cmpReturn(Str(caj_tarj->titular,8),,1,.t.))
      While Cta_Tarj->(!Eof() .and. Titular==caj_tarj->Titular)
         if cta_tarj->codint<>11
            jsaldo+= cta_tarj->(debe-haber)
            if caj_tarj->fecha>fup
               fup:= caj_Tarj->fecha
            endif
         else
            cod11:= .t.
         endif
         cta_tarj->(dbSkip())
      endDo
      if jsaldo<=0 .and. !cod11 .and. empty(caj_tarj->cancela)
         //entonces cancelo la tarjeta
         caj_tarj->(nrlock())
         caj_tarj->cancela:= fup
         caj_tarj->(dbunlock())
      endif
      caj_tarj->(dbskip())
   enddo
