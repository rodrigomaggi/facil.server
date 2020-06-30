Procedure Main()


REQUEST HB_LANG_ES
REQUEST HB_CODEPAGE_ES850C
HB_CDPSELECT('ES850C')
HB_SETTERMCP('ES850C')
HB_LANGSELECT('ES')

SET EPOCH TO (year(date())-75)
SET DATE TO BRITISH



xxx:= space(10)
while .t.
  @ 2,2 say "escribe" get xxx Picture "@!"
  read
  if lastkey()==27
     exit
  endif
  ? date()
  ? dow(date())
  ? cmonth(date())
  ? xxx
  for i:= 1 to 10
	? asc(substr(xxx,i,1))
  endfor
enddo
return 