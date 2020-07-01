
carred(.f.)

startprint("pepe.txt")
select sol_Tarj
set order to 3
Go top
while !Eof()
    xtitular := sol_tarj->titular
    xsolic   := sol_tarj->nsolic
    While !Eof() .and. xtitular==sol_tarj->titular
        if xsolic <> sol_tarj->nsolic
           ? xsolic,sol_tarj->nsolic,xtitular
        endif
        dbSkip()
    enddo
enddo
endprint()
