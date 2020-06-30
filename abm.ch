
#command ABM IN SITU                                                    ;
         ALIAS        <zAlias>                                          ;
         [CAMPOS      <zCampos>]                                        ;
         [DESCRIP     <zDescris>]                                       ;
         [INDICES     <zIndices>]                                       ;
         [CONTROL     <zControl>]                                       ;
         [ARRIBA      <zX>]                                             ;
         [DERECHA     <zY>]                                             ;
         [ABAJO       <zW>]                                             ;
         [IZQUIERDA   <zZ>]                                             ;
         [<noeditable: NOEDITABLE>]                                     ;
         [OCULTO      <pOculto>]                                        ;
         [IMPRESION   <pImpresion>]                                     ;
         [TECLAS      <zFKey>]                                          ;
         [<tabla: TABLA>]                                               ;
         [BTABLA      <btabla>]                                         ;
         [TITULO      <zTitulo>]                                        ;
         [BLOQUE      <zBloque>]                                        ;
                                                                        ;
      => <zAlias> -> ( AbmInSitu(<zCampos>,<zDescris>,<zIndices>,<zControl>,<zX>,<zY>,<zW>,<zZ>,!<.noeditable.>,<pOculto>,<pImpresion>,<zFKey>,if(!<.tabla.>,<btabla>,!<.tabla.>),<zTitulo>,<zBloque>) )

#command ABM IN TEMP                                                    ;
         ALIAS        <zAlias>                                          ;
         [CAMPOS      <zCampos>]                                        ;
         [DESCRIP     <zDescris>]                                       ;
         [INDICES     <zIndices>]                                       ;
         [CONTROL     <zControl>]                                       ;
         [ARRIBA      <zX>]                                             ;
         [DERECHA     <zY>]                                             ;
         [ABAJO       <zW>]                                             ;
         [IZQUIERDA   <zZ>]                                             ;
         [DESDE       <Cod1>]                                           ;
         [ORDEN       <Cod2>]                                           ;
         [MIENTRAS    <zCondicion>]                                     ;
         [<noeditable: NOEDITABLE>]                                     ;
         [OCULTO      <pOculto>]                                        ;
         [IMPRESION   <pImpresion>]                                     ;
         [TECLAS      <zFKey>]                                          ;
         [<tabla: TABLA>]                                               ;
         [BTABLA      <btabla>]                                         ;
         [TITULO      <zTitulo>]                                        ;
         [BLOQUE      <zBloque>]                                        ;
                                                                        ;
      => <zAlias> -> ( AbmInTemp3(<zCampos>,<zDescris>,<zIndices>,<zControl>,<zX>,<zY>,<zW>,<zZ>,<Cod1>,<Cod2>,<zCondicion>,!<.noeditable.>,<pOculto>,<pImpresion>,<zFKey>,if(!<.tabla.>,<btabla>,!<.tabla.>),<zTitulo>,<zBloque>) )
