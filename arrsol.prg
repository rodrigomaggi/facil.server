nuse("SOL_TARJ",{},.f.,.t.)
index on fecha to xxx
copy to st for !deleted()
zap
appe from st
index on  STR(NSOLIC)+NTARJ+DTOS(VENC)+STR(CODINT)+DTOS(FECHA) to SOL_TAR1
index on  STR(NPROCESO)+STR(NSOLIC)                            to SOL_TAR2
index on  TITULAR                                              to SOL_TAR3
index on  ADICIONAL                                            to SOL_TAR4
close data
