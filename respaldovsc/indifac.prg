        USE MOV_GENF EXCLUSIVE
        APPE FROM MG
        INDEX ON mf_nrofact TO numefac
        INDEX ON DTOS(mf_fecha)+Mf_Codigo TO fefac

        USE tot_fact EXCLUSIVE
        APPE FROM TF
        INDEX ON tf_nrofact TO totfac
        INDEX ON Dtos(tf_fecha) TO factfec
        Index On Dtos(tf_fecha)+Left(tf_nrofact,1)+Str(Val(SubStr(tf_nrofact,3)),10) To IndIva
        INDEX ON tf_Imputa TO tot_Fac1
