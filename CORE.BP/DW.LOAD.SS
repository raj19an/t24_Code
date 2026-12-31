*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE DW.LOAD.SS(BI.FNAME, T.ER)
*______________________________________________________________________________________
*
* Modifications:
* --------------
* 04/02/2009 - GLOBUS_EN_10004005
*              will load STANDARD.SELECTION record into common variables.
*
* 16/10/2009 - BG_100025527
*              Chaning the component to DW_BiExport
*______________________________________________________________________________________
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.STANDARD.SELECTION
$INSERT I_BI.COMMON
*______________________________________________________________________________________
*
      T.ER = ''
      T.FILE.NAME = BI.FNAME
      R.SS = ''
      CALL GET.STANDARD.SELECTION.DETS(T.FILE.NAME, R.SS)
      IF NOT(R.SS) THEN
         T.ER = 'NO STANDARD.SELECTION RECORD ':T.FILE.NAME
         RETURN
      END

      T.TEMP.FIELD.LIST = RAISE( R.SS<SSL.SYS.FIELD.NAME>)
      T.TEMP.FIELD.LIST := @FM:RAISE(R.SS<SSL.USR.FIELD.NAME>)
      T.TEMP.FIELD.TYPE.LIST = RAISE(R.SS<SSL.SYS.TYPE>)
      T.TEMP.FIELD.TYPE.LIST := @FM:RAISE(R.SS<SSL.USR.TYPE>)
      T.TEMP.FIELD.NO.LIST = RAISE(R.SS<SSL.SYS.FIELD.NO>)
      T.TEMP.FIELD.NO.LIST := @FM:RAISE(R.SS<SSL.USR.FIELD.NO>)

      MAX.NO.FIELDS = DCOUNT(T.TEMP.FIELD.LIST, FM)

      T.FIELD.LIST = ''
      T.FIELD.TYPE.LIST = ''
      T.FIELD.NO.LIST = ''
      FOR UNSORT.POS = 1 TO MAX.NO.FIELDS
         LOCATE T.TEMP.FIELD.LIST<UNSORT.POS> IN T.FIELD.LIST<1> BY 'AR' SETTING SORT.POS ELSE
            INS T.TEMP.FIELD.LIST<UNSORT.POS> BEFORE T.FIELD.LIST<SORT.POS>
            INS T.TEMP.FIELD.TYPE.LIST<UNSORT.POS> BEFORE T.FIELD.TYPE.LIST<SORT.POS>
            INS T.TEMP.FIELD.NO.LIST<UNSORT.POS> BEFORE T.FIELD.NO.LIST<SORT.POS>
         END
      NEXT UNSORT.POS

      FN.DICT.FILE = 'F.' : T.FILE.NAME
      OPEN 'DICT', FN.DICT.FILE TO F.DICT.FILE ELSE
         READ.ERR = ''
      END

      RETURN
   END
