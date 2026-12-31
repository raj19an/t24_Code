* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>150</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.GET.SC.VAL.VB(ENQUIRY.DATA)
********************************************************************************
*  Build routine attached to VB.Sc.Valuation.Extract
*  for improving performance
********************************************************************************
*  Modifications
*  dd-mon-yyyy  : xxxx
********************************************************************************
$INSERT I_EQUATE
$INSERT I_COMMON
$INSERT I_ENQUIRY.COMMON
********************************************************************************


      LOCATE "SC.VAL.KEY" IN ENQUIRY.DATA<2,1> SETTING POS THEN
         IF ENQUIRY.DATA<3,POS> MATCHES 'EQ':VM:'LK' THEN
            SECURITY.ACC = ENQUIRY.DATA<4,POS>
            DOTS.POS = INDEX(SECURITY.ACC,"...",1)
            IF DOTS.POS>0 THEN
               SECURITY.ACC = SECURITY.ACC[1,DOTS.POS-1]
            END
            FN.CONCAT.FILE = "F.SC.VALUATION.EXTRACT.CONCAT"
            CALL OPF(FN.CONCAT.FILE,FV.CONCAT.FILE)
            CALL F.READ(FN.CONCAT.FILE,SECURITY.ACC,CONCAT.REC,FV.CONCAT.FILE,RET.CODE)
            CONCAT.CNT=DCOUNT(CONCAT.REC,FM)
            ID.LIST = ""
            FOR I=1 TO CONCAT.CNT
               CONCAT.ID = CONCAT.REC<I>
               IF RIGHT(CONCAT.ID,1)<>"P" THEN ID.LIST<-1> = CONCAT.ID
            NEXT I
            FORMLIST ID.LIST
         END
      END

      RETURN

********************************************************************************
   END
