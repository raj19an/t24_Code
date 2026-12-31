* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-51</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.DM.CONTRACT.BUILD

*************************************************************************

* 24/02/02 - This is the build routine for enquiry DM.CONTRACT.ALL.DETS.
*          - This displays all CUST.DOCUMENTS & TRANS.DOCUMENTS tracked
*          - for a particular contract.

************************************************************************

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.TRANS.DOCUMENT
$INSERT I_F.CUST.DOCUMENT
$INSERT I_F.DOCUMENT.STATUS

      GOSUB INITIALISE
      GOSUB MAIN.PROCESS
      RETURN

****************
INITIALISE:
****************

      FN.CUST.DOCUMENT = 'F.CUST.DOCUMENT'
      FV.CUST.DOCUMENT = ''
      CALL OPF(FN.CUST.DOCUMENT,FV.CUST.DOCUMENT)

      FN.TRANS.DOCUMENT = 'F.TRANS.DOCUMENT'
      FV.TRANS.DOCUMENT = ''
      CALL OPF(FN.TRANS.DOCUMENT,FV.TRANS.DOCUMENT)

      FN.DM.DOCUMENTS.TRACKED = 'F.DM.DOCUMENTS.TRACKED'
      FV.DM.DOCUMENTS.TRACKED = ''
      CALL OPF(FN.DM.DOCUMENTS.TRACKED,FV.DM.DOCUMENTS.TRACKED)

      DM.DOC.ID = ''
      DOC.ID = ''
      DM.DOC.REC = ''
      DM.DOC.ERR = ''

      DOCUMENT.ID = ''
      CUSTOMER.ID = ''
      APPLICATION.ID = ''
      TRANSACTION.ID = ''

      CUS.DOC.REC = ''
      CUS.DOC.ERR = ''
      TR.DOC.REC = ''
      TR.DOC.ERR = ''

      DT.POS = ''
      DOC.POS = ''

      DOCUMENT.TYPE = ''
      DOC.TYPE = ''
      EDATE = ''
      SGDATE = ''
      REF.NO = ''
      REFERENCE.NO = ''
      BEGIN.DATE = ''
      END.DATE = ''
      DOC.STATUS = ''
      STATUS.DESCR = ''
      STATUS.DES = ''
      STATUS.DATE = ''
      SIG.DATE = ''

      RETURN

********************
MAIN.PROCESS:
********************

      DM.DOC.ID = O.DATA

      CALL F.READ(FN.DM.DOCUMENTS.TRACKED,DM.DOC.ID,DM.DOC.REC,FV.DM.DOCUMENTS.TRACKED,DM.DOC.ERR)

      IF NOT(APPLICATION.ID) THEN
         APPLICATION.ID = FIELD(DM.DOC.ID,'*',2,1)
         TRANSACTION.ID = FIELD(DM.DOC.ID,'*',3,1)
         DATE.SEL = FIELD(DM.DOC.ID,'*',1)
      END

      LOOP
         REMOVE DOCUMENT.ID FROM DM.DOC.REC SETTING DOC.POS
      WHILE DOCUMENT.ID:DOC.POS

         IF NOT(DOC.ID) THEN
            DOC.ID = DOCUMENT.ID
         END ELSE
            DOC.ID = INSERT(DOC.ID,1,1,-1,DOCUMENT.ID)
         END

         IF NOT(CUSTOMER.ID) THEN
            CUSTOMER.ID = FIELD(DOCUMENT.ID,'*',1)
         END ELSE
            CUSTOMER.ID = INSERT(CUSTOMER.ID,1,1,-1,FIELD(DOCUMENT.ID,'*',1))
         END
         IF FIELD(DOCUMENT.ID,'*',3,1) EQ '' THEN
            GOSUB READ.CUST.DOCUMENT
         END ELSE
            GOSUB READ.TRANS.DOCUMENT
         END

      REPEAT

      GOSUB FORM.DISPLAY.DETAILS
      RETURN

****************************
READ.CUST.DOCUMENT:
****************************

      CALL F.READ(FN.CUST.DOCUMENT,DOCUMENT.ID,CUS.DOC.REC,FV.CUST.DOCUMENT,CUS.DOC.ERR)

      IF CUS.DOC.REC<CUS.DOC.REFERENCE.NO> EQ '' THEN
         REF.NO = '-'
      END ELSE
         REF.NO = CUS.DOC.REC<CUS.DOC.REFERENCE.NO>
      END

      IF CUS.DOC.REC<CUS.DOC.END.DATE> EQ '' THEN
         EDATE = '-'
      END ELSE
         EDATE = CUS.DOC.REC<CUS.DOC.END.DATE>
      END

      IF CUS.DOC.REC<CUS.DOC.SIG.DATE> EQ '' THEN
         SGDATE = '-'
      END ELSE
         SGDATE = CUS.DOC.REC<CUS.DOC.SIG.DATE>
      END

      IF NOT(DOC.TYPE) THEN
         DOC.TYPE = FIELD(DOCUMENT.ID,'*',2)
         REFERENCE.NO = REF.NO
         BEGIN.DATE = CUS.DOC.REC<CUS.DOC.BEGIN.DATE>
         END.DATE = EDATE
         DOC.STATUS = CUS.DOC.REC<CUS.DOC.STATUS>
         STATUS.DATE = CUS.DOC.REC<CUS.DOC.STATUS.DATE>
         SIG.DATE = SGDATE
      END ELSE
         DOC.TYPE = INSERT(DOC.TYPE,1,1,-1,FIELD(DOCUMENT.ID,'*',2))
         REFERENCE.NO = INSERT(REFERENCE.NO,1,1,-1,REF.NO)
         BEGIN.DATE = INSERT(BEGIN.DATE,1,1,-1,CUS.DOC.REC<CUS.DOC.BEGIN.DATE>)
         END.DATE = INSERT(END.DATE,1,1,-1,EDATE)
         DOC.STATUS = INSERT(DOC.STATUS,1,1,-1,CUS.DOC.REC<CUS.DOC.STATUS>)
         STATUS.DATE = INSERT(STATUS.DATE,1,1,-1,CUS.DOC.REC<CUS.DOC.STATUS.DATE>)
         SIG.DATE = INSERT(SIG.DATE,1,1,-1,SGDATE)
      END

      CALL DBR("DOCUMENT.STATUS":FM:DOC.STAT.VALID,DOC.STATUS,VALID)
      IF VALID EQ 'YES' THEN
         STATUS.DES = 'Valid'
      END ELSE
         STATUS.DES = 'Invalid'
      END
      IF NOT(STATUS.DESCR) THEN
         STATUS.DESCR = STATUS.DES
      END ELSE
         STATUS.DESCR = INSERT(STATUS.DESCR,1,1,-1,STATUS.DES)
      END

      RETURN

******************************
READ.TRANS.DOCUMENT:
******************************

      CALL F.READ(FN.TRANS.DOCUMENT,DOCUMENT.ID,TR.DOC.REC,FV.TRANS.DOCUMENT,TR.DOC.ERR)
      IF TR.DOC.REC<TR.DOC.REFERENCE.NO> EQ '' THEN
         REF.NO = '-'
      END ELSE
         REF.NO = TR.DOC.REC<TR.DOC.REFERENCE.NO>
      END

      IF TR.DOC.REC<TR.DOC.END.DATE> EQ '' THEN
         EDATE = '-'
      END ELSE
         EDATE = TR.DOC.REC<TR.DOC.END.DATE>
      END

      IF TR.DOC.REC<TR.DOC.SIG.DATE> EQ '' THEN
         SGDATE = '-'
      END ELSE
         SGDATE = TR.DOC.REC<TR.DOC.SIG.DATE>
      END

      IF NOT(DOC.TYPE) THEN
         DOC.TYPE = FIELD(DOCUMENT.ID,'*',4,1)
         REFERENCE.NO = REF.NO
         BEGIN.DATE = TR.DOC.REC<TR.DOC.BEGIN.DATE>
         END.DATE = EDATE
         DOC.STATUS = TR.DOC.REC<TR.DOC.STATUS>
         STATUS.DATE = TR.DOC.REC<TR.DOC.STATUS.DATE>
         SIG.DATE = SGDATE
      END ELSE
         DOC.TYPE = INSERT(DOC.TYPE,1,1,-1,FIELD(DOCUMENT.ID,'*',4,1))
         REFERENCE.NO = INSERT(REFERENCE.NO,1,1,-1,REF.NO)
         BEGIN.DATE = INSERT(BEGIN.DATE,1,1,-1,TR.DOC.REC<TR.DOC.BEGIN.DATE>)
         END.DATE = INSERT(END.DATE,1,1,-1,EDATE)
         DOC.STATUS = INSERT(DOC.STATUS,1,1,-1,TR.DOC.REC<TR.DOC.STATUS>)
         STATUS.DATE = INSERT(STATUS.DATE,1,1,-1,TR.DOC.REC<TR.DOC.STATUS.DATE>)
         SIG.DATE = INSERT(SIG.DATE,1,1,-1,SGDATE)
      END

      CALL DBR("DOCUMENT.STATUS":FM:DOC.STAT.VALID,DOC.STATUS,VALID)
      IF VALID EQ 'YES' THEN
         STATUS.DES = 'Valid'
      END ELSE
         STATUS.DES = 'Invalid'
      END

      IF NOT(STATUS.DESCR) THEN
         STATUS.DESCR = STATUS.DES
      END ELSE
         STATUS.DESCR = INSERT(STATUS.DESCR,1,1,-1,STATUS.DES)
      END
      RETURN
************************
FORM.DISPLAY.DETAILS:
************************

      R.RECORD<1> = CUSTOMER.ID
      R.RECORD<2> = APPLICATION.ID
      R.RECORD<3> = TRANSACTION.ID
      R.RECORD<4> = DOC.ID
      R.RECORD<5> = DOC.TYPE
      R.RECORD<6> = REFERENCE.NO
      R.RECORD<7> = BEGIN.DATE
      R.RECORD<8> = END.DATE
      R.RECORD<9> = DOC.STATUS
      R.RECORD<10> = STATUS.DATE
      R.RECORD<11> = STATUS.DESCR
      R.RECORD<12> = SIG.DATE
      R.RECORD<13> = DATE.SEL



      SM.COUNT = DCOUNT(R.RECORD,SM)
      RETURN

   END
