* Version 2 16/05/01  GLOBUS Release No. G14.0.00 30/06/03
      SUBROUTINE RP.VALUE.SC(MV.POINT, OLD.OR.NEW, VALUE.OF.SC, VALUE.OF.SC.CASH)
*-----------------------------------------------------------------------------
* <Rating>-35</Rating>
*-----------------------------------------------------------------------------
* Description:
**************
* Incoming parameter : MV.POINT       - Multi-value point
*                      OLD.OR.NEW     - OLD is for Authorised record
*                                       NEW is for New record
*
* Outgoing parameter : VALUE.OF.SC    -
*-----------------------------------------------------------------------------
* M O D I F I C A T I O N S
*-----------------------------------------------------------------------------
* 18/07/02 - GLOBUS_EN_10000784
*            Add processing to handle part-paid & grouped shares/bonds such as
*            Telekurs Price Types 10, 11, 20 & 51.
*
* 03/09/02 - GLOBUS_EN_10000956 - REPO Price Fields
*            Modify program to use the clean price stored in the REPO record.
*
* 16/09/03 - EN_10001950
*            Cross-currency Repo Enhancement.
*            No. of arguments passed has been increased.
*
* 23/09/03 - EN_10001997
*           Margin Calls for REPO - Enhancement.
*
* 29/07/04 - GLOBUS_BG_100007026
*            On cross currency repos the exchange rate is inverted
*
* 28/04/06 - GLOBUS_BG_100011119
*            Incorrect value calculated for discount or yield based securities
*            remove obsolete code
*
* 31/05/06 - EN_10002938
*            Calculation of gross amount based on zero nominals
*
* 30/06/06 - GLOBUS_BG_100011580
*            Tidy up
*
* 29/09/08 - GLOBUS_CI_10057993 - dgearing@temenos.com
*            wrong date passed to sc.calc.consid, this must be value date,
*            trade date has no bearing what so ever on the security value but
*            value date will (especially for discount instruments).
*
* 03/12/08 - GLOBUS_BG_100021136 - cgraf@temenos.com
*            Do not calculate a value if the price is null
*
* 02/09/09 - GLOBUS_BG_100025096 - dgearing@temenos.com
*            Incorrect use of av, should be mv.point, leads to multiple security
*            contracts being incorrectly valued and hence incorrect override
*            is raised.
*            Rename or remove 'tony' variables.
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.REPO
$INSERT I_F.SECURITY.MASTER

      GOSUB INITIALISE

      IF SM.NO AND NOM.NO AND PRICE THEN
         GOSUB DO.CALC
      END

      RETURN

*-----------------------------------------------------------------------------
* S U B R O U T I N E S
*-----------------------------------------------------------------------------
DO.CALC:

      VALUE.DATE = R.NEW(RP.VALUE.DATE) ; * CI_10057993
      CALL SC.CALC.CONSID(SM.NO,NOM.NO,PRICE,VALUE.DATE,VALUE.OF.SC,"","","")     ;* BG_100011119 ; * CI_10057993

      IF R.NEW(RP.CURRENCY) THEN
* Convert to ccy of the contract....
         IF R.SECURITY.MASTER<SC.SCM.PRICE.CURRENCY> <> R.NEW(RP.CURRENCY) THEN
            DIFFERENCE = '' ; LCY.AMT = '' ; RETURN.CODE = ''  ;* BG_100011119
* EN_10001950 S
            IF AF = RP.FX.RATE THEN
               FX.RATE = COMI
            END ELSE
               FX.RATE = R.NEW(RP.FX.RATE)<1,MV.POINT>
            END
* EN_10001950 E
            CCY.VAL = VALUE.OF.SC
            VALUE.OF.SC.CASH = ''       ;* EN_10001950 S-E
            CALL EXCHRATE('1', R.SECURITY.MASTER<SC.SCM.PRICE.CURRENCY>, CCY.VAL, R.NEW(RP.CURRENCY), VALUE.OF.SC.CASH, '', FX.RATE, DIFFERENCE, LCY.AMT, RETURN.CODE)       ;* EN_10001950 S-E * BG_100007026
         END ELSE
            VALUE.OF.SC.CASH = VALUE.OF.SC        ;* EN_10001950 S-E
         END
* EN_10001950 S
         CALL EB.ROUND.AMOUNT(R.NEW(RP.CURRENCY), VALUE.OF.SC.CASH , '1', '')
         CALL EB.ROUND.AMOUNT(R.SECURITY.MASTER<SC.SCM.PRICE.CURRENCY>, VALUE.OF.SC , '1', '')
* EN_10001950 E
      END

      RETURN

*-----------------------------------------------------------------------------
INITIALISE:

      FN.SECURITY.MASTER = 'F.SECURITY.MASTER'
      F.SECURITY.MASTER = ''
      CALL OPF(FN.SECURITY.MASTER, F.SECURITY.MASTER)

      IF OLD.OR.NEW = 'NEW' THEN
         SM.NO = R.NEW(RP.NEW.SEC.CODE)<1, MV.POINT>
         IF AF = RP.NEW.SEC.CODE AND COMI THEN
            SM.NO = COMI
         END
         NOM.NO = R.NEW(RP.NEW.NOMINAL)<1, MV.POINT>
         IF AF = RP.NEW.NOMINAL AND COMI NE '' THEN
            NOM.NO = COMI      ;* EN_10002938
         END
      END ELSE
         SM.NO = R.NEW(RP.OLD.SEC.CODE)<1, MV.POINT>
         NOM.NO = R.NEW(RP.OLD.NOMINAL)<1, MV.POINT>
      END

* EN_10001997 START
* If NOM.NO is not present, then update NOM.NO with VALUE.OF.SC
      IF NOT(NOM.NO) THEN
         NOM.NO = VALUE.OF.SC
         VALUE.OF.SC = 0
         VALUE.OF.SC.CASH = 0  ;* EN_10002938
      END
* EN_10001997 END

*     Read the SM record
      R.SECURITY.MASTER = ''
      CALL F.READ(FN.SECURITY.MASTER, SM.NO, R.SECURITY.MASTER, F.SECURITY.MASTER, '')

      IF OLD.OR.NEW = 'NEW' THEN          ;* GLOBUS_EN_10000956 S
         PRICE = R.NEW(RP.CLEAN.PRICE)<1, MV.POINT>
      END ELSE
         PRICE = R.NEW(RP.OLD.CLEAN.PRICE)<1, MV.POINT>
      END   ;* GLOBUS_EN_10000956 E

      RETURN

*-----------------------------------------------------------------------------
   END
