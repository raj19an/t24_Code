* Version 1 04/01/04  GLOBUS Release No. G14.2.00 04/01/04
*-----------------------------------------------------------------------------
* <Rating>54</Rating>
*-----------------------------------------------------------------------------
SUBROUTINE DX.XO.CREATE.FX(PRI.TXN.ID,SEC.TXN.ID,R.PRI.TXN,R.SEC.TXN,R.FOREX.TRADE,CONTROL.VAR,CHILD.TRADE.ID,DOWN.DATE,DUMMY2,RETURN.CODE)
*
*
***********************************************************************
*
* Routine to create a FOREX trade on exercise of a Derivatives exotic option.
*
*
*  IN      PRI.TXNS - list of primary transaction record id's
*  IN      SEC.TXN - secondary transaction record id
*  IN      R.PRI.TXN - primary DX.TRANSACTION format rec
*  IN      R.SEC.TXN - secondary DX.TRANSACTION format rec
*  IN      CONTROL.VAR
*          <1> "D" for determine downdate the lots
*          <2> "A" OK for acc postings
*  OUT     FX.TRADE.ID - ID(s) of FOREX record generated
*  OUT     R.FOREX.TRADE - FOREX record generated
*  OUT     DOWN.DATE set 1 or 0
*  OUT     RETURN.CODE - set if an error is encountered
*
* 02/02/04 - GLOBUS_BG_100006131
*            Underlying contract created twice for each side of the contract during exercise
*
* 06/02/04 - GLOBUS_BG_100006133
*            Exotic option fixes
*
* 24/01/08 - BG_100016794 - aleggett@temenos.com
*            Error message standardised
*
***********************************************************************
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_DX.COMMON
$INSERT I_F.DX.CONTRACT.MASTER
$INSERT I_F.DX.TRANSACTION
$INSERT I_F.DX.TRADE
$INSERT I_F.USER
$INSERT I_F.FOREX
$INSERT I_F.DATES
$INSERT I_F.SEC.ACC.MASTER
$INSERT I_GTS.COMMON
***********************************************************************
      GOSUB INITIALISE

* BG_100006133 S

      IF R.PRI.TXN<DX.TX.EXOTIC.EVENT> NE "YES" THEN

          eventType = R.PRI.TXN<DX.TX.EVENT.TYPE>
          exoticType = FIELD(eventType,'-',2)
          E= "DX-CANT.EXERCISE.EXOTIC.EVENT.NOT.TRIGGERED":FM:exoticType
      
      END ELSE

* BG_100006133 E
      
         IF CONTROL.VAR<1> # "" THEN

            GOSUB CHECK.DOWN.DATE.LOTS

         END ELSE

            IF CONTROL.VAR<2> EQ "" THEN
               R.PRI.TXN = LOWER(R.PRI.TXN)           ; * GLOBUS_BG_100006131
               CALL DX.CREATE.FOREX.TRADE(PRI.TXN.ID, SEC.TXN.ID, R.PRI.TXN, R.SEC.TXN, CHILD.TRADE.ID, RETURN.CODE)
            END
         END
      END

      RETURN

*************************************************************************
*----------
INITIALISE:
*----------
*
      FN.DX.TRANSACTION = 'F.DX.TRANSACTION'
      F.DX.TRANSACTION = ''
      CALL OPF(FN.DX.TRANSACTION, F.DX.TRANSACTION)
*
* Validate arguments and read TRANSACTION records if not passed
      IF NOT(R.PRI.TXN) THEN
         IF PRI.TXN.ID THEN
            R.TRANSACTION = ''
            ER = ''
            CALL F.READ(FN.DX.TRANSACTION,PRI.TXN.ID,R.TRANSACTION,F.DX.TRANSACTION,ER)
            IF ER THEN
               TEXT = 'MISSING DX.TRANSACTION &':@FM:PRI.TXN.ID
               GOSUB RAISE.ERROR
            END
               R.PRI.TXN = R.TRANSACTION
         END ELSE
            TEXT = 'DX.CREATE.FOREX.TRADE - NO PRI TRANSACTIONS OR IDS'
            GOSUB RAISE.ERROR
         END
      END
      
      RETURN
**********************************************************
CHECK.DOWN.DATE.LOTS:
* Always true

* BG_100006133 S/E lines deleted...

      DOWN.DATE = @TRUE

      RETURN
*
**********************************************************
*----------
RAISE.ERROR:
*----------
*
      RETURN.CODE = TEXT
      TEXT = ''
      GOTO PROGRAM.ABORT
*
      RETURN
*
**********************************************************
PROGRAM.ABORT:
*
* Get out of dodge
*
      RETURN TO PROGRAM.ABORT
      RETURN
**********************************************************
END
