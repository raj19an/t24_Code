* Version 5 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>174</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE LIMIT.REVAL.OS (PLIM.CCY, PCCY.LIST, PAMT.LIST,
         PMOVE.CCY, PMOVE.AMT, PREVAL.TOTAL, PTXN.TOTAL)
*
* This routine takes a list of currencies and amounts and converts
* the amounts to a specified currency. These amounts are passed
* back to the calling routine as a revalued total.
* This routine will also update the list of currencies and amounts
* by an amendment list of currencies and amounts. The new 'equivalent'
* is also passed back to the calling routine as a total.
*
* Call parameters:-
*   PLIM.CCY      - Currency to convert to.
*   PCCY.LIST        - List of currencies to convert from.
*   PAMT.LIST        - Associated list of amounts to convert from
*   PMOVE.CCY        - List of currencies to update PCCY.LIST
*   PMOVE.AMT        - Associated list of amounts to update PAMT.LIST
*   PREVAL.TOTAL     - Total in currency of PLIM.CCY without PMOVE.AMT
*   PTXN.TOTAL       - Total in currency of PLIM.CCY with PMOVE.AMT
*
*   C a u t i o n :   PREVAL.TOTAL + PTXN.TOTAL are not(!) cleared to
*                     null in this pgm
*
*-----------------------------------------------------------------
* Modifaction log:
* ----------------
*
* 03/01/03 - EN_10001552
*          - Removed all the changes done with regard to revaluation
*          - The last parameter for LIMIT.CURR.CONV is null now.
*          - since LIMIT.RATE.REVAL routine will take care of the same.
*
*------------------------------------------------------------------
*
$INSERT I_COMMON
$INSERT I_EQUATE
*
*------------------------------------------------------------------------
*
* EN_10001552 - deleted the code which took care of revaluation.
      IF PCCY.LIST THEN
         YNO.OF.ORIG.CCY = COUNT(PCCY.LIST,SM)+1
         FOR X = 1 TO YNO.OF.ORIG.CCY
            PFROM.CCY = PCCY.LIST<1,1,X> ; PTO.CCY = PLIM.CCY<1> ; 
            PFROM.AMT = PAMT.LIST<1,1,X> ; PTO.AMT = "" ; YRET.CDE = ""
            IF PFROM.CCY = PTO.CCY THEN
               PTO.AMT = PFROM.AMT
            END ELSE
               CALL LIMIT.CURR.CONV (PFROM.CCY, PFROM.AMT, PTO.CCY,
                  PTO.AMT,'')
            END
            PREVAL.TOTAL += PTO.AMT
*
* Check if movement currency is equal to currency being processed.
* If it is add the movement amount and recalculate the equivalent:
            LOCATE PFROM.CCY IN PMOVE.CCY<1,1,1> SETTING YLOC ELSE
               YLOC = 0 ; PTXN.TOTAL += PTO.AMT
            END
            IF YLOC THEN
               PAMT.LIST<1,1,X> = PAMT.LIST<1,1,X> + PMOVE.AMT<1,1,YLOC>
               PMOVE.CCY = DELETE(PMOVE.CCY,1,1,YLOC)
               PMOVE.AMT = DELETE(PMOVE.AMT,1,1,YLOC)
               PFROM.CCY = PCCY.LIST<1,1,X> ; PTO.CCY = PLIM.CCY<1> ; 
               PFROM.AMT = PAMT.LIST<1,1,X> ; PTO.AMT = "" ; YRET.CDE = ""
               IF PFROM.CCY = PTO.CCY THEN
                  PTO.AMT = PFROM.AMT
               END ELSE
                  CALL LIMIT.CURR.CONV (PFROM.CCY, PFROM.AMT, PTO.CCY,
                     PTO.AMT,'')         ; * EN_10001552s/e
               END
               PTXN.TOTAL += PTO.AMT
            END
         NEXT X
      END
*
*------------------------------------------------------------------------
*
* Now deal with any currency movements that were not in the original list
      IF PMOVE.CCY THEN
         YNO.OF.NEW.CCY = COUNT(PMOVE.CCY,SM)+1
         FOR X = 1 TO YNO.OF.NEW.CCY
            IF PMOVE.AMT<1,1,X> THEN
               PCCY.LIST = INSERT(PCCY.LIST,1,1,-1,PMOVE.CCY<1,1,X>)
               PAMT.LIST = INSERT(PAMT.LIST,1,1,-1,PMOVE.AMT<1,1,X>)
               PFROM.CCY = PMOVE.CCY<1,1,X> ; PTO.CCY = PLIM.CCY<1> ; 
               PFROM.AMT = PMOVE.AMT<1,1,X> ; PTO.AMT = "" ; YRET.CDE = ""
               IF PFROM.CCY = PTO.CCY THEN
                  PTO.AMT = PFROM.AMT
               END ELSE
                  CALL LIMIT.CURR.CONV (PFROM.CCY, PFROM.AMT, PTO.CCY,
                     PTO.AMT,'')         ; * EN_10001552s/e
               END
               PTXN.TOTAL += PTO.AMT
            END
         NEXT X
      END
*
      RETURN                             ; * end of pgm
*
*************************************************************************
   END
