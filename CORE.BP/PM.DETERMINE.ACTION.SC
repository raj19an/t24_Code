*-----------------------------------------------------------------------------
* <Rating>80</Rating>
*-----------------------------------------------------------------------------
* Version 7 02/06/00  GLOBUS Release No. 200508 29/07/05
* Version 11.2.LU released on 12/08/91
*
*=======================================================================
      SUBROUTINE PM.DETERMINE.ACTION.SC(REC.STAT,ACTION,READ.CODE,RETURN.CODE)
*=======================================================================
*
*                  AUTHOR : R.CHANDRASEKARAN
*                  DATE   : 20 FEB 87
*                  VERSION: 1
*         THIS SUBROUTINE WILL DECIDE THE ACTION TO BE PERFORMED
*         ON "ACTIVITY" AND "POSITION" DEPENDING ON "FUNCTION"
*         AND RECORD STATUS
*         THE ACTION CODES ARE 'A' FOR AMENDING THE DEAL
*                              'D' FOR DELETING THE DEAL
*                              'N' FOR NEW DEAL
*                              'S' FOR SKIPPING THE PROCESS
*
*
*         INPUT PARAMETERS:
*                         REC.STAT i,e record status in R.NEW
*         OUTPUT PARAMETERS:
*                         ACTION CODE
*                         FLAG FOR READ.CODE (1 OR 2)
*                         RETURN CODE
*         NOTE THAT THE "FUNCTION" VALUE IS TAKEN FROM I_COMMON
*=======================================================================
*
* 19/09/02 - EN_10001174
*            Conversion of error messages to error codes.
*
* 04/07/05 - CI_10031853
*            PTA and PDPC not generated for SEC.TRADE created in INAU
*            thru SEC.OPEN.ORDER appln. The ACTION was not set to 'N'
*            as the REC.STAT in R.NEW was CHLD instead of CNAU. This
*            is because of TXN.MANAGEMENT changes.
*=======================================================================

$INSERT I_COMMON
$INSERT I_EQUATE
*$INSERT I_F.FOREIGN.EXCHANGE
$INSERT I_F.FOREX
*======================================================================
      ACTION = ''
      RETURN.CODE = 0
      READ.CODE = 1
      GOSUB VALIDATE.INPUT
      IF RETURN.CODE NE 0 THEN RETURN
      GOSUB DETERMINE.ACTION
      IF ACTION = 'D' THEN GOSUB UPDATE.DPC.REF:
      RETURN
*
*-----------------------------------------------------------------------
VALIDATE.INPUT:*Validation of function, record status and ID.NEW
*----------------------------------------------------------------------
      IF V$FUNCTION = 'A' OR V$FUNCTION = 'I' OR V$FUNCTION = 'T' OR V$FUNCTION = 'R' OR V$FUNCTION = 'D' OR V$FUNCTION = 'C' THEN
         NULL
      END ELSE
         RETURN.CODE = 11
         ETEXT = 'PM.RTN.INCORRECT.FUNCTION.POSITION.UPDATE':FM:V$FUNCTION
         RETURN
      END

      FUNC = REC.STAT[1,1]
      IF FUNC = 'I' OR FUNC = 'T' OR FUNC = 'R' OR FUNC = 'C' OR FUNC = '' OR FUNC = 'V' THEN
         NULL
      END ELSE
         ETEXT = 'PM.RTN.INVALID.REC.STATUS.POSN.UPD':FM: REC.STAT
         RETURN.CODE = 12
      END

      V$STATUS = REC.STAT[2,3]
      IF V$STATUS = 'NAU' OR V$STATUS = 'NAO' OR V$STATUS = '' OR V$STATUS = 'EVE' OR V$STATUS = 'HLD' THEN
         NULL
      END ELSE
         ETEXT = 'PM.RTN.INVALID.REC.STATUS.POSN.UPD':FM: REC.STAT
         RETURN.CODE = 12
      END

      IF ID.NEW='' OR ID.NEW= ' ' THEN
         RETURN.CODE = 13
         ETEXT ='PM.RTN.DEAL.ID.NOT.SET'
         RETURN
      END
*
*-----------------------------------------------------------------------
DETERMINE.ACTION:*Action to be performed on activity and position file
*-----------------------------------------------------------------------
      BEGIN CASE
         CASE V$FUNCTION = 'I' OR V$FUNCTION='C' OR V$FUNCTION = 'T'
            IF R.NEW.LAST(1) = '' AND ID.OLD = '' THEN
               ACTION = 'N'
               RETURN
            END

            IF ID.NEW.LAST = '' AND ID.OLD = '' THEN
               IF V$STATUS = 'NAU' OR V$STATUS = 'HLD' OR V$STATUS = '' THEN
                  ACTION = 'N'
                  RETURN
               END
            END
            IF (ID.NEW.LAST NE '') OR (ID.OLD NE '') THEN
               ACTION = 'A'
               RETURN
            END
         CASE V$FUNCTION = 'R'
            ACTION = 'D'
            RETURN
         CASE V$FUNCTION = 'A'
            ACTION = 'S'
            RETURN
         CASE V$FUNCTION = 'D'
            IF REC.STAT = 'RNAU' THEN
               ACTION = 'A'
               RETURN
            END
            IF ID.OLD NE '' THEN
               READ.CODE=2
               ACTION='A'
               RETURN
            END ELSE
               ACTION='D'
               RETURN
            END
         CASE OTHERWISE
            RETURN.CODE = 14
            ETEXT = 'PM.RTN.INVALID.REC.STATUS.OR.FUNCT.FOR.POS.UPDATE':FM:REC.STAT:VM:V$FUNCTION
      END CASE
      RETURN

*********************************************************************

UPDATE.DPC.REF:
   END
