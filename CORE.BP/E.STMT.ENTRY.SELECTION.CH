* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-4</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.STMT.ENTRY.SELECTION.CH
*
************************************************************
*
*    SUBROUTINE TO CONSTRUCT ENQUIRY SELECTION PARAMETERS
*    RICHARD LESZCZYNSKI 9 APRIL 1999
************************************************************
*
$INSERT I_COMMON
$INSERT I_ENQUIRY.COMMON
* $INSERT I_EQUATE
* $INSERT I_F.SEC.ACC.MASTER
* $INSERT I_F.LIQD.POSITION
* $INSERT I_F.LIQD.TRADE
* $INSERT I_F.ASSET.TYPE
* $INSERT I_F.SUB.ASSET.TYPE
* $INSERT I_F.SECURITY.MASTER
* $INSERT I_F.SC.POS.ASSET
*
      BEGIN CASE
         CASE O.DATA[1,3] = 'IC1'
            O.DATA ='STMT.ACCT.CH S ':O.DATA
         CASE O.DATA[1,3] = 'IC2'
            O.DATA ='STMT.ACCT.CR S ':O.DATA
         CASE O.DATA[1,3] = 'IC3'
            O.DATA ='STMT.ACCT.CR2 S ':O.DATA
         CASE O.DATA[1,3] = 'IC4'
            O.DATA ='STMT.ACCT.DR S ':O.DATA
         CASE O.DATA[1,3] = 'IC5'
            O.DATA ='STMT.ACCT.DR2 S ':O.DATA
         CASE O.DATA[1,2] = 'FX'
            O.DATA ='FOREX S ':O.DATA
         CASE O.DATA[1,2] = 'FT'
            O.DATA ='FUNDS.TRANSFER S ':O.DATA
         CASE O.DATA[1,2] = 'MM'
            O.DATA = 'MM.MONEY.MARKET S ':O.DATA
         CASE O.DATA[1,2] = 'DC'
            O.DATA ='DATA.CAPTURE S ':O.DATA
*
         CASE O.DATA[1,2] = 'LD'
            O.DATA = 'LD.LOANS.AND.DEPOSITS S ':O.DATA
         CASE O.DATA[1,2] = 'FR'
            O.DATA ='FRA.DEAL S ':O.DATA
         CASE O.DATA[1,2] = 'FD'
            O.DATA ='FD.FID.ORDER S ':FIELD(O.DATA,";",1)
         CASE O.DATA[1,2] = 'MD'
            O.DATA ='MD.DEAL S ':O.DATA
         CASE O.DATA[1,2] = 'TF' AND LEN(O.DATA) = 12
            O.DATA = 'LETTER.OF.CREDIT S ':O.DATA
         CASE O.DATA[1,2] = 'TF' AND LEN(O.DATA) > 12
            O.DATA = 'DRAWINGS S ':O.DATA
         CASE O.DATA[1,6] = 'SECTSC'
            O.DATA ='SECURITY.TRANSFER S ':O.DATA
         CASE O.DATA[1,6] = 'SCTRSC'
            O.DATA ='SEC.TRADE S ':O.DATA
         CASE O.DATA[1,6] = 'DIARSC'
            O.DATA ='DIARY S ' :FIELD(O.DATA,".",1)
*         CASE O.DATA[1,2] = ''
*            O.DATA =' S ':O.DATA
*
*         CASE 1
*            O.DATA = 'DRAWINGS S ':O.DATA
      END CASE
      RETURN
   END
