*-----------------------------------------------------------------------------
* <Rating>89</Rating>
*-----------------------------------------------------------------------------
* Version n dd/mm/yy  GLOBUS Release No. 200511 31/10/05
* Globus.release Gxx.xx.xx. dd/mm/yy : G14.0.00 01/05/2003

      SUBROUTINE E.AM.EXP.BUILD(R.AM.EXP)


!-----------------------------------------------------------------------!
!                                                                       !
! 	Date of Written	: 01/05/03                                    !
! 	Author         	: AM - Team, Chennai                          !
!         Release   	: G14.0.00                                    !
!                                                                       !
! Enquiry Routine to display Economic exposure                          !
!                                                                       !
! Modifications :-                                                      !
! ________________                                                      !
! dd/mm/yy - Comment                                                    !
!                                                                       !
!  25/08/05 - EN_10002645                                               !
!             Exposure calculation for Institutional constraints        !
!-----------------------------------------------------------------------!


$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_AM.EXPOSURE

      GOSUB GET.SEL.PARAMS

      R.AM.EXP = ''
      CALL AM.EXP.BUILD(SAM.LIST,EXTRACT.DATE,R.AM.EXPOSURE,"")        ; * EN_10002645 S/E
      VM.CNT = DCOUNT(R.AM.EXPOSURE<AM.EXP.CPT>,VM)
      FM.CNT = DCOUNT(R.AM.EXPOSURE,FM)
      FOR I = 1 TO VM.CNT

         TMP.ARR = ''
         FOR J = 1 TO FM.CNT
            IF TMP.ARR THEN
               TMP.ARR := VM:R.AM.EXPOSURE<J,I>
            END
            ELSE
               TMP.ARR = R.AM.EXPOSURE<J,I>
            END
         NEXT J
         IF R.AM.EXP THEN
            R.AM.EXP := FM:TMP.ARR
         END
         ELSE
            R.AM.EXP = TMP.ARR
         END
      NEXT I

      DUMMY(1) = R.AM.EXP
      R.AM.EXP = R.AM.EXPOSURE<AM.EXP.CPT>
      R.AM.EXP = RAISE(R.AM.EXP)
      RETURN



*~~~~~~~~~~~~~~~~~~~~~
GET.SEL.PARAMS:
*~~~~~~~~~~~~~~~~~~~~~
      SAM.LIST = ''
      EXTRACT.DATE = ''

      LOCATE 'EXTRACT.DATE' IN D.FIELDS<1> SETTING ELEMENT.FOUND
      THEN
         EXTRACT.DATE = D.RANGE.AND.VALUE<ELEMENT.FOUND>
      END
      ELSE
         EXTRACT.DATE = TODAY
      END

      TOT.PORT = DCOUNT(D.FIELDS,FM)
      FOUND.POS = 0
      LOOP

         LOCATE 'SAM.NO' IN D.FIELDS<FOUND.POS+1> SETTING FOUND.POS THEN
            SAM.LIST<-1> = D.RANGE.AND.VALUE<FOUND.POS>
         END ELSE FOUND.POS = -1
      UNTIL FOUND.POS = -1
      REPEAT

      RETURN


   END
