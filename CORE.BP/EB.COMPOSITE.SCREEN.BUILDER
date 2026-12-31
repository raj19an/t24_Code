*-----------------------------------------------------------------------------
* <Rating>-85</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.COMPOSITE.SCREEN.BUILDER(THE.REQUEST, THE.RESPONSE, RESPONSE.TYPE, STYLE.SHEET)
*==================================================================
* This utility routine handles the request from the Composite Screen
* Builder in toolbox.  It validates the ID given by the user and returns
* all information need for the wizard to build it's stages such as the
* languages defined in T24.
*==================================================================
* Modification History:
*
* 03/11/06 -   GLOBUS_EN_10003110
*              When the ID is validated a new tag will be sent that will
*              indicate that the Composite Screen Builder should enable the
*              'No Frames' checkbox.  This will be used to populate the new
*              ATTIBUTES field on EB.COMPOSITE.SCREEN with NO.FRAMES or
*              blank.
*              
*==================================================================
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.EB.COMPOSITE.SCREEN
$INSERT I_F.LANGUAGE
*==================================================================

      GOSUB INITIALISE
      GOSUB PARSE.MESSAGE
      GOSUB PROCESS.MESSAGE

      RETURN
*==================================================================
INITIALISE:

      OPERATION = ''
      COMPOSITE.SCREEN.ID = ''
      ETEXT = ''

      RETURN
*==================================================================
PROCESS.MESSAGE:

      BEGIN CASE
         CASE OPERATION = 'VALIDATE.ID'
            GOSUB VALIDATE.ID
         CASE 1
            ETEXT = 'Un-Recognised Operation, Can Not Continue'
            RETURN
      END CASE
*==================================================================
PARSE.MESSAGE:

      CALL OS.GET.TAG.VALUE(THE.REQUEST, "<OP>", OPERATION)
      CALL OS.GET.TAG.VALUE(THE.REQUEST, "<CS.ID>", COMPOSITE.SCREEN.ID )

      RETURN
*==================================================================
VALIDATE.ID:

*CHECK SCREEN IS NOT ON LIVE FILE
      EB.COMPOSITE.SCREEN.FN = 'F.EB.COMPOSITE.SCREEN'
      F.EB.COMPOSITE.SCREEN = ''
      R.DATA = ''
      F.READ.ERROR = ''

      CALL OPF(EB.COMPOSITE.SCREEN.FN,F.EB.COMPOSITE.SCREEN)
      CALL F.READ(EB.COMPOSITE.SCREEN.FN, COMPOSITE.SCREEN.ID, R.DATA, F.EB.COMPOSITE.SCREEN, F.READ.ERROR)

      IF ETEXT THEN
         RETURN
      END

      IF R.DATA THEN
         ETEXT = 'EB-REC.ALREADY.EXISTS'
         RETURN
      END

*CHECK SCREEN IS NOT ON UNAUTHORISED FILE
      EB.COMPOSITE.SCREEN.FN = 'F.EB.COMPOSITE.SCREEN$NAU'
      F.EB.COMPOSITE.SCREEN = ''
      R.DATA = ''
      F.READ.ERROR = ''

      CALL OPF(EB.COMPOSITE.SCREEN.FN,F.EB.COMPOSITE.SCREEN)
      CALL F.READ(EB.COMPOSITE.SCREEN.FN, COMPOSITE.SCREEN.ID, R.DATA, F.EB.COMPOSITE.SCREEN, F.READ.ERROR)

      IF ETEXT THEN
         RETURN
      END

      IF R.DATA THEN
         ETEXT = 'EB-REC.ALREADY.EXISTS'
         RETURN
      END

      GOSUB GET.SYSTEM.LANGS
      
      * GLOBUS_EN_1000310 s
      ENABLE.SCREEN.ATTRIBUTES = '<enableCSAttributes>TRUE</enableCSAttributes>'

      THE.RESPONSE = '<CSBUILDER>':SYS.LANGS : ENABLE.SCREEN.ATTRIBUTES :'</CSBUILDER>'
      * GLOBUS_EN_1000310 e

      RETURN
*==================================================================
GET.SYSTEM.LANGS:
*Get the Languages set-up in the system

      R.LANGS = ''
      FN.LANGUAGE = 'F.LANGUAGE'
      F.LANGUAGE = ''
      THE.LANGS = ''
      SYS.LANGS = ''

      CALL OPF(FN.LANGUAGE,F.LANGUAGE)

      CALL EB.READLIST("SELECT ": FN.LANGUAGE,LANG.IDS, ID.LIST ,NO.RECS ,RET.CODE)

      LOOP
         READNEXT CURR.ID FROM LANG.IDS ELSE 
            CURR.ID = ''
         END

      UNTIL CURR.ID = ''

         READ R.LANGS FROM F.LANGUAGE, CURR.ID ELSE 
            R.LANGS = ''
         END

         LAN.MNE = R.LANGS<EB.LAN.MNEMONIC>
         LAN.DESC = R.LANGS<EB.LAN.DESCRIPTION>

         THE.LANGS := '<LNG><LC>':CURR.ID:'</LC><DESC>':LAN.DESC:'</DESC></LNG>'
      REPEAT

      SYS.LANGS = '<LNGS>':THE.LANGS:'</LNGS>'

      RETURN
