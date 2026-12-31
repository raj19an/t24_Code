* Version 1 13/04/00  GLOBUS Release No. G14.0.00 03/07/03
*-----------------------------------------------------------------------------
* <Rating>-415</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.MODEL.BUILD(ROOT.NODE.ID)

*** <region name= Program Description>
*** <desc> </desc>
*-----------------------------------------------------------------------------
* Mutli-threaded Close of Business routine
*
* Perform the transaction/contract processing in this routine. All files & standard
* variables should be setup in AM.MODEL.BUILD.LOAD and passed using the named common I_AM.MODEL.BUILD.COMMON
*-----------------------------------------------------------------------------
*** </region>

*** <region name= Modification History>
*** <desc>Modification History </desc>
* Modification History:
*
* 17/08/07 - BG_100014942
*            Proposed nominal is incorrectly calculated for PERCENTAGE type model.
*            Default AMEND.ACTION and AMEND.PROP.NOM to ACTION and PROPOSED.NOMINAL
*
* 23/08/07 - BG_100015007
*            Problem in build sell proposals to completely get rid off
*            the security from the virtual portfolio.
*
* 27/08/07 - BG_100015036
*            Amount not converted due to missing current market.
*
* 30/08/07 - BG_100015076
*            Include open orders in the proposal.
*
* 04/09/07 - EN_10003489
*            AM.MODEL.PORT.REBUILD is now an H type file so we write to $NAU
*
* 14/09/07 - BG_10003504
*            Rounding nominal routine call fails
*
* 19/09/07 - BG_100015221
*            Open orders not updated in AM.MODEL.PORT.REBUILD
*
* 27/09/2007 - EN_10003513
*              Allow back valuation (get holding from AM.VEX.MM)
*              Sell off all holdings that are no longer required.
*              Use AMEND.PRICE and AMEND.RATE fields from the model.
*              Use model status from I_AM.DYNAMIC.MODEL.COMMON
*              CALC.NO.NOMINAL was checking wrong record for current nominal.
*
* 11/12/07 - BG_100016240 - aleggett@temenos.com
*            NOMINAL.VALUE field introduced.  Acts as multiplier for underlying
*            nominal values (percentage model only).  Additionally, don't create
*            weighting information if this is a nominal model.
*
* 13/02/08 - BG_100017098 - aleggett@temenos.com
*            Recommended nominal to be displayed without rounding to trading units.
*            Amend nominal to be defaulted to nearest trading unit.
*            Display recommended nominal even when within tolerance levels.
*            If within tolerance levels, set amend nominal to zero.
*
*
* 19/02/08 - CI_10053743
*            No sell recommendations for security not referenced in the model.
*
* 11/03/08 - BG_100017599
*            There is mismatch in AC key after day02 cob in 200712.004
*
* 01/04/08 - CI_10054504
*            NOMINAL.VALUE field functionallity moved to NOMINAL field.
*
* 17/04/08 - BG_100018146 - aleggett@temenos.com
*            NOMINAL should be rounded to trading units after taking multiplier
*            from parent node(s) into account in case this figure is less than 1.
*
* 09/12/08 - CI_10059348 - aleggett@temenos.com
*            Nominal rounding to trading units should not be carried out if
*            AM.PARAMETER<DynModNomType> is Non-Trading unit.
*
* 07/08/09 - CI_10065292
*            Whether rounded to trading units or not, the nominal amounts MUST
*            be rounded to 6 decimal places or all sorts of problems will occur.
***********************************************************************************
*** </region>

*** <region name= Inserts>
*** <desc>File Inserts and common variable inserts </desc>
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_AM.MODEL.BUILD.COMMON
$INSERT I_F.AM.DYNAMIC.MODEL
$INSERT I_F.AM.MODEL.PORT.REBUILD
$INSERT I_F.SECURITY.MASTER
$INSERT I_F.SECURITY.POSITION
$INSERT I_DAS.SECURITY.POSITION
$INSERT I_F.AM.PRICE.SET
$INSERT I_AM.DYNAMIC.MODEL.COMMON
$INSERT I_F.AM.VEH
$INSERT I_DAS.COMMON
$INSERT I_F.AM.PARAMETER
*-----------------------------------------------------------------------------
*** </region>

*** <region name= Main Section>
*** <desc>Main Section of the program </desc>

      GOSUB INITIALISE          ;*Initialise local variables used in the code
      IF MODEL.STATUS EQ amDynamicModelStatusActive THEN
         GOSUB DELETE.EXISTING.RECORDS   ;* Remove existing $NAU records for this portfolio
         IF VALIDITY.DATE LT TODAY THEN
            GOSUB READ.HISTORIC.HOLDING
         END ELSE
            GOSUB READ.CURRENT.HOLDING  ;* Build a table of current holdings
         END
         GOSUB BUILD.PROPOSALS ;*Build buy and sell proposals in case of deviation
         GOSUB DELETE.WRK.FILE ;*Delete AM.DYNAMIC.MODEL.WRK
      END

      RETURN

*-----------------------------------------------------------------------------
*** </region>

*** <region name= INITIALISE>
INITIALISE:
*** <desc>Initialise local variables used in the code </desc>

      R.AM.DYNAMIC.NODE.NAME = ''
      R.AM.DYNAMIC.MODE = ''
      YERR = ''
      CALL F.READ(FN.AM.DYNAMIC.MODEL,ROOT.NODE.ID,R.AM.DYNAMIC.MODEL,F.AM.DYNAMIC.MODEL,YERR)

      PORTFOLIO.ID = R.AM.DYNAMIC.MODEL<AM.DYN.PORTFOLIO.ID>
      PORTFOLIO.VALUE = R.AM.DYNAMIC.MODEL<AM.DYN.PORTFOLIO.VALUE>
      REF.CCY = R.AM.DYNAMIC.MODEL<AM.DYN.REFERENCE.CCY>
      NODE.TYPE = R.AM.DYNAMIC.MODEL<AM.DYN.VALUE.TYPE>
      VALIDITY.DATE = ROOT.NODE.ID[LEN(ROOT.NODE.ID)-7,8]     ;* Extract the date part
      VALIDITY.MONTH = VALIDITY.DATE[5,2]
      MODEL.STATUS = R.AM.DYNAMIC.MODEL<AM.DYN.MODEL.STATUS>
      ROOT.NODE.NAME = FIELD(ROOT.NODE.ID,'*',1)

      REQUIRED.HOLDNG = ''
      CURRENT.HOLDING = ''
      MEMBER.WEIGHT = ''
      NO.NOMINALS = 0
      ROUNDED.NOMINALS = 0

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= BUILD.PROPOSALS>
BUILD.PROPOSALS:
*** <desc>Flatten AM.DYNAMIC.MODEL structure and find out relative and absolute weight for each security </desc>
*** <desc> and build proposals </desc>

      NODE.COUNT = 1
      NODE.LIST = ROOT.NODE.NAME
      NODE.NOMVAL.LIST = 1
      FOR NODE.POS = 1 TO NODE.COUNT      ;* traverse tree
         NODE.NAME = NODE.LIST<NODE.POS>
         NODE.NOMVAL = NODE.NOMVAL.LIST<NODE.POS>
         R.AM.DYNAMIC.MODEL = ''
         YERR = ''
         GOSUB READ.MODEL      ;*Read AM.DYNAMIC.MODEL
         SEGMENT.POS = 0
         SEGMENT.MEMBER.LIST = R.AM.DYNAMIC.MODEL<AM.DYN.SEGMENT.LABEL>
         CONVERT VM TO FM IN SEGMENT.MEMBER.LIST
         LOOP
            REMOVE SEGMENT.MEMBER FROM SEGMENT.MEMBER.LIST SETTING SEGMENT.FOUND
         WHILE SEGMENT.MEMBER
            SEGMENT.POS += 1
            ASSET.TYPES = R.AM.DYNAMIC.MODEL<AM.DYN.ASSET.TYPE,SEGMENT.POS>
            CONVERT SM TO FM IN ASSET.TYPES
            MEMBER.POS = 0
            LOOP
               REMOVE NODE.MEMBER FROM ASSET.TYPES SETTING FOUND
            WHILE NODE.MEMBER
               MEMBER.POS += 1
               GOSUB PROCESS.NODE.MEMBER
            REPEAT
         REPEAT
      NEXT NODE.POS

      GOSUB SELL.UNWANTED.SECURITIES

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= PROCESS.NODE.MEMBER>
PROCESS.NODE.MEMBER:
***

      IF NODE.MEMBER EQ 'Security' THEN
         GOSUB UPDATE.REQ.HOLDING        ;*Build the required holding as per model
      END

      IF NODE.MEMBER EQ 'Node' THEN       ;* the tree goes further down
         CHILD.NODE = R.AM.DYNAMIC.MODEL<AM.DYN.CHILD.NODE,SEGMENT.POS,MEMBER.POS>         ;* traverse further down
         NODE.LIST<-1> = CHILD.NODE
         NODE.COUNT += 1

         IF NODE.TYPE = 'Percentage' THEN
            GOSUB STORE.ABS.WEIGHT      ;*Store the absolute weight of each member as the tree is traversed
         END ELSE
            GOSUB STORE.MULTIPLIER
         END
      END

      RETURN

*-----------------------------------------------------------------------------
*** </region>

*** <region name= READ.HISTORIC.HOLDING>
READ.HISTORIC.HOLDING:
***

      SC.VEH.PORT.DATE.CON.ID = PORTFOLIO.ID:'.':VALIDITY.DATE
      CALL F.READ(FN.SC.VEH.PORT.DATE.CON,SC.VEH.PORT.DATE.CON.ID,R.SC.VEH.PORT.DATE.CON,F.SC.VEH.PORT.DATE.CON,ERR)

      GOSUB GET.VEH.FILE        ;* Gets the AM.VEH.MM file (where MM is month number) into F.AM.VEH

      LOOP
         REMOVE AM.VEH.ID FROM R.SC.VEH.PORT.DATE.CON SETTING SP.FOUND
      WHILE AM.VEH.ID :SP.FOUND
         R.AM.VEH = ''
         CALL F.READ(FN.AM.VEH, AM.VEH.ID, R.AM.VEH, F.AM.VEH, ERR)
         IF R.AM.VEH<AM.VEH.APPLICATION> EQ 'SC' THEN        ;* If security instrument.
            SECURITY.NO = R.AM.VEH<AM.VEH.SECURITY.NO>
            QUANTITY = R.AM.VEH<AM.VEH.NO.NOMINAL>          ;* Quantity held on historic date.
            GOSUB STORE.HISTORIC.HOLDING
         END
      REPEAT

      RETURN

*-----------------------------------------------------------------------------
*** </region>

*** <region name= STORE.HISTORIC.HOLDING>
*** <desc>Store historic holding within list of current holdings</desc>
STORE.HISTORIC.HOLDING:
***
      LOCATE SECURITY.NO IN CURRENT.HOLDING<1,1> SETTING SEC.FOUND THEN
         CURRENT.HOLDING<2,SEC.FOUND> += QUANTITY
      END ELSE
         CURRENT.HOLDING<1,-1> = SECURITY.NO
         IF QUANTITY THEN
            CURRENT.HOLDING<2,-1> = QUANTITY
         END ELSE
            CURRENT.HOLDING<2,-1> = '0'
         END
      END

      RETURN

*-----------------------------------------------------------------------------
*** </region>

*** <region name= READ.CURRENT.HOLDING>
READ.CURRENT.HOLDING:
*** <desc> Get current holding information from SECURITY.POSITION </desc>

      CURRENT.HOLDING = ''
      DAS.LIST = dasSecurityPositionSecurityAccount
      DAS.FILE.NAME = 'SECURITY.POSITION'
      DAS.ARGS = PORTFOLIO.ID
      TABLE.SUFFIX = ''
      GOSUB DAS.INTERFACE       ;*Interface to DAS to execute query

      LOOP
         REMOVE SP.ID FROM DAS.LIST SETTING SP.FOUND
      WHILE SP.ID
         R.SECURITY.POSITION = ''
         YERR = ''
         CALL F.READ(FN.SECURITY.POSITION,SP.ID,R.SECURITY.POSITION,F.SECURITY.POSITION,YERR)
         LOCATE SP.ID IN CURRENT.HOLDING<1,1> SETTING SEC.FOUND THEN
            CURRENT.HOLDING<2,SEC.FOUND> += R.SECURITY.POSITION<SC.SCP.CLOSING.BAL.NO.NOM>
            CURRENT.HOLDING<3,SEC.FOUND> += R.SECURITY.POSITION<SC.SCP.NET.OPEN.ORD.POS>
         END
         ELSE
            CURRENT.HOLDING<1,-1> = R.SECURITY.POSITION<SC.SCP.SECURITY.NUMBER>
            IF R.SECURITY.POSITION<SC.SCP.CLOSING.BAL.NO.NOM> THEN
               CURRENT.HOLDING<2,-1> = R.SECURITY.POSITION<SC.SCP.CLOSING.BAL.NO.NOM>
            END
            ELSE
               CURRENT.HOLDING<2,-1> = '0'
            END

            IF R.SECURITY.POSITION<SC.SCP.NET.OPEN.ORD.POS> THEN
               CURRENT.HOLDING<3,-1> = R.SECURITY.POSITION<SC.SCP.NET.OPEN.ORD.POS>
            END
            ELSE
               CURRENT.HOLDING<3,-1> = '0'
            END
         END
      REPEAT

      RETURN

*-----------------------------------------------------------------------------
*** </region>

*** <region name= DAS.INTERFACE>
DAS.INTERFACE:
*** <desc>Interface to DAS to execute query </desc>

      CALL DAS(DAS.FILE.NAME,DAS.LIST,DAS.ARGS,TABLE.SUFFIX)

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= UPD.REQ.HOLDING>
UPDATE.REQ.HOLDING:
*** <desc>Build buy and sell proposals</desc>

      SECURITY.CODE = R.AM.DYNAMIC.MODEL<AM.DYN.SECURITY,SEGMENT.POS,MEMBER.POS>
*     NOMINAL.REQ = R.AM.DYNAMIC.MODEL<AM.DYN.NOMINAL,SEGMENT.POS,MEMBER.POS>

      GOSUB READ.AM.PORT.MODEL.RBLD       ;*Read AM.PORT.MODEL.REBUILD

      R.AM.MODEL.PORT.REBUILD<AM.MPR.SECURITY.NO> = SECURITY.CODE
      R.AM.MODEL.PORT.REBUILD<AM.MPR.SECURITY.ACCOUNT> = PORTFOLIO.ID
      R.AM.MODEL.PORT.REBUILD<AM.MPR.ROOT.NODE.ID> = ROOT.NODE.NAME
      R.AM.MODEL.PORT.REBUILD<AM.MPR.CHILD.NODE.ID> = NODE.NAME
      R.AM.MODEL.PORT.REBUILD<AM.MPR.VALIDITY.DATE> = VALIDITY.DATE
      R.AM.MODEL.PORT.REBUILD<AM.MPR.SEGMENT.MEMBER> = SEGMENT.MEMBER

      GOSUB GET.PRICE.AND.RATE  ;*Get the market price of security and fx rate of security currency and portfolio reference currency

      R.AM.MODEL.PORT.REBUILD<AM.MPR.SECURITY.CCY> = PRICE.CCY

      R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL> = 0
      R.AM.MODEL.PORT.REBUILD<AM.MPR.OPEN.ORDERS> = 0
      LOCATE SECURITY.CODE IN CURRENT.HOLDING<1,1> SETTING SEC.FOUND THEN
         R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL> = CURRENT.HOLDING<2,SEC.FOUND>
         R.AM.MODEL.PORT.REBUILD<AM.MPR.OPEN.ORDERS> = CURRENT.HOLDING<3,SEC.FOUND>
         CURRENT.HOLDING<4,SEC.FOUND> = 'Has Been Processed'
      END

      IF R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL> THEN
         NO.NOMINALS = R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL>
         GOSUB GET.MARKET.VALUE          ;* Get the market value of the security in ref ccy
         R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.VALUE> = MARKET.VALUE
      END

      IF NODE.TYPE EQ 'Nominal' THEN      ;*nominal is fixed

* Take the proposed nominal from the dynamic model
         PROPOSED.NOMINAL = R.AM.DYNAMIC.MODEL<AM.DYN.NOMINAL,SEGMENT.POS,MEMBER.POS>
* Multiply the proposed nominal by the nominal value multiplier for this node
         PROPOSED.NOMINAL = PROPOSED.NOMINAL * NODE.NOMVAL
         R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> = PROPOSED.NOMINAL
* Round the nominals if the multiplier is fractional or less than 1
         IF INT(NODE.NOMVAL) NE NODE.NOMVAL OR NODE.NOMVAL LT 1 THEN ; * BG_100018146 - S
            NO.NOMINALS = PROPOSED.NOMINAL
            GOSUB ROUND.NOMINALS
         END ELSE
            ROUNDED.NOMINALS = PROPOSED.NOMINAL
         END 
         REBAL = 1

      END ELSE

         NODE.WEIGHT = 100
         LOCATE NODE.NAME IN MEMBER.WEIGHT<1,1> SETTING FOUND THEN
            NODE.WEIGHT = MEMBER.WEIGHT<3,FOUND>
         END
         REL.MEMBER.WEIGHT = R.AM.DYNAMIC.MODEL<AM.DYN.PCT.AST.ALOC><1,SEGMENT.POS,MEMBER.POS>
         PARENT.NODE.WEIGHT = 100
         LOCATE NODE.NAME IN MEMBER.WEIGHT<1,1> SETTING ABS.WT.FOUND THEN
            PARENT.NODE.WEIGHT = MEMBER.WEIGHT<3,ABS.WT.FOUND>
         END

         ABS.MEMBER.WEIGHT = 0
         IF REL.MEMBER.WEIGHT AND PARENT.NODE.WEIGHT THEN
            ABS.MEMBER.WEIGHT = REL.MEMBER.WEIGHT * PARENT.NODE.WEIGHT / 100
         END

         IF NOT(REL.MEMBER.WEIGHT) THEN
            ABS.MEMBER.WEIGHT = 0       ;* If the relative weight is zero, make absolute weight also 0 to completely sell off the security position
         END

         IF NOT(ABS.MEMBER.WEIGHT) THEN
            REL.MEMBER.WEIGHT = 0       ;* If parent weight is zero, sell off the security completely.
         END

         GOSUB UPDATE.CURR.WEIGHTS       ;*Update current weights

         NO.NOMINALS = 0
         IF NOT(ABS.MEMBER.WEIGHT) OR NOT(REL.MEMBER.WEIGHT) THEN
            REBAL = 1         ;* sell off completely
         END
         ELSE
            GOSUB CALC.NO.NOMINALS      ;*Calculate no.of nominals to be bought for the given percentage
         END
         R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> = NO.NOMINALS
      END

* Show proposed nominal even if we aren't rebalancing - BG_100017098 S

      currentNominal = R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL> + R.AM.MODEL.PORT.REBUILD<AM.MPR.OPEN.ORDERS>

      R.AM.MODEL.PORT.REBUILD<AM.MPR.ACTION> = ''
      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> -= currentNominal          ;* BG_100010798 E
      IF R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> AND R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> GT 0 THEN
         R.AM.MODEL.PORT.REBUILD<AM.MPR.ACTION> = 'Buy'      ;* Requried nominals are short
      END
      IF R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> AND R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> LT 0 THEN
         R.AM.MODEL.PORT.REBUILD<AM.MPR.ACTION> = 'Sell'     ;* Sell the excess nominals
      END
      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> = ABS(R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL>)
      NO.NOMINALS = R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL>
      GOSUB GET.MARKET.VALUE    ;* Get the market value of the security in ref ccy
      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.VALUE> = MARKET.VALUE

* Lines removed - BG_100017098 S/E

      IF NODE.TYPE EQ 'Percentage' THEN
         GOSUB UPDATE.PROP.WEIGHTS       ;*Update relative and absolute weights of proposed
      END

* If proposed nominal's value exceeds tolerance levels, use the rounded nominal for the 'amend nominal',
* otherwise set it to zero.

      IF REBAL THEN   ;* BG_100017098 S
         AMEND.NOMINAL = ROUNDED.NOMINALS - currentNominal
         IF R.AM.PARAMETER<AM.PAR.DYN.MOD.NOM.TYPE> # 'Non Trading Unit' THEN
            AMEND.NOMINAL = INT(AMEND.NOMINAL)
         END
      END ELSE
         AMEND.NOMINAL = 0
      END

* Amend nominal may be zero even if proposed nominal is populated, as it is rounded to trading units, and is
* zero if the proposed nominal's value is within tolerance levels.

      BEGIN CASE
         CASE AMEND.NOMINAL GT 0
            AMEND.ACTION = 'Buy'
         CASE AMEND.NOMINAL LT 0
            AMEND.ACTION = 'Sell'
         CASE OTHERWISE
            AMEND.ACTION = ''
      END CASE

      R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.PROP.NOM> =  ABS(AMEND.NOMINAL)
      R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.ACTION> = AMEND.ACTION       ;* BG_100017098 E
      R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.RATE> = R.AM.DYNAMIC.MODEL<AM.DYN.AMEND.RATE,SEGMENT.POS,MEMBER.POS>

      GOSUB UPDATE.AUDIT.FIELDS ;* Update audit information

      R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL> = DROUND(R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL>,6)
      R.AM.MODEL.PORT.REBUILD<AM.MPR.OPEN.ORDERS> = DROUND(R.AM.MODEL.PORT.REBUILD<AM.MPR.OPEN.ORDERS>,6)
      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> = DROUND(R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL>,6)
      R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.PROP.NOM> = DROUND(R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.PROP.NOM>,6)

      CALL F.WRITE(FN.AM.MODEL.PORT.REBUILD$NAU,AMPR.ID,R.AM.MODEL.PORT.REBUILD)

      RETURN
*-----------------------------------------------------------------------------

*** </region>

*** <region name= STORE.ABS.WEIGHT>
STORE.ABS.WEIGHT:
*** <desc>Store the absolute weight of each member as the tree is traversed </desc>
*** <desc>if a security member could be assigned weight relative to the node it is attached </desc>
*** <desc>abosolute weight of the parent is requried to calculate the absolute weight of child.</desc>
*** Array structure ***
*** MEMBER<1> -> Node Id ***
*** MEMBER<2> -> Parent Node Id ***
*** MEMBER<3> -> Absolute weight of node. (Obtained by  multiplying absolute weight of node and its parent.***

      MEMBER.WEIGHT<1,-1> =  R.AM.DYNAMIC.MODEL<AM.DYN.CHILD.NODE,SEGMENT.POS,MEMBER.POS>   ;* Child Node
      MEMBER.WEIGHT<2,-1> = NODE.NAME     ;* Parent Node.
      LOCATE NODE.NAME IN MEMBER.WEIGHT<1,1> SETTING FOUND THEN
         PARENT.WEIGHT = MEMBER.WEIGHT<3,FOUND>    ;* Get the absolute weight of parent.
      END
      ELSE
         PARENT.WEIGHT = 100   ;* For Root nodes no parent.
      END

      MEMBER.WEIGHT<3,-1> = PARENT.WEIGHT * R.AM.DYNAMIC.MODEL<AM.DYN.PCT.AST.ALOC,SEGMENT.POS,MEMBER.POS> / 100

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= STORE.MULTIPLIER>
STORE.MULTIPLIER:
***

* Store the node multiplier as held on the parent node's NOMINAL.VALUE field
* multiplied by any inherited multiplication factor.

* Multiply the nominal value for the child node by the 'inherited' nominal
* value of the parent in order to store the actual multiplier.

      CHILD.NOMINAL.VALUE = R.AM.DYNAMIC.MODEL<AM.DYN.NOMINAL,SEGMENT.POS,MEMBER.POS>
      IF CHILD.NOMINAL.VALUE EQ '' THEN
         CHILD.NOMINAL.VALUE = 1
      END
      INHERITED.NODE.MULTIPLIER = NODE.NOMVAL
      CHILD.NODE.MULTIPLIER  =  CHILD.NOMINAL.VALUE * INHERITED.NODE.MULTIPLIER

      NODE.NOMVAL.LIST<-1> = CHILD.NODE.MULTIPLIER

* note that this 'CHILD.NODE.MULTIPLIER' is read in as NODE.NOMVAL for the node
* that it is stored against.

      RETURN

*-----------------------------------------------------------------------------
*** </region>

*** <region name= READ.AM.PORT.MODEL.RBLD>
READ.AM.PORT.MODEL.RBLD:
*** <desc>Read AM.PORT.MODEL.REBUILD </desc>

*... get exisiting live record... if applicable.
      AMPR.ID = ROOT.NODE.NAME:'*':NODE.NAME:'*':SECURITY.CODE:'*':VALIDITY.DATE
      R.AM.MODEL.PORT.REBUILD = ''
      YERR = ''
      RETRY = ""      ;* prompt the user after a lock
      CALL F.READU(FN.AM.MODEL.PORT.REBUILD, AMPR.ID,R.AM.MODEL.PORT.REBUILD,F.AM.MODEL.PORT.REBUILD,YERR,RETRY)

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= FX.CONVERSION>
FX.CONVERSION:
*** <desc> </desc>

      CCY.BUY = REF.CCY         ;* Reference ccy of root node
      CCY.SELL = PRICE.CCY      ;* Price ccy of the security

      IF CCY.BUY NE CCY.SELL THEN
         CALL EXCHRATE('1',CCY.BUY,BUY.AMT,CCY.SELL,SELL.AMT,'',FX.RATE,'','','')
      END
      ELSE
         IF BUY.AMT THEN
            SELL.AMT = BUY.AMT
         END
         ELSE
            BUY.AMT = SELL.AMT
         END
      END

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= GET.PRICE.AND.RATE>
GET.PRICE.AND.RATE:
*** <desc>Get the market price of security and fx rate of security currency and portfolio reference currency </desc>

      GOSUB GET.SECURITY.MASTER
      PRICE.CCY = R.SECURITY.MASTER<SC.SCM.PRICE.CURRENCY>

*... We use the AMEND.PRICE if present, then the REF.PRICE then the current price
*... from the security master record.
      MKT.PRICE = R.AM.DYNAMIC.MODEL<AM.DYN.AMEND.PRICE,SEGMENT.POS,MEMBER.POS>
      IF MKT.PRICE EQ '' THEN
         MKT.PRICE = R.AM.DYNAMIC.MODEL<AM.DYN.REF.PRICE,SEGMENT.POS,MEMBER.POS>
      END
      IF MKT.PRICE EQ '' THEN
         MKT.PRICE = R.SECURITY.MASTER<SC.SCM.LAST.PRICE>
      END

*... We use the AMEND.RATE if present then the REF.RATE if present then
*... the MODEL.RATE, lastly 1.
      FX.RATE = R.AM.DYNAMIC.MODEL<AM.DYN.AMEND.RATE,SEGMENT.POS,MEMBER.POS>
      IF FX.RATE EQ '' THEN
         FX.RATE = R.AM.DYNAMIC.MODEL<AM.DYN.REF.RATE,SEGMENT.POS,MEMBER.POS>
      END
      IF FX.RATE EQ '' THEN
         FX.RATE = R.AM.DYNAMIC.MODEL<AM.DYN.MODEL.RATE,SEGMENT.POS,MEMBER.POS>
      END
      IF FX.RATE EQ '' THEN
         FX.RATE = 1
      END

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= GET.MARKET.VALUE>
GET.MARKET.VALUE:
*** <desc>Get the market price of security and fx rate of security currency and portfolio reference currency </desc>
      TO.DATE = TODAY       ;* BG_100017599 - S
      MARKET.VALUE = ''
      CALL SC.CALC.CONSID(SECURITY.CODE,NO.NOMINALS,MKT.PRICE,TO.DATE,MARKET.VALUE,'','','') ;* BG_100017599 - E

      BUY.AMT = ''
      SELL.AMT = MARKET.VALUE
      GOSUB FX.CONVERSION       ;* Convert amount to reference ccy.
      MARKET.VALUE = BUY.AMT

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= CALC.NO.NOMINALS>
CALC.NO.NOMINALS:
*** <desc>Calculate no.of nominals to be bought/sell for the given percentage </desc>
      REBAL = 1

      NO.NOMINALS = 0

      IF R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL> THEN
         GOSUB CHECK.TOLERANCE ;*If current nominals exists check tolerance level
      END

* Always calculate proposed nominal, even if no rebalancing taking place - BG_100017098 S/E

      GROSS.AMT = ABS.MEMBER.WEIGHT * PORTFOLIO.VALUE / 100
      BUY.AMT = GROSS.AMT
      SELL.AMT = ''
      GOSUB FX.CONVERSION
      GROSS.AMT = SELL.AMT
      GOSUB CALC.UNIT.VALUE     ;* Calculate amount to buy a security.
      NO.NOMINALS = 0
      IF UNIT.VALUE THEN
         NO.NOMINALS = GROSS.AMT / UNIT.VALUE
      END

* If not rebalancing, set rounded nominals (used in AMEND.PROP.NOMINAL) to zero.

      ROUNDED.NOMINALS = 0      ;* BG_100017098 S
      IF REBAL THEN   ;* BG_100017098 E
         GOSUB ROUND.NOMINALS
      END

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= DELETE.WRK.FILE>
DELETE.WRK.FILE:
*** <desc>Delete AM.DYNAMIC.MODEL.WRK </desc>

      CALL F.DELETE(FN.AM.DYNAMIC.MODEL.WRK,ROOT.NODE.ID)

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= UPDATE.PROP.WEIGHTS>
UPDATE.PROP.WEIGHTS:
*** <desc>Update relative and absolute weights of proposed nominals </desc>

      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROP.ABS.WEIGHT> = 0
      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROP.REL.WEIGHT> = 0

      IF PORTFOLIO.VALUE THEN
         R.AM.MODEL.PORT.REBUILD<AM.MPR.PROP.ABS.WEIGHT> = R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.VALUE> / PORTFOLIO.VALUE * 100
      END

      PARENT.VALUE = PORTFOLIO.VALUE * PARENT.NODE.WEIGHT / 100
      IF PARENT.VALUE THEN
         R.AM.MODEL.PORT.REBUILD<AM.MPR.PROP.REL.WEIGHT> = R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.VALUE> / PARENT.VALUE * 100
      END

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= UPDATE.CURR.WEIGHTS>
UPDATE.CURR.WEIGHTS:
*** <desc>Update current weights </desc>

      R.AM.MODEL.PORT.REBUILD<AM.MPR.CURR.ABS.WEIGHT> = 0
      R.AM.MODEL.PORT.REBUILD<AM.MPR.CURR.REL.WEIGHT> = 0
      IF PORTFOLIO.VALUE THEN
         R.AM.MODEL.PORT.REBUILD<AM.MPR.CURR.ABS.WEIGHT> = R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.VALUE> / PORTFOLIO.VALUE * 100
      END

      PARENT.VALUE = PORTFOLIO.VALUE * PARENT.NODE.WEIGHT / 100
      IF PARENT.VALUE THEN
         R.AM.MODEL.PORT.REBUILD<AM.MPR.CURR.REL.WEIGHT> = R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.VALUE> / PARENT.VALUE * 100
      END

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= CHECK.TOLERANCE>
CHECK.TOLERANCE:
*** <desc>If current nominals exists check tolerance level </desc>

      REBAL = 0

      LOWER.BAND = REL.MEMBER.WEIGHT - R.AM.DYNAMIC.MODEL<AM.DYN.LOWER.TOL,SEGMENT.POS,MEMBER.POS>
      UPPER.BAND = REL.MEMBER.WEIGHT + R.AM.DYNAMIC.MODEL<AM.DYN.UPPER.TOL,SEGMENT.POS,MEMBER.POS>

      CURRENT.WEIGHT = R.AM.MODEL.PORT.REBUILD<AM.MPR.CURR.REL.WEIGHT>

      IF CURRENT.WEIGHT LT LOWER.BAND OR CURRENT.WEIGHT GT UPPER.BAND THEN
         REBAL = 1
      END

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= READ.MODEL>
READ.MODEL:
*** <desc>Read AM.DYNAMIC.MODEL </desc>

      AM.DYNAMIC.MODEL.ID = NODE.NAME:'*':VALIDITY.DATE
      R.AM.DYNAMIC.MODEL = ''
      YERR = ''
      CALL F.READ(FN.AM.DYNAMIC.MODEL,AM.DYNAMIC.MODEL.ID,R.AM.DYNAMIC.MODEL,F.AM.DYNAMIC.MODEL,YERR)

      RETURN
*-----------------------------------------------------------------------------

*** </region>

*** <region name= UPDATE.AUDIT.FIELDS>
UPDATE.AUDIT.FIELDS:
*** <desc>Read AM.DYNAMIC.MODEL </desc>


      R.AM.MODEL.PORT.REBUILD<AM.MPR.INPUTTER> = TNO:'_':OPERATOR
      R.AM.MODEL.PORT.REBUILD<AM.MPR.CO.CODE> = ID.COMPANY
      IF R.AM.MODEL.PORT.REBUILD<AM.MPR.CURR.NO> = '' THEN
         R.AM.MODEL.PORT.REBUILD<AM.MPR.CURR.NO> = 1
      END ELSE
         R.AM.MODEL.PORT.REBUILD<AM.MPR.CURR.NO> = R.AM.MODEL.PORT.REBUILD<AM.MPR.CURR.NO> + 1
      END
      IF OCONV(0,'D2/')[1,2] EQ '31' THEN ;* EURO DATE
         TEMP1 = OCONV(DATE(),'D2/')
      END ELSE
         TEMP1 = OCONV(DATE(),'D2/E')
      END
      YDATE.TIME = TEMP1[7,2]:TEMP1[4,2]:TEMP1[1,2]
      TEMP1 = OCONV(TIME(),'MT')
      YDATE.TIME := TEMP1[1,2]:TEMP1[4,2]
      R.AM.MODEL.PORT.REBUILD<AM.MPR.DATE.TIME> = YDATE.TIME
      R.AM.MODEL.PORT.REBUILD<AM.MPR.RECORD.STATUS> = 'IHLD'

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= CALC.UNIT.VALUE>
CALC.UNIT.VALUE:
*** <desc> Calcualte amount to buy a unit of security </desc>

      YPRICE.SET = ''
      CONSID = ''
      INTEREST.AMT = ''
      YPRICE.SET<AM.PSET.SECURITY.NO,1> = SECURITY.CODE
      YPRICE.SET<AM.PSET.MODELLING.PRICE,1> = MKT.PRICE
      YPRICE.SET<AM.PSET.DISC.YLD.PERC,1> = ''
      YPRICE.SET<AM.PSET.UPDATE.STAMP,1> = ''
      YPRICE.SET<AM.PSET.CONSIDERATION,1> = ''
      YPRICE.SET<AM.PSET.INTEREST.AMT,1> = ''
      YPRICE.SET<AM.PSET.SEC.VAL.DATE,1> = ''
      CALL AM.PSET.SEC.VALUATION(SECURITY.CODE,VALIDITY.DATE,YPRICE.SET,CONSID,INTEREST.AMT,'','')
      UNIT.VALUE = CONSID + INTEREST.AMT

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= ROUND.NOMINALS>
ROUND.NOMINALS:
*** <desc>Call AM.ROUND.NOMINAL to round nominal using UP,DOWN or STANDARD method</desc>

      IF NO.NOMINALS THEN
         ROUNDED.NOMINALS = NO.NOMINALS  ;* BG_100017098 S
         IF R.AM.PARAMETER<AM.PAR.DYN.MOD.NOM.TYPE> # 'Non Trading Unit' THEN
            CALL AM.ROUND.NOMINAL('',ROUNDED.NOMINALS,R.SECURITY.MASTER,'','','','','')       ;* BG_10003504 - S/E ; * BG_100017098 E
         END
      END

      RETURN
*-----------------------------------------------------------------------------
*** </region>

*** <region name= DELETE.EXISTING.RECORDS>
DELETE.EXISTING.RECORDS:
***
      DAS.FILE.NAME = 'AM.MODEL.PORT.REBUILD'
      DAS.LIST = dasAllIds
      DAS.ARGS = ''
      TABLE.SUFFIX = '$NAU'
      GOSUB DAS.INTERFACE
      AM.MODEL.PORT.REBUILD.LIST = DAS.LIST
      LOOP
         REMOVE AM.MODEL.PORT.REBUILD.ID FROM AM.MODEL.PORT.REBUILD.LIST SETTING AM.MODEL.PORT.REBUILD.MARK
      WHILE AM.MODEL.PORT.REBUILD.ID : AM.MODEL.PORT.REBUILD.MARK
         IF FIELD(AM.MODEL.PORT.REBUILD.ID,'*', 1) EQ ROOT.NODE.NAME THEN
            CALL F.DELETE(FN.AM.MODEL.PORT.REBUILD$NAU,AM.MODEL.PORT.REBUILD.ID)
         END
      REPEAT

      RETURN
*** </region>

*** <region name= GET.VEH.FILE>
GET.VEH.FILE:
*** <desc>Gets the AM.VEH.MM file (where MM is month number) into F.AM.VEH </desc>
      BEGIN CASE
         CASE VALIDITY.MONTH EQ '01'
            FN.AM.VEH = FN.AM.VEH.01
            F.AM.VEH = F.AM.VEH.01
         CASE VALIDITY.MONTH EQ '02'
            FN.AM.VEH = FN.AM.VEH.02
            F.AM.VEH = F.AM.VEH.02
         CASE VALIDITY.MONTH EQ '03'
            FN.AM.VEH = FN.AM.VEH.03
            F.AM.VEH = F.AM.VEH.03
         CASE VALIDITY.MONTH EQ '04'
            FN.AM.VEH = FN.AM.VEH.04
            F.AM.VEH = F.AM.VEH.04
         CASE VALIDITY.MONTH EQ '05'
            FN.AM.VEH = FN.AM.VEH.05
            F.AM.VEH = F.AM.VEH.05
         CASE VALIDITY.MONTH EQ '06'
            FN.AM.VEH = FN.AM.VEH.06
            F.AM.VEH = F.AM.VEH.06
         CASE VALIDITY.MONTH EQ '07'
            FN.AM.VEH = FN.AM.VEH.07
            F.AM.VEH = F.AM.VEH.07
         CASE VALIDITY.MONTH EQ '08'
            FN.AM.VEH = FN.AM.VEH.08
            F.AM.VEH = F.AM.VEH.08
         CASE VALIDITY.MONTH EQ '09'
            FN.AM.VEH = FN.AM.VEH.09
            F.AM.VEH = F.AM.VEH.09
         CASE VALIDITY.MONTH EQ '10'
            FN.AM.VEH = FN.AM.VEH.10
            F.AM.VEH = F.AM.VEH.10
         CASE VALIDITY.MONTH EQ '11'
            FN.AM.VEH = FN.AM.VEH.11
            F.AM.VEH = F.AM.VEH.11
         CASE VALIDITY.MONTH EQ '12'
            FN.AM.VEH = FN.AM.VEH.12
            F.AM.VEH = F.AM.VEH.12
      END CASE
      RETURN
*** </region>

*** <region name= SELL.UNWANTED.SECURITIES>
SELL.UNWANTED.SECURITIES:
***
*... as these holdings are no longer in the model we will put them against the root node
*... and a null segment
      NODE.NAME = ROOT.NODE.NAME
      SEGMENT.MEMBER = ''
      NUM.SECURITIES.HLD = DCOUNT(CURRENT.HOLDING<1>, VM)
      FOR HOLDING.POS = 1 TO NUM.SECURITIES.HLD
         HOLDING.NOT.PROCESSED = CURRENT.HOLDING<4, HOLDING.POS> EQ ''
         HAVE.POSITIVE.HOLDING = CURRENT.HOLDING<2, HOLDING.POS> GT 0
         IF HOLDING.NOT.PROCESSED AND HAVE.POSITIVE.HOLDING THEN
*... if it hasn't been processed then it is not in the model so sell it.
            GOSUB CREATE.SELL.REQUEST
         END
      NEXT HOLDING.POS
      RETURN
*** </region>

*** <region name= UPD.REQ.HOLDING>
CREATE.SELL.REQUEST:
*** <desc>Build buy and sell proposals</desc>

      SECURITY.CODE = CURRENT.HOLDING<1, HOLDING.POS>
      GOSUB READ.AM.PORT.MODEL.RBLD       ;*Read AM.PORT.MODEL.REBUILD

      R.AM.MODEL.PORT.REBUILD<AM.MPR.SECURITY.NO> = SECURITY.CODE
      R.AM.MODEL.PORT.REBUILD<AM.MPR.SECURITY.ACCOUNT> = PORTFOLIO.ID
      R.AM.MODEL.PORT.REBUILD<AM.MPR.ROOT.NODE.ID> = ROOT.NODE.NAME
      R.AM.MODEL.PORT.REBUILD<AM.MPR.CHILD.NODE.ID> = NODE.NAME
      R.AM.MODEL.PORT.REBUILD<AM.MPR.VALIDITY.DATE> = VALIDITY.DATE
      R.AM.MODEL.PORT.REBUILD<AM.MPR.SEGMENT.MEMBER> = SEGMENT.MEMBER

      GOSUB GET.SECURITY.MASTER
      PRICE.CCY = R.SECURITY.MASTER<SC.SCM.PRICE.CURRENCY>
      R.AM.MODEL.PORT.REBUILD<AM.MPR.SECURITY.CCY> = PRICE.CCY

      R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL> = CURRENT.HOLDING<2, HOLDING.POS>
      R.AM.MODEL.PORT.REBUILD<AM.MPR.OPEN.ORDERS> = 0
      CURRENT.HOLDING<4, HOLDING.POS> = 'Has Been Processed'

      NO.NOMINALS = R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL>
      GOSUB GET.MARKET.VALUE    ;* Get the market value of the security in ref ccy
      R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.VALUE> = MARKET.VALUE
      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> = 0
      REBAL = 1

      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> -= R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL>

      R.AM.MODEL.PORT.REBUILD<AM.MPR.ACTION> = 'Sell'

      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> = ABS(R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL>)
      NO.NOMINALS = R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL>
      GOSUB GET.MARKET.VALUE    ;* Get the market value of the security in ref ccy
      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.VALUE> = MARKET.VALUE

      R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.PROP.NOM> =  R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL>
      R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.ACTION> = R.AM.MODEL.PORT.REBUILD<AM.MPR.ACTION>
      R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.RATE> = R.AM.DYNAMIC.MODEL<AM.DYN.AMEND.RATE,SEGMENT.POS,MEMBER.POS>
      
      GOSUB UPDATE.AUDIT.FIELDS ;* Update audit information

      R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL> = DROUND(R.AM.MODEL.PORT.REBUILD<AM.MPR.CURRENT.NOMINAL>,6)
      R.AM.MODEL.PORT.REBUILD<AM.MPR.OPEN.ORDERS> = DROUND(R.AM.MODEL.PORT.REBUILD<AM.MPR.OPEN.ORDERS>,6)
      R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL> = DROUND(R.AM.MODEL.PORT.REBUILD<AM.MPR.PROPOSED.NOMINAL>,6)
      R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.PROP.NOM> = DROUND(R.AM.MODEL.PORT.REBUILD<AM.MPR.AMEND.PROP.NOM>,6)
      
      CALL F.WRITE(FN.AM.MODEL.PORT.REBUILD$NAU,AMPR.ID,R.AM.MODEL.PORT.REBUILD)
      
      

      RETURN
*-----------------------------------------------------------------------------

*** </region>

*** <region name= GET.SECURITY.MASTER>
GET.SECURITY.MASTER:
***
      R.SECURITY.MASTER = ''
      YERR = ''
      CALL F.READ(FN.SECURITY.MASTER,SECURITY.CODE,R.SECURITY.MASTER,F.SECURITY.MASTER,YERR)
      RETURN
*** </region>

   END
