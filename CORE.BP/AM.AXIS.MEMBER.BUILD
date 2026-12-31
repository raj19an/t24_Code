* Version 1 31/05/01  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>-15</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.AXIS.MEMBER.BUILD(AXIS, SECURITY.LIST)
*========================================================================
* Build record for an axis in concat file AM.AXIS.MEMBER
* Each record contain the list of securities 'Eligible' on that member
* in     : AXIS axis code to rebuild
*
*     Author : PID
*     Date : 01/06/2001
*========================================================================
*
* 10/01/2002 - GLOBUS_BG_100000339
*              Execute the OPF of AM.AXIS.MEMBER
*
* 22/03/2002 - GLOBUS_EN_10000556 - Multi company in modelling.
*
* 24/06/2002 - GLOBUS_BG_100001446 - Performance optimisation.
*
* 30/05/2003 - GLOBUS_BG_100004322 - SELECT WITH 4 dots
*
* 18/09/2007 - GLOBUS_BG_100015205 - Change Select stmt to use DAS
*
* 09/11/2007 - BG_100015527
*              Allow for automatic member allocation of securities.
*
* 03/11/2008 - BG_100016513
*              Remove use of AM.AXIS.CONTROL files as this routine is now
*              called from a multithreaded BATCH avoiding locking issues
*              Note : Code commented out for the moment
*
* 18/04/2008 - BG_100018139
*              Create composite records for multiple axis.
*              i.e. axis1.axis2.member1.member2
*
* 28/04/2008 - BG_100018282
*              Allow SECURITY.LIST to be passed in.
*              This is more efficient for batch jobs.
*
* 03/10/2008 - BG_100020292
*              Oracle Unique contraint error.
*========================================================================
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.AM.PARAMETER
$INSERT I_F.AM.AXIS
$INSERT I_DAS.COMMON
$INSERT I_DAS.AM.AXIS.MEMBER
*========================================================================

      EQU TRUE TO 1, FALSE TO 0

*========================================================================
* Check parameters and default values section
*========================================================================
      IF AXIS = '' THEN
         RETURN
      END


*========================================================================
* Main controlling section
*========================================================================
      GOSUB initialise
      GOSUB deleteOldEntries
      GOSUB getInstrumentList
      GOSUB allocateInstrumentsToAxisMembers
      GOSUB storeResultsToAmAxisMember

      AXIS<3> = "YES" ; * Notification that the AM.AXIS.MEMBER has been rebuilt

      RETURN
*
*========================================================================
* Subroutines
*========================================================================

*-----------------------------------------------------------------------------

*** <region name= initialise>
initialise:
***
*... A '.' separated list of Axis (can be a single axis).
      allAxis = AXIS<1>

      numberOfAxis = DCOUNT(allAxis, '.')
*... The number of elements in the AM.AXIS.MEMBER id will be twice the number of AXIS
*... As the ID will be axis1.axis2.member1.member2 for multi dimensional matricies.
      numberOfIdElements = (numberOfAxis * 2)

      idToMatch = allAxis

      IF UNASSIGNED(SECURITY.LIST) THEN
         SECURITY.LIST = ''
      END
      instrumentList = SECURITY.LIST

      FN.AM.AXIS.MEMBER = 'F.AM.AXIS.MEMBER'
      F.AM.AXIS.MEMBER = ''
      CALL OPF(FN.AM.AXIS.MEMBER,F.AM.AXIS.MEMBER)

      FN.AM.AXIS = 'F.AM.AXIS'
      F.AM.AXIS = ''
      CALL OPF(FN.AM.AXIS,F.AM.AXIS)

      applicationCode = 'SC'

      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= deleteOldEntries>
deleteOldEntries:
***
* Delete old entries

      dasTableName = "AM.AXIS.MEMBER"
      dasSuffix = ""
      dasArguments = ""
      dasReturnList = dasAllIds
      GOSUB dasInterface
      axisMemberList = dasReturnList

      LOOP
         REMOVE amAxisMemberId FROM axisMemberList SETTING nextSeparator
      WHILE amAxisMemberId:nextSeparator DO
*... Do we have an ID to check?
         deleteThisItem = amAxisMemberId NE ''
*... Does it have the correct number of elements?
         deleteThisItem = deleteThisItem AND DCOUNT(amAxisMemberId, '.') EQ numberOfIdElements
         IF deleteThisItem THEN
            thisCheckId = FIELD(amAxisMemberId, '.', numberOfAxis)
*... Is it for the same axis or axis pair?
            deleteThisItem =  thisCheckId EQ idToMatch
         END
         IF deleteThisItem THEN
*... We need to delete this record.
            CALL F.DELETE(FN.AM.AXIS.MEMBER, amAxisMemberId)
         END
      REPEAT

      RETURN

*** </region>

*-----------------------------------------------------------------------------

*** <region name= getInstrumentList>
getInstrumentList:
***
      IF instrumentList EQ '' THEN
*... If a list of securities has not been passed then get it.
         CALL AM.GET.SECURITY.LIST(instrumentList)
      END
      RETURN

*** </region>

*-----------------------------------------------------------------------------

*** <region name= allocateInstrumentsToAxisMembers>
allocateInstrumentsToAxisMembers:
***
* list of security code by member 000400-000:VM:000400-001: FM :000210-000:VM:000210-100
      securityArray = ''
      memberArray = ''
      LOOP
         REMOVE securityCode FROM instrumentList SETTING nextSeparator
      WHILE securityCode:nextSeparator DO
         GOSUB getSecurityMember
         GOSUB addSecurityToList
      REPEAT

      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= getSecurityMember>
getSecurityMember:
***
      IF securityCode NE '' THEN
         allocationMember = ''
         FOR idx = 1 TO numberOfAxis
            thisAxis = FIELD(allAxis, '.', idx)
            CALL AM.GET.MEMBER('',applicationCode,'',securityCode,thisAxis,returnArray)
            IF DCOUNT(returnArray<1>,VM) EQ 1 THEN
               thisMember = returnArray<4>
               isAutoAlloc = thisMember NE ''
               IF NOT(isAutoAlloc) THEN
                  thisMember = returnArray<1>
               END
               IF allocationMember NE '' THEN
                  allocationMember := '.'
               END
               allocationMember := thisMember
            END
         NEXT idx
      END
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= addSecurityToList>
addSecurityToList:
***
      IF allocationMember NE '' THEN
         LOCATE allocationMember IN memberArray<1> SETTING POS THEN
            securityArray<POS, -1> = securityCode
         END ELSE
*... This is a new member so we need to add it.
            memberArray<-1> = allocationMember
            securityArray<-1> = securityCode
         END
      END
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= storeResultsToAmAxisMember>
storeResultsToAmAxisMember:
***
      numberOfMembers = DCOUNT(memberArray, FM)
      FOR idx = 1 TO numberOfMembers
         R.AM.AXIS.MEMBER = RAISE(securityArray<idx>)
         IF R.AM.AXIS.MEMBER NE '' THEN
            amAxisMemberId = allAxis:'.': memberArray<idx>
            CALL F.READU(FN.AM.AXIS.MEMBER, amAxisMemberId, '', F.AM.AXIS.MEMBER, '', '') ; * BG_100020262 - S/E
            CALL F.WRITE(FN.AM.AXIS.MEMBER, amAxisMemberId, R.AM.AXIS.MEMBER)
         END
      NEXT idx

      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= dasInterface>
dasInterface:
***
      CALL DAS(dasTableName, dasReturnList, dasArguments, dasSuffix)
      RETURN

*** </region>

*-----------------------------------------------------------------------------

*-----------
FATAL.ERROR:
*-----------

      TEXT = E
      CALL FATAL.ERROR('AM.AXIS.MEMBER.BUILD')
      RETURN

   END
