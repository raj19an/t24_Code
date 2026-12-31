* Version 2 21/06/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>3689</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AM.GRID.BUILD(GRID.CODE,PRESELECT,DEPTH,R.CMP)
*========================================================================
* Build a grid record with result of comparison between a portfolio and a
* matrix.
* Recursive calling with a maximum depth and preselect possibility
* Example: grid.code = "SAM.100053-1.AST-CCY"
*
*     Author : PID
*     Date   : 01/06/2001
*========================================================================
*
* 14/09/2000 - GLOBUS_EN_10000185 - DEFINE NATURE OF EACH CELL
*              Append REBALANCE field
*
* 15/01/2002 - GLOBUS_BG_100000341
*              Take care of the language specified into the system to
*              provide the correct translation
*
* 28/02/2002 - GLOBUS_EN_10000479 - Main change for G12.2.00
*              Performance optimisation with a direct write and no delete.
*              Correct bug of default allocation in first cellular when
*              items are not found. Include session number.
*
* 19/03/2002  - GLOBUS_BG_100000740   Missing comparison for a single
*               Y axis link matrix
*
* 22/03/2002 - GLOBUS_EN_10000556 - Multi company in modelling.
*              Set the company that the SAM belong.
*
* 11/09/2002 - GLOBUS_BG_100001968 - Performance optimisation.
*
* 18/10/2002 - GLOBUS_CI_10004209 lost context after second level recursive call
*
* 29/10/2002 - GLOBUS_BG_100002584 - Lost context during recursive call.
*
* 30/01/2003 - GLOBUS_EN_10001613 - Performance optimisation.
*
* 12/04/2006 - GLOBUS_EN_10002900
*              SC Parameter records to be read using EB.READ.PARAMETER
*
*========================================================================
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.AM.MATRIX
    $INSERT I_F.AM.AXIS
    $INSERT I_F.AM.PARAMETER
    $INSERT I_F.AM.GRID
    $INSERT I_F.SC.PARAMETER
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.AM.POS
    $INSERT I_F.AM.GRID.REFERENCE
    $INSERT I_F.AM.COMPARE
    $INSERT I_F.INVESTMENT.PROGRAM
*========================================================================
*
    EQU TRUE TO 1, FALSE TO 0

* PRESELECT parameter mapping
    EQU AM.AXIS TO 1, AM.TO.MEMBER TO 2, AM.TO.PCT TO 3

* Do not execute if depth limit
    YDEPTH = DEPTH - 1
    IF YDEPTH < 0 THEN RETURN

* GRID.CODE extract informations
    SESSION = FIELD(GRID.CODE,'.',1)
    TYPE.CODE = FIELD(GRID.CODE,'.',2)
    GRP.CODE = FIELD(GRID.CODE,'.',3)
    MATRIX.CODE = FIELD(GRID.CODE,'.',4)

    FN.AM.MATRIX = 'F.AM.MATRIX'
    F.AM.MATRIX = ''
    CALL OPF(FN.AM.MATRIX,F.AM.MATRIX)

    FN.AM.AXIS = 'F.AM.AXIS'
    F.AM.AXIS = ''
    CALL OPF(FN.AM.AXIS,F.AM.AXIS)

    FN.AM.GRID = 'F.AM.GRID'
    F.AM.GRID = ''
    CALL OPF(FN.AM.GRID,F.AM.GRID)

    FN.AM.POS = 'F.AM.POS'
    F.AM.POS = ''
    CALL OPF(FN.AM.POS,F.AM.POS)

    FN.SC.PARAMETER = 'F.SC.PARAMETER'
    F.SC.PARAMETER = ''
    CALL OPF(FN.SC.PARAMETER,F.SC.PARAMETER)

    SC.PARAM.ERR = ''
    CALL EB.READ.PARAMETER(FN.SC.PARAMETER,'N','',R.SC.PARAMETER,'',F.SC.PARAMETER,SC.PARAM.ERR)

* CALL OCOMO("AM.GRID.BUILD-":GRID.CODE:",":PRESELECT:",":DEPTH:",":R.CMP)

*
*========================================================================
* Main controlling section
*========================================================================
*
    IF TYPE.CODE = 'SAM' THEN
        SAM.CODE = GRP.CODE
        CALL DBR('SEC.ACC.MASTER':FM:SC.SAM.VALUATION.CURRENCY,SAM.CODE,VALUATION.CURRENCY)
    END

    IF TYPE.CODE = 'CMP' THEN
        IF R.CMP = '' THEN
            CMP.CODE = GRP.CODE
            FN.AM.COMPARE = 'F.AM.COMPARE'
            F.AM.COMPARE = ''
            CALL OPF(FN.AM.COMPARE,F.AM.COMPARE)
            CALL F.READ(FN.AM.COMPARE,CMP.CODE,R.AM.COMPARE,F.AM.COMPARE,ER)
            IF ER THEN
                E = ER:' FILE ':FN.AM.COMPARE:' ID ':CMP.CODE
                GOTO FATAL.ERROR
            END
            R.CMP = R.AM.COMPARE
        END
        VALUATION.CURRENCY = R.CMP<AM.COM.CONSOLIDATE.CCY>
        NB = DCOUNT(R.CMP<AM.COM.SAM.CODE>,VM)
        SAM.CODE = ''
        FOR I = 1 TO NB
            IF R.CMP<AM.COM.MANUAL.SELECTED,I> NE 'NO' THEN
                SAM.CODE<-1> = R.CMP<AM.COM.SAM.CODE,I>
            END
        NEXT I
    END


    DEFAULT.CCY.MARKET = R.SC.PARAMETER<SC.PARAM.DEFAULT.CCY.MARKET>

    R.GRID = ''
    R.GRID<AM.GRD.VALUATION.CURRENCY> = VALUATION.CURRENCY

* begin main
   * CALL F.READ(FN.AM.MATRIX,MATRIX.CODE,R.AM.MATRIX,F.AM.MATRIX,ER)
R.AM.MATRIX = "" ; ER = ""
CALL CACHE.READ("F.AM.MATRIX",MATRIX.CODE,R.AM.MATRIX,ER)
 IF ER THEN
        E = ER:' FILE ':FN.AM.MATRIX:' ID ':MATRIX.CODE
        GOTO FATAL.ERROR
    END
    R.MATRIX = R.AM.MATRIX

    R.AXIS.X = ''
    IF R.MATRIX<AM.MAT.AXIS.X> THEN
       * CALL F.READ(FN.AM.AXIS,R.MATRIX<AM.MAT.AXIS.X>,R.AM.AXIS,F.AM.AXIS,ER)
        R.AM.AXIS = "" ; ER = ""
        CALL CACHE.READ("F.AM.AXIS",R.MATRIX<AM.MAT.AXIS.X>,R.AM.AXIS,ER)
        IF ER THEN
            E = ER:' FILE ':FN.AM.AXIS:' ID ':R.MATRIX<AM.MAT.AXIS.X>
            GOTO FATAL.ERROR
        END
        R.AXIS.X = R.AM.AXIS
    END

    R.AXIS.Y = ''
    IF R.MATRIX<AM.MAT.AXIS.Y> THEN
     *   CALL F.READ(FN.AM.AXIS,R.MATRIX<AM.MAT.AXIS.Y>,R.AM.AXIS,F.AM.AXIS,ER)
        R.AM.AXIS = "" ; ER = ""
        CALL CACHE.READ("F.AM.AXIS",R.MATRIX<AM.MAT.AXIS.Y>,R.AM.AXIS,ER)
        IF ER THEN
            E = ER:' FILE ':FN.AM.AXIS:' ID ':R.MATRIX<AM.MAT.AXIS.Y>
            GOTO FATAL.ERROR
        END
        R.AXIS.Y = R.AM.AXIS
    END

* write abcisse & ordonne titles
    R.GRID<AM.GRD.ABC.AXIS> = R.MATRIX<AM.MAT.AXIS.X>
    ABC = 0
    NB = DCOUNT(R.AXIS.X<AM.AXI.MEMBER>,@VM)
    ABC.TOT = NB+1

    FOR I = 1 TO NB
        ABC += 1
        R.GRID<AM.GRD.ABC.MEMBER,ABC> = R.AXIS.X<AM.AXI.MEMBER,I>
        IF R.AXIS.X<AM.AXI.MBR.LABEL,I> THEN
            IF R.AXIS.X<AM.AXI.MBR.LABEL,I,LNGG> THEN
                R.GRID<AM.GRD.ABC.LABEL,ABC> = R.AXIS.X<AM.AXI.MBR.LABEL,I,LNGG>
            END ELSE
                R.GRID<AM.GRD.ABC.LABEL,ABC> = R.AXIS.X<AM.AXI.MBR.LABEL,I,1>
            END
        END ELSE
            R.GRID<AM.GRD.ABC.LABEL,ABC> = R.AXIS.X<AM.AXI.MEMBER,I>
        END
    NEXT I
    R.AM.PARAMETER = "" ; ER = ""
    CALL CACHE.READ("F.AM.PARAMETER",ID.COMPANY,R.AM.PARAMETER,ER)
    LABEL.TOTAL = R.AM.PARAMETER<AM.PAR.LABEL.TOTAL>
    * CALL DBR('AM.PARAMETER':FM:AM.PAR.LABEL.TOTAL:FM:'L',ID.COMPANY,LABEL.TOTAL)
    MEMBER.TOTAL = 'TOTAL'
    IF LABEL.TOTAL = '' THEN LABEL.TOTAL = MEMBER.TOTAL

    ABC += 1
    R.GRID<AM.GRD.ABC.MEMBER,ABC> = MEMBER.TOTAL
    R.GRID<AM.GRD.ABC.LABEL,ABC> = LABEL.TOTAL

    R.GRID<AM.GRD.ORD.AXIS> = R.MATRIX<AM.MAT.AXIS.Y>
    ORD = 0
    NB = DCOUNT(R.AXIS.Y<AM.AXI.MEMBER>,@VM)
    ORD.TOT = NB+1

    FOR I = 1 TO NB
        ORD += 1
        R.GRID<AM.GRD.ORD.MEMBER,ORD> = R.AXIS.Y<AM.AXI.MEMBER,I>
        IF R.AXIS.Y<AM.AXI.MBR.LABEL,I> THEN
            IF R.AXIS.Y<AM.AXI.MBR.LABEL,I,LNGG> THEN
                R.GRID<AM.GRD.ORD.LABEL,ORD> = R.AXIS.Y<AM.AXI.MBR.LABEL,I,LNGG>
            END ELSE
                R.GRID<AM.GRD.ORD.LABEL,ORD> = R.AXIS.Y<AM.AXI.MBR.LABEL,I,1>
            END
        END ELSE
            R.GRID<AM.GRD.ORD.LABEL,ORD> = R.AXIS.Y<AM.AXI.MEMBER,I>
        END
    NEXT I

    ORD += 1
    R.GRID<AM.GRD.ORD.MEMBER,ORD> = MEMBER.TOTAL
    R.GRID<AM.GRD.ORD.LABEL,ORD> = LABEL.TOTAL

* create a static table containing all references records
    DIM REF(ABC.TOT,ORD.TOT)
    MAT REF = ''

* insert model weight
    NB = DCOUNT(R.MATRIX<AM.MAT.MEMBER.X>,@VM)
    IF NB = 0 THEN NB = 1
    FOR I = 1 TO NB
        ABC = ABC.TOT
        IF R.MATRIX<AM.MAT.MEMBER.X,I> THEN
            FIND R.MATRIX<AM.MAT.MEMBER.X,I> IN R.AXIS.X<AM.AXI.MEMBER> SETTING FMC,VMC THEN ABC = VMC
        END

        ORD = ORD.TOT
        IF R.MATRIX<AM.MAT.MEMBER.Y,I> THEN
            FIND R.MATRIX<AM.MAT.MEMBER.Y,I> IN R.AXIS.Y<AM.AXI.MEMBER> SETTING FMC,VMC THEN ORD = VMC
        END
        R.GRID<AM.GRD.MODEL.TARGET,ABC,ORD> = R.MATRIX<AM.MAT.WEIGHT,I>
        R.GRID<AM.GRD.MODEL.MAX,ABC,ORD> = R.MATRIX<AM.MAT.WEIGHT,I> + R.MATRIX<AM.MAT.DEVIATION.MAX,I>
        R.GRID<AM.GRD.MODEL.MIN,ABC,ORD> = R.MATRIX<AM.MAT.WEIGHT,I> - R.MATRIX<AM.MAT.DEVIATION.MIN,I>
        R.GRID<AM.GRD.REBALANCE,ABC,ORD> = R.MATRIX<AM.MAT.REBALANCE,I>

* matrix link with recurcive call
        IF R.MATRIX<AM.MAT.LINK,I> THEN
            GRID.CODE.LINK = SESSION:'.':TYPE.CODE:'.':GRP.CODE:'.':R.MATRIX<AM.MAT.LINK,I>
            PRESELECT.LINK = PRESELECT
            IF R.MATRIX<AM.MAT.MEMBER.X,I> THEN
                PRESELECT.LINK<AM.AXIS,-1> = R.MATRIX<AM.MAT.AXIS.X>
                PRESELECT.LINK<AM.TO.MEMBER,-1> = R.MATRIX<AM.MAT.MEMBER.X,I>
            END
            IF R.MATRIX<AM.MAT.MEMBER.Y,I> THEN
                PRESELECT.LINK<AM.AXIS,-1> = R.MATRIX<AM.MAT.AXIS.Y>
                PRESELECT.LINK<AM.TO.MEMBER,-1> = R.MATRIX<AM.MAT.MEMBER.Y,I>
            END
            CALL AM.GRID.BUILD(GRID.CODE.LINK,PRESELECT.LINK,YDEPTH,R.CMP)
            R.GRID<AM.GRD.LINK,ABC,ORD> = GRID.CODE.LINK
        END
    NEXT I

* insert portfolio amount
    NB.SAM = DCOUNT(SAM.CODE,@FM)
    FOR K = 1 TO NB.SAM
        CALL AM.GET.SAM.COMPANY(SAM.CODE,SAM.COMPANY)
* PID multi session
        R.AM.POS = ''
        POS.CODE = SESSION:'.':SAM.CODE<K>
        CALL F.READ(FN.AM.POS,POS.CODE,R.AM.POS,F.AM.POS,ER)
        R.POS = R.AM.POS

        NB = DCOUNT(R.POS<AM.POS.APPLICATION>,@VM)
        FOR I = 1 TO NB
            APPLI = R.POS<AM.POS.APPLICATION,I>
            OPTION = R.POS<AM.POS.OPTION,I>
            CODE = R.POS<AM.POS.CODE,I>
            POS.CURRENCY = R.POS<AM.POS.CURRENCY,I>
            POS.VALUATION = R.POS<AM.POS.VALUATION,I>
            NOMINAL = R.POS<AM.POS.NOMINAL,I>

* take care of preselections
            PRESELECTED = TRUE
            PRE.ALLOC.RATE = 1
            NB.PRE = DCOUNT(PRESELECT,VM)
            FOR PRE = 1 TO NB.PRE
                IF PRESELECT<AM.AXIS,PRE> THEN
                    CALL AM.GET.MEMBER(SAM.COMPANY,APPLI,OPTION,CODE,PRESELECT<AM.AXIS,PRE>,MEMBER)
                    FIND PRESELECT<AM.TO.MEMBER,PRE> IN MEMBER<1> SETTING FMC,VMC THEN
                        PRE.ALLOC.RATE = PRE.ALLOC.RATE * MEMBER<2,VMC>/100
                    END ELSE
                        PRESELECTED = FALSE
                    END
                END
            NEXT PRE

* assign to grid
            IF PRESELECTED THEN

                CALL AM.GET.MEMBER(SAM.COMPANY,APPLI,OPTION,CODE,R.AXIS.X,MEMBER.X)
                CALL AM.GET.MEMBER(SAM.COMPANY,APPLI,OPTION,CODE,R.AXIS.Y,MEMBER.Y)

                NB.MEMBER.X = DCOUNT(MEMBER.X<1>,VM)
                NB.MEMBER.Y = DCOUNT(MEMBER.Y<1>,VM)

                ABC = 1
                IF R.MATRIX<AM.MAT.AXIS.X> THEN ABC = 0
                MBX = 1
                LOOP
                    IF MEMBER.X<1,MBX> THEN
                        FIND MEMBER.X<1,MBX> IN R.AXIS.X<AM.AXI.MEMBER> SETTING FMC,VMC THEN ABC = VMC
                    END

                    ORD = 1
                    IF R.MATRIX<AM.MAT.AXIS.Y> THEN ORD = 0
                    MBY = 1
                    LOOP
                        IF MEMBER.Y<1,MBY> THEN
                            FIND MEMBER.Y<1,MBY> IN R.AXIS.Y<AM.AXI.MEMBER> SETTING FMC,VMC THEN ORD = VMC
                        END

                        IF ABC # 0 AND ORD # 0 THEN
                            ALLOC.RATE = 1
                            IF PRESELECTED THEN
                                ALLOC.RATE = ALLOC.RATE * PRE.ALLOC.RATE
                            END
                            IF MEMBER.X<2,MBX> THEN
                                ALLOC.RATE = ALLOC.RATE * MEMBER.X<2,MBX>/100
                            END
                            IF MEMBER.Y<2,MBY> THEN
                                ALLOC.RATE = ALLOC.RATE * MEMBER.Y<2,MBY>/100
                            END

                            IF VALUATION.CURRENCY = POS.CURRENCY THEN
                                VALUATION = POS.VALUATION
                            END ELSE
                                GOSUB EXCHANGE
                            END
                            VALUATION = VALUATION * ALLOC.RATE
                            NOMINAL = NOMINAL * ALLOC.RATE

                            R.GRID<AM.GRD.DATA.VALUE,ABC,ORD> += VALUATION
                            ABC.REF = ABC
                            ORD.REF = ORD
                            GOSUB UPDATE.REFERENCE

                            IF ABC.TOT # ABC THEN
                                R.GRID<AM.GRD.DATA.VALUE,ABC.TOT,ORD> += VALUATION
                                ABC.REF = ABC.TOT
                                ORD.REF = ORD
                                GOSUB UPDATE.REFERENCE
                            END

                            IF ORD.TOT # ORD THEN
                                R.GRID<AM.GRD.DATA.VALUE,ABC,ORD.TOT> += VALUATION
                                ABC.REF = ABC
                                ORD.REF = ORD.TOT
                                GOSUB UPDATE.REFERENCE
                            END

                            IF ABC.TOT # ABC AND ORD.TOT # ORD THEN
                                R.GRID<AM.GRD.DATA.VALUE,ABC.TOT,ORD.TOT> += VALUATION
                                ABC.REF = ABC.TOT
                                ORD.REF = ORD.TOT
                                GOSUB UPDATE.REFERENCE
                            END

                        END
                        MBY += 1

                    UNTIL MBY > NB.MEMBER.Y REPEAT

                    MBX += 1
                UNTIL MBX > NB.MEMBER.X REPEAT

            END
        NEXT I

    NEXT K

* write reference list in am.grid.reference file
    FOR ABC = 1 TO ABC.TOT
        FOR ORD = 1 TO ORD.TOT
            R.REFERENCE = REF(ABC,ORD)
            IF R.REFERENCE THEN
                REFERENCE.CODE = GRID.CODE:'.':ABC:'.':ORD
                R.GRID<AM.GRD.REFERENCE,ABC,ORD> = REFERENCE.CODE
                CONVERT VM TO CHARX(251) IN R.REFERENCE
                R.GRID<AM.GRD.APPLICATION,ABC,ORD> = R.REFERENCE<AM.REF.APPLICATION>
                R.GRID<AM.GRD.OPTION,ABC,ORD> = R.REFERENCE<AM.REF.OPTION>
                R.GRID<AM.GRD.CODE,ABC,ORD> = R.REFERENCE<AM.REF.CODE>
                R.GRID<AM.GRD.ALLOC.RATE,ABC,ORD> = R.REFERENCE<AM.REF.ALLOC.RATE>
                R.GRID<AM.GRD.VALUATION,ABC,ORD> = R.REFERENCE<AM.REF.VALUATION>
                R.GRID<AM.GRD.NOMINAL,ABC,ORD> = R.REFERENCE<AM.REF.NOMINAL>
            END
        NEXT ORD
    NEXT ABC
         * CALL OCOMO("WRITE AM.GRID-":GRID.CODE:"-":R.GRID)
*    CALL F.WRITE(FN.AM.GRID,GRID.CODE,R.GRID)

    WRITE R.GRID TO F.AM.GRID, GRID.CODE

    RETURN
*
*========================================================================
* Subroutines
*========================================================================
*
*----------------
UPDATE.REFERENCE:
*----------------

    R.REFERENCE = REF(ABC.REF,ORD.REF)
    L = DCOUNT(R.REFERENCE<AM.REF.APPLICATION>,VM) + 1
    R.REFERENCE<AM.REF.APPLICATION,L> = APPLI
    R.REFERENCE<AM.REF.OPTION,L> = OPTION
    R.REFERENCE<AM.REF.CODE,L> = CODE
    R.REFERENCE<AM.REF.ALLOC.RATE,L> = ALLOC.RATE
    R.REFERENCE<AM.REF.VALUATION,L> = VALUATION
    R.REFERENCE<AM.REF.NOMINAL,L> = NOMINAL
    REF(ABC.REF,ORD.REF) = R.REFERENCE

    RETURN

*--------
EXCHANGE:
*--------

    CCY.MKT = DEFAULT.CCY.MARKET
    BUY.CCY = VALUATION.CURRENCY
    BUY.AMT = ''
    SELL.CCY = POS.CURRENCY
    SELL.AMT = POS.VALUATION
    BASE.CCY = ''
    EXCHANGE.RATE = ''
    DIFFERENCE = ''
    LCY.AMT = ''
    RET.CODE = ''
    CALL EXCHRATE(CCY.MKT,BUY.CCY,BUY.AMT,SELL.CCY,SELL.AMT,BASE.CCY,EXCHANGE.RATE,DIFFERENCE,LCY.AMT,RET.CODE)
    IF ETEXT THEN
        E = ETEXT
        GOTO FATAL.ERROR
    END
    VALUATION = BUY.AMT

    RETURN

*------------
FATAL.ERROR:
*------------

    TEXT = E
    CALL FATAL.ERROR('AM.GRID.BUILD')


END
