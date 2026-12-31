*-----------------------------------------------------------------------------
* <Rating>-119</Rating>
*-----------------------------------------------------------------------------
* Version 26 25/05/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 8.12.1 released on 23/03/88
    SUBROUTINE INFO.ACCT.CH
REM "INFO.ACCT.CH",850309-001,"MAINPGM"
* Version 4 released on 14/10/85
*
***********************************************************************
* GB9400210- 09-05-94
*            Allow equivalent currencies, initially for ZAR/ZAL processing
*
* GB9501503 - 18-12-95
*             PASS.ENRI can be unset, therefore variable undefined
*
* GB9700045 - 27/01/97
*             Merge GWK code
*
* GB9700113 - 05/02/97
*             Search the TRASNACTION.CHARGE.XREF file to form the entire
*             id from a given charge code
*
*
* GB9900332 - 19/03/99
*             ADDITION OF FIELDS FOR HIGHEST DEBIT CHARGE
*             ON CHARGE FREQUENCY.
*
* 18/09/02 - GLOBUS_EN_10001159
*            Conversion Of all Error Messages to Error Codes
*
* 20/09/05 - GLOBUS_CI_33654
*            Make changes to ID to make them browser compatible
*
* 20/07/06 - BG_100011702 / REF:TTS0680936
*            Fatal Error while verify INFO.ACCT.CH with wrong ID.
*
* 25/02/07 - BG_100013093
*            Renamed AA.PRODUCT.ID to ARRANGEMENT.ID
*
* 23/12/09 - BG_100026352
*            Remove the id checkfile validation as it is invalid to check the account
*            file with the id as accountno-capitaldate.
************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_SCREEN.VARIABLES
    $INSERT I_F.COMPANY
    $INSERT I_F.ACCOUNT
    $INSERT I_F.BALANCE.REQUIREMENT
    $INSERT I_F.CATEGORY
    $INSERT I_F.CUSTOMER
    $INSERT I_F.NUMBER.OF.CREDIT
    $INSERT I_F.NUMBER.OF.DEBIT
    $INSERT I_F.STMT.ACCT.CH
    $INSERT I_F.TAX
    $INSERT I_F.TRANSACTION
    $INSERT I_F.TRANSACTION.CHARGE
    $INSERT I_F.TURNOVER.CREDIT
    $INSERT I_F.TURNOVER.DEBIT
    $INSERT I_F.ACCT.STATEMENT.CHARGE
    $INSERT I_F.CURRENCY
*
*************************************************************************
REM "DEFINE PGM NAME (BY USING 'C/INFO.ACCT.CH/.../G9999')
*========================================================================
    MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
    ID.F = "ACCOUNT.NUMBER" ; ID.N = "30.2" ; ID.T = "ANY"
    F(1) = "PERIOD.YEARM.FROM" ; N(1) = "7" ; T(1) = "YM"
    T(1)<4> = "R####-##"
    F(2) = "PERIOD.YEARM.TO" ; N(2) = "7" ; T(2) = "YM"
    T(2)<4> = "R####-##"
*------------------------------------------------------------------------
    F(3) = "BAL.REQU.CODE" ; N(3) = "2"
    CHECKFILE(3) = "BALANCE.REQUIREMENT":FM:IC.BRQ.DESCRIPTION:FM:"L...YM"
    F(4) = "XX<BAL.REQU.YR.MTH" ; N(4) = "7" ; T(4) = "YM"
    T(4)<4> = "R####-##"
    F(5) = "XX-BAL.REQU.BAL" ; N(5) = "19" ; T(5) = "AMT":FM:"-"
    F(6) = "XX>BAL.REQU.AMT" ; N(6) = "19"
    T(6) = "AMT":FM:"-":FM:FM:FM:"R"
    F(7) = "BAL.REQU.CATEG" ; N(7) = "6"
    T(7)<4> = "R##-###"
    CHECKFILE(7) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(8) = "BAL.REQU.TRSDR" ; N(8) = "3"
    CHECKFILE(8) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(9) = "BAL.REQU.TRSCR" ; N(9) = "3"
    CHECKFILE(9) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(10) = "B.REQU.TAX.CODE" ; N(10) = "2"
    CHECKFILE(10) = "TAX":FM:EB.TAX.DESCRIPTION:FM:"L...D"
    F(11) = "XX<B.REQU.TAX.RATE" ; N(11) = "11" ; T(11) = "R"
    F(12) = "XX-B.REQU.TAX.AMT" ; N(12) = "19"
    T(12) = "AMT":FM:"-":FM:FM:FM:"R"
    F(13) = "XX-B.REQU.TAXCATEG" ; N(13) = "6"
    T(13)<4> = "R##-###"
    CHECKFILE(13) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(14) = "XX-B.REQU.TAXTRSDR" ; N(14) = "3"
    CHECKFILE(14) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(15) = "XX>B.REQU.TAXTRSCR" ; N(15) = "3"
    CHECKFILE(15) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(16) = "NO.OF.CREDIT.CODE" ; N(16) = "2"
    CHECKFILE(16) = "NUMBER.OF.CREDIT":FM:IC.NOC.DESCRIPTION:FM:"L...YM"
    F(17) = "XX<NO.CRED.YR.MTH" ; N(17) = "7" ; T(17) = "YM"
    T(17)<4> = "R####-##"
    F(18) = "XX-NO.CR.TRANSACT" ; N(18) = "6"
    F(19) = "XX-NO.CR.CHARGE" ; N(19) = "19" ; T(19) = "AMT":FM:"-"
    F(20) = "XX-NO.CR.FREE" ; N(20) = "19" ; T(20) = "AMT":FM:"-"
    F(21) = "XX-NO.CR.MIN.MAX" ; N(21) = "7"
    T(21) = FM:"MAXIMUM_MINIMUM"
    F(22) = "XX>NO.CR.AMT" ; N(22) = "19"
    T(22) = "AMT":FM:"-":FM:FM:FM:"R"
    F(23) = "NO.CRED.CATEG" ; N(23) = "6"
    T(23)<4> = "R##-###"
    CHECKFILE(23) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(24) = "NO.CRED.TRSDR" ; N(24) = "3"
    CHECKFILE(24) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(25) = "NO.CRED.TRSCR" ; N(25) = "3"
    CHECKFILE(25) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(26) = "NO.CR.TAX.CODE" ; N(26) = "2"
    CHECKFILE(26) = "TAX":FM:EB.TAX.DESCRIPTION:FM:"L...D"
    F(27) = "XX<NO.CR.TAX.RATE" ; N(27) = "11" ; T(27) = "R"
    F(28) = "XX-NO.CR.TAX.AMT" ; N(28) = "19"
    T(28) = "AMT":FM:"-":FM:FM:FM:"R"
    F(29) = "XX-NO.CR.TAXCATEG" ; N(29) = "6"
    T(29)<4> = "R##-###"
    CHECKFILE(29) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(30) = "XX-NO.CR.TAXTRSDR" ; N(30) = "3"
    CHECKFILE(30) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(31) = "XX>NO.CR.TAXTRSCR" ; N(31) = "3"
    CHECKFILE(31) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(32) = "NO.OF.DEBIT.CODE" ; N(32) = "2"
    CHECKFILE(32) = "NUMBER.OF.DEBIT":FM:IC.NOD.DESCRIPTION:FM:"L...YM"
    F(33) = "XX<NO.DEBIT.YR.MTH" ; N(33) = "7" ; T(33) = "YM"
    T(33)<4> = "R####-##"
    F(34) = "XX-NO.DR.TRANSACT" ; N(34) = "7"
    F(35) = "XX-NO.DR.CHARGE" ; N(35) = "18" ; T(35) = "AMT":FM:"-"
    F(36) = "XX-NO.DR.FREE" ; N(36) = "19" ; T(36) = "AMT":FM:"-"
    F(37) = "XX-NO.DR.MIN.MAX" ; N(37) = "7"
    T(37) = FM:"MAXIMUM_MINIMUM"
    F(38) = "XX>NO.DR.AMT" ; N(38) = "19"
    T(38) = "AMT":FM:"-":FM:FM:FM:"R"
    F(39) = "NO.DEBIT.CATEG" ; N(39) = "6"
    T(39)<4> = "R##-###"
    CHECKFILE(39) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(40) = "NO.DEBIT.TRSDR" ; N(40) = "3"
    CHECKFILE(40) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(41) = "NO.DEBIT.TRSCR" ; N(41) = "3"
    CHECKFILE(41) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(42) = "NO.DR.TAX.CODE" ; N(42) = "2"
    CHECKFILE(42) = "TAX":FM:EB.TAX.DESCRIPTION:FM:"L...D"
    F(43) = "XX<NO.DR.TAX.RATE" ; N(43) = "11" ; T(43) = "R"
    F(44) = "XX-NO.DR.TAX.AMT" ; N(44) = "19"
    T(44) = "AMT":FM:"-":FM:FM:FM:"R"
    F(45) = "XX-NO.DR.TAXCATEG" ; N(45) = "6"
    T(45)<4> = "R##-###"
    CHECKFILE(45) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(46) = "XX-NO.DR.TAXTRSDR" ; N(46) = "3"
    CHECKFILE(46) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(47) = "XX>NO.DR.TAXTRSCR" ; N(47) = "3"
    CHECKFILE(47) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(48) = "TURNOVER.CR.CODE" ; N(48) = "2"
    CHECKFILE(48) = "TURNOVER.CREDIT":FM:IC.TCR.DESCRIPTION:FM:"L...YM"
    F(49) = "XX<TURN.CR.YR.MTH" ; N(49) = "7" ; T(49) = "YM"
    T(49)<4> = "R####-##"
    F(50) = "XX-TURN.CR.TOTAL" ; N(50) = "19" ; T(50) = "AMT":FM:"-"
    F(51) = "XX-TURN.CR.PERCT" ; N(51) = "11" ; T(51) = "R"
    F(52) = "XX-TURN.CR.FREE" ; N(52) = "19" ; T(52) = "AMT":FM:"-"
    F(53) = "XX-TURN.CR.MIN.MAX" ; N(53) = "7"
    T(53) = FM:"MAXIMUM_MINIMUM"
    F(54) = "XX>TURN.CREDIT.AMT" ; N(54) = "19"
    T(54) = "AMT":FM:"-":FM:FM:FM:"R"
    F(55) = "TURN.CREDIT.CATEG" ; N(55) = "6"
    T(55)<4> = "R##-###"
    CHECKFILE(55) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(56) = "TURN.CREDIT.TRSDR" ; N(56) = "3"
    CHECKFILE(56) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(57) = "TURN.CREDIT.TRSCR" ; N(57) = "3"
    CHECKFILE(57) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(58) = "TURN.CR.TAX.CODE" ; N(58) = "2"
    CHECKFILE(58) = "TAX":FM:EB.TAX.DESCRIPTION:FM:"L...D"
    F(59) = "XX<TURN.CR.TAX.RTE" ; N(59) = "11" ; T(59) = "R"
    F(60) = "XX-TURN.CR.TAX.AMT" ; N(60) = "19"
    T(60) = "AMT":FM:"-":FM:FM:FM:"R"
    F(61) = "XX-TRN.CR.TAXCATEG" ; N(61) = "6"
    T(61)<4> = "R##-###"
    CHECKFILE(61) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(62) = "XX-TRN.CR.TAXTRSDR" ; N(62) = "3"
    CHECKFILE(62) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(63) = "XX>TRN.CR.TAXTRSCR" ; N(63) = "3"
    CHECKFILE(63) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(64) = "TURNOVER.DR.CODE" ; N(64) = "2"
    CHECKFILE(64) = "TURNOVER.DEBIT":FM:IC.TDE.DESCRIPTION:FM:"L...YM"
    F(65) = "XX<TURN.DR.YR.MTH" ; N(65) = "7" ; T(65) = "YM"
    T(65)<4> = "R####-##"
    F(66) = "XX-TURN.DR.TOTAL" ; N(66) = "19" ; T(66) = "AMT":FM:"-"
    F(67) = "XX-TURN.DR.PERCT" ; N(67) = "11" ; T(67) = "R"
    F(68) = "XX-TURN.DR.FREE" ; N(68) = "19" ; T(68) = "AMT":FM:"-"
    F(69) = "XX-TURN.DR.MIN.MAX" ; N(69) = "7"
    T(69) = FM:"MAXIMUM_MINIMUM"
    F(70) = "XX>TURN.DEBIT.AMT" ; N(70) = "19"
    T(70) = "AMT":FM:"-":FM:FM:FM:"R"
    F(71) = "TURN.DEBIT.CATEG" ; N(71) = "6"
    T(71)<4> = "R##-###"
    CHECKFILE(71) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(72) = "TURN.DEBIT.TRSDR" ; N(72) = "3"
    CHECKFILE(72) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(73) = "TURN.DEBIT.TRSCR" ; N(73) = "3"
    CHECKFILE(73) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(74) = "TURN.DR.TAX.CODE" ; N(74) = "2"
    CHECKFILE(74) = "TAX":FM:EB.TAX.DESCRIPTION:FM:"L...D"
    F(75) = "XX<TURN.DR.TAX.RTE" ; N(75) = "11" ; T(75) = "R"
    F(76) = "XX-TURN.DR.TAX.AMT" ; N(76) = "19"
    T(76) = "AMT":FM:"-":FM:FM:FM:"R"
    F(77) = "XX-TRN.DR.TAXCATEG" ; N(77) = "6"
    T(77)<4> = "R##-###"
    CHECKFILE(77) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(78) = "XX-TRN.DR.TAXTRSDR" ; N(78) = "3"
    CHECKFILE(78) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(79) = "XX>TRN.DR.TAXTRSCR" ; N(79) = "3"
    CHECKFILE(79) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(80) = "XX<TRCHARGE.YR.MTH" ; N(80) = "7" ; T(80) = "YM"
    T(80)<4> = "R####-##"
    F(81) = "XX-XX<TRCH.CODE" ; N(81) = "3"
    F(82) = "XX-XX-NO.TRANSACT" ; N(82) = "6"
    F(83) = "XX-XX-TRANS.CHARGE" ; N(83) = "19" ; T(83) = "AMT":FM:"-"
    F(84) = "XX-XX-TRCH.PERCTG" ; N(84) = "11" ; T(84) = "R"
    F(85) = "XX-XX-TRANS.TURNOV" ; N(85) = "19" ; T(85) = "AMT":FM:"-"
    F(86) = "XX-XX-TRCH.FREE" ; N(86) = "19" ; T(86) = "AMT":FM:"-"
    F(87) = "XX-XX-TRCH.MIN.MAX" ; N(87) = "7"
    T(87) = FM:"MAXIMUM_MINIMUM"
    F(88) = "XX-XX-TRCHARGE.AMT" ; N(88) = "19"
    T(88) = "AMT":FM:"-":FM:FM:FM:"R"
    F(89) = "XX-XX-TRCH.CATEG" ; N(89) = "6"
    T(89)<4> = "R##-###"
    CHECKFILE(89) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(90) = "XX-XX-TRCH.TRSDR" ; N(90) = "3"
    CHECKFILE(90) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(91) = "XX>XX>TRCH.TRSCR" ; N(91) = "3"
    CHECKFILE(91) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(92) = "COMTRS.CHARGE.CODE" ; N(92) = "3"
    F(93) = "XX<COMTRS.YR.MTH" ; N(93) = "7" ; T(93) = "YM"
    T(93)<4> = "R####-##"
    F(94) = "XX-COMTRS.FREE" ; N(94) = "19" ; T(94) = "AMT":FM:"-"
    F(95) = "XX-COMTRS.MIN.MAX" ; N(95) = "7"
    T(95) = FM:"MAXIMUM_MINIMUM"
    F(96) = "XX>COMTRS.AMT" ; N(96) = "19"
    T(96) = "AMT":FM:"-":FM:FM:FM:"R"
    F(97) = "COMTRANSACT.CATEG" ; N(97) = "6"
    T(97)<4> = "R##-###"
    CHECKFILE(97) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(98) = "COMTRANSACT.TRSDR" ; N(98) = "3"
    CHECKFILE(98) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(99) = "COMTRANSACT.TRSCR" ; N(99) = "3"
    CHECKFILE(99) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(100)= "XX<TRCH.TAX.CODE" ; N(100)= "2"
    CHECKFILE(100)= "TAX":FM:EB.TAX.DESCRIPTION:FM:"L...D"
    F(101)= "XX-XX<TR.TAX.RATE" ; N(101)= "11" ; T(101)= "R"
    F(102)= "XX-XX-TR.TAX.AMT" ; N(102)= "19"
    T(102)= "AMT":FM:"-":FM:FM:FM:"R"
    F(103)= "XX-XX-TR.TAXCATEG" ; N(103)= "6"
    T(103)<4> = "R##-###"
    CHECKFILE(103)= "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(104)= "XX-XX-TR.TAXTRSDR" ; N(104)= "3"
    CHECKFILE(104)= "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(105)= "XX>XX>TR.TAXTRSCR" ; N(105)= "3"
    CHECKFILE(105)= "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(106)= "XX<TOTAL.CH.YR.MTH" ; N(106)= "7" ; T(106)= "YM"
    T(106)<4> = "R####-##"
    F(107)= "XX>TOTAL.CH.AMT" ; N(107)= "19"
    T(107)= "AMT":FM:"-":FM:FM:FM:"R"
    F(108)= "TOTAL.CH.CATEG" ; N(108)= "6"
    T(108)<4> = "R##-###"
    CHECKFILE(108)= "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(109)= "TOTAL.CH.TRSDR" ; N(109)= "3"
    CHECKFILE(109)= "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(110)= "TOTAL.CH.TRSCR" ; N(110)= "3"
    CHECKFILE(110)= "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(111)= "TOTAL.CH.TAX.CODE" ; N(111)= "2"
    CHECKFILE(111)= "TAX":FM:EB.TAX.DESCRIPTION:FM:"L...D"
    F(112)= "XX<TOT.CH.TAX.RATE" ; N(112)= "11" ; T(112)= "R"
    F(113)= "XX-TOT.CH.TAX.AMT" ; N(113)= "19"
    T(113)= "AMT":FM:"-":FM:FM:FM:"R"
    F(114)= "XX-TOT.CH.TAXCATEG" ; N(114)= "6"
    T(114)<4> = "R##-###"
    CHECKFILE(114)= "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    F(115)= "XX-TOT.CH.TAXTRSDR" ; N(115)= "3"
    CHECKFILE(115)= "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    F(116)= "XX>TOT.CH.TAXTRSCR" ; N(116)= "3"
    CHECKFILE(116)= "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
*------------------------------------------------------------------------
    F(117)= "CHARGE.CODE.LEVEL" ; N(117)= "3" ; T(117)= FM:"COM_IND"
    F(118)= "OFFSET.RATE" ; N(118)= "11" ; T(118)= "R"
    F(119)= "XX<OFFSET.YR.MTH" ; N(119)= "7" ; T(119)= "YM"
    T(119)<4> = "R####-##"
    F(120)= "XX-BALANCE.OFFSET" ; N(120)= "19" ; T(120)= "AMT":FM:"-"
    F(121)= "XX>AMOUNT.OFFSET" ; N(121)= "19" ; T(121)= "AMT":FM:"-"
*
* GB9900332+698 (Starts)
*
    Z = 121
*
    Z+=1 ; F(Z) = "HIGHEST.DR.CODE" ; N(Z) = "2" ; T(Z) = ""
    Z+=1 ; F(Z) = "XX<HI.DR.YR.MTH" ; N(Z) = "8" ; T(Z) = ""
    Z+=1 ; F(Z) = "XX-HIGHEST.DR.BAL" ; N(Z) = "19" ; T(Z) = "AMT"
    Z+=1 ; F(Z) = "XX>HIGHEST.DR.AMT" ; N(Z) = "19" ; T(Z) = "AMT"
    Z+=1 ; F(Z) = "HIGH.DR.CATEG" ; N(Z) = "5" ; T(Z) = ""
    Z+=1 ; F(Z) = "HIGH.DR.TRSDR" ; N(Z) = "3" ; T(Z) = ""
    Z+=1 ; F(Z) = "HIGH.DR.TRSCR" ; N(Z) = "3" ; T(Z) = ""
    Z+=1 ; F(Z) = "HIGHEST.DR.PERC" ; N(Z) = '11' ; T(Z) = 'R'
    Z+=1 ; F(Z) = "HIGHEST.DR.FREE" ; N(Z) = "19" ; T(Z) = "AMT"
    Z+=1 ; F(Z) = "HIGH.DR.MIN.MAX" ; N(Z) = "7" ; T(Z) = "A"
    Z+=1 ; F(Z) = "HI.DR.TAX.CODE" ; N(Z) = "2" ; T(Z) = ""
    Z+=1 ; F(Z) = "XX<HI.DR.TAX.RATE" ; N(Z) = "11" ; T(Z) = "R"
    Z+=1 ; F(Z) = "XX>HI.DR.TAX.AMT" ; N(Z) = "19" ; T(Z) = "AMT"
    Z+=1 ; F(Z) = "HI.DR.TAXCATEG" ; N(Z) = "5" ; T(Z) = ""
    Z+=1 ; F(Z) = "HI.DR.TAX.TRSDR" ; N(Z) = "3" ; T(Z) = ""
    Z+=1 ; F(Z) = "HI.DR.TAX.TRSCR" ; N(Z) = "3" ; T(Z) = ""
*
* GB9900332+698 (Ends)
*
*------------------------------------------------------------------------
    Z+=1 ; F(Z) = "STMT.CHG.CODE" ; N(Z) = "2"
    CHECKFILE(Z) = "ACCT.STATEMENT.CHARGE":FM:AC.ASC.DESCRIPTION:FM:"L...YM"
    Z+=1 ; F(Z) = "XX<STMT.CHG.YR.MTH" ; N(Z) = "7" ; T(Z) = "YM"
    T(Z)<4> = "R####-##"
    Z+=1 ; F(Z) = "XX-NO.STATEMENTS" ; N(Z) = "7"
    Z+=1 ; F(Z) = "XX-STMTS.CHG" ; N(Z) = "18" ; T(Z) = "AMT":FM:"-"
    Z+=1 ; F(Z) = "XX-NO.STMTS.FREE" ; N(Z) = "2"
    Z+=1 ; F(Z) = "XX-NO.STMT.COPY" ; N(Z) = "2"
    Z+=1 ; F(Z) = "XX-STMT.COPY.CHG" ; N(Z) = "18" ; T(Z) = "AMT":FM:"-"
    Z+=1 ; F(Z) = "XX-NO.STMT.SHEETS" ; N(Z) = "2"
    Z+=1 ; F(Z) = "XX-STMT.SHEETS.CHG" ; N(Z) = "18" ; T(Z) = "AMT":FM:"-"
    Z+=1 ; F(Z) = "XX-MIN.MAX.CHG" ; N(Z) = "7"
    T(Z) = FM:"MAXIMUM_MINIMUM"
    Z+=1 ; F(Z) = "XX>STMT.CHG.AMT" ; N(Z) = "19"
    T(Z) = "AMT":FM:"-":FM:FM:FM:"R"
    Z+=1 ; F(Z) = "STMT.CHG.CATEG" ; N(Z) = "6"
    T(Z)<4> = "R##-###"
    CHECKFILE(Z) = "CATEGORY":FM:EB.CAT.DESCRIPTION:FM:"L"
    Z+=1 ; F(Z) = "STMT.CHG.TRSDR" ; N(Z) = "3"
    CHECKFILE(Z) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
    Z+=1 ; F(Z) = "STMT.CHG.TRSCR" ; N(Z) = "3"
    CHECKFILE(Z) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:"L"
************************************************************************
    Z+=1 ; F(Z)= "LIQUIDITY.ACCOUNT" ; N(Z)= "16" ; T(Z)= "ACC"
    CHECKFILE(Z)= "ACCOUNT":FM:AC.CUSTOMER:FM:FM:"CUSTOMER":FM:EB.CUS.SHORT.NAME
    Z+=1 ; F(Z)= "XX.COMPENS.ACCOUNT" ; N(Z)= "16" ; T(Z)= "ACC"
    CHECKFILE(Z)= "ACCOUNT":FM:AC.CUSTOMER:FM:FM:"CUSTOMER":FM:EB.CUS.SHORT.NAME
    Z+=1 ; F(Z)= "INT.NO.BOOKING" ; N(Z)= "8" ; T(Z)= FM:"SUSPENSE_Y"
    Z+=1 ; F(Z)= "USED.MIDDLE.RATE" ; N(Z)= "11" ; T(Z)= "R"
*------------------------------------------------------------------------
    Z+=1 ; F(Z)= "TOTAL.CHARGE" ; N(Z)="19"
    T(Z)= "AMT":FM:"-":FM:FM:FM:"R"
    Z+=1 ; F(Z)= "TOTAL.TAX" ; N(Z)="19"
    T(Z)= "AMT":FM:"-":FM:FM:FM:"R"
    Z+=1 ; F(Z)= "GRAND.TOTAL" ; N(Z)="19"
    T(Z)= "AMT":FM:"-":FM:FM:FM:"R"
* GB9400210
* GB9800300 (Starts)
    Z+=1 ; F(Z) = "DEFERRED.DATE" ; N(Z) = "11"
    T(Z)<1> = "D"
* GB9800300 (Ends)
*
*
*========================================================================
*
    Z += 1 ; F(Z) = 'LIQUIDITY.CCY' ; N(Z) = '03'
    T(Z) = 'CCY'
    CHECKFILE(Z) = "CURRENCY":FM:EB.CUR.CCY.NAME:FM:'L.A'
    V = Z ; PREFIX = "IC.INFCH"
*========================================================================
    IF LEN(V$FUNCTION) > 1 THEN
        R(6) = "Amount for information only, when field TOTAL.CH.AMT "
        R(6) = R(6):"used"
        R(22) = "Amount for information only, when field TOTAL.CH.AMT "
        R(22) = R(22):"used"
        R(38) = "Amount for information only, when field TOTAL.CH.AMT "
        R(38) = R(38):"used"
        R(54) = "Amount for information only, when field TOTAL.CH.AMT "
        R(54) = R(54):"used"
        R(70) = "Amount for information only, when field TOTAL.CH.AMT "
        R(70) = R(70):"used"
        R(88) = "Amount for information only, when field COMTRS.AMT "
        R(88) = R(88):"or TOTAL.CH.AMT used"
        R(96) = "Amount for information only, when field TOTAL.CH.AMT "
        R(96) = R(96):"used"
        RETURN
* RETURN when pgm used to get parameters only
    END
*
*-------------------OPEN TRANSACTION CHARGE FILE-----------------------*
*
    F.TRANSACTION.CHARGE = ''
    FILE.TRANSACTION.CHARGE = 'F.TRANSACTION.CHARGE'
    F.TRANSACTION.CHARGE = ''
    CALL OPF(FILE.TRANSACTION.CHARGE,F.TRANSACTION.CHARGE)

*------------------------------------------------------------------------
    CALL MATRIX.UPDATE
*------------------------------------------------------------------------
*
*** Multi-Market HY9200590
*
* Call FIND.CCY.MKT with call type 1 to initialise for INTEREST and
* CHARGES.
*
    APP.ID = 'AC' ; CALL.TYPE = 1 ; RETURN.CODE = '' ; ERROR.MESSAGE = ''
    MVMT.TYPE = '' ; CCY.MKT = '' ; DEFAULT.MKT = ''
*
    CALL FIND.CCY.MKT(APP.ID,CALL.TYPE,MVMT.TYPE,CCY.MKT,DEFAULT.MKT,RETURN.CODE,ERROR.MESSAGE)
    IF RETURN.CODE THEN
        E = ERROR.MESSAGE
        CALL ERR ; RETURN
    END
*
ID.INPUT:
    CALL RECORDID.INPUT
    IF MESSAGE = "RET" THEN
        RETURN
    END
* return to PGM.SELECTION
    IF MESSAGE = "NEW FUNCTION" THEN
*========================================================================
REM "CHECK FUNCTION:
*
* Test for FUNCTION = '' removed. CI8701487
*
*========================================================================
        IF V$FUNCTION = "E" OR V$FUNCTION = "L" THEN
            CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
        END
        GOTO ID.INPUT
ID.ERROR:
        CALL ERR ; GOTO ID.INPUT
    END
*========================================================================
REM "CHECK ID OR CHANGE STANDARD ID:

    CAPITAL.DATE = FIELD(ID.NEW,'-',2)
    ID.NEW = FIELD (ID.NEW,'-', 1)

    COMI = ID.NEW
    CALL IN2ACC( '16..C','ACC')
    ID.NEW = COMI


    YCCY = ""
    CALL F.READ("F.ACCOUNT",ID.NEW,R.ACCOUNT,F.ACCOUNT,ER)
    IF NOT(ER) THEN
        IF R.ACCOUNT<AC.ARRANGEMENT.ID> THEN
            E = "AC.AC.NO.INPUT.AA"
        END
    END ELSE
        E = ER
    END

    IF E THEN
        GOTO ID.ERROR
    END
    YID.ACCT = COMI
*
* Use V-Function to create the Info-record
*
    IF V$FUNCTION = "V" THEN

        COMI = CAPITAL.DATE
        CALL IN2YM(10,'YM')
        CAPITAL.DATE = COMI

*************************************************************************
****  Obtain last capitalisation date from account record and ensure ****
****  date entered is greater than last capitalisation date and less ****
****  than or equal to next period end date.                         ****
*************************************************************************
        YLAST.CAP.DATE = R.ACCOUNT<AC.CAP.DATE.CHARGE,1>
        YLAST.CAP.DATE = YLAST.CAP.DATE<1,1>[1,6]
        YTEMP = YLAST.CAP.DATE[5,2]
        BEGIN CASE
        CASE R.COMPANY(EB.COM.CHARGE.CALCULATION) = "Y"     ;* HY9200590
            YTEMP += 12
            YTEMP = 12 * INT(YTEMP/12)
        CASE R.COMPANY(EB.COM.CHARGE.CALCULATION) = "S"
            YTEMP += 6
            YTEMP = 6 * INT(YTEMP/6)
        CASE R.COMPANY(EB.COM.CHARGE.CALCULATION) = "Q"
            YTEMP += 3
            YTEMP = 3 * INT(YTEMP/3)
        CASE OTHERWISE ; YTEMP += 1
        END CASE
        YNEXT.PER = YLAST.CAP.DATE[1,4]
        IF YTEMP > 12 THEN
            YNEXT.PER += 1
            YTEMP -= 12
        END
        IF LEN(YTEMP) = 1 THEN
            YTEMP = "0":YTEMP
        END
        YNEXT.PER := YTEMP
*--------------------------------------------------------------------*
*    MODIFICATION FOR CAPITAL.DATE IF CLEAR.FILES HAS BEEN RUN       *
*    PIF NO :- CBB8700325       K.R.BROWN                            *
*--------------------------------------------------------------------*

        IF YNEXT.PER AND YLAST.CAP.DATE THEN
            IF CAPITAL.DATE <= YLAST.CAP.DATE OR CAPITAL.DATE > YNEXT.PER THEN
                E ="IC.RTN.DATE.OUTSIDE.CURRENT.PERIOD"
                GOTO ID.ERROR
            END
        END
        CAPITAL.DATE = CAPITAL.DATE:"32"
        CALL CDT("",CAPITAL.DATE,"-01C")
        DELETE F.FILE, YID.ACCT
        CALL INT.CHARGE.ENTER(YID.ACCT,CAPITAL.DATE,"YNNNNI")
        CALL JOURNAL.UPDATE(YID.ACCT)
        GOTO ID.INPUT
    END
*
    T(5)<2,2> = YCCY ; T(6)<2,2> = YCCY ; T(12)<2,2> = YCCY
    T(19)<2,2> = YCCY ; T(20)<2,2> = YCCY ; T(22)<2,2> = YCCY
    T(28)<2,2> = YCCY ; T(35)<2,2> = YCCY ; T(36)<2,2> = YCCY
    T(38)<2,2> = YCCY ; T(44)<2,2> = YCCY ; T(50)<2,2> = YCCY
    T(52)<2,2> = YCCY ; T(54)<2,2> = YCCY ; T(60)<2,2> = YCCY
    T(66)<2,2> = YCCY ; T(68)<2,2> = YCCY ; T(70)<2,2> = YCCY
    T(76)<2,2> = YCCY ; T(83)<2,2> = YCCY ; T(85)<2,2> = YCCY
    T(86)<2,2> = YCCY ; T(88)<2,2> = YCCY ; T(94)<2,2> = YCCY
    T(96)<2,2> = YCCY ; T(102)<2,2> = YCCY ; T(107)<2,2> = YCCY
    T(113)<2,2> = YCCY ; T(120)<2,2> = YCCY ; T(121)<2,2> = YCCY
    T(125)<2,2> = YCCY ; T(128)<2,2> = YCCY ; T(130)<2,2> = YCCY
    T(132)<2,2> = YCCY
    T(140)<2,2> = YCCY ; T(141)<2,2> = YCCY ; T(142)<2,2> = YCCY
* update 'AMT'-Type with Currency
*========================================================================
    CALL RECORD.READ
    IF MESSAGE = "REPEAT" THEN
        GOTO ID.INPUT
    END
    CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================
    Z = 1
    LOOP
        X = 1
        LOOP
            TEMP.KEY = IC.STMCH.TRCH.CODE:'.':Z:'.':X
            LOCATE TEMP.KEY IN T.FIELDNO<1> SETTING POSN ELSE
                NULL
            END
            TEMP.CHARGE.KEY = R.NEW(IC.STMCH.TRCH.CODE)<1,Z,X>
        WHILE TEMP.CHARGE.KEY
            GOSUB TRAN.CHARGE.ENRI
            T.ENRI<POSN> = PASS.ENRI
            X += 1
        REPEAT
    WHILE R.NEW(IC.STMCH.TRCHARGE.YR.MTH)<1,Z>
        Z +=1
    REPEAT
*
    X = 1
    LOOP
        TEMP.KEY = IC.STMCH.COMTRS.CHARGE.CODE:'.':X
        LOCATE TEMP.KEY IN T.FIELDNO<1> SETTING POSN ELSE
            NULL
        END
        TEMP.CHARGE.KEY = R.NEW(IC.STMCH.COMTRS.CHARGE.CODE)<1,X>
    WHILE TEMP.CHARGE.KEY
        GOSUB TRAN.CHARGE.ENRI
        T.ENRI<POSN> = PASS.ENRI
        X += 1
    REPEAT
FIELD.DISPLAY.OR.INPUT:
    IF SCREEN.MODE = "MULTI" THEN
        CALL FIELD.MULTI.DISPLAY
    END ELSE
        CALL FIELD.DISPLAY
    END
*------------------------------------------------------------------------
    GOTO ID.INPUT
TRAN.CHARGE.ENRI:
*
    YID.TCH = TEMP.CHARGE.KEY[".",1,1] ; YID.GC = TEMP.CHARGE.KEY[".",2,1]
    CALL FIND.LATEST.TRAN.CHARGE(YID.TCH,YID.GC,"")
*
** If the above routine could not locate a valid transaction charge
** record it will make the field YID.TCH nulls
*
    IF YID.TCH THEN
        READV PASS.ENRI FROM F.TRANSACTION.CHARGE,YID.TCH,IC.TCH.DESCRIPTION THEN
            IF PASS.ENRI<1,LNGG> THEN
                PASS.ENRI= PASS.ENRI<1,LNGG>
            END ELSE
                PASS.ENRI = PASS.ENRI<1,1>
            END
        END
    END ELSE
        E ="IC.RTN.MISS.TRANSACTION.CHARGE.REC"
    END
    RETURN
*
*************************************************************************
END
*
*
*
*
