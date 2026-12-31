* Version 15 25/05/01  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>239</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE CORR.ACCT.CH
REM "CORR.ACCT.CH",850725-001,"MAINPGM"
*
* GB9400210- 09-05-94
*            Allow equivalent currencies, initially for ZAR/ZAL processing
*
* GB9900332 - 19/03/99
*             ADDITION OF FIELDS FOR HIGHEST DEBIT CHARGE
*             ON CHARGE FREQUENCY.
*
* 18/09/02 - GLOBUS_EN_10001159
*          Conversion Of all Error Messages to Error Codes
*
* 04/10/10 - Task - 84420
*            Replace the enterprise(customer service api)code into  Banking framework related
*            routines which reads CUSTOMER.
********************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.BALANCE.REQUIREMENT
    $INSERT I_F.CATEGORY
    $INSERT I_CustomerService_NameAddress
    $INSERT I_F.CUSTOMER
    $INSERT I_F.NUMBER.OF.CREDIT
    $INSERT I_F.NUMBER.OF.DEBIT
    $INSERT I_F.TAX
    $INSERT I_F.TRANSACTION
    $INSERT I_F.TRANSACTION.CHARGE
    $INSERT I_F.TURNOVER.CREDIT
    $INSERT I_F.TURNOVER.DEBIT
    $INSERT I_F.CURRENCY
*************************************************************************
REM "DEFINE PGM NAME (BY USING 'C/CORR.ACCT.CH/.../G9999')
*========================================================================
    MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
    ID.F = "ACCT.NO.YEAR.MONTH" ; ID.N = "26.2" ; ID.T = "A"
    ID.T<4> = "R################ # ####-##" ; ID.T<2> = "ND" ; ID.T<7> = 2
* checkfile "ACCOUNT":FM:AC.CUSTOMER:FM:FM:"CUSTOMER":FM:EB.CUS.SHORT.NAME separately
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
    CHECKFILE(81) = "TRANSACTION.CHARGE":FM:IC.TCH.DESCRIPTION:FM:"L...D"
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
    CHECKFILE(92) = "TRANSACTION.CHARGE":FM:IC.TCH.DESCRIPTION:FM:"L...D"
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
*------------------------------------------------------------------------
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
    Z+=1 ; F(Z)= "LAST.CORRECTION.NO" ; N(Z)= "3"
* GB9400210
* GB9800300 (Starts)
    Z+=1 ; F(Z) = "DEFERRED.DATE" ; N(Z) = "11"
    T(Z)<1> = "D"
* GB9800300 (Ends)
*
    Z += 1 ; F(Z) = 'LIQUIDITY.CCY' ; N(Z) = '03'
    T(Z) = 'CCY'
    CHECKFILE(Z) = "CURRENCY":FM:EB.CUR.CCY.NAME:FM:'L.A'
    V = Z ; PREFIX = "IC.CORCH"
*========================================================================
    IF LEN(V$FUNCTION) > 1 THEN
        ID.R = "aa) Input 2-16 numeric char. (incl. checkdigit) "
        ID.R = ID.R:"ACCOUNT.NUMBER or":FM
        ID.R = ID.R:"ab) Input 3-10 MNEMONIC char. (will "
        ID.R = ID.R:"be converted to ACCOUNT.NUMBER) and":FM
        ID.R = ID.R:"b) '/' and":FM
        ID.R = ID.R:"c) 1-9 date char. and":FM
        ID.R = ID.R:"d) current number (00)1...999":FM
        ID.R = ID.R:"No input b,c) = today's date":FM
        ID.R = ID.R:"No input b,c,d) = current number 1":FM
        ID.R = ID.R:"ACCOUNT.NUMBER must be an ID of ACCOUNT-record "
        ID.R = ID.R:"and relate to an ID of a CUSTOMER-record"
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
*------------------------------------------------------------------------
    CALL MATRIX.UPDATE
*------------------------------------------------------------------------
ID.INPUT:
    CALL RECORDID.INPUT
    IF MESSAGE = "RET" THEN RETURN
* return to PGM.SELECTION
    IF MESSAGE = "NEW FUNCTION" THEN
        *========================================================================
        REM "CHECK FUNCTION:
        IF V$FUNCTION = "V" THEN
            E = "IC.RTN.NO.FUNT.APP.1" ; V$FUNCTION = ""
ID.ERROR:
            CALL ERR ; GOTO ID.INPUT
        END
        *========================================================================
        IF V$FUNCTION = "E" OR V$FUNCTION = "L" THEN
            CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
        END
        GOTO ID.INPUT
    END
*========================================================================
REM "CHECK ID OR CHANGE STANDARD ID:
    CONVERT "-" TO "" IN COMI
* cancel '-' (part of mask only)
    COMI2 = FIELD(COMI,"-",2,99) ; COMI = FIELD(COMI,"-",1)
    CALL IN2ACC(16.2,"ACC")
    IF ETEXT <> "" THEN E = ETEXT ; GOTO ID.ERROR
    YACCOUNT = COMI ; ID.NEW = COMI:"-" ; COMI = COMI2
    IF COMI = "" THEN
        YDATE = TODAY ; YNO = 1
    END ELSE
        X = LEN(COMI)
        IF X < 4 THEN
            YNO = COMI ; YDATE = TODAY
        END ELSE
            COMI := '01'
            CALL IN2D(8,"D")
            COMI = COMI[1,(LEN(COMI)-2)]
            IF ETEXT <> "" THEN E = ETEXT ; GOTO ID.ERROR
        END
    END
    V$DISPLAY = TRIMF(FMT(ID.NEW,"R################ # "):COMI[7,2]:" ":FIELD(T.REMTEXT(19)," ",COMI[5,2]):" ":COMI[1,4])
    ID.NEW = ID.NEW:COMI
    CUSTOMER.NO = ''
    CHECKFILE2 = "ACCOUNT":FM:AC.CUSTOMER
    CALL DBR(CHECKFILE2,YACCOUNT,CUSTOMER.NO)
* get the SHORT.NAME of customer related to account
    customerId = CUSTOMER.NO
    customerName = ''
    prefLang = LNGG
    CALL CustomerService.getNameAddress(customerId, prefLang, customerName)

    IF ETEXT <> "" THEN
        E = ETEXT
        GOTO ID.ERROR
    END
* assigned customer's short name to ID.ENRI varible to get enrichment to id.
    ID.ENRI = customerName<NameAddress.shortName>

    YCCY = ""
    CALL DBR("ACCOUNT":FM:AC.CURRENCY:FM:"..S",YACCOUNT,YCCY)
    IF ETEXT <> "" THEN
        E = ETEXT
        GOTO ID.ERROR
    END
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
    T(126)<2,2> = YCCY ; T(127)<2,2> = YCCY ; T(128)<2,2> = YCCY
* update 'AMT'-Type with Currency
*========================================================================
    CALL RECORD.READ
    IF MESSAGE = "REPEAT" THEN GOTO ID.INPUT
    CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================
FIELD.DISPLAY.OR.INPUT:
    IF SCREEN.MODE = "MULTI" THEN CALL FIELD.MULTI.DISPLAY
    ELSE CALL FIELD.DISPLAY
*------------------------------------------------------------------------
    GOTO ID.INPUT
*************************************************************************
    END

