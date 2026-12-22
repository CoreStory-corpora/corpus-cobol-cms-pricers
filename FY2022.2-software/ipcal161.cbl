000010 IDENTIFICATION DIVISION.                                         00001000
000020 PROGRAM-ID.    IPCAL161.                                         00002021
000030*AUTHOR.        CMS.                                              00003000
000040*REMARKS.       CMS.                                              00004000
000050******************************************************************00005000
000060*  FIRST IPF STARTED 01/01/2005                                  *00006000
000070*  NEW IPF YEAR WILL START IN OCTOBER OF ANY GIVE YEAR           *00007000
000080******************************************************************00008000
000090*  CHANGE IN THIS PROGRAM EFFECTIVE 10/01/2015 ARE:              *00009000
000100*  -- CONVERTED TO USE ICD-10 CODES                              *00010000
000101*  -- ADDED TABLE LOOK UP FOR SPECIFIC PROVIDER CHECK            *00010100
000102*  -- NO COMORBIDITY CHANGES                                     *00010200
000110*  -- RATES ONLY                                                 *00011000
000120*     IF THE HOSP-QUAL-IND IS EQUAL TO '1'                       *00012000
000130*        MOVE 0743.73  TO IPF-BUDGNUT-RATE-AMT                   *00013005
000140*        MOVE 0320.19  TO IPF-ECT-RATE-AMT                       *00014005
000150*     ELSE                                                       *00015000
000160*        MOVE 0729.10  TO IPF-BUDGNUT-RATE-AMT                   *00016005
000170*        MOVE 0313.89  TO IPF-ECT-RATE-AMT                       *00017005
000180*     END-IF.                                                    *00018000
000190*     MOVE 9580.00  TO IPF-OUTL-THRES-AMT.                       *00019005
000200*     MOVE 0.75200  TO IPF-LABOR-SHARE.                          *00020005
000210*     MOVE 0.24800  TO IPF-NLABOR-SHARE.                         *00021005
000220******************************************************************00022000
000230 DATE-COMPILED.                                                   00023000
000240 ENVIRONMENT DIVISION.                                            00024000
000250 CONFIGURATION SECTION.                                           00025000
000260 SOURCE-COMPUTER.            IBM-370.                             00026000
000270 OBJECT-COMPUTER.            IBM-370.                             00027000
000280 INPUT-OUTPUT  SECTION.                                           00028000
000290 FILE-CONTROL.                                                    00029000
000300     EJECT                                                        00030000
000310 DATA DIVISION.                                                   00031000
000320 FILE SECTION.                                                    00032000
000330                                                                  00033000
000340 WORKING-STORAGE SECTION.                                         00034000
000350 01  W-STORAGE-REF                  PIC X(46)  VALUE              00035000
000360     'IPCAL161      - W O R K I N G   S T O R A G E'.             00036022
000370 01  CAL-VERSION                    PIC X(05)  VALUE 'C16.1'.     00037022
000380***************************************************************   00038000
000390***************************************************************   00039000
000391 01  WS-IPF-GEO-RURAL-ADJ    PIC 9(01)V9(03).                     00039107
000400 01  SUB                     PIC 999   VALUE 0.                   00040000
000410 01  SUB2                    PIC 999   VALUE 0.                   00041000
000420 01  DAYS-UPTO-21            PIC 9(05) VALUE 0.                   00042000
000430 01  DAYS-OVER-21            PIC 9(05) VALUE 0.                   00043000
000440 01  DAYS-UPTO-9             PIC 9(05) VALUE 0.                   00044000
000450 01  DAYS-OVER-9             PIC 9(05) VALUE 0.                   00045000
000460 01  X1                      PIC 9(05)  COMP SYNC VALUE 0.        00046000
000470 01  X2                      PIC 9(05)  COMP SYNC VALUE 0.        00047000
000480 01  HOLDADJ                 PIC 9(02)V9(4)  COMP SYNC VALUE 0.   00048000
000490 01  WK-FED-PORTION          PIC 9(07)V9(2)  VALUE 0.             00049000
000500 01  WK-TEACH-PORTION        PIC 9(07)V9(2)  VALUE 0.             00050000
000510 01  WK-PER-DIEM-AMT         PIC 9(07)V9(2)  VALUE 0.             00051000
000520 01  WK-ADJ-PER-DIEM-STEP1   PIC 9(07)V9(2)  VALUE 0.             00052000
000530 01  WK-ADJ-PER-DIEM-STEP2   PIC 9(07)V9(2)  VALUE 0.             00053000
000540 01  WK-TOTAL-LOS            PIC 9(03) VALUE 0.                   00054000
000550 01  SW-CATS.                                                     00055000
000560     05 SW-STOP-CATS         PIC X     VALUE SPACE.               00056000
000570     05 SW-CAT1              PIC X     VALUE SPACE.               00057000
000580     05 SW-CAT2              PIC X     VALUE SPACE.               00058000
000590     05 SW-CAT3              PIC X     VALUE SPACE.               00059000
000600     05 SW-CAT4              PIC X     VALUE SPACE.               00060000
000610     05 SW-CAT5              PIC X     VALUE SPACE.               00061000
000620     05 SW-CAT6              PIC X     VALUE SPACE.               00062000
000630     05 SW-CAT6P             PIC X     VALUE SPACE.               00063000
000640     05 SW-CAT7              PIC X     VALUE SPACE.               00064000
000650     05 SW-CAT8              PIC X     VALUE SPACE.               00065000
000660     05 SW-CAT9              PIC X     VALUE SPACE.               00066000
000670     05 SW-CAT10             PIC X     VALUE SPACE.               00067000
000680     05 SW-CAT11             PIC X     VALUE SPACE.               00068000
000690     05 SW-CAT12             PIC X     VALUE SPACE.               00069000
000700     05 SW-CAT13             PIC X     VALUE SPACE.               00070000
000710     05 SW-CAT14             PIC X     VALUE SPACE.               00071000
000720     05 SW-CAT15             PIC X     VALUE SPACE.               00072000
000730     05 SW-CAT16             PIC X     VALUE SPACE.               00073000
000740     05 SW-CAT17             PIC X     VALUE SPACE.               00074000
000750                                                                  00075000
000751     EJECT                                                        00075111
000752***************************************************************   00075211
000753*    COMORBIDITY TABLES                                       *   00075320
000754***************************************************************   00075411
000755     COPY COMORB16.                                               00075520
000756                                                                  00075620
000757     EJECT                                                        00075720
000758***************************************************************   00075820
000759*    RURAL TO URBAN PROVIDERS                                 *   00075920
000760***************************************************************   00076020
000761     COPY R2UPROVS.                                               00076120
000770                                                                  00077020
000834******************************************************************00083407
000835***    INREC IS A SKEL OF FILE TO BE USED   FOR TESTING ONLY      00083507
000836*          OR IT IS THE CODE PASSED FROM PRICER                   00083607
000837***************************************************************   00083707
000838                                                                  00083807
000839 01  WK-COMORBIDITY-DATA.                                         00083907
000840     05  DDX.                                                     00084007
000841         10  DDXX         OCCURS 25 TIMES.                        00084107
000842             20 WK-DDXX1     PIC X.                               00084200
000850             20 WK-DDXX2     PIC X.                               00085000
000860             20 WK-DDXX3     PIC X.                               00086000
000870             20 WK-DDXX4     PIC X.                               00087000
000880             20 WK-DDXX5     PIC X.                               00088000
000890             20 WK-DDXX6     PIC X.                               00089000
000900             20 WK-DDXX7     PIC X.                               00090000
000910     05  SRG.                                                     00091000
000920         10  SRGX         PIC X(07)  OCCURS 25 TIMES.             00092000
000930                                                                  00093000
000940*01  OUT-DDXX-ZERO.                                               00094000
000950*    05  OUT-Z-DDXX1          PIC X.                              00095000
000960*    05  OUT-Z-DDXX2          PIC X.                              00096000
000970*    05  OUT-Z-DDXX3          PIC X.                              00097000
000980*    05  OUT-Z-DDXX4          PIC X.                              00098000
000990*    05  OUT-Z-DDXX5          PIC X.                              00099000
001000*    05  OUT-Z-DDXX6          PIC X.                              00100000
001010*    05  OUT-Z-DDXX7          PIC X.                              00101000
001020                                                                  00102000
001030***************************************************************   00103000
001040 01  DRG-FACTOR-TABLE.                                            00104000
001050     02  TB-DRG-DATA.                                             00105000
001060         10  FILLER      PIC X(07) VALUE '056 105'.               00106000
001070         10  FILLER      PIC X(07) VALUE '057 105'.               00107000
001080         10  FILLER      PIC X(07) VALUE '080 107'.               00108000
001090         10  FILLER      PIC X(07) VALUE '081 107'.               00109000
001100         10  FILLER      PIC X(07) VALUE '876 122'.               00110000
001110         10  FILLER      PIC X(07) VALUE '880 105'.               00111000
001120         10  FILLER      PIC X(07) VALUE '881 099'.               00112000
001130         10  FILLER      PIC X(07) VALUE '882 102'.               00113000
001140         10  FILLER      PIC X(07) VALUE '883 102'.               00114000
001150         10  FILLER      PIC X(07) VALUE '884 103'.               00115000
001160         10  FILLER      PIC X(07) VALUE '885 100'.               00116000
001170         10  FILLER      PIC X(07) VALUE '886 099'.               00117000
001180         10  FILLER      PIC X(07) VALUE '887 092'.               00118000
001190         10  FILLER      PIC X(07) VALUE '894 097'.               00119000
001200         10  FILLER      PIC X(07) VALUE '895 102'.               00120000
001210         10  FILLER      PIC X(07) VALUE '896 088'.               00121000
001220         10  FILLER      PIC X(07) VALUE '897 088'.               00122000
001230     02  TB-DRG-DATA2 REDEFINES TB-DRG-DATA OCCURS 17             00123000
001240             ASCENDING KEY IS TB-DRG-CODE                         00124000
001250             INDEXED BY DRGSUB.                                   00125000
001260          05  TB-DRG-CODE           PIC XXX.                      00126000
001270          05  TB-DRG-ADJUSTMENTS  OCCURS 1.                       00127000
001280              10  FILLER            PIC X.                        00128000
001290              10  TB-DRG-FACTOR     PIC 9V99.                     00129000
001300                                                                  00130000
001310***************************************************************   00131000
001311* UPDATED WITH ICD10 CODES FOR FY 2015 RELEASE                *   00131100
001312***************************************************************   00131200
001313 01  CODE-FIRST-TABLE.                                            00131300
001314     02  TB-FST-DATA.                                             00131400
001315         10  FILLER      PIC X(11) VALUE 'F0150   103'.           00131500
001316         10  FILLER      PIC X(11) VALUE 'F0151   103'.           00131600
001317         10  FILLER      PIC X(11) VALUE 'F0280   103'.           00131700
001318         10  FILLER      PIC X(11) VALUE 'F0281   103'.           00131800
001319         10  FILLER      PIC X(11) VALUE 'F04     103'.           00131900
001320         10  FILLER      PIC X(11) VALUE 'F05     105'.           00132000
001321         10  FILLER      PIC X(11) VALUE 'F060    103'.           00132100
001322         10  FILLER      PIC X(11) VALUE 'F061    103'.           00132200
001323         10  FILLER      PIC X(11) VALUE 'F062    103'.           00132300
001324         10  FILLER      PIC X(11) VALUE 'F0630   103'.           00132400
001325         10  FILLER      PIC X(11) VALUE 'F0631   103'.           00132500
001326         10  FILLER      PIC X(11) VALUE 'F0632   103'.           00132600
001327         10  FILLER      PIC X(11) VALUE 'F0633   103'.           00132700
001328         10  FILLER      PIC X(11) VALUE 'F0634   103'.           00132800
001329         10  FILLER      PIC X(11) VALUE 'F064    103'.           00132900
001330         10  FILLER      PIC X(11) VALUE 'F068    105'.           00133000
001331* FOR FY17, CHANGE THE F068 VALUE TO 103 FROM 105                 00133000
001332         10  FILLER      PIC X(11) VALUE 'F4542   102'.           00133100
001333     02  TB-FST-DATA2 REDEFINES TB-FST-DATA OCCURS 17             00133200
001334             ASCENDING KEY IS TB-FST-CODE                         00133300
001335             INDEXED BY FSTSUB.                                   00133400
001336          05  TB-FST-CODE           PIC X(07).                    00133500
001337          05  TB-FST-ADJUSTMENTS  OCCURS 1.                       00133600
001338              10  FILLER            PIC X.                        00133700
001339              10  TB-FST-FACTOR     PIC 9V99.                     00133800
001340                                                                  00133900
001341***************************************************************   00134000
001350 01  DAY-ADJUSTMENTS.                                             00135000
001360     02  DAY-VALUES.                                              00136000
001370         10  DAY1        PIC XXX  VALUE '000'.                    00137000
001380         10  DAY2        PIC XXX  VALUE '112'.                    00138000
001390         10  DAY3        PIC XXX  VALUE '108'.                    00139000
001400         10  DAY4        PIC XXX  VALUE '105'.                    00140000
001500         10  DAY5        PIC XXX  VALUE '104'.                    00150000
001600         10  DAY6        PIC XXX  VALUE '102'.                    00160000
001700         10  DAY7        PIC XXX  VALUE '101'.                    00170000
001710         10  DAY8        PIC XXX  VALUE '101'.                    00171000
001720         10  DAY9        PIC XXX  VALUE '100'.                    00172000
001730         10  DAY10       PIC XXX  VALUE '100'.                    00173000
001740         10  DAY11       PIC XXX  VALUE '099'.                    00174000
001750         10  DAY12       PIC XXX  VALUE '099'.                    00175000
001760         10  DAY13       PIC XXX  VALUE '099'.                    00176000
001770         10  DAY14       PIC XXX  VALUE '099'.                    00177000
001780         10  DAY15       PIC XXX  VALUE '098'.                    00178000
001790         10  DAY16       PIC XXX  VALUE '097'.                    00179000
001800         10  DAY17       PIC XXX  VALUE '097'.                    00180000
001810         10  DAY18       PIC XXX  VALUE '096'.                    00181000
001820         10  DAY19       PIC XXX  VALUE '095'.                    00182000
001830         10  DAY20       PIC XXX  VALUE '095'.                    00183000
001840         10  DAY21       PIC XXX  VALUE '095'.                    00184000
001850         10  DAY21-OVER  PIC XXX  VALUE '092'.                    00185000
001860     02  DAY-VALUES2 REDEFINES DAY-VALUES OCCURS 22.              00186000
001870         10 DAY-VALUE2   PIC 9V99.                                00187000
052717     EJECT                                                        05271700
052718 LINKAGE SECTION.                                                 05271800
052719                                                                  05271900
052720***************************************************************   05272000
052721*    THIS DATA IS CALCULATED BY THIS PPCAL  SUBROUTINE        *   05272100
052722*    AND PASSED BACK TO THE CALLING PROGRAM                   *   05272200
052723*            RETURN CODE VALUES (IPF-RTC)                     *   05272300
052724*                                                             *   05272400
052725*            IPF-RTC 00-49 = HOW THE BILL WAS PAID            *   05272500
052726*                                                             *   05272600
052727*              00 = PAID NORMAL IPF PAYMENT                   *   05272700
052728*              02 = PAID AS A COST-OUTLIER                    *   05272800
052729*              03 = PRIOR DAYS BILL - VARIABLE PER DIEM       *   05272900
052730*              04 = COMBO OF '02' AND '03'                    *   05273000
052731*              60 = DRG NOT FOUND, CODES FIRST TABLE LOOK UP  *   05273100
052732*                                                             *   05273200
052733*                                                             *   05273300
052734*            IPF-RTC 50-99 = WHY THE BILL WAS NOT PAID        *   05273400
052735*              51 = NO PROVIDER SPECIFIC INFO FOUND           *   05273500
052736*              52 = INVALID CBSA# IN PROVIDER FILE            *   05273600
052737*                   OR INVALID WAGE INDEX                     *   05273700
052738*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *   05273800
052739*              54 = BILL-DRG INVALID                              05273900
052740*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *   05274000
052741*                                      OR                     *   05274100
052742*                   DISCHARGE DATE < CBSA EFF START DATE      *   05274200
052743*                                      OR                     *   05274300
052744*                   DISCHARGE DATE > 20060630 START CBSA AND  *   05274400
052745*                 SELECTED PROV EFF DATE < 20060701 START CBSA*   05274500
052746*                   FOR PPS                                   *   05274600
052747*              56 = INVALID LENGTH OF STAY                    *   05274700
052748*              57 = INVALID AGE                               *   05274800
052749*              58 = INVALID PPS FED BLEND INDICATOR           *   05274900
052750*              98 = CANNOT PROCESS BILL OUTSIDE THIS VERSION  *   05275000
052751***************************************************************   05275100
052752*******************************************************           05275200
052753*    PASSED FROM IPDRV                                *           05275300
052754*******************************************************           05275400
052755 01  BILL-INPUT-DATA.                                             05275500
052756     05  BILL-IN-DATA.                                            05275600
052757         10  BILL-NPI-NUMBER.                                     05275700
052758             15  BILL-NPI            PIC X(08).                   05275800
052759             15  BILL-NPI-FILLER     PIC X(02).                   05275900
052760         10  BILL-PROVIDER-NO        PIC X(06).                   05276000
052770         10  BILL-HIC-NO             PIC X(12).                   05277000
052780         10  BILL-DISCHARGE-DATE.                                 05278000
052790             15  BILL-D-CC           PIC 9(02).                   05279000
052800             15  BILL-D-YY           PIC 9(02).                   05280000
052810             15  BILL-D-MM           PIC 9(02).                   05281000
052820             15  BILL-D-DD           PIC 9(02).                   05282000
052830         10  BILL-PATIENT-STATUS     PIC X(02).                   05283000
052840         10  BILL-AGE                PIC 9(03).                   05284000
052850         10  BILL-DRG                PIC 9(03).                   05285000
052860         10  BILL-LOS                PIC 9(05).                   05286000
052870         10  BILL-OUTL-OCCUR-IND     PIC X(01).                   05287000
052880         10  BILL-SRC-OF-ADMISSION   PIC X(01).                   05288000
052890         10  BILL-ECT-NO-OF-UNITS    PIC 9(03).                   05289000
052900         10  BILL-CHARGES-CLAIMED    PIC 9(07)V9(02).             05290000
052910         10  BILL-DIAG-PROC-DATA.                                 05291000
052920             15  BILL-OTHER-DIAG-DATA   OCCURS 25 TIMES.          05292000
052930                 20  BILL-DDXX-1ST     PIC X.                     05293000
052940                 20  FILLER            PIC X(06).                 05294000
052950             15  BILL-OTHER-PROC-DATA PIC X(07)  OCCURS 25 TIMES. 05295000
052960         10  BILL-PRIOR-DAYS         PIC 9(03).                   05296000
052970*******************************************************           05297000
052980*    PASSED AND RETURNED BY IPCAL                     *           05298000
052990*******************************************************           05299000
053000 01  IPF-DATA-VARIABLES.                                          05300000
053010         10  IPF-RTC                 PIC 9(02).                   05301000
053020         10  IPF-MSA-CBSA            PIC X(05).                   05302000
053030         10  IPF-MSA-CODE REDEFINES IPF-MSA-CBSA.                 05303000
053040             15  IPF-MSA             PIC X(04).                   05304000
053050             15  FILLER              PIC X.                       05305000
053060         10  IPF-CBSA-CODE REDEFINES IPF-MSA-CBSA.                05306000
053070             15  IPF-CBSA            PIC X(05).                   05307000
053080         10  IPF-WAGE-INDEX          PIC 9(02)V9(04).             05308000
053090         10  IPF-LABOR-SHARE         PIC 9(01)V9(05).             05309000
053100         10  IPF-NLABOR-SHARE        PIC 9(01)V9(05).             05310000
053110         10  IPF-COLA                PIC 9(01)V9(03).             05311000
053120         10  IPF-STD-FACTOR          PIC 9(01)V9(05).             05312000
053130         10  IPF-COMORB-FACTOR       PIC 9(01)V9(05).             05313000
053140         10  IPF-AGE-ADJ             PIC 9(01)V9(02).             05314000
053150         10  IPF-DRG-FACTOR          PIC 9(01)V9(02).             05315000
053160         10  IPF-GEO-RURAL-ADJ       PIC 9(01)V9(02).             05316000
053170         10  IPF-EMERG-ADJ           PIC 9(01)V9(02).             05317000
053180         10  IPF-TEACH-ADJ           PIC 9(01)V9(02).             05318000
053190         10  IPF-FED-PPS-BLEND-IND   PIC X.                       05319000
053200         10  IPF-CAL-VERSION         PIC X(05).                   05320000
053210         10  IPF-CSTCHG-RATIO        PIC 9(01)V9(03).             05321000
053220         10  FILLER                  PIC X(08).                   05322000
053230                                                                  05323000
053240*******************************************************           05324000
053250*    PASSED AND RETURNED BY IPCAL                     *           05325000
053260*******************************************************           05326000
053270 01  IPF-ADDITIONAL-VARIABLES.                                    05327000
053280     02  IPF-MF-VARIABLES.                                        05328000
053290         10  IPF-100PCT-STOPLOS-AMT      PIC 9(07)V9(02).         05329000
053300         10  IPF-TOT-PAYMENT             PIC 9(07)V9(02).         05330000
053310         10  IPF-FED-PAYMENT             PIC 9(07)V9(02).         05331000
053320         10  IPF-FAC-PAYMENT             PIC 9(07)V9(02).         05332000
053330         10  IPF-ECT-PAYMENT             PIC 9(07)V9(02).         05333000
053340         10  IPF-OUTLIER-PAYMENT         PIC 9(07)V9(02).         05334000
053350         10  IPF-OUTL-COST               PIC 9(07)V9(02).         05335000
053360         10  IPF-OUTL-ADJ-COST           PIC 9(07)V9(02).         05336000
053370         10  IPF-OUTL-PER-DIEM-AMT       PIC 9(07)V9(02).         05337000
053380         10  IPF-OUTL-THRES-AMT          PIC 9(07)V9(02).         05338000
053390         10  IPF-OUTL-THRES-ADJ-AMT      PIC 9(07)V9(02).         05339000
053400         10  IPF-ADJUSTED-PER-DIEM-AMT   PIC 9(07)V9(02).         05340000
053410         10  IPF-WAGE-ADJ-AMT            PIC 9(07)V9(02).         05341000
053420         10  IPF-LABOR-BASE-AMT          PIC 9(07)V9(05).         05342000
053430         10  IPF-NLABOR-BASE-AMT         PIC 9(07)V9(05).         05343000
053440         10  IPF-OUTL-LABOR-BASE-AMT     PIC 9(07)V9(05).         05344000
053450         10  IPF-OUTL-NLABOR-BASE-AMT    PIC 9(07)V9(05).         05345000
053460         10  IPF-BUDGNUT-RATE-AMT        PIC 9(05)V9(02).         05346000
053470         10  IPF-ECT-RATE-AMT            PIC 9(05)V9(02).         05347000
053480         10  IPF-TEACH-PAYMENT           PIC 9(07)V9(02).         05348000
053490         10  FILLER                      PIC X(01).               05349000
053500      02 IPF-PC-VARIABLES.                                        05350000
053510         10  IPF-PC-DATA                 PIC X(44).               05351000
053520                                                                  05352000
053530 01  PRICER-OPT-VERS-SW.                                          05353000
053540     02  PRICER-OPTION-SW          PIC X(01).                     05354000
053550         88  VARIABLES                  VALUE 'S'.                05355000
053560         88  PROV-RECORD-PASSED         VALUE 'P'.                05356000
053570         88  ALL-TABLES-PASSED          VALUE 'B'.                05357000
053580         88  PC-PRICER                  VALUE 'C'.                05358000
053590     02  IPF-VERSIONS.                                            05359000
053600         10  IPDRV-VERSION         PIC X(05).                     05360000
053610                                                                  05361000
053620**************************************************************    05362000
053630*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BACK FROM *    05363000
053640*      THE IPCAL056 PROGRAM FOR PROCESSING                   *    05364000
053650**************************************************************    05365000
053660 01  PROV-NEW-HOLD.                                               05366000
053670     02  PROV-NEWREC-HOLD1.                                       05367000
053680         05  P-NEW-NPI10.                                         05368000
053690             10  P-NEW-NPI8             PIC X(08).                05369000
053700             10  P-NEW-NPI-FILLER       PIC X(02).                05370000
053710         05  P-NEW-PROVIDER-NO.                                   05371000
053720             88  P-NEW-DSH-ADJ-PROVIDERS                          05372000
053730                             VALUE '180049' '190044' '190144'     05373000
053740                                   '190191' '330047' '340085'     05374000
053750                                   '370016' '370149' '420043'.    05375000
053760             10  P-NEW-STATE            PIC 9(02).                05376000
053770             10  FILLER                 PIC X(04).                05377000
053780         05  P-NEW-DATE-DATA.                                     05378000
053790             10  P-NEW-EFF-DATE.                                  05379000
053800                 15  P-NEW-EFF-DT-CC    PIC 9(02).                05380000
053810                 15  P-NEW-EFF-DT-YY    PIC 9(02).                05381000
053820                 15  P-NEW-EFF-DT-MM    PIC 9(02).                05382000
053830                 15  P-NEW-EFF-DT-DD    PIC 9(02).                05383000
053840             10  P-NEW-FY-BEGIN-DATE.                             05384000
053850                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).                05385000
053860                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).                05386000
053870                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).                05387000
053880                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).                05388000
053890             10  P-NEW-REPORT-DATE.                               05389000
053900                 15  P-NEW-REPORT-DT-CC PIC 9(02).                05390000
053910                 15  P-NEW-REPORT-DT-YY PIC 9(02).                05391000
053920                 15  P-NEW-REPORT-DT-MM PIC 9(02).                05392000
053930                 15  P-NEW-REPORT-DT-DD PIC 9(02).                05393000
053940             10  P-NEW-TERMINATION-DATE.                          05394000
053950                 15  P-NEW-TERM-DT-CC   PIC 9(02).                05395000
053960                 15  P-NEW-TERM-DT-YY   PIC 9(02).                05396000
053970                 15  P-NEW-TERM-DT-MM   PIC 9(02).                05397000
053980                 15  P-NEW-TERM-DT-DD   PIC 9(02).                05398000
053990         05  P-NEW-WAIVER-CODE          PIC X(01).                05399000
054000             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              05400000
054010         05  P-NEW-INTER-NO             PIC 9(05).                05401000
054020         05  P-NEW-PROVIDER-TYPE        PIC X(02).                05402000
054030             88  P-N-SOLE-COMMUNITY-PROV    VALUE '01' '11'.      05403000
054040             88  P-N-REFERRAL-CENTER        VALUE '07' '11'       05404000
054050                                                  '15' '17'       05405000
054060                                                  '22'.           05406000
054070             88  P-N-INDIAN-HEALTH-SERVICE  VALUE '08'.           05407000
054080             88  P-N-REDESIGNATED-RURAL-YR1 VALUE '09'.           05408000
054090             88  P-N-REDESIGNATED-RURAL-YR2 VALUE '10'.           05409000
054100             88  P-N-SOLE-COM-REF-CENT      VALUE '11'.           05410000
054110             88  P-N-MDH-REBASED-FY90       VALUE '14' '15'.      05411000
054120             88  P-N-MDH-RRC-REBASED-FY90   VALUE '15'.           05412000
054130             88  P-N-SCH-REBASED-FY90       VALUE '16' '17'.      05413000
054140             88  P-N-SCH-RRC-REBASED-FY90   VALUE '17'.           05414000
054150             88  P-N-MEDICAL-ASSIST-FACIL   VALUE '18'.           05415000
054160             88  P-N-EACH                   VALUE '21' '22'.      05416000
054170             88  P-N-EACH-REFERRAL-CENTER   VALUE '22'.           05417000
054180             88  P-N-NHCMQ-II-SNF           VALUE '32'.           05418000
054190             88  P-N-NHCMQ-III-SNF          VALUE '33'.           05419000
054200         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).                05420000
054210             88  P-N-NEW-ENGLAND            VALUE  1.             05421000
054220             88  P-N-MIDDLE-ATLANTIC        VALUE  2.             05422000
054230             88  P-N-SOUTH-ATLANTIC         VALUE  3.             05423000
054240             88  P-N-EAST-NORTH-CENTRAL     VALUE  4.             05424000
054250             88  P-N-EAST-SOUTH-CENTRAL     VALUE  5.             05425000
054260             88  P-N-WEST-NORTH-CENTRAL     VALUE  6.             05426000
054270             88  P-N-WEST-SOUTH-CENTRAL     VALUE  7.             05427000
054280             88  P-N-MOUNTAIN               VALUE  8.             05428000
054290             88  P-N-PACIFIC                VALUE  9.             05429000
054300         05  P-NEW-CURRENT-DIV   REDEFINES                        05430000
054310                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).         05431000
054320             88  P-N-VALID-CENSUS-DIV    VALUE 1 THRU 9.          05432000
054330         05  P-NEW-MSA-DATA.                                      05433000
054340             10  P-NEW-CHG-CODE-INDEX       PIC X.                05434000
054350             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 05435000
054360             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   05436000
054370                             P-NEW-GEO-LOC-MSAX  PIC 9(04).       05437000
054380             10  P-NEW-GEO REDEFINES                              05438000
054390                                 P-NEW-GEO-LOC-MSAX.              05439000
054400                 15  P-NEW-GEO-RURAL-1ST.                         05440000
054410                     20  P-NEW-GEO-RURAL  PIC XX.                 05441000
054420                         88  P-NEW-GEO-MSAX-RURAL VALUE '  '.     05442000
054430                 15  P-NEW-GEO-RURAL-2ND        PIC XX.           05443000
054440             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 05444000
054450             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 05445000
054460             10  P-NEW-STAND-AMT-LOC-MSA9                         05446000
054470       REDEFINES P-NEW-STAND-AMT-LOC-MSA.                         05447000
054480                 15  P-NEW-RURAL-1ST.                             05448000
054490                     20  P-NEW-STAND-RURAL  PIC XX.               05449000
054500                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    05450000
054510                 15  P-NEW-RURAL-2ND        PIC XX.               05451000
054520         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                    05452000
054530                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           05453000
054540                 88  P-NEW-SCH-YR82       VALUE   '82'.           05454000
054550                 88  P-NEW-SCH-YR87       VALUE   '87'.           05455000
054560         05  P-NEW-LUGAR                    PIC X.                05456000
054570         05  P-NEW-TEMP-RELIEF-IND          PIC X.                05457000
054580         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                05458000
054590         05  FILLER                         PIC X(05).            05459000
054600     02  PROV-NEWREC-HOLD2.                                       05460000
054610         05  P-NEW-VARIABLES.                                     05461000
054620             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).        05462000
054630             10  P-NEW-COLA              PIC  9(01)V9(03).        05463000
054640             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).        05464000
054650             10  P-NEW-BED-SIZE          PIC  9(05).              05465000
054660             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).        05466000
054670             10  P-NEW-CMI               PIC  9(01)V9(04).        05467000
054680             10  P-NEW-SSI-RATIO         PIC  V9(04).             05468000
054690             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).             05469000
054700             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).              05470000
054710             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).        05471000
054720             10  P-NEW-DSH-PERCENT       PIC  V9(04).             05472000
054730             10  P-NEW-FYE-DATE          PIC  X(08).              05473000
054740         05  P-NEW-CBSA-DATA.                                     05474000
054750             10  P-NEW-CBSA-SPEC-PAY-IND   PIC X.                 05475000
054760             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.                 05476000
054770             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.  05477000
054780             10  P-NEW-CBSA-GEO-LOCX REDEFINES                    05478000
054790                 P-NEW-CBSA-GEO-LOC.                              05479000
054800                 15  P-NEW-CBSA-GEO-RURAL-1ST.                    05480000
054810                     20  P-NEW-CBSA-GEO-RURAL  PIC XXX.           05481000
054820                         88  P-NEW-CBSA-GEO-RURAL-CHECK           05482000
054830                             VALUE '   '.                         05483000
054840                 15  P-NEW-CBSA-GEO-RURAL-2ND PIC XX.             05484000
054850             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.  05485000
054860             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.  05486000
054870             10  P-NEW-CBSA-SPEC-WI        PIC 9(02)V9(04).       05487000
054880             10  P-NEW-CBSA-SPEC-WI-N  REDEFINES                  05488000
054890                 P-NEW-CBSA-SPEC-WI        PIC 9(06).             05489000
054900     02  PROV-NEWREC-HOLD3.                                       05490000
054910         05  P-NEW-PASS-AMT-DATA.                                 05491000
054920             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.          05492000
054930             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.          05493000
054940             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.          05494000
054950             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          05495000
054960         05  P-NEW-CAPI-DATA.                                     05496000
054970             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 05497000
054980             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          05498000
054990             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          05499000
055000             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        05500000
055010             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             05501000
055020             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 05502000
055030             15  P-NEW-CAPI-IME            PIC 9V9999.            05503000
055040             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          05504000
055050             15  P-VAL-BASED-PURCH-SCORE    PIC 9V999.            05505000
055060         05  FILLER                         PIC X(18).            05506000
055070******************************************************************05507000
055080                                                                  05508000
055090 01  WAGE-INDEX-RECORD.                                           05509000
055100     05  W-CBSA              PIC 9(5).                            05510000
055110     05  W-SIZE              PIC X(01).                           05511000
055120         88  LARGE-URBAN       VALUE 'L'.                         05512000
055130         88  OTHER-URBAN       VALUE 'O'.                         05513000
055140         88  ALL-RURAL         VALUE 'R'.                         05514000
055150     05  W-CBSA-EFF-DATE     PIC 9(8).                            05515000
055160     05  FILLER              PIC X.                               05516000
055170     05  W-CBSA-WAGE-INDEX   PIC S9(02)V9(04).                    05517000
055180     05  FILLER              PIC S9(02)V9(04).                    05518000
055190     EJECT                                                        05519000
055200 PROCEDURE DIVISION  USING BILL-INPUT-DATA                        05520000
055210                           IPF-DATA-VARIABLES                     05521000
055220                           IPF-ADDITIONAL-VARIABLES               05522000
055230                           PRICER-OPT-VERS-SW                     05523000
055240                           PROV-NEW-HOLD                          05524000
055250                           WAGE-INDEX-RECORD.                     05525000
055260                                                                  05526000
055270***************************************************************   05527000
055280*    PROCESSING:                                              *   05528000
055290*        A. WILL PROCESS CASES BASED ON DISCHARGE DATE        *   05529000
055300*        B. INITIALIZE IPCAL  HOLD VARIABLES.                 *   05530000
055310*        C. EDIT THE DATA PASSED FROM THE BILL BEFORE         *   05531000
055320*           ATTEMPTING TO CALCULATE IPF. IF THIS BILL         *   05532000
055330*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *   05533000
055340*           GOBACK.                                           *   05534000
055350*        D. ASSEMBLE PRICING COMPONENTS.                      *   05535000
055360*        E. CALCULATE THE PRICE.                              *   05536000
055370***************************************************************   05537000
055380                                                                  05538000
055390     PERFORM 0200-MAINLINE-CONTROL THRU 0200-EXIT.                05539000
055400                                                                  05540000
055410     MOVE CAL-VERSION  TO  IPF-CAL-VERSION.                       05541000
055420                                                                  05542000
055430     GOBACK.                                                      05543000
055440                                                                  05544000
055450 0200-MAINLINE-CONTROL.                                           05545000
055460                                                                  05546000
055470     PERFORM 1000-EDIT-THE-BILL-INFO.                             05547000
055480                                                                  05548000
055490     IF  IPF-RTC = 00                                             05549000
055500         PERFORM 2000-ASSEMBLE-PPS-VARIABLES THRU                 05550000
055600                 2000-EXIT                                        05560000
055610         PERFORM 3000-CALC-PAYMENT THRU                           05561000
055620                 3000-EXIT.                                       05562000
055630                                                                  05563000
055640 0200-EXIT.   EXIT.                                               05564000
055650                                                                  05565000
055660 1000-EDIT-THE-BILL-INFO.                                         05566000
055670***************************************************************   05567000
055680*    BILL DATA EDITS IF ANY FAIL SET IPF-RTC                  *   05568000
055690*    AND DO NOT ATTEMPT TO PRICE.                             *   05569000
055700***************************************************************   05570000
055710     MOVE SPACES TO WK-COMORBIDITY-DATA.                          05571000
055720                                                                  05572000
055730     IF  IPF-RTC = 00                                             05573000
055740         IF  P-NEW-WAIVER-STATE                                   05574000
055750             MOVE 53 TO IPF-RTC.                                  05575000
055760*-------------------------------------------------------------*   05576000
055770*    FOR FY2011, REMOVED 014 & 015 AND ADDED 009              *   05577000
055780*-------------------------------------------------------------*   05578000
055790     IF  IPF-RTC = 00                                             05579000
055800         IF  BILL-DRG < 001                                       05580000
055810                OR = 009          OR = 016 OR = 017               05581000
055820                OR = 018 OR = 019 OR = 043 OR = 044               05582000
055830                OR = 045 OR = 046 OR = 047 OR = 048               05583000
055840                OR = 049 OR = 050 OR = 051 OR = 104               05584000
055850                OR = 105 OR = 106 OR = 107 OR = 108               05585000
055860                OR = 109 OR = 110 OR = 111 OR = 112               05586000
055870                OR = 118 OR = 119 OR = 120 OR = 126               05587000
055880                OR = 127 OR = 128 OR = 140 OR = 141               05588000
055890                OR = 142 OR = 143 OR = 144 OR = 145               05589000
055900                OR = 160 OR = 161 OR = 162 OR = 169               05590000
055910                OR = 170 OR = 171 OR = 172 OR = 173               05591000
055920                OR = 174 OR = 209 OR = 210 OR = 211               05592000
055930                OR = 212 OR = 213 OR = 214 OR = 265               05593000
055940                OR = 266 OR = 267 OR = 268 OR = 269               05594000
055950                OR = 270 OR = 271 OR = 272 OR = 273               05595000
055960                OR = 274 OR = 275 OR = 276 OR = 277               05596000
055970                OR = 278 OR = 279 OR = 317 OR = 318               05597000
055980                OR = 319 OR = 320 OR = 321 OR = 322               05598000
055990                OR = 323 OR = 324 OR = 325 OR = 359               05599000
056000                OR = 360 OR = 361 OR = 362 OR = 363               05600000
056010                OR = 364 OR = 365 OR = 366 OR = 367               05601000
056020                OR = 396 OR = 397 OR = 398 OR = 399               05602000
056030                OR = 400 OR = 401 OR = 402 OR = 403               05603000
056040                OR = 404 OR = 426 OR = 427 OR = 428               05604000
056050                OR = 429 OR = 430 OR = 431 OR = 447               05605000
056060                OR = 448 OR = 449 OR = 450 OR = 451               05606000
056070                OR = 452 OR = 518 OR = 519 OR = 520               05607000
056080                OR = 521 OR = 522 OR = 523 OR = 524               05608000
056090                OR = 525 OR = 526 OR = 527 OR = 528               05609000
056100                OR = 529 OR = 530 OR = 531 OR = 532               05610000
056110                OR = 567 OR = 568 OR = 569 OR = 570               05611000
056120                OR = 571 OR = 572 OR = 586 OR = 587               05612000
056130                OR = 588 OR = 589 OR = 590 OR = 591               05613000
056140                OR = 608 OR = 609 OR = 610 OR = 611               05614000
056150                OR = 612 OR = 613 OR = 631 OR = 632               05615000
056160                OR = 633 OR = 634 OR = 635 OR = 636               05616000
056170                OR = 646 OR = 647 OR = 648 OR = 649               05617000
056180                OR = 650 OR = 651 OR = 676 OR = 677               05618000
056190                OR = 678 OR = 679 OR = 680 OR = 681               05619000
056200                OR = 701 OR = 702 OR = 703 OR = 704               05620000
056210                OR = 705 OR = 706 OR = 719 OR = 720               05621000
056220                OR = 721 OR = 731 OR = 732 OR = 733               05622000
056230                OR = 751 OR = 752 OR = 753 OR = 762               05623000
056240                OR = 763 OR = 764 OR = 771 OR = 772               05624000
056250                OR = 773 OR = 783 OR = 784 OR = 785               05625000
056260                OR = 786 OR = 787 OR = 788 OR = 796               05626000
056270                OR = 797 OR = 798 OR = 805 OR = 806               05627000
056280                OR = 807 OR = 817 OR = 818 OR = 819               05628000
056290                OR = 831 OR = 832 OR = 833 OR = 850               05629000
056300                OR = 851 OR = 852 OR = 859 OR = 860               05630000
056310                OR = 861 OR = 873 OR = 874 OR = 875               05631000
056320                OR = 877 OR = 878 OR = 879 OR = 891               05632000
056330                OR = 891 OR = 892 OR = 892 OR = 893               05633000
056340                OR = 893 OR = 898 OR = 899 OR = 900               05634000
056350                OR = 910 OR = 911 OR = 912 OR = 924               05635000
056360                OR = 925 OR = 926 OR = 930 OR = 931               05636000
056370                OR = 932 OR = 936 OR = 937 OR = 938               05637000
056380                OR = 942 OR = 943 OR = 944 OR = 952               05638000
056390                OR = 953 OR = 954 OR = 960 OR = 961               05639000
056400                OR = 962 OR = 966 OR = 967 OR = 968               05640000
056410                OR = 971 OR = 972 OR = 973 OR = 978               05641000
056420                OR = 979 OR = 980 OR = 990 OR = 991               05642000
056430                OR = 992 OR = 993 OR = 994 OR = 995               05643000
056440                OR = 996 OR = 997                                 05644000
056450             MOVE 54 TO IPF-RTC.                                  05645000
056460                                                                  05646000
056470     IF IPF-RTC = 00                                              05647000
056480        IF  ((BILL-DISCHARGE-DATE < P-NEW-EFF-DATE) OR            05648000
056490             (BILL-DISCHARGE-DATE < W-CBSA-EFF-DATE))             05649000
056500              MOVE 55 TO IPF-RTC.                                 05650000
056510                                                                  05651000
056520     IF IPF-RTC = 00                                              05652000
056530         IF  BILL-LOS NOT NUMERIC OR                              05653000
056540             BILL-LOS = ZERO                                      05654000
056550             MOVE 56 TO IPF-RTC.                                  05655000
056560                                                                  05656000
056570     IF IPF-RTC = 00                                              05657000
056580         IF  BILL-AGE NOT NUMERIC OR                              05658000
056590             BILL-AGE = ZERO                                      05659000
056600             MOVE 57 TO IPF-RTC.                                  05660000
056700                                                                  05670000
056800 2000-ASSEMBLE-PPS-VARIABLES.                                     05680000
056810***************************************************************   05681000
056820*    THE APPROPRIATE SET OF THESE IPF VARIABLES ARE SELECTED  *   05682000
056830*    DEPENDING ON THE BILL DISCHARGE DATE AND EFFECTIVE DATE  *   05683000
056840*    OF THAT VARIABLE.                                        *   05684000
056850*    3/31/2009 - THE STANDARDIZATION FACTOR WAS USED ONLY ONCE*   05685000
056860*    TO CORRECT WHERE A COMPUTER CODE INCORRECTLY ASSIGNED    *   05686000
056870*    NON-TEACHING STATUS TO MOST TEACHING FACILITIES.         *   05687000
056880*    IT HAS BEEN COMMENTED OUT AS IT IS NO LONGER NEEDED.     *   05688000
056890***************************************************************   05689000
056900     MOVE ALL '0'  TO IPF-MF-VARIABLES.                           05690000
056901                                                                  05690105
056903     IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'                  05690306
056904        MOVE 0743.73  TO IPF-BUDGNUT-RATE-AMT                     05690405
056905        MOVE 0320.19  TO IPF-ECT-RATE-AMT                         05690505
056906     ELSE                                                         05690605
056907        MOVE 0729.10  TO IPF-BUDGNUT-RATE-AMT                     05690705
056908        MOVE 0313.89  TO IPF-ECT-RATE-AMT                         05690805
056909     END-IF.                                                      05690905
056981                                                                  05698105
056982     MOVE 9580.00  TO IPF-OUTL-THRES-AMT.                         05698205
056990                                                                  05699005
057000     MOVE 0.75200  TO IPF-LABOR-SHARE.                            05700005
057010     MOVE 0.24800  TO IPF-NLABOR-SHARE.                           05701005
057020                                                                  05702000
057030*    MOVE 0.82540  TO IPF-STD-FACTOR.                             05703000
057040                                                                  05704000
057050     MOVE ZEROES   TO WK-FED-PORTION                              05705000
057060                      WK-TEACH-PORTION.                           05706000
057070                                                                  05707000
057080     IF  (P-NEW-STATE = 02 OR 12)                                 05708000
057090         MOVE P-NEW-COLA TO IPF-COLA                              05709000
057100     ELSE                                                         05710000
057110         MOVE 1.000 TO IPF-COLA.                                  05711000
057120                                                                  05712000
057130***************************************************************   05713000
057140***  GET THE DRG ADJUSTMENT FACTORES OR FIRST CODES               05714000
057150***************************************************************   05715000
057160                                                                  05716000
057170     PERFORM 2600-GET-DRG-FACTORS THRU 2600-EXIT.                 05717000
057180                                                                  05718000
057190     IF IPF-RTC = '60'                                            05719000
057200         MOVE '00' TO IPF-RTC                                     05720000
057210         PERFORM 2700-GET-FIRST-CODES THRU 2700-EXIT.             05721000
057220                                                                  05722000
057230*******************************************************           05723000
057240***  GET THE COMORBIDITY FACTORS                                  05724000
057250***************************************************************   05725000
057260                                                                  05726000
057270     PERFORM 3300-GET-COMORBIDITY THRU 3300-EXIT.                 05727000
057280                                                                  05728000
057290***************************************************************   05729000
057300***  GET THE WAGE-INDEX                                           05730000
057310***************************************************************   05731000
057320                                                                  05732000
057330     MOVE W-CBSA-WAGE-INDEX TO IPF-WAGE-INDEX.                    05733000
057340                                                                  05734000
057350***************************************************************   05735000
057360***  GET THE AGE ADJUSTMENT                                       05736000
057370***************************************************************   05737000
057380                                                                  05738000
057390     IF BILL-AGE < 45                                             05739000
057400        MOVE 1.00 TO IPF-AGE-ADJ                                  05740000
057410        GO TO 2000-SKIP.                                          05741000
057420                                                                  05742000
057430     IF BILL-AGE < 50                                             05743000
057440        MOVE 1.01 TO IPF-AGE-ADJ                                  05744000
057450        GO TO 2000-SKIP.                                          05745000
057460                                                                  05746000
057470     IF BILL-AGE < 55                                             05747000
057480        MOVE 1.02 TO IPF-AGE-ADJ                                  05748000
057490        GO TO 2000-SKIP.                                          05749000
057500                                                                  05750000
057510     IF BILL-AGE < 60                                             05751000
057520        MOVE 1.04 TO IPF-AGE-ADJ                                  05752000
057530        GO TO 2000-SKIP.                                          05753000
057540                                                                  05754000
057550     IF BILL-AGE < 65                                             05755000
057560        MOVE 1.07 TO IPF-AGE-ADJ                                  05756000
057570        GO TO 2000-SKIP.                                          05757000
057580                                                                  05758000
057590     IF BILL-AGE < 70                                             05759000
057600        MOVE 1.10 TO IPF-AGE-ADJ                                  05760000
057610        GO TO 2000-SKIP.                                          05761000
057620                                                                  05762000
057630     IF BILL-AGE < 75                                             05763000
057640        MOVE 1.13 TO IPF-AGE-ADJ                                  05764000
057650        GO TO 2000-SKIP.                                          05765000
057660                                                                  05766000
057670     IF BILL-AGE < 80                                             05767000
057680        MOVE 1.15 TO IPF-AGE-ADJ                                  05768000
057690        GO TO 2000-SKIP.                                          05769000
057700                                                                  05770000
057710     MOVE 1.17 TO IPF-AGE-ADJ.                                    05771000
057720                                                                  05772000
057730 2000-SKIP.                                                       05773000
057740                                                                  05774000
057750***************************************************************   05775000
057760***  GET THE TEACHING ADJUSTMENT                                  05776000
057770***************************************************************   05777000
057780                                                                  05778000
057790     IF P-NEW-INTERN-RATIO NUMERIC                                05779000
057800        COMPUTE IPF-TEACH-ADJ ROUNDED =                           05780000
057810              ((1 + P-NEW-INTERN-RATIO) ** 0.5150)                05781000
057820     ELSE                                                         05782000
057830        MOVE 1.00 TO IPF-TEACH-ADJ.                               05783000
057840                                                                  05784000
057850***************************************************************   05785000
057860***  GET THE RURAL ADJUSTMENT                                     05786000
057870***************************************************************   05787000
057871                                                                  05787101
057872     PERFORM 2100-CHECK-RURAL-ADJ                                 05787201
057873        THRU 2100-EXIT.                                           05787301
057930                                                                  05793000
057940***************************************************************   05794000
057950***  GET THE EMERGENCY ADJUSTMENT                                 05795000
057960***************************************************************   05796000
057970                                                                  05797000
057980     IF P-NEW-TEMP-RELIEF-IND = 'Y'                               05798000
057990        MOVE 1.31 TO IPF-EMERG-ADJ                                05799000
058000                     DAY-VALUE2 (1)                               05800000
058010     ELSE                                                         05801000
058020        MOVE 1.19 TO IPF-EMERG-ADJ                                05802000
058030                     DAY-VALUE2 (1).                              05803000
058040                                                                  05804000
058050***  CHECK FOR FACILITY W/O FULL SERVICE FROM CLAIM               05805000
058060     IF BILL-SRC-OF-ADMISSION = 'D'                               05806000
058070        MOVE 1.19 TO IPF-EMERG-ADJ                                05807000
058080                     DAY-VALUE2 (1).                              05808000
058090                                                                  05809000
058100***************************************************************   05810000
058110***  GET THE ECT ADJUSTED PAYMENT                                 05811000
058120***************************************************************   05812000
058130                                                                  05813000
058140     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            05814000
058150             (((IPF-ECT-RATE-AMT * IPF-LABOR-SHARE) *             05815000
058160                    W-CBSA-WAGE-INDEX)                            05816000
058170                           +                                      05817000
058180              ((IPF-ECT-RATE-AMT * IPF-NLABOR-SHARE) *            05818000
058190                       IPF-COLA)).                                05819000
058200                                                                  05820000
058210     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            05821000
058220             IPF-ECT-PAYMENT * BILL-ECT-NO-OF-UNITS.              05822000
058230                                                                  05823000
058240 2000-EXIT.   EXIT.                                               05824000
058250                                                                  05825000
058251 2100-CHECK-RURAL-ADJ.                                            05825101
058252                                                                  05825214
058254*----------------------------------------------------------------*05825409
058255* IF VALID RURAL TO URBAN PROVIDER, USE THE 2/3 ADJUSTMENT       *05825509
058256*----------------------------------------------------------------*05825609
058257     MOVE BILL-PROVIDER-NO TO R2U-PROV-NUM.                       05825711
058258                                                                  05825814
058259     IF R2U-PROVIDER                                              05825911
058261        MOVE 1.113 TO IPF-GEO-RURAL-ADJ                           05826109
058262        MOVE 1.113 TO WS-IPF-GEO-RURAL-ADJ                        05826209
058263         GO  TO 2100-EXIT                                         05826309
058264     END-IF                                                       05826409
058271                                                                  05827104
058272     IF P-NEW-CBSA-GEO-RURAL-CHECK                                05827204
058273        MOVE 1.17 TO IPF-GEO-RURAL-ADJ                            05827304
058274        MOVE 1.17 TO WS-IPF-GEO-RURAL-ADJ                         05827404
058275     ELSE                                                         05827504
058276        MOVE 1.00 TO IPF-GEO-RURAL-ADJ                            05827604
058277        MOVE 1.00 TO WS-IPF-GEO-RURAL-ADJ.                        05827704
058278                                                                  05827804
058279 2100-EXIT.   EXIT.                                               05827904
058280                                                                  05828004
058281 2600-GET-DRG-FACTORS.                                            05828104
058282                                                                  05828204
058283     SET DRGSUB TO 1.                                             05828300
058290     SEARCH TB-DRG-DATA2 VARYING DRGSUB                           05829000
058300         AT END                                                   05830000
058310            MOVE '60' TO IPF-RTC                                  05831000
058320            GO TO 2600-EXIT                                       05832000
058330         WHEN TB-DRG-CODE (DRGSUB) = BILL-DRG                     05833000
058340            MOVE TB-DRG-FACTOR (DRGSUB, 1) TO IPF-DRG-FACTOR.     05834000
058350                                                                  05835000
058360 2600-EXIT.    EXIT.                                              05836000
058370                                                                  05837000
058380 2700-GET-FIRST-CODES.                                            05838000
058390                                                                  05839000
058400     SET FSTSUB TO 1.                                             05840000
058410     SEARCH TB-FST-DATA2 VARYING FSTSUB                           05841000
058420       AT END                                                     05842000
058430          MOVE 1.00 TO IPF-DRG-FACTOR                             05843000
058440          GO TO 2700-EXIT                                         05844000
058450       WHEN  TB-FST-CODE (FSTSUB) = BILL-OTHER-DIAG-DATA(1)       05845000
058460          MOVE TB-FST-FACTOR (FSTSUB, 1) TO IPF-DRG-FACTOR.       05846000
058470                                                                  05847000
058480 2700-EXIT.    EXIT.                                              05848000
058490                                                                  05849000
058500 3000-CALC-PAYMENT.                                               05850000
058510***************************************************************   05851000
058520***  CALCULATE THE WAGE ADJ RATES                                 05852000
058530***************************************************************   05853000
058540                                                                  05854000
058550     COMPUTE IPF-LABOR-BASE-AMT ROUNDED =                         05855000
058560                ((IPF-BUDGNUT-RATE-AMT * IPF-LABOR-SHARE) *       05856000
058570                     W-CBSA-WAGE-INDEX).                          05857000
058580                                                                  05858000
058590     COMPUTE IPF-NLABOR-BASE-AMT ROUNDED =                        05859000
058600                ((IPF-BUDGNUT-RATE-AMT * IPF-NLABOR-SHARE) *      05860000
058610                     IPF-COLA).                                   05861000
058620                                                                  05862000
058630     COMPUTE IPF-WAGE-ADJ-AMT ROUNDED =                           05863000
058640                (IPF-LABOR-BASE-AMT + IPF-NLABOR-BASE-AMT).       05864000
058650                                                                  05865000
058660***************************************************************   05866000
058670***  CALCULATE ADJUSTED PER DIEM AMOUNT W/O TEACH-ADJ             05867000
058680***************************************************************   05868000
058690                                                                  05869000
058700     COMPUTE WK-ADJ-PER-DIEM-STEP2 ROUNDED =                      05870000
058710          (IPF-COMORB-FACTOR *                                    05871000
058720           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         05872000
058730           WS-IPF-GEO-RURAL-ADJ)                                  05873004
058731****       IPF-GEO-RURAL-ADJ)                                     05873104
058740                         *                                        05874000
058750                IPF-WAGE-ADJ-AMT.                                 05875000
058760                                                                  05876000
058770***************************************************************   05877000
058780***  CALCULATE THE DAY LOS FOR TOTAL PAYMENT W/O  TEACH-ADJ       05878000
058790***************************************************************   05879000
058800                                                                  05880000
058810     MOVE WK-ADJ-PER-DIEM-STEP2 TO IPF-ADJUSTED-PER-DIEM-AMT      05881000
058820                                   WK-PER-DIEM-AMT.               05882000
058830                                                                  05883000
058840     MOVE ZEROES TO DAYS-UPTO-21                                  05884000
058850                    DAYS-OVER-21                                  05885000
058860                    IPF-FED-PAYMENT.                              05886000
058870     MOVE 001    TO SUB                                           05887000
058880                    SUB2.                                         05888000
058890                                                                  05889000
058900     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       05890000
058910     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           05891000
058920                                                                  05892000
058930     IF WK-TOTAL-LOS > 21                                         05893000
058940        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                05894000
058950        MOVE 21 TO DAYS-UPTO-21                                   05895000
058960     ELSE                                                         05896000
058970        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        05897000
058980                                                                  05898000
058990     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            05899000
059000             SUB FROM SUB2 BY 1 UNTIL                             05900000
059010             SUB > DAYS-UPTO-21.                                  05901000
059020                                                                  05902000
059030     IF WK-TOTAL-LOS > 21                                         05903000
059040        IF BILL-LOS > 0                                           05904000
059050           IF DAYS-OVER-21 > BILL-LOS                             05905000
059060              MOVE BILL-LOS  TO DAYS-OVER-21                      05906000
059070           END-IF                                                 05907000
059080        END-IF                                                    05908000
059090        COMPUTE IPF-FED-PAYMENT ROUNDED =                         05909000
059100                IPF-FED-PAYMENT +                                 05910000
059110       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         05911000
059120                         DAY-VALUE2 (22)))                        05912000
059130     END-IF.                                                      05913000
059140                                                                  05914000
059150     MOVE IPF-FED-PAYMENT TO WK-FED-PORTION.                      05915000
059160                                                                  05916000
059170     MOVE ZEROES TO IPF-FED-PAYMENT.                              05917000
059180                                                                  05918000
059190***************************************************************   05919000
059200     IF IPF-TEACH-ADJ = 1.00                                      05920000
059210        MOVE ZEROES TO WK-ADJ-PER-DIEM-STEP1                      05921000
059220                       WK-TEACH-PORTION                           05922000
059230        GO TO 3000-BYPASS-TEACH.                                  05923000
059240                                                                  05924000
059250***************************************************************   05925000
059260***  CALCULATE ADJUSTED PER DIEM AMOUNT WITH TEACHING-ADJ         05926000
059270***************************************************************   05927000
059280                                                                  05928000
059290     COMPUTE WK-ADJ-PER-DIEM-STEP1 ROUNDED =                      05929000
059300          (IPF-COMORB-FACTOR *                                    05930000
059310           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         05931000
059320****       IPF-TEACH-ADJ * IPF-GEO-RURAL-ADJ)                     05932004
059321           IPF-TEACH-ADJ * WS-IPF-GEO-RURAL-ADJ)                  05932104
059330                         *                                        05933000
059340                IPF-WAGE-ADJ-AMT.                                 05934000
059350                                                                  05935000
059360***************************************************************   05936000
059370***  CALCULATE THE ADJUSTED PER DIEM AMOUNT                       05937000
059380***************************************************************   05938000
059390                                                                  05939000
059400     COMPUTE  WK-PER-DIEM-AMT ROUNDED =                           05940000
059410             WK-ADJ-PER-DIEM-STEP1 - WK-ADJ-PER-DIEM-STEP2.       05941000
059420                                                                  05942000
059430     MOVE WK-ADJ-PER-DIEM-STEP1 TO IPF-ADJUSTED-PER-DIEM-AMT.     05943000
059440                                                                  05944000
059450***************************************************************   05945000
059460***  CALCULATE THE DAY LOS FOR TEACH ONLY                         05946000
059470***************************************************************   05947000
059480                                                                  05948000
059490     MOVE ZEROES TO DAYS-UPTO-21                                  05949000
059500                    DAYS-OVER-21                                  05950000
059510                    IPF-FED-PAYMENT.                              05951000
059520                                                                  05952000
059530     MOVE 001    TO SUB                                           05953000
059540                    SUB2.                                         05954000
059550                                                                  05955000
059560     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       05956000
059570     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           05957000
059580                                                                  05958000
059590     IF WK-TOTAL-LOS > 21                                         05959000
059600        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                05960000
059610        MOVE 21 TO DAYS-UPTO-21                                   05961000
059620     ELSE                                                         05962000
059630        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        05963000
059640                                                                  05964000
059650     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            05965000
059660             SUB FROM SUB2 BY 1 UNTIL                             05966000
059670             SUB > DAYS-UPTO-21.                                  05967000
059680                                                                  05968000
059690     IF WK-TOTAL-LOS > 21                                         05969000
059700        IF BILL-LOS > 0                                           05970000
059710           IF DAYS-OVER-21 > BILL-LOS                             05971000
059720              MOVE BILL-LOS  TO DAYS-OVER-21                      05972000
059730           END-IF                                                 05973000
059740        END-IF                                                    05974000
059750        COMPUTE IPF-FED-PAYMENT ROUNDED =                         05975000
059760                IPF-FED-PAYMENT +                                 05976000
059770       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         05977000
059780                         DAY-VALUE2 (22)))                        05978000
059790     END-IF.                                                      05979000
059800                                                                  05980000
059810     MOVE IPF-FED-PAYMENT TO WK-TEACH-PORTION.                    05981000
059820                                                                  05982000
059830     MOVE ZEROES TO IPF-FED-PAYMENT.                              05983000
059840                                                                  05984000
059850***************************************************************   05985000
059860***  ADD FED AND TEACHING INPUT TO OULTLIER                       05986000
059870***************************************************************   05987000
059880 3000-BYPASS-TEACH.                                               05988000
059890                                                                  05989000
059900     COMPUTE IPF-FED-PAYMENT ROUNDED =                            05990000
059910                      WK-FED-PORTION + WK-TEACH-PORTION.          05991000
059920                                                                  05992000
059930***************************************************************   05993000
059940***  CHECK FOR OUTLIER TO BE APPLIED                              05994000
059950***************************************************************   05995000
059960                                                                  05996000
059970     IF ((BILL-PATIENT-STATUS = '30' AND                          05997000
059980          BILL-OUTL-OCCUR-IND  = 'Y')                             05998000
059990                     OR                                           05999000
060000         (BILL-PATIENT-STATUS NOT = '30'))                        06000000
060010          PERFORM 3050-GET-OUTLIER THRU 3050-EXIT.                06001000
060020                                                                  06002000
060030***************************************************************   06003000
060040***  RETURN 100% PPS AMOUNT  FOR STOP LOSS PROVISION              06004000
060050***  NOT BLENDED                                                  06005000
060060***************************************************************   06006000
060070                                                                  06007000
060080      COMPUTE IPF-100PCT-STOPLOS-AMT ROUNDED =                    06008000
060090              WK-FED-PORTION + IPF-OUTLIER-PAYMENT +              06009000
060100              IPF-ECT-PAYMENT + WK-TEACH-PORTION.                 06010000
060200                                                                  06020000
060210     COMPUTE IPF-FED-PAYMENT ROUNDED =                            06021000
060220                WK-FED-PORTION * 1.00                             06022000
060230     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            06023000
060240                IPF-ECT-PAYMENT * 1.00                            06024000
060250     COMPUTE IPF-TEACH-PAYMENT ROUNDED =                          06025000
060260                WK-TEACH-PORTION * 1.00                           06026000
060270     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        06027000
060280                IPF-OUTLIER-PAYMENT * 1.00                        06028000
060290      COMPUTE IPF-FAC-PAYMENT ROUNDED =                           06029000
060300                P-NEW-FAC-SPEC-RATE * .0.                         06030000
060310                                                                  06031000
060320     COMPUTE IPF-TOT-PAYMENT ROUNDED =                            06032000
060330             IPF-FED-PAYMENT + IPF-FAC-PAYMENT +                  06033000
060340             IPF-ECT-PAYMENT + IPF-TEACH-PAYMENT +                06034000
060350             IPF-OUTLIER-PAYMENT.                                 06035000
060360                                                                  06036000
060370     IF IPF-RTC = 00                                              06037000
060380        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      06038000
060390           MOVE 03 TO IPF-RTC.                                    06039000
060400     IF IPF-RTC = 02                                              06040000
060410        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      06041000
060420           MOVE 04 TO IPF-RTC.                                    06042000
060430                                                                  06043000
060440 3000-EXIT.   EXIT.                                               06044000
060450                                                                  06045000
060460************************************                              06046000
060470***  CALCULATE THE OUTLIER PAYMENT                                06047000
060480************************************                              06048000
060490 3050-GET-OUTLIER.                                                06049000
060500                                                                  06050000
060510************************************                              06051000
060520** CALCULATE THE ADJUSTED FIXED                                   06052000
060530**    DOLLAR LOSS THRESHOLD                                       06053000
060540************************************                              06054000
060550                                                                  06055000
060560     COMPUTE IPF-OUTL-LABOR-BASE-AMT ROUNDED =                    06056000
060570                ((IPF-OUTL-THRES-AMT * IPF-LABOR-SHARE) *         06057000
060580                     W-CBSA-WAGE-INDEX).                          06058000
060590                                                                  06059000
060600     COMPUTE IPF-OUTL-NLABOR-BASE-AMT ROUNDED =                   06060000
060610                ((IPF-OUTL-THRES-AMT * IPF-NLABOR-SHARE) *        06061000
060620                     IPF-COLA).                                   06062000
060630                                                                  06063000
060640     COMPUTE IPF-OUTL-THRES-ADJ-AMT ROUNDED =                     06064000
060650           ((IPF-OUTL-LABOR-BASE-AMT +                            06065000
060660             IPF-OUTL-NLABOR-BASE-AMT) *                          06066000
060670****         IPF-GEO-RURAL-ADJ *                                  06067004
060671             WS-IPF-GEO-RURAL-ADJ *                               06067104
060680             IPF-TEACH-ADJ) +                                     06068000
060690             IPF-FED-PAYMENT +                                    06069000
060700             IPF-ECT-PAYMENT.                                     06070000
060710                                                                  06071000
060720**  NOTE> IPF-FED-PAYMENT CONTAINS NO ECT OR OUTL PAYMENT         06072000
060730**           AT THIS POINT IN THE PROGRAM LOGIC                   06073000
060740                                                                  06074000
060750************************************                              06075000
060760** CALCULATE ELIGIBLE OUTLIER COSTS                               06076000
060770************************************                              06077000
060780                                                                  06078000
060790     MOVE P-NEW-OPER-CSTCHG-RATIO TO IPF-CSTCHG-RATIO.            06079000
060800     COMPUTE IPF-OUTL-COST ROUNDED =                              06080000
060810             (BILL-CHARGES-CLAIMED * P-NEW-OPER-CSTCHG-RATIO).    06081000
060820                                                                  06082000
060830     MOVE '02' TO IPF-RTC.                                        06083000
060840                                                                  06084000
060850     IF IPF-OUTL-COST < IPF-OUTL-THRES-ADJ-AMT                    06085000
060860        MOVE '00' TO IPF-RTC                                      06086000
060870        MOVE ZEROES TO IPF-OUTLIER-PAYMENT                        06087000
060880        GO TO 3050-EXIT.                                          06088000
060890                                                                  06089000
060900     COMPUTE IPF-OUTL-ADJ-COST ROUNDED =                          06090000
060910             (IPF-OUTL-COST - IPF-OUTL-THRES-ADJ-AMT).            06091000
060920                                                                  06092000
060930     COMPUTE IPF-OUTL-PER-DIEM-AMT ROUNDED =                      06093000
060940            (IPF-OUTL-ADJ-COST / BILL-LOS).                       06094000
060950                                                                  06095000
060960     MOVE ZEROES TO DAYS-UPTO-9                                   06096000
060970                    DAYS-OVER-9.                                  06097000
060980                                                                  06098000
060990     IF BILL-LOS > 9                                              06099000
061000        COMPUTE DAYS-OVER-9 = (BILL-LOS - 9)                      06100000
061010        MOVE 9 TO DAYS-UPTO-9                                     06101000
061020     ELSE                                                         06102000
061030        MOVE BILL-LOS TO DAYS-UPTO-9.                             06103000
061040                                                                  06104000
061050     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        06105000
061060            (DAYS-UPTO-9 * (IPF-OUTL-PER-DIEM-AMT * .80)).        06106000
061070                                                                  06107000
061080     IF BILL-LOS > 9                                              06108000
061090        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     06109000
061100                IPF-OUTLIER-PAYMENT +                             06110000
061110       (DAYS-OVER-9 * (IPF-OUTL-PER-DIEM-AMT * .60)).             06111000
061120                                                                  06112000
061130     IF IPF-OUTLIER-PAYMENT = ZEROES                              06113000
061140        MOVE '00' TO IPF-RTC.                                     06114000
061150                                                                  06115000
061160 3050-EXIT.   EXIT.                                               06116000
061170                                                                  06117000
061180 3100-GET-EACH-DAY.                                               06118000
061190                                                                  06119000
061200     COMPUTE IPF-FED-PAYMENT ROUNDED =                            06120000
061210             IPF-FED-PAYMENT + (WK-PER-DIEM-AMT *                 06121000
061220                                  DAY-VALUE2 (SUB)).              06122000
061230                                                                  06123000
061240 3100-EXIT.   EXIT.                                               06124000
061250                                                                  06125000
061260 3300-GET-COMORBIDITY.                                            06126000
061270                                                                  06127000
061280     INITIALIZE SW-CATS.                                          06128000
061290     MOVE BILL-DIAG-PROC-DATA TO WK-COMORBIDITY-DATA.             06129000
061300     MOVE 01.0000 TO HOLDADJ.                                     06130000
061310                                                                  06131000
061320     PERFORM 4000-CAT-SEARCH THRU 4000-EXIT                       06132000
061330       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25                       06133000
061340            OR SW-STOP-CATS = 'Y'.                                06134000
061350                                                                  06135000
061360     MOVE HOLDADJ TO IPF-COMORB-FACTOR.                           06136000
061370                                                                  06137000
061380 3300-EXIT.   EXIT.                                               06138000
061390     EJECT                                                        06139000
061400******************************************************************06140000
061410* EACH CATEGORY CAN ONLY BE HIT ONCE FOR EACH BILL               *06141000
061420******************************************************************06142000
061430 4000-CAT-SEARCH.                                                 06143000
061440                                                                  06144000
061450     IF DDXX (X1) = SPACES                                        06145000
061460         MOVE 'Y'    TO SW-STOP-CATS                              06146000
061470         GO TO 4000-EXIT.                                         06147000
061480                                                                  06148000
061490     PERFORM 4010-CAT1-SEARCH        THRU 4010-EXIT.              06149000
061500     PERFORM 4020-CAT2-SEARCH        THRU 4020-EXIT.              06150000
061510     PERFORM 4030-CAT3-SEARCH        THRU 4030-EXIT.              06151000
061520     PERFORM 4040-CAT4-SEARCH        THRU 4040-EXIT.              06152000
061530     PERFORM 4050-CAT5-SEARCH        THRU 4050-EXIT.              06153000
061540     PERFORM 4060-CAT6-SEARCH        THRU 4060-EXIT.              06154000
061550     PERFORM 4070-CAT7-SEARCH        THRU 4070-EXIT.              06155000
061560     PERFORM 4080-CAT8-SEARCH        THRU 4080-EXIT.              06156000
061570     PERFORM 4090-CAT9-SEARCH        THRU 4090-EXIT.              06157000
061580     PERFORM 4100-CAT10-SEARCH       THRU 4100-EXIT.              06158000
061590     PERFORM 4110-CAT11-SEARCH       THRU 4110-EXIT.              06159000
061600     PERFORM 4120-CAT12-SEARCH       THRU 4120-EXIT.              06160000
061610     PERFORM 4130-CAT13-SEARCH       THRU 4130-EXIT.              06161000
061620     PERFORM 4140-CAT14-SEARCH       THRU 4140-EXIT.              06162000
061630     PERFORM 4150-CAT15-SEARCH       THRU 4150-EXIT.              06163000
061640     PERFORM 4160-CAT16-SEARCH       THRU 4160-EXIT.              06164000
061650     PERFORM 4170-CAT17-SEARCH       THRU 4170-EXIT.              06165000
061660                                                                  06166000
061670 4000-EXIT.                                                       06167000
061680     EXIT.                                                        06168000
061690     EJECT                                                        06169000
061700***************************************************************   06170000
061710* DEVELOPMENTAL DISABILITIES                                  *   06171000
061720***************************************************************   06172000
061730 4010-CAT1-SEARCH.                                                06173000
061740                                                                  06174000
061750     IF SW-CAT1 = 'Y'                                             06175000
061760        GO TO 4010-EXIT.                                          06176000
061770                                                                  06177000
061780     SEARCH ALL CAT1-DATA                                         06178000
061790        AT END                                                    06179000
061800          GO TO 4010-EXIT                                         06180000
061810        WHEN                                                      06181000
061820          CAT1-CODE (IX-CAT1) = DDXX (X1)                         06182000
061830          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.04                06183000
061840          MOVE 'Y' TO SW-CAT1.                                    06184000
061850                                                                  06185000
061860 4010-EXIT.                                                       06186000
061870     EXIT.                                                        06187000
061880     EJECT                                                        06188000
061890***************************************************************   06189000
061900* COAGULATION FACTOR DEFICITS                                 *   06190000
061910***************************************************************   06191000
061920 4020-CAT2-SEARCH.                                                06192000
061930                                                                  06193000
061940     IF SW-CAT2 = 'Y'                                             06194000
061950        GO TO 4020-EXIT.                                          06195000
061960                                                                  06196000
061970     SEARCH ALL CAT2-DATA                                         06197000
061980        AT END                                                    06198000
061990          GO TO 4020-EXIT                                         06199000
062000        WHEN                                                      06200000
062010          CAT2-CODE (IX-CAT2) = DDXX (X1)                         06201000
062020          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                06202000
062030          MOVE 'Y' TO SW-CAT2.                                    06203000
062040                                                                  06204000
062050 4020-EXIT.                                                       06205000
062060     EXIT.                                                        06206000
062070     EJECT                                                        06207000
062080***************************************************************   06208000
062090* TRACHEOSTOMY                                                *   06209000
062100***************************************************************   06210000
062110 4030-CAT3-SEARCH.                                                06211000
062120                                                                  06212000
062130     IF SW-CAT3 = 'Y'                                             06213000
062140        GO TO 4030-EXIT.                                          06214000
062150                                                                  06215000
062160     SEARCH ALL CAT3-DATA                                         06216000
062170        AT END                                                    06217000
062180          GO TO 4030-EXIT                                         06218000
062190        WHEN                                                      06219000
062200          CAT3-CODE (IX-CAT3) = DDXX (X1)                         06220000
062210          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.06                06221000
062220          MOVE 'Y' TO SW-CAT3.                                    06222000
062230                                                                  06223000
062240 4030-EXIT.                                                       06224000
062250     EXIT.                                                        06225000
062260     EJECT                                                        06226000
062270***************************************************************   06227000
062280* RENAL FAILURE, ACUTE                                        *   06228000
062290***************************************************************   06229000
062300 4040-CAT4-SEARCH.                                                06230000
062310                                                                  06231000
062320     IF SW-CAT4 = 'Y'                                             06232000
062330        GO TO 4040-EXIT.                                          06233000
062340                                                                  06234000
062350     SEARCH ALL CAT4-DATA                                         06235000
062360        AT END                                                    06236000
062370          GO TO 4040-EXIT                                         06237000
062380        WHEN                                                      06238000
062390          CAT4-CODE (IX-CAT4) = DDXX (X1)                         06239000
062400          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06240000
062410          MOVE 'Y' TO SW-CAT4.                                    06241000
062420                                                                  06242000
062430 4040-EXIT.                                                       06243000
062440     EXIT.                                                        06244000
062450     EJECT                                                        06245000
062460***************************************************************   06246000
062470* RENAL FAILURE, CHRONIC     EFFECTIVE 10/01/2005             *   06247000
062480***************************************************************   06248000
062490 4050-CAT5-SEARCH.                                                06249000
062500                                                                  06250000
062510     IF SW-CAT5 = 'Y'                                             06251000
062520        GO TO 4050-EXIT.                                          06252000
062530                                                                  06253000
062540     SEARCH ALL CAT5-DATA                                         06254000
062550        AT END                                                    06255000
062560          GO TO 4050-EXIT                                         06256000
062570        WHEN                                                      06257000
062580          CAT5-CODE (IX-CAT5) = DDXX (X1)                         06258000
062590          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06259000
062600          MOVE 'Y' TO SW-CAT5.                                    06260000
062610                                                                  06261000
062620 4050-EXIT.                                                       06262000
062630     EXIT.                                                        06263000
062640     EJECT                                                        06264000
062650***************************************************************   06265000
062660* ONCOLOGY TREATMENT - DIAGNOSIS CODES                        *   06266000
062670***************************************************************   06267000
062680 4060-CAT6-SEARCH.                                                06268000
062690                                                                  06269000
062700     IF SW-CAT6 = 'Y'                                             06270000
062710        GO TO 4060-EXIT.                                          06271000
062720                                                                  06272000
062730     SEARCH ALL CAT6-DATA                                         06273000
062740        AT END                                                    06274000
062750          GO TO 4060-EXIT                                         06275000
062760        WHEN                                                      06276000
062770          CAT6-CODE (IX-CAT6) = DDXX (X1)                         06277000
062780          MOVE SPACE TO SW-CAT6P                                  06278000
062790          PERFORM 4065-CAT6P-SEARCH THRU 4065-EXIT                06279000
062800                  VARYING X2 FROM 1 BY 1 UNTIL X2 > 25            06280000
062810                  OR SW-CAT6P = 'Y'.                              06281000
062820                                                                  06282000
062830 4060-EXIT.                                                       06283000
062840     EXIT.                                                        06284000
062850     EJECT                                                        06285000
062860***************************************************************   06286000
062870* ONCOLOGY TREATMENT - PROCEDURE CODES                        *   06287000
062880***************************************************************   06288000
062890 4065-CAT6P-SEARCH.                                               06289000
062900                                                                  06290000
062910     SEARCH ALL CAT6P-DATA                                        06291000
062920        AT END                                                    06292000
062930          GO TO 4065-EXIT                                         06293000
062940        WHEN                                                      06294000
062950          CAT6P-CODE (IX-CAT6P) = SRGX (X2)                       06295000
062960          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                06296000
062970          MOVE 'Y' TO SW-CAT6                                     06297000
062980          MOVE 'Y' TO SW-CAT6P.                                   06298000
062990                                                                  06299000
063000 4065-EXIT.                                                       06300000
063010     EXIT.                                                        06301000
063020     EJECT                                                        06302000
063030***************************************************************   06303000
063040* UNCONTROLLED DIABETES-MELLITUS W OR WO COMPLICATIONS        *   06304000
063050***************************************************************   06305000
063060 4070-CAT7-SEARCH.                                                06306000
063070                                                                  06307000
063080     IF SW-CAT7 = 'Y'                                             06308000
063090        GO TO 4070-EXIT.                                          06309000
063100                                                                  06310000
063110     SEARCH ALL CAT7-DATA                                         06311000
063120        AT END                                                    06312000
063130          GO TO 4070-EXIT                                         06313000
063140        WHEN                                                      06314000
063150          CAT7-CODE (IX-CAT7) = DDXX (X1)                         06315000
063160          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.05                06316000
063170          MOVE 'Y' TO SW-CAT7.                                    06317000
063180                                                                  06318000
063190 4070-EXIT.                                                       06319000
063200     EXIT.                                                        06320000
063210     EJECT                                                        06321000
063220***************************************************************   06322000
063230* SEVERE PROTEIN CALORTIE MALNUTRITION                        *   06323000
063240***************************************************************   06324000
063250 4080-CAT8-SEARCH.                                                06325000
063260                                                                  06326000
063270     IF SW-CAT8 = 'Y'                                             06327000
063280        GO TO 4080-EXIT.                                          06328000
063290                                                                  06329000
063300     SEARCH ALL CAT8-DATA                                         06330000
063310        AT END                                                    06331000
063320          GO TO 4080-EXIT                                         06332000
063330        WHEN                                                      06333000
063340          CAT8-CODE (IX-CAT8) = DDXX (X1)                         06334000
063350          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                06335000
063360          MOVE 'Y' TO SW-CAT8.                                    06336000
063370                                                                  06337000
063380 4080-EXIT.                                                       06338000
063390     EXIT.                                                        06339000
063400     EJECT                                                        06340000
063410***************************************************************   06341000
063420* EATING AND CONDUCT DISORDERS                                *   06342000
063430***************************************************************   06343000
063440 4090-CAT9-SEARCH.                                                06344000
063450                                                                  06345000
063460     IF SW-CAT9 = 'Y'                                             06346000
063470        GO TO 4090-EXIT.                                          06347000
063480                                                                  06348000
063490     SEARCH ALL CAT9-DATA                                         06349000
063500        AT END                                                    06350000
063510          GO TO 4090-EXIT                                         06351000
063520        WHEN                                                      06352000
063530          CAT9-CODE (IX-CAT9) = DDXX (X1)                         06353000
063540          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                06354000
063550          MOVE 'Y' TO SW-CAT9.                                    06355000
063560                                                                  06356000
063570 4090-EXIT.                                                       06357000
063580     EXIT.                                                        06358000
063590     EJECT                                                        06359000
063600***************************************************************   06360000
063610* INFECTIOUS DISEASE                                          *   06361000
063620***************************************************************   06362000
063630 4100-CAT10-SEARCH.                                               06363000
063640                                                                  06364000
063650     IF SW-CAT10 = 'Y'                                            06365000
063660        GO TO 4100-EXIT.                                          06366000
063670                                                                  06367000
063680     SEARCH ALL CAT10-DATA                                        06368000
063690        AT END                                                    06369000
063700          GO TO 4100-EXIT                                         06370000
063710        WHEN                                                      06371000
063720          CAT10-CODE (IX-CAT10) = DDXX (X1)                       06372000
063730          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                06373000
063740          MOVE 'Y' TO SW-CAT10.                                   06374000
063750                                                                  06375000
063760 4100-EXIT.                                                       06376000
063770     EXIT.                                                        06377000
063780     EJECT                                                        06378000
063790***************************************************************   06379000
063800* DRUG AND/OR ALCOHOL INDUCED MENTAL DISORDERS                *   06380000
063810***************************************************************   06381000
063820 4110-CAT11-SEARCH.                                               06382000
063830                                                                  06383000
063840     IF SW-CAT11 = 'Y'                                            06384000
063850        GO TO 4110-EXIT.                                          06385000
063860                                                                  06386000
063870     SEARCH ALL CAT11-DATA                                        06387000
063880        AT END                                                    06388000
063890          GO TO 4110-EXIT                                         06389000
063900        WHEN                                                      06390000
063910          CAT11-CODE (IX-CAT11) = DDXX (X1)                       06391000
063920          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.03                06392000
063930          MOVE 'Y' TO SW-CAT11.                                   06393000
063940                                                                  06394000
063950 4110-EXIT.                                                       06395000
063960     EXIT.                                                        06396000
063970     EJECT                                                        06397000
063980***************************************************************   06398000
063990* CARDIAC CONDITIONS                                          *   06399000
064000***************************************************************   06400000
064010 4120-CAT12-SEARCH.                                               06401000
064020                                                                  06402000
064030     IF SW-CAT12 = 'Y'                                            06403000
064040        GO TO 4120-EXIT.                                          06404000
064050                                                                  06405000
064060     SEARCH ALL CAT12-DATA                                        06406000
064070        AT END                                                    06407000
064080          GO TO 4120-EXIT                                         06408000
064090        WHEN                                                      06409000
064100          CAT12-CODE (IX-CAT12) = DDXX (X1)                       06410000
064110          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06411000
064120          MOVE 'Y' TO SW-CAT12.                                   06412000
064130                                                                  06413000
064140 4120-EXIT.                                                       06414000
064150     EXIT.                                                        06415000
064160     EJECT                                                        06416000
064170***************************************************************   06417000
064180* GANGRENE                                                    *   06418000
064190***************************************************************   06419000
064200 4130-CAT13-SEARCH.                                               06420000
064210                                                                  06421000
064220     IF SW-CAT13 = 'Y'                                            06422000
064230        GO TO 4130-EXIT.                                          06423000
064240                                                                  06424000
064250     SEARCH ALL CAT13-DATA                                        06425000
064260        AT END                                                    06426000
064270          GO TO 4130-EXIT                                         06427000
064280        WHEN                                                      06428000
064290          CAT13-CODE (IX-CAT13) = DDXX (X1)                       06429000
064300          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.10                06430000
064310          MOVE 'Y' TO SW-CAT13.                                   06431000
064320                                                                  06432000
064330 4130-EXIT.                                                       06433000
064340     EXIT.                                                        06434000
064350     EJECT                                                        06435000
064360***************************************************************   06436000
064370* CHRONIC OBSTRUCTIVE PULMONARY DISEASE - EFFECTIVE 10/01/2005*   06437000
064380***************************************************************   06438000
064390 4140-CAT14-SEARCH.                                               06439000
064400                                                                  06440000
064410     IF SW-CAT14 = 'Y'                                            06441000
064420        GO TO 4140-EXIT.                                          06442000
064430                                                                  06443000
064440     SEARCH ALL CAT14-DATA                                        06444000
064450        AT END                                                    06445000
064460          GO TO 4140-EXIT                                         06446000
064470        WHEN                                                      06447000
064480          CAT14-CODE (IX-CAT14) = DDXX (X1)                       06448000
064490          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                06449000
064500          MOVE 'Y' TO SW-CAT14.                                   06450000
064510                                                                  06451000
064520 4140-EXIT.                                                       06452000
064530     EXIT.                                                        06453000
064540     EJECT                                                        06454000
064550***************************************************************   06455000
064560* ARTIFICIAL OPENINGS - DIGESTIVE AND URINARY                 *   06456000
064570***************************************************************   06457000
064580 4150-CAT15-SEARCH.                                               06458000
064590                                                                  06459000
064600     IF SW-CAT15 = 'Y'                                            06460000
064610        GO TO 4150-EXIT.                                          06461000
064620                                                                  06462000
064630     SEARCH ALL CAT15-DATA                                        06463000
064640        AT END                                                    06464000
064650          GO TO 4150-EXIT                                         06465000
064660        WHEN                                                      06466000
064670          CAT15-CODE (IX-CAT15) = DDXX (X1)                       06467000
064680          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.08                06468000
064690          MOVE 'Y' TO SW-CAT15.                                   06469000
064700                                                                  06470000
064710 4150-EXIT.                                                       06471000
064720     EXIT.                                                        06472000
064730     EJECT                                                        06473000
064740***************************************************************   06474000
064750* SEVERE MUSCLOSKELETAL AND CONNECTIVE TISSUE                 *   06475000
064760***************************************************************   06476000
064770 4160-CAT16-SEARCH.                                               06477000
064780                                                                  06478000
064790     IF SW-CAT16 = 'Y'                                            06479000
064800        GO TO 4160-EXIT.                                          06480000
064810                                                                  06481000
064820     SEARCH ALL CAT16-DATA                                        06482000
064830        AT END                                                    06483000
064840          GO TO 4160-EXIT                                         06484000
064850        WHEN                                                      06485000
064860          CAT16-CODE (IX-CAT16) = DDXX (X1)                       06486000
064870          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.09                06487000
064880          MOVE 'Y' TO SW-CAT16.                                   06488000
064890                                                                  06489000
064900 4160-EXIT.                                                       06490000
064910     EXIT.                                                        06491000
064920     EJECT                                                        06492000
064930***************************************************************   06493000
064940* POISONING                                                   *   06494000
064950***************************************************************   06495000
064960 4170-CAT17-SEARCH.                                               06496000
064970                                                                  06497000
064980     IF SW-CAT17 = 'Y'                                            06498000
064990        GO TO 4170-EXIT.                                          06499000
065000                                                                  06500000
065010     SEARCH ALL CAT17-DATA                                        06501000
065020        AT END                                                    06502000
065030          GO TO 4170-EXIT                                         06503000
065040        WHEN                                                      06504000
065050          CAT17-CODE (IX-CAT17) = DDXX (X1)                       06505000
065060          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06506000
065070          MOVE 'Y' TO SW-CAT17.                                   06507000
065080                                                                  06508000
065090 4170-EXIT.                                                       06509000
065100     EXIT.                                                        06510000
065110                                                                  06511000
065120***************************************************************   06512000
065130******       L A S T   S O U R C E   S T A T E M E N T    *****   06513000
065140***************************************************************   06514000
