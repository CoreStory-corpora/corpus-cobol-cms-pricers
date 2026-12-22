000100 IDENTIFICATION DIVISION.                                         00010000
000200 PROGRAM-ID.    IPCAL210.                                         00020000
000400*REMARKS.       CMS.                                              00040000
000500******************************************************************00050000
000600*  FIRST IPF STARTED 01/01/2005 - NEW IPF YEAR BEGINS OCTOBER 1  *00060000
000610******************************************************************00061000
000620*--------------- U P D A T E S ----------------------------------*00062000
000648*  -- UPDATED COMOR210 COPYBOOK                                  *00064819
000649*  -- UPDATED - PSF WITH SUPPLEMENTAL WAGE INDEX                 *00064919
000650*  -- UPDATED - PROCESSING DIAG CODES                            *00065019
000651*             - CODE-FIRST LOOK UP DIAG #2                       *00065119
000652*             - COMORBIDITY LOOK UP DIAG #2-#25                  *00065219
000653*  -- UPDATED RATES                                              *00065319
000654*     IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'                *00065419
000655*        MOVE 0815.22  TO IPF-BUDGNUT-RATE-AMT                   *00065519
000656*        MOVE 0350.97  TO IPF-ECT-RATE-AMT                       *00065619
000657*     ELSE                                                       *00065719
000658*        MOVE 0799.27  TO IPF-BUDGNUT-RATE-AMT                   *00065819
000659*        MOVE 0344.10  TO IPF-ECT-RATE-AMT                       *00065919
000660*     END-IF.                                                    *00066019
000661*     MOVE 14630.00 TO IPF-OUTL-THRES-AMT.                       *00066119
000662*     MOVE 0.77300  TO IPF-LABOR-SHARE.                          *00066219
000663*     MOVE 0.22700  TO IPF-NLABOR-SHARE.                         *00066319
000664*                                                                *00066419
000666******************************************************************00066606
000667 DATE-COMPILED.                                                   00066706
000668 ENVIRONMENT DIVISION.                                            00066800
000670 CONFIGURATION SECTION.                                           00067000
000680 SOURCE-COMPUTER.            IBM-370.                             00068000
000690 OBJECT-COMPUTER.            IBM-370.                             00069000
000700 INPUT-OUTPUT  SECTION.                                           00070000
000800 FILE-CONTROL.                                                    00080000
000900     EJECT                                                        00090000
001000 DATA DIVISION.                                                   00100000
001100 FILE SECTION.                                                    00110000
001200                                                                  00120000
001300 WORKING-STORAGE SECTION.                                         00130000
001400 01  FILLER                         PIC X(40)  VALUE              00140005
001500     'IPCAL210 - W O R K I N G   S T O R A G E'.                  00150000
001600 01  CAL-VERSION             PIC X(05)  VALUE 'C21.0'.            00160000
001700 01  WS-IPF-GEO-RURAL-ADJ    PIC 9(01)V9(03).                     00170000
001800 01  SUB                     PIC 999   VALUE 0.                   00180000
001900 01  SUB2                    PIC 999   VALUE 0.                   00190000
002000 01  DAYS-UPTO-21            PIC 9(05) VALUE 0.                   00200000
002100 01  DAYS-OVER-21            PIC 9(05) VALUE 0.                   00210000
002200 01  DAYS-UPTO-9             PIC 9(05) VALUE 0.                   00220000
002300 01  DAYS-OVER-9             PIC 9(05) VALUE 0.                   00230000
002400 01  X1                      PIC 9(05)  COMP SYNC VALUE 0.        00240000
002500 01  X2                      PIC 9(05)  COMP SYNC VALUE 0.        00250000
002600 01  HOLDADJ                 PIC 9(02)V9(4)  COMP SYNC VALUE 0.   00260000
002700 01  WK-FED-PORTION          PIC 9(07)V9(2)  VALUE 0.             00270000
002800 01  WK-TEACH-PORTION        PIC 9(07)V9(2)  VALUE 0.             00280000
002900 01  WK-PER-DIEM-AMT         PIC 9(07)V9(2)  VALUE 0.             00290000
003000 01  WK-ADJ-PER-DIEM-STEP1   PIC 9(07)V9(2)  VALUE 0.             00300000
003100 01  WK-ADJ-PER-DIEM-STEP2   PIC 9(07)V9(2)  VALUE 0.             00310000
003200 01  WK-TOTAL-LOS            PIC 9(03) VALUE 0.                   00320000
003300 01  SW-CATS.                                                     00330000
003400     05 SW-STOP-CATS         PIC X     VALUE SPACE.               00340000
003500     05 SW-CAT1              PIC X     VALUE SPACE.               00350000
003600     05 SW-CAT2              PIC X     VALUE SPACE.               00360000
003700     05 SW-CAT3              PIC X     VALUE SPACE.               00370000
003800     05 SW-CAT4              PIC X     VALUE SPACE.               00380000
003900     05 SW-CAT5              PIC X     VALUE SPACE.               00390000
004000     05 SW-CAT6              PIC X     VALUE SPACE.               00400000
004100     05 SW-CAT6P             PIC X     VALUE SPACE.               00410000
004200     05 SW-CAT7              PIC X     VALUE SPACE.               00420000
004300     05 SW-CAT8              PIC X     VALUE SPACE.               00430000
004400     05 SW-CAT9              PIC X     VALUE SPACE.               00440000
004500     05 SW-CAT10             PIC X     VALUE SPACE.               00450000
004600     05 SW-CAT11             PIC X     VALUE SPACE.               00460000
004700     05 SW-CAT12             PIC X     VALUE SPACE.               00470000
004800     05 SW-CAT13             PIC X     VALUE SPACE.               00480000
004900     05 SW-CAT14             PIC X     VALUE SPACE.               00490000
005000     05 SW-CAT15             PIC X     VALUE SPACE.               00500000
005100     05 SW-CAT16             PIC X     VALUE SPACE.               00510000
005200     05 SW-CAT17             PIC X     VALUE SPACE.               00520000
005300                                                                  00530000
005400     EJECT                                                        00540000
005500***************************************************************   00550000
005600*    COMORBIDITY TABLES                                       *   00560000
005700***************************************************************   00570000
005800     COPY COMOR210.                                               00580003
005900     EJECT                                                        00590000
006000******************************************************************00600000
006100***    INREC IS A SKEL OF FILE TO BE USED   FOR TESTING ONLY      00610000
006200*          OR IT IS THE CODE PASSED FROM PRICER                   00620000
006300***************************************************************   00630000
006400                                                                  00640000
006500 01  WK-COMORBIDITY-DATA.                                         00650000
006600     05  DDX.                                                     00660000
006700         10  DDXX         OCCURS 25 TIMES.                        00670000
006800             20 WK-DDXX1     PIC X.                               00680000
006900             20 WK-DDXX2     PIC X.                               00690000
007000             20 WK-DDXX3     PIC X.                               00700000
007100             20 WK-DDXX4     PIC X.                               00710000
007200             20 WK-DDXX5     PIC X.                               00720000
007300             20 WK-DDXX6     PIC X.                               00730000
007400             20 WK-DDXX7     PIC X.                               00740000
007500     05  SRG.                                                     00750000
007600         10  SRGX         PIC X(07)  OCCURS 25 TIMES.             00760000
007700                                                                  00770000
007800***************************************************************   00780000
007900* NO TABLE CHANGES FOR FY2021                                 *   00790004
008000***************************************************************   00800000
008100 01  DRG-FACTOR-TABLE.                                            00810000
008200     02  TB-DRG-DATA.                                             00820000
008300         10  FILLER      PIC X(07) VALUE '056 105'.               00830000
008400         10  FILLER      PIC X(07) VALUE '057 105'.               00840000
008500         10  FILLER      PIC X(07) VALUE '080 107'.               00850000
008600         10  FILLER      PIC X(07) VALUE '081 107'.               00860000
008700         10  FILLER      PIC X(07) VALUE '876 122'.               00870000
008800         10  FILLER      PIC X(07) VALUE '880 105'.               00880000
008900         10  FILLER      PIC X(07) VALUE '881 099'.               00890000
009000         10  FILLER      PIC X(07) VALUE '882 102'.               00900000
009100         10  FILLER      PIC X(07) VALUE '883 102'.               00910000
009200         10  FILLER      PIC X(07) VALUE '884 103'.               00920000
009300         10  FILLER      PIC X(07) VALUE '885 100'.               00930000
009400         10  FILLER      PIC X(07) VALUE '886 099'.               00940000
009500         10  FILLER      PIC X(07) VALUE '887 092'.               00950000
009600         10  FILLER      PIC X(07) VALUE '894 097'.               00960000
009700         10  FILLER      PIC X(07) VALUE '895 102'.               00970000
009800         10  FILLER      PIC X(07) VALUE '896 088'.               00980000
009900         10  FILLER      PIC X(07) VALUE '897 088'.               00990000
010000     02  TB-DRG-DATA2 REDEFINES TB-DRG-DATA OCCURS 17             01000000
010100             ASCENDING KEY IS TB-DRG-CODE                         01010000
010200             INDEXED BY DRGSUB.                                   01020000
010300          05  TB-DRG-CODE           PIC XXX.                      01030000
010400          05  TB-DRG-ADJUSTMENTS  OCCURS 1.                       01040000
010500              10  FILLER            PIC X.                        01050000
010600              10  TB-DRG-FACTOR     PIC 9V99.                     01060000
010700                                                                  01070000
010800***************************************************************   01080000
010810* NO TABLE CHANGES FOR FY2021                                 *   01081004
011000***************************************************************   01100000
011100 01  CODE-FIRST-TABLE.                                            01110000
011200     02  TB-FST-DATA.                                             01120000
011300         10  FILLER      PIC X(11) VALUE 'F0150   103'.           01130000
011400         10  FILLER      PIC X(11) VALUE 'F0151   103'.           01140000
011500         10  FILLER      PIC X(11) VALUE 'F0280   103'.           01150000
011600         10  FILLER      PIC X(11) VALUE 'F0281   103'.           01160000
011700         10  FILLER      PIC X(11) VALUE 'F04     103'.           01170000
011800         10  FILLER      PIC X(11) VALUE 'F05     105'.           01180000
011900         10  FILLER      PIC X(11) VALUE 'F060    103'.           01190000
012000         10  FILLER      PIC X(11) VALUE 'F061    103'.           01200000
012100         10  FILLER      PIC X(11) VALUE 'F062    103'.           01210000
012200         10  FILLER      PIC X(11) VALUE 'F0630   103'.           01220000
012300         10  FILLER      PIC X(11) VALUE 'F0631   103'.           01230000
012400         10  FILLER      PIC X(11) VALUE 'F0632   103'.           01240000
012500         10  FILLER      PIC X(11) VALUE 'F0633   103'.           01250000
012600         10  FILLER      PIC X(11) VALUE 'F0634   103'.           01260000
012700         10  FILLER      PIC X(11) VALUE 'F064    103'.           01270000
012800         10  FILLER      PIC X(11) VALUE 'F068    103'.           01280000
012900         10  FILLER      PIC X(11) VALUE 'F4542   102'.           01290000
013000     02  TB-FST-DATA2 REDEFINES TB-FST-DATA OCCURS 17             01300000
013100             ASCENDING KEY IS TB-FST-CODE                         01310000
013200             INDEXED BY FSTSUB.                                   01320000
013300          05  TB-FST-CODE           PIC X(07).                    01330000
013400          05  TB-FST-ADJUSTMENTS  OCCURS 1.                       01340000
013500              10  FILLER            PIC X.                        01350000
013600              10  TB-FST-FACTOR     PIC 9V99.                     01360000
013700                                                                  01370000
013710***************************************************************   01371004
013720* NO TABLE CHANGES FOR FY2021                                 *   01372004
013730***************************************************************   01373004
013900 01  DAY-ADJUSTMENTS.                                             01390000
014000     02  DAY-VALUES.                                              01400000
014100         10  DAY1        PIC XXX  VALUE '000'.                    01410000
014200         10  DAY2        PIC XXX  VALUE '112'.                    01420000
014300         10  DAY3        PIC XXX  VALUE '108'.                    01430000
014400         10  DAY4        PIC XXX  VALUE '105'.                    01440000
014500         10  DAY5        PIC XXX  VALUE '104'.                    01450000
014600         10  DAY6        PIC XXX  VALUE '102'.                    01460000
014700         10  DAY7        PIC XXX  VALUE '101'.                    01470000
014800         10  DAY8        PIC XXX  VALUE '101'.                    01480000
014900         10  DAY9        PIC XXX  VALUE '100'.                    01490000
015000         10  DAY10       PIC XXX  VALUE '100'.                    01500000
015100         10  DAY11       PIC XXX  VALUE '099'.                    01510000
015200         10  DAY12       PIC XXX  VALUE '099'.                    01520000
015300         10  DAY13       PIC XXX  VALUE '099'.                    01530000
015400         10  DAY14       PIC XXX  VALUE '099'.                    01540000
015500         10  DAY15       PIC XXX  VALUE '098'.                    01550000
015600         10  DAY16       PIC XXX  VALUE '097'.                    01560000
015700         10  DAY17       PIC XXX  VALUE '097'.                    01570000
015800         10  DAY18       PIC XXX  VALUE '096'.                    01580000
015900         10  DAY19       PIC XXX  VALUE '095'.                    01590000
016000         10  DAY20       PIC XXX  VALUE '095'.                    01600000
016100         10  DAY21       PIC XXX  VALUE '095'.                    01610000
016200         10  DAY21-OVER  PIC XXX  VALUE '092'.                    01620000
016300     02  DAY-VALUES2 REDEFINES DAY-VALUES OCCURS 22.              01630000
016400         10 DAY-VALUE2   PIC 9V99.                                01640000
016500     EJECT                                                        01650000
016600 LINKAGE SECTION.                                                 01660000
016700                                                                  01670000
016800***************************************************************   01680000
016900*    THIS DATA IS CALCULATED BY THIS PPCAL  SUBROUTINE        *   01690000
017000*    AND PASSED BACK TO THE CALLING PROGRAM                   *   01700000
017100*            RETURN CODE VALUES (IPF-RTC)                     *   01710000
017200*                                                             *   01720000
017300*            IPF-RTC 00-49 = HOW THE BILL WAS PAID            *   01730000
017400*                                                             *   01740000
017500*              00 = PAID NORMAL IPF PAYMENT                   *   01750000
017600*              02 = PAID AS A COST-OUTLIER                    *   01760000
017700*              03 = PRIOR DAYS BILL - VARIABLE PER DIEM       *   01770000
017800*              04 = COMBO OF '02' AND '03'                    *   01780000
017900*              60 = DRG NOT FOUND, CODES FIRST TABLE LOOK UP  *   01790000
018000*                                                             *   01800000
018100*                                                             *   01810000
018200*            IPF-RTC 50-99 = WHY THE BILL WAS NOT PAID        *   01820000
018300*              51 = NO PROVIDER SPECIFIC INFO FOUND           *   01830000
018400*              52 = INVALID CBSA# IN PROVIDER FILE            *   01840000
018500*                   OR INVALID WAGE INDEX                     *   01850000
018600*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *   01860000
018700*              54 = BILL-DRG INVALID                              01870000
018800*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *   01880000
018900*                                      OR                     *   01890000
019000*                   DISCHARGE DATE < CBSA EFF START DATE      *   01900000
019100*                                      OR                     *   01910000
019200*                   DISCHARGE DATE > 20060630 START CBSA AND  *   01920000
019300*                 SELECTED PROV EFF DATE < 20060701 START CBSA*   01930000
019400*                   FOR PPS                                   *   01940000
019500*              56 = INVALID LENGTH OF STAY                    *   01950000
019600*              57 = INVALID AGE                               *   01960000
019700*              58 = INVALID PPS FED BLEND INDICATOR           *   01970000
019800*              98 = CANNOT PROCESS BILL OUTSIDE THIS VERSION  *   01980000
019900***************************************************************   01990000
020000*******************************************************           02000000
020100*    PASSED FROM IPDRV                                *           02010000
020200*******************************************************           02020000
020300 01  BILL-INPUT-DATA.                                             02030000
020400     05  BILL-IN-DATA.                                            02040000
020500         10  BILL-NPI-NUMBER.                                     02050000
020600             15  BILL-NPI            PIC X(08).                   02060000
020700             15  BILL-NPI-FILLER     PIC X(02).                   02070000
020800         10  BILL-PROVIDER-NO        PIC X(06).                   02080000
020900         10  BILL-HIC-NO             PIC X(12).                   02090000
021000         10  BILL-DISCHARGE-DATE.                                 02100000
021100             15  BILL-D-CC           PIC 9(02).                   02110000
021200             15  BILL-D-YY           PIC 9(02).                   02120000
021300             15  BILL-D-MM           PIC 9(02).                   02130000
021400             15  BILL-D-DD           PIC 9(02).                   02140000
021500         10  BILL-PATIENT-STATUS     PIC X(02).                   02150000
021600         10  BILL-AGE                PIC 9(03).                   02160000
021700         10  BILL-DRG                PIC 9(03).                   02170000
021800         10  BILL-LOS                PIC 9(05).                   02180000
021900         10  BILL-OUTL-OCCUR-IND     PIC X(01).                   02190000
022000         10  BILL-SRC-OF-ADMISSION   PIC X(01).                   02200000
022100         10  BILL-ECT-NO-OF-UNITS    PIC 9(03).                   02210000
022200         10  BILL-CHARGES-CLAIMED    PIC 9(07)V9(02).             02220000
022300         10  BILL-DIAG-PROC-DATA.                                 02230000
022400             15  BILL-OTHER-DIAG-DATA   OCCURS 25 TIMES.          02240000
022500                 20  BILL-DDXX-1ST     PIC X.                     02250000
022600                 20  FILLER            PIC X(06).                 02260000
022700             15  BILL-OTHER-PROC-DATA PIC X(07)  OCCURS 25 TIMES. 02270000
022800         10  BILL-PRIOR-DAYS         PIC 9(03).                   02280000
022900*******************************************************           02290000
023000*    PASSED AND RETURNED BY IPCAL                     *           02300000
023100*******************************************************           02310000
023200 01  IPF-DATA-VARIABLES.                                          02320000
023300         10  IPF-RTC                 PIC 9(02).                   02330000
023400         10  IPF-MSA-CBSA            PIC X(05).                   02340000
023500         10  IPF-MSA-CODE REDEFINES IPF-MSA-CBSA.                 02350000
023600             15  IPF-MSA             PIC X(04).                   02360000
023700             15  FILLER              PIC X.                       02370000
023800         10  IPF-CBSA-CODE REDEFINES IPF-MSA-CBSA.                02380000
023900             15  IPF-CBSA            PIC X(05).                   02390000
024000         10  IPF-WAGE-INDEX          PIC 9(02)V9(04).             02400000
024100         10  IPF-LABOR-SHARE         PIC 9(01)V9(05).             02410000
024200         10  IPF-NLABOR-SHARE        PIC 9(01)V9(05).             02420000
024300         10  IPF-COLA                PIC 9(01)V9(03).             02430000
024400         10  IPF-STD-FACTOR          PIC 9(01)V9(05).             02440000
024500         10  IPF-COMORB-FACTOR       PIC 9(01)V9(05).             02450000
024600         10  IPF-AGE-ADJ             PIC 9(01)V9(02).             02460000
024700         10  IPF-DRG-FACTOR          PIC 9(01)V9(02).             02470000
024800         10  IPF-GEO-RURAL-ADJ       PIC 9(01)V9(02).             02480000
024900         10  IPF-EMERG-ADJ           PIC 9(01)V9(02).             02490000
025000         10  IPF-TEACH-ADJ           PIC 9(01)V9(02).             02500000
025100         10  IPF-FED-PPS-BLEND-IND   PIC X.                       02510000
025200         10  IPF-CAL-VERSION         PIC X(05).                   02520000
025300         10  IPF-CSTCHG-RATIO        PIC 9(01)V9(03).             02530000
025400         10  FILLER                  PIC X(08).                   02540000
025500                                                                  02550000
025600*******************************************************           02560000
025700*    PASSED AND RETURNED BY IPCAL                     *           02570000
025800*******************************************************           02580000
025900 01  IPF-ADDITIONAL-VARIABLES.                                    02590000
026000     02  IPF-MF-VARIABLES.                                        02600000
026100         10  IPF-100PCT-STOPLOS-AMT      PIC 9(07)V9(02).         02610000
026200         10  IPF-TOT-PAYMENT             PIC 9(07)V9(02).         02620000
026300         10  IPF-FED-PAYMENT             PIC 9(07)V9(02).         02630000
026400         10  IPF-FAC-PAYMENT             PIC 9(07)V9(02).         02640000
026500         10  IPF-ECT-PAYMENT             PIC 9(07)V9(02).         02650000
026600         10  IPF-OUTLIER-PAYMENT         PIC 9(07)V9(02).         02660000
026700         10  IPF-OUTL-COST               PIC 9(07)V9(02).         02670000
026800         10  IPF-OUTL-ADJ-COST           PIC 9(07)V9(02).         02680000
026900         10  IPF-OUTL-PER-DIEM-AMT       PIC 9(07)V9(02).         02690000
027000         10  IPF-OUTL-THRES-AMT          PIC 9(07)V9(02).         02700000
027100         10  IPF-OUTL-THRES-ADJ-AMT      PIC 9(07)V9(02).         02710000
027200         10  IPF-ADJUSTED-PER-DIEM-AMT   PIC 9(07)V9(02).         02720000
027300         10  IPF-WAGE-ADJ-AMT            PIC 9(07)V9(02).         02730000
027400         10  IPF-LABOR-BASE-AMT          PIC 9(07)V9(05).         02740000
027500         10  IPF-NLABOR-BASE-AMT         PIC 9(07)V9(05).         02750000
027600         10  IPF-OUTL-LABOR-BASE-AMT     PIC 9(07)V9(05).         02760000
027700         10  IPF-OUTL-NLABOR-BASE-AMT    PIC 9(07)V9(05).         02770000
027800         10  IPF-BUDGNUT-RATE-AMT        PIC 9(05)V9(02).         02780000
027900         10  IPF-ECT-RATE-AMT            PIC 9(05)V9(02).         02790000
028000         10  IPF-TEACH-PAYMENT           PIC 9(07)V9(02).         02800000
028100         10  FILLER                      PIC X(01).               02810000
028200      02 IPF-PC-VARIABLES.                                        02820000
028300         10  IPF-PC-DATA                 PIC X(44).               02830000
028400                                                                  02840000
028500 01  PRICER-OPT-VERS-SW.                                          02850000
028600     02  PRICER-OPTION-SW          PIC X(01).                     02860000
028700         88  VARIABLES                  VALUE 'S'.                02870000
028800         88  PROV-RECORD-PASSED         VALUE 'P'.                02880000
028900         88  ALL-TABLES-PASSED          VALUE 'B'.                02890000
029000         88  PC-PRICER                  VALUE 'C'.                02900000
029100     02  IPF-VERSIONS.                                            02910000
029200         10  IPDRV-VERSION         PIC X(05).                     02920000
029300                                                                  02930000
029400**************************************************************    02940000
029500*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BACK FROM *    02950000
029600*      THE IPCAL056 PROGRAM FOR PROCESSING                   *    02960000
029700**************************************************************    02970000
029800 01  PROV-NEW-HOLD.                                               02980000
029900     02  PROV-NEWREC-HOLD1.                                       02990000
030000         05  P-NEW-NPI10.                                         03000000
030100             10  P-NEW-NPI8             PIC X(08).                03010000
030200             10  P-NEW-NPI-FILLER       PIC X(02).                03020000
030300         05  P-NEW-PROVIDER-NO.                                   03030000
030400             88  P-NEW-DSH-ADJ-PROVIDERS                          03040000
030500                             VALUE '180049' '190044' '190144'     03050000
030600                                   '190191' '330047' '340085'     03060000
030700                                   '370016' '370149' '420043'.    03070000
030800             10  P-NEW-STATE            PIC 9(02).                03080000
030900             10  FILLER                 PIC X(04).                03090000
031000         05  P-NEW-DATE-DATA.                                     03100000
031100             10  P-NEW-EFF-DATE.                                  03110000
031200                 15  P-NEW-EFF-DT-CC    PIC 9(02).                03120000
031300                 15  P-NEW-EFF-DT-YY    PIC 9(02).                03130000
031400                 15  P-NEW-EFF-DT-MM    PIC 9(02).                03140000
031500                 15  P-NEW-EFF-DT-DD    PIC 9(02).                03150000
031600             10  P-NEW-FY-BEGIN-DATE.                             03160000
031700                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).                03170000
031800                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).                03180000
031900                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).                03190000
032000                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).                03200000
032100             10  P-NEW-REPORT-DATE.                               03210000
032200                 15  P-NEW-REPORT-DT-CC PIC 9(02).                03220000
032300                 15  P-NEW-REPORT-DT-YY PIC 9(02).                03230000
032400                 15  P-NEW-REPORT-DT-MM PIC 9(02).                03240000
032500                 15  P-NEW-REPORT-DT-DD PIC 9(02).                03250000
032600             10  P-NEW-TERMINATION-DATE.                          03260000
032700                 15  P-NEW-TERM-DT-CC   PIC 9(02).                03270000
032800                 15  P-NEW-TERM-DT-YY   PIC 9(02).                03280000
032900                 15  P-NEW-TERM-DT-MM   PIC 9(02).                03290000
033000                 15  P-NEW-TERM-DT-DD   PIC 9(02).                03300000
033100         05  P-NEW-WAIVER-CODE          PIC X(01).                03310000
033200             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              03320000
033300         05  P-NEW-INTER-NO             PIC 9(05).                03330000
033400         05  P-NEW-PROVIDER-TYPE        PIC X(02).                03340000
033500             88  P-N-SOLE-COMMUNITY-PROV    VALUE '01' '11'.      03350000
033600             88  P-N-REFERRAL-CENTER        VALUE '07' '11'       03360000
033700                                                  '15' '17'       03370000
033800                                                  '22'.           03380000
033900             88  P-N-INDIAN-HEALTH-SERVICE  VALUE '08'.           03390000
034000             88  P-N-REDESIGNATED-RURAL-YR1 VALUE '09'.           03400000
034100             88  P-N-REDESIGNATED-RURAL-YR2 VALUE '10'.           03410000
034200             88  P-N-SOLE-COM-REF-CENT      VALUE '11'.           03420000
034300             88  P-N-MDH-REBASED-FY90       VALUE '14' '15'.      03430000
034400             88  P-N-MDH-RRC-REBASED-FY90   VALUE '15'.           03440000
034500             88  P-N-SCH-REBASED-FY90       VALUE '16' '17'.      03450000
034600             88  P-N-SCH-RRC-REBASED-FY90   VALUE '17'.           03460000
034700             88  P-N-MEDICAL-ASSIST-FACIL   VALUE '18'.           03470000
034800             88  P-N-EACH                   VALUE '21' '22'.      03480000
034900             88  P-N-EACH-REFERRAL-CENTER   VALUE '22'.           03490000
035000             88  P-N-NHCMQ-II-SNF           VALUE '32'.           03500000
035100             88  P-N-NHCMQ-III-SNF          VALUE '33'.           03510000
035200         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).                03520000
035300             88  P-N-NEW-ENGLAND            VALUE  1.             03530000
035400             88  P-N-MIDDLE-ATLANTIC        VALUE  2.             03540000
035500             88  P-N-SOUTH-ATLANTIC         VALUE  3.             03550000
035600             88  P-N-EAST-NORTH-CENTRAL     VALUE  4.             03560000
035700             88  P-N-EAST-SOUTH-CENTRAL     VALUE  5.             03570000
035800             88  P-N-WEST-NORTH-CENTRAL     VALUE  6.             03580000
035900             88  P-N-WEST-SOUTH-CENTRAL     VALUE  7.             03590000
036000             88  P-N-MOUNTAIN               VALUE  8.             03600000
036100             88  P-N-PACIFIC                VALUE  9.             03610000
036200         05  P-NEW-CURRENT-DIV   REDEFINES                        03620000
036300                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).         03630000
036400             88  P-N-VALID-CENSUS-DIV    VALUE 1 THRU 9.          03640000
036500         05  P-NEW-MSA-DATA.                                      03650000
036600             10  P-NEW-CHG-CODE-INDEX       PIC X.                03660000
036700             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 03670000
036800             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   03680000
036900                             P-NEW-GEO-LOC-MSAX  PIC 9(04).       03690000
037000             10  P-NEW-GEO REDEFINES                              03700000
037100                                 P-NEW-GEO-LOC-MSAX.              03710000
037200                 15  P-NEW-GEO-RURAL-1ST.                         03720000
037300                     20  P-NEW-GEO-RURAL  PIC XX.                 03730000
037400                         88  P-NEW-GEO-MSAX-RURAL VALUE '  '.     03740000
037500                 15  P-NEW-GEO-RURAL-2ND        PIC XX.           03750000
037600             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 03760000
037700             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 03770000
037800             10  P-NEW-STAND-AMT-LOC-MSA9                         03780000
037900       REDEFINES P-NEW-STAND-AMT-LOC-MSA.                         03790000
038000                 15  P-NEW-RURAL-1ST.                             03800000
038100                     20  P-NEW-STAND-RURAL  PIC XX.               03810000
038200                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    03820000
038300                 15  P-NEW-RURAL-2ND        PIC XX.               03830000
038400         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                    03840000
038500                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           03850000
038600                 88  P-NEW-SCH-YR82       VALUE   '82'.           03860000
038700                 88  P-NEW-SCH-YR87       VALUE   '87'.           03870000
038800         05  P-NEW-LUGAR                    PIC X.                03880000
038900         05  P-NEW-TEMP-RELIEF-IND          PIC X.                03890000
039000         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                03900000
039100         05  FILLER                         PIC X(05).            03910000
039200     02  PROV-NEWREC-HOLD2.                                       03920000
039300         05  P-NEW-VARIABLES.                                     03930000
039400             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).        03940000
039500             10  P-NEW-COLA              PIC  9(01)V9(03).        03950000
039600             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).        03960000
039700             10  P-NEW-BED-SIZE          PIC  9(05).              03970000
039800             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).        03980000
039900             10  P-NEW-CMI               PIC  9(01)V9(04).        03990000
040000             10  P-NEW-SSI-RATIO         PIC  V9(04).             04000000
040100             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).             04010000
040200             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).              04020000
040300             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).        04030000
040400             10  P-NEW-DSH-PERCENT       PIC  V9(04).             04040000
040500             10  P-NEW-FYE-DATE          PIC  X(08).              04050000
040600         05  P-NEW-CBSA-DATA.                                     04060000
040700             10  P-NEW-CBSA-SPEC-PAY-IND   PIC X.                 04070000
040800             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.                 04080000
040900             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.  04090000
041000             10  P-NEW-CBSA-GEO-LOCX REDEFINES                    04100000
041100                 P-NEW-CBSA-GEO-LOC.                              04110000
041200                 15  P-NEW-CBSA-GEO-RURAL-1ST.                    04120000
041300                     20  P-NEW-CBSA-GEO-RURAL  PIC XXX.           04130000
041400                         88  P-NEW-CBSA-GEO-RURAL-CHECK           04140000
041500                             VALUE '   '.                         04150000
041600                 15  P-NEW-CBSA-GEO-RURAL-2ND PIC XX.             04160000
041700             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.  04170000
041800             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.  04180000
041900             10  P-NEW-CBSA-SPEC-WI        PIC 9(02)V9(04).       04190000
042000             10  P-NEW-CBSA-SPEC-WI-N  REDEFINES                  04200000
042100                 P-NEW-CBSA-SPEC-WI        PIC 9(06).             04210000
042200     02  PROV-NEWREC-HOLD3.                                       04220000
042300         05  P-NEW-PASS-AMT-DATA.                                 04230000
042400             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.          04240000
042500             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.          04250000
042600             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.          04260000
042700             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          04270000
042800         05  P-NEW-CAPI-DATA.                                     04280000
042900             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 04290000
043000             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          04300000
043100             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          04310000
043200             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        04320000
043300             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             04330000
043400             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 04340000
043500             15  P-NEW-CAPI-IME            PIC 9V9999.            04350000
043600             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          04360000
043700             15  P-VAL-BASED-PURCH-SCORE    PIC 9V999.            04370000
043800*-----------------------------------------------------------------04380000
043900*                SUPPLEMENTAL WAGE INDEX                          04390000
044000*    1=PRIOR YEAR WAGE INDEX                                      04400000
044100*    2=CURRENT YEAR IPPS-COMPARABLE WAGE INDEX (LTCHS ONLY)       04410000
044200*    3=FUTURE USE                                                 04420000
044300*    4=FUTURE USE                                                 04430000
044400         05  P-NEW-SUPPLEMENTAL-WI.                               04440000
044500             10  P-NEW-SUPP-WI-IND         PIC X.                 04450000
044600                 88 SUPP-WI-PRIOR-YEAR     VALUE '1'.             04460000
044700             10  P-NEW-SUPP-WI             PIC 9(2)V9(04).        04470000
044800         05  FILLER                        PIC X(11).             04480000
044900******************************************************************04490000
045000                                                                  04500000
045100 01  WAGE-INDEX-RECORD.                                           04510000
045200     05  W-CBSA              PIC 9(5).                            04520000
045300     05  W-SIZE              PIC X(01).                           04530000
045400         88  LARGE-URBAN       VALUE 'L'.                         04540000
045500         88  OTHER-URBAN       VALUE 'O'.                         04550000
045600         88  ALL-RURAL         VALUE 'R'.                         04560000
045700     05  W-CBSA-EFF-DATE     PIC 9(8).                            04570000
045800     05  FILLER              PIC X.                               04580000
045900     05  W-CBSA-WAGE-INDEX   PIC S9(02)V9(04).                    04590000
046000     05  FILLER              PIC S9(02)V9(04).                    04600000
046100     EJECT                                                        04610000
046200 PROCEDURE DIVISION  USING BILL-INPUT-DATA                        04620000
046300                           IPF-DATA-VARIABLES                     04630000
046400                           IPF-ADDITIONAL-VARIABLES               04640000
046500                           PRICER-OPT-VERS-SW                     04650000
046600                           PROV-NEW-HOLD                          04660000
046700                           WAGE-INDEX-RECORD.                     04670000
046800                                                                  04680000
046900***************************************************************   04690000
047000*    PROCESSING:                                              *   04700000
047100*        A. WILL PROCESS CASES BASED ON DISCHARGE DATE        *   04710000
047200*        B. INITIALIZE IPCAL  HOLD VARIABLES.                 *   04720000
047300*        C. EDIT THE DATA PASSED FROM THE BILL BEFORE         *   04730000
047400*           ATTEMPTING TO CALCULATE IPF. IF THIS BILL         *   04740000
047500*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *   04750000
047600*           GOBACK.                                           *   04760000
047700*        D. ASSEMBLE PRICING COMPONENTS.                      *   04770000
047800*        E. CALCULATE THE PRICE.                              *   04780000
047900***************************************************************   04790000
048000                                                                  04800000
048100     PERFORM 0200-MAINLINE-CONTROL THRU 0200-EXIT.                04810000
048200                                                                  04820000
048300     MOVE CAL-VERSION  TO  IPF-CAL-VERSION.                       04830000
048400                                                                  04840000
048500     GOBACK.                                                      04850000
048600                                                                  04860000
048700 0200-MAINLINE-CONTROL.                                           04870000
048800                                                                  04880000
048900     PERFORM 1000-EDIT-THE-BILL-INFO.                             04890000
049000                                                                  04900000
049100     IF  IPF-RTC = 00                                             04910000
049200         PERFORM 2000-ASSEMBLE-PPS-VARIABLES THRU                 04920000
049300                 2000-EXIT                                        04930000
049400         PERFORM 3000-CALC-PAYMENT THRU                           04940000
049500                 3000-EXIT.                                       04950000
049600                                                                  04960000
049700 0200-EXIT.   EXIT.                                               04970000
049800                                                                  04980000
049900 1000-EDIT-THE-BILL-INFO.                                         04990000
050000***************************************************************   05000000
050100*    BILL DATA EDITS IF ANY FAIL SET IPF-RTC                  *   05010000
050200*    AND DO NOT ATTEMPT TO PRICE.                             *   05020000
050300***************************************************************   05030000
050400     MOVE SPACES TO WK-COMORBIDITY-DATA.                          05040000
050500                                                                  05050000
050600     IF  IPF-RTC = 00                                             05060000
050700         IF  P-NEW-WAIVER-STATE                                   05070000
050800             MOVE 53 TO IPF-RTC.                                  05080000
050900*-------------------------------------------------------------*   05090000
051000*    FOR FY2020, REMOVED LIST OF INVALID DRG CODES.           *   05100000
051100*    HOWEVER, A DRG IS A REQUIRED FIELD AND MUST HAVE A VALUE *   05110000
051200*-------------------------------------------------------------*   05120000
051300     IF  IPF-RTC = 00                                             05130000
051400         IF  BILL-DRG = ZEROES OR SPACES                          05140000
051500             MOVE 54 TO IPF-RTC.                                  05150000
051600                                                                  05160000
051700     IF IPF-RTC = 00                                              05170000
051800        IF  ((BILL-DISCHARGE-DATE < P-NEW-EFF-DATE) OR            05180000
051900             (BILL-DISCHARGE-DATE < W-CBSA-EFF-DATE))             05190000
052000              MOVE 55 TO IPF-RTC.                                 05200000
052100                                                                  05210000
052200     IF IPF-RTC = 00                                              05220000
052300         IF  BILL-LOS NOT NUMERIC OR                              05230000
052400             BILL-LOS = ZERO                                      05240000
052500             MOVE 56 TO IPF-RTC.                                  05250000
052600                                                                  05260000
052700     IF IPF-RTC = 00                                              05270000
052800         IF  BILL-AGE NOT NUMERIC OR                              05280000
052900             BILL-AGE = ZERO                                      05290000
053000             MOVE 57 TO IPF-RTC.                                  05300000
053100                                                                  05310000
053200 2000-ASSEMBLE-PPS-VARIABLES.                                     05320000
053300***************************************************************   05330000
053400*    THE APPROPRIATE SET OF THESE IPF VARIABLES ARE SELECTED  *   05340000
053500*    DEPENDING ON THE BILL DISCHARGE DATE AND EFFECTIVE DATE  *   05350000
053600*    OF THAT VARIABLE.                                        *   05360000
053700*    3/31/2009 - THE STANDARDIZATION FACTOR WAS USED ONLY ONCE*   05370000
053800*    TO CORRECT WHERE A COMPUTER CODE INCORRECTLY ASSIGNED    *   05380000
053900*    NON-TEACHING STATUS TO MOST TEACHING FACILITIES.         *   05390000
054000*    IT HAS BEEN COMMENTED OUT AS IT IS NO LONGER NEEDED.     *   05400000
054100***************************************************************   05410000
054200     MOVE ALL '0'  TO IPF-MF-VARIABLES.                           05420000
054300                                                                  05430000
054400     IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'                  05440000
054500        MOVE 0815.22  TO IPF-BUDGNUT-RATE-AMT                     05450007
054600        MOVE 0350.97  TO IPF-ECT-RATE-AMT                         05460007
054700     ELSE                                                         05470000
054800        MOVE 0799.27  TO IPF-BUDGNUT-RATE-AMT                     05480007
054900        MOVE 0344.10  TO IPF-ECT-RATE-AMT                         05490007
055000     END-IF.                                                      05500000
055100                                                                  05510000
055200     MOVE 14630.00 TO IPF-OUTL-THRES-AMT.                         05520007
055300                                                                  05530000
055400     MOVE 0.77300  TO IPF-LABOR-SHARE.                            05540007
055500     MOVE 0.22700  TO IPF-NLABOR-SHARE.                           05550007
055600                                                                  05560000
055700     MOVE ZEROES   TO WK-FED-PORTION                              05570000
055800                      WK-TEACH-PORTION.                           05580000
055900                                                                  05590000
056000     IF P-NEW-STATE = 02 OR 12                                    05600000
056100         MOVE P-NEW-COLA TO IPF-COLA                              05610000
056200     ELSE                                                         05620000
056300         MOVE 1.000 TO IPF-COLA.                                  05630000
056400                                                                  05640000
056500***************************************************************   05650000
056600***  GET THE DRG ADJUSTMENT FACTORES OR FIRST CODES               05660000
056700***************************************************************   05670000
056800                                                                  05680000
056900     PERFORM 2600-GET-DRG-FACTORS THRU 2600-EXIT.                 05690000
057000                                                                  05700000
057100     IF IPF-RTC = '60'                                            05710000
057200         MOVE '00' TO IPF-RTC                                     05720000
057300         PERFORM 2700-GET-FIRST-CODES THRU 2700-EXIT.             05730000
057400                                                                  05740000
057500*******************************************************           05750000
057600***  GET THE COMORBIDITY FACTORS                                  05760000
057700***************************************************************   05770000
057800                                                                  05780000
057900     PERFORM 3300-GET-COMORBIDITY THRU 3300-EXIT.                 05790000
058000                                                                  05800000
058100***************************************************************   05810000
058200***  GET THE WAGE-INDEX                                           05820000
058300***************************************************************   05830000
058400                                                                  05840000
058500     MOVE W-CBSA-WAGE-INDEX TO IPF-WAGE-INDEX.                    05850000
058600                                                                  05860000
058700***************************************************************   05870000
058800***  GET THE AGE ADJUSTMENT                                       05880000
058900***************************************************************   05890000
059000                                                                  05900000
059100     IF BILL-AGE < 45                                             05910000
059200        MOVE 1.00 TO IPF-AGE-ADJ                                  05920000
059300        GO TO 2000-SKIP.                                          05930000
059400                                                                  05940000
059500     IF BILL-AGE < 50                                             05950000
059600        MOVE 1.01 TO IPF-AGE-ADJ                                  05960000
059700        GO TO 2000-SKIP.                                          05970000
059800                                                                  05980000
059900     IF BILL-AGE < 55                                             05990000
060000        MOVE 1.02 TO IPF-AGE-ADJ                                  06000000
060100        GO TO 2000-SKIP.                                          06010000
060200                                                                  06020000
060300     IF BILL-AGE < 60                                             06030000
060400        MOVE 1.04 TO IPF-AGE-ADJ                                  06040000
060500        GO TO 2000-SKIP.                                          06050000
060600                                                                  06060000
060700     IF BILL-AGE < 65                                             06070000
060800        MOVE 1.07 TO IPF-AGE-ADJ                                  06080000
060900        GO TO 2000-SKIP.                                          06090000
061000                                                                  06100000
061100     IF BILL-AGE < 70                                             06110000
061200        MOVE 1.10 TO IPF-AGE-ADJ                                  06120000
061300        GO TO 2000-SKIP.                                          06130000
061400                                                                  06140000
061500     IF BILL-AGE < 75                                             06150000
061600        MOVE 1.13 TO IPF-AGE-ADJ                                  06160000
061700        GO TO 2000-SKIP.                                          06170000
061800                                                                  06180000
061900     IF BILL-AGE < 80                                             06190000
062000        MOVE 1.15 TO IPF-AGE-ADJ                                  06200000
062100        GO TO 2000-SKIP.                                          06210000
062200                                                                  06220000
062300     MOVE 1.17 TO IPF-AGE-ADJ.                                    06230000
062400                                                                  06240000
062500 2000-SKIP.                                                       06250000
062600                                                                  06260000
062700***************************************************************   06270000
062800***  GET THE TEACHING ADJUSTMENT                                  06280000
062900***************************************************************   06290000
063000                                                                  06300000
063100     IF P-NEW-INTERN-RATIO NUMERIC                                06310000
063200        COMPUTE IPF-TEACH-ADJ ROUNDED =                           06320000
063300              ((1 + P-NEW-INTERN-RATIO) ** 0.5150)                06330000
063400     ELSE                                                         06340000
063500        MOVE 1.00 TO IPF-TEACH-ADJ.                               06350000
063600                                                                  06360000
063700***************************************************************   06370000
063800***  GET THE RURAL ADJUSTMENT                                     06380000
063900***************************************************************   06390000
064000                                                                  06400000
064100     PERFORM 2100-CHECK-RURAL-ADJ                                 06410000
064200        THRU 2100-EXIT.                                           06420000
064300                                                                  06430000
064400***************************************************************   06440000
064500***  GET THE EMERGENCY ADJUSTMENT                                 06450000
064600***************************************************************   06460000
064700                                                                  06470000
064800     IF P-NEW-TEMP-RELIEF-IND = 'Y'                               06480000
064900        MOVE 1.31 TO IPF-EMERG-ADJ                                06490000
065000                     DAY-VALUE2 (1)                               06500000
065100     ELSE                                                         06510000
065200        MOVE 1.19 TO IPF-EMERG-ADJ                                06520000
065300                     DAY-VALUE2 (1).                              06530000
065400                                                                  06540000
065500***  CHECK FOR FACILITY W/O FULL SERVICE FROM CLAIM               06550000
065600     IF BILL-SRC-OF-ADMISSION = 'D'                               06560000
065700        MOVE 1.19 TO IPF-EMERG-ADJ                                06570000
065800                     DAY-VALUE2 (1).                              06580000
065900                                                                  06590000
066000***************************************************************   06600000
066100***  GET THE ECT ADJUSTED PAYMENT                                 06610000
066200***************************************************************   06620000
066300                                                                  06630000
066400     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            06640000
066500             (((IPF-ECT-RATE-AMT * IPF-LABOR-SHARE) *             06650000
066600                    W-CBSA-WAGE-INDEX)                            06660000
066700                           +                                      06670000
066800              ((IPF-ECT-RATE-AMT * IPF-NLABOR-SHARE) *            06680000
066900                       IPF-COLA)).                                06690000
067000                                                                  06700000
067100     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            06710000
067200             IPF-ECT-PAYMENT * BILL-ECT-NO-OF-UNITS.              06720000
067300                                                                  06730000
067400 2000-EXIT.   EXIT.                                               06740000
067500                                                                  06750000
067600 2100-CHECK-RURAL-ADJ.                                            06760000
067700                                                                  06770000
067800     IF P-NEW-CBSA-GEO-RURAL-CHECK                                06780000
067900        MOVE 1.17 TO IPF-GEO-RURAL-ADJ                            06790000
068000        MOVE 1.17 TO WS-IPF-GEO-RURAL-ADJ                         06800000
068100     ELSE                                                         06810000
068200        MOVE 1.00 TO IPF-GEO-RURAL-ADJ                            06820000
068300        MOVE 1.00 TO WS-IPF-GEO-RURAL-ADJ.                        06830000
068400                                                                  06840000
068500 2100-EXIT.   EXIT.                                               06850000
068600                                                                  06860000
068700 2600-GET-DRG-FACTORS.                                            06870000
068800                                                                  06880000
068900     SET DRGSUB TO 1.                                             06890000
069000     SEARCH TB-DRG-DATA2 VARYING DRGSUB                           06900012
069100         AT END                                                   06910000
069200            MOVE '60' TO IPF-RTC                                  06920000
069300            GO TO 2600-EXIT                                       06930000
069400         WHEN TB-DRG-CODE (DRGSUB) = BILL-DRG                     06940000
069500            MOVE TB-DRG-FACTOR (DRGSUB, 1) TO IPF-DRG-FACTOR.     06950000
069600                                                                  06960000
069700 2600-EXIT.    EXIT.                                              06970000
069800                                                                  06980000
069900 2700-GET-FIRST-CODES.                                            06990000
070000                                                                  07000000
070100     SET FSTSUB TO 1.                                             07010000
070200     SEARCH TB-FST-DATA2 VARYING FSTSUB                           07020000
070300       AT END                                                     07030000
070400          MOVE 1.00 TO IPF-DRG-FACTOR                             07040000
070500          GO TO 2700-EXIT                                         07050000
070600       WHEN  TB-FST-CODE (FSTSUB) = BILL-OTHER-DIAG-DATA(2)       07060016
070700          MOVE TB-FST-FACTOR (FSTSUB, 1) TO IPF-DRG-FACTOR.       07070000
070800                                                                  07080000
070900 2700-EXIT.    EXIT.                                              07090000
071000                                                                  07100000
071100 3000-CALC-PAYMENT.                                               07110000
071200***************************************************************   07120000
071300***  CALCULATE THE WAGE ADJ RATES                                 07130000
071400***************************************************************   07140000
071500                                                                  07150000
071600     COMPUTE IPF-LABOR-BASE-AMT ROUNDED =                         07160000
071700                ((IPF-BUDGNUT-RATE-AMT * IPF-LABOR-SHARE) *       07170000
071800                     W-CBSA-WAGE-INDEX).                          07180000
071900                                                                  07190000
072000     COMPUTE IPF-NLABOR-BASE-AMT ROUNDED =                        07200000
072100                ((IPF-BUDGNUT-RATE-AMT * IPF-NLABOR-SHARE) *      07210000
072200                     IPF-COLA).                                   07220000
072300                                                                  07230000
072400     COMPUTE IPF-WAGE-ADJ-AMT ROUNDED =                           07240000
072500                (IPF-LABOR-BASE-AMT + IPF-NLABOR-BASE-AMT).       07250000
072600                                                                  07260000
072700***************************************************************   07270000
072800***  CALCULATE ADJUSTED PER DIEM AMOUNT W/O TEACH-ADJ             07280000
072900***************************************************************   07290000
073000                                                                  07300000
073100     COMPUTE WK-ADJ-PER-DIEM-STEP2 ROUNDED =                      07310000
073200          (IPF-COMORB-FACTOR *                                    07320000
073300           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         07330000
073400           WS-IPF-GEO-RURAL-ADJ)                                  07340000
073500                         *                                        07350000
073600                IPF-WAGE-ADJ-AMT.                                 07360000
073700                                                                  07370000
073800***************************************************************   07380000
073900***  CALCULATE THE DAY LOS FOR TOTAL PAYMENT W/O  TEACH-ADJ       07390000
074000***************************************************************   07400000
074100                                                                  07410000
074200     MOVE WK-ADJ-PER-DIEM-STEP2 TO IPF-ADJUSTED-PER-DIEM-AMT      07420000
074300                                   WK-PER-DIEM-AMT.               07430000
074400                                                                  07440000
074500     MOVE ZEROES TO DAYS-UPTO-21                                  07450000
074600                    DAYS-OVER-21                                  07460000
074700                    IPF-FED-PAYMENT.                              07470000
074800     MOVE 001    TO SUB                                           07480000
074900                    SUB2.                                         07490000
075000                                                                  07500000
075100     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       07510000
075200     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           07520000
075300                                                                  07530000
075400     IF WK-TOTAL-LOS > 21                                         07540000
075500        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                07550000
075600        MOVE 21 TO DAYS-UPTO-21                                   07560000
075700     ELSE                                                         07570000
075800        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        07580000
075900                                                                  07590000
076000     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            07600000
076100             SUB FROM SUB2 BY 1 UNTIL                             07610000
076200             SUB > DAYS-UPTO-21.                                  07620000
076300                                                                  07630000
076400     IF WK-TOTAL-LOS > 21                                         07640000
076500        IF BILL-LOS > 0                                           07650000
076600           IF DAYS-OVER-21 > BILL-LOS                             07660000
076700              MOVE BILL-LOS  TO DAYS-OVER-21                      07670000
076800           END-IF                                                 07680000
076900        END-IF                                                    07690000
077000        COMPUTE IPF-FED-PAYMENT ROUNDED =                         07700000
077100                IPF-FED-PAYMENT +                                 07710000
077200       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         07720000
077300                         DAY-VALUE2 (22)))                        07730000
077400     END-IF.                                                      07740000
077500                                                                  07750000
077600     MOVE IPF-FED-PAYMENT TO WK-FED-PORTION.                      07760000
077700                                                                  07770000
077800     MOVE ZEROES TO IPF-FED-PAYMENT.                              07780000
077900                                                                  07790000
078000***************************************************************   07800000
078100     IF IPF-TEACH-ADJ = 1.00                                      07810000
078200        MOVE ZEROES TO WK-ADJ-PER-DIEM-STEP1                      07820000
078300                       WK-TEACH-PORTION                           07830000
078400        GO TO 3000-BYPASS-TEACH.                                  07840000
078500                                                                  07850000
078600***************************************************************   07860000
078700***  CALCULATE ADJUSTED PER DIEM AMOUNT WITH TEACHING-ADJ         07870000
078800***************************************************************   07880000
078900                                                                  07890000
079000     COMPUTE WK-ADJ-PER-DIEM-STEP1 ROUNDED =                      07900000
079100          (IPF-COMORB-FACTOR *                                    07910000
079200           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         07920000
079300           IPF-TEACH-ADJ * WS-IPF-GEO-RURAL-ADJ)                  07930000
079400                         *                                        07940000
079500                IPF-WAGE-ADJ-AMT.                                 07950000
079600                                                                  07960000
079700***************************************************************   07970000
079800***  CALCULATE THE ADJUSTED PER DIEM AMOUNT                       07980000
079900***************************************************************   07990000
080000                                                                  08000000
080100     COMPUTE  WK-PER-DIEM-AMT ROUNDED =                           08010000
080200             WK-ADJ-PER-DIEM-STEP1 - WK-ADJ-PER-DIEM-STEP2.       08020000
080300                                                                  08030000
080400     MOVE WK-ADJ-PER-DIEM-STEP1 TO IPF-ADJUSTED-PER-DIEM-AMT.     08040000
080500                                                                  08050000
080600***************************************************************   08060000
080700***  CALCULATE THE DAY LOS FOR TEACH ONLY                         08070000
080800***************************************************************   08080000
080900                                                                  08090000
081000     MOVE ZEROES TO DAYS-UPTO-21                                  08100000
081100                    DAYS-OVER-21                                  08110000
081200                    IPF-FED-PAYMENT.                              08120000
081300                                                                  08130000
081400     MOVE 001    TO SUB                                           08140000
081500                    SUB2.                                         08150000
081600                                                                  08160000
081700     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       08170000
081800     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           08180000
081900                                                                  08190000
082000     IF WK-TOTAL-LOS > 21                                         08200000
082100        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                08210000
082200        MOVE 21 TO DAYS-UPTO-21                                   08220000
082300     ELSE                                                         08230000
082400        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        08240000
082500                                                                  08250000
082600     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            08260000
082700             SUB FROM SUB2 BY 1 UNTIL                             08270000
082800             SUB > DAYS-UPTO-21.                                  08280000
082900                                                                  08290000
083000     IF WK-TOTAL-LOS > 21                                         08300000
083100        IF BILL-LOS > 0                                           08310000
083200           IF DAYS-OVER-21 > BILL-LOS                             08320000
083300              MOVE BILL-LOS  TO DAYS-OVER-21                      08330000
083400           END-IF                                                 08340000
083500        END-IF                                                    08350000
083600        COMPUTE IPF-FED-PAYMENT ROUNDED =                         08360000
083700                IPF-FED-PAYMENT +                                 08370000
083800       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         08380000
083900                         DAY-VALUE2 (22)))                        08390000
084000     END-IF.                                                      08400000
084100                                                                  08410000
084200     MOVE IPF-FED-PAYMENT TO WK-TEACH-PORTION.                    08420000
084300                                                                  08430000
084400     MOVE ZEROES TO IPF-FED-PAYMENT.                              08440000
084500                                                                  08450000
084600***************************************************************   08460000
084700***  ADD FED AND TEACHING INPUT TO OULTLIER                       08470000
084800***************************************************************   08480000
084900 3000-BYPASS-TEACH.                                               08490000
085000                                                                  08500000
085100     COMPUTE IPF-FED-PAYMENT ROUNDED =                            08510000
085200                      WK-FED-PORTION + WK-TEACH-PORTION.          08520000
085300                                                                  08530000
085400***************************************************************   08540000
085500***  CHECK FOR OUTLIER TO BE APPLIED                              08550000
085600***************************************************************   08560000
085700                                                                  08570000
085800     IF ((BILL-PATIENT-STATUS = '30' AND                          08580000
085900          BILL-OUTL-OCCUR-IND  = 'Y')                             08590000
086000                     OR                                           08600000
086100         (BILL-PATIENT-STATUS NOT = '30'))                        08610000
086200          PERFORM 3050-GET-OUTLIER THRU 3050-EXIT.                08620000
086300                                                                  08630000
086400***************************************************************   08640000
086500***  RETURN 100% PPS AMOUNT  FOR STOP LOSS PROVISION              08650000
086600***  NOT BLENDED                                                  08660000
086700***************************************************************   08670000
086800                                                                  08680000
086900      COMPUTE IPF-100PCT-STOPLOS-AMT ROUNDED =                    08690000
087000              WK-FED-PORTION + IPF-OUTLIER-PAYMENT +              08700000
087100              IPF-ECT-PAYMENT + WK-TEACH-PORTION.                 08710000
087200                                                                  08720000
087300     COMPUTE IPF-FED-PAYMENT ROUNDED =                            08730000
087400                WK-FED-PORTION * 1.00                             08740000
087500     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            08750000
087600                IPF-ECT-PAYMENT * 1.00                            08760000
087700     COMPUTE IPF-TEACH-PAYMENT ROUNDED =                          08770000
087800                WK-TEACH-PORTION * 1.00                           08780000
087900     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        08790000
088000                IPF-OUTLIER-PAYMENT * 1.00                        08800000
088100     COMPUTE IPF-FAC-PAYMENT ROUNDED =                            08810017
088200                P-NEW-FAC-SPEC-RATE * .0.                         08820000
088300                                                                  08830000
088400     COMPUTE IPF-TOT-PAYMENT ROUNDED =                            08840000
088500             IPF-FED-PAYMENT + IPF-FAC-PAYMENT +                  08850000
088600             IPF-ECT-PAYMENT + IPF-TEACH-PAYMENT +                08860000
088700             IPF-OUTLIER-PAYMENT.                                 08870000
088800                                                                  08880000
088900     IF IPF-RTC = 00                                              08890000
089000        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      08900000
089100           MOVE 03 TO IPF-RTC.                                    08910000
089200     IF IPF-RTC = 02                                              08920000
089300        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      08930000
089400           MOVE 04 TO IPF-RTC.                                    08940000
089500                                                                  08950000
089600 3000-EXIT.   EXIT.                                               08960000
089700                                                                  08970000
089800************************************                              08980000
089900***  CALCULATE THE OUTLIER PAYMENT                                08990000
090000************************************                              09000000
090100 3050-GET-OUTLIER.                                                09010000
090200                                                                  09020000
090300************************************                              09030000
090400** CALCULATE THE ADJUSTED FIXED                                   09040000
090500**    DOLLAR LOSS THRESHOLD                                       09050000
090600************************************                              09060000
090700                                                                  09070000
090800     COMPUTE IPF-OUTL-LABOR-BASE-AMT ROUNDED =                    09080000
090900                ((IPF-OUTL-THRES-AMT * IPF-LABOR-SHARE) *         09090000
091000                     W-CBSA-WAGE-INDEX).                          09100000
091100                                                                  09110000
091200     COMPUTE IPF-OUTL-NLABOR-BASE-AMT ROUNDED =                   09120000
091300                ((IPF-OUTL-THRES-AMT * IPF-NLABOR-SHARE) *        09130000
091400                     IPF-COLA).                                   09140000
091500                                                                  09150000
091600     COMPUTE IPF-OUTL-THRES-ADJ-AMT ROUNDED =                     09160000
091700           ((IPF-OUTL-LABOR-BASE-AMT +                            09170000
091800             IPF-OUTL-NLABOR-BASE-AMT) *                          09180000
091900             WS-IPF-GEO-RURAL-ADJ *                               09190000
092000             IPF-TEACH-ADJ) +                                     09200000
092100             IPF-FED-PAYMENT +                                    09210000
092200             IPF-ECT-PAYMENT.                                     09220000
092300                                                                  09230000
092400**  NOTE> IPF-FED-PAYMENT CONTAINS NO ECT OR OUTL PAYMENT         09240000
092500**           AT THIS POINT IN THE PROGRAM LOGIC                   09250000
092600                                                                  09260000
092700************************************                              09270000
092800** CALCULATE ELIGIBLE OUTLIER COSTS                               09280000
092900************************************                              09290000
093000                                                                  09300000
093100     MOVE P-NEW-OPER-CSTCHG-RATIO TO IPF-CSTCHG-RATIO.            09310000
093200     COMPUTE IPF-OUTL-COST ROUNDED =                              09320000
093300             (BILL-CHARGES-CLAIMED * P-NEW-OPER-CSTCHG-RATIO).    09330000
093400                                                                  09340000
093500     MOVE '02' TO IPF-RTC.                                        09350000
093600                                                                  09360000
093700     IF IPF-OUTL-COST < IPF-OUTL-THRES-ADJ-AMT                    09370000
093800        MOVE '00' TO IPF-RTC                                      09380000
093900        MOVE ZEROES TO IPF-OUTLIER-PAYMENT                        09390000
094000        GO TO 3050-EXIT.                                          09400000
094100                                                                  09410000
094200     COMPUTE IPF-OUTL-ADJ-COST ROUNDED =                          09420000
094300             (IPF-OUTL-COST - IPF-OUTL-THRES-ADJ-AMT).            09430000
094400                                                                  09440000
094500     COMPUTE IPF-OUTL-PER-DIEM-AMT ROUNDED =                      09450000
094600            (IPF-OUTL-ADJ-COST / BILL-LOS).                       09460000
094700                                                                  09470000
094800     MOVE ZEROES TO DAYS-UPTO-9                                   09480000
094900                    DAYS-OVER-9.                                  09490000
095000                                                                  09500000
095100     IF BILL-LOS > 9                                              09510000
095200        COMPUTE DAYS-OVER-9 = (BILL-LOS - 9)                      09520000
095300        MOVE 9 TO DAYS-UPTO-9                                     09530000
095400     ELSE                                                         09540000
095500        MOVE BILL-LOS TO DAYS-UPTO-9.                             09550000
095600                                                                  09560000
095700     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        09570000
095800            (DAYS-UPTO-9 * (IPF-OUTL-PER-DIEM-AMT * .80)).        09580000
095900                                                                  09590000
096000     IF BILL-LOS > 9                                              09600000
096100        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     09610000
096200                IPF-OUTLIER-PAYMENT +                             09620000
096300       (DAYS-OVER-9 * (IPF-OUTL-PER-DIEM-AMT * .60)).             09630000
096400                                                                  09640000
096500     IF IPF-OUTLIER-PAYMENT = ZEROES                              09650000
096600        MOVE '00' TO IPF-RTC.                                     09660000
096700                                                                  09670000
096800 3050-EXIT.   EXIT.                                               09680000
096900                                                                  09690000
097000 3100-GET-EACH-DAY.                                               09700000
097100                                                                  09710000
097200     COMPUTE IPF-FED-PAYMENT ROUNDED =                            09720000
097300             IPF-FED-PAYMENT + (WK-PER-DIEM-AMT *                 09730000
097400                                  DAY-VALUE2 (SUB)).              09740000
097500                                                                  09750000
097600 3100-EXIT.   EXIT.                                               09760000
097700                                                                  09770000
097800 3300-GET-COMORBIDITY.                                            09780000
097900                                                                  09790000
098000     INITIALIZE SW-CATS.                                          09800000
098100     MOVE BILL-DIAG-PROC-DATA TO WK-COMORBIDITY-DATA.             09810000
098200     MOVE 01.0000 TO HOLDADJ.                                     09820000
098300                                                                  09830000
098400     PERFORM 4000-CAT-SEARCH THRU 4000-EXIT                       09840017
098500       VARYING X1 FROM 2 BY 1 UNTIL X1 > 25                       09850017
098600            OR SW-STOP-CATS = 'Y'.                                09860017
098601                                                                  09860108
098700                                                                  09870000
098800     MOVE HOLDADJ TO IPF-COMORB-FACTOR.                           09880000
098900                                                                  09890000
099000 3300-EXIT.   EXIT.                                               09900000
099100     EJECT                                                        09910000
099200******************************************************************09920000
099300* EACH CATEGORY CAN ONLY BE HIT ONCE FOR EACH BILL               *09930000
099400******************************************************************09940000
099500 4000-CAT-SEARCH.                                                 09950000
099600                                                                  09960000
099700     IF DDXX (X1) = SPACES                                        09970017
099800         MOVE 'Y'    TO SW-STOP-CATS                              09980017
099900         GO TO 4000-EXIT.                                         09990017
100000                                                                  10000000
100100     PERFORM 4010-CAT1-SEARCH        THRU 4010-EXIT.              10010000
100200     PERFORM 4020-CAT2-SEARCH        THRU 4020-EXIT.              10020000
100300     PERFORM 4030-CAT3-SEARCH        THRU 4030-EXIT.              10030000
100400     PERFORM 4040-CAT4-SEARCH        THRU 4040-EXIT.              10040000
100500     PERFORM 4050-CAT5-SEARCH        THRU 4050-EXIT.              10050000
100600     PERFORM 4060-CAT6-SEARCH        THRU 4060-EXIT.              10060000
100700     PERFORM 4070-CAT7-SEARCH        THRU 4070-EXIT.              10070000
100800     PERFORM 4080-CAT8-SEARCH        THRU 4080-EXIT.              10080000
100900     PERFORM 4090-CAT9-SEARCH        THRU 4090-EXIT.              10090000
101000     PERFORM 4100-CAT10-SEARCH       THRU 4100-EXIT.              10100000
101100     PERFORM 4110-CAT11-SEARCH       THRU 4110-EXIT.              10110000
101200     PERFORM 4120-CAT12-SEARCH       THRU 4120-EXIT.              10120000
101300     PERFORM 4130-CAT13-SEARCH       THRU 4130-EXIT.              10130000
101400     PERFORM 4140-CAT14-SEARCH       THRU 4140-EXIT.              10140000
101500     PERFORM 4150-CAT15-SEARCH       THRU 4150-EXIT.              10150000
101600     PERFORM 4160-CAT16-SEARCH       THRU 4160-EXIT.              10160000
101700     PERFORM 4170-CAT17-SEARCH       THRU 4170-EXIT.              10170000
101800                                                                  10180000
101900 4000-EXIT.                                                       10190000
102000     EXIT.                                                        10200000
102100     EJECT                                                        10210000
102200***************************************************************   10220000
102300* DEVELOPMENTAL DISABILITIES                                  *   10230000
102400***************************************************************   10240000
102500 4010-CAT1-SEARCH.                                                10250000
102600                                                                  10260000
102700     IF SW-CAT1 = 'Y'                                             10270000
102800        GO TO 4010-EXIT.                                          10280000
102900                                                                  10290000
103000     SEARCH ALL CAT1-DATA                                         10300000
103100        AT END                                                    10310000
103200          GO TO 4010-EXIT                                         10320000
103300        WHEN                                                      10330000
103400          CAT1-CODE (IX-CAT1) = DDXX (X1)                         10340000
103500          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.04                10350000
103600          MOVE 'Y' TO SW-CAT1.                                    10360000
103700                                                                  10370000
103800 4010-EXIT.                                                       10380000
103900     EXIT.                                                        10390000
104000     EJECT                                                        10400000
104100***************************************************************   10410000
104200* COAGULATION FACTOR DEFICITS                                 *   10420000
104300***************************************************************   10430000
104400 4020-CAT2-SEARCH.                                                10440000
104500                                                                  10450000
104600     IF SW-CAT2 = 'Y'                                             10460000
104700        GO TO 4020-EXIT.                                          10470000
104800                                                                  10480000
104900     SEARCH ALL CAT2-DATA                                         10490000
105000        AT END                                                    10500000
105100          GO TO 4020-EXIT                                         10510000
105200        WHEN                                                      10520000
105300          CAT2-CODE (IX-CAT2) = DDXX (X1)                         10530000
105400          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                10540000
105500          MOVE 'Y' TO SW-CAT2.                                    10550000
105600                                                                  10560000
105700 4020-EXIT.                                                       10570000
105800     EXIT.                                                        10580000
105900     EJECT                                                        10590000
106000***************************************************************   10600000
106100* TRACHEOSTOMY                                                *   10610000
106200***************************************************************   10620000
106300 4030-CAT3-SEARCH.                                                10630000
106400                                                                  10640000
106500     IF SW-CAT3 = 'Y'                                             10650000
106600        GO TO 4030-EXIT.                                          10660000
106700                                                                  10670000
106800     SEARCH ALL CAT3-DATA                                         10680000
106900        AT END                                                    10690000
107000          GO TO 4030-EXIT                                         10700000
107100        WHEN                                                      10710000
107200          CAT3-CODE (IX-CAT3) = DDXX (X1)                         10720000
107300          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.06                10730000
107400          MOVE 'Y' TO SW-CAT3.                                    10740000
107500                                                                  10750000
107600 4030-EXIT.                                                       10760000
107700     EXIT.                                                        10770000
107800     EJECT                                                        10780000
107900***************************************************************   10790000
108000* RENAL FAILURE, ACUTE                                        *   10800000
108100***************************************************************   10810000
108200 4040-CAT4-SEARCH.                                                10820000
108300                                                                  10830000
108400     IF SW-CAT4 = 'Y'                                             10840000
108500        GO TO 4040-EXIT.                                          10850000
108600                                                                  10860000
108700     SEARCH ALL CAT4-DATA                                         10870000
108800        AT END                                                    10880000
108900          GO TO 4040-EXIT                                         10890000
109000        WHEN                                                      10900000
109100          CAT4-CODE (IX-CAT4) = DDXX (X1)                         10910000
109200          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                10920000
109300          MOVE 'Y' TO SW-CAT4.                                    10930000
109400                                                                  10940000
109500 4040-EXIT.                                                       10950000
109600     EXIT.                                                        10960000
109700     EJECT                                                        10970000
109800***************************************************************   10980000
109900* RENAL FAILURE, CHRONIC                                      *   10990001
110000***************************************************************   11000000
110100 4050-CAT5-SEARCH.                                                11010000
110200                                                                  11020000
110300     IF SW-CAT5 = 'Y'                                             11030000
110400        GO TO 4050-EXIT.                                          11040000
110500                                                                  11050000
110600     SEARCH ALL CAT5-DATA                                         11060000
110700        AT END                                                    11070000
110800          GO TO 4050-EXIT                                         11080000
110900        WHEN                                                      11090000
111000          CAT5-CODE (IX-CAT5) = DDXX (X1)                         11100000
111100          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                11110000
111200          MOVE 'Y' TO SW-CAT5.                                    11120000
111300                                                                  11130000
111400 4050-EXIT.                                                       11140000
111500     EXIT.                                                        11150000
111600     EJECT                                                        11160000
111700***************************************************************   11170000
111800* ONCOLOGY TREATMENT - DIAGNOSIS CODES                        *   11180000
111900***************************************************************   11190000
112000 4060-CAT6-SEARCH.                                                11200000
112100                                                                  11210000
112200     IF SW-CAT6 = 'Y'                                             11220000
112300        GO TO 4060-EXIT.                                          11230000
112400                                                                  11240000
112500     SEARCH ALL CAT6-DATA                                         11250000
112600        AT END                                                    11260000
112700          GO TO 4060-EXIT                                         11270000
112800        WHEN                                                      11280000
112900          CAT6-CODE (IX-CAT6) = DDXX (X1)                         11290000
113000          MOVE SPACE TO SW-CAT6P                                  11300000
113100          PERFORM 4065-CAT6P-SEARCH THRU 4065-EXIT                11310000
113200                  VARYING X2 FROM 1 BY 1 UNTIL X2 > 25            11320000
113300                  OR SW-CAT6P = 'Y'.                              11330000
113400                                                                  11340000
113500 4060-EXIT.                                                       11350000
113600     EXIT.                                                        11360000
113700     EJECT                                                        11370000
113800***************************************************************   11380000
113900* ONCOLOGY TREATMENT - PROCEDURE CODES                        *   11390000
114000***************************************************************   11400000
114100 4065-CAT6P-SEARCH.                                               11410000
114200                                                                  11420000
114300     SEARCH ALL CAT6P-DATA                                        11430000
114400        AT END                                                    11440000
114500          GO TO 4065-EXIT                                         11450000
114600        WHEN                                                      11460000
114700          CAT6P-CODE (IX-CAT6P) = SRGX (X2)                       11470000
114800          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                11480000
114900          MOVE 'Y' TO SW-CAT6                                     11490000
115000          MOVE 'Y' TO SW-CAT6P.                                   11500000
115100                                                                  11510000
115200 4065-EXIT.                                                       11520000
115300     EXIT.                                                        11530000
115400     EJECT                                                        11540000
115500***************************************************************   11550000
115600* UNCONTROLLED DIABETES-MELLITUS W OR WO COMPLICATIONS        *   11560000
115700***************************************************************   11570000
115800 4070-CAT7-SEARCH.                                                11580000
115900                                                                  11590000
116000     IF SW-CAT7 = 'Y'                                             11600000
116100        GO TO 4070-EXIT.                                          11610000
116200                                                                  11620000
116300     SEARCH ALL CAT7-DATA                                         11630000
116400        AT END                                                    11640000
116500          GO TO 4070-EXIT                                         11650000
116600        WHEN                                                      11660000
116700          CAT7-CODE (IX-CAT7) = DDXX (X1)                         11670000
116800          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.05                11680000
116900          MOVE 'Y' TO SW-CAT7.                                    11690000
117000                                                                  11700000
117100 4070-EXIT.                                                       11710000
117200     EXIT.                                                        11720000
117300     EJECT                                                        11730000
117400***************************************************************   11740000
117500* SEVERE PROTEIN CALORTIE MALNUTRITION                        *   11750000
117600***************************************************************   11760000
117700 4080-CAT8-SEARCH.                                                11770000
117800                                                                  11780000
117900     IF SW-CAT8 = 'Y'                                             11790000
118000        GO TO 4080-EXIT.                                          11800000
118100                                                                  11810000
118200     SEARCH ALL CAT8-DATA                                         11820000
118300        AT END                                                    11830000
118400          GO TO 4080-EXIT                                         11840000
118500        WHEN                                                      11850000
118600          CAT8-CODE (IX-CAT8) = DDXX (X1)                         11860000
118700          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                11870000
118800          MOVE 'Y' TO SW-CAT8.                                    11880000
118900                                                                  11890000
119000 4080-EXIT.                                                       11900000
119100     EXIT.                                                        11910000
119200     EJECT                                                        11920000
119300***************************************************************   11930000
119400* EATING AND CONDUCT DISORDERS                                *   11940000
119500***************************************************************   11950000
119600 4090-CAT9-SEARCH.                                                11960000
119700                                                                  11970000
119800     IF SW-CAT9 = 'Y'                                             11980000
119900        GO TO 4090-EXIT.                                          11990000
120000                                                                  12000000
120100     SEARCH ALL CAT9-DATA                                         12010000
120200        AT END                                                    12020000
120300          GO TO 4090-EXIT                                         12030000
120400        WHEN                                                      12040000
120500          CAT9-CODE (IX-CAT9) = DDXX (X1)                         12050000
120600          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                12060000
120700          MOVE 'Y' TO SW-CAT9.                                    12070000
120800                                                                  12080000
120900 4090-EXIT.                                                       12090000
121000     EXIT.                                                        12100000
121100     EJECT                                                        12110000
121200***************************************************************   12120000
121300* INFECTIOUS DISEASE                                          *   12130000
121400***************************************************************   12140000
121500 4100-CAT10-SEARCH.                                               12150000
121600                                                                  12160000
121700     IF SW-CAT10 = 'Y'                                            12170000
121800        GO TO 4100-EXIT.                                          12180000
121900                                                                  12190000
122000     SEARCH ALL CAT10-DATA                                        12200000
122100        AT END                                                    12210000
122200          GO TO 4100-EXIT                                         12220000
122300        WHEN                                                      12230000
122400          CAT10-CODE (IX-CAT10) = DDXX (X1)                       12240000
122500          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                12250000
122600          MOVE 'Y' TO SW-CAT10.                                   12260000
122700                                                                  12270000
122800 4100-EXIT.                                                       12280000
122900     EXIT.                                                        12290000
123000     EJECT                                                        12300000
123100***************************************************************   12310000
123200* DRUG AND/OR ALCOHOL INDUCED MENTAL DISORDERS                *   12320000
123300***************************************************************   12330000
123400 4110-CAT11-SEARCH.                                               12340000
123500                                                                  12350000
123600     IF SW-CAT11 = 'Y'                                            12360000
123700        GO TO 4110-EXIT.                                          12370000
123800                                                                  12380000
123900     SEARCH ALL CAT11-DATA                                        12390000
124000        AT END                                                    12400000
124100          GO TO 4110-EXIT                                         12410000
124200        WHEN                                                      12420000
124300          CAT11-CODE (IX-CAT11) = DDXX (X1)                       12430000
124400          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.03                12440000
124500          MOVE 'Y' TO SW-CAT11.                                   12450000
124600                                                                  12460000
124700 4110-EXIT.                                                       12470000
124800     EXIT.                                                        12480000
124900     EJECT                                                        12490000
125000***************************************************************   12500000
125100* CARDIAC CONDITIONS                                          *   12510000
125200***************************************************************   12520000
125300 4120-CAT12-SEARCH.                                               12530000
125400                                                                  12540000
125500     IF SW-CAT12 = 'Y'                                            12550000
125600        GO TO 4120-EXIT.                                          12560000
125700                                                                  12570000
125800     SEARCH ALL CAT12-DATA                                        12580000
125900        AT END                                                    12590000
126000          GO TO 4120-EXIT                                         12600000
126100        WHEN                                                      12610000
126200          CAT12-CODE (IX-CAT12) = DDXX (X1)                       12620000
126300          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                12630000
126400          MOVE 'Y' TO SW-CAT12.                                   12640000
126500                                                                  12650000
126600 4120-EXIT.                                                       12660000
126700     EXIT.                                                        12670000
126800     EJECT                                                        12680000
126900***************************************************************   12690000
127000* GANGRENE                                                    *   12700000
127100***************************************************************   12710000
127200 4130-CAT13-SEARCH.                                               12720000
127300                                                                  12730000
127400     IF SW-CAT13 = 'Y'                                            12740000
127500        GO TO 4130-EXIT.                                          12750000
127600                                                                  12760000
127700     SEARCH ALL CAT13-DATA                                        12770000
127800        AT END                                                    12780000
127900          GO TO 4130-EXIT                                         12790000
128000        WHEN                                                      12800000
128100          CAT13-CODE (IX-CAT13) = DDXX (X1)                       12810000
128200          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.10                12820000
128300          MOVE 'Y' TO SW-CAT13.                                   12830000
128400                                                                  12840000
128500 4130-EXIT.                                                       12850000
128600     EXIT.                                                        12860000
128700     EJECT                                                        12870000
128800***************************************************************   12880000
128900* CHRONIC OBSTRUCTIVE PULMONARY DISEASE                       *   12890001
129000***************************************************************   12900000
129100 4140-CAT14-SEARCH.                                               12910000
129200                                                                  12920000
129300     IF SW-CAT14 = 'Y'                                            12930000
129400        GO TO 4140-EXIT.                                          12940000
129500                                                                  12950000
129600*-------------------------------------------------------------*   12960000
129700* FOR COVID-19, VALID ONLY ON OR AFTER 20200401               *   12970000
129800     IF DDXX (X1) = 'U071'                                        12980000
129900        IF BILL-DISCHARGE-DATE < 20200401                         12990000
130000         GO TO 4140-EXIT.                                         13000000
130100*-------------------------------------------------------------*   13010000
130200                                                                  13020000
130300     SEARCH ALL CAT14-DATA                                        13030000
130400        AT END                                                    13040000
130500          GO TO 4140-EXIT                                         13050000
130600        WHEN                                                      13060000
130700          CAT14-CODE (IX-CAT14) = DDXX (X1)                       13070000
130800          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                13080000
130900          MOVE 'Y' TO SW-CAT14.                                   13090000
131000                                                                  13100000
131100 4140-EXIT.                                                       13110000
131200     EXIT.                                                        13120000
131300     EJECT                                                        13130000
131400***************************************************************   13140000
131500* ARTIFICIAL OPENINGS - DIGESTIVE AND URINARY                 *   13150000
131600***************************************************************   13160000
131700 4150-CAT15-SEARCH.                                               13170000
131800                                                                  13180000
131900     IF SW-CAT15 = 'Y'                                            13190000
132000        GO TO 4150-EXIT.                                          13200000
132100                                                                  13210000
132200     SEARCH ALL CAT15-DATA                                        13220000
132300        AT END                                                    13230000
132400          GO TO 4150-EXIT                                         13240000
132500        WHEN                                                      13250000
132600          CAT15-CODE (IX-CAT15) = DDXX (X1)                       13260000
132700          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.08                13270000
132800          MOVE 'Y' TO SW-CAT15.                                   13280000
132900                                                                  13290000
133000 4150-EXIT.                                                       13300000
133100     EXIT.                                                        13310000
133200     EJECT                                                        13320000
133300***************************************************************   13330000
133400* SEVERE MUSCLOSKELETAL AND CONNECTIVE TISSUE                 *   13340000
133500***************************************************************   13350000
133600 4160-CAT16-SEARCH.                                               13360000
133700                                                                  13370000
133800     IF SW-CAT16 = 'Y'                                            13380000
133900        GO TO 4160-EXIT.                                          13390000
134000                                                                  13400000
134100     SEARCH ALL CAT16-DATA                                        13410000
134200        AT END                                                    13420000
134300          GO TO 4160-EXIT                                         13430000
134400        WHEN                                                      13440000
134500          CAT16-CODE (IX-CAT16) = DDXX (X1)                       13450000
134600          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.09                13460000
134700          MOVE 'Y' TO SW-CAT16.                                   13470000
134800                                                                  13480000
134900 4160-EXIT.                                                       13490000
135000     EXIT.                                                        13500000
135100     EJECT                                                        13510000
135200***************************************************************   13520000
135300* POISONING                                                   *   13530000
135400***************************************************************   13540000
135500 4170-CAT17-SEARCH.                                               13550000
135600                                                                  13560000
135700     IF SW-CAT17 = 'Y'                                            13570000
135800        GO TO 4170-EXIT.                                          13580000
135900                                                                  13590000
136000     SEARCH ALL CAT17-DATA                                        13600000
136100        AT END                                                    13610000
136200          GO TO 4170-EXIT                                         13620000
136300        WHEN                                                      13630000
136400          CAT17-CODE (IX-CAT17) = DDXX (X1)                       13640000
136500          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                13650000
136600          MOVE 'Y' TO SW-CAT17.                                   13660000
136700                                                                  13670000
136800 4170-EXIT.                                                       13680000
136900     EXIT.                                                        13690000
137000                                                                  13700000
137100***************************************************************   13710000
137200******       L A S T   S O U R C E   S T A T E M E N T    *****   13720000
137300***************************************************************   13730000
