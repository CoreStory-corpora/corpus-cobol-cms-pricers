000010 IDENTIFICATION DIVISION.                                         00001000
000020 PROGRAM-ID.    IPCAL191.                                         00002000
000030*AUTHOR.        CMS.                                              00003000
000040*REMARKS.       CMS.                                              00004000
000050******************************************************************00005000
000060*  FIRST IPF STARTED 01/01/2005                                  *00006000
000070*  NEW IPF YEAR WILL START OCT 1ST                               *00007000
000080******************************************************************00008000
000090*  CHANGES IN THIS PROGRAM EFFECTIVE 10/01/2019 ARE:             *00009000
000100*  -- REMOVED INVALID DRG LIST CAUSING RC = 54                   *00010000
000200*                                                                *00020000
000300******************************************************************00030000
000400 DATE-COMPILED.                                                   00040000
000500 ENVIRONMENT DIVISION.                                            00050000
000600 CONFIGURATION SECTION.                                           00060000
000700 SOURCE-COMPUTER.            IBM-370.                             00070000
000800 OBJECT-COMPUTER.            IBM-370.                             00080000
000900 INPUT-OUTPUT  SECTION.                                           00090000
001000 FILE-CONTROL.                                                    00100000
001100     EJECT                                                        00110000
001200 DATA DIVISION.                                                   00120000
001300 FILE SECTION.                                                    00130000
001400                                                                  00140000
001500 WORKING-STORAGE SECTION.                                         00150000
001600 01  W-STORAGE-REF                  PIC X(46)  VALUE              00160000
001700     'IPCAL191      - W O R K I N G   S T O R A G E'.             00170000
001800 01  CAL-VERSION             PIC X(05)  VALUE 'C19.1'.            00180000
001900 01  WS-IPF-GEO-RURAL-ADJ    PIC 9(01)V9(03).                     00190000
002000 01  SUB                     PIC 999   VALUE 0.                   00200000
002100 01  SUB2                    PIC 999   VALUE 0.                   00210000
002200 01  DAYS-UPTO-21            PIC 9(05) VALUE 0.                   00220000
002300 01  DAYS-OVER-21            PIC 9(05) VALUE 0.                   00230000
002400 01  DAYS-UPTO-9             PIC 9(05) VALUE 0.                   00240000
002500 01  DAYS-OVER-9             PIC 9(05) VALUE 0.                   00250000
002600 01  X1                      PIC 9(05)  COMP SYNC VALUE 0.        00260000
002700 01  X2                      PIC 9(05)  COMP SYNC VALUE 0.        00270000
002800 01  HOLDADJ                 PIC 9(02)V9(4)  COMP SYNC VALUE 0.   00280000
002900 01  WK-FED-PORTION          PIC 9(07)V9(2)  VALUE 0.             00290000
003000 01  WK-TEACH-PORTION        PIC 9(07)V9(2)  VALUE 0.             00300000
003100 01  WK-PER-DIEM-AMT         PIC 9(07)V9(2)  VALUE 0.             00310000
003200 01  WK-ADJ-PER-DIEM-STEP1   PIC 9(07)V9(2)  VALUE 0.             00320000
003300 01  WK-ADJ-PER-DIEM-STEP2   PIC 9(07)V9(2)  VALUE 0.             00330000
003400 01  WK-TOTAL-LOS            PIC 9(03) VALUE 0.                   00340000
003500 01  SW-CATS.                                                     00350000
003600     05 SW-STOP-CATS         PIC X     VALUE SPACE.               00360000
003700     05 SW-CAT1              PIC X     VALUE SPACE.               00370000
003800     05 SW-CAT2              PIC X     VALUE SPACE.               00380000
003900     05 SW-CAT3              PIC X     VALUE SPACE.               00390000
004000     05 SW-CAT4              PIC X     VALUE SPACE.               00400000
004100     05 SW-CAT5              PIC X     VALUE SPACE.               00410000
004200     05 SW-CAT6              PIC X     VALUE SPACE.               00420000
004300     05 SW-CAT6P             PIC X     VALUE SPACE.               00430000
004400     05 SW-CAT7              PIC X     VALUE SPACE.               00440000
004500     05 SW-CAT8              PIC X     VALUE SPACE.               00450000
004600     05 SW-CAT9              PIC X     VALUE SPACE.               00460000
004700     05 SW-CAT10             PIC X     VALUE SPACE.               00470000
004800     05 SW-CAT11             PIC X     VALUE SPACE.               00480000
004900     05 SW-CAT12             PIC X     VALUE SPACE.               00490000
005000     05 SW-CAT13             PIC X     VALUE SPACE.               00500000
005100     05 SW-CAT14             PIC X     VALUE SPACE.               00510000
005200     05 SW-CAT15             PIC X     VALUE SPACE.               00520000
005300     05 SW-CAT16             PIC X     VALUE SPACE.               00530000
005400     05 SW-CAT17             PIC X     VALUE SPACE.               00540000
005500                                                                  00550000
005600     EJECT                                                        00560000
005700***************************************************************   00570000
005800*    COMORBIDITY TABLES                                       *   00580000
005900***************************************************************   00590000
006000     COPY COMORB19.                                               00600000
006100     EJECT                                                        00610000
006200******************************************************************00620000
006300***    INREC IS A SKEL OF FILE TO BE USED   FOR TESTING ONLY      00630000
006400*          OR IT IS THE CODE PASSED FROM PRICER                   00640000
006500***************************************************************   00650000
006600                                                                  00660000
006700 01  WK-COMORBIDITY-DATA.                                         00670000
006800     05  DDX.                                                     00680000
006900         10  DDXX         OCCURS 25 TIMES.                        00690000
007000             20 WK-DDXX1     PIC X.                               00700000
007100             20 WK-DDXX2     PIC X.                               00710000
007200             20 WK-DDXX3     PIC X.                               00720000
007300             20 WK-DDXX4     PIC X.                               00730000
007400             20 WK-DDXX5     PIC X.                               00740000
007500             20 WK-DDXX6     PIC X.                               00750000
007600             20 WK-DDXX7     PIC X.                               00760000
007700     05  SRG.                                                     00770000
007800         10  SRGX         PIC X(07)  OCCURS 25 TIMES.             00780000
007900                                                                  00790000
008000*01  OUT-DDXX-ZERO.                                               00800000
008100*    05  OUT-Z-DDXX1          PIC X.                              00810000
008200*    05  OUT-Z-DDXX2          PIC X.                              00820000
008300*    05  OUT-Z-DDXX3          PIC X.                              00830000
008400*    05  OUT-Z-DDXX4          PIC X.                              00840000
008500*    05  OUT-Z-DDXX5          PIC X.                              00850000
008600*    05  OUT-Z-DDXX6          PIC X.                              00860000
008700*    05  OUT-Z-DDXX7          PIC X.                              00870000
008800                                                                  00880000
008900***************************************************************   00890000
009000* NO DRG TABLE CHANGES FOR V190                               *   00900000
009100***************************************************************   00910000
009200 01  DRG-FACTOR-TABLE.                                            00920000
009300     02  TB-DRG-DATA.                                             00930000
009400         10  FILLER      PIC X(07) VALUE '056 105'.               00940000
009500         10  FILLER      PIC X(07) VALUE '057 105'.               00950000
009600         10  FILLER      PIC X(07) VALUE '080 107'.               00960000
009700         10  FILLER      PIC X(07) VALUE '081 107'.               00970000
009800         10  FILLER      PIC X(07) VALUE '876 122'.               00980000
009900         10  FILLER      PIC X(07) VALUE '880 105'.               00990000
010000         10  FILLER      PIC X(07) VALUE '881 099'.               01000000
010100         10  FILLER      PIC X(07) VALUE '882 102'.               01010000
010200         10  FILLER      PIC X(07) VALUE '883 102'.               01020000
010300         10  FILLER      PIC X(07) VALUE '884 103'.               01030000
010400         10  FILLER      PIC X(07) VALUE '885 100'.               01040000
010500         10  FILLER      PIC X(07) VALUE '886 099'.               01050000
010600         10  FILLER      PIC X(07) VALUE '887 092'.               01060000
010700         10  FILLER      PIC X(07) VALUE '894 097'.               01070000
010800         10  FILLER      PIC X(07) VALUE '895 102'.               01080000
010900         10  FILLER      PIC X(07) VALUE '896 088'.               01090000
011000         10  FILLER      PIC X(07) VALUE '897 088'.               01100000
011100     02  TB-DRG-DATA2 REDEFINES TB-DRG-DATA OCCURS 17             01110000
011200             ASCENDING KEY IS TB-DRG-CODE                         01120000
011300             INDEXED BY DRGSUB.                                   01130000
011400          05  TB-DRG-CODE           PIC XXX.                      01140000
011500          05  TB-DRG-ADJUSTMENTS  OCCURS 1.                       01150000
011600              10  FILLER            PIC X.                        01160000
011700              10  TB-DRG-FACTOR     PIC 9V99.                     01170000
011800                                                                  01180000
011900***************************************************************   01190000
012000* CHANGED VALUE FOR F068 FROM 105 TO 103                      *   01200000
012100***************************************************************   01210000
012200 01  CODE-FIRST-TABLE.                                            01220000
012300     02  TB-FST-DATA.                                             01230000
012400         10  FILLER      PIC X(11) VALUE 'F0150   103'.           01240000
012500         10  FILLER      PIC X(11) VALUE 'F0151   103'.           01250000
012600         10  FILLER      PIC X(11) VALUE 'F0280   103'.           01260000
012700         10  FILLER      PIC X(11) VALUE 'F0281   103'.           01270000
012800         10  FILLER      PIC X(11) VALUE 'F04     103'.           01280000
012900         10  FILLER      PIC X(11) VALUE 'F05     105'.           01290000
013000         10  FILLER      PIC X(11) VALUE 'F060    103'.           01300000
013100         10  FILLER      PIC X(11) VALUE 'F061    103'.           01310000
013200         10  FILLER      PIC X(11) VALUE 'F062    103'.           01320000
013300         10  FILLER      PIC X(11) VALUE 'F0630   103'.           01330000
013400         10  FILLER      PIC X(11) VALUE 'F0631   103'.           01340000
013500         10  FILLER      PIC X(11) VALUE 'F0632   103'.           01350000
013600         10  FILLER      PIC X(11) VALUE 'F0633   103'.           01360000
013700         10  FILLER      PIC X(11) VALUE 'F0634   103'.           01370000
013800         10  FILLER      PIC X(11) VALUE 'F064    103'.           01380000
013900         10  FILLER      PIC X(11) VALUE 'F068    103'.           01390000
014000         10  FILLER      PIC X(11) VALUE 'F4542   102'.           01400000
014100     02  TB-FST-DATA2 REDEFINES TB-FST-DATA OCCURS 17             01410000
014200             ASCENDING KEY IS TB-FST-CODE                         01420000
014300             INDEXED BY FSTSUB.                                   01430000
014400          05  TB-FST-CODE           PIC X(07).                    01440000
014500          05  TB-FST-ADJUSTMENTS  OCCURS 1.                       01450000
014600              10  FILLER            PIC X.                        01460000
014700              10  TB-FST-FACTOR     PIC 9V99.                     01470000
014800                                                                  01480000
014900***************************************************************   01490000
015000 01  DAY-ADJUSTMENTS.                                             01500000
015100     02  DAY-VALUES.                                              01510000
015200         10  DAY1        PIC XXX  VALUE '000'.                    01520000
015300         10  DAY2        PIC XXX  VALUE '112'.                    01530000
015400         10  DAY3        PIC XXX  VALUE '108'.                    01540000
015500         10  DAY4        PIC XXX  VALUE '105'.                    01550000
015600         10  DAY5        PIC XXX  VALUE '104'.                    01560000
015700         10  DAY6        PIC XXX  VALUE '102'.                    01570000
015800         10  DAY7        PIC XXX  VALUE '101'.                    01580000
015900         10  DAY8        PIC XXX  VALUE '101'.                    01590000
016000         10  DAY9        PIC XXX  VALUE '100'.                    01600000
016100         10  DAY10       PIC XXX  VALUE '100'.                    01610000
016200         10  DAY11       PIC XXX  VALUE '099'.                    01620000
016300         10  DAY12       PIC XXX  VALUE '099'.                    01630000
016400         10  DAY13       PIC XXX  VALUE '099'.                    01640000
016500         10  DAY14       PIC XXX  VALUE '099'.                    01650000
016600         10  DAY15       PIC XXX  VALUE '098'.                    01660000
016700         10  DAY16       PIC XXX  VALUE '097'.                    01670000
016800         10  DAY17       PIC XXX  VALUE '097'.                    01680000
016900         10  DAY18       PIC XXX  VALUE '096'.                    01690000
017000         10  DAY19       PIC XXX  VALUE '095'.                    01700000
017100         10  DAY20       PIC XXX  VALUE '095'.                    01710000
017200         10  DAY21       PIC XXX  VALUE '095'.                    01720000
017300         10  DAY21-OVER  PIC XXX  VALUE '092'.                    01730000
017400     02  DAY-VALUES2 REDEFINES DAY-VALUES OCCURS 22.              01740000
017500         10 DAY-VALUE2   PIC 9V99.                                01750000
017600     EJECT                                                        01760000
017700 LINKAGE SECTION.                                                 01770000
017800                                                                  01780000
017900***************************************************************   01790000
018000*    THIS DATA IS CALCULATED BY THIS PPCAL  SUBROUTINE        *   01800000
018100*    AND PASSED BACK TO THE CALLING PROGRAM                   *   01810000
018200*            RETURN CODE VALUES (IPF-RTC)                     *   01820000
018300*                                                             *   01830000
018400*            IPF-RTC 00-49 = HOW THE BILL WAS PAID            *   01840000
018500*                                                             *   01850000
018600*              00 = PAID NORMAL IPF PAYMENT                   *   01860000
018700*              02 = PAID AS A COST-OUTLIER                    *   01870000
018800*              03 = PRIOR DAYS BILL - VARIABLE PER DIEM       *   01880000
018900*              04 = COMBO OF '02' AND '03'                    *   01890000
019000*              60 = DRG NOT FOUND, CODES FIRST TABLE LOOK UP  *   01900000
019100*                                                             *   01910000
019200*                                                             *   01920000
019300*            IPF-RTC 50-99 = WHY THE BILL WAS NOT PAID        *   01930000
019400*              51 = NO PROVIDER SPECIFIC INFO FOUND           *   01940000
019500*              52 = INVALID CBSA# IN PROVIDER FILE            *   01950000
019600*                   OR INVALID WAGE INDEX                     *   01960000
019700*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *   01970000
019800*              54 = BILL-DRG INVALID                              01980000
019900*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *   01990000
020000*                                      OR                     *   02000000
020100*                   DISCHARGE DATE < CBSA EFF START DATE      *   02010000
020200*                                      OR                     *   02020000
020300*                   DISCHARGE DATE > 20060630 START CBSA AND  *   02030000
020400*                 SELECTED PROV EFF DATE < 20060701 START CBSA*   02040000
020500*                   FOR PPS                                   *   02050000
020600*              56 = INVALID LENGTH OF STAY                    *   02060000
020700*              57 = INVALID AGE                               *   02070000
020800*              58 = INVALID PPS FED BLEND INDICATOR           *   02080000
020900*              98 = CANNOT PROCESS BILL OUTSIDE THIS VERSION  *   02090000
021000***************************************************************   02100000
021100*******************************************************           02110000
021200*    PASSED FROM IPDRV                                *           02120000
021300*******************************************************           02130000
021400 01  BILL-INPUT-DATA.                                             02140000
021500     05  BILL-IN-DATA.                                            02150000
021600         10  BILL-NPI-NUMBER.                                     02160000
021700             15  BILL-NPI            PIC X(08).                   02170000
021800             15  BILL-NPI-FILLER     PIC X(02).                   02180000
021900         10  BILL-PROVIDER-NO        PIC X(06).                   02190000
022000         10  BILL-HIC-NO             PIC X(12).                   02200000
022100         10  BILL-DISCHARGE-DATE.                                 02210000
022200             15  BILL-D-CC           PIC 9(02).                   02220000
022300             15  BILL-D-YY           PIC 9(02).                   02230000
022400             15  BILL-D-MM           PIC 9(02).                   02240000
022500             15  BILL-D-DD           PIC 9(02).                   02250000
022600         10  BILL-PATIENT-STATUS     PIC X(02).                   02260000
022700         10  BILL-AGE                PIC 9(03).                   02270000
022800         10  BILL-DRG                PIC 9(03).                   02280000
022900         10  BILL-LOS                PIC 9(05).                   02290000
023000         10  BILL-OUTL-OCCUR-IND     PIC X(01).                   02300000
023100         10  BILL-SRC-OF-ADMISSION   PIC X(01).                   02310000
023200         10  BILL-ECT-NO-OF-UNITS    PIC 9(03).                   02320000
023300         10  BILL-CHARGES-CLAIMED    PIC 9(07)V9(02).             02330000
023400         10  BILL-DIAG-PROC-DATA.                                 02340000
023500             15  BILL-OTHER-DIAG-DATA   OCCURS 25 TIMES.          02350000
023600                 20  BILL-DDXX-1ST     PIC X.                     02360000
023700                 20  FILLER            PIC X(06).                 02370000
023800             15  BILL-OTHER-PROC-DATA PIC X(07)  OCCURS 25 TIMES. 02380000
023900         10  BILL-PRIOR-DAYS         PIC 9(03).                   02390000
024000*******************************************************           02400000
024100*    PASSED AND RETURNED BY IPCAL                     *           02410000
024200*******************************************************           02420000
024300 01  IPF-DATA-VARIABLES.                                          02430000
024400         10  IPF-RTC                 PIC 9(02).                   02440000
024500         10  IPF-MSA-CBSA            PIC X(05).                   02450000
024600         10  IPF-MSA-CODE REDEFINES IPF-MSA-CBSA.                 02460000
024700             15  IPF-MSA             PIC X(04).                   02470000
024800             15  FILLER              PIC X.                       02480000
024900         10  IPF-CBSA-CODE REDEFINES IPF-MSA-CBSA.                02490000
025000             15  IPF-CBSA            PIC X(05).                   02500000
025100         10  IPF-WAGE-INDEX          PIC 9(02)V9(04).             02510000
025200         10  IPF-LABOR-SHARE         PIC 9(01)V9(05).             02520000
025300         10  IPF-NLABOR-SHARE        PIC 9(01)V9(05).             02530000
025400         10  IPF-COLA                PIC 9(01)V9(03).             02540000
025500         10  IPF-STD-FACTOR          PIC 9(01)V9(05).             02550000
025600         10  IPF-COMORB-FACTOR       PIC 9(01)V9(05).             02560000
025700         10  IPF-AGE-ADJ             PIC 9(01)V9(02).             02570000
025800         10  IPF-DRG-FACTOR          PIC 9(01)V9(02).             02580000
025900         10  IPF-GEO-RURAL-ADJ       PIC 9(01)V9(02).             02590000
026000         10  IPF-EMERG-ADJ           PIC 9(01)V9(02).             02600000
026100         10  IPF-TEACH-ADJ           PIC 9(01)V9(02).             02610000
026200         10  IPF-FED-PPS-BLEND-IND   PIC X.                       02620000
026300         10  IPF-CAL-VERSION         PIC X(05).                   02630000
026400         10  IPF-CSTCHG-RATIO        PIC 9(01)V9(03).             02640000
026500         10  FILLER                  PIC X(08).                   02650000
026600                                                                  02660000
026700*******************************************************           02670000
026800*    PASSED AND RETURNED BY IPCAL                     *           02680000
026900*******************************************************           02690000
027000 01  IPF-ADDITIONAL-VARIABLES.                                    02700000
027100     02  IPF-MF-VARIABLES.                                        02710000
027200         10  IPF-100PCT-STOPLOS-AMT      PIC 9(07)V9(02).         02720000
027300         10  IPF-TOT-PAYMENT             PIC 9(07)V9(02).         02730000
027400         10  IPF-FED-PAYMENT             PIC 9(07)V9(02).         02740000
027500         10  IPF-FAC-PAYMENT             PIC 9(07)V9(02).         02750000
027600         10  IPF-ECT-PAYMENT             PIC 9(07)V9(02).         02760000
027700         10  IPF-OUTLIER-PAYMENT         PIC 9(07)V9(02).         02770000
027800         10  IPF-OUTL-COST               PIC 9(07)V9(02).         02780000
027900         10  IPF-OUTL-ADJ-COST           PIC 9(07)V9(02).         02790000
028000         10  IPF-OUTL-PER-DIEM-AMT       PIC 9(07)V9(02).         02800000
028100         10  IPF-OUTL-THRES-AMT          PIC 9(07)V9(02).         02810000
028200         10  IPF-OUTL-THRES-ADJ-AMT      PIC 9(07)V9(02).         02820000
028300         10  IPF-ADJUSTED-PER-DIEM-AMT   PIC 9(07)V9(02).         02830000
028400         10  IPF-WAGE-ADJ-AMT            PIC 9(07)V9(02).         02840000
028500         10  IPF-LABOR-BASE-AMT          PIC 9(07)V9(05).         02850000
028600         10  IPF-NLABOR-BASE-AMT         PIC 9(07)V9(05).         02860000
028700         10  IPF-OUTL-LABOR-BASE-AMT     PIC 9(07)V9(05).         02870000
028800         10  IPF-OUTL-NLABOR-BASE-AMT    PIC 9(07)V9(05).         02880000
028900         10  IPF-BUDGNUT-RATE-AMT        PIC 9(05)V9(02).         02890000
029000         10  IPF-ECT-RATE-AMT            PIC 9(05)V9(02).         02900000
029100         10  IPF-TEACH-PAYMENT           PIC 9(07)V9(02).         02910000
029200         10  FILLER                      PIC X(01).               02920000
029300      02 IPF-PC-VARIABLES.                                        02930000
029400         10  IPF-PC-DATA                 PIC X(44).               02940000
029500                                                                  02950000
029600 01  PRICER-OPT-VERS-SW.                                          02960000
029700     02  PRICER-OPTION-SW          PIC X(01).                     02970000
029800         88  VARIABLES                  VALUE 'S'.                02980000
029900         88  PROV-RECORD-PASSED         VALUE 'P'.                02990000
030000         88  ALL-TABLES-PASSED          VALUE 'B'.                03000000
030100         88  PC-PRICER                  VALUE 'C'.                03010000
030200     02  IPF-VERSIONS.                                            03020000
030300         10  IPDRV-VERSION         PIC X(05).                     03030000
030400                                                                  03040000
030500**************************************************************    03050000
030600*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BACK FROM *    03060000
030700*      THE IPCAL056 PROGRAM FOR PROCESSING                   *    03070000
030800**************************************************************    03080000
030900 01  PROV-NEW-HOLD.                                               03090000
031000     02  PROV-NEWREC-HOLD1.                                       03100000
031100         05  P-NEW-NPI10.                                         03110000
031200             10  P-NEW-NPI8             PIC X(08).                03120000
031300             10  P-NEW-NPI-FILLER       PIC X(02).                03130000
031400         05  P-NEW-PROVIDER-NO.                                   03140000
031500             88  P-NEW-DSH-ADJ-PROVIDERS                          03150000
031600                             VALUE '180049' '190044' '190144'     03160000
031700                                   '190191' '330047' '340085'     03170000
031800                                   '370016' '370149' '420043'.    03180000
031900             10  P-NEW-STATE            PIC 9(02).                03190000
032000             10  FILLER                 PIC X(04).                03200000
032100         05  P-NEW-DATE-DATA.                                     03210000
032200             10  P-NEW-EFF-DATE.                                  03220000
032300                 15  P-NEW-EFF-DT-CC    PIC 9(02).                03230000
032400                 15  P-NEW-EFF-DT-YY    PIC 9(02).                03240000
032500                 15  P-NEW-EFF-DT-MM    PIC 9(02).                03250000
032600                 15  P-NEW-EFF-DT-DD    PIC 9(02).                03260000
032700             10  P-NEW-FY-BEGIN-DATE.                             03270000
032800                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).                03280000
032900                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).                03290000
033000                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).                03300000
033100                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).                03310000
033200             10  P-NEW-REPORT-DATE.                               03320000
033300                 15  P-NEW-REPORT-DT-CC PIC 9(02).                03330000
033400                 15  P-NEW-REPORT-DT-YY PIC 9(02).                03340000
033500                 15  P-NEW-REPORT-DT-MM PIC 9(02).                03350000
033600                 15  P-NEW-REPORT-DT-DD PIC 9(02).                03360000
033700             10  P-NEW-TERMINATION-DATE.                          03370000
033800                 15  P-NEW-TERM-DT-CC   PIC 9(02).                03380000
033900                 15  P-NEW-TERM-DT-YY   PIC 9(02).                03390000
034000                 15  P-NEW-TERM-DT-MM   PIC 9(02).                03400000
034100                 15  P-NEW-TERM-DT-DD   PIC 9(02).                03410000
034200         05  P-NEW-WAIVER-CODE          PIC X(01).                03420000
034300             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              03430000
034400         05  P-NEW-INTER-NO             PIC 9(05).                03440000
034500         05  P-NEW-PROVIDER-TYPE        PIC X(02).                03450000
034600             88  P-N-SOLE-COMMUNITY-PROV    VALUE '01' '11'.      03460000
034700             88  P-N-REFERRAL-CENTER        VALUE '07' '11'       03470000
034800                                                  '15' '17'       03480000
034900                                                  '22'.           03490000
035000             88  P-N-INDIAN-HEALTH-SERVICE  VALUE '08'.           03500000
035100             88  P-N-REDESIGNATED-RURAL-YR1 VALUE '09'.           03510000
035200             88  P-N-REDESIGNATED-RURAL-YR2 VALUE '10'.           03520000
035300             88  P-N-SOLE-COM-REF-CENT      VALUE '11'.           03530000
035400             88  P-N-MDH-REBASED-FY90       VALUE '14' '15'.      03540000
035500             88  P-N-MDH-RRC-REBASED-FY90   VALUE '15'.           03550000
035600             88  P-N-SCH-REBASED-FY90       VALUE '16' '17'.      03560000
035700             88  P-N-SCH-RRC-REBASED-FY90   VALUE '17'.           03570000
035800             88  P-N-MEDICAL-ASSIST-FACIL   VALUE '18'.           03580000
035900             88  P-N-EACH                   VALUE '21' '22'.      03590000
036000             88  P-N-EACH-REFERRAL-CENTER   VALUE '22'.           03600000
036100             88  P-N-NHCMQ-II-SNF           VALUE '32'.           03610000
036200             88  P-N-NHCMQ-III-SNF          VALUE '33'.           03620000
036300         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).                03630000
036400             88  P-N-NEW-ENGLAND            VALUE  1.             03640000
036500             88  P-N-MIDDLE-ATLANTIC        VALUE  2.             03650000
036600             88  P-N-SOUTH-ATLANTIC         VALUE  3.             03660000
036700             88  P-N-EAST-NORTH-CENTRAL     VALUE  4.             03670000
036800             88  P-N-EAST-SOUTH-CENTRAL     VALUE  5.             03680000
036900             88  P-N-WEST-NORTH-CENTRAL     VALUE  6.             03690000
037000             88  P-N-WEST-SOUTH-CENTRAL     VALUE  7.             03700000
037100             88  P-N-MOUNTAIN               VALUE  8.             03710000
037200             88  P-N-PACIFIC                VALUE  9.             03720000
037300         05  P-NEW-CURRENT-DIV   REDEFINES                        03730000
037400                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).         03740000
037500             88  P-N-VALID-CENSUS-DIV    VALUE 1 THRU 9.          03750000
037600         05  P-NEW-MSA-DATA.                                      03760000
037700             10  P-NEW-CHG-CODE-INDEX       PIC X.                03770000
037800             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 03780000
037900             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   03790000
038000                             P-NEW-GEO-LOC-MSAX  PIC 9(04).       03800000
038100             10  P-NEW-GEO REDEFINES                              03810000
038200                                 P-NEW-GEO-LOC-MSAX.              03820000
038300                 15  P-NEW-GEO-RURAL-1ST.                         03830000
038400                     20  P-NEW-GEO-RURAL  PIC XX.                 03840000
038500                         88  P-NEW-GEO-MSAX-RURAL VALUE '  '.     03850000
038600                 15  P-NEW-GEO-RURAL-2ND        PIC XX.           03860000
038700             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 03870000
038800             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 03880000
038900             10  P-NEW-STAND-AMT-LOC-MSA9                         03890000
039000       REDEFINES P-NEW-STAND-AMT-LOC-MSA.                         03900000
039100                 15  P-NEW-RURAL-1ST.                             03910000
039200                     20  P-NEW-STAND-RURAL  PIC XX.               03920000
039300                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    03930000
039400                 15  P-NEW-RURAL-2ND        PIC XX.               03940000
039500         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                    03950000
039600                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           03960000
039700                 88  P-NEW-SCH-YR82       VALUE   '82'.           03970000
039800                 88  P-NEW-SCH-YR87       VALUE   '87'.           03980000
039900         05  P-NEW-LUGAR                    PIC X.                03990000
040000         05  P-NEW-TEMP-RELIEF-IND          PIC X.                04000000
040100         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                04010000
040200         05  FILLER                         PIC X(05).            04020000
040300     02  PROV-NEWREC-HOLD2.                                       04030000
040400         05  P-NEW-VARIABLES.                                     04040000
040500             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).        04050000
040600             10  P-NEW-COLA              PIC  9(01)V9(03).        04060000
040700             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).        04070000
040800             10  P-NEW-BED-SIZE          PIC  9(05).              04080000
040900             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).        04090000
041000             10  P-NEW-CMI               PIC  9(01)V9(04).        04100000
041100             10  P-NEW-SSI-RATIO         PIC  V9(04).             04110000
041200             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).             04120000
041300             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).              04130000
041400             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).        04140000
041500             10  P-NEW-DSH-PERCENT       PIC  V9(04).             04150000
041600             10  P-NEW-FYE-DATE          PIC  X(08).              04160000
041700         05  P-NEW-CBSA-DATA.                                     04170000
041800             10  P-NEW-CBSA-SPEC-PAY-IND   PIC X.                 04180000
041900             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.                 04190000
042000             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.  04200000
042100             10  P-NEW-CBSA-GEO-LOCX REDEFINES                    04210000
042200                 P-NEW-CBSA-GEO-LOC.                              04220000
042300                 15  P-NEW-CBSA-GEO-RURAL-1ST.                    04230000
042400                     20  P-NEW-CBSA-GEO-RURAL  PIC XXX.           04240000
042500                         88  P-NEW-CBSA-GEO-RURAL-CHECK           04250000
042600                             VALUE '   '.                         04260000
042700                 15  P-NEW-CBSA-GEO-RURAL-2ND PIC XX.             04270000
042800             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.  04280000
042900             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.  04290000
043000             10  P-NEW-CBSA-SPEC-WI        PIC 9(02)V9(04).       04300000
043100             10  P-NEW-CBSA-SPEC-WI-N  REDEFINES                  04310000
043200                 P-NEW-CBSA-SPEC-WI        PIC 9(06).             04320000
043300     02  PROV-NEWREC-HOLD3.                                       04330000
043400         05  P-NEW-PASS-AMT-DATA.                                 04340000
043500             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.          04350000
043600             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.          04360000
043700             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.          04370000
043800             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          04380000
043900         05  P-NEW-CAPI-DATA.                                     04390000
044000             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 04400000
044100             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          04410000
044200             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          04420000
044300             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        04430000
044400             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             04440000
044500             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 04450000
044600             15  P-NEW-CAPI-IME            PIC 9V9999.            04460000
044700             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          04470000
044800             15  P-VAL-BASED-PURCH-SCORE    PIC 9V999.            04480000
044900         05  FILLER                         PIC X(18).            04490000
045000******************************************************************04500000
045100                                                                  04510000
045200 01  WAGE-INDEX-RECORD.                                           04520000
045300     05  W-CBSA              PIC 9(5).                            04530000
045400     05  W-SIZE              PIC X(01).                           04540000
045500         88  LARGE-URBAN       VALUE 'L'.                         04550000
045600         88  OTHER-URBAN       VALUE 'O'.                         04560000
045700         88  ALL-RURAL         VALUE 'R'.                         04570000
045800     05  W-CBSA-EFF-DATE     PIC 9(8).                            04580000
045900     05  FILLER              PIC X.                               04590000
046000     05  W-CBSA-WAGE-INDEX   PIC S9(02)V9(04).                    04600000
046100     05  FILLER              PIC S9(02)V9(04).                    04610000
046200     EJECT                                                        04620000
046300 PROCEDURE DIVISION  USING BILL-INPUT-DATA                        04630000
046400                           IPF-DATA-VARIABLES                     04640000
046500                           IPF-ADDITIONAL-VARIABLES               04650000
046600                           PRICER-OPT-VERS-SW                     04660000
046700                           PROV-NEW-HOLD                          04670000
046800                           WAGE-INDEX-RECORD.                     04680000
046900                                                                  04690000
047000***************************************************************   04700000
047100*    PROCESSING:                                              *   04710000
047200*        A. WILL PROCESS CASES BASED ON DISCHARGE DATE        *   04720000
047300*        B. INITIALIZE IPCAL  HOLD VARIABLES.                 *   04730000
047400*        C. EDIT THE DATA PASSED FROM THE BILL BEFORE         *   04740000
047500*           ATTEMPTING TO CALCULATE IPF. IF THIS BILL         *   04750000
047600*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *   04760000
047700*           GOBACK.                                           *   04770000
047800*        D. ASSEMBLE PRICING COMPONENTS.                      *   04780000
047900*        E. CALCULATE THE PRICE.                              *   04790000
048000***************************************************************   04800000
048100                                                                  04810000
048200     PERFORM 0200-MAINLINE-CONTROL THRU 0200-EXIT.                04820000
048300                                                                  04830000
048400     MOVE CAL-VERSION  TO  IPF-CAL-VERSION.                       04840000
048500                                                                  04850000
048600     GOBACK.                                                      04860000
048700                                                                  04870000
048800 0200-MAINLINE-CONTROL.                                           04880000
048900                                                                  04890000
049000     PERFORM 1000-EDIT-THE-BILL-INFO.                             04900000
049100                                                                  04910000
049200     IF  IPF-RTC = 00                                             04920000
049300         PERFORM 2000-ASSEMBLE-PPS-VARIABLES THRU                 04930000
049400                 2000-EXIT                                        04940000
049500         PERFORM 3000-CALC-PAYMENT THRU                           04950000
049600                 3000-EXIT.                                       04960000
049700                                                                  04970000
049800 0200-EXIT.   EXIT.                                               04980000
049900                                                                  04990000
050000 1000-EDIT-THE-BILL-INFO.                                         05000000
050100***************************************************************   05010000
050200*    BILL DATA EDITS IF ANY FAIL SET IPF-RTC                  *   05020000
050300*    AND DO NOT ATTEMPT TO PRICE.                             *   05030000
050400***************************************************************   05040000
050500     MOVE SPACES TO WK-COMORBIDITY-DATA.                          05050000
050600                                                                  05060000
050700     IF  IPF-RTC = 00                                             05070000
050800         IF  P-NEW-WAIVER-STATE                                   05080000
050900             MOVE 53 TO IPF-RTC.                                  05090000
051000*-------------------------------------------------------------*   05100000
051100*    FOR FY2019, REMOVED INVALID DRG LIST                     *   05110000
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
054500        MOVE 0782.78  TO IPF-BUDGNUT-RATE-AMT                     05450000
054600        MOVE 0337.00  TO IPF-ECT-RATE-AMT                         05460000
054700     ELSE                                                         05470000
054800        MOVE 0767.33  TO IPF-BUDGNUT-RATE-AMT                     05480000
054900        MOVE 0330.35  TO IPF-ECT-RATE-AMT                         05490000
055000     END-IF.                                                      05500000
055100                                                                  05510000
055200     MOVE 12865.00 TO IPF-OUTL-THRES-AMT.                         05520000
055300                                                                  05530000
055400     MOVE 0.74800  TO IPF-LABOR-SHARE.                            05540000
055500     MOVE 0.25200  TO IPF-NLABOR-SHARE.                           05550000
055600                                                                  05560000
055700*    MOVE 0.82540  TO IPF-STD-FACTOR.                             05570000
055800                                                                  05580000
055900     MOVE ZEROES   TO WK-FED-PORTION                              05590000
056000                      WK-TEACH-PORTION.                           05600000
056100                                                                  05610000
056200     IF P-NEW-STATE = 02 OR 12                                    05620000
056300         MOVE P-NEW-COLA TO IPF-COLA                              05630000
056400     ELSE                                                         05640000
056500         MOVE 1.000 TO IPF-COLA.                                  05650000
056600                                                                  05660000
056700***************************************************************   05670000
056800***  GET THE DRG ADJUSTMENT FACTORES OR FIRST CODES               05680000
056900***************************************************************   05690000
057000                                                                  05700000
057100     PERFORM 2600-GET-DRG-FACTORS THRU 2600-EXIT.                 05710000
057200                                                                  05720000
057300     IF IPF-RTC = '60'                                            05730000
057400         MOVE '00' TO IPF-RTC                                     05740000
057500         PERFORM 2700-GET-FIRST-CODES THRU 2700-EXIT.             05750000
057600                                                                  05760000
057700*******************************************************           05770000
057800***  GET THE COMORBIDITY FACTORS                                  05780000
057900***************************************************************   05790000
058000                                                                  05800000
058100     PERFORM 3300-GET-COMORBIDITY THRU 3300-EXIT.                 05810000
058200                                                                  05820000
058300***************************************************************   05830000
058400***  GET THE WAGE-INDEX                                           05840000
058500***************************************************************   05850000
058600                                                                  05860000
058700     MOVE W-CBSA-WAGE-INDEX TO IPF-WAGE-INDEX.                    05870000
058800                                                                  05880000
058900***************************************************************   05890000
058910***  GET THE AGE ADJUSTMENT                                       05891000
058920***************************************************************   05892000
058930                                                                  05893000
058940     IF BILL-AGE < 45                                             05894000
058941        MOVE 1.00 TO IPF-AGE-ADJ                                  05894100
058942        GO TO 2000-SKIP.                                          05894200
058943                                                                  05894300
058944     IF BILL-AGE < 50                                             05894400
058945        MOVE 1.01 TO IPF-AGE-ADJ                                  05894500
058946        GO TO 2000-SKIP.                                          05894600
058947                                                                  05894700
058948     IF BILL-AGE < 55                                             05894800
058949        MOVE 1.02 TO IPF-AGE-ADJ                                  05894900
058950        GO TO 2000-SKIP.                                          05895000
058951                                                                  05895100
058952     IF BILL-AGE < 60                                             05895200
058953        MOVE 1.04 TO IPF-AGE-ADJ                                  05895300
058954        GO TO 2000-SKIP.                                          05895400
058955                                                                  05895500
058956     IF BILL-AGE < 65                                             05895600
058957        MOVE 1.07 TO IPF-AGE-ADJ                                  05895700
058958        GO TO 2000-SKIP.                                          05895800
058959                                                                  05895900
058960     IF BILL-AGE < 70                                             05896000
058961        MOVE 1.10 TO IPF-AGE-ADJ                                  05896100
058962        GO TO 2000-SKIP.                                          05896200
058963                                                                  05896300
058964     IF BILL-AGE < 75                                             05896400
058965        MOVE 1.13 TO IPF-AGE-ADJ                                  05896500
058966        GO TO 2000-SKIP.                                          05896600
058967                                                                  05896700
058968     IF BILL-AGE < 80                                             05896800
058969        MOVE 1.15 TO IPF-AGE-ADJ                                  05896900
058970        GO TO 2000-SKIP.                                          05897000
058971                                                                  05897100
058972     MOVE 1.17 TO IPF-AGE-ADJ.                                    05897200
058973                                                                  05897300
058974 2000-SKIP.                                                       05897400
058975                                                                  05897500
058976***************************************************************   05897600
058977***  GET THE TEACHING ADJUSTMENT                                  05897700
058978***************************************************************   05897800
058979                                                                  05897900
058980     IF P-NEW-INTERN-RATIO NUMERIC                                05898000
058981        COMPUTE IPF-TEACH-ADJ ROUNDED =                           05898100
058982              ((1 + P-NEW-INTERN-RATIO) ** 0.5150)                05898200
058983     ELSE                                                         05898300
058984        MOVE 1.00 TO IPF-TEACH-ADJ.                               05898400
058985                                                                  05898500
058986***************************************************************   05898600
058987***  GET THE RURAL ADJUSTMENT                                     05898700
058988***************************************************************   05898800
058989                                                                  05898900
058990     PERFORM 2100-CHECK-RURAL-ADJ                                 05899000
058991        THRU 2100-EXIT.                                           05899100
058992                                                                  05899200
058993***************************************************************   05899300
058994***  GET THE EMERGENCY ADJUSTMENT                                 05899400
058995***************************************************************   05899500
058996                                                                  05899600
058997     IF P-NEW-TEMP-RELIEF-IND = 'Y'                               05899700
058998        MOVE 1.31 TO IPF-EMERG-ADJ                                05899800
058999                     DAY-VALUE2 (1)                               05899900
059000     ELSE                                                         05900000
059001        MOVE 1.19 TO IPF-EMERG-ADJ                                05900100
059002                     DAY-VALUE2 (1).                              05900200
059003                                                                  05900300
059004***  CHECK FOR FACILITY W/O FULL SERVICE FROM CLAIM               05900400
059005     IF BILL-SRC-OF-ADMISSION = 'D'                               05900500
059006        MOVE 1.19 TO IPF-EMERG-ADJ                                05900600
059007                     DAY-VALUE2 (1).                              05900700
059008                                                                  05900800
059009***************************************************************   05900900
059010***  GET THE ECT ADJUSTED PAYMENT                                 05901000
059011***************************************************************   05901100
059012                                                                  05901200
059013     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            05901300
059014             (((IPF-ECT-RATE-AMT * IPF-LABOR-SHARE) *             05901400
059015                    W-CBSA-WAGE-INDEX)                            05901500
059016                           +                                      05901600
059017              ((IPF-ECT-RATE-AMT * IPF-NLABOR-SHARE) *            05901700
059018                       IPF-COLA)).                                05901800
059019                                                                  05901900
059020     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            05902000
059021             IPF-ECT-PAYMENT * BILL-ECT-NO-OF-UNITS.              05902100
059022                                                                  05902200
059023 2000-EXIT.   EXIT.                                               05902300
059024                                                                  05902400
059025 2100-CHECK-RURAL-ADJ.                                            05902500
059026                                                                  05902600
059027     IF P-NEW-CBSA-GEO-RURAL-CHECK                                05902700
059028        MOVE 1.17 TO IPF-GEO-RURAL-ADJ                            05902800
059029        MOVE 1.17 TO WS-IPF-GEO-RURAL-ADJ                         05902900
059030     ELSE                                                         05903000
059031        MOVE 1.00 TO IPF-GEO-RURAL-ADJ                            05903100
059032        MOVE 1.00 TO WS-IPF-GEO-RURAL-ADJ.                        05903200
059033                                                                  05903300
059034 2100-EXIT.   EXIT.                                               05903400
059035                                                                  05903500
059036 2600-GET-DRG-FACTORS.                                            05903600
059037                                                                  05903700
059038     SET DRGSUB TO 1.                                             05903800
059039     SEARCH TB-DRG-DATA2 VARYING DRGSUB                           05903900
059040         AT END                                                   05904000
059041            MOVE '60' TO IPF-RTC                                  05904100
059042            GO TO 2600-EXIT                                       05904200
059043         WHEN TB-DRG-CODE (DRGSUB) = BILL-DRG                     05904300
059044            MOVE TB-DRG-FACTOR (DRGSUB, 1) TO IPF-DRG-FACTOR.     05904400
059045                                                                  05904500
059046 2600-EXIT.    EXIT.                                              05904600
059047                                                                  05904700
059048 2700-GET-FIRST-CODES.                                            05904800
059049                                                                  05904900
059050     SET FSTSUB TO 1.                                             05905000
059051     SEARCH TB-FST-DATA2 VARYING FSTSUB                           05905100
059052       AT END                                                     05905200
059053          MOVE 1.00 TO IPF-DRG-FACTOR                             05905300
059054          GO TO 2700-EXIT                                         05905400
059055       WHEN  TB-FST-CODE (FSTSUB) = BILL-OTHER-DIAG-DATA(1)       05905500
059056          MOVE TB-FST-FACTOR (FSTSUB, 1) TO IPF-DRG-FACTOR.       05905600
059057                                                                  05905700
059058 2700-EXIT.    EXIT.                                              05905800
059059                                                                  05905900
059060 3000-CALC-PAYMENT.                                               05906000
059061***************************************************************   05906100
059062***  CALCULATE THE WAGE ADJ RATES                                 05906200
059063***************************************************************   05906300
059064                                                                  05906400
059065     COMPUTE IPF-LABOR-BASE-AMT ROUNDED =                         05906500
059066                ((IPF-BUDGNUT-RATE-AMT * IPF-LABOR-SHARE) *       05906600
059067                     W-CBSA-WAGE-INDEX).                          05906700
059068                                                                  05906800
059069     COMPUTE IPF-NLABOR-BASE-AMT ROUNDED =                        05906900
059070                ((IPF-BUDGNUT-RATE-AMT * IPF-NLABOR-SHARE) *      05907000
059071                     IPF-COLA).                                   05907100
059072                                                                  05907200
059073     COMPUTE IPF-WAGE-ADJ-AMT ROUNDED =                           05907300
059074                (IPF-LABOR-BASE-AMT + IPF-NLABOR-BASE-AMT).       05907400
059075                                                                  05907500
059076***************************************************************   05907600
059077***  CALCULATE ADJUSTED PER DIEM AMOUNT W/O TEACH-ADJ             05907700
059078***************************************************************   05907800
059079                                                                  05907900
059080     COMPUTE WK-ADJ-PER-DIEM-STEP2 ROUNDED =                      05908000
059081          (IPF-COMORB-FACTOR *                                    05908100
059082           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         05908200
059083           WS-IPF-GEO-RURAL-ADJ)                                  05908300
059084****       IPF-GEO-RURAL-ADJ)                                     05908400
059085                         *                                        05908500
059086                IPF-WAGE-ADJ-AMT.                                 05908600
059087                                                                  05908700
059088***************************************************************   05908800
059089***  CALCULATE THE DAY LOS FOR TOTAL PAYMENT W/O  TEACH-ADJ       05908900
059090***************************************************************   05909000
059091                                                                  05909100
059092     MOVE WK-ADJ-PER-DIEM-STEP2 TO IPF-ADJUSTED-PER-DIEM-AMT      05909200
059093                                   WK-PER-DIEM-AMT.               05909300
059094                                                                  05909400
059095     MOVE ZEROES TO DAYS-UPTO-21                                  05909500
059096                    DAYS-OVER-21                                  05909600
059097                    IPF-FED-PAYMENT.                              05909700
059098     MOVE 001    TO SUB                                           05909800
059099                    SUB2.                                         05909900
059100                                                                  05910000
059101     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       05910100
059102     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           05910200
059103                                                                  05910300
059104     IF WK-TOTAL-LOS > 21                                         05910400
059105        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                05910500
059106        MOVE 21 TO DAYS-UPTO-21                                   05910600
059107     ELSE                                                         05910700
059108        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        05910800
059109                                                                  05910900
059110     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            05911000
059111             SUB FROM SUB2 BY 1 UNTIL                             05911100
059112             SUB > DAYS-UPTO-21.                                  05911200
059113                                                                  05911300
059114     IF WK-TOTAL-LOS > 21                                         05911400
059115        IF BILL-LOS > 0                                           05911500
059116           IF DAYS-OVER-21 > BILL-LOS                             05911600
059117              MOVE BILL-LOS  TO DAYS-OVER-21                      05911700
059118           END-IF                                                 05911800
059119        END-IF                                                    05911900
059120        COMPUTE IPF-FED-PAYMENT ROUNDED =                         05912000
059121                IPF-FED-PAYMENT +                                 05912100
059122       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         05912200
059123                         DAY-VALUE2 (22)))                        05912300
059124     END-IF.                                                      05912400
059125                                                                  05912500
059126     MOVE IPF-FED-PAYMENT TO WK-FED-PORTION.                      05912600
059127                                                                  05912700
059128     MOVE ZEROES TO IPF-FED-PAYMENT.                              05912800
059129                                                                  05912900
059130***************************************************************   05913000
059140     IF IPF-TEACH-ADJ = 1.00                                      05914000
059150        MOVE ZEROES TO WK-ADJ-PER-DIEM-STEP1                      05915000
059160                       WK-TEACH-PORTION                           05916000
059170        GO TO 3000-BYPASS-TEACH.                                  05917000
059180                                                                  05918000
059190***************************************************************   05919000
059200***  CALCULATE ADJUSTED PER DIEM AMOUNT WITH TEACHING-ADJ         05920000
059210***************************************************************   05921000
059220                                                                  05922000
059230     COMPUTE WK-ADJ-PER-DIEM-STEP1 ROUNDED =                      05923000
059240          (IPF-COMORB-FACTOR *                                    05924000
059250           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         05925000
059260****       IPF-TEACH-ADJ * IPF-GEO-RURAL-ADJ)                     05926000
059270           IPF-TEACH-ADJ * WS-IPF-GEO-RURAL-ADJ)                  05927000
059280                         *                                        05928000
059290                IPF-WAGE-ADJ-AMT.                                 05929000
059300                                                                  05930000
059310***************************************************************   05931000
059320***  CALCULATE THE ADJUSTED PER DIEM AMOUNT                       05932000
059330***************************************************************   05933000
059340                                                                  05934000
059350     COMPUTE  WK-PER-DIEM-AMT ROUNDED =                           05935000
059360             WK-ADJ-PER-DIEM-STEP1 - WK-ADJ-PER-DIEM-STEP2.       05936000
059370                                                                  05937000
059380     MOVE WK-ADJ-PER-DIEM-STEP1 TO IPF-ADJUSTED-PER-DIEM-AMT.     05938000
059390                                                                  05939000
059400***************************************************************   05940000
059410***  CALCULATE THE DAY LOS FOR TEACH ONLY                         05941000
059420***************************************************************   05942000
059430                                                                  05943000
059440     MOVE ZEROES TO DAYS-UPTO-21                                  05944000
059450                    DAYS-OVER-21                                  05945000
059460                    IPF-FED-PAYMENT.                              05946000
059470                                                                  05947000
059480     MOVE 001    TO SUB                                           05948000
059490                    SUB2.                                         05949000
059500                                                                  05950000
059510     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       05951000
059520     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           05952000
059530                                                                  05953000
059540     IF WK-TOTAL-LOS > 21                                         05954000
059550        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                05955000
059560        MOVE 21 TO DAYS-UPTO-21                                   05956000
059570     ELSE                                                         05957000
059580        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        05958000
059590                                                                  05959000
059600     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            05960000
059610             SUB FROM SUB2 BY 1 UNTIL                             05961000
059620             SUB > DAYS-UPTO-21.                                  05962000
059630                                                                  05963000
059640     IF WK-TOTAL-LOS > 21                                         05964000
059650        IF BILL-LOS > 0                                           05965000
059660           IF DAYS-OVER-21 > BILL-LOS                             05966000
059670              MOVE BILL-LOS  TO DAYS-OVER-21                      05967000
059680           END-IF                                                 05968000
059690        END-IF                                                    05969000
059700        COMPUTE IPF-FED-PAYMENT ROUNDED =                         05970000
059710                IPF-FED-PAYMENT +                                 05971000
059720       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         05972000
059730                         DAY-VALUE2 (22)))                        05973000
059740     END-IF.                                                      05974000
059750                                                                  05975000
059760     MOVE IPF-FED-PAYMENT TO WK-TEACH-PORTION.                    05976000
059770                                                                  05977000
059780     MOVE ZEROES TO IPF-FED-PAYMENT.                              05978000
059790                                                                  05979000
059800***************************************************************   05980000
059810***  ADD FED AND TEACHING INPUT TO OULTLIER                       05981000
059820***************************************************************   05982000
059830 3000-BYPASS-TEACH.                                               05983000
059840                                                                  05984000
059850     COMPUTE IPF-FED-PAYMENT ROUNDED =                            05985000
059860                      WK-FED-PORTION + WK-TEACH-PORTION.          05986000
059870                                                                  05987000
059880***************************************************************   05988000
059890***  CHECK FOR OUTLIER TO BE APPLIED                              05989000
059900***************************************************************   05990000
059910                                                                  05991000
059920     IF ((BILL-PATIENT-STATUS = '30' AND                          05992000
059930          BILL-OUTL-OCCUR-IND  = 'Y')                             05993000
059940                     OR                                           05994000
059950         (BILL-PATIENT-STATUS NOT = '30'))                        05995000
059960          PERFORM 3050-GET-OUTLIER THRU 3050-EXIT.                05996000
059970                                                                  05997000
059980***************************************************************   05998000
059990***  RETURN 100% PPS AMOUNT  FOR STOP LOSS PROVISION              05999000
060000***  NOT BLENDED                                                  06000000
060010***************************************************************   06001000
060020                                                                  06002000
060030      COMPUTE IPF-100PCT-STOPLOS-AMT ROUNDED =                    06003000
060040              WK-FED-PORTION + IPF-OUTLIER-PAYMENT +              06004000
060050              IPF-ECT-PAYMENT + WK-TEACH-PORTION.                 06005000
060060                                                                  06006000
060070     COMPUTE IPF-FED-PAYMENT ROUNDED =                            06007000
060080                WK-FED-PORTION * 1.00                             06008000
060090     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            06009000
060100                IPF-ECT-PAYMENT * 1.00                            06010000
060200     COMPUTE IPF-TEACH-PAYMENT ROUNDED =                          06020000
060210                WK-TEACH-PORTION * 1.00                           06021000
060220     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        06022000
060230                IPF-OUTLIER-PAYMENT * 1.00                        06023000
060240      COMPUTE IPF-FAC-PAYMENT ROUNDED =                           06024000
060250                P-NEW-FAC-SPEC-RATE * .0.                         06025000
060260                                                                  06026000
060270     COMPUTE IPF-TOT-PAYMENT ROUNDED =                            06027000
060280             IPF-FED-PAYMENT + IPF-FAC-PAYMENT +                  06028000
060290             IPF-ECT-PAYMENT + IPF-TEACH-PAYMENT +                06029000
060300             IPF-OUTLIER-PAYMENT.                                 06030000
060310                                                                  06031000
060320     IF IPF-RTC = 00                                              06032000
060330        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      06033000
060340           MOVE 03 TO IPF-RTC.                                    06034000
060350     IF IPF-RTC = 02                                              06035000
060360        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      06036000
060370           MOVE 04 TO IPF-RTC.                                    06037000
060380                                                                  06038000
060390 3000-EXIT.   EXIT.                                               06039000
060400                                                                  06040000
060410************************************                              06041000
060420***  CALCULATE THE OUTLIER PAYMENT                                06042000
060430************************************                              06043000
060440 3050-GET-OUTLIER.                                                06044000
060450                                                                  06045000
060460************************************                              06046000
060470** CALCULATE THE ADJUSTED FIXED                                   06047000
060480**    DOLLAR LOSS THRESHOLD                                       06048000
060490************************************                              06049000
060500                                                                  06050000
060510     COMPUTE IPF-OUTL-LABOR-BASE-AMT ROUNDED =                    06051000
060520                ((IPF-OUTL-THRES-AMT * IPF-LABOR-SHARE) *         06052000
060530                     W-CBSA-WAGE-INDEX).                          06053000
060540                                                                  06054000
060550     COMPUTE IPF-OUTL-NLABOR-BASE-AMT ROUNDED =                   06055000
060560                ((IPF-OUTL-THRES-AMT * IPF-NLABOR-SHARE) *        06056000
060570                     IPF-COLA).                                   06057000
060580                                                                  06058000
060590     COMPUTE IPF-OUTL-THRES-ADJ-AMT ROUNDED =                     06059000
060600           ((IPF-OUTL-LABOR-BASE-AMT +                            06060000
060610             IPF-OUTL-NLABOR-BASE-AMT) *                          06061000
060620****         IPF-GEO-RURAL-ADJ *                                  06062000
060630             WS-IPF-GEO-RURAL-ADJ *                               06063000
060640             IPF-TEACH-ADJ) +                                     06064000
060650             IPF-FED-PAYMENT +                                    06065000
060660             IPF-ECT-PAYMENT.                                     06066000
060670                                                                  06067000
060680**  NOTE> IPF-FED-PAYMENT CONTAINS NO ECT OR OUTL PAYMENT         06068000
060690**           AT THIS POINT IN THE PROGRAM LOGIC                   06069000
060700                                                                  06070000
060710************************************                              06071000
060720** CALCULATE ELIGIBLE OUTLIER COSTS                               06072000
060730************************************                              06073000
060740                                                                  06074000
060750     MOVE P-NEW-OPER-CSTCHG-RATIO TO IPF-CSTCHG-RATIO.            06075000
060760     COMPUTE IPF-OUTL-COST ROUNDED =                              06076000
060770             (BILL-CHARGES-CLAIMED * P-NEW-OPER-CSTCHG-RATIO).    06077000
060780                                                                  06078000
060790     MOVE '02' TO IPF-RTC.                                        06079000
060800                                                                  06080000
060810     IF IPF-OUTL-COST < IPF-OUTL-THRES-ADJ-AMT                    06081000
060820        MOVE '00' TO IPF-RTC                                      06082000
060830        MOVE ZEROES TO IPF-OUTLIER-PAYMENT                        06083000
060840        GO TO 3050-EXIT.                                          06084000
060850                                                                  06085000
060860     COMPUTE IPF-OUTL-ADJ-COST ROUNDED =                          06086000
060870             (IPF-OUTL-COST - IPF-OUTL-THRES-ADJ-AMT).            06087000
060880                                                                  06088000
060890     COMPUTE IPF-OUTL-PER-DIEM-AMT ROUNDED =                      06089000
060900            (IPF-OUTL-ADJ-COST / BILL-LOS).                       06090000
060910                                                                  06091000
060920     MOVE ZEROES TO DAYS-UPTO-9                                   06092000
060930                    DAYS-OVER-9.                                  06093000
060940                                                                  06094000
060950     IF BILL-LOS > 9                                              06095000
060960        COMPUTE DAYS-OVER-9 = (BILL-LOS - 9)                      06096000
060970        MOVE 9 TO DAYS-UPTO-9                                     06097000
060980     ELSE                                                         06098000
060990        MOVE BILL-LOS TO DAYS-UPTO-9.                             06099000
061000                                                                  06100000
061010     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        06101000
061020            (DAYS-UPTO-9 * (IPF-OUTL-PER-DIEM-AMT * .80)).        06102000
061030                                                                  06103000
061040     IF BILL-LOS > 9                                              06104000
061050        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     06105000
061060                IPF-OUTLIER-PAYMENT +                             06106000
061070       (DAYS-OVER-9 * (IPF-OUTL-PER-DIEM-AMT * .60)).             06107000
061080                                                                  06108000
061090     IF IPF-OUTLIER-PAYMENT = ZEROES                              06109000
061100        MOVE '00' TO IPF-RTC.                                     06110000
061110                                                                  06111000
061120 3050-EXIT.   EXIT.                                               06112000
061130                                                                  06113000
061140 3100-GET-EACH-DAY.                                               06114000
061150                                                                  06115000
061160     COMPUTE IPF-FED-PAYMENT ROUNDED =                            06116000
061170             IPF-FED-PAYMENT + (WK-PER-DIEM-AMT *                 06117000
061180                                  DAY-VALUE2 (SUB)).              06118000
061190                                                                  06119000
061200 3100-EXIT.   EXIT.                                               06120000
061210                                                                  06121000
061220 3300-GET-COMORBIDITY.                                            06122000
061230                                                                  06123000
061240     INITIALIZE SW-CATS.                                          06124000
061250     MOVE BILL-DIAG-PROC-DATA TO WK-COMORBIDITY-DATA.             06125000
061260     MOVE 01.0000 TO HOLDADJ.                                     06126000
061270                                                                  06127000
061280     PERFORM 4000-CAT-SEARCH THRU 4000-EXIT                       06128000
061290       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25                       06129000
061300            OR SW-STOP-CATS = 'Y'.                                06130000
061310                                                                  06131000
061320     MOVE HOLDADJ TO IPF-COMORB-FACTOR.                           06132000
061330                                                                  06133000
061340 3300-EXIT.   EXIT.                                               06134000
061350     EJECT                                                        06135000
061360******************************************************************06136000
061370* EACH CATEGORY CAN ONLY BE HIT ONCE FOR EACH BILL               *06137000
061380******************************************************************06138000
061390 4000-CAT-SEARCH.                                                 06139000
061400                                                                  06140000
061410     IF DDXX (X1) = SPACES                                        06141000
061420         MOVE 'Y'    TO SW-STOP-CATS                              06142000
061430         GO TO 4000-EXIT.                                         06143000
061440                                                                  06144000
061450     PERFORM 4010-CAT1-SEARCH        THRU 4010-EXIT.              06145000
061460     PERFORM 4020-CAT2-SEARCH        THRU 4020-EXIT.              06146000
061470     PERFORM 4030-CAT3-SEARCH        THRU 4030-EXIT.              06147000
061480     PERFORM 4040-CAT4-SEARCH        THRU 4040-EXIT.              06148000
061490     PERFORM 4050-CAT5-SEARCH        THRU 4050-EXIT.              06149000
061500     PERFORM 4060-CAT6-SEARCH        THRU 4060-EXIT.              06150000
061510     PERFORM 4070-CAT7-SEARCH        THRU 4070-EXIT.              06151000
061520     PERFORM 4080-CAT8-SEARCH        THRU 4080-EXIT.              06152000
061530     PERFORM 4090-CAT9-SEARCH        THRU 4090-EXIT.              06153000
061540     PERFORM 4100-CAT10-SEARCH       THRU 4100-EXIT.              06154000
061550     PERFORM 4110-CAT11-SEARCH       THRU 4110-EXIT.              06155000
061560     PERFORM 4120-CAT12-SEARCH       THRU 4120-EXIT.              06156000
061570     PERFORM 4130-CAT13-SEARCH       THRU 4130-EXIT.              06157000
061580     PERFORM 4140-CAT14-SEARCH       THRU 4140-EXIT.              06158000
061590     PERFORM 4150-CAT15-SEARCH       THRU 4150-EXIT.              06159000
061600     PERFORM 4160-CAT16-SEARCH       THRU 4160-EXIT.              06160000
061610     PERFORM 4170-CAT17-SEARCH       THRU 4170-EXIT.              06161000
061620                                                                  06162000
061630 4000-EXIT.                                                       06163000
061640     EXIT.                                                        06164000
061650     EJECT                                                        06165000
061660***************************************************************   06166000
061670* DEVELOPMENTAL DISABILITIES                                  *   06167000
061680***************************************************************   06168000
061690 4010-CAT1-SEARCH.                                                06169000
061700                                                                  06170000
061710     IF SW-CAT1 = 'Y'                                             06171000
061720        GO TO 4010-EXIT.                                          06172000
061730                                                                  06173000
061740     SEARCH ALL CAT1-DATA                                         06174000
061750        AT END                                                    06175000
061760          GO TO 4010-EXIT                                         06176000
061770        WHEN                                                      06177000
061780          CAT1-CODE (IX-CAT1) = DDXX (X1)                         06178000
061790          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.04                06179000
061800          MOVE 'Y' TO SW-CAT1.                                    06180000
061810                                                                  06181000
061820 4010-EXIT.                                                       06182000
061830     EXIT.                                                        06183000
061840     EJECT                                                        06184000
061850***************************************************************   06185000
061860* COAGULATION FACTOR DEFICITS                                 *   06186000
061870***************************************************************   06187000
061880 4020-CAT2-SEARCH.                                                06188000
061890                                                                  06189000
061900     IF SW-CAT2 = 'Y'                                             06190000
061910        GO TO 4020-EXIT.                                          06191000
061920                                                                  06192000
061930     SEARCH ALL CAT2-DATA                                         06193000
061940        AT END                                                    06194000
061950          GO TO 4020-EXIT                                         06195000
061960        WHEN                                                      06196000
061970          CAT2-CODE (IX-CAT2) = DDXX (X1)                         06197000
061980          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                06198000
061990          MOVE 'Y' TO SW-CAT2.                                    06199000
062000                                                                  06200000
062010 4020-EXIT.                                                       06201000
062020     EXIT.                                                        06202000
062030     EJECT                                                        06203000
062040***************************************************************   06204000
062050* TRACHEOSTOMY                                                *   06205000
062060***************************************************************   06206000
062070 4030-CAT3-SEARCH.                                                06207000
062080                                                                  06208000
062090     IF SW-CAT3 = 'Y'                                             06209000
062100        GO TO 4030-EXIT.                                          06210000
062110                                                                  06211000
062120     SEARCH ALL CAT3-DATA                                         06212000
062130        AT END                                                    06213000
062140          GO TO 4030-EXIT                                         06214000
062150        WHEN                                                      06215000
062160          CAT3-CODE (IX-CAT3) = DDXX (X1)                         06216000
062170          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.06                06217000
062180          MOVE 'Y' TO SW-CAT3.                                    06218000
062190                                                                  06219000
062200 4030-EXIT.                                                       06220000
062210     EXIT.                                                        06221000
062220     EJECT                                                        06222000
062230***************************************************************   06223000
062240* RENAL FAILURE, ACUTE                                        *   06224000
062250***************************************************************   06225000
062260 4040-CAT4-SEARCH.                                                06226000
062270                                                                  06227000
062280     IF SW-CAT4 = 'Y'                                             06228000
062290        GO TO 4040-EXIT.                                          06229000
062300                                                                  06230000
062310     SEARCH ALL CAT4-DATA                                         06231000
062320        AT END                                                    06232000
062330          GO TO 4040-EXIT                                         06233000
062340        WHEN                                                      06234000
062350          CAT4-CODE (IX-CAT4) = DDXX (X1)                         06235000
062360          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06236000
062370          MOVE 'Y' TO SW-CAT4.                                    06237000
062380                                                                  06238000
062390 4040-EXIT.                                                       06239000
062400     EXIT.                                                        06240000
062410     EJECT                                                        06241000
062420***************************************************************   06242000
062430* RENAL FAILURE, CHRONIC     EFFECTIVE 10/01/2005             *   06243000
062440***************************************************************   06244000
062450 4050-CAT5-SEARCH.                                                06245000
062460                                                                  06246000
062470     IF SW-CAT5 = 'Y'                                             06247000
062480        GO TO 4050-EXIT.                                          06248000
062490                                                                  06249000
062500     SEARCH ALL CAT5-DATA                                         06250000
062510        AT END                                                    06251000
062520          GO TO 4050-EXIT                                         06252000
062530        WHEN                                                      06253000
062540          CAT5-CODE (IX-CAT5) = DDXX (X1)                         06254000
062550          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06255000
062560          MOVE 'Y' TO SW-CAT5.                                    06256000
062570                                                                  06257000
062580 4050-EXIT.                                                       06258000
062590     EXIT.                                                        06259000
062600     EJECT                                                        06260000
062610***************************************************************   06261000
062620* ONCOLOGY TREATMENT - DIAGNOSIS CODES                        *   06262000
062630***************************************************************   06263000
062640 4060-CAT6-SEARCH.                                                06264000
062650                                                                  06265000
062660     IF SW-CAT6 = 'Y'                                             06266000
062670        GO TO 4060-EXIT.                                          06267000
062680                                                                  06268000
062690     SEARCH ALL CAT6-DATA                                         06269000
062700        AT END                                                    06270000
062710          GO TO 4060-EXIT                                         06271000
062720        WHEN                                                      06272000
062730          CAT6-CODE (IX-CAT6) = DDXX (X1)                         06273000
062740          MOVE SPACE TO SW-CAT6P                                  06274000
062750          PERFORM 4065-CAT6P-SEARCH THRU 4065-EXIT                06275000
062760                  VARYING X2 FROM 1 BY 1 UNTIL X2 > 25            06276000
062770                  OR SW-CAT6P = 'Y'.                              06277000
062780                                                                  06278000
062790 4060-EXIT.                                                       06279000
062800     EXIT.                                                        06280000
062810     EJECT                                                        06281000
062820***************************************************************   06282000
062830* ONCOLOGY TREATMENT - PROCEDURE CODES                        *   06283000
062840***************************************************************   06284000
062850 4065-CAT6P-SEARCH.                                               06285000
062860                                                                  06286000
062870     SEARCH ALL CAT6P-DATA                                        06287000
062880        AT END                                                    06288000
062890          GO TO 4065-EXIT                                         06289000
062900        WHEN                                                      06290000
062910          CAT6P-CODE (IX-CAT6P) = SRGX (X2)                       06291000
062920          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                06292000
062930          MOVE 'Y' TO SW-CAT6                                     06293000
062940          MOVE 'Y' TO SW-CAT6P.                                   06294000
062950                                                                  06295000
062960 4065-EXIT.                                                       06296000
062970     EXIT.                                                        06297000
062980     EJECT                                                        06298000
062990***************************************************************   06299000
063000* UNCONTROLLED DIABETES-MELLITUS W OR WO COMPLICATIONS        *   06300000
063010***************************************************************   06301000
063020 4070-CAT7-SEARCH.                                                06302000
063030                                                                  06303000
063040     IF SW-CAT7 = 'Y'                                             06304000
063050        GO TO 4070-EXIT.                                          06305000
063060                                                                  06306000
063070     SEARCH ALL CAT7-DATA                                         06307000
063080        AT END                                                    06308000
063090          GO TO 4070-EXIT                                         06309000
063100        WHEN                                                      06310000
063110          CAT7-CODE (IX-CAT7) = DDXX (X1)                         06311000
063120          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.05                06312000
063130          MOVE 'Y' TO SW-CAT7.                                    06313000
063140                                                                  06314000
063150 4070-EXIT.                                                       06315000
063160     EXIT.                                                        06316000
063170     EJECT                                                        06317000
063180***************************************************************   06318000
063190* SEVERE PROTEIN CALORTIE MALNUTRITION                        *   06319000
063200***************************************************************   06320000
063210 4080-CAT8-SEARCH.                                                06321000
063220                                                                  06322000
063230     IF SW-CAT8 = 'Y'                                             06323000
063240        GO TO 4080-EXIT.                                          06324000
063250                                                                  06325000
063260     SEARCH ALL CAT8-DATA                                         06326000
063270        AT END                                                    06327000
063280          GO TO 4080-EXIT                                         06328000
063290        WHEN                                                      06329000
063300          CAT8-CODE (IX-CAT8) = DDXX (X1)                         06330000
063310          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                06331000
063320          MOVE 'Y' TO SW-CAT8.                                    06332000
063330                                                                  06333000
063340 4080-EXIT.                                                       06334000
063350     EXIT.                                                        06335000
063360     EJECT                                                        06336000
063370***************************************************************   06337000
063380* EATING AND CONDUCT DISORDERS                                *   06338000
063390***************************************************************   06339000
063400 4090-CAT9-SEARCH.                                                06340000
063410                                                                  06341000
063420     IF SW-CAT9 = 'Y'                                             06342000
063430        GO TO 4090-EXIT.                                          06343000
063440                                                                  06344000
063450     SEARCH ALL CAT9-DATA                                         06345000
063460        AT END                                                    06346000
063470          GO TO 4090-EXIT                                         06347000
063480        WHEN                                                      06348000
063490          CAT9-CODE (IX-CAT9) = DDXX (X1)                         06349000
063500          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                06350000
063510          MOVE 'Y' TO SW-CAT9.                                    06351000
063520                                                                  06352000
063530 4090-EXIT.                                                       06353000
063540     EXIT.                                                        06354000
063550     EJECT                                                        06355000
063560***************************************************************   06356000
063570* INFECTIOUS DISEASE                                          *   06357000
063580***************************************************************   06358000
063590 4100-CAT10-SEARCH.                                               06359000
063600                                                                  06360000
063610     IF SW-CAT10 = 'Y'                                            06361000
063620        GO TO 4100-EXIT.                                          06362000
063630                                                                  06363000
063640     SEARCH ALL CAT10-DATA                                        06364000
063650        AT END                                                    06365000
063660          GO TO 4100-EXIT                                         06366000
063670        WHEN                                                      06367000
063680          CAT10-CODE (IX-CAT10) = DDXX (X1)                       06368000
063690          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                06369000
063700          MOVE 'Y' TO SW-CAT10.                                   06370000
063710                                                                  06371000
063720 4100-EXIT.                                                       06372000
063730     EXIT.                                                        06373000
063740     EJECT                                                        06374000
063750***************************************************************   06375000
063760* DRUG AND/OR ALCOHOL INDUCED MENTAL DISORDERS                *   06376000
063770***************************************************************   06377000
063780 4110-CAT11-SEARCH.                                               06378000
063790                                                                  06379000
063800     IF SW-CAT11 = 'Y'                                            06380000
063810        GO TO 4110-EXIT.                                          06381000
063820                                                                  06382000
063830     SEARCH ALL CAT11-DATA                                        06383000
063840        AT END                                                    06384000
063850          GO TO 4110-EXIT                                         06385000
063860        WHEN                                                      06386000
063870          CAT11-CODE (IX-CAT11) = DDXX (X1)                       06387000
063880          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.03                06388000
063890          MOVE 'Y' TO SW-CAT11.                                   06389000
063900                                                                  06390000
063910 4110-EXIT.                                                       06391000
063920     EXIT.                                                        06392000
063930     EJECT                                                        06393000
063940***************************************************************   06394000
063950* CARDIAC CONDITIONS                                          *   06395000
063960***************************************************************   06396000
063970 4120-CAT12-SEARCH.                                               06397000
063980                                                                  06398000
063990     IF SW-CAT12 = 'Y'                                            06399000
064000        GO TO 4120-EXIT.                                          06400000
064010                                                                  06401000
064020     SEARCH ALL CAT12-DATA                                        06402000
064030        AT END                                                    06403000
064040          GO TO 4120-EXIT                                         06404000
064050        WHEN                                                      06405000
064060          CAT12-CODE (IX-CAT12) = DDXX (X1)                       06406000
064070          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06407000
064080          MOVE 'Y' TO SW-CAT12.                                   06408000
064090                                                                  06409000
064100 4120-EXIT.                                                       06410000
064110     EXIT.                                                        06411000
064120     EJECT                                                        06412000
064130***************************************************************   06413000
064140* GANGRENE                                                    *   06414000
064150***************************************************************   06415000
064160 4130-CAT13-SEARCH.                                               06416000
064170                                                                  06417000
064180     IF SW-CAT13 = 'Y'                                            06418000
064190        GO TO 4130-EXIT.                                          06419000
064200                                                                  06420000
064210     SEARCH ALL CAT13-DATA                                        06421000
064220        AT END                                                    06422000
064230          GO TO 4130-EXIT                                         06423000
064240        WHEN                                                      06424000
064250          CAT13-CODE (IX-CAT13) = DDXX (X1)                       06425000
064260          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.10                06426000
064270          MOVE 'Y' TO SW-CAT13.                                   06427000
064280                                                                  06428000
064290 4130-EXIT.                                                       06429000
064300     EXIT.                                                        06430000
064310     EJECT                                                        06431000
064320***************************************************************   06432000
064330* CHRONIC OBSTRUCTIVE PULMONARY DISEASE - EFFECTIVE 10/01/2005*   06433000
064340***************************************************************   06434000
064350 4140-CAT14-SEARCH.                                               06435000
064360                                                                  06436000
064370     IF SW-CAT14 = 'Y'                                            06437000
064380        GO TO 4140-EXIT.                                          06438000
064390                                                                  06439000
064400     SEARCH ALL CAT14-DATA                                        06440000
064410        AT END                                                    06441000
064420          GO TO 4140-EXIT                                         06442000
064430        WHEN                                                      06443000
064440          CAT14-CODE (IX-CAT14) = DDXX (X1)                       06444000
064450          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                06445000
064460          MOVE 'Y' TO SW-CAT14.                                   06446000
064470                                                                  06447000
064480 4140-EXIT.                                                       06448000
064490     EXIT.                                                        06449000
064500     EJECT                                                        06450000
064510***************************************************************   06451000
064520* ARTIFICIAL OPENINGS - DIGESTIVE AND URINARY                 *   06452000
064530***************************************************************   06453000
064540 4150-CAT15-SEARCH.                                               06454000
064550                                                                  06455000
064560     IF SW-CAT15 = 'Y'                                            06456000
064570        GO TO 4150-EXIT.                                          06457000
064580                                                                  06458000
064590     SEARCH ALL CAT15-DATA                                        06459000
064600        AT END                                                    06460000
064610          GO TO 4150-EXIT                                         06461000
064620        WHEN                                                      06462000
064630          CAT15-CODE (IX-CAT15) = DDXX (X1)                       06463000
064640          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.08                06464000
064650          MOVE 'Y' TO SW-CAT15.                                   06465000
064660                                                                  06466000
064670 4150-EXIT.                                                       06467000
064680     EXIT.                                                        06468000
064690     EJECT                                                        06469000
064700***************************************************************   06470000
064710* SEVERE MUSCLOSKELETAL AND CONNECTIVE TISSUE                 *   06471000
064720***************************************************************   06472000
064730 4160-CAT16-SEARCH.                                               06473000
064740                                                                  06474000
064750     IF SW-CAT16 = 'Y'                                            06475000
064760        GO TO 4160-EXIT.                                          06476000
064770                                                                  06477000
064780     SEARCH ALL CAT16-DATA                                        06478000
064790        AT END                                                    06479000
064800          GO TO 4160-EXIT                                         06480000
064810        WHEN                                                      06481000
064820          CAT16-CODE (IX-CAT16) = DDXX (X1)                       06482000
064830          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.09                06483000
064840          MOVE 'Y' TO SW-CAT16.                                   06484000
064850                                                                  06485000
064860 4160-EXIT.                                                       06486000
064870     EXIT.                                                        06487000
064880     EJECT                                                        06488000
064890***************************************************************   06489000
064900* POISONING                                                   *   06490000
064910***************************************************************   06491000
064920 4170-CAT17-SEARCH.                                               06492000
064930                                                                  06493000
064940     IF SW-CAT17 = 'Y'                                            06494000
064950        GO TO 4170-EXIT.                                          06495000
064960                                                                  06496000
064970     SEARCH ALL CAT17-DATA                                        06497000
064980        AT END                                                    06498000
064990          GO TO 4170-EXIT                                         06499000
065000        WHEN                                                      06500000
065010          CAT17-CODE (IX-CAT17) = DDXX (X1)                       06501000
065020          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06502000
065030          MOVE 'Y' TO SW-CAT17.                                   06503000
065040                                                                  06504000
065050 4170-EXIT.                                                       06505000
065060     EXIT.                                                        06506000
065070                                                                  06507000
065080***************************************************************   06508000
065090******       L A S T   S O U R C E   S T A T E M E N T    *****   06509000
065100***************************************************************   06510000
