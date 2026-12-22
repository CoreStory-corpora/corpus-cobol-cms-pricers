000100 IDENTIFICATION DIVISION.                                         00010001
000200 PROGRAM-ID.    IPCAL202.                                         00020001
000300*AUTHOR.        CMS.                                              00030001
000400*REMARKS.       CMS.                                              00040001
000410******************************************************************00041002
000420*  FIRST IPF STARTED 01/01/2005 - NEW IPF YEAR STARTS OCT 1ST    *00042002
000430******************************************************************00043002
000440*  THIS RELEASE NOW LOOKS AT DIAG CODE #2 FOR THE CODE-FIRST     *00044002
000450*  TABLE LOOK UP.  AND, NOW LOOKS AT DIAG CODE #2-#25 FOR THE    *00045002
000460*  COMORBIDITY TABLE LOOK UP.                                    *00046002
000470******************************************************************00047002
001400 DATE-COMPILED.                                                   00140001
001500 ENVIRONMENT DIVISION.                                            00150001
001600 CONFIGURATION SECTION.                                           00160001
001700 SOURCE-COMPUTER.            IBM-370.                             00170001
001800 OBJECT-COMPUTER.            IBM-370.                             00180001
001900 INPUT-OUTPUT  SECTION.                                           00190001
002000 FILE-CONTROL.                                                    00200001
002100     EJECT                                                        00210001
002200 DATA DIVISION.                                                   00220001
002300 FILE SECTION.                                                    00230001
002400                                                                  00240001
002500 WORKING-STORAGE SECTION.                                         00250001
002600 01  W-STORAGE-REF                  PIC X(40)  VALUE              00260001
002700     'IPCAL202 - W O R K I N G   S T O R A G E'.                  00270001
002800 01  CAL-VERSION             PIC X(05)  VALUE 'C20.2'.            00280001
002900 01  WS-IPF-GEO-RURAL-ADJ    PIC 9(01)V9(03).                     00290001
003000 01  SUB                     PIC 999   VALUE 0.                   00300001
003100 01  SUB2                    PIC 999   VALUE 0.                   00310001
003200 01  DAYS-UPTO-21            PIC 9(05) VALUE 0.                   00320001
003300 01  DAYS-OVER-21            PIC 9(05) VALUE 0.                   00330001
003400 01  DAYS-UPTO-9             PIC 9(05) VALUE 0.                   00340001
003500 01  DAYS-OVER-9             PIC 9(05) VALUE 0.                   00350001
003600 01  X1                      PIC 9(05)  COMP SYNC VALUE 0.        00360001
003700 01  X2                      PIC 9(05)  COMP SYNC VALUE 0.        00370001
003800 01  HOLDADJ                 PIC 9(02)V9(4)  COMP SYNC VALUE 0.   00380001
003900 01  WK-FED-PORTION          PIC 9(07)V9(2)  VALUE 0.             00390001
004000 01  WK-TEACH-PORTION        PIC 9(07)V9(2)  VALUE 0.             00400001
004100 01  WK-PER-DIEM-AMT         PIC 9(07)V9(2)  VALUE 0.             00410001
004200 01  WK-ADJ-PER-DIEM-STEP1   PIC 9(07)V9(2)  VALUE 0.             00420001
004300 01  WK-ADJ-PER-DIEM-STEP2   PIC 9(07)V9(2)  VALUE 0.             00430001
004400 01  WK-TOTAL-LOS            PIC 9(03) VALUE 0.                   00440001
004500 01  SW-CATS.                                                     00450001
004600     05 SW-STOP-CATS         PIC X     VALUE SPACE.               00460001
004700     05 SW-CAT1              PIC X     VALUE SPACE.               00470001
004800     05 SW-CAT2              PIC X     VALUE SPACE.               00480001
004900     05 SW-CAT3              PIC X     VALUE SPACE.               00490001
005000     05 SW-CAT4              PIC X     VALUE SPACE.               00500001
005100     05 SW-CAT5              PIC X     VALUE SPACE.               00510001
005200     05 SW-CAT6              PIC X     VALUE SPACE.               00520001
005300     05 SW-CAT6P             PIC X     VALUE SPACE.               00530001
005400     05 SW-CAT7              PIC X     VALUE SPACE.               00540001
005500     05 SW-CAT8              PIC X     VALUE SPACE.               00550001
005600     05 SW-CAT9              PIC X     VALUE SPACE.               00560001
005700     05 SW-CAT10             PIC X     VALUE SPACE.               00570001
005800     05 SW-CAT11             PIC X     VALUE SPACE.               00580001
005900     05 SW-CAT12             PIC X     VALUE SPACE.               00590001
006000     05 SW-CAT13             PIC X     VALUE SPACE.               00600001
006100     05 SW-CAT14             PIC X     VALUE SPACE.               00610001
006200     05 SW-CAT15             PIC X     VALUE SPACE.               00620001
006300     05 SW-CAT16             PIC X     VALUE SPACE.               00630001
006400     05 SW-CAT17             PIC X     VALUE SPACE.               00640001
006500                                                                  00650001
006600     EJECT                                                        00660001
006700***************************************************************   00670001
006800*    COMORBIDITY TABLES                                       *   00680001
006900***************************************************************   00690001
007000     COPY COMORB21.                                               00700001
007100     EJECT                                                        00710001
007200******************************************************************00720001
007300***    INREC IS A SKEL OF FILE TO BE USED   FOR TESTING ONLY      00730001
007400*          OR IT IS THE CODE PASSED FROM PRICER                   00740001
007500***************************************************************   00750001
007600                                                                  00760001
007700 01  WK-COMORBIDITY-DATA.                                         00770001
007800     05  DDX.                                                     00780001
007900         10  DDXX         OCCURS 25 TIMES.                        00790001
008000             20 WK-DDXX1     PIC X.                               00800001
008100             20 WK-DDXX2     PIC X.                               00810001
008200             20 WK-DDXX3     PIC X.                               00820001
008300             20 WK-DDXX4     PIC X.                               00830001
008400             20 WK-DDXX5     PIC X.                               00840001
008500             20 WK-DDXX6     PIC X.                               00850001
008600             20 WK-DDXX7     PIC X.                               00860001
008700     05  SRG.                                                     00870001
008800         10  SRGX         PIC X(07)  OCCURS 25 TIMES.             00880001
008900                                                                  00890001
009000***************************************************************   00900001
009100* NO DRG TABLE CHANGES FOR V200                               *   00910001
009200***************************************************************   00920001
009300 01  DRG-FACTOR-TABLE.                                            00930001
009400     02  TB-DRG-DATA.                                             00940001
009500         10  FILLER      PIC X(07) VALUE '056 105'.               00950001
009600         10  FILLER      PIC X(07) VALUE '057 105'.               00960001
009700         10  FILLER      PIC X(07) VALUE '080 107'.               00970001
009800         10  FILLER      PIC X(07) VALUE '081 107'.               00980001
009900         10  FILLER      PIC X(07) VALUE '876 122'.               00990001
010000         10  FILLER      PIC X(07) VALUE '880 105'.               01000001
010100         10  FILLER      PIC X(07) VALUE '881 099'.               01010001
010200         10  FILLER      PIC X(07) VALUE '882 102'.               01020001
010300         10  FILLER      PIC X(07) VALUE '883 102'.               01030001
010400         10  FILLER      PIC X(07) VALUE '884 103'.               01040001
010500         10  FILLER      PIC X(07) VALUE '885 100'.               01050001
010600         10  FILLER      PIC X(07) VALUE '886 099'.               01060001
010700         10  FILLER      PIC X(07) VALUE '887 092'.               01070001
010800         10  FILLER      PIC X(07) VALUE '894 097'.               01080001
010900         10  FILLER      PIC X(07) VALUE '895 102'.               01090001
011000         10  FILLER      PIC X(07) VALUE '896 088'.               01100001
011100         10  FILLER      PIC X(07) VALUE '897 088'.               01110001
011200     02  TB-DRG-DATA2 REDEFINES TB-DRG-DATA OCCURS 17             01120001
011300             ASCENDING KEY IS TB-DRG-CODE                         01130001
011400             INDEXED BY DRGSUB.                                   01140001
011500          05  TB-DRG-CODE           PIC XXX.                      01150001
011600          05  TB-DRG-ADJUSTMENTS  OCCURS 1.                       01160001
011700              10  FILLER            PIC X.                        01170001
011800              10  TB-DRG-FACTOR     PIC 9V99.                     01180001
011900                                                                  01190001
012000***************************************************************   01200001
012100* CHANGED VALUE FOR F068 FROM 105 TO 103                      *   01210001
012200***************************************************************   01220001
012300 01  CODE-FIRST-TABLE.                                            01230001
012400     02  TB-FST-DATA.                                             01240001
012500         10  FILLER      PIC X(11) VALUE 'F0150   103'.           01250001
012600         10  FILLER      PIC X(11) VALUE 'F0151   103'.           01260001
012700         10  FILLER      PIC X(11) VALUE 'F0280   103'.           01270001
012800         10  FILLER      PIC X(11) VALUE 'F0281   103'.           01280001
012900         10  FILLER      PIC X(11) VALUE 'F04     103'.           01290001
013000         10  FILLER      PIC X(11) VALUE 'F05     105'.           01300001
013100         10  FILLER      PIC X(11) VALUE 'F060    103'.           01310001
013200         10  FILLER      PIC X(11) VALUE 'F061    103'.           01320001
013300         10  FILLER      PIC X(11) VALUE 'F062    103'.           01330001
013400         10  FILLER      PIC X(11) VALUE 'F0630   103'.           01340001
013500         10  FILLER      PIC X(11) VALUE 'F0631   103'.           01350001
013600         10  FILLER      PIC X(11) VALUE 'F0632   103'.           01360001
013700         10  FILLER      PIC X(11) VALUE 'F0633   103'.           01370001
013800         10  FILLER      PIC X(11) VALUE 'F0634   103'.           01380001
013900         10  FILLER      PIC X(11) VALUE 'F064    103'.           01390001
014000         10  FILLER      PIC X(11) VALUE 'F068    103'.           01400001
014100         10  FILLER      PIC X(11) VALUE 'F4542   102'.           01410001
014200     02  TB-FST-DATA2 REDEFINES TB-FST-DATA OCCURS 17             01420001
014300             ASCENDING KEY IS TB-FST-CODE                         01430001
014400             INDEXED BY FSTSUB.                                   01440001
014500          05  TB-FST-CODE           PIC X(07).                    01450001
014600          05  TB-FST-ADJUSTMENTS  OCCURS 1.                       01460001
014700              10  FILLER            PIC X.                        01470001
014800              10  TB-FST-FACTOR     PIC 9V99.                     01480001
014900                                                                  01490001
015000***************************************************************   01500001
015100 01  DAY-ADJUSTMENTS.                                             01510001
015200     02  DAY-VALUES.                                              01520001
015300         10  DAY1        PIC XXX  VALUE '000'.                    01530001
015400         10  DAY2        PIC XXX  VALUE '112'.                    01540001
015500         10  DAY3        PIC XXX  VALUE '108'.                    01550001
015600         10  DAY4        PIC XXX  VALUE '105'.                    01560001
015700         10  DAY5        PIC XXX  VALUE '104'.                    01570001
015800         10  DAY6        PIC XXX  VALUE '102'.                    01580001
015900         10  DAY7        PIC XXX  VALUE '101'.                    01590001
016000         10  DAY8        PIC XXX  VALUE '101'.                    01600001
016100         10  DAY9        PIC XXX  VALUE '100'.                    01610001
016200         10  DAY10       PIC XXX  VALUE '100'.                    01620001
016300         10  DAY11       PIC XXX  VALUE '099'.                    01630001
016400         10  DAY12       PIC XXX  VALUE '099'.                    01640001
016500         10  DAY13       PIC XXX  VALUE '099'.                    01650001
016600         10  DAY14       PIC XXX  VALUE '099'.                    01660001
016700         10  DAY15       PIC XXX  VALUE '098'.                    01670001
016800         10  DAY16       PIC XXX  VALUE '097'.                    01680001
016900         10  DAY17       PIC XXX  VALUE '097'.                    01690001
017000         10  DAY18       PIC XXX  VALUE '096'.                    01700001
017100         10  DAY19       PIC XXX  VALUE '095'.                    01710001
017200         10  DAY20       PIC XXX  VALUE '095'.                    01720001
017300         10  DAY21       PIC XXX  VALUE '095'.                    01730001
017400         10  DAY21-OVER  PIC XXX  VALUE '092'.                    01740001
017500     02  DAY-VALUES2 REDEFINES DAY-VALUES OCCURS 22.              01750001
017600         10 DAY-VALUE2   PIC 9V99.                                01760001
017700     EJECT                                                        01770001
017800 LINKAGE SECTION.                                                 01780001
017900                                                                  01790001
018000***************************************************************   01800001
018100*    THIS DATA IS CALCULATED BY THIS PPCAL  SUBROUTINE        *   01810001
018200*    AND PASSED BACK TO THE CALLING PROGRAM                   *   01820001
018300*            RETURN CODE VALUES (IPF-RTC)                     *   01830001
018400*                                                             *   01840001
018500*            IPF-RTC 00-49 = HOW THE BILL WAS PAID            *   01850001
018600*                                                             *   01860001
018700*              00 = PAID NORMAL IPF PAYMENT                   *   01870001
018800*              02 = PAID AS A COST-OUTLIER                    *   01880001
018900*              03 = PRIOR DAYS BILL - VARIABLE PER DIEM       *   01890001
019000*              04 = COMBO OF '02' AND '03'                    *   01900001
019100*              60 = DRG NOT FOUND, CODES FIRST TABLE LOOK UP  *   01910001
019200*                                                             *   01920001
019300*                                                             *   01930001
019400*            IPF-RTC 50-99 = WHY THE BILL WAS NOT PAID        *   01940001
019500*              51 = NO PROVIDER SPECIFIC INFO FOUND           *   01950001
019600*              52 = INVALID CBSA# IN PROVIDER FILE            *   01960001
019700*                   OR INVALID WAGE INDEX                     *   01970001
019800*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *   01980001
019900*              54 = BILL-DRG INVALID                              01990001
020000*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *   02000001
020100*                                      OR                     *   02010001
020200*                   DISCHARGE DATE < CBSA EFF START DATE      *   02020001
020300*                                      OR                     *   02030001
020400*                   DISCHARGE DATE > 20060630 START CBSA AND  *   02040001
020500*                 SELECTED PROV EFF DATE < 20060701 START CBSA*   02050001
020600*                   FOR PPS                                   *   02060001
020700*              56 = INVALID LENGTH OF STAY                    *   02070001
020800*              57 = INVALID AGE                               *   02080001
020900*              58 = INVALID PPS FED BLEND INDICATOR           *   02090001
021000*              98 = CANNOT PROCESS BILL OUTSIDE THIS VERSION  *   02100001
021100***************************************************************   02110001
021200*******************************************************           02120001
021300*    PASSED FROM IPDRV                                *           02130001
021400*******************************************************           02140001
021500 01  BILL-INPUT-DATA.                                             02150001
021600     05  BILL-IN-DATA.                                            02160001
021700         10  BILL-NPI-NUMBER.                                     02170001
021800             15  BILL-NPI            PIC X(08).                   02180001
021900             15  BILL-NPI-FILLER     PIC X(02).                   02190001
022000         10  BILL-PROVIDER-NO        PIC X(06).                   02200001
022100         10  BILL-HIC-NO             PIC X(12).                   02210001
022200         10  BILL-DISCHARGE-DATE.                                 02220001
022300             15  BILL-D-CC           PIC 9(02).                   02230001
022400             15  BILL-D-YY           PIC 9(02).                   02240001
022500             15  BILL-D-MM           PIC 9(02).                   02250001
022600             15  BILL-D-DD           PIC 9(02).                   02260001
022700         10  BILL-PATIENT-STATUS     PIC X(02).                   02270001
022800         10  BILL-AGE                PIC 9(03).                   02280001
022900         10  BILL-DRG                PIC 9(03).                   02290001
023000         10  BILL-LOS                PIC 9(05).                   02300001
023100         10  BILL-OUTL-OCCUR-IND     PIC X(01).                   02310001
023200         10  BILL-SRC-OF-ADMISSION   PIC X(01).                   02320001
023300         10  BILL-ECT-NO-OF-UNITS    PIC 9(03).                   02330001
023400         10  BILL-CHARGES-CLAIMED    PIC 9(07)V9(02).             02340001
023500         10  BILL-DIAG-PROC-DATA.                                 02350001
023600             15  BILL-OTHER-DIAG-DATA   OCCURS 25 TIMES.          02360001
023700                 20  BILL-DDXX-1ST     PIC X.                     02370001
023800                 20  FILLER            PIC X(06).                 02380001
023900             15  BILL-OTHER-PROC-DATA PIC X(07)  OCCURS 25 TIMES. 02390001
024000         10  BILL-PRIOR-DAYS         PIC 9(03).                   02400001
024100*******************************************************           02410001
024200*    PASSED AND RETURNED BY IPCAL                     *           02420001
024300*******************************************************           02430001
024400 01  IPF-DATA-VARIABLES.                                          02440001
024500         10  IPF-RTC                 PIC 9(02).                   02450001
024600         10  IPF-MSA-CBSA            PIC X(05).                   02460001
024700         10  IPF-MSA-CODE REDEFINES IPF-MSA-CBSA.                 02470001
024800             15  IPF-MSA             PIC X(04).                   02480001
024900             15  FILLER              PIC X.                       02490001
025000         10  IPF-CBSA-CODE REDEFINES IPF-MSA-CBSA.                02500001
025100             15  IPF-CBSA            PIC X(05).                   02510001
025200         10  IPF-WAGE-INDEX          PIC 9(02)V9(04).             02520001
025300         10  IPF-LABOR-SHARE         PIC 9(01)V9(05).             02530001
025400         10  IPF-NLABOR-SHARE        PIC 9(01)V9(05).             02540001
025500         10  IPF-COLA                PIC 9(01)V9(03).             02550001
025600         10  IPF-STD-FACTOR          PIC 9(01)V9(05).             02560001
025700         10  IPF-COMORB-FACTOR       PIC 9(01)V9(05).             02570001
025800         10  IPF-AGE-ADJ             PIC 9(01)V9(02).             02580001
025900         10  IPF-DRG-FACTOR          PIC 9(01)V9(02).             02590001
026000         10  IPF-GEO-RURAL-ADJ       PIC 9(01)V9(02).             02600001
026100         10  IPF-EMERG-ADJ           PIC 9(01)V9(02).             02610001
026200         10  IPF-TEACH-ADJ           PIC 9(01)V9(02).             02620001
026300         10  IPF-FED-PPS-BLEND-IND   PIC X.                       02630001
026400         10  IPF-CAL-VERSION         PIC X(05).                   02640001
026500         10  IPF-CSTCHG-RATIO        PIC 9(01)V9(03).             02650001
026600         10  FILLER                  PIC X(08).                   02660001
026700                                                                  02670001
026800*******************************************************           02680001
026900*    PASSED AND RETURNED BY IPCAL                     *           02690001
027000*******************************************************           02700001
027100 01  IPF-ADDITIONAL-VARIABLES.                                    02710001
027200     02  IPF-MF-VARIABLES.                                        02720001
027300         10  IPF-100PCT-STOPLOS-AMT      PIC 9(07)V9(02).         02730001
027400         10  IPF-TOT-PAYMENT             PIC 9(07)V9(02).         02740001
027500         10  IPF-FED-PAYMENT             PIC 9(07)V9(02).         02750001
027600         10  IPF-FAC-PAYMENT             PIC 9(07)V9(02).         02760001
027700         10  IPF-ECT-PAYMENT             PIC 9(07)V9(02).         02770001
027800         10  IPF-OUTLIER-PAYMENT         PIC 9(07)V9(02).         02780001
027900         10  IPF-OUTL-COST               PIC 9(07)V9(02).         02790001
028000         10  IPF-OUTL-ADJ-COST           PIC 9(07)V9(02).         02800001
028100         10  IPF-OUTL-PER-DIEM-AMT       PIC 9(07)V9(02).         02810001
028200         10  IPF-OUTL-THRES-AMT          PIC 9(07)V9(02).         02820001
028300         10  IPF-OUTL-THRES-ADJ-AMT      PIC 9(07)V9(02).         02830001
028400         10  IPF-ADJUSTED-PER-DIEM-AMT   PIC 9(07)V9(02).         02840001
028500         10  IPF-WAGE-ADJ-AMT            PIC 9(07)V9(02).         02850001
028600         10  IPF-LABOR-BASE-AMT          PIC 9(07)V9(05).         02860001
028700         10  IPF-NLABOR-BASE-AMT         PIC 9(07)V9(05).         02870001
028800         10  IPF-OUTL-LABOR-BASE-AMT     PIC 9(07)V9(05).         02880001
028900         10  IPF-OUTL-NLABOR-BASE-AMT    PIC 9(07)V9(05).         02890001
029000         10  IPF-BUDGNUT-RATE-AMT        PIC 9(05)V9(02).         02900001
029100         10  IPF-ECT-RATE-AMT            PIC 9(05)V9(02).         02910001
029200         10  IPF-TEACH-PAYMENT           PIC 9(07)V9(02).         02920001
029300         10  FILLER                      PIC X(01).               02930001
029400      02 IPF-PC-VARIABLES.                                        02940001
029500         10  IPF-PC-DATA                 PIC X(44).               02950001
029600                                                                  02960001
029700 01  PRICER-OPT-VERS-SW.                                          02970001
029800     02  PRICER-OPTION-SW          PIC X(01).                     02980001
029900         88  VARIABLES                  VALUE 'S'.                02990001
030000         88  PROV-RECORD-PASSED         VALUE 'P'.                03000001
030100         88  ALL-TABLES-PASSED          VALUE 'B'.                03010001
030200         88  PC-PRICER                  VALUE 'C'.                03020001
030300     02  IPF-VERSIONS.                                            03030001
030400         10  IPDRV-VERSION         PIC X(05).                     03040001
030500                                                                  03050001
030600**************************************************************    03060001
030700*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BACK FROM *    03070001
030800*      THE IPCAL056 PROGRAM FOR PROCESSING                   *    03080001
030900**************************************************************    03090001
031000 01  PROV-NEW-HOLD.                                               03100001
031100     02  PROV-NEWREC-HOLD1.                                       03110001
031200         05  P-NEW-NPI10.                                         03120001
031300             10  P-NEW-NPI8             PIC X(08).                03130001
031400             10  P-NEW-NPI-FILLER       PIC X(02).                03140001
031500         05  P-NEW-PROVIDER-NO.                                   03150001
031600             88  P-NEW-DSH-ADJ-PROVIDERS                          03160001
031700                             VALUE '180049' '190044' '190144'     03170001
031800                                   '190191' '330047' '340085'     03180001
031900                                   '370016' '370149' '420043'.    03190001
032000             10  P-NEW-STATE            PIC 9(02).                03200001
032100             10  FILLER                 PIC X(04).                03210001
032200         05  P-NEW-DATE-DATA.                                     03220001
032300             10  P-NEW-EFF-DATE.                                  03230001
032400                 15  P-NEW-EFF-DT-CC    PIC 9(02).                03240001
032500                 15  P-NEW-EFF-DT-YY    PIC 9(02).                03250001
032600                 15  P-NEW-EFF-DT-MM    PIC 9(02).                03260001
032700                 15  P-NEW-EFF-DT-DD    PIC 9(02).                03270001
032800             10  P-NEW-FY-BEGIN-DATE.                             03280001
032900                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).                03290001
033000                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).                03300001
033100                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).                03310001
033200                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).                03320001
033300             10  P-NEW-REPORT-DATE.                               03330001
033400                 15  P-NEW-REPORT-DT-CC PIC 9(02).                03340001
033500                 15  P-NEW-REPORT-DT-YY PIC 9(02).                03350001
033600                 15  P-NEW-REPORT-DT-MM PIC 9(02).                03360001
033700                 15  P-NEW-REPORT-DT-DD PIC 9(02).                03370001
033800             10  P-NEW-TERMINATION-DATE.                          03380001
033900                 15  P-NEW-TERM-DT-CC   PIC 9(02).                03390001
034000                 15  P-NEW-TERM-DT-YY   PIC 9(02).                03400001
034100                 15  P-NEW-TERM-DT-MM   PIC 9(02).                03410001
034200                 15  P-NEW-TERM-DT-DD   PIC 9(02).                03420001
034300         05  P-NEW-WAIVER-CODE          PIC X(01).                03430001
034400             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              03440001
034500         05  P-NEW-INTER-NO             PIC 9(05).                03450001
034600         05  P-NEW-PROVIDER-TYPE        PIC X(02).                03460001
034700             88  P-N-SOLE-COMMUNITY-PROV    VALUE '01' '11'.      03470001
034800             88  P-N-REFERRAL-CENTER        VALUE '07' '11'       03480001
034900                                                  '15' '17'       03490001
035000                                                  '22'.           03500001
035100             88  P-N-INDIAN-HEALTH-SERVICE  VALUE '08'.           03510001
035200             88  P-N-REDESIGNATED-RURAL-YR1 VALUE '09'.           03520001
035300             88  P-N-REDESIGNATED-RURAL-YR2 VALUE '10'.           03530001
035400             88  P-N-SOLE-COM-REF-CENT      VALUE '11'.           03540001
035500             88  P-N-MDH-REBASED-FY90       VALUE '14' '15'.      03550001
035600             88  P-N-MDH-RRC-REBASED-FY90   VALUE '15'.           03560001
035700             88  P-N-SCH-REBASED-FY90       VALUE '16' '17'.      03570001
035800             88  P-N-SCH-RRC-REBASED-FY90   VALUE '17'.           03580001
035900             88  P-N-MEDICAL-ASSIST-FACIL   VALUE '18'.           03590001
036000             88  P-N-EACH                   VALUE '21' '22'.      03600001
036100             88  P-N-EACH-REFERRAL-CENTER   VALUE '22'.           03610001
036200             88  P-N-NHCMQ-II-SNF           VALUE '32'.           03620001
036300             88  P-N-NHCMQ-III-SNF          VALUE '33'.           03630001
036400         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).                03640001
036500             88  P-N-NEW-ENGLAND            VALUE  1.             03650001
036600             88  P-N-MIDDLE-ATLANTIC        VALUE  2.             03660001
036700             88  P-N-SOUTH-ATLANTIC         VALUE  3.             03670001
036800             88  P-N-EAST-NORTH-CENTRAL     VALUE  4.             03680001
036900             88  P-N-EAST-SOUTH-CENTRAL     VALUE  5.             03690001
037000             88  P-N-WEST-NORTH-CENTRAL     VALUE  6.             03700001
037100             88  P-N-WEST-SOUTH-CENTRAL     VALUE  7.             03710001
037200             88  P-N-MOUNTAIN               VALUE  8.             03720001
037300             88  P-N-PACIFIC                VALUE  9.             03730001
037400         05  P-NEW-CURRENT-DIV   REDEFINES                        03740001
037500                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).         03750001
037600             88  P-N-VALID-CENSUS-DIV    VALUE 1 THRU 9.          03760001
037700         05  P-NEW-MSA-DATA.                                      03770001
037800             10  P-NEW-CHG-CODE-INDEX       PIC X.                03780001
037900             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 03790001
038000             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   03800001
038100                             P-NEW-GEO-LOC-MSAX  PIC 9(04).       03810001
038200             10  P-NEW-GEO REDEFINES                              03820001
038300                                 P-NEW-GEO-LOC-MSAX.              03830001
038400                 15  P-NEW-GEO-RURAL-1ST.                         03840001
038500                     20  P-NEW-GEO-RURAL  PIC XX.                 03850001
038600                         88  P-NEW-GEO-MSAX-RURAL VALUE '  '.     03860001
038700                 15  P-NEW-GEO-RURAL-2ND        PIC XX.           03870001
038800             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 03880001
038900             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 03890001
039000             10  P-NEW-STAND-AMT-LOC-MSA9                         03900001
039100       REDEFINES P-NEW-STAND-AMT-LOC-MSA.                         03910001
039200                 15  P-NEW-RURAL-1ST.                             03920001
039300                     20  P-NEW-STAND-RURAL  PIC XX.               03930001
039400                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    03940001
039500                 15  P-NEW-RURAL-2ND        PIC XX.               03950001
039600         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                    03960001
039700                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           03970001
039800                 88  P-NEW-SCH-YR82       VALUE   '82'.           03980001
039900                 88  P-NEW-SCH-YR87       VALUE   '87'.           03990001
040000         05  P-NEW-LUGAR                    PIC X.                04000001
040100         05  P-NEW-TEMP-RELIEF-IND          PIC X.                04010001
040200         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                04020001
040300         05  FILLER                         PIC X(05).            04030001
040400     02  PROV-NEWREC-HOLD2.                                       04040001
040500         05  P-NEW-VARIABLES.                                     04050001
040600             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).        04060001
040700             10  P-NEW-COLA              PIC  9(01)V9(03).        04070001
040800             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).        04080001
040900             10  P-NEW-BED-SIZE          PIC  9(05).              04090001
041000             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).        04100001
041100             10  P-NEW-CMI               PIC  9(01)V9(04).        04110001
041200             10  P-NEW-SSI-RATIO         PIC  V9(04).             04120001
041300             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).             04130001
041400             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).              04140001
041500             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).        04150001
041600             10  P-NEW-DSH-PERCENT       PIC  V9(04).             04160001
041700             10  P-NEW-FYE-DATE          PIC  X(08).              04170001
041800         05  P-NEW-CBSA-DATA.                                     04180001
041900             10  P-NEW-CBSA-SPEC-PAY-IND   PIC X.                 04190001
042000             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.                 04200001
042100             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.  04210001
042200             10  P-NEW-CBSA-GEO-LOCX REDEFINES                    04220001
042300                 P-NEW-CBSA-GEO-LOC.                              04230001
042400                 15  P-NEW-CBSA-GEO-RURAL-1ST.                    04240001
042500                     20  P-NEW-CBSA-GEO-RURAL  PIC XXX.           04250001
042600                         88  P-NEW-CBSA-GEO-RURAL-CHECK           04260001
042700                             VALUE '   '.                         04270001
042800                 15  P-NEW-CBSA-GEO-RURAL-2ND PIC XX.             04280001
042900             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.  04290001
043000             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.  04300001
043100             10  P-NEW-CBSA-SPEC-WI        PIC 9(02)V9(04).       04310001
043200             10  P-NEW-CBSA-SPEC-WI-N  REDEFINES                  04320001
043300                 P-NEW-CBSA-SPEC-WI        PIC 9(06).             04330001
043400     02  PROV-NEWREC-HOLD3.                                       04340001
043500         05  P-NEW-PASS-AMT-DATA.                                 04350001
043600             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.          04360001
043700             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.          04370001
043800             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.          04380001
043900             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          04390001
044000         05  P-NEW-CAPI-DATA.                                     04400001
044100             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 04410001
044200             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          04420001
044300             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          04430001
044400             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        04440001
044500             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             04450001
044600             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 04460001
044700             15  P-NEW-CAPI-IME            PIC 9V9999.            04470001
044800             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          04480001
044900             15  P-VAL-BASED-PURCH-SCORE    PIC 9V999.            04490001
045000         05  FILLER                         PIC X(18).            04500001
045100******************************************************************04510001
045200                                                                  04520001
045300 01  WAGE-INDEX-RECORD.                                           04530001
045400     05  W-CBSA              PIC 9(5).                            04540001
045500     05  W-SIZE              PIC X(01).                           04550001
045600         88  LARGE-URBAN       VALUE 'L'.                         04560001
045700         88  OTHER-URBAN       VALUE 'O'.                         04570001
045800         88  ALL-RURAL         VALUE 'R'.                         04580001
045900     05  W-CBSA-EFF-DATE     PIC 9(8).                            04590001
046000     05  FILLER              PIC X.                               04600001
046100     05  W-CBSA-WAGE-INDEX   PIC S9(02)V9(04).                    04610001
046200     05  FILLER              PIC S9(02)V9(04).                    04620001
046300     EJECT                                                        04630001
046400 PROCEDURE DIVISION  USING BILL-INPUT-DATA                        04640001
046500                           IPF-DATA-VARIABLES                     04650001
046600                           IPF-ADDITIONAL-VARIABLES               04660001
046700                           PRICER-OPT-VERS-SW                     04670001
046800                           PROV-NEW-HOLD                          04680001
046900                           WAGE-INDEX-RECORD.                     04690001
047000                                                                  04700001
047100***************************************************************   04710001
047200*    PROCESSING:                                              *   04720001
047300*        A. WILL PROCESS CASES BASED ON DISCHARGE DATE        *   04730001
047400*        B. INITIALIZE IPCAL  HOLD VARIABLES.                 *   04740001
047500*        C. EDIT THE DATA PASSED FROM THE BILL BEFORE         *   04750001
047600*           ATTEMPTING TO CALCULATE IPF. IF THIS BILL         *   04760001
047700*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *   04770001
047800*           GOBACK.                                           *   04780001
047900*        D. ASSEMBLE PRICING COMPONENTS.                      *   04790001
048000*        E. CALCULATE THE PRICE.                              *   04800001
048100***************************************************************   04810001
048200                                                                  04820001
048300     PERFORM 0200-MAINLINE-CONTROL THRU 0200-EXIT.                04830001
048400                                                                  04840001
048500     MOVE CAL-VERSION  TO  IPF-CAL-VERSION.                       04850001
048600                                                                  04860001
048700     GOBACK.                                                      04870001
048800                                                                  04880001
048900 0200-MAINLINE-CONTROL.                                           04890001
049000                                                                  04900001
049100     PERFORM 1000-EDIT-THE-BILL-INFO.                             04910001
049200                                                                  04920001
049300     IF  IPF-RTC = 00                                             04930001
049400         PERFORM 2000-ASSEMBLE-PPS-VARIABLES THRU                 04940001
049500                 2000-EXIT                                        04950001
049600         PERFORM 3000-CALC-PAYMENT THRU                           04960001
049700                 3000-EXIT.                                       04970001
049800                                                                  04980001
049900 0200-EXIT.   EXIT.                                               04990001
050000                                                                  05000001
050100 1000-EDIT-THE-BILL-INFO.                                         05010001
050200***************************************************************   05020001
050300*    BILL DATA EDITS IF ANY FAIL SET IPF-RTC                  *   05030001
050400*    AND DO NOT ATTEMPT TO PRICE.                             *   05040001
050500***************************************************************   05050001
050600     MOVE SPACES TO WK-COMORBIDITY-DATA.                          05060001
050700                                                                  05070001
050800     IF  IPF-RTC = 00                                             05080001
050900         IF  P-NEW-WAIVER-STATE                                   05090001
051000             MOVE 53 TO IPF-RTC.                                  05100001
051100*-------------------------------------------------------------*   05110001
051200*    FOR FY2020, REMOVED LIST OF INVALID DRG CODES.           *   05120001
051300*    HOWEVER, A DRG IS A REQUIRED FIELD AND MUST HAVE A VALUE *   05130001
051400*-------------------------------------------------------------*   05140001
051500     IF  IPF-RTC = 00                                             05150001
051600         IF  BILL-DRG = ZEROES OR SPACES                          05160001
051700             MOVE 54 TO IPF-RTC.                                  05170001
051800                                                                  05180001
051900     IF IPF-RTC = 00                                              05190001
052000        IF  ((BILL-DISCHARGE-DATE < P-NEW-EFF-DATE) OR            05200001
052100             (BILL-DISCHARGE-DATE < W-CBSA-EFF-DATE))             05210001
052200              MOVE 55 TO IPF-RTC.                                 05220001
052300                                                                  05230001
052400     IF IPF-RTC = 00                                              05240001
052500         IF  BILL-LOS NOT NUMERIC OR                              05250001
052600             BILL-LOS = ZERO                                      05260001
052700             MOVE 56 TO IPF-RTC.                                  05270001
052800                                                                  05280001
052900     IF IPF-RTC = 00                                              05290001
053000         IF  BILL-AGE NOT NUMERIC OR                              05300001
053100             BILL-AGE = ZERO                                      05310001
053200             MOVE 57 TO IPF-RTC.                                  05320001
053300                                                                  05330001
053400 2000-ASSEMBLE-PPS-VARIABLES.                                     05340001
053500***************************************************************   05350001
053600*    THE APPROPRIATE SET OF THESE IPF VARIABLES ARE SELECTED  *   05360001
053700*    DEPENDING ON THE BILL DISCHARGE DATE AND EFFECTIVE DATE  *   05370001
053800*    OF THAT VARIABLE.                                        *   05380001
053900*    3/31/2009 - THE STANDARDIZATION FACTOR WAS USED ONLY ONCE*   05390001
054000*    TO CORRECT WHERE A COMPUTER CODE INCORRECTLY ASSIGNED    *   05400001
054100*    NON-TEACHING STATUS TO MOST TEACHING FACILITIES.         *   05410001
054200*    IT HAS BEEN COMMENTED OUT AS IT IS NO LONGER NEEDED.     *   05420001
054300***************************************************************   05430001
054400     MOVE ALL '0'  TO IPF-MF-VARIABLES.                           05440001
054500                                                                  05450001
054600     IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'                  05460001
054700        MOVE 0798.55  TO IPF-BUDGNUT-RATE-AMT                     05470001
054800        MOVE 0343.79  TO IPF-ECT-RATE-AMT                         05480001
054900     ELSE                                                         05490001
055000        MOVE 0782.85  TO IPF-BUDGNUT-RATE-AMT                     05500001
055100        MOVE 0337.03  TO IPF-ECT-RATE-AMT                         05510001
055200     END-IF.                                                      05520001
055300                                                                  05530001
055400     MOVE 14960.00 TO IPF-OUTL-THRES-AMT.                         05540001
055500                                                                  05550001
055600     MOVE 0.76900  TO IPF-LABOR-SHARE.                            05560001
055700     MOVE 0.23100  TO IPF-NLABOR-SHARE.                           05570001
055800                                                                  05580001
055900     MOVE ZEROES   TO WK-FED-PORTION                              05590001
056000                      WK-TEACH-PORTION.                           05600001
056100                                                                  05610001
056200     IF P-NEW-STATE = 02 OR 12                                    05620001
056300         MOVE P-NEW-COLA TO IPF-COLA                              05630001
056400     ELSE                                                         05640001
056500         MOVE 1.000 TO IPF-COLA.                                  05650001
056600                                                                  05660001
056700***************************************************************   05670001
056800***  GET THE DRG ADJUSTMENT FACTORES OR FIRST CODES               05680001
056900***************************************************************   05690001
057000                                                                  05700001
057100     PERFORM 2600-GET-DRG-FACTORS THRU 2600-EXIT.                 05710001
057200                                                                  05720001
057300     IF IPF-RTC = '60'                                            05730001
057400         MOVE '00' TO IPF-RTC                                     05740001
057500         PERFORM 2700-GET-FIRST-CODES THRU 2700-EXIT.             05750001
057600                                                                  05760001
057700*******************************************************           05770001
057800***  GET THE COMORBIDITY FACTORS                                  05780001
057900***************************************************************   05790001
058000                                                                  05800001
058100     PERFORM 3300-GET-COMORBIDITY THRU 3300-EXIT.                 05810001
058200                                                                  05820001
058300***************************************************************   05830001
058400***  GET THE WAGE-INDEX                                           05840001
058500***************************************************************   05850001
058600                                                                  05860001
058700     MOVE W-CBSA-WAGE-INDEX TO IPF-WAGE-INDEX.                    05870001
058800                                                                  05880001
058900***************************************************************   05890001
059000***  GET THE AGE ADJUSTMENT                                       05900001
059100***************************************************************   05910001
059200                                                                  05920001
059300     IF BILL-AGE < 45                                             05930001
059400        MOVE 1.00 TO IPF-AGE-ADJ                                  05940001
059500        GO TO 2000-SKIP.                                          05950001
059600                                                                  05960001
059700     IF BILL-AGE < 50                                             05970001
059800        MOVE 1.01 TO IPF-AGE-ADJ                                  05980001
059900        GO TO 2000-SKIP.                                          05990001
060000                                                                  06000001
060100     IF BILL-AGE < 55                                             06010001
060200        MOVE 1.02 TO IPF-AGE-ADJ                                  06020001
060300        GO TO 2000-SKIP.                                          06030001
060400                                                                  06040001
060500     IF BILL-AGE < 60                                             06050001
060600        MOVE 1.04 TO IPF-AGE-ADJ                                  06060001
060700        GO TO 2000-SKIP.                                          06070001
060800                                                                  06080001
060900     IF BILL-AGE < 65                                             06090001
061000        MOVE 1.07 TO IPF-AGE-ADJ                                  06100001
061100        GO TO 2000-SKIP.                                          06110001
061200                                                                  06120001
061300     IF BILL-AGE < 70                                             06130001
061400        MOVE 1.10 TO IPF-AGE-ADJ                                  06140001
061500        GO TO 2000-SKIP.                                          06150001
061600                                                                  06160001
061700     IF BILL-AGE < 75                                             06170001
061800        MOVE 1.13 TO IPF-AGE-ADJ                                  06180001
061900        GO TO 2000-SKIP.                                          06190001
062000                                                                  06200001
062100     IF BILL-AGE < 80                                             06210001
062200        MOVE 1.15 TO IPF-AGE-ADJ                                  06220001
062300        GO TO 2000-SKIP.                                          06230001
062400                                                                  06240001
062500     MOVE 1.17 TO IPF-AGE-ADJ.                                    06250001
062600                                                                  06260001
062700 2000-SKIP.                                                       06270001
062800                                                                  06280001
062900***************************************************************   06290001
063000***  GET THE TEACHING ADJUSTMENT                                  06300001
063100***************************************************************   06310001
063200                                                                  06320001
063300     IF P-NEW-INTERN-RATIO NUMERIC                                06330001
063400        COMPUTE IPF-TEACH-ADJ ROUNDED =                           06340001
063500              ((1 + P-NEW-INTERN-RATIO) ** 0.5150)                06350001
063600     ELSE                                                         06360001
063700        MOVE 1.00 TO IPF-TEACH-ADJ.                               06370001
063800                                                                  06380001
063900***************************************************************   06390001
064000***  GET THE RURAL ADJUSTMENT                                     06400001
064100***************************************************************   06410001
064200                                                                  06420001
064300     PERFORM 2100-CHECK-RURAL-ADJ                                 06430001
064400        THRU 2100-EXIT.                                           06440001
064500                                                                  06450001
064600***************************************************************   06460001
064700***  GET THE EMERGENCY ADJUSTMENT                                 06470001
064800***************************************************************   06480001
064900                                                                  06490001
065000     IF P-NEW-TEMP-RELIEF-IND = 'Y'                               06500001
065100        MOVE 1.31 TO IPF-EMERG-ADJ                                06510001
065200                     DAY-VALUE2 (1)                               06520001
065300     ELSE                                                         06530001
065400        MOVE 1.19 TO IPF-EMERG-ADJ                                06540001
065500                     DAY-VALUE2 (1).                              06550001
065600                                                                  06560001
065700***  CHECK FOR FACILITY W/O FULL SERVICE FROM CLAIM               06570001
065800     IF BILL-SRC-OF-ADMISSION = 'D'                               06580001
065900        MOVE 1.19 TO IPF-EMERG-ADJ                                06590001
066000                     DAY-VALUE2 (1).                              06600001
066100                                                                  06610001
066200***************************************************************   06620001
066300***  GET THE ECT ADJUSTED PAYMENT                                 06630001
066400***************************************************************   06640001
066500                                                                  06650001
066600     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            06660001
066700             (((IPF-ECT-RATE-AMT * IPF-LABOR-SHARE) *             06670001
066800                    W-CBSA-WAGE-INDEX)                            06680001
066900                           +                                      06690001
067000              ((IPF-ECT-RATE-AMT * IPF-NLABOR-SHARE) *            06700001
067100                       IPF-COLA)).                                06710001
067200                                                                  06720001
067300     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            06730001
067400             IPF-ECT-PAYMENT * BILL-ECT-NO-OF-UNITS.              06740001
067500                                                                  06750001
067600 2000-EXIT.   EXIT.                                               06760001
067700                                                                  06770001
067800 2100-CHECK-RURAL-ADJ.                                            06780001
067900                                                                  06790001
068000     IF P-NEW-CBSA-GEO-RURAL-CHECK                                06800001
068100        MOVE 1.17 TO IPF-GEO-RURAL-ADJ                            06810001
068200        MOVE 1.17 TO WS-IPF-GEO-RURAL-ADJ                         06820001
068300     ELSE                                                         06830001
068400        MOVE 1.00 TO IPF-GEO-RURAL-ADJ                            06840001
068500        MOVE 1.00 TO WS-IPF-GEO-RURAL-ADJ.                        06850001
068600                                                                  06860001
068700 2100-EXIT.   EXIT.                                               06870001
068800                                                                  06880001
068900 2600-GET-DRG-FACTORS.                                            06890001
069000                                                                  06900001
069100     SET DRGSUB TO 1.                                             06910001
069200     SEARCH TB-DRG-DATA2 VARYING DRGSUB                           06920001
069300         AT END                                                   06930001
069400            MOVE '60' TO IPF-RTC                                  06940001
069500            GO TO 2600-EXIT                                       06950001
069600         WHEN TB-DRG-CODE (DRGSUB) = BILL-DRG                     06960001
069700            MOVE TB-DRG-FACTOR (DRGSUB, 1) TO IPF-DRG-FACTOR.     06970001
069800                                                                  06980001
069900 2600-EXIT.    EXIT.                                              06990001
070000                                                                  07000001
070100 2700-GET-FIRST-CODES.                                            07010001
070200                                                                  07020001
070300     SET FSTSUB TO 1.                                             07030001
070400     SEARCH TB-FST-DATA2 VARYING FSTSUB                           07040001
070500       AT END                                                     07050001
070600          MOVE 1.00 TO IPF-DRG-FACTOR                             07060001
070700          GO TO 2700-EXIT                                         07070001
070800       WHEN  TB-FST-CODE (FSTSUB) = BILL-OTHER-DIAG-DATA(2)       07080001
070900          MOVE TB-FST-FACTOR (FSTSUB, 1) TO IPF-DRG-FACTOR.       07090001
071000                                                                  07100001
071100 2700-EXIT.    EXIT.                                              07110001
071200                                                                  07120001
071300 3000-CALC-PAYMENT.                                               07130001
071400***************************************************************   07140001
071500***  CALCULATE THE WAGE ADJ RATES                                 07150001
071600***************************************************************   07160001
071700                                                                  07170001
071800     COMPUTE IPF-LABOR-BASE-AMT ROUNDED =                         07180001
071900                ((IPF-BUDGNUT-RATE-AMT * IPF-LABOR-SHARE) *       07190001
072000                     W-CBSA-WAGE-INDEX).                          07200001
072100                                                                  07210001
072200     COMPUTE IPF-NLABOR-BASE-AMT ROUNDED =                        07220001
072300                ((IPF-BUDGNUT-RATE-AMT * IPF-NLABOR-SHARE) *      07230001
072400                     IPF-COLA).                                   07240001
072500                                                                  07250001
072600     COMPUTE IPF-WAGE-ADJ-AMT ROUNDED =                           07260001
072700                (IPF-LABOR-BASE-AMT + IPF-NLABOR-BASE-AMT).       07270001
072800                                                                  07280001
072900***************************************************************   07290001
073000***  CALCULATE ADJUSTED PER DIEM AMOUNT W/O TEACH-ADJ             07300001
073100***************************************************************   07310001
073200                                                                  07320001
073300     COMPUTE WK-ADJ-PER-DIEM-STEP2 ROUNDED =                      07330001
073400          (IPF-COMORB-FACTOR *                                    07340001
073500           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         07350001
073600           WS-IPF-GEO-RURAL-ADJ)                                  07360001
073700                         *                                        07370001
073800                IPF-WAGE-ADJ-AMT.                                 07380001
073900                                                                  07390001
074000***************************************************************   07400001
074100***  CALCULATE THE DAY LOS FOR TOTAL PAYMENT W/O  TEACH-ADJ       07410001
074200***************************************************************   07420001
074300                                                                  07430001
074400     MOVE WK-ADJ-PER-DIEM-STEP2 TO IPF-ADJUSTED-PER-DIEM-AMT      07440001
074500                                   WK-PER-DIEM-AMT.               07450001
074600                                                                  07460001
074700     MOVE ZEROES TO DAYS-UPTO-21                                  07470001
074800                    DAYS-OVER-21                                  07480001
074900                    IPF-FED-PAYMENT.                              07490001
075000     MOVE 001    TO SUB                                           07500001
075100                    SUB2.                                         07510001
075200                                                                  07520001
075300     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       07530001
075400     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           07540001
075500                                                                  07550001
075600     IF WK-TOTAL-LOS > 21                                         07560001
075700        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                07570001
075800        MOVE 21 TO DAYS-UPTO-21                                   07580001
075900     ELSE                                                         07590001
076000        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        07600001
076100                                                                  07610001
076200     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            07620001
076300             SUB FROM SUB2 BY 1 UNTIL                             07630001
076400             SUB > DAYS-UPTO-21.                                  07640001
076500                                                                  07650001
076600     IF WK-TOTAL-LOS > 21                                         07660001
076700        IF BILL-LOS > 0                                           07670001
076800           IF DAYS-OVER-21 > BILL-LOS                             07680001
076900              MOVE BILL-LOS  TO DAYS-OVER-21                      07690001
077000           END-IF                                                 07700001
077100        END-IF                                                    07710001
077200        COMPUTE IPF-FED-PAYMENT ROUNDED =                         07720001
077300                IPF-FED-PAYMENT +                                 07730001
077400       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         07740001
077500                         DAY-VALUE2 (22)))                        07750001
077600     END-IF.                                                      07760001
077700                                                                  07770001
077800     MOVE IPF-FED-PAYMENT TO WK-FED-PORTION.                      07780001
077900                                                                  07790001
078000     MOVE ZEROES TO IPF-FED-PAYMENT.                              07800001
078100                                                                  07810001
078200***************************************************************   07820001
078300     IF IPF-TEACH-ADJ = 1.00                                      07830001
078400        MOVE ZEROES TO WK-ADJ-PER-DIEM-STEP1                      07840001
078500                       WK-TEACH-PORTION                           07850001
078600        GO TO 3000-BYPASS-TEACH.                                  07860001
078700                                                                  07870001
078800***************************************************************   07880001
078900***  CALCULATE ADJUSTED PER DIEM AMOUNT WITH TEACHING-ADJ         07890001
079000***************************************************************   07900001
079100                                                                  07910001
079200     COMPUTE WK-ADJ-PER-DIEM-STEP1 ROUNDED =                      07920001
079300          (IPF-COMORB-FACTOR *                                    07930001
079400           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         07940001
079500           IPF-TEACH-ADJ * WS-IPF-GEO-RURAL-ADJ)                  07950001
079600                         *                                        07960001
079700                IPF-WAGE-ADJ-AMT.                                 07970001
079800                                                                  07980001
079900***************************************************************   07990001
080000***  CALCULATE THE ADJUSTED PER DIEM AMOUNT                       08000001
080100***************************************************************   08010001
080200                                                                  08020001
080300     COMPUTE  WK-PER-DIEM-AMT ROUNDED =                           08030001
080400             WK-ADJ-PER-DIEM-STEP1 - WK-ADJ-PER-DIEM-STEP2.       08040001
080500                                                                  08050001
080600     MOVE WK-ADJ-PER-DIEM-STEP1 TO IPF-ADJUSTED-PER-DIEM-AMT.     08060001
080700                                                                  08070001
080800***************************************************************   08080001
080900***  CALCULATE THE DAY LOS FOR TEACH ONLY                         08090001
081000***************************************************************   08100001
081100                                                                  08110001
081200     MOVE ZEROES TO DAYS-UPTO-21                                  08120001
081300                    DAYS-OVER-21                                  08130001
081400                    IPF-FED-PAYMENT.                              08140001
081500                                                                  08150001
081600     MOVE 001    TO SUB                                           08160001
081700                    SUB2.                                         08170001
081800                                                                  08180001
081900     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       08190001
082000     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           08200001
082100                                                                  08210001
082200     IF WK-TOTAL-LOS > 21                                         08220001
082300        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                08230001
082400        MOVE 21 TO DAYS-UPTO-21                                   08240001
082500     ELSE                                                         08250001
082600        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        08260001
082700                                                                  08270001
082800     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            08280001
082900             SUB FROM SUB2 BY 1 UNTIL                             08290001
083000             SUB > DAYS-UPTO-21.                                  08300001
083100                                                                  08310001
083200     IF WK-TOTAL-LOS > 21                                         08320001
083300        IF BILL-LOS > 0                                           08330001
083400           IF DAYS-OVER-21 > BILL-LOS                             08340001
083500              MOVE BILL-LOS  TO DAYS-OVER-21                      08350001
083600           END-IF                                                 08360001
083700        END-IF                                                    08370001
083800        COMPUTE IPF-FED-PAYMENT ROUNDED =                         08380001
083900                IPF-FED-PAYMENT +                                 08390001
084000       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         08400001
084100                         DAY-VALUE2 (22)))                        08410001
084200     END-IF.                                                      08420001
084300                                                                  08430001
084400     MOVE IPF-FED-PAYMENT TO WK-TEACH-PORTION.                    08440001
084500                                                                  08450001
084600     MOVE ZEROES TO IPF-FED-PAYMENT.                              08460001
084700                                                                  08470001
084800***************************************************************   08480001
084900***  ADD FED AND TEACHING INPUT TO OULTLIER                       08490001
085000***************************************************************   08500001
085100 3000-BYPASS-TEACH.                                               08510001
085200                                                                  08520001
085300     COMPUTE IPF-FED-PAYMENT ROUNDED =                            08530001
085400                      WK-FED-PORTION + WK-TEACH-PORTION.          08540001
085500                                                                  08550001
085600***************************************************************   08560001
085700***  CHECK FOR OUTLIER TO BE APPLIED                              08570001
085800***************************************************************   08580001
085900                                                                  08590001
086000     IF ((BILL-PATIENT-STATUS = '30' AND                          08600001
086100          BILL-OUTL-OCCUR-IND  = 'Y')                             08610001
086200                     OR                                           08620001
086300         (BILL-PATIENT-STATUS NOT = '30'))                        08630001
086400          PERFORM 3050-GET-OUTLIER THRU 3050-EXIT.                08640001
086500                                                                  08650001
086600***************************************************************   08660001
086700***  RETURN 100% PPS AMOUNT  FOR STOP LOSS PROVISION              08670001
086800***  NOT BLENDED                                                  08680001
086900***************************************************************   08690001
087000                                                                  08700001
087100      COMPUTE IPF-100PCT-STOPLOS-AMT ROUNDED =                    08710001
087200              WK-FED-PORTION + IPF-OUTLIER-PAYMENT +              08720001
087300              IPF-ECT-PAYMENT + WK-TEACH-PORTION.                 08730001
087400                                                                  08740001
087500     COMPUTE IPF-FED-PAYMENT ROUNDED =                            08750001
087600                WK-FED-PORTION * 1.00                             08760001
087700     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            08770001
087800                IPF-ECT-PAYMENT * 1.00                            08780001
087900     COMPUTE IPF-TEACH-PAYMENT ROUNDED =                          08790001
088000                WK-TEACH-PORTION * 1.00                           08800001
088100     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        08810001
088200                IPF-OUTLIER-PAYMENT * 1.00                        08820001
088300      COMPUTE IPF-FAC-PAYMENT ROUNDED =                           08830001
088400                P-NEW-FAC-SPEC-RATE * .0.                         08840001
088500                                                                  08850001
088600     COMPUTE IPF-TOT-PAYMENT ROUNDED =                            08860001
088700             IPF-FED-PAYMENT + IPF-FAC-PAYMENT +                  08870001
088800             IPF-ECT-PAYMENT + IPF-TEACH-PAYMENT +                08880001
088900             IPF-OUTLIER-PAYMENT.                                 08890001
089000                                                                  08900001
089100     IF IPF-RTC = 00                                              08910001
089200        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      08920001
089300           MOVE 03 TO IPF-RTC.                                    08930001
089400     IF IPF-RTC = 02                                              08940001
089500        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      08950001
089600           MOVE 04 TO IPF-RTC.                                    08960001
089700                                                                  08970001
089800 3000-EXIT.   EXIT.                                               08980001
089900                                                                  08990001
090000************************************                              09000001
090100***  CALCULATE THE OUTLIER PAYMENT                                09010001
090200************************************                              09020001
090300 3050-GET-OUTLIER.                                                09030001
090400                                                                  09040001
090500************************************                              09050001
090600** CALCULATE THE ADJUSTED FIXED                                   09060001
090700**    DOLLAR LOSS THRESHOLD                                       09070001
090800************************************                              09080001
090900                                                                  09090001
091000     COMPUTE IPF-OUTL-LABOR-BASE-AMT ROUNDED =                    09100001
091100                ((IPF-OUTL-THRES-AMT * IPF-LABOR-SHARE) *         09110001
091200                     W-CBSA-WAGE-INDEX).                          09120001
091300                                                                  09130001
091400     COMPUTE IPF-OUTL-NLABOR-BASE-AMT ROUNDED =                   09140001
091500                ((IPF-OUTL-THRES-AMT * IPF-NLABOR-SHARE) *        09150001
091600                     IPF-COLA).                                   09160001
091700                                                                  09170001
091800     COMPUTE IPF-OUTL-THRES-ADJ-AMT ROUNDED =                     09180001
091900           ((IPF-OUTL-LABOR-BASE-AMT +                            09190001
092000             IPF-OUTL-NLABOR-BASE-AMT) *                          09200001
092100             WS-IPF-GEO-RURAL-ADJ *                               09210001
092200             IPF-TEACH-ADJ) +                                     09220001
092300             IPF-FED-PAYMENT +                                    09230001
092400             IPF-ECT-PAYMENT.                                     09240001
092500                                                                  09250001
092600**  NOTE> IPF-FED-PAYMENT CONTAINS NO ECT OR OUTL PAYMENT         09260001
092700**           AT THIS POINT IN THE PROGRAM LOGIC                   09270001
092800                                                                  09280001
092900************************************                              09290001
093000** CALCULATE ELIGIBLE OUTLIER COSTS                               09300001
093100************************************                              09310001
093200                                                                  09320001
093300     MOVE P-NEW-OPER-CSTCHG-RATIO TO IPF-CSTCHG-RATIO.            09330001
093400     COMPUTE IPF-OUTL-COST ROUNDED =                              09340001
093500             (BILL-CHARGES-CLAIMED * P-NEW-OPER-CSTCHG-RATIO).    09350001
093600                                                                  09360001
093700     MOVE '02' TO IPF-RTC.                                        09370001
093800                                                                  09380001
093900     IF IPF-OUTL-COST < IPF-OUTL-THRES-ADJ-AMT                    09390001
094000        MOVE '00' TO IPF-RTC                                      09400001
094100        MOVE ZEROES TO IPF-OUTLIER-PAYMENT                        09410001
094200        GO TO 3050-EXIT.                                          09420001
094300                                                                  09430001
094400     COMPUTE IPF-OUTL-ADJ-COST ROUNDED =                          09440001
094500             (IPF-OUTL-COST - IPF-OUTL-THRES-ADJ-AMT).            09450001
094600                                                                  09460001
094700     COMPUTE IPF-OUTL-PER-DIEM-AMT ROUNDED =                      09470001
094800            (IPF-OUTL-ADJ-COST / BILL-LOS).                       09480001
094900                                                                  09490001
095000     MOVE ZEROES TO DAYS-UPTO-9                                   09500001
095100                    DAYS-OVER-9.                                  09510001
095200                                                                  09520001
095300     IF BILL-LOS > 9                                              09530001
095400        COMPUTE DAYS-OVER-9 = (BILL-LOS - 9)                      09540001
095500        MOVE 9 TO DAYS-UPTO-9                                     09550001
095600     ELSE                                                         09560001
095700        MOVE BILL-LOS TO DAYS-UPTO-9.                             09570001
095800                                                                  09580001
095900     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        09590001
096000            (DAYS-UPTO-9 * (IPF-OUTL-PER-DIEM-AMT * .80)).        09600001
096100                                                                  09610001
096200     IF BILL-LOS > 9                                              09620001
096300        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     09630001
096400                IPF-OUTLIER-PAYMENT +                             09640001
096500       (DAYS-OVER-9 * (IPF-OUTL-PER-DIEM-AMT * .60)).             09650001
096600                                                                  09660001
096700     IF IPF-OUTLIER-PAYMENT = ZEROES                              09670001
096800        MOVE '00' TO IPF-RTC.                                     09680001
096900                                                                  09690001
097000 3050-EXIT.   EXIT.                                               09700001
097100                                                                  09710001
097200 3100-GET-EACH-DAY.                                               09720001
097300                                                                  09730001
097400     COMPUTE IPF-FED-PAYMENT ROUNDED =                            09740001
097500             IPF-FED-PAYMENT + (WK-PER-DIEM-AMT *                 09750001
097600                                  DAY-VALUE2 (SUB)).              09760001
097700                                                                  09770001
097800 3100-EXIT.   EXIT.                                               09780001
097900                                                                  09790001
098000 3300-GET-COMORBIDITY.                                            09800001
098100                                                                  09810001
098200     INITIALIZE SW-CATS.                                          09820001
098300     MOVE BILL-DIAG-PROC-DATA TO WK-COMORBIDITY-DATA.             09830001
098400     MOVE 01.0000 TO HOLDADJ.                                     09840001
098500                                                                  09850001
098600     PERFORM 4000-CAT-SEARCH THRU 4000-EXIT                       09860001
098700       VARYING X1 FROM 2 BY 1 UNTIL X1 > 25                       09870001
098800            OR SW-STOP-CATS = 'Y'.                                09880001
098900                                                                  09890001
099000     MOVE HOLDADJ TO IPF-COMORB-FACTOR.                           09900001
099100                                                                  09910001
099200 3300-EXIT.   EXIT.                                               09920001
099300     EJECT                                                        09930001
099400******************************************************************09940001
099500* EACH CATEGORY CAN ONLY BE HIT ONCE FOR EACH BILL               *09950001
099600******************************************************************09960001
099700 4000-CAT-SEARCH.                                                 09970001
099800                                                                  09980001
099900     IF DDXX (X1) = SPACES                                        09990001
100000         MOVE 'Y'    TO SW-STOP-CATS                              10000001
100100         GO TO 4000-EXIT.                                         10010001
100200                                                                  10020001
100300     PERFORM 4010-CAT1-SEARCH        THRU 4010-EXIT.              10030001
100400     PERFORM 4020-CAT2-SEARCH        THRU 4020-EXIT.              10040001
100500     PERFORM 4030-CAT3-SEARCH        THRU 4030-EXIT.              10050001
100600     PERFORM 4040-CAT4-SEARCH        THRU 4040-EXIT.              10060001
100700     PERFORM 4050-CAT5-SEARCH        THRU 4050-EXIT.              10070001
100800     PERFORM 4060-CAT6-SEARCH        THRU 4060-EXIT.              10080001
100900     PERFORM 4070-CAT7-SEARCH        THRU 4070-EXIT.              10090001
101000     PERFORM 4080-CAT8-SEARCH        THRU 4080-EXIT.              10100001
101100     PERFORM 4090-CAT9-SEARCH        THRU 4090-EXIT.              10110001
101200     PERFORM 4100-CAT10-SEARCH       THRU 4100-EXIT.              10120001
101300     PERFORM 4110-CAT11-SEARCH       THRU 4110-EXIT.              10130001
101400     PERFORM 4120-CAT12-SEARCH       THRU 4120-EXIT.              10140001
101500     PERFORM 4130-CAT13-SEARCH       THRU 4130-EXIT.              10150001
101600     PERFORM 4140-CAT14-SEARCH       THRU 4140-EXIT.              10160001
101700     PERFORM 4150-CAT15-SEARCH       THRU 4150-EXIT.              10170001
101800     PERFORM 4160-CAT16-SEARCH       THRU 4160-EXIT.              10180001
101900     PERFORM 4170-CAT17-SEARCH       THRU 4170-EXIT.              10190001
102000                                                                  10200001
102100 4000-EXIT.                                                       10210001
102200     EXIT.                                                        10220001
102300     EJECT                                                        10230001
102400***************************************************************   10240001
102500* DEVELOPMENTAL DISABILITIES                                  *   10250001
102600***************************************************************   10260001
102700 4010-CAT1-SEARCH.                                                10270001
102800                                                                  10280001
102900     IF SW-CAT1 = 'Y'                                             10290001
103000        GO TO 4010-EXIT.                                          10300001
103100                                                                  10310001
103200     SEARCH ALL CAT1-DATA                                         10320001
103300        AT END                                                    10330001
103400          GO TO 4010-EXIT                                         10340001
103500        WHEN                                                      10350001
103600          CAT1-CODE (IX-CAT1) = DDXX (X1)                         10360001
103700          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.04                10370001
103800          MOVE 'Y' TO SW-CAT1.                                    10380001
103900                                                                  10390001
104000 4010-EXIT.                                                       10400001
104100     EXIT.                                                        10410001
104200     EJECT                                                        10420001
104300***************************************************************   10430001
104400* COAGULATION FACTOR DEFICITS                                 *   10440001
104500***************************************************************   10450001
104600 4020-CAT2-SEARCH.                                                10460001
104700                                                                  10470001
104800     IF SW-CAT2 = 'Y'                                             10480001
104900        GO TO 4020-EXIT.                                          10490001
105000                                                                  10500001
105100     SEARCH ALL CAT2-DATA                                         10510001
105200        AT END                                                    10520001
105300          GO TO 4020-EXIT                                         10530001
105400        WHEN                                                      10540001
105500          CAT2-CODE (IX-CAT2) = DDXX (X1)                         10550001
105600          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                10560001
105700          MOVE 'Y' TO SW-CAT2.                                    10570001
105800                                                                  10580001
105900 4020-EXIT.                                                       10590001
106000     EXIT.                                                        10600001
106100     EJECT                                                        10610001
106200***************************************************************   10620001
106300* TRACHEOSTOMY                                                *   10630001
106400***************************************************************   10640001
106500 4030-CAT3-SEARCH.                                                10650001
106600                                                                  10660001
106700     IF SW-CAT3 = 'Y'                                             10670001
106800        GO TO 4030-EXIT.                                          10680001
106900                                                                  10690001
107000     SEARCH ALL CAT3-DATA                                         10700001
107100        AT END                                                    10710001
107200          GO TO 4030-EXIT                                         10720001
107300        WHEN                                                      10730001
107400          CAT3-CODE (IX-CAT3) = DDXX (X1)                         10740001
107500          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.06                10750001
107600          MOVE 'Y' TO SW-CAT3.                                    10760001
107700                                                                  10770001
107800 4030-EXIT.                                                       10780001
107900     EXIT.                                                        10790001
108000     EJECT                                                        10800001
108100***************************************************************   10810001
108200* RENAL FAILURE, ACUTE                                        *   10820001
108300***************************************************************   10830001
108400 4040-CAT4-SEARCH.                                                10840001
108500                                                                  10850001
108600     IF SW-CAT4 = 'Y'                                             10860001
108700        GO TO 4040-EXIT.                                          10870001
108800                                                                  10880001
108900     SEARCH ALL CAT4-DATA                                         10890001
109000        AT END                                                    10900001
109100          GO TO 4040-EXIT                                         10910001
109200        WHEN                                                      10920001
109300          CAT4-CODE (IX-CAT4) = DDXX (X1)                         10930001
109400          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                10940001
109500          MOVE 'Y' TO SW-CAT4.                                    10950001
109600                                                                  10960001
109700 4040-EXIT.                                                       10970001
109800     EXIT.                                                        10980001
109900     EJECT                                                        10990001
110000***************************************************************   11000001
110100* RENAL FAILURE, CHRONIC     EFFECTIVE 10/01/2005             *   11010001
110200***************************************************************   11020001
110300 4050-CAT5-SEARCH.                                                11030001
110400                                                                  11040001
110500     IF SW-CAT5 = 'Y'                                             11050001
110600        GO TO 4050-EXIT.                                          11060001
110700                                                                  11070001
110800     SEARCH ALL CAT5-DATA                                         11080001
110900        AT END                                                    11090001
111000          GO TO 4050-EXIT                                         11100001
111100        WHEN                                                      11110001
111200          CAT5-CODE (IX-CAT5) = DDXX (X1)                         11120001
111300          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                11130001
111400          MOVE 'Y' TO SW-CAT5.                                    11140001
111500                                                                  11150001
111600 4050-EXIT.                                                       11160001
111700     EXIT.                                                        11170001
111800     EJECT                                                        11180001
111900***************************************************************   11190001
112000* ONCOLOGY TREATMENT - DIAGNOSIS CODES                        *   11200001
112100***************************************************************   11210001
112200 4060-CAT6-SEARCH.                                                11220001
112300                                                                  11230001
112400     IF SW-CAT6 = 'Y'                                             11240001
112500        GO TO 4060-EXIT.                                          11250001
112600                                                                  11260001
112700     SEARCH ALL CAT6-DATA                                         11270001
112800        AT END                                                    11280001
112900          GO TO 4060-EXIT                                         11290001
113000        WHEN                                                      11300001
113100          CAT6-CODE (IX-CAT6) = DDXX (X1)                         11310001
113200          MOVE SPACE TO SW-CAT6P                                  11320001
113300          PERFORM 4065-CAT6P-SEARCH THRU 4065-EXIT                11330001
113400                  VARYING X2 FROM 1 BY 1 UNTIL X2 > 25            11340001
113500                  OR SW-CAT6P = 'Y'.                              11350001
113600                                                                  11360001
113700 4060-EXIT.                                                       11370001
113800     EXIT.                                                        11380001
113900     EJECT                                                        11390001
114000***************************************************************   11400001
114100* ONCOLOGY TREATMENT - PROCEDURE CODES                        *   11410001
114200***************************************************************   11420001
114300 4065-CAT6P-SEARCH.                                               11430001
114400                                                                  11440001
114500     SEARCH ALL CAT6P-DATA                                        11450001
114600        AT END                                                    11460001
114700          GO TO 4065-EXIT                                         11470001
114800        WHEN                                                      11480001
114900          CAT6P-CODE (IX-CAT6P) = SRGX (X2)                       11490001
115000          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                11500001
115100          MOVE 'Y' TO SW-CAT6                                     11510001
115200          MOVE 'Y' TO SW-CAT6P.                                   11520001
115300                                                                  11530001
115400 4065-EXIT.                                                       11540001
115500     EXIT.                                                        11550001
115600     EJECT                                                        11560001
115700***************************************************************   11570001
115800* UNCONTROLLED DIABETES-MELLITUS W OR WO COMPLICATIONS        *   11580001
115900***************************************************************   11590001
116000 4070-CAT7-SEARCH.                                                11600001
116100                                                                  11610001
116200     IF SW-CAT7 = 'Y'                                             11620001
116300        GO TO 4070-EXIT.                                          11630001
116400                                                                  11640001
116500     SEARCH ALL CAT7-DATA                                         11650001
116600        AT END                                                    11660001
116700          GO TO 4070-EXIT                                         11670001
116800        WHEN                                                      11680001
116900          CAT7-CODE (IX-CAT7) = DDXX (X1)                         11690001
117000          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.05                11700001
117100          MOVE 'Y' TO SW-CAT7.                                    11710001
117200                                                                  11720001
117300 4070-EXIT.                                                       11730001
117400     EXIT.                                                        11740001
117500     EJECT                                                        11750001
117600***************************************************************   11760001
117700* SEVERE PROTEIN CALORTIE MALNUTRITION                        *   11770001
117800***************************************************************   11780001
117900 4080-CAT8-SEARCH.                                                11790001
118000                                                                  11800001
118100     IF SW-CAT8 = 'Y'                                             11810001
118200        GO TO 4080-EXIT.                                          11820001
118300                                                                  11830001
118400     SEARCH ALL CAT8-DATA                                         11840001
118500        AT END                                                    11850001
118600          GO TO 4080-EXIT                                         11860001
118700        WHEN                                                      11870001
118800          CAT8-CODE (IX-CAT8) = DDXX (X1)                         11880001
118900          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                11890001
119000          MOVE 'Y' TO SW-CAT8.                                    11900001
119100                                                                  11910001
119200 4080-EXIT.                                                       11920001
119300     EXIT.                                                        11930001
119400     EJECT                                                        11940001
119500***************************************************************   11950001
119600* EATING AND CONDUCT DISORDERS                                *   11960001
119700***************************************************************   11970001
119800 4090-CAT9-SEARCH.                                                11980001
119900                                                                  11990001
120000     IF SW-CAT9 = 'Y'                                             12000001
120100        GO TO 4090-EXIT.                                          12010001
120200                                                                  12020001
120300     SEARCH ALL CAT9-DATA                                         12030001
120400        AT END                                                    12040001
120500          GO TO 4090-EXIT                                         12050001
120600        WHEN                                                      12060001
120700          CAT9-CODE (IX-CAT9) = DDXX (X1)                         12070001
120800          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                12080001
120900          MOVE 'Y' TO SW-CAT9.                                    12090001
121000                                                                  12100001
121100 4090-EXIT.                                                       12110001
121200     EXIT.                                                        12120001
121300     EJECT                                                        12130001
121400***************************************************************   12140001
121500* INFECTIOUS DISEASE                                          *   12150001
121600***************************************************************   12160001
121700 4100-CAT10-SEARCH.                                               12170001
121800                                                                  12180001
121900     IF SW-CAT10 = 'Y'                                            12190001
122000        GO TO 4100-EXIT.                                          12200001
122100                                                                  12210001
122200     SEARCH ALL CAT10-DATA                                        12220001
122300        AT END                                                    12230001
122400          GO TO 4100-EXIT                                         12240001
122500        WHEN                                                      12250001
122600          CAT10-CODE (IX-CAT10) = DDXX (X1)                       12260001
122700          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                12270001
122800          MOVE 'Y' TO SW-CAT10.                                   12280001
122900                                                                  12290001
123000 4100-EXIT.                                                       12300001
123100     EXIT.                                                        12310001
123200     EJECT                                                        12320001
123300***************************************************************   12330001
123400* DRUG AND/OR ALCOHOL INDUCED MENTAL DISORDERS                *   12340001
123500***************************************************************   12350001
123600 4110-CAT11-SEARCH.                                               12360001
123700                                                                  12370001
123800     IF SW-CAT11 = 'Y'                                            12380001
123900        GO TO 4110-EXIT.                                          12390001
124000                                                                  12400001
124100     SEARCH ALL CAT11-DATA                                        12410001
124200        AT END                                                    12420001
124300          GO TO 4110-EXIT                                         12430001
124400        WHEN                                                      12440001
124500          CAT11-CODE (IX-CAT11) = DDXX (X1)                       12450001
124600          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.03                12460001
124700          MOVE 'Y' TO SW-CAT11.                                   12470001
124800                                                                  12480001
124900 4110-EXIT.                                                       12490001
125000     EXIT.                                                        12500001
125100     EJECT                                                        12510001
125200***************************************************************   12520001
125300* CARDIAC CONDITIONS                                          *   12530001
125400***************************************************************   12540001
125500 4120-CAT12-SEARCH.                                               12550001
125600                                                                  12560001
125700     IF SW-CAT12 = 'Y'                                            12570001
125800        GO TO 4120-EXIT.                                          12580001
125900                                                                  12590001
126000     SEARCH ALL CAT12-DATA                                        12600001
126100        AT END                                                    12610001
126200          GO TO 4120-EXIT                                         12620001
126300        WHEN                                                      12630001
126400          CAT12-CODE (IX-CAT12) = DDXX (X1)                       12640001
126500          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                12650001
126600          MOVE 'Y' TO SW-CAT12.                                   12660001
126700                                                                  12670001
126800 4120-EXIT.                                                       12680001
126900     EXIT.                                                        12690001
127000     EJECT                                                        12700001
127100***************************************************************   12710001
127200* GANGRENE                                                    *   12720001
127300***************************************************************   12730001
127400 4130-CAT13-SEARCH.                                               12740001
127500                                                                  12750001
127600     IF SW-CAT13 = 'Y'                                            12760001
127700        GO TO 4130-EXIT.                                          12770001
127800                                                                  12780001
127900     SEARCH ALL CAT13-DATA                                        12790001
128000        AT END                                                    12800001
128100          GO TO 4130-EXIT                                         12810001
128200        WHEN                                                      12820001
128300          CAT13-CODE (IX-CAT13) = DDXX (X1)                       12830001
128400          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.10                12840001
128500          MOVE 'Y' TO SW-CAT13.                                   12850001
128600                                                                  12860001
128700 4130-EXIT.                                                       12870001
128800     EXIT.                                                        12880001
128900     EJECT                                                        12890001
129000***************************************************************   12900001
129100* CHRONIC OBSTRUCTIVE PULMONARY DISEASE - EFFECTIVE 10/01/2005*   12910001
129200***************************************************************   12920001
129300 4140-CAT14-SEARCH.                                               12930001
129400                                                                  12940001
129500     IF SW-CAT14 = 'Y'                                            12950001
129600        GO TO 4140-EXIT.                                          12960001
129700                                                                  12970001
129800*-------------------------------------------------------------*   12980001
129900* FOR COVID-19, VALID ONLY ON OR AFTER 20200401               *   12990001
130000     IF DDXX (X1) = 'U071'                                        13000001
130100        IF BILL-DISCHARGE-DATE < 20200401                         13010001
130200         GO TO 4140-EXIT.                                         13020001
130300*-------------------------------------------------------------*   13030001
130400                                                                  13040001
130500     SEARCH ALL CAT14-DATA                                        13050001
130600        AT END                                                    13060001
130700          GO TO 4140-EXIT                                         13070001
130800        WHEN                                                      13080001
130900          CAT14-CODE (IX-CAT14) = DDXX (X1)                       13090001
131000          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                13100001
131100          MOVE 'Y' TO SW-CAT14.                                   13110001
131200                                                                  13120001
131300 4140-EXIT.                                                       13130001
131400     EXIT.                                                        13140001
131500     EJECT                                                        13150001
131600***************************************************************   13160001
131700* ARTIFICIAL OPENINGS - DIGESTIVE AND URINARY                 *   13170001
131800***************************************************************   13180001
131900 4150-CAT15-SEARCH.                                               13190001
132000                                                                  13200001
132100     IF SW-CAT15 = 'Y'                                            13210001
132200        GO TO 4150-EXIT.                                          13220001
132300                                                                  13230001
132400     SEARCH ALL CAT15-DATA                                        13240001
132500        AT END                                                    13250001
132600          GO TO 4150-EXIT                                         13260001
132700        WHEN                                                      13270001
132800          CAT15-CODE (IX-CAT15) = DDXX (X1)                       13280001
132900          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.08                13290001
133000          MOVE 'Y' TO SW-CAT15.                                   13300001
133100                                                                  13310001
133200 4150-EXIT.                                                       13320001
133300     EXIT.                                                        13330001
133400     EJECT                                                        13340001
133500***************************************************************   13350001
133600* SEVERE MUSCLOSKELETAL AND CONNECTIVE TISSUE                 *   13360001
133700***************************************************************   13370001
133800 4160-CAT16-SEARCH.                                               13380001
133900                                                                  13390001
134000     IF SW-CAT16 = 'Y'                                            13400001
134100        GO TO 4160-EXIT.                                          13410001
134200                                                                  13420001
134300     SEARCH ALL CAT16-DATA                                        13430001
134400        AT END                                                    13440001
134500          GO TO 4160-EXIT                                         13450001
134600        WHEN                                                      13460001
134700          CAT16-CODE (IX-CAT16) = DDXX (X1)                       13470001
134800          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.09                13480001
134900          MOVE 'Y' TO SW-CAT16.                                   13490001
135000                                                                  13500001
135100 4160-EXIT.                                                       13510001
135200     EXIT.                                                        13520001
135300     EJECT                                                        13530001
135400***************************************************************   13540001
135500* POISONING                                                   *   13550001
135600***************************************************************   13560001
135700 4170-CAT17-SEARCH.                                               13570001
135800                                                                  13580001
135900     IF SW-CAT17 = 'Y'                                            13590001
136000        GO TO 4170-EXIT.                                          13600001
136100                                                                  13610001
136200     SEARCH ALL CAT17-DATA                                        13620001
136300        AT END                                                    13630001
136400          GO TO 4170-EXIT                                         13640001
136500        WHEN                                                      13650001
136600          CAT17-CODE (IX-CAT17) = DDXX (X1)                       13660001
136700          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                13670001
136800          MOVE 'Y' TO SW-CAT17.                                   13680001
136900                                                                  13690001
137000 4170-EXIT.                                                       13700001
137100     EXIT.                                                        13710001
137200                                                                  13720001
137300***************************************************************   13730001
137400******       L A S T   S O U R C E   S T A T E M E N T    *****   13740001
137500***************************************************************   13750001
