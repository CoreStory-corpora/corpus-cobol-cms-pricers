000100 IDENTIFICATION DIVISION.                                         00010008
000200 PROGRAM-ID.    IPCAL201.                                         00020008
000300*AUTHOR.        CMS.                                              00030008
000400*REMARKS.       CMS.                                              00040008
000500******************************************************************00050008
000600*  FIRST IPF STARTED 01/01/2005                                  *00060008
000700*  NEW IPF YEAR WILL START OCT 1ST                               *00070008
000800******************************************************************00080008
000900*  THIS RELEASE IS FOR COVID-19 CODE U071 UPDATE                 *00090008
000910*  REPLACED COPY COMORB20 WITH COMORB21 ( U071 CODE ADDED )      *00091008
000920*  UPDATED CAT10 PROCESSING FOR COVID-19 WHERE CODE U071 IS      *00092008
000930*      ONLY VALID FOR DISCHARGE DATE ON OR AFTER 04-01-2020      *00093008
000940******************************************************************00094008
000950 DATE-COMPILED.                                                   00095008
000960 ENVIRONMENT DIVISION.                                            00096008
000970 CONFIGURATION SECTION.                                           00097008
000980 SOURCE-COMPUTER.            IBM-370.                             00098008
000990 OBJECT-COMPUTER.            IBM-370.                             00099008
001000 INPUT-OUTPUT  SECTION.                                           00100008
001100 FILE-CONTROL.                                                    00110008
001200     EJECT                                                        00120008
001300 DATA DIVISION.                                                   00130008
001400 FILE SECTION.                                                    00140008
001500                                                                  00150008
001600 WORKING-STORAGE SECTION.                                         00160008
001700 01  W-STORAGE-REF                  PIC X(40)  VALUE              00170008
001800     'IPCAL201 - W O R K I N G   S T O R A G E'.                  00180008
001900 01  CAL-VERSION             PIC X(05)  VALUE 'C20.1'.            00190008
002000 01  WS-IPF-GEO-RURAL-ADJ    PIC 9(01)V9(03).                     00200008
002100 01  SUB                     PIC 999   VALUE 0.                   00210008
002200 01  SUB2                    PIC 999   VALUE 0.                   00220008
002300 01  DAYS-UPTO-21            PIC 9(05) VALUE 0.                   00230008
002400 01  DAYS-OVER-21            PIC 9(05) VALUE 0.                   00240008
002500 01  DAYS-UPTO-9             PIC 9(05) VALUE 0.                   00250008
002600 01  DAYS-OVER-9             PIC 9(05) VALUE 0.                   00260008
002700 01  X1                      PIC 9(05)  COMP SYNC VALUE 0.        00270008
002800 01  X2                      PIC 9(05)  COMP SYNC VALUE 0.        00280008
002900 01  HOLDADJ                 PIC 9(02)V9(4)  COMP SYNC VALUE 0.   00290008
003000 01  WK-FED-PORTION          PIC 9(07)V9(2)  VALUE 0.             00300008
003100 01  WK-TEACH-PORTION        PIC 9(07)V9(2)  VALUE 0.             00310008
003200 01  WK-PER-DIEM-AMT         PIC 9(07)V9(2)  VALUE 0.             00320008
003300 01  WK-ADJ-PER-DIEM-STEP1   PIC 9(07)V9(2)  VALUE 0.             00330008
003400 01  WK-ADJ-PER-DIEM-STEP2   PIC 9(07)V9(2)  VALUE 0.             00340008
003500 01  WK-TOTAL-LOS            PIC 9(03) VALUE 0.                   00350008
003600 01  SW-CATS.                                                     00360008
003700     05 SW-STOP-CATS         PIC X     VALUE SPACE.               00370008
003800     05 SW-CAT1              PIC X     VALUE SPACE.               00380008
003900     05 SW-CAT2              PIC X     VALUE SPACE.               00390008
004000     05 SW-CAT3              PIC X     VALUE SPACE.               00400008
004100     05 SW-CAT4              PIC X     VALUE SPACE.               00410008
004200     05 SW-CAT5              PIC X     VALUE SPACE.               00420008
004300     05 SW-CAT6              PIC X     VALUE SPACE.               00430008
004400     05 SW-CAT6P             PIC X     VALUE SPACE.               00440008
004500     05 SW-CAT7              PIC X     VALUE SPACE.               00450008
004600     05 SW-CAT8              PIC X     VALUE SPACE.               00460008
004700     05 SW-CAT9              PIC X     VALUE SPACE.               00470008
004800     05 SW-CAT10             PIC X     VALUE SPACE.               00480008
004900     05 SW-CAT11             PIC X     VALUE SPACE.               00490008
005000     05 SW-CAT12             PIC X     VALUE SPACE.               00500008
005100     05 SW-CAT13             PIC X     VALUE SPACE.               00510008
005200     05 SW-CAT14             PIC X     VALUE SPACE.               00520008
005300     05 SW-CAT15             PIC X     VALUE SPACE.               00530008
005400     05 SW-CAT16             PIC X     VALUE SPACE.               00540008
005500     05 SW-CAT17             PIC X     VALUE SPACE.               00550008
005600                                                                  00560008
005700     EJECT                                                        00570008
005800***************************************************************   00580008
005900*    COMORBIDITY TABLES                                       *   00590008
006000***************************************************************   00600008
006100     COPY COMORB21.                                               00610008
006200     EJECT                                                        00620008
006300******************************************************************00630008
006400***    INREC IS A SKEL OF FILE TO BE USED   FOR TESTING ONLY      00640008
006500*          OR IT IS THE CODE PASSED FROM PRICER                   00650008
006600***************************************************************   00660008
006700                                                                  00670008
006800 01  WK-COMORBIDITY-DATA.                                         00680008
006900     05  DDX.                                                     00690008
007000         10  DDXX         OCCURS 25 TIMES.                        00700008
007100             20 WK-DDXX1     PIC X.                               00710008
007200             20 WK-DDXX2     PIC X.                               00720008
007300             20 WK-DDXX3     PIC X.                               00730008
007400             20 WK-DDXX4     PIC X.                               00740008
007500             20 WK-DDXX5     PIC X.                               00750008
007600             20 WK-DDXX6     PIC X.                               00760008
007700             20 WK-DDXX7     PIC X.                               00770008
007800     05  SRG.                                                     00780008
007900         10  SRGX         PIC X(07)  OCCURS 25 TIMES.             00790008
008000                                                                  00800008
008100***************************************************************   00810008
008200* NO DRG TABLE CHANGES FOR V200                               *   00820008
008300***************************************************************   00830008
008400 01  DRG-FACTOR-TABLE.                                            00840008
008500     02  TB-DRG-DATA.                                             00850008
008600         10  FILLER      PIC X(07) VALUE '056 105'.               00860008
008700         10  FILLER      PIC X(07) VALUE '057 105'.               00870008
008800         10  FILLER      PIC X(07) VALUE '080 107'.               00880008
008900         10  FILLER      PIC X(07) VALUE '081 107'.               00890008
009000         10  FILLER      PIC X(07) VALUE '876 122'.               00900008
009100         10  FILLER      PIC X(07) VALUE '880 105'.               00910008
009200         10  FILLER      PIC X(07) VALUE '881 099'.               00920008
009300         10  FILLER      PIC X(07) VALUE '882 102'.               00930008
009400         10  FILLER      PIC X(07) VALUE '883 102'.               00940008
009500         10  FILLER      PIC X(07) VALUE '884 103'.               00950008
009600         10  FILLER      PIC X(07) VALUE '885 100'.               00960008
009700         10  FILLER      PIC X(07) VALUE '886 099'.               00970008
009800         10  FILLER      PIC X(07) VALUE '887 092'.               00980008
009900         10  FILLER      PIC X(07) VALUE '894 097'.               00990008
010000         10  FILLER      PIC X(07) VALUE '895 102'.               01000008
010100         10  FILLER      PIC X(07) VALUE '896 088'.               01010008
010200         10  FILLER      PIC X(07) VALUE '897 088'.               01020008
010300     02  TB-DRG-DATA2 REDEFINES TB-DRG-DATA OCCURS 17             01030008
010400             ASCENDING KEY IS TB-DRG-CODE                         01040008
010500             INDEXED BY DRGSUB.                                   01050008
010600          05  TB-DRG-CODE           PIC XXX.                      01060008
010700          05  TB-DRG-ADJUSTMENTS  OCCURS 1.                       01070008
010800              10  FILLER            PIC X.                        01080008
010900              10  TB-DRG-FACTOR     PIC 9V99.                     01090008
011000                                                                  01100008
011100***************************************************************   01110008
011200* CHANGED VALUE FOR F068 FROM 105 TO 103                      *   01120008
011300***************************************************************   01130008
011400 01  CODE-FIRST-TABLE.                                            01140008
011500     02  TB-FST-DATA.                                             01150008
011600         10  FILLER      PIC X(11) VALUE 'F0150   103'.           01160008
011700         10  FILLER      PIC X(11) VALUE 'F0151   103'.           01170008
011800         10  FILLER      PIC X(11) VALUE 'F0280   103'.           01180008
011900         10  FILLER      PIC X(11) VALUE 'F0281   103'.           01190008
012000         10  FILLER      PIC X(11) VALUE 'F04     103'.           01200008
012100         10  FILLER      PIC X(11) VALUE 'F05     105'.           01210008
012200         10  FILLER      PIC X(11) VALUE 'F060    103'.           01220008
012300         10  FILLER      PIC X(11) VALUE 'F061    103'.           01230008
012400         10  FILLER      PIC X(11) VALUE 'F062    103'.           01240008
012500         10  FILLER      PIC X(11) VALUE 'F0630   103'.           01250008
012600         10  FILLER      PIC X(11) VALUE 'F0631   103'.           01260008
012700         10  FILLER      PIC X(11) VALUE 'F0632   103'.           01270008
012800         10  FILLER      PIC X(11) VALUE 'F0633   103'.           01280008
012900         10  FILLER      PIC X(11) VALUE 'F0634   103'.           01290008
013000         10  FILLER      PIC X(11) VALUE 'F064    103'.           01300008
013100         10  FILLER      PIC X(11) VALUE 'F068    103'.           01310008
013200         10  FILLER      PIC X(11) VALUE 'F4542   102'.           01320008
013300     02  TB-FST-DATA2 REDEFINES TB-FST-DATA OCCURS 17             01330008
013400             ASCENDING KEY IS TB-FST-CODE                         01340008
013500             INDEXED BY FSTSUB.                                   01350008
013600          05  TB-FST-CODE           PIC X(07).                    01360008
013700          05  TB-FST-ADJUSTMENTS  OCCURS 1.                       01370008
013800              10  FILLER            PIC X.                        01380008
013900              10  TB-FST-FACTOR     PIC 9V99.                     01390008
014000                                                                  01400008
014100***************************************************************   01410008
014200 01  DAY-ADJUSTMENTS.                                             01420008
014300     02  DAY-VALUES.                                              01430008
014400         10  DAY1        PIC XXX  VALUE '000'.                    01440008
014500         10  DAY2        PIC XXX  VALUE '112'.                    01450008
014600         10  DAY3        PIC XXX  VALUE '108'.                    01460008
014700         10  DAY4        PIC XXX  VALUE '105'.                    01470008
014800         10  DAY5        PIC XXX  VALUE '104'.                    01480008
014900         10  DAY6        PIC XXX  VALUE '102'.                    01490008
015000         10  DAY7        PIC XXX  VALUE '101'.                    01500008
015100         10  DAY8        PIC XXX  VALUE '101'.                    01510008
015200         10  DAY9        PIC XXX  VALUE '100'.                    01520008
015300         10  DAY10       PIC XXX  VALUE '100'.                    01530008
015400         10  DAY11       PIC XXX  VALUE '099'.                    01540008
015500         10  DAY12       PIC XXX  VALUE '099'.                    01550008
015600         10  DAY13       PIC XXX  VALUE '099'.                    01560008
015700         10  DAY14       PIC XXX  VALUE '099'.                    01570008
015800         10  DAY15       PIC XXX  VALUE '098'.                    01580008
015900         10  DAY16       PIC XXX  VALUE '097'.                    01590008
016000         10  DAY17       PIC XXX  VALUE '097'.                    01600008
016100         10  DAY18       PIC XXX  VALUE '096'.                    01610008
016200         10  DAY19       PIC XXX  VALUE '095'.                    01620008
016300         10  DAY20       PIC XXX  VALUE '095'.                    01630008
016400         10  DAY21       PIC XXX  VALUE '095'.                    01640008
016500         10  DAY21-OVER  PIC XXX  VALUE '092'.                    01650008
016600     02  DAY-VALUES2 REDEFINES DAY-VALUES OCCURS 22.              01660008
016700         10 DAY-VALUE2   PIC 9V99.                                01670008
016800     EJECT                                                        01680008
016900 LINKAGE SECTION.                                                 01690008
017000                                                                  01700008
017100***************************************************************   01710008
017200*    THIS DATA IS CALCULATED BY THIS PPCAL  SUBROUTINE        *   01720008
017300*    AND PASSED BACK TO THE CALLING PROGRAM                   *   01730008
017400*            RETURN CODE VALUES (IPF-RTC)                     *   01740008
017500*                                                             *   01750008
017600*            IPF-RTC 00-49 = HOW THE BILL WAS PAID            *   01760008
017700*                                                             *   01770008
017800*              00 = PAID NORMAL IPF PAYMENT                   *   01780008
017900*              02 = PAID AS A COST-OUTLIER                    *   01790008
018000*              03 = PRIOR DAYS BILL - VARIABLE PER DIEM       *   01800008
018100*              04 = COMBO OF '02' AND '03'                    *   01810008
018200*              60 = DRG NOT FOUND, CODES FIRST TABLE LOOK UP  *   01820008
018300*                                                             *   01830008
018400*                                                             *   01840008
018500*            IPF-RTC 50-99 = WHY THE BILL WAS NOT PAID        *   01850008
018600*              51 = NO PROVIDER SPECIFIC INFO FOUND           *   01860008
018700*              52 = INVALID CBSA# IN PROVIDER FILE            *   01870008
018800*                   OR INVALID WAGE INDEX                     *   01880008
018900*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *   01890008
019000*              54 = BILL-DRG INVALID                              01900008
019100*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *   01910008
019200*                                      OR                     *   01920008
019300*                   DISCHARGE DATE < CBSA EFF START DATE      *   01930008
019400*                                      OR                     *   01940008
019500*                   DISCHARGE DATE > 20060630 START CBSA AND  *   01950008
019600*                 SELECTED PROV EFF DATE < 20060701 START CBSA*   01960008
019700*                   FOR PPS                                   *   01970008
019800*              56 = INVALID LENGTH OF STAY                    *   01980008
019900*              57 = INVALID AGE                               *   01990008
020000*              58 = INVALID PPS FED BLEND INDICATOR           *   02000008
020100*              98 = CANNOT PROCESS BILL OUTSIDE THIS VERSION  *   02010008
020200***************************************************************   02020008
020300*******************************************************           02030008
020400*    PASSED FROM IPDRV                                *           02040008
020500*******************************************************           02050008
020600 01  BILL-INPUT-DATA.                                             02060008
020700     05  BILL-IN-DATA.                                            02070008
020800         10  BILL-NPI-NUMBER.                                     02080008
020900             15  BILL-NPI            PIC X(08).                   02090008
021000             15  BILL-NPI-FILLER     PIC X(02).                   02100008
021100         10  BILL-PROVIDER-NO        PIC X(06).                   02110008
021200         10  BILL-HIC-NO             PIC X(12).                   02120008
021300         10  BILL-DISCHARGE-DATE.                                 02130008
021400             15  BILL-D-CC           PIC 9(02).                   02140008
021500             15  BILL-D-YY           PIC 9(02).                   02150008
021600             15  BILL-D-MM           PIC 9(02).                   02160008
021700             15  BILL-D-DD           PIC 9(02).                   02170008
021800         10  BILL-PATIENT-STATUS     PIC X(02).                   02180008
021900         10  BILL-AGE                PIC 9(03).                   02190008
022000         10  BILL-DRG                PIC 9(03).                   02200008
022100         10  BILL-LOS                PIC 9(05).                   02210008
022200         10  BILL-OUTL-OCCUR-IND     PIC X(01).                   02220008
022300         10  BILL-SRC-OF-ADMISSION   PIC X(01).                   02230008
022400         10  BILL-ECT-NO-OF-UNITS    PIC 9(03).                   02240008
022500         10  BILL-CHARGES-CLAIMED    PIC 9(07)V9(02).             02250008
022600         10  BILL-DIAG-PROC-DATA.                                 02260008
022700             15  BILL-OTHER-DIAG-DATA   OCCURS 25 TIMES.          02270008
022800                 20  BILL-DDXX-1ST     PIC X.                     02280008
022900                 20  FILLER            PIC X(06).                 02290008
023000             15  BILL-OTHER-PROC-DATA PIC X(07)  OCCURS 25 TIMES. 02300008
023100         10  BILL-PRIOR-DAYS         PIC 9(03).                   02310008
023200*******************************************************           02320008
023300*    PASSED AND RETURNED BY IPCAL                     *           02330008
023400*******************************************************           02340008
023500 01  IPF-DATA-VARIABLES.                                          02350008
023600         10  IPF-RTC                 PIC 9(02).                   02360008
023700         10  IPF-MSA-CBSA            PIC X(05).                   02370008
023800         10  IPF-MSA-CODE REDEFINES IPF-MSA-CBSA.                 02380008
023900             15  IPF-MSA             PIC X(04).                   02390008
024000             15  FILLER              PIC X.                       02400008
024100         10  IPF-CBSA-CODE REDEFINES IPF-MSA-CBSA.                02410008
024200             15  IPF-CBSA            PIC X(05).                   02420008
024300         10  IPF-WAGE-INDEX          PIC 9(02)V9(04).             02430008
024400         10  IPF-LABOR-SHARE         PIC 9(01)V9(05).             02440008
024500         10  IPF-NLABOR-SHARE        PIC 9(01)V9(05).             02450008
024600         10  IPF-COLA                PIC 9(01)V9(03).             02460008
024700         10  IPF-STD-FACTOR          PIC 9(01)V9(05).             02470008
024800         10  IPF-COMORB-FACTOR       PIC 9(01)V9(05).             02480008
024900         10  IPF-AGE-ADJ             PIC 9(01)V9(02).             02490008
025000         10  IPF-DRG-FACTOR          PIC 9(01)V9(02).             02500008
025100         10  IPF-GEO-RURAL-ADJ       PIC 9(01)V9(02).             02510008
025200         10  IPF-EMERG-ADJ           PIC 9(01)V9(02).             02520008
025300         10  IPF-TEACH-ADJ           PIC 9(01)V9(02).             02530008
025400         10  IPF-FED-PPS-BLEND-IND   PIC X.                       02540008
025500         10  IPF-CAL-VERSION         PIC X(05).                   02550008
025600         10  IPF-CSTCHG-RATIO        PIC 9(01)V9(03).             02560008
025700         10  FILLER                  PIC X(08).                   02570008
025800                                                                  02580008
025900*******************************************************           02590008
026000*    PASSED AND RETURNED BY IPCAL                     *           02600008
026100*******************************************************           02610008
026200 01  IPF-ADDITIONAL-VARIABLES.                                    02620008
026300     02  IPF-MF-VARIABLES.                                        02630008
026400         10  IPF-100PCT-STOPLOS-AMT      PIC 9(07)V9(02).         02640008
026500         10  IPF-TOT-PAYMENT             PIC 9(07)V9(02).         02650008
026600         10  IPF-FED-PAYMENT             PIC 9(07)V9(02).         02660008
026700         10  IPF-FAC-PAYMENT             PIC 9(07)V9(02).         02670008
026800         10  IPF-ECT-PAYMENT             PIC 9(07)V9(02).         02680008
026900         10  IPF-OUTLIER-PAYMENT         PIC 9(07)V9(02).         02690008
027000         10  IPF-OUTL-COST               PIC 9(07)V9(02).         02700008
027100         10  IPF-OUTL-ADJ-COST           PIC 9(07)V9(02).         02710008
027200         10  IPF-OUTL-PER-DIEM-AMT       PIC 9(07)V9(02).         02720008
027300         10  IPF-OUTL-THRES-AMT          PIC 9(07)V9(02).         02730008
027400         10  IPF-OUTL-THRES-ADJ-AMT      PIC 9(07)V9(02).         02740008
027500         10  IPF-ADJUSTED-PER-DIEM-AMT   PIC 9(07)V9(02).         02750008
027600         10  IPF-WAGE-ADJ-AMT            PIC 9(07)V9(02).         02760008
027700         10  IPF-LABOR-BASE-AMT          PIC 9(07)V9(05).         02770008
027800         10  IPF-NLABOR-BASE-AMT         PIC 9(07)V9(05).         02780008
027900         10  IPF-OUTL-LABOR-BASE-AMT     PIC 9(07)V9(05).         02790008
028000         10  IPF-OUTL-NLABOR-BASE-AMT    PIC 9(07)V9(05).         02800008
028100         10  IPF-BUDGNUT-RATE-AMT        PIC 9(05)V9(02).         02810008
028200         10  IPF-ECT-RATE-AMT            PIC 9(05)V9(02).         02820008
028300         10  IPF-TEACH-PAYMENT           PIC 9(07)V9(02).         02830008
028400         10  FILLER                      PIC X(01).               02840008
028500      02 IPF-PC-VARIABLES.                                        02850008
028600         10  IPF-PC-DATA                 PIC X(44).               02860008
028700                                                                  02870008
028800 01  PRICER-OPT-VERS-SW.                                          02880008
028900     02  PRICER-OPTION-SW          PIC X(01).                     02890008
029000         88  VARIABLES                  VALUE 'S'.                02900008
029100         88  PROV-RECORD-PASSED         VALUE 'P'.                02910008
029200         88  ALL-TABLES-PASSED          VALUE 'B'.                02920008
029300         88  PC-PRICER                  VALUE 'C'.                02930008
029400     02  IPF-VERSIONS.                                            02940008
029500         10  IPDRV-VERSION         PIC X(05).                     02950008
029600                                                                  02960008
029700**************************************************************    02970008
029800*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BACK FROM *    02980008
029900*      THE IPCAL056 PROGRAM FOR PROCESSING                   *    02990008
030000**************************************************************    03000008
030100 01  PROV-NEW-HOLD.                                               03010008
030200     02  PROV-NEWREC-HOLD1.                                       03020008
030300         05  P-NEW-NPI10.                                         03030008
030400             10  P-NEW-NPI8             PIC X(08).                03040008
030500             10  P-NEW-NPI-FILLER       PIC X(02).                03050008
030600         05  P-NEW-PROVIDER-NO.                                   03060008
030700             88  P-NEW-DSH-ADJ-PROVIDERS                          03070008
030800                             VALUE '180049' '190044' '190144'     03080008
030900                                   '190191' '330047' '340085'     03090008
031000                                   '370016' '370149' '420043'.    03100008
031100             10  P-NEW-STATE            PIC 9(02).                03110008
031200             10  FILLER                 PIC X(04).                03120008
031300         05  P-NEW-DATE-DATA.                                     03130008
031400             10  P-NEW-EFF-DATE.                                  03140008
031500                 15  P-NEW-EFF-DT-CC    PIC 9(02).                03150008
031600                 15  P-NEW-EFF-DT-YY    PIC 9(02).                03160008
031700                 15  P-NEW-EFF-DT-MM    PIC 9(02).                03170008
031800                 15  P-NEW-EFF-DT-DD    PIC 9(02).                03180008
031900             10  P-NEW-FY-BEGIN-DATE.                             03190008
032000                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).                03200008
032100                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).                03210008
032200                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).                03220008
032300                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).                03230008
032400             10  P-NEW-REPORT-DATE.                               03240008
032500                 15  P-NEW-REPORT-DT-CC PIC 9(02).                03250008
032600                 15  P-NEW-REPORT-DT-YY PIC 9(02).                03260008
032700                 15  P-NEW-REPORT-DT-MM PIC 9(02).                03270008
032800                 15  P-NEW-REPORT-DT-DD PIC 9(02).                03280008
032900             10  P-NEW-TERMINATION-DATE.                          03290008
033000                 15  P-NEW-TERM-DT-CC   PIC 9(02).                03300008
033100                 15  P-NEW-TERM-DT-YY   PIC 9(02).                03310008
033200                 15  P-NEW-TERM-DT-MM   PIC 9(02).                03320008
033300                 15  P-NEW-TERM-DT-DD   PIC 9(02).                03330008
033400         05  P-NEW-WAIVER-CODE          PIC X(01).                03340008
033500             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              03350008
033600         05  P-NEW-INTER-NO             PIC 9(05).                03360008
033700         05  P-NEW-PROVIDER-TYPE        PIC X(02).                03370008
033800             88  P-N-SOLE-COMMUNITY-PROV    VALUE '01' '11'.      03380008
033900             88  P-N-REFERRAL-CENTER        VALUE '07' '11'       03390008
034000                                                  '15' '17'       03400008
034100                                                  '22'.           03410008
034200             88  P-N-INDIAN-HEALTH-SERVICE  VALUE '08'.           03420008
034300             88  P-N-REDESIGNATED-RURAL-YR1 VALUE '09'.           03430008
034400             88  P-N-REDESIGNATED-RURAL-YR2 VALUE '10'.           03440008
034500             88  P-N-SOLE-COM-REF-CENT      VALUE '11'.           03450008
034600             88  P-N-MDH-REBASED-FY90       VALUE '14' '15'.      03460008
034700             88  P-N-MDH-RRC-REBASED-FY90   VALUE '15'.           03470008
034800             88  P-N-SCH-REBASED-FY90       VALUE '16' '17'.      03480008
034900             88  P-N-SCH-RRC-REBASED-FY90   VALUE '17'.           03490008
035000             88  P-N-MEDICAL-ASSIST-FACIL   VALUE '18'.           03500008
035100             88  P-N-EACH                   VALUE '21' '22'.      03510008
035200             88  P-N-EACH-REFERRAL-CENTER   VALUE '22'.           03520008
035300             88  P-N-NHCMQ-II-SNF           VALUE '32'.           03530008
035400             88  P-N-NHCMQ-III-SNF          VALUE '33'.           03540008
035500         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).                03550008
035600             88  P-N-NEW-ENGLAND            VALUE  1.             03560008
035700             88  P-N-MIDDLE-ATLANTIC        VALUE  2.             03570008
035800             88  P-N-SOUTH-ATLANTIC         VALUE  3.             03580008
035900             88  P-N-EAST-NORTH-CENTRAL     VALUE  4.             03590008
036000             88  P-N-EAST-SOUTH-CENTRAL     VALUE  5.             03600008
036100             88  P-N-WEST-NORTH-CENTRAL     VALUE  6.             03610008
036200             88  P-N-WEST-SOUTH-CENTRAL     VALUE  7.             03620008
036300             88  P-N-MOUNTAIN               VALUE  8.             03630008
036400             88  P-N-PACIFIC                VALUE  9.             03640008
036500         05  P-NEW-CURRENT-DIV   REDEFINES                        03650008
036600                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).         03660008
036700             88  P-N-VALID-CENSUS-DIV    VALUE 1 THRU 9.          03670008
036800         05  P-NEW-MSA-DATA.                                      03680008
036900             10  P-NEW-CHG-CODE-INDEX       PIC X.                03690008
037000             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 03700008
037100             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   03710008
037200                             P-NEW-GEO-LOC-MSAX  PIC 9(04).       03720008
037300             10  P-NEW-GEO REDEFINES                              03730008
037400                                 P-NEW-GEO-LOC-MSAX.              03740008
037500                 15  P-NEW-GEO-RURAL-1ST.                         03750008
037600                     20  P-NEW-GEO-RURAL  PIC XX.                 03760008
037700                         88  P-NEW-GEO-MSAX-RURAL VALUE '  '.     03770008
037800                 15  P-NEW-GEO-RURAL-2ND        PIC XX.           03780008
037900             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 03790008
038000             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 03800008
038100             10  P-NEW-STAND-AMT-LOC-MSA9                         03810008
038200       REDEFINES P-NEW-STAND-AMT-LOC-MSA.                         03820008
038300                 15  P-NEW-RURAL-1ST.                             03830008
038400                     20  P-NEW-STAND-RURAL  PIC XX.               03840008
038500                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    03850008
038600                 15  P-NEW-RURAL-2ND        PIC XX.               03860008
038700         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                    03870008
038800                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           03880008
038900                 88  P-NEW-SCH-YR82       VALUE   '82'.           03890008
039000                 88  P-NEW-SCH-YR87       VALUE   '87'.           03900008
039100         05  P-NEW-LUGAR                    PIC X.                03910008
039200         05  P-NEW-TEMP-RELIEF-IND          PIC X.                03920008
039300         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                03930008
039400         05  FILLER                         PIC X(05).            03940008
039500     02  PROV-NEWREC-HOLD2.                                       03950008
039600         05  P-NEW-VARIABLES.                                     03960008
039700             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).        03970008
039800             10  P-NEW-COLA              PIC  9(01)V9(03).        03980008
039900             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).        03990008
040000             10  P-NEW-BED-SIZE          PIC  9(05).              04000008
040100             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).        04010008
040200             10  P-NEW-CMI               PIC  9(01)V9(04).        04020008
040300             10  P-NEW-SSI-RATIO         PIC  V9(04).             04030008
040400             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).             04040008
040500             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).              04050008
040600             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).        04060008
040700             10  P-NEW-DSH-PERCENT       PIC  V9(04).             04070008
040800             10  P-NEW-FYE-DATE          PIC  X(08).              04080008
040900         05  P-NEW-CBSA-DATA.                                     04090008
041000             10  P-NEW-CBSA-SPEC-PAY-IND   PIC X.                 04100008
041100             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.                 04110008
041200             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.  04120008
041300             10  P-NEW-CBSA-GEO-LOCX REDEFINES                    04130008
041400                 P-NEW-CBSA-GEO-LOC.                              04140008
041500                 15  P-NEW-CBSA-GEO-RURAL-1ST.                    04150008
041600                     20  P-NEW-CBSA-GEO-RURAL  PIC XXX.           04160008
041700                         88  P-NEW-CBSA-GEO-RURAL-CHECK           04170008
041800                             VALUE '   '.                         04180008
041900                 15  P-NEW-CBSA-GEO-RURAL-2ND PIC XX.             04190008
042000             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.  04200008
042100             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.  04210008
042200             10  P-NEW-CBSA-SPEC-WI        PIC 9(02)V9(04).       04220008
042300             10  P-NEW-CBSA-SPEC-WI-N  REDEFINES                  04230008
042400                 P-NEW-CBSA-SPEC-WI        PIC 9(06).             04240008
042500     02  PROV-NEWREC-HOLD3.                                       04250008
042600         05  P-NEW-PASS-AMT-DATA.                                 04260008
042700             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.          04270008
042800             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.          04280008
042900             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.          04290008
043000             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          04300008
043100         05  P-NEW-CAPI-DATA.                                     04310008
043200             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 04320008
043300             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          04330008
043400             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          04340008
043500             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        04350008
043600             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             04360008
043700             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 04370008
043800             15  P-NEW-CAPI-IME            PIC 9V9999.            04380008
043900             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          04390008
044000             15  P-VAL-BASED-PURCH-SCORE    PIC 9V999.            04400008
044100         05  FILLER                         PIC X(18).            04410008
044200******************************************************************04420008
044300                                                                  04430008
044400 01  WAGE-INDEX-RECORD.                                           04440008
044500     05  W-CBSA              PIC 9(5).                            04450008
044600     05  W-SIZE              PIC X(01).                           04460008
044700         88  LARGE-URBAN       VALUE 'L'.                         04470008
044800         88  OTHER-URBAN       VALUE 'O'.                         04480008
044900         88  ALL-RURAL         VALUE 'R'.                         04490008
045000     05  W-CBSA-EFF-DATE     PIC 9(8).                            04500008
045100     05  FILLER              PIC X.                               04510008
045200     05  W-CBSA-WAGE-INDEX   PIC S9(02)V9(04).                    04520008
045300     05  FILLER              PIC S9(02)V9(04).                    04530008
045400     EJECT                                                        04540008
045500 PROCEDURE DIVISION  USING BILL-INPUT-DATA                        04550008
045600                           IPF-DATA-VARIABLES                     04560008
045700                           IPF-ADDITIONAL-VARIABLES               04570008
045800                           PRICER-OPT-VERS-SW                     04580008
045900                           PROV-NEW-HOLD                          04590008
046000                           WAGE-INDEX-RECORD.                     04600008
046100                                                                  04610008
046200***************************************************************   04620008
046300*    PROCESSING:                                              *   04630008
046400*        A. WILL PROCESS CASES BASED ON DISCHARGE DATE        *   04640008
046500*        B. INITIALIZE IPCAL  HOLD VARIABLES.                 *   04650008
046600*        C. EDIT THE DATA PASSED FROM THE BILL BEFORE         *   04660008
046700*           ATTEMPTING TO CALCULATE IPF. IF THIS BILL         *   04670008
046800*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *   04680008
046900*           GOBACK.                                           *   04690008
047000*        D. ASSEMBLE PRICING COMPONENTS.                      *   04700008
047100*        E. CALCULATE THE PRICE.                              *   04710008
047200***************************************************************   04720008
047300                                                                  04730008
047400     PERFORM 0200-MAINLINE-CONTROL THRU 0200-EXIT.                04740008
047500                                                                  04750008
047600     MOVE CAL-VERSION  TO  IPF-CAL-VERSION.                       04760008
047700                                                                  04770008
047800     GOBACK.                                                      04780008
047900                                                                  04790008
048000 0200-MAINLINE-CONTROL.                                           04800008
048100                                                                  04810008
048200     PERFORM 1000-EDIT-THE-BILL-INFO.                             04820008
048300                                                                  04830008
048400     IF  IPF-RTC = 00                                             04840008
048500         PERFORM 2000-ASSEMBLE-PPS-VARIABLES THRU                 04850008
048600                 2000-EXIT                                        04860008
048700         PERFORM 3000-CALC-PAYMENT THRU                           04870008
048800                 3000-EXIT.                                       04880008
048900                                                                  04890008
049000 0200-EXIT.   EXIT.                                               04900008
049100                                                                  04910008
049200 1000-EDIT-THE-BILL-INFO.                                         04920008
049300***************************************************************   04930008
049400*    BILL DATA EDITS IF ANY FAIL SET IPF-RTC                  *   04940008
049500*    AND DO NOT ATTEMPT TO PRICE.                             *   04950008
049600***************************************************************   04960008
049700     MOVE SPACES TO WK-COMORBIDITY-DATA.                          04970008
049800                                                                  04980008
049900     IF  IPF-RTC = 00                                             04990008
050000         IF  P-NEW-WAIVER-STATE                                   05000008
050100             MOVE 53 TO IPF-RTC.                                  05010008
050200*-------------------------------------------------------------*   05020008
050300*    FOR FY2020, REMOVED LIST OF INVALID DRG CODES.           *   05030008
050400*    HOWEVER, A DRG IS A REQUIRED FIELD AND MUST HAVE A VALUE *   05040008
050500*-------------------------------------------------------------*   05050008
050600     IF  IPF-RTC = 00                                             05060008
050700         IF  BILL-DRG = ZEROES OR SPACES                          05070008
050800             MOVE 54 TO IPF-RTC.                                  05080008
050900                                                                  05090008
051000     IF IPF-RTC = 00                                              05100008
051100        IF  ((BILL-DISCHARGE-DATE < P-NEW-EFF-DATE) OR            05110008
051200             (BILL-DISCHARGE-DATE < W-CBSA-EFF-DATE))             05120008
051300              MOVE 55 TO IPF-RTC.                                 05130008
051400                                                                  05140008
051500     IF IPF-RTC = 00                                              05150008
051600         IF  BILL-LOS NOT NUMERIC OR                              05160008
051700             BILL-LOS = ZERO                                      05170008
051800             MOVE 56 TO IPF-RTC.                                  05180008
051900                                                                  05190008
052000     IF IPF-RTC = 00                                              05200008
052100         IF  BILL-AGE NOT NUMERIC OR                              05210008
052200             BILL-AGE = ZERO                                      05220008
052300             MOVE 57 TO IPF-RTC.                                  05230008
052400                                                                  05240008
052500 2000-ASSEMBLE-PPS-VARIABLES.                                     05250008
052600***************************************************************   05260008
052700*    THE APPROPRIATE SET OF THESE IPF VARIABLES ARE SELECTED  *   05270008
052800*    DEPENDING ON THE BILL DISCHARGE DATE AND EFFECTIVE DATE  *   05280008
052900*    OF THAT VARIABLE.                                        *   05290008
053000*    3/31/2009 - THE STANDARDIZATION FACTOR WAS USED ONLY ONCE*   05300008
053100*    TO CORRECT WHERE A COMPUTER CODE INCORRECTLY ASSIGNED    *   05310008
053200*    NON-TEACHING STATUS TO MOST TEACHING FACILITIES.         *   05320008
053300*    IT HAS BEEN COMMENTED OUT AS IT IS NO LONGER NEEDED.     *   05330008
053400***************************************************************   05340008
053500     MOVE ALL '0'  TO IPF-MF-VARIABLES.                           05350008
053600                                                                  05360008
053700     IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'                  05370008
053800        MOVE 0798.55  TO IPF-BUDGNUT-RATE-AMT                     05380008
053900        MOVE 0343.79  TO IPF-ECT-RATE-AMT                         05390008
054000     ELSE                                                         05400008
054100        MOVE 0782.85  TO IPF-BUDGNUT-RATE-AMT                     05410008
054200        MOVE 0337.03  TO IPF-ECT-RATE-AMT                         05420008
054300     END-IF.                                                      05430008
054400                                                                  05440008
054500     MOVE 14960.00 TO IPF-OUTL-THRES-AMT.                         05450008
054600                                                                  05460008
054700     MOVE 0.76900  TO IPF-LABOR-SHARE.                            05470008
054800     MOVE 0.23100  TO IPF-NLABOR-SHARE.                           05480008
054900                                                                  05490008
055000     MOVE ZEROES   TO WK-FED-PORTION                              05500008
055100                      WK-TEACH-PORTION.                           05510008
055200                                                                  05520008
055300     IF P-NEW-STATE = 02 OR 12                                    05530008
055400         MOVE P-NEW-COLA TO IPF-COLA                              05540008
055500     ELSE                                                         05550008
055600         MOVE 1.000 TO IPF-COLA.                                  05560008
055700                                                                  05570008
055800***************************************************************   05580008
055900***  GET THE DRG ADJUSTMENT FACTORES OR FIRST CODES               05590008
056000***************************************************************   05600008
056100                                                                  05610008
056200     PERFORM 2600-GET-DRG-FACTORS THRU 2600-EXIT.                 05620008
056300                                                                  05630008
056400     IF IPF-RTC = '60'                                            05640008
056500         MOVE '00' TO IPF-RTC                                     05650008
056600         PERFORM 2700-GET-FIRST-CODES THRU 2700-EXIT.             05660008
056700                                                                  05670008
056800*******************************************************           05680008
056900***  GET THE COMORBIDITY FACTORS                                  05690008
057000***************************************************************   05700008
057100                                                                  05710008
057200     PERFORM 3300-GET-COMORBIDITY THRU 3300-EXIT.                 05720008
057300                                                                  05730008
057400***************************************************************   05740008
057500***  GET THE WAGE-INDEX                                           05750008
057600***************************************************************   05760008
057700                                                                  05770008
057800     MOVE W-CBSA-WAGE-INDEX TO IPF-WAGE-INDEX.                    05780008
057900                                                                  05790008
058000***************************************************************   05800008
058100***  GET THE AGE ADJUSTMENT                                       05810008
058200***************************************************************   05820008
058300                                                                  05830008
058400     IF BILL-AGE < 45                                             05840008
058500        MOVE 1.00 TO IPF-AGE-ADJ                                  05850008
058600        GO TO 2000-SKIP.                                          05860008
058700                                                                  05870008
058800     IF BILL-AGE < 50                                             05880008
058900        MOVE 1.01 TO IPF-AGE-ADJ                                  05890008
059000        GO TO 2000-SKIP.                                          05900008
059100                                                                  05910008
059200     IF BILL-AGE < 55                                             05920008
059300        MOVE 1.02 TO IPF-AGE-ADJ                                  05930008
059400        GO TO 2000-SKIP.                                          05940008
059500                                                                  05950008
059600     IF BILL-AGE < 60                                             05960008
059700        MOVE 1.04 TO IPF-AGE-ADJ                                  05970008
059800        GO TO 2000-SKIP.                                          05980008
059900                                                                  05990008
060000     IF BILL-AGE < 65                                             06000008
060100        MOVE 1.07 TO IPF-AGE-ADJ                                  06010008
060200        GO TO 2000-SKIP.                                          06020008
060300                                                                  06030008
060400     IF BILL-AGE < 70                                             06040008
060500        MOVE 1.10 TO IPF-AGE-ADJ                                  06050008
060600        GO TO 2000-SKIP.                                          06060008
060700                                                                  06070008
060800     IF BILL-AGE < 75                                             06080008
060900        MOVE 1.13 TO IPF-AGE-ADJ                                  06090008
061000        GO TO 2000-SKIP.                                          06100008
061100                                                                  06110008
061200     IF BILL-AGE < 80                                             06120008
061300        MOVE 1.15 TO IPF-AGE-ADJ                                  06130008
061400        GO TO 2000-SKIP.                                          06140008
061500                                                                  06150008
061600     MOVE 1.17 TO IPF-AGE-ADJ.                                    06160008
061700                                                                  06170008
061800 2000-SKIP.                                                       06180008
061900                                                                  06190008
062000***************************************************************   06200008
062100***  GET THE TEACHING ADJUSTMENT                                  06210008
062200***************************************************************   06220008
062300                                                                  06230008
062400     IF P-NEW-INTERN-RATIO NUMERIC                                06240008
062500        COMPUTE IPF-TEACH-ADJ ROUNDED =                           06250008
062600              ((1 + P-NEW-INTERN-RATIO) ** 0.5150)                06260008
062700     ELSE                                                         06270008
062800        MOVE 1.00 TO IPF-TEACH-ADJ.                               06280008
062900                                                                  06290008
063000***************************************************************   06300008
063100***  GET THE RURAL ADJUSTMENT                                     06310008
063200***************************************************************   06320008
063300                                                                  06330008
063400     PERFORM 2100-CHECK-RURAL-ADJ                                 06340008
063500        THRU 2100-EXIT.                                           06350008
063600                                                                  06360008
063700***************************************************************   06370008
063800***  GET THE EMERGENCY ADJUSTMENT                                 06380008
063900***************************************************************   06390008
064000                                                                  06400008
064100     IF P-NEW-TEMP-RELIEF-IND = 'Y'                               06410008
064200        MOVE 1.31 TO IPF-EMERG-ADJ                                06420008
064300                     DAY-VALUE2 (1)                               06430008
064400     ELSE                                                         06440008
064500        MOVE 1.19 TO IPF-EMERG-ADJ                                06450008
064600                     DAY-VALUE2 (1).                              06460008
064700                                                                  06470008
064800***  CHECK FOR FACILITY W/O FULL SERVICE FROM CLAIM               06480008
064900     IF BILL-SRC-OF-ADMISSION = 'D'                               06490008
065000        MOVE 1.19 TO IPF-EMERG-ADJ                                06500008
065100                     DAY-VALUE2 (1).                              06510008
065200                                                                  06520008
065300***************************************************************   06530008
065400***  GET THE ECT ADJUSTED PAYMENT                                 06540008
065500***************************************************************   06550008
065600                                                                  06560008
065700     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            06570008
065800             (((IPF-ECT-RATE-AMT * IPF-LABOR-SHARE) *             06580008
065900                    W-CBSA-WAGE-INDEX)                            06590008
066000                           +                                      06600008
066100              ((IPF-ECT-RATE-AMT * IPF-NLABOR-SHARE) *            06610008
066200                       IPF-COLA)).                                06620008
066300                                                                  06630008
066400     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            06640008
066500             IPF-ECT-PAYMENT * BILL-ECT-NO-OF-UNITS.              06650008
066600                                                                  06660008
066700 2000-EXIT.   EXIT.                                               06670008
066800                                                                  06680008
066900 2100-CHECK-RURAL-ADJ.                                            06690008
067000                                                                  06700008
067100     IF P-NEW-CBSA-GEO-RURAL-CHECK                                06710008
067200        MOVE 1.17 TO IPF-GEO-RURAL-ADJ                            06720008
067300        MOVE 1.17 TO WS-IPF-GEO-RURAL-ADJ                         06730008
067400     ELSE                                                         06740008
067500        MOVE 1.00 TO IPF-GEO-RURAL-ADJ                            06750008
067600        MOVE 1.00 TO WS-IPF-GEO-RURAL-ADJ.                        06760008
067700                                                                  06770008
067800 2100-EXIT.   EXIT.                                               06780008
067900                                                                  06790008
068000 2600-GET-DRG-FACTORS.                                            06800008
068100                                                                  06810008
068200     SET DRGSUB TO 1.                                             06820008
068300     SEARCH TB-DRG-DATA2 VARYING DRGSUB                           06830008
068400         AT END                                                   06840008
068500            MOVE '60' TO IPF-RTC                                  06850008
068600            GO TO 2600-EXIT                                       06860008
068700         WHEN TB-DRG-CODE (DRGSUB) = BILL-DRG                     06870008
068800            MOVE TB-DRG-FACTOR (DRGSUB, 1) TO IPF-DRG-FACTOR.     06880008
068900                                                                  06890008
069000 2600-EXIT.    EXIT.                                              06900008
069100                                                                  06910008
069200 2700-GET-FIRST-CODES.                                            06920008
069300                                                                  06930008
069400     SET FSTSUB TO 1.                                             06940008
069500     SEARCH TB-FST-DATA2 VARYING FSTSUB                           06950008
069600       AT END                                                     06960008
069700          MOVE 1.00 TO IPF-DRG-FACTOR                             06970008
069800          GO TO 2700-EXIT                                         06980008
069900       WHEN  TB-FST-CODE (FSTSUB) = BILL-OTHER-DIAG-DATA(1)       06990008
070000          MOVE TB-FST-FACTOR (FSTSUB, 1) TO IPF-DRG-FACTOR.       07000008
070100                                                                  07010008
070200 2700-EXIT.    EXIT.                                              07020008
070300                                                                  07030008
070400 3000-CALC-PAYMENT.                                               07040008
070500***************************************************************   07050008
070600***  CALCULATE THE WAGE ADJ RATES                                 07060008
070700***************************************************************   07070008
070800                                                                  07080008
070900     COMPUTE IPF-LABOR-BASE-AMT ROUNDED =                         07090008
071000                ((IPF-BUDGNUT-RATE-AMT * IPF-LABOR-SHARE) *       07100008
071100                     W-CBSA-WAGE-INDEX).                          07110008
071200                                                                  07120008
071300     COMPUTE IPF-NLABOR-BASE-AMT ROUNDED =                        07130008
071400                ((IPF-BUDGNUT-RATE-AMT * IPF-NLABOR-SHARE) *      07140008
071500                     IPF-COLA).                                   07150008
071600                                                                  07160008
071700     COMPUTE IPF-WAGE-ADJ-AMT ROUNDED =                           07170008
071800                (IPF-LABOR-BASE-AMT + IPF-NLABOR-BASE-AMT).       07180008
071900                                                                  07190008
072000***************************************************************   07200008
072100***  CALCULATE ADJUSTED PER DIEM AMOUNT W/O TEACH-ADJ             07210008
072200***************************************************************   07220008
072300                                                                  07230008
072400     COMPUTE WK-ADJ-PER-DIEM-STEP2 ROUNDED =                      07240008
072500          (IPF-COMORB-FACTOR *                                    07250008
072600           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         07260008
072700           WS-IPF-GEO-RURAL-ADJ)                                  07270008
072800                         *                                        07280008
072900                IPF-WAGE-ADJ-AMT.                                 07290008
073000                                                                  07300008
073100***************************************************************   07310008
073200***  CALCULATE THE DAY LOS FOR TOTAL PAYMENT W/O  TEACH-ADJ       07320008
073300***************************************************************   07330008
073400                                                                  07340008
073500     MOVE WK-ADJ-PER-DIEM-STEP2 TO IPF-ADJUSTED-PER-DIEM-AMT      07350008
073600                                   WK-PER-DIEM-AMT.               07360008
073700                                                                  07370008
073800     MOVE ZEROES TO DAYS-UPTO-21                                  07380008
073900                    DAYS-OVER-21                                  07390008
074000                    IPF-FED-PAYMENT.                              07400008
074100     MOVE 001    TO SUB                                           07410008
074200                    SUB2.                                         07420008
074300                                                                  07430008
074400     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       07440008
074500     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           07450008
074600                                                                  07460008
074700     IF WK-TOTAL-LOS > 21                                         07470008
074800        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                07480008
074900        MOVE 21 TO DAYS-UPTO-21                                   07490008
075000     ELSE                                                         07500008
075100        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        07510008
075200                                                                  07520008
075300     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            07530008
075400             SUB FROM SUB2 BY 1 UNTIL                             07540008
075500             SUB > DAYS-UPTO-21.                                  07550008
075600                                                                  07560008
075700     IF WK-TOTAL-LOS > 21                                         07570008
075800        IF BILL-LOS > 0                                           07580008
075900           IF DAYS-OVER-21 > BILL-LOS                             07590008
076000              MOVE BILL-LOS  TO DAYS-OVER-21                      07600008
076100           END-IF                                                 07610008
076200        END-IF                                                    07620008
076300        COMPUTE IPF-FED-PAYMENT ROUNDED =                         07630008
076400                IPF-FED-PAYMENT +                                 07640008
076500       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         07650008
076600                         DAY-VALUE2 (22)))                        07660008
076700     END-IF.                                                      07670008
076800                                                                  07680008
076900     MOVE IPF-FED-PAYMENT TO WK-FED-PORTION.                      07690008
077000                                                                  07700008
077100     MOVE ZEROES TO IPF-FED-PAYMENT.                              07710008
077200                                                                  07720008
077300***************************************************************   07730008
077400     IF IPF-TEACH-ADJ = 1.00                                      07740008
077500        MOVE ZEROES TO WK-ADJ-PER-DIEM-STEP1                      07750008
077600                       WK-TEACH-PORTION                           07760008
077700        GO TO 3000-BYPASS-TEACH.                                  07770008
077800                                                                  07780008
077900***************************************************************   07790008
078000***  CALCULATE ADJUSTED PER DIEM AMOUNT WITH TEACHING-ADJ         07800008
078100***************************************************************   07810008
078200                                                                  07820008
078300     COMPUTE WK-ADJ-PER-DIEM-STEP1 ROUNDED =                      07830008
078400          (IPF-COMORB-FACTOR *                                    07840008
078500           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         07850008
078600           IPF-TEACH-ADJ * WS-IPF-GEO-RURAL-ADJ)                  07860008
078700                         *                                        07870008
078800                IPF-WAGE-ADJ-AMT.                                 07880008
078900                                                                  07890008
079000***************************************************************   07900008
079100***  CALCULATE THE ADJUSTED PER DIEM AMOUNT                       07910008
079200***************************************************************   07920008
079300                                                                  07930008
079400     COMPUTE  WK-PER-DIEM-AMT ROUNDED =                           07940008
079500             WK-ADJ-PER-DIEM-STEP1 - WK-ADJ-PER-DIEM-STEP2.       07950008
079600                                                                  07960008
079700     MOVE WK-ADJ-PER-DIEM-STEP1 TO IPF-ADJUSTED-PER-DIEM-AMT.     07970008
079800                                                                  07980008
079900***************************************************************   07990008
080000***  CALCULATE THE DAY LOS FOR TEACH ONLY                         08000008
080100***************************************************************   08010008
080200                                                                  08020008
080300     MOVE ZEROES TO DAYS-UPTO-21                                  08030008
080400                    DAYS-OVER-21                                  08040008
080500                    IPF-FED-PAYMENT.                              08050008
080600                                                                  08060008
080700     MOVE 001    TO SUB                                           08070008
080800                    SUB2.                                         08080008
080900                                                                  08090008
081000     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       08100008
081100     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           08110008
081200                                                                  08120008
081300     IF WK-TOTAL-LOS > 21                                         08130008
081400        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                08140008
081500        MOVE 21 TO DAYS-UPTO-21                                   08150008
081600     ELSE                                                         08160008
081700        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        08170008
081800                                                                  08180008
081900     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            08190008
082000             SUB FROM SUB2 BY 1 UNTIL                             08200008
082100             SUB > DAYS-UPTO-21.                                  08210008
082200                                                                  08220008
082300     IF WK-TOTAL-LOS > 21                                         08230008
082400        IF BILL-LOS > 0                                           08240008
082500           IF DAYS-OVER-21 > BILL-LOS                             08250008
082600              MOVE BILL-LOS  TO DAYS-OVER-21                      08260008
082700           END-IF                                                 08270008
082800        END-IF                                                    08280008
082900        COMPUTE IPF-FED-PAYMENT ROUNDED =                         08290008
083000                IPF-FED-PAYMENT +                                 08300008
083100       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         08310008
083200                         DAY-VALUE2 (22)))                        08320008
083300     END-IF.                                                      08330008
083400                                                                  08340008
083500     MOVE IPF-FED-PAYMENT TO WK-TEACH-PORTION.                    08350008
083600                                                                  08360008
083700     MOVE ZEROES TO IPF-FED-PAYMENT.                              08370008
083800                                                                  08380008
083900***************************************************************   08390008
084000***  ADD FED AND TEACHING INPUT TO OULTLIER                       08400008
084100***************************************************************   08410008
084200 3000-BYPASS-TEACH.                                               08420008
084300                                                                  08430008
084400     COMPUTE IPF-FED-PAYMENT ROUNDED =                            08440008
084500                      WK-FED-PORTION + WK-TEACH-PORTION.          08450008
084600                                                                  08460008
084700***************************************************************   08470008
084800***  CHECK FOR OUTLIER TO BE APPLIED                              08480008
084900***************************************************************   08490008
085000                                                                  08500008
085100     IF ((BILL-PATIENT-STATUS = '30' AND                          08510008
085200          BILL-OUTL-OCCUR-IND  = 'Y')                             08520008
085300                     OR                                           08530008
085400         (BILL-PATIENT-STATUS NOT = '30'))                        08540008
085500          PERFORM 3050-GET-OUTLIER THRU 3050-EXIT.                08550008
085600                                                                  08560008
085700***************************************************************   08570008
085800***  RETURN 100% PPS AMOUNT  FOR STOP LOSS PROVISION              08580008
085900***  NOT BLENDED                                                  08590008
086000***************************************************************   08600008
086100                                                                  08610008
086200      COMPUTE IPF-100PCT-STOPLOS-AMT ROUNDED =                    08620008
086300              WK-FED-PORTION + IPF-OUTLIER-PAYMENT +              08630008
086400              IPF-ECT-PAYMENT + WK-TEACH-PORTION.                 08640008
086500                                                                  08650008
086600     COMPUTE IPF-FED-PAYMENT ROUNDED =                            08660008
086700                WK-FED-PORTION * 1.00                             08670008
086800     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            08680008
086900                IPF-ECT-PAYMENT * 1.00                            08690008
087000     COMPUTE IPF-TEACH-PAYMENT ROUNDED =                          08700008
087100                WK-TEACH-PORTION * 1.00                           08710008
087200     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        08720008
087300                IPF-OUTLIER-PAYMENT * 1.00                        08730008
087400      COMPUTE IPF-FAC-PAYMENT ROUNDED =                           08740008
087500                P-NEW-FAC-SPEC-RATE * .0.                         08750008
087600                                                                  08760008
087700     COMPUTE IPF-TOT-PAYMENT ROUNDED =                            08770008
087800             IPF-FED-PAYMENT + IPF-FAC-PAYMENT +                  08780008
087900             IPF-ECT-PAYMENT + IPF-TEACH-PAYMENT +                08790008
088000             IPF-OUTLIER-PAYMENT.                                 08800008
088100                                                                  08810008
088200     IF IPF-RTC = 00                                              08820008
088300        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      08830008
088400           MOVE 03 TO IPF-RTC.                                    08840008
088500     IF IPF-RTC = 02                                              08850008
088600        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      08860008
088700           MOVE 04 TO IPF-RTC.                                    08870008
088800                                                                  08880008
088900 3000-EXIT.   EXIT.                                               08890008
089000                                                                  08900008
089100************************************                              08910008
089200***  CALCULATE THE OUTLIER PAYMENT                                08920008
089300************************************                              08930008
089400 3050-GET-OUTLIER.                                                08940008
089500                                                                  08950008
089600************************************                              08960008
089700** CALCULATE THE ADJUSTED FIXED                                   08970008
089800**    DOLLAR LOSS THRESHOLD                                       08980008
089900************************************                              08990008
090000                                                                  09000008
090100     COMPUTE IPF-OUTL-LABOR-BASE-AMT ROUNDED =                    09010008
090200                ((IPF-OUTL-THRES-AMT * IPF-LABOR-SHARE) *         09020008
090300                     W-CBSA-WAGE-INDEX).                          09030008
090400                                                                  09040008
090500     COMPUTE IPF-OUTL-NLABOR-BASE-AMT ROUNDED =                   09050008
090600                ((IPF-OUTL-THRES-AMT * IPF-NLABOR-SHARE) *        09060008
090700                     IPF-COLA).                                   09070008
090800                                                                  09080008
090900     COMPUTE IPF-OUTL-THRES-ADJ-AMT ROUNDED =                     09090008
091000           ((IPF-OUTL-LABOR-BASE-AMT +                            09100008
091100             IPF-OUTL-NLABOR-BASE-AMT) *                          09110008
091200             WS-IPF-GEO-RURAL-ADJ *                               09120008
091300             IPF-TEACH-ADJ) +                                     09130008
091400             IPF-FED-PAYMENT +                                    09140008
091500             IPF-ECT-PAYMENT.                                     09150008
091600                                                                  09160008
091700**  NOTE> IPF-FED-PAYMENT CONTAINS NO ECT OR OUTL PAYMENT         09170008
091800**           AT THIS POINT IN THE PROGRAM LOGIC                   09180008
091900                                                                  09190008
092000************************************                              09200008
092100** CALCULATE ELIGIBLE OUTLIER COSTS                               09210008
092200************************************                              09220008
092300                                                                  09230008
092400     MOVE P-NEW-OPER-CSTCHG-RATIO TO IPF-CSTCHG-RATIO.            09240008
092500     COMPUTE IPF-OUTL-COST ROUNDED =                              09250008
092600             (BILL-CHARGES-CLAIMED * P-NEW-OPER-CSTCHG-RATIO).    09260008
092700                                                                  09270008
092800     MOVE '02' TO IPF-RTC.                                        09280008
092900                                                                  09290008
093000     IF IPF-OUTL-COST < IPF-OUTL-THRES-ADJ-AMT                    09300008
093100        MOVE '00' TO IPF-RTC                                      09310008
093200        MOVE ZEROES TO IPF-OUTLIER-PAYMENT                        09320008
093300        GO TO 3050-EXIT.                                          09330008
093400                                                                  09340008
093500     COMPUTE IPF-OUTL-ADJ-COST ROUNDED =                          09350008
093600             (IPF-OUTL-COST - IPF-OUTL-THRES-ADJ-AMT).            09360008
093700                                                                  09370008
093800     COMPUTE IPF-OUTL-PER-DIEM-AMT ROUNDED =                      09380008
093900            (IPF-OUTL-ADJ-COST / BILL-LOS).                       09390008
094000                                                                  09400008
094100     MOVE ZEROES TO DAYS-UPTO-9                                   09410008
094200                    DAYS-OVER-9.                                  09420008
094300                                                                  09430008
094400     IF BILL-LOS > 9                                              09440008
094500        COMPUTE DAYS-OVER-9 = (BILL-LOS - 9)                      09450008
094600        MOVE 9 TO DAYS-UPTO-9                                     09460008
094700     ELSE                                                         09470008
094800        MOVE BILL-LOS TO DAYS-UPTO-9.                             09480008
094900                                                                  09490008
095000     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        09500008
095100            (DAYS-UPTO-9 * (IPF-OUTL-PER-DIEM-AMT * .80)).        09510008
095200                                                                  09520008
095300     IF BILL-LOS > 9                                              09530008
095400        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     09540008
095500                IPF-OUTLIER-PAYMENT +                             09550008
095600       (DAYS-OVER-9 * (IPF-OUTL-PER-DIEM-AMT * .60)).             09560008
095700                                                                  09570008
095800     IF IPF-OUTLIER-PAYMENT = ZEROES                              09580008
095900        MOVE '00' TO IPF-RTC.                                     09590008
096000                                                                  09600008
096100 3050-EXIT.   EXIT.                                               09610008
096200                                                                  09620008
096300 3100-GET-EACH-DAY.                                               09630008
096400                                                                  09640008
096500     COMPUTE IPF-FED-PAYMENT ROUNDED =                            09650008
096600             IPF-FED-PAYMENT + (WK-PER-DIEM-AMT *                 09660008
096700                                  DAY-VALUE2 (SUB)).              09670008
096800                                                                  09680008
096900 3100-EXIT.   EXIT.                                               09690008
097000                                                                  09700008
097100 3300-GET-COMORBIDITY.                                            09710008
097200                                                                  09720008
097300     INITIALIZE SW-CATS.                                          09730008
097400     MOVE BILL-DIAG-PROC-DATA TO WK-COMORBIDITY-DATA.             09740008
097500     MOVE 01.0000 TO HOLDADJ.                                     09750008
097600                                                                  09760008
097700     PERFORM 4000-CAT-SEARCH THRU 4000-EXIT                       09770008
097800       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25                       09780008
097900            OR SW-STOP-CATS = 'Y'.                                09790008
098000                                                                  09800008
098100     MOVE HOLDADJ TO IPF-COMORB-FACTOR.                           09810008
098200                                                                  09820008
098300 3300-EXIT.   EXIT.                                               09830008
098400     EJECT                                                        09840008
098500******************************************************************09850008
098600* EACH CATEGORY CAN ONLY BE HIT ONCE FOR EACH BILL               *09860008
098700******************************************************************09870008
098800 4000-CAT-SEARCH.                                                 09880008
098900                                                                  09890008
099000     IF DDXX (X1) = SPACES                                        09900008
099100         MOVE 'Y'    TO SW-STOP-CATS                              09910008
099200         GO TO 4000-EXIT.                                         09920008
099300                                                                  09930008
099400     PERFORM 4010-CAT1-SEARCH        THRU 4010-EXIT.              09940008
099500     PERFORM 4020-CAT2-SEARCH        THRU 4020-EXIT.              09950008
099600     PERFORM 4030-CAT3-SEARCH        THRU 4030-EXIT.              09960008
099700     PERFORM 4040-CAT4-SEARCH        THRU 4040-EXIT.              09970008
099800     PERFORM 4050-CAT5-SEARCH        THRU 4050-EXIT.              09980008
099900     PERFORM 4060-CAT6-SEARCH        THRU 4060-EXIT.              09990008
100000     PERFORM 4070-CAT7-SEARCH        THRU 4070-EXIT.              10000008
100100     PERFORM 4080-CAT8-SEARCH        THRU 4080-EXIT.              10010008
100200     PERFORM 4090-CAT9-SEARCH        THRU 4090-EXIT.              10020008
100300     PERFORM 4100-CAT10-SEARCH       THRU 4100-EXIT.              10030008
100400     PERFORM 4110-CAT11-SEARCH       THRU 4110-EXIT.              10040008
100500     PERFORM 4120-CAT12-SEARCH       THRU 4120-EXIT.              10050008
100600     PERFORM 4130-CAT13-SEARCH       THRU 4130-EXIT.              10060008
100700     PERFORM 4140-CAT14-SEARCH       THRU 4140-EXIT.              10070008
100800     PERFORM 4150-CAT15-SEARCH       THRU 4150-EXIT.              10080008
100900     PERFORM 4160-CAT16-SEARCH       THRU 4160-EXIT.              10090008
101000     PERFORM 4170-CAT17-SEARCH       THRU 4170-EXIT.              10100008
101100                                                                  10110008
101200 4000-EXIT.                                                       10120008
101300     EXIT.                                                        10130008
101400     EJECT                                                        10140008
101500***************************************************************   10150008
101600* DEVELOPMENTAL DISABILITIES                                  *   10160008
101700***************************************************************   10170008
101800 4010-CAT1-SEARCH.                                                10180008
101900                                                                  10190008
102000     IF SW-CAT1 = 'Y'                                             10200008
102100        GO TO 4010-EXIT.                                          10210008
102200                                                                  10220008
102300     SEARCH ALL CAT1-DATA                                         10230008
102400        AT END                                                    10240008
102500          GO TO 4010-EXIT                                         10250008
102600        WHEN                                                      10260008
102700          CAT1-CODE (IX-CAT1) = DDXX (X1)                         10270008
102800          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.04                10280008
102900          MOVE 'Y' TO SW-CAT1.                                    10290008
103000                                                                  10300008
103100 4010-EXIT.                                                       10310008
103200     EXIT.                                                        10320008
103300     EJECT                                                        10330008
103400***************************************************************   10340008
103500* COAGULATION FACTOR DEFICITS                                 *   10350008
103600***************************************************************   10360008
103700 4020-CAT2-SEARCH.                                                10370008
103800                                                                  10380008
103900     IF SW-CAT2 = 'Y'                                             10390008
104000        GO TO 4020-EXIT.                                          10400008
104100                                                                  10410008
104200     SEARCH ALL CAT2-DATA                                         10420008
104300        AT END                                                    10430008
104400          GO TO 4020-EXIT                                         10440008
104500        WHEN                                                      10450008
104600          CAT2-CODE (IX-CAT2) = DDXX (X1)                         10460008
104700          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                10470008
104800          MOVE 'Y' TO SW-CAT2.                                    10480008
104900                                                                  10490008
105000 4020-EXIT.                                                       10500008
105100     EXIT.                                                        10510008
105200     EJECT                                                        10520008
105300***************************************************************   10530008
105400* TRACHEOSTOMY                                                *   10540008
105500***************************************************************   10550008
105600 4030-CAT3-SEARCH.                                                10560008
105700                                                                  10570008
105800     IF SW-CAT3 = 'Y'                                             10580008
105900        GO TO 4030-EXIT.                                          10590008
106000                                                                  10600008
106100     SEARCH ALL CAT3-DATA                                         10610008
106200        AT END                                                    10620008
106300          GO TO 4030-EXIT                                         10630008
106400        WHEN                                                      10640008
106500          CAT3-CODE (IX-CAT3) = DDXX (X1)                         10650008
106600          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.06                10660008
106700          MOVE 'Y' TO SW-CAT3.                                    10670008
106800                                                                  10680008
106900 4030-EXIT.                                                       10690008
107000     EXIT.                                                        10700008
107100     EJECT                                                        10710008
107200***************************************************************   10720008
107300* RENAL FAILURE, ACUTE                                        *   10730008
107400***************************************************************   10740008
107500 4040-CAT4-SEARCH.                                                10750008
107600                                                                  10760008
107700     IF SW-CAT4 = 'Y'                                             10770008
107800        GO TO 4040-EXIT.                                          10780008
107900                                                                  10790008
108000     SEARCH ALL CAT4-DATA                                         10800008
108100        AT END                                                    10810008
108200          GO TO 4040-EXIT                                         10820008
108300        WHEN                                                      10830008
108400          CAT4-CODE (IX-CAT4) = DDXX (X1)                         10840008
108500          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                10850008
108600          MOVE 'Y' TO SW-CAT4.                                    10860008
108700                                                                  10870008
108800 4040-EXIT.                                                       10880008
108900     EXIT.                                                        10890008
109000     EJECT                                                        10900008
109100***************************************************************   10910008
109200* RENAL FAILURE, CHRONIC     EFFECTIVE 10/01/2005             *   10920008
109300***************************************************************   10930008
109400 4050-CAT5-SEARCH.                                                10940008
109500                                                                  10950008
109600     IF SW-CAT5 = 'Y'                                             10960008
109700        GO TO 4050-EXIT.                                          10970008
109800                                                                  10980008
109900     SEARCH ALL CAT5-DATA                                         10990008
110000        AT END                                                    11000008
110100          GO TO 4050-EXIT                                         11010008
110200        WHEN                                                      11020008
110300          CAT5-CODE (IX-CAT5) = DDXX (X1)                         11030008
110400          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                11040008
110500          MOVE 'Y' TO SW-CAT5.                                    11050008
110600                                                                  11060008
110700 4050-EXIT.                                                       11070008
110800     EXIT.                                                        11080008
110900     EJECT                                                        11090008
111000***************************************************************   11100008
111100* ONCOLOGY TREATMENT - DIAGNOSIS CODES                        *   11110008
111200***************************************************************   11120008
111300 4060-CAT6-SEARCH.                                                11130008
111400                                                                  11140008
111500     IF SW-CAT6 = 'Y'                                             11150008
111600        GO TO 4060-EXIT.                                          11160008
111700                                                                  11170008
111800     SEARCH ALL CAT6-DATA                                         11180008
111900        AT END                                                    11190008
112000          GO TO 4060-EXIT                                         11200008
112100        WHEN                                                      11210008
112200          CAT6-CODE (IX-CAT6) = DDXX (X1)                         11220008
112300          MOVE SPACE TO SW-CAT6P                                  11230008
112400          PERFORM 4065-CAT6P-SEARCH THRU 4065-EXIT                11240008
112500                  VARYING X2 FROM 1 BY 1 UNTIL X2 > 25            11250008
112600                  OR SW-CAT6P = 'Y'.                              11260008
112700                                                                  11270008
112800 4060-EXIT.                                                       11280008
112900     EXIT.                                                        11290008
113000     EJECT                                                        11300008
113100***************************************************************   11310008
113200* ONCOLOGY TREATMENT - PROCEDURE CODES                        *   11320008
113300***************************************************************   11330008
113400 4065-CAT6P-SEARCH.                                               11340008
113500                                                                  11350008
113600     SEARCH ALL CAT6P-DATA                                        11360008
113700        AT END                                                    11370008
113800          GO TO 4065-EXIT                                         11380008
113900        WHEN                                                      11390008
114000          CAT6P-CODE (IX-CAT6P) = SRGX (X2)                       11400008
114100          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                11410008
114200          MOVE 'Y' TO SW-CAT6                                     11420008
114300          MOVE 'Y' TO SW-CAT6P.                                   11430008
114400                                                                  11440008
114500 4065-EXIT.                                                       11450008
114600     EXIT.                                                        11460008
114700     EJECT                                                        11470008
114800***************************************************************   11480008
114900* UNCONTROLLED DIABETES-MELLITUS W OR WO COMPLICATIONS        *   11490008
115000***************************************************************   11500008
115100 4070-CAT7-SEARCH.                                                11510008
115200                                                                  11520008
115300     IF SW-CAT7 = 'Y'                                             11530008
115400        GO TO 4070-EXIT.                                          11540008
115500                                                                  11550008
115600     SEARCH ALL CAT7-DATA                                         11560008
115700        AT END                                                    11570008
115800          GO TO 4070-EXIT                                         11580008
115900        WHEN                                                      11590008
116000          CAT7-CODE (IX-CAT7) = DDXX (X1)                         11600008
116100          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.05                11610008
116200          MOVE 'Y' TO SW-CAT7.                                    11620008
116300                                                                  11630008
116400 4070-EXIT.                                                       11640008
116500     EXIT.                                                        11650008
116600     EJECT                                                        11660008
116700***************************************************************   11670008
116800* SEVERE PROTEIN CALORTIE MALNUTRITION                        *   11680008
116900***************************************************************   11690008
117000 4080-CAT8-SEARCH.                                                11700008
117100                                                                  11710008
117200     IF SW-CAT8 = 'Y'                                             11720008
117300        GO TO 4080-EXIT.                                          11730008
117400                                                                  11740008
117500     SEARCH ALL CAT8-DATA                                         11750008
117600        AT END                                                    11760008
117700          GO TO 4080-EXIT                                         11770008
117800        WHEN                                                      11780008
117900          CAT8-CODE (IX-CAT8) = DDXX (X1)                         11790008
118000          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                11800008
118100          MOVE 'Y' TO SW-CAT8.                                    11810008
118200                                                                  11820008
118300 4080-EXIT.                                                       11830008
118400     EXIT.                                                        11840008
118500     EJECT                                                        11850008
118600***************************************************************   11860008
118700* EATING AND CONDUCT DISORDERS                                *   11870008
118800***************************************************************   11880008
118900 4090-CAT9-SEARCH.                                                11890008
119000                                                                  11900008
119100     IF SW-CAT9 = 'Y'                                             11910008
119200        GO TO 4090-EXIT.                                          11920008
119300                                                                  11930008
119400     SEARCH ALL CAT9-DATA                                         11940008
119500        AT END                                                    11950008
119600          GO TO 4090-EXIT                                         11960008
119700        WHEN                                                      11970008
119800          CAT9-CODE (IX-CAT9) = DDXX (X1)                         11980008
119900          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                11990008
120000          MOVE 'Y' TO SW-CAT9.                                    12000008
120100                                                                  12010008
120200 4090-EXIT.                                                       12020008
120300     EXIT.                                                        12030008
120400     EJECT                                                        12040008
120500***************************************************************   12050008
120600* INFECTIOUS DISEASE                                          *   12060008
120700***************************************************************   12070008
120800 4100-CAT10-SEARCH.                                               12080008
120900                                                                  12090008
121000     IF SW-CAT10 = 'Y'                                            12100008
121100        GO TO 4100-EXIT.                                          12110008
121200                                                                  12120008
121300     SEARCH ALL CAT10-DATA                                        12130008
121400        AT END                                                    12140008
121500          GO TO 4100-EXIT                                         12150008
121600        WHEN                                                      12160008
121700          CAT10-CODE (IX-CAT10) = DDXX (X1)                       12170008
121800          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                12180008
121900          MOVE 'Y' TO SW-CAT10.                                   12190008
122000                                                                  12200008
122100 4100-EXIT.                                                       12210008
122200     EXIT.                                                        12220008
122300     EJECT                                                        12230008
122400***************************************************************   12240008
122500* DRUG AND/OR ALCOHOL INDUCED MENTAL DISORDERS                *   12250008
122600***************************************************************   12260008
122700 4110-CAT11-SEARCH.                                               12270008
122800                                                                  12280008
122900     IF SW-CAT11 = 'Y'                                            12290008
123000        GO TO 4110-EXIT.                                          12300008
123100                                                                  12310008
123200     SEARCH ALL CAT11-DATA                                        12320008
123300        AT END                                                    12330008
123400          GO TO 4110-EXIT                                         12340008
123500        WHEN                                                      12350008
123600          CAT11-CODE (IX-CAT11) = DDXX (X1)                       12360008
123700          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.03                12370008
123800          MOVE 'Y' TO SW-CAT11.                                   12380008
123900                                                                  12390008
124000 4110-EXIT.                                                       12400008
124100     EXIT.                                                        12410008
124200     EJECT                                                        12420008
124300***************************************************************   12430008
124400* CARDIAC CONDITIONS                                          *   12440008
124500***************************************************************   12450008
124600 4120-CAT12-SEARCH.                                               12460008
124700                                                                  12470008
124800     IF SW-CAT12 = 'Y'                                            12480008
124900        GO TO 4120-EXIT.                                          12490008
125000                                                                  12500008
125100     SEARCH ALL CAT12-DATA                                        12510008
125200        AT END                                                    12520008
125300          GO TO 4120-EXIT                                         12530008
125400        WHEN                                                      12540008
125500          CAT12-CODE (IX-CAT12) = DDXX (X1)                       12550008
125600          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                12560008
125700          MOVE 'Y' TO SW-CAT12.                                   12570008
125800                                                                  12580008
125900 4120-EXIT.                                                       12590008
126000     EXIT.                                                        12600008
126100     EJECT                                                        12610008
126200***************************************************************   12620008
126300* GANGRENE                                                    *   12630008
126400***************************************************************   12640008
126500 4130-CAT13-SEARCH.                                               12650008
126600                                                                  12660008
126700     IF SW-CAT13 = 'Y'                                            12670008
126800        GO TO 4130-EXIT.                                          12680008
126900                                                                  12690008
127000     SEARCH ALL CAT13-DATA                                        12700008
127100        AT END                                                    12710008
127200          GO TO 4130-EXIT                                         12720008
127300        WHEN                                                      12730008
127400          CAT13-CODE (IX-CAT13) = DDXX (X1)                       12740008
127500          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.10                12750008
127600          MOVE 'Y' TO SW-CAT13.                                   12760008
127700                                                                  12770008
127800 4130-EXIT.                                                       12780008
127900     EXIT.                                                        12790008
128000     EJECT                                                        12800008
128100***************************************************************   12810008
128200* CHRONIC OBSTRUCTIVE PULMONARY DISEASE - EFFECTIVE 10/01/2005*   12820008
128300***************************************************************   12830008
128400 4140-CAT14-SEARCH.                                               12840008
128500                                                                  12850008
128600     IF SW-CAT14 = 'Y'                                            12860008
128700        GO TO 4140-EXIT.                                          12870008
128800                                                                  12880008
128900*-------------------------------------------------------------*   12890008
129000* FOR COVID-19, VALID ONLY ON OR AFTER 20200401               *   12900008
129100     IF DDXX (X1) = 'U071'                                        12910008
129200        IF BILL-DISCHARGE-DATE < 20200401                         12920008
129300         GO TO 4140-EXIT.                                         12930008
129400*-------------------------------------------------------------*   12940008
129500                                                                  12950008
129600     SEARCH ALL CAT14-DATA                                        12960008
129700        AT END                                                    12970008
129800          GO TO 4140-EXIT                                         12980008
129900        WHEN                                                      12990008
130000          CAT14-CODE (IX-CAT14) = DDXX (X1)                       13000008
130100          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                13010008
130200          MOVE 'Y' TO SW-CAT14.                                   13020008
130300                                                                  13030008
130400 4140-EXIT.                                                       13040008
130500     EXIT.                                                        13050008
130600     EJECT                                                        13060008
130700***************************************************************   13070008
130800* ARTIFICIAL OPENINGS - DIGESTIVE AND URINARY                 *   13080008
130900***************************************************************   13090008
131000 4150-CAT15-SEARCH.                                               13100008
131100                                                                  13110008
131200     IF SW-CAT15 = 'Y'                                            13120008
131300        GO TO 4150-EXIT.                                          13130008
131400                                                                  13140008
131500     SEARCH ALL CAT15-DATA                                        13150008
131600        AT END                                                    13160008
131700          GO TO 4150-EXIT                                         13170008
131800        WHEN                                                      13180008
131900          CAT15-CODE (IX-CAT15) = DDXX (X1)                       13190008
132000          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.08                13200008
132100          MOVE 'Y' TO SW-CAT15.                                   13210008
132200                                                                  13220008
132300 4150-EXIT.                                                       13230008
132400     EXIT.                                                        13240008
132500     EJECT                                                        13250008
132600***************************************************************   13260008
132700* SEVERE MUSCLOSKELETAL AND CONNECTIVE TISSUE                 *   13270008
132800***************************************************************   13280008
132900 4160-CAT16-SEARCH.                                               13290008
133000                                                                  13300008
133100     IF SW-CAT16 = 'Y'                                            13310008
133200        GO TO 4160-EXIT.                                          13320008
133300                                                                  13330008
133400     SEARCH ALL CAT16-DATA                                        13340008
133500        AT END                                                    13350008
133600          GO TO 4160-EXIT                                         13360008
133700        WHEN                                                      13370008
133800          CAT16-CODE (IX-CAT16) = DDXX (X1)                       13380008
133900          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.09                13390008
134000          MOVE 'Y' TO SW-CAT16.                                   13400008
134100                                                                  13410008
134200 4160-EXIT.                                                       13420008
134300     EXIT.                                                        13430008
134400     EJECT                                                        13440008
134500***************************************************************   13450008
134600* POISONING                                                   *   13460008
134700***************************************************************   13470008
134800 4170-CAT17-SEARCH.                                               13480008
134900                                                                  13490008
135000     IF SW-CAT17 = 'Y'                                            13500008
135100        GO TO 4170-EXIT.                                          13510008
135200                                                                  13520008
135300     SEARCH ALL CAT17-DATA                                        13530008
135400        AT END                                                    13540008
135500          GO TO 4170-EXIT                                         13550008
135600        WHEN                                                      13560008
135700          CAT17-CODE (IX-CAT17) = DDXX (X1)                       13570008
135800          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                13580008
135900          MOVE 'Y' TO SW-CAT17.                                   13590008
136000                                                                  13600008
136100 4170-EXIT.                                                       13610008
136200     EXIT.                                                        13620008
136300                                                                  13630008
136400***************************************************************   13640008
136500******       L A S T   S O U R C E   S T A T E M E N T    *****   13650008
136600***************************************************************   13660008
