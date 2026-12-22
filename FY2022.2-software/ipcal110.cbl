000100 IDENTIFICATION DIVISION.                                         00010007
000200 PROGRAM-ID.    IPCAL110.                                         00020007
000300*AUTHOR.        CMS.                                              00030010
000400*REMARKS.       CMS.                                              00040007
000410******************************************************************00041007
000420*  FIRST IPF STARTED 01/01/2005 AND WILL RUN FOR 18MTHS          *00042007
000430*  NEW IPF YEAR WILL START IN JULY OF ANY GIVEN YEAR             *00043007
000440******************************************************************00044007
000450*  CHANGE IN THIS PROGRAM ARE:                                   *00045007
000460*                                                                *00046007
000470*  MOVE 0665.71  TO IPF-BUDGNUT-RATE-AMT.                        *00047007
000480*  MOVE 0286.60  TO IPF-ECT-RATE-AMT.                            *00048007
000490*  MOVE 6372.00  TO IPF-OUTL-THRES-AMT.                          *00049007
000500*  MOVE 0.75400  TO IPF-LABOR-SHARE.                             *00050007
000600*  MOVE 0.24600  TO IPF-NLABOR-SHARE.                            *00060007
000610*                                                                *00061007
000620******************************************************************00062007
000630 DATE-COMPILED.                                                   00063007
000640 ENVIRONMENT DIVISION.                                            00064007
000650 CONFIGURATION SECTION.                                           00065007
000660 SOURCE-COMPUTER.            IBM-370.                             00066007
000670 OBJECT-COMPUTER.            IBM-370.                             00067007
000680 INPUT-OUTPUT  SECTION.                                           00068007
000690 FILE-CONTROL.                                                    00069007
000700     EJECT                                                        00070007
000800 DATA DIVISION.                                                   00080007
000900 FILE SECTION.                                                    00090007
001000                                                                  00100007
001100 WORKING-STORAGE SECTION.                                         00110007
001200 01  W-STORAGE-REF                  PIC X(46)  VALUE              00120007
001300     'IPCAL110      - W O R K I N G   S T O R A G E'.             00130007
001400 01  CAL-VERSION                    PIC X(05)  VALUE 'C11.0'.     00140007
001500***************************************************************   00150007
001600***************************************************************   00160007
001700 01  SUB                     PIC 999   VALUE 0.                   00170007
001800 01  SUB2                    PIC 999   VALUE 0.                   00180007
001900 01  DAYS-UPTO-21            PIC 9(05) VALUE 0.                   00190007
002000 01  DAYS-OVER-21            PIC 9(05) VALUE 0.                   00200007
002100 01  DAYS-UPTO-9             PIC 9(05) VALUE 0.                   00210007
002200 01  DAYS-OVER-9             PIC 9(05) VALUE 0.                   00220007
002300 01  X1                      PIC 9(05)  COMP SYNC VALUE 0.        00230007
002400 01  X2                      PIC 9(05)  COMP SYNC VALUE 0.        00240007
002500 01  HOLDADJ                 PIC 9(02)V9(4)  COMP SYNC VALUE 0.   00250007
002600 01  WK-FED-PORTION          PIC 9(07)V9(2)  VALUE 0.             00260007
002700 01  WK-TEACH-PORTION        PIC 9(07)V9(2)  VALUE 0.             00270007
002800 01  WK-PER-DIEM-AMT         PIC 9(07)V9(2)  VALUE 0.             00280007
002900 01  WK-ADJ-PER-DIEM-STEP1   PIC 9(07)V9(2)  VALUE 0.             00290007
003000 01  WK-ADJ-PER-DIEM-STEP2   PIC 9(07)V9(2)  VALUE 0.             00300007
003100                                                                  00310007
003200******************************************************************00320007
003300***    INREC IS A SKEL OF FILE TO BE USED   FOR TESTING ONLY      00330007
003400*          OR IT IS THE CODE PASSED FROM PRICER                   00340007
003500***************************************************************   00350007
003600                                                                  00360007
003700 01  WK-COMORBIDITY-DATA.                                         00370007
003800     05  DDX.                                                     00380007
003900         10  DDXX         OCCURS 25 TIMES.                        00390008
004000             20 WK-DDXX1     PIC X.                               00400007
004100             20 WK-DDXX2     PIC X.                               00410007
004200             20 WK-DDXX3     PIC X.                               00420007
004300             20 WK-DDXX4     PIC X.                               00430007
004400             20 WK-DDXX5     PIC X.                               00440007
004500             20 WK-DDXX6     PIC X.                               00450007
004600             20 WK-DDXX7     PIC X.                               00460007
004700     05  SRG.                                                     00470007
004800         10  SRGX         PIC X(07)  OCCURS 25 TIMES.             00480008
004900                                                                  00490007
005000 01  OUT-DDXX-ZERO.                                               00500007
005100     05  OUT-Z-DDXX1          PIC X.                              00510007
005200     05  OUT-Z-DDXX2          PIC X.                              00520007
005300     05  OUT-Z-DDXX3          PIC X.                              00530007
005400     05  OUT-Z-DDXX4          PIC X.                              00540007
005500     05  OUT-Z-DDXX5          PIC X.                              00550007
005600     05  OUT-Z-DDXX6          PIC X.                              00560007
005700     05  OUT-Z-DDXX7          PIC X.                              00570007
005800*******************************************************           00580007
005900***************************************************************   00590007
006000***************************************************************   00600007
006100 01  DRG-FACTOR-TABLE.                                            00610007
006200     02  TB-DRG-DATA.                                             00620007
006300         10  FILLER      PIC X(07) VALUE '056 105'.               00630007
006400         10  FILLER      PIC X(07) VALUE '057 105'.               00640007
006500         10  FILLER      PIC X(07) VALUE '080 107'.               00650007
006600         10  FILLER      PIC X(07) VALUE '081 107'.               00660007
006700         10  FILLER      PIC X(07) VALUE '876 122'.               00670007
006800         10  FILLER      PIC X(07) VALUE '880 105'.               00680007
006900         10  FILLER      PIC X(07) VALUE '881 099'.               00690007
007000         10  FILLER      PIC X(07) VALUE '882 102'.               00700007
007100         10  FILLER      PIC X(07) VALUE '883 102'.               00710007
007200         10  FILLER      PIC X(07) VALUE '884 103'.               00720007
007300         10  FILLER      PIC X(07) VALUE '885 100'.               00730007
007400         10  FILLER      PIC X(07) VALUE '886 099'.               00740007
007500         10  FILLER      PIC X(07) VALUE '887 092'.               00750007
007600         10  FILLER      PIC X(07) VALUE '894 097'.               00760007
007700         10  FILLER      PIC X(07) VALUE '895 102'.               00770007
007800         10  FILLER      PIC X(07) VALUE '896 088'.               00780007
007900         10  FILLER      PIC X(07) VALUE '897 088'.               00790007
008000     02  TB-DRG-DATA2 REDEFINES TB-DRG-DATA OCCURS 17             00800007
008100             ASCENDING KEY IS TB-DRG-CODE                         00810007
008200             INDEXED BY DRGSUB.                                   00820007
008300          05  TB-DRG-CODE           PIC XXX.                      00830007
008400          05  TB-DRG-ADJUSTMENTS  OCCURS 1.                       00840007
008500              10  FILLER            PIC X.                        00850007
008600              10  TB-DRG-FACTOR     PIC 9V99.                     00860007
008700                                                                  00870007
008800***************************************************************   00880007
008900***************************************************************   00890007
009000 01  CODE-FIRST-TABLE.                                            00900007
009100     02  TB-FST-DATA.                                             00910007
009200         10  FILLER      PIC X(11) VALUE '2900    103'.           00920007
009300         10  FILLER      PIC X(11) VALUE '29010   103'.           00930007
009400         10  FILLER      PIC X(11) VALUE '29011   103'.           00940007
009500         10  FILLER      PIC X(11) VALUE '29012   103'.           00950007
009600         10  FILLER      PIC X(11) VALUE '29013   103'.           00960007
009700         10  FILLER      PIC X(11) VALUE '29020   103'.           00970007
009800         10  FILLER      PIC X(11) VALUE '29021   103'.           00980007
009900         10  FILLER      PIC X(11) VALUE '2903    103'.           00990007
010000         10  FILLER      PIC X(11) VALUE '29040   103'.           01000007
010100         10  FILLER      PIC X(11) VALUE '29041   103'.           01010007
010200         10  FILLER      PIC X(11) VALUE '29042   103'.           01020007
010300         10  FILLER      PIC X(11) VALUE '29043   103'.           01030007
010400         10  FILLER      PIC X(11) VALUE '2908    103'.           01040007
010500         10  FILLER      PIC X(11) VALUE '2909    103'.           01050007
010600         10  FILLER      PIC X(11) VALUE '2930    105'.           01060007
010700         10  FILLER      PIC X(11) VALUE '2931    105'.           01070007
010800         10  FILLER      PIC X(11) VALUE '29381   103'.           01080007
010900         10  FILLER      PIC X(11) VALUE '29382   103'.           01090007
011000         10  FILLER      PIC X(11) VALUE '29383   103'.           01100007
011100         10  FILLER      PIC X(11) VALUE '29384   103'.           01110007
011200         10  FILLER      PIC X(11) VALUE '29389   103'.           01120007
011300         10  FILLER      PIC X(11) VALUE '2939    105'.           01130007
011400         10  FILLER      PIC X(11) VALUE '2940    103'.           01140007
011500         10  FILLER      PIC X(11) VALUE '29410   103'.           01150007
011600         10  FILLER      PIC X(11) VALUE '29411   103'.           01160007
011700         10  FILLER      PIC X(11) VALUE '30789   102'.           01170007
011800     02  TB-FST-DATA2 REDEFINES TB-FST-DATA OCCURS 26             01180007
011900             ASCENDING KEY IS TB-FST-CODE                         01190007
012000             INDEXED BY FSTSUB.                                   01200007
012100          05  TB-FST-CODE           PIC X(07).                    01210007
012200          05  TB-FST-ADJUSTMENTS  OCCURS 1.                       01220007
012300              10  FILLER            PIC X.                        01230007
012400              10  TB-FST-FACTOR     PIC 9V99.                     01240007
012500                                                                  01250007
012600***************************************************************   01260007
012700***************************************************************   01270007
012800 01  DAY-ADJUSTMENTS.                                             01280007
012900     02  DAY-VALUES.                                              01290007
013000         10  DAY1        PIC XXX  VALUE '000'.                    01300007
013100         10  DAY2        PIC XXX  VALUE '112'.                    01310007
013200         10  DAY3        PIC XXX  VALUE '108'.                    01320007
013300         10  DAY4        PIC XXX  VALUE '105'.                    01330007
013400         10  DAY5        PIC XXX  VALUE '104'.                    01340007
013500         10  DAY6        PIC XXX  VALUE '102'.                    01350007
013600         10  DAY7        PIC XXX  VALUE '101'.                    01360007
013700         10  DAY8        PIC XXX  VALUE '101'.                    01370007
013800         10  DAY9        PIC XXX  VALUE '100'.                    01380007
013900         10  DAY10       PIC XXX  VALUE '100'.                    01390007
014000         10  DAY11       PIC XXX  VALUE '099'.                    01400007
014100         10  DAY12       PIC XXX  VALUE '099'.                    01410007
014200         10  DAY13       PIC XXX  VALUE '099'.                    01420007
014300         10  DAY14       PIC XXX  VALUE '099'.                    01430007
014400         10  DAY15       PIC XXX  VALUE '098'.                    01440007
014500         10  DAY16       PIC XXX  VALUE '097'.                    01450007
014600         10  DAY17       PIC XXX  VALUE '097'.                    01460007
014700         10  DAY18       PIC XXX  VALUE '096'.                    01470007
014800         10  DAY19       PIC XXX  VALUE '095'.                    01480007
014900         10  DAY20       PIC XXX  VALUE '095'.                    01490007
015000         10  DAY21       PIC XXX  VALUE '095'.                    01500007
015100         10  DAY21-OVER  PIC XXX  VALUE '092'.                    01510007
015200     02  DAY-VALUES2 REDEFINES DAY-VALUES OCCURS 22.              01520007
015300         10 DAY-VALUE2   PIC 9V99.                                01530007
015400                                                                  01540007
015500 LINKAGE SECTION.                                                 01550007
015600***************************************************************   01560007
015700*                 * * * * * * * * *                           *   01570007
015800                                                                  01580007
015900***************************************************************   01590007
016000*    THIS DATA IS CALCULATED BY THIS PPCAL  SUBROUTINE        *   01600007
016100*    AND PASSED BACK TO THE CALLING PROGRAM                   *   01610007
016200*            RETURN CODE VALUES (IPF-RTC)                     *   01620007
016300*                                                             *   01630007
016400*            IPF-RTC 00-49 = HOW THE BILL WAS PAID            *   01640007
016500*                                                             *   01650007
016600*                                                             *   01660007
016700*              00 = PAID NORMAL IPF PAYMENT                   *   01670007
016800*                                                             *   01680007
016900*              02 = PAID AS A COST-OUTLIER.                   *   01690007
017000*                                                             *   01700007
017100*                                                             *   01710007
017200*            IPF-RTC 50-99 = WHY THE BILL WAS NOT PAID        *   01720007
017300*              51 = NO PROVIDER SPECIFIC INFO FOUND           *   01730007
017400*              52 = INVALID CBSA# IN PROVIDER FILE            *   01740007
017500*                   OR INVALID WAGE INDEX                     *   01750007
017600*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *   01760007
017700*              54 = BILL-DRG INVALID                              01770007
017800*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *   01780007
017900*                                      OR                     *   01790007
018000*                   DISCHARGE DATE < CBSA EFF START DATE      *   01800007
018100*                                      OR                     *   01810007
018200*                   DISCHARGE DATE > 20060630 START CBSA AND  *   01820007
018300*                 SELECTED PROV EFF DATE < 20060701 START CBSA*   01830007
018400*                   FOR PPS                                   *   01840007
018500*              56 = INVALID LENGTH OF STAY                    *   01850007
018600*              57 = INVALID AGE                               *   01860007
018700*              58 = INVALID PPS FED BLEND INDICATOR           *   01870007
018800*              98 = CANNOT PROCESS BILL OUTSIDE THIS VERSION  *   01880007
018900***************************************************************   01890007
019000*******************************************************           01900007
019100*    PASSED FROM IPDRV                                *           01910007
019200*******************************************************           01920007
019300 01  BILL-INPUT-DATA.                                             01930007
019400     05  BILL-IN-DATA.                                            01940007
019500         10  BILL-NPI-NUMBER.                                     01950007
019600             15  BILL-NPI            PIC X(08).                   01960007
019700             15  BILL-NPI-FILLER     PIC X(02).                   01970007
019800         10  BILL-PROVIDER-NO        PIC X(06).                   01980007
019900         10  BILL-HIC-NO             PIC X(12).                   01990007
020000         10  BILL-DISCHARGE-DATE.                                 02000007
020100             15  BILL-D-CC           PIC 9(02).                   02010007
020200             15  BILL-D-YY           PIC 9(02).                   02020007
020300             15  BILL-D-MM           PIC 9(02).                   02030007
020400             15  BILL-D-DD           PIC 9(02).                   02040007
020500         10  BILL-PATIENT-STATUS     PIC X(02).                   02050007
020600         10  BILL-AGE                PIC 9(03).                   02060007
020700         10  BILL-DRG                PIC 9(03).                   02070007
020800         10  BILL-LOS                PIC 9(05).                   02080007
020900         10  BILL-OUTL-OCCUR-IND     PIC X(01).                   02090007
021000         10  BILL-SRC-OF-ADMISSION   PIC X(01).                   02100007
021100         10  BILL-ECT-NO-OF-UNITS    PIC 9(03).                   02110007
021200         10  BILL-CHARGES-CLAIMED    PIC 9(07)V9(02).             02120007
021300         10  BILL-DIAG-PROC-DATA.                                 02130007
021400             15  BILL-OTHER-DIAG-DATA   OCCURS 25 TIMES.          02140008
021500                 20  BILL-DDXX-1ST     PIC X.                     02150007
021600                 20  FILLER            PIC X(06).                 02160007
021700             15  BILL-OTHER-PROC-DATA PIC x(07)  OCCURS 25 TIMES. 02170008
021710         10  BILL-PRIOR-DAYS           PIC 9(03).                 02171008
021800*******************************************************           02180007
021900*    PASSED AND RETURNED BY IPCAL                     *           02190007
022000*******************************************************           02200007
022100 01  IPF-DATA-VARIABLES.                                          02210007
022200         10  IPF-RTC                 PIC 9(02).                   02220007
022300         10  IPF-MSA-CBSA            PIC X(05).                   02230007
022400         10  IPF-MSA-CODE REDEFINES IPF-MSA-CBSA.                 02240007
022500             15  IPF-MSA             PIC X(04).                   02250007
022600             15  FILLER              PIC X.                       02260007
022700         10  IPF-CBSA-CODE REDEFINES IPF-MSA-CBSA.                02270007
022800             15  IPF-CBSA            PIC X(05).                   02280007
022900         10  IPF-WAGE-INDEX          PIC 9(02)V9(04).             02290007
023000         10  IPF-LABOR-SHARE         PIC 9(01)V9(05).             02300007
023100         10  IPF-NLABOR-SHARE        PIC 9(01)V9(05).             02310007
023200         10  IPF-COLA                PIC 9(01)V9(03).             02320007
023300         10  IPF-STD-FACTOR          PIC 9(01)V9(05).             02330007
023400         10  IPF-COMORB-FACTOR       PIC 9(01)V9(05).             02340007
023500         10  IPF-AGE-ADJ             PIC 9(01)V9(02).             02350007
023600         10  IPF-DRG-FACTOR          PIC 9(01)V9(02).             02360007
023700         10  IPF-GEO-RURAL-ADJ       PIC 9(01)V9(02).             02370007
023800         10  IPF-EMERG-ADJ           PIC 9(01)V9(02).             02380007
023900         10  IPF-TEACH-ADJ           PIC 9(01)V9(02).             02390007
024000         10  IPF-FED-PPS-BLEND-IND   PIC X.                       02400007
024100         10  IPF-CAL-VERSION         PIC X(05).                   02410007
024200         10  FILLER                  PIC X(12).                   02420007
024300                                                                  02430007
024400*******************************************************           02440007
024500*    PASSED AND RETURNED BY IPCAL                     *           02450007
024600*******************************************************           02460007
024700 01  IPF-ADDITIONAL-VARIABLES.                                    02470007
024800     02  IPF-MF-VARIABLES.                                        02480007
024900         10  IPF-100PCT-STOPLOS-AMT      PIC 9(07)V9(02).         02490007
025000         10  IPF-TOT-PAYMENT             PIC 9(07)V9(02).         02500007
025100         10  IPF-FED-PAYMENT             PIC 9(07)V9(02).         02510007
025200         10  IPF-FAC-PAYMENT             PIC 9(07)V9(02).         02520007
025300         10  IPF-ECT-PAYMENT             PIC 9(07)V9(02).         02530007
025400         10  IPF-OUTLIER-PAYMENT         PIC 9(07)V9(02).         02540007
025500         10  IPF-OUTL-COST               PIC 9(07)V9(02).         02550007
025600         10  IPF-OUTL-ADJ-COST           PIC 9(07)V9(02).         02560007
025700         10  IPF-OUTL-PER-DIEM-AMT       PIC 9(07)V9(02).         02570007
025800         10  IPF-OUTL-THRES-AMT          PIC 9(07)V9(02).         02580007
025900         10  IPF-OUTL-THRES-ADJ-AMT      PIC 9(07)V9(02).         02590007
026000         10  IPF-ADJUSTED-PER-DIEM-AMT   PIC 9(07)V9(02).         02600007
026100         10  IPF-WAGE-ADJ-AMT            PIC 9(07)V9(02).         02610007
026200         10  IPF-LABOR-BASE-AMT          PIC 9(07)V9(05).         02620007
026300         10  IPF-NLABOR-BASE-AMT         PIC 9(07)V9(05).         02630007
026400         10  IPF-OUTL-LABOR-BASE-AMT     PIC 9(07)V9(05).         02640007
026500         10  IPF-OUTL-NLABOR-BASE-AMT    PIC 9(07)V9(05).         02650007
026600         10  IPF-BUDGNUT-RATE-AMT        PIC 9(05)V9(02).         02660007
026700         10  IPF-ECT-RATE-AMT            PIC 9(05)V9(02).         02670007
026800         10  IPF-TEACH-PAYMENT           PIC 9(07)V9(02).         02680007
026900         10  FILLER                      PIC X(01).               02690007
027000      02 IPF-PC-VARIABLES.                                        02700007
027100         10  IPF-PC-DATA                 PIC X(44).               02710007
027200                                                                  02720007
027300 01  PRICER-OPT-VERS-SW.                                          02730007
027400     02  PRICER-OPTION-SW          PIC X(01).                     02740007
027500         88  VARIABLES                  VALUE 'S'.                02750007
027600         88  PROV-RECORD-PASSED         VALUE 'P'.                02760007
027700         88  ALL-TABLES-PASSED          VALUE 'B'.                02770007
027800         88  PC-PRICER                  VALUE 'C'.                02780007
027900     02  IPF-VERSIONS.                                            02790007
028000         10  IPDRV-VERSION         PIC X(05).                     02800007
028100                                                                  02810007
028200**************************************************************    02820007
028300*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BACK FROM *    02830007
028400*      THE IPCAL056 PROGRAM FOR PROCESSING                   *    02840007
028500**************************************************************    02850007
028600 01  PROV-NEW-HOLD.                                               02860007
028700     02  PROV-NEWREC-HOLD1.                                       02870007
028800         05  P-NEW-NPI10.                                         02880007
028900             10  P-NEW-NPI8             PIC X(08).                02890007
029000             10  P-NEW-NPI-FILLER       PIC X(02).                02900007
029100         05  P-NEW-PROVIDER-NO.                                   02910007
029200             88  P-NEW-DSH-ADJ-PROVIDERS                          02920007
029300                             VALUE '180049' '190044' '190144'     02930007
029400                                   '190191' '330047' '340085'     02940007
029500                                   '370016' '370149' '420043'.    02950007
029600             10  P-NEW-STATE            PIC 9(02).                02960007
029700             10  FILLER                 PIC X(04).                02970007
029800         05  P-NEW-DATE-DATA.                                     02980007
029900             10  P-NEW-EFF-DATE.                                  02990007
030000                 15  P-NEW-EFF-DT-CC    PIC 9(02).                03000007
030100                 15  P-NEW-EFF-DT-YY    PIC 9(02).                03010007
030200                 15  P-NEW-EFF-DT-MM    PIC 9(02).                03020007
030300                 15  P-NEW-EFF-DT-DD    PIC 9(02).                03030007
030400             10  P-NEW-FY-BEGIN-DATE.                             03040007
030500                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).                03050007
030600                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).                03060007
030700                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).                03070007
030800                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).                03080007
030900             10  P-NEW-REPORT-DATE.                               03090007
031000                 15  P-NEW-REPORT-DT-CC PIC 9(02).                03100007
031100                 15  P-NEW-REPORT-DT-YY PIC 9(02).                03110007
031200                 15  P-NEW-REPORT-DT-MM PIC 9(02).                03120007
031300                 15  P-NEW-REPORT-DT-DD PIC 9(02).                03130007
031400             10  P-NEW-TERMINATION-DATE.                          03140007
031500                 15  P-NEW-TERM-DT-CC   PIC 9(02).                03150007
031600                 15  P-NEW-TERM-DT-YY   PIC 9(02).                03160007
031700                 15  P-NEW-TERM-DT-MM   PIC 9(02).                03170007
031800                 15  P-NEW-TERM-DT-DD   PIC 9(02).                03180007
031900         05  P-NEW-WAIVER-CODE          PIC X(01).                03190007
032000             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              03200007
032100         05  P-NEW-INTER-NO             PIC 9(05).                03210007
032200         05  P-NEW-PROVIDER-TYPE        PIC X(02).                03220007
032300             88  P-N-SOLE-COMMUNITY-PROV    VALUE '01' '11'.      03230007
032400             88  P-N-REFERRAL-CENTER        VALUE '07' '11'       03240007
032500                                                  '15' '17'       03250007
032600                                                  '22'.           03260007
032700             88  P-N-INDIAN-HEALTH-SERVICE  VALUE '08'.           03270007
032800             88  P-N-REDESIGNATED-RURAL-YR1 VALUE '09'.           03280007
032900             88  P-N-REDESIGNATED-RURAL-YR2 VALUE '10'.           03290007
033000             88  P-N-SOLE-COM-REF-CENT      VALUE '11'.           03300007
033100             88  P-N-MDH-REBASED-FY90       VALUE '14' '15'.      03310007
033200             88  P-N-MDH-RRC-REBASED-FY90   VALUE '15'.           03320007
033300             88  P-N-SCH-REBASED-FY90       VALUE '16' '17'.      03330007
033400             88  P-N-SCH-RRC-REBASED-FY90   VALUE '17'.           03340007
033500             88  P-N-MEDICAL-ASSIST-FACIL   VALUE '18'.           03350007
033600             88  P-N-EACH                   VALUE '21' '22'.      03360007
033700             88  P-N-EACH-REFERRAL-CENTER   VALUE '22'.           03370007
033800             88  P-N-NHCMQ-II-SNF           VALUE '32'.           03380007
033900             88  P-N-NHCMQ-III-SNF          VALUE '33'.           03390007
034000         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).                03400007
034100             88  P-N-NEW-ENGLAND            VALUE  1.             03410007
034200             88  P-N-MIDDLE-ATLANTIC        VALUE  2.             03420007
034300             88  P-N-SOUTH-ATLANTIC         VALUE  3.             03430007
034400             88  P-N-EAST-NORTH-CENTRAL     VALUE  4.             03440007
034500             88  P-N-EAST-SOUTH-CENTRAL     VALUE  5.             03450007
034600             88  P-N-WEST-NORTH-CENTRAL     VALUE  6.             03460007
034700             88  P-N-WEST-SOUTH-CENTRAL     VALUE  7.             03470007
034800             88  P-N-MOUNTAIN               VALUE  8.             03480007
034900             88  P-N-PACIFIC                VALUE  9.             03490007
035000         05  P-NEW-CURRENT-DIV   REDEFINES                        03500007
035100                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).         03510007
035200             88  P-N-VALID-CENSUS-DIV    VALUE 1 THRU 9.          03520007
035300         05  P-NEW-MSA-DATA.                                      03530007
035400             10  P-NEW-CHG-CODE-INDEX       PIC X.                03540007
035500             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 03550007
035600             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   03560007
035700                             P-NEW-GEO-LOC-MSAX  PIC 9(04).       03570007
035800             10  P-NEW-GEO REDEFINES                              03580007
035900                                 P-NEW-GEO-LOC-MSAX.              03590007
036000                 15  P-NEW-GEO-RURAL-1ST.                         03600007
036100                     20  P-NEW-GEO-RURAL  PIC XX.                 03610007
036200                         88  P-NEW-GEO-MSAX-RURAL VALUE '  '.     03620007
036300                 15  P-NEW-GEO-RURAL-2ND        PIC XX.           03630007
036400             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 03640007
036500             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 03650007
036600             10  P-NEW-STAND-AMT-LOC-MSA9                         03660007
036700       REDEFINES P-NEW-STAND-AMT-LOC-MSA.                         03670007
036800                 15  P-NEW-RURAL-1ST.                             03680007
036900                     20  P-NEW-STAND-RURAL  PIC XX.               03690007
037000                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    03700007
037100                 15  P-NEW-RURAL-2ND        PIC XX.               03710007
037200         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                    03720007
037300                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           03730007
037400                 88  P-NEW-SCH-YR82       VALUE   '82'.           03740007
037500                 88  P-NEW-SCH-YR87       VALUE   '87'.           03750007
037600         05  P-NEW-LUGAR                    PIC X.                03760007
037700         05  P-NEW-TEMP-RELIEF-IND          PIC X.                03770007
037800         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                03780007
037900         05  FILLER                         PIC X(05).            03790007
038000     02  PROV-NEWREC-HOLD2.                                       03800007
038100         05  P-NEW-VARIABLES.                                     03810007
038200             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).        03820007
038300             10  P-NEW-COLA              PIC  9(01)V9(03).        03830007
038400             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).        03840007
038500             10  P-NEW-BED-SIZE          PIC  9(05).              03850007
038600             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).        03860007
038700             10  P-NEW-CMI               PIC  9(01)V9(04).        03870007
038800             10  P-NEW-SSI-RATIO         PIC  V9(04).             03880007
038900             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).             03890007
039000             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).              03900007
039100             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).        03910007
039200             10  P-NEW-DSH-PERCENT       PIC  V9(04).             03920007
039300             10  P-NEW-FYE-DATE          PIC  X(08).              03930007
039400         05  P-NEW-CBSA-DATA.                                     03940007
039500             10  P-NEW-CBSA-SPEC-PAY-IND   PIC X.                 03950007
039600             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.                 03960007
039700             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.  03970007
039800             10  P-NEW-CBSA-GEO-LOCX REDEFINES                    03980007
039900                 P-NEW-CBSA-GEO-LOC.                              03990007
040000                 15  P-NEW-CBSA-GEO-RURAL-1ST.                    04000007
040100                     20  P-NEW-CBSA-GEO-RURAL  PIC XXX.           04010007
040200                         88  P-NEW-CBSA-GEO-RURAL-CHECK           04020007
040300                             VALUE '   '.                         04030007
040400                 15  P-NEW-CBSA-GEO-RURAL-2ND PIC XX.             04040007
040500             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.  04050007
040600             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.  04060007
040700             10  P-NEW-CBSA-SPEC-WI        PIC 9(02)V9(04).       04070007
040800             10  P-NEW-CBSA-SPEC-WI-N  REDEFINES                  04080007
040900                 P-NEW-CBSA-SPEC-WI        PIC 9(06).             04090007
041000     02  PROV-NEWREC-HOLD3.                                       04100007
041100         05  P-NEW-PASS-AMT-DATA.                                 04110007
041200             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.          04120007
041300             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.          04130007
041400             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.          04140007
041500             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          04150007
041600         05  P-NEW-CAPI-DATA.                                     04160007
041700             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 04170007
041800             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          04180007
041900             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          04190007
042000             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        04200007
042100             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             04210007
042200             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 04220007
042300             15  P-NEW-CAPI-IME            PIC 9V9999.            04230007
042400             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          04240007
042500             15  P-VAL-BASED-PURCH-SCORE    PIC 9V999.            04250007
042600         05  FILLER                         PIC X(18).            04260007
042700******************************************************************04270007
042800                                                                  04280007
042900 01  WAGE-INDEX-RECORD.                                           04290007
043000     05  W-CBSA              PIC 9(5).                            04300007
043100     05  W-SIZE              PIC X(01).                           04310007
043200         88  LARGE-URBAN       VALUE 'L'.                         04320007
043300         88  OTHER-URBAN       VALUE 'O'.                         04330007
043400         88  ALL-RURAL         VALUE 'R'.                         04340007
043500     05  W-CBSA-EFF-DATE     PIC 9(8).                            04350007
043600     05  FILLER              PIC X.                               04360007
043700     05  W-CBSA-WAGE-INDEX   PIC S9(02)V9(04).                    04370007
043800     05  FILLER              PIC S9(02)V9(04).                    04380007
043900     EJECT                                                        04390007
044000 PROCEDURE DIVISION  USING BILL-INPUT-DATA                        04400007
044100                           IPF-DATA-VARIABLES                     04410007
044200                           IPF-ADDITIONAL-VARIABLES               04420007
044300                           PRICER-OPT-VERS-SW                     04430007
044400                           PROV-NEW-HOLD                          04440007
044500                           WAGE-INDEX-RECORD.                     04450007
044600                                                                  04460007
044700***************************************************************   04470007
044800*    PROCESSING:                                              *   04480007
044900*        A. WILL PROCESS CASES BASED ON DISCHARGE DATE        *   04490007
045000*        B. INITIALIZE IPCAL  HOLD VARIABLES.                 *   04500007
045100*        C. EDIT THE DATA PASSED FROM THE BILL BEFORE         *   04510007
045200*           ATTEMPTING TO CALCULATE IPF. IF THIS BILL         *   04520007
045300*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *   04530007
045400*           GOBACK.                                           *   04540007
045500*        D. ASSEMBLE PRICING COMPONENTS.                      *   04550007
045600*        E. CALCULATE THE PRICE.                              *   04560007
045700***************************************************************   04570007
045800                                                                  04580007
045900     PERFORM 0200-MAINLINE-CONTROL THRU 0200-EXIT.                04590007
046000                                                                  04600007
046100     MOVE CAL-VERSION  TO  IPF-CAL-VERSION.                       04610007
046200                                                                  04620007
046300     GOBACK.                                                      04630007
046400                                                                  04640007
046500 0200-MAINLINE-CONTROL.                                           04650007
046600                                                                  04660007
046700     PERFORM 1000-EDIT-THE-BILL-INFO.                             04670007
046800                                                                  04680007
046900     IF  IPF-RTC = 00                                             04690007
047000         PERFORM 2000-ASSEMBLE-PPS-VARIABLES THRU                 04700007
047100                 2000-EXIT                                        04710007
047200         PERFORM 3000-CALC-PAYMENT THRU                           04720007
047300                 3000-EXIT.                                       04730007
047400                                                                  04740007
047500                                                                  04750007
047600                                                                  04760007
047700 0200-EXIT.   EXIT.                                               04770007
047800                                                                  04780007
047900 1000-EDIT-THE-BILL-INFO.                                         04790007
048000***************************************************************   04800007
048100*    BILL DATA EDITS IF ANY FAIL SET IPF-RTC                  *   04810007
048200*    AND DO NOT ATTEMPT TO PRICE.                             *   04820007
048300***************************************************************   04830007
048400     MOVE SPACES TO WK-COMORBIDITY-DATA.                          04840007
048500                                                                  04850007
048600     IF  IPF-RTC = 00                                             04860007
048700         IF  P-NEW-WAIVER-STATE                                   04870007
048800             MOVE 53 TO IPF-RTC.                                  04880007
048900                                                                  04890007
049000     IF  IPF-RTC = 00                                             04900007
049100         IF  BILL-DRG < 001                                       04910007
049200                OR = 014 OR = 015 OR = 016 OR = 017               04920007
049300                OR = 018 OR = 019 OR = 043 OR = 044               04930007
049400                OR = 045 OR = 046 OR = 047 OR = 048               04940007
049500                OR = 049 OR = 050 OR = 051 OR = 104               04950007
049600                OR = 105 OR = 106 OR = 107 OR = 108               04960007
049700                OR = 109 OR = 110 OR = 111 OR = 112               04970007
049800                OR = 118 OR = 119 OR = 120 OR = 126               04980007
049900                OR = 127 OR = 128 OR = 140 OR = 141               04990007
050000                OR = 142 OR = 143 OR = 144 OR = 145               05000007
050100                OR = 160 OR = 161 OR = 162 OR = 169               05010007
050200                OR = 170 OR = 171 OR = 172 OR = 173               05020007
050300                OR = 174 OR = 209 OR = 210 OR = 211               05030007
050400                OR = 212 OR = 213 OR = 214 OR = 265               05040007
050500                OR = 266 OR = 267 OR = 268 OR = 269               05050007
050600                OR = 270 OR = 271 OR = 272 OR = 273               05060007
050700                OR = 274 OR = 275 OR = 276 OR = 277               05070007
050800                OR = 278 OR = 279 OR = 317 OR = 318               05080007
050900                OR = 319 OR = 320 OR = 321 OR = 322               05090007
051000                OR = 323 OR = 324 OR = 325 OR = 359               05100007
051100                OR = 360 OR = 361 OR = 362 OR = 363               05110007
051200                OR = 364 OR = 365 OR = 366 OR = 367               05120007
051300                OR = 396 OR = 397 OR = 398 OR = 399               05130007
051400                OR = 400 OR = 401 OR = 402 OR = 403               05140007
051500                OR = 404 OR = 426 OR = 427 OR = 428               05150007
051600                OR = 429 OR = 430 OR = 431 OR = 447               05160007
051700                OR = 448 OR = 449 OR = 450 OR = 451               05170007
051800                OR = 452 OR = 518 OR = 519 OR = 520               05180007
051900                OR = 521 OR = 522 OR = 523 OR = 524               05190007
052000                OR = 525 OR = 526 OR = 527 OR = 528               05200007
052100                OR = 529 OR = 530 OR = 531 OR = 532               05210007
052200                OR = 567 OR = 568 OR = 569 OR = 570               05220007
052300                OR = 571 OR = 572 OR = 586 OR = 587               05230007
052400                OR = 588 OR = 589 OR = 590 OR = 591               05240007
052500                OR = 608 OR = 609 OR = 610 OR = 611               05250007
052600                OR = 612 OR = 613 OR = 631 OR = 632               05260007
052700                OR = 633 OR = 634 OR = 635 OR = 636               05270007
052800                OR = 646 OR = 647 OR = 648 OR = 649               05280007
052900                OR = 650 OR = 651 OR = 676 OR = 677               05290007
053000                OR = 678 OR = 679 OR = 680 OR = 681               05300007
053100                OR = 701 OR = 702 OR = 703 OR = 704               05310007
053200                OR = 705 OR = 706 OR = 719 OR = 720               05320007
053300                OR = 721 OR = 731 OR = 732 OR = 733               05330007
053400                OR = 751 OR = 752 OR = 753 OR = 762               05340007
053500                OR = 763 OR = 764 OR = 771 OR = 772               05350007
053600                OR = 773 OR = 783 OR = 784 OR = 785               05360007
053700                OR = 786 OR = 787 OR = 788 OR = 796               05370007
053800                OR = 797 OR = 798 OR = 805 OR = 806               05380007
053900                OR = 807 OR = 817 OR = 818 OR = 819               05390007
054000                OR = 831 OR = 832 OR = 833 OR = 850               05400007
054100                OR = 851 OR = 852 OR = 859 OR = 860               05410007
054200                OR = 861 OR = 873 OR = 874 OR = 875               05420007
054300                OR = 877 OR = 878 OR = 879 OR = 891               05430007
054400                OR = 891 OR = 892 OR = 892 OR = 893               05440007
054500                OR = 893 OR = 898 OR = 899 OR = 900               05450007
054600                OR = 910 OR = 911 OR = 912 OR = 924               05460007
054700                OR = 925 OR = 926 OR = 930 OR = 931               05470007
054800                OR = 932 OR = 936 OR = 937 OR = 938               05480007
054900                OR = 942 OR = 943 OR = 944 OR = 952               05490007
055000                OR = 953 OR = 954 OR = 960 OR = 961               05500007
055100                OR = 962 OR = 966 OR = 967 OR = 968               05510007
055200                OR = 971 OR = 972 OR = 973 OR = 978               05520007
055300                OR = 979 OR = 980 OR = 990 OR = 991               05530007
055400                OR = 992 OR = 993 OR = 994 OR = 995               05540007
055500                OR = 996 OR = 997                                 05550007
055600             MOVE 54 TO IPF-RTC.                                  05560007
055700                                                                  05570007
055800     IF IPF-RTC = 00                                              05580007
055900        IF  ((BILL-DISCHARGE-DATE < P-NEW-EFF-DATE) OR            05590007
056000             (BILL-DISCHARGE-DATE < W-CBSA-EFF-DATE))             05600007
056100              MOVE 55 TO IPF-RTC.                                 05610007
056200                                                                  05620007
056300     IF IPF-RTC = 00                                              05630007
056400         IF  BILL-LOS NOT NUMERIC OR                              05640007
056500             BILL-LOS = ZERO                                      05650007
056600             MOVE 56 TO IPF-RTC.                                  05660007
056700                                                                  05670007
056800     IF IPF-RTC = 00                                              05680007
056900         IF  BILL-AGE NOT NUMERIC OR                              05690007
057000             BILL-AGE = ZERO                                      05700007
057100             MOVE 57 TO IPF-RTC.                                  05710007
057200                                                                  05720007
057300     IF IPF-RTC = 00                                              05730007
057400         IF  P-NEW-FED-PPS-BLEND-IND NOT = 1 AND                  05740007
057500                                     NOT = 2 AND                  05750007
057600                                     NOT = 3 AND                  05760007
057700                                     NOT = 4                      05770007
057800             MOVE 58 TO IPF-RTC.                                  05780007
057900                                                                  05790007
058000 2000-ASSEMBLE-PPS-VARIABLES.                                     05800007
058100***************************************************************   05810007
058200*    THE APPROPRIATE SET OF THESE IPF VARIABLES ARE SELECTED  *   05820007
058300*    DEPENDING ON THE BILL DISCHARGE DATE AND EFFECTIVE DATE  *   05830007
058400*    OF THAT VARIABLE.                                        *   05840007
058500*    3/31/2009 - THE STANDARDIZATION FACTOR WAS USED ONLY ONCE*   05850007
058600*    TO CORRECT WHERE A COMPUTER CODE INCORRECTLY ASSIGNED    *   05860007
058700*    NON-TEACHING STATUS TO MOST TEACHING FACILITIES.         *   05870007
058800*    IT HAS BEEN COMMENTED OUT AS IT IS NO LONGER NEEDED.     *   05880007
058900***************************************************************   05890007
059000     MOVE ALL '0'  TO IPF-MF-VARIABLES.                           05900007
059100                                                                  05910007
059200     MOVE 0665.71  TO IPF-BUDGNUT-RATE-AMT.                       05920007
059300     MOVE 0286.60  TO IPF-ECT-RATE-AMT.                           05930007
059400     MOVE 6372.00  TO IPF-OUTL-THRES-AMT.                         05940007
059500     MOVE 0.75400  TO IPF-LABOR-SHARE.                            05950007
059600     MOVE 0.24600  TO IPF-NLABOR-SHARE.                           05960007
059700*    MOVE 0.82540  TO IPF-STD-FACTOR.                             05970007
059800                                                                  05980007
059900     MOVE ZEROES   TO WK-FED-PORTION                              05990007
060000                      WK-TEACH-PORTION.                           06000007
060100                                                                  06010007
060200     IF  (P-NEW-STATE = 02 OR 12)                                 06020007
060300         MOVE P-NEW-COLA TO IPF-COLA                              06030007
060400     ELSE                                                         06040007
060500         MOVE 1.000 TO IPF-COLA.                                  06050007
060600                                                                  06060007
060700***************************************************************   06070007
060800***  GET THE DRG ADJUSTMENT FACTORES OR FIRST CODES               06080007
060900***  GET THE DRG ADJUSTMENT FACTORES OR FIRST CODES               06090007
061000                                                                  06100007
061100     PERFORM 2600-GET-DRG-FACTORS THRU 2600-EXIT.                 06110007
061200                                                                  06120007
061300     IF IPF-RTC = '60'                                            06130007
061400         MOVE '00' TO IPF-RTC                                     06140007
061500         PERFORM 2700-GET-FIRST-CODES THRU 2700-EXIT.             06150007
061600                                                                  06160007
061700                                                                  06170007
061800*******************************************************           06180007
061900***  GET THE COMORBIDITY FACTORS                                  06190007
062000***  GET THE COMORBIDITY FACTORS                                  06200007
062100                                                                  06210007
062200     PERFORM 3300-GET-COMORBIDITY THRU 3300-EXIT.                 06220007
062300                                                                  06230007
062400***************************************************************   06240007
062500***  GET THE WAGE-INDEX                                           06250007
062600***  GET THE WAGE-INDEX                                           06260007
062700                                                                  06270007
062800     MOVE W-CBSA-WAGE-INDEX TO IPF-WAGE-INDEX.                    06280007
062900                                                                  06290007
063000***************************************************************   06300007
063100***  GET THE AGE ADJUSTMENT                                       06310007
063200***  GET THE AGE ADJUSTMENT                                       06320007
063300                                                                  06330007
063400     IF BILL-AGE < 45                                             06340007
063500        MOVE 1.00 TO IPF-AGE-ADJ                                  06350007
063600        GO TO 2000-SKIP.                                          06360007
063700                                                                  06370007
063800     IF BILL-AGE < 50                                             06380007
063900        MOVE 1.01 TO IPF-AGE-ADJ                                  06390007
064000        GO TO 2000-SKIP.                                          06400007
064100                                                                  06410007
064200     IF BILL-AGE < 55                                             06420007
064300        MOVE 1.02 TO IPF-AGE-ADJ                                  06430007
064400        GO TO 2000-SKIP.                                          06440007
064500                                                                  06450007
064600     IF BILL-AGE < 60                                             06460007
064700        MOVE 1.04 TO IPF-AGE-ADJ                                  06470007
064800        GO TO 2000-SKIP.                                          06480007
064900                                                                  06490007
065000     IF BILL-AGE < 65                                             06500007
065100        MOVE 1.07 TO IPF-AGE-ADJ                                  06510007
065200        GO TO 2000-SKIP.                                          06520007
065300                                                                  06530007
065400     IF BILL-AGE < 70                                             06540007
065500        MOVE 1.10 TO IPF-AGE-ADJ                                  06550007
065600        GO TO 2000-SKIP.                                          06560007
065700                                                                  06570007
065800     IF BILL-AGE < 75                                             06580007
065900        MOVE 1.13 TO IPF-AGE-ADJ                                  06590007
066000        GO TO 2000-SKIP.                                          06600007
066100                                                                  06610007
066200     IF BILL-AGE < 80                                             06620007
066300        MOVE 1.15 TO IPF-AGE-ADJ                                  06630007
066400        GO TO 2000-SKIP.                                          06640007
066500                                                                  06650007
066600     MOVE 1.17 TO IPF-AGE-ADJ.                                    06660007
066700                                                                  06670007
066800 2000-SKIP.                                                       06680007
066900                                                                  06690007
067000***************************************************************   06700007
067100***  GET THE TEACHING ADJUSTMENT                                  06710007
067200***  GET THE TEACHING ADJUSTMENT                                  06720007
067300                                                                  06730007
067400     IF P-NEW-INTERN-RATIO NUMERIC                                06740007
067500        COMPUTE IPF-TEACH-ADJ ROUNDED =                           06750007
067600              ((1 + P-NEW-INTERN-RATIO) ** 0.5150)                06760007
067700     ELSE                                                         06770007
067800        MOVE 1.00 TO IPF-TEACH-ADJ.                               06780007
067900                                                                  06790007
068000***************************************************************   06800007
068100***  GET THE RURAL ADJUSTMENT                                     06810007
068200***  GET THE RURAL ADJUSTMENT                                     06820007
068300                                                                  06830007
068400     IF P-NEW-CBSA-GEO-RURAL-CHECK                                06840007
068500        MOVE 1.17 TO IPF-GEO-RURAL-ADJ                            06850007
068600     ELSE                                                         06860007
068700        MOVE 1.00 TO IPF-GEO-RURAL-ADJ.                           06870007
068800                                                                  06880007
068900***************************************************************   06890007
069000***  GET THE EMERGENCY ADJUSTMENT                                 06900007
069100***  GET THE EMERGENCY ADJUSTMENT                                 06910007
069200                                                                  06920007
069300     IF P-NEW-TEMP-RELIEF-IND = 'Y'                               06930007
069400        MOVE 1.31 TO IPF-EMERG-ADJ                                06940007
069500                     DAY-VALUE2 (1)                               06950007
069600     ELSE                                                         06960007
069700        MOVE 1.19 TO IPF-EMERG-ADJ                                06970007
069800                     DAY-VALUE2 (1).                              06980007
069900                                                                  06990007
070000***  CHECK FOR FACILITY W/O FULL SERVICE FROM CLAIM               07000007
070100     IF BILL-SRC-OF-ADMISSION = 'D'                               07010007
070200        MOVE 1.19 TO IPF-EMERG-ADJ                                07020007
070300                     DAY-VALUE2 (1).                              07030007
070400                                                                  07040007
070500                                                                  07050007
070600***************************************************************   07060007
070700***  GET THE ECT ADJUSTED PAYMENT                                 07070007
070800***  GET THE ECT ADJUSTED PAYMENT                                 07080007
070900                                                                  07090007
071000     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            07100007
071100             (((IPF-ECT-RATE-AMT * IPF-LABOR-SHARE) *             07110007
071200                    W-CBSA-WAGE-INDEX)                            07120007
071300                           +                                      07130007
071400              ((IPF-ECT-RATE-AMT * IPF-NLABOR-SHARE) *            07140007
071500                       IPF-COLA)).                                07150007
071600                                                                  07160007
071700     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            07170007
071800             IPF-ECT-PAYMENT * BILL-ECT-NO-OF-UNITS.              07180007
071900                                                                  07190007
072000 2000-EXIT.   EXIT.                                               07200007
072100                                                                  07210007
072200 2600-GET-DRG-FACTORS.                                            07220007
072300                                                                  07230007
072400     SET DRGSUB TO 1.                                             07240007
072500     SEARCH TB-DRG-DATA2 VARYING DRGSUB                           07250007
072600         AT END                                                   07260007
072700            MOVE '60' TO IPF-RTC                                  07270007
072800            GO TO 2600-EXIT                                       07280007
072900         WHEN TB-DRG-CODE (DRGSUB) = BILL-DRG                     07290007
073000            MOVE TB-DRG-FACTOR (DRGSUB, 1) TO IPF-DRG-FACTOR.     07300007
073100                                                                  07310007
073200 2600-EXIT.    EXIT.                                              07320007
073300                                                                  07330007
073400 2700-GET-FIRST-CODES.                                            07340007
073500                                                                  07350007
073600     SET FSTSUB TO 1.                                             07360007
073700     SEARCH TB-FST-DATA2 VARYING FSTSUB                           07370007
073800       AT END                                                     07380007
073900          MOVE 1.00 TO IPF-DRG-FACTOR                             07390007
074000          GO TO 2700-EXIT                                         07400007
074100       WHEN  TB-FST-CODE (FSTSUB) = BILL-OTHER-DIAG-DATA(1)       07410007
074200          MOVE TB-FST-FACTOR (FSTSUB, 1) TO IPF-DRG-FACTOR.       07420007
074300                                                                  07430007
074400                                                                  07440007
074500 2700-EXIT.    EXIT.                                              07450007
074600                                                                  07460007
074700 3000-CALC-PAYMENT.                                               07470007
074800***************************************************************   07480007
074900***  CALCULATE THE WAGE ADJ RATES                                 07490007
075000***  CALCULATE THE WAGE ADJ RATES                                 07500007
075100                                                                  07510007
075200     COMPUTE IPF-LABOR-BASE-AMT ROUNDED =                         07520007
075300                ((IPF-BUDGNUT-RATE-AMT * IPF-LABOR-SHARE) *       07530007
075400                     W-CBSA-WAGE-INDEX).                          07540007
075500                                                                  07550007
075600     COMPUTE IPF-NLABOR-BASE-AMT ROUNDED =                        07560007
075700                ((IPF-BUDGNUT-RATE-AMT * IPF-NLABOR-SHARE) *      07570007
075800                     IPF-COLA).                                   07580007
075900                                                                  07590007
076000     COMPUTE IPF-WAGE-ADJ-AMT ROUNDED =                           07600007
076100                (IPF-LABOR-BASE-AMT + IPF-NLABOR-BASE-AMT).       07610007
076200                                                                  07620007
076300***************************************************************   07630007
076400***  STEP 2                                                       07640007
076500***  CALCULATE ADJUSTED PER DIEM AMOUNT W/O TEACH-ADJ             07650007
076600***  CALCULATE ADJUSTED PER DIEM AMOUNT W/O TEACH-ADJ             07660007
076700                                                                  07670007
076800     COMPUTE WK-ADJ-PER-DIEM-STEP2 ROUNDED =                      07680007
076900          (IPF-COMORB-FACTOR *                                    07690007
077000           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         07700007
077100           IPF-GEO-RURAL-ADJ)                                     07710007
077200                         *                                        07720007
077300                IPF-WAGE-ADJ-AMT.                                 07730007
077400                                                                  07740007
077500***************************************************************   07750007
077600***  STEP 4                                                       07760007
077700***  CALCULATE THE DAY LOS FOR TOTAL PAYMENT W/O  TEACH-ADJ       07770007
077800***  CALCULATE THE DAY LOS FOR TOTAL PAYMENT W/O  TEACH-ADJ       07780007
077900                                                                  07790007
078000     MOVE WK-ADJ-PER-DIEM-STEP2 TO IPF-ADJUSTED-PER-DIEM-AMT      07800007
078100                                   WK-PER-DIEM-AMT.               07810007
078200                                                                  07820007
078300     MOVE ZEROES TO DAYS-UPTO-21                                  07830007
078400                    DAYS-OVER-21                                  07840007
078500                    IPF-FED-PAYMENT.                              07850007
078600     MOVE 001    TO SUB                                           07860007
078700                    SUB2.                                         07870007
078800                                                                  07880007
078900     IF BILL-LOS > 21                                             07890007
079000        COMPUTE DAYS-OVER-21 = (BILL-LOS - 21)                    07900007
079100        MOVE 21 TO DAYS-UPTO-21                                   07910007
079200     ELSE                                                         07920007
079300        MOVE BILL-LOS TO DAYS-UPTO-21.                            07930007
079400                                                                  07940007
079500     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            07950007
079600             SUB FROM SUB2 BY 1 UNTIL                             07960007
079700             SUB > DAYS-UPTO-21.                                  07970007
079800                                                                  07980007
079900     IF BILL-LOS > 21                                             07990007
080000        COMPUTE IPF-FED-PAYMENT ROUNDED =                         08000007
080100                IPF-FED-PAYMENT +                                 08010007
080200       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         08020007
080300                         DAY-VALUE2 (22))).                       08030007
080400                                                                  08040007
080500     MOVE IPF-FED-PAYMENT TO WK-FED-PORTION.                      08050007
080600                                                                  08060007
080700     MOVE ZEROES TO IPF-FED-PAYMENT.                              08070007
080800                                                                  08080007
080900***************************************************************   08090007
081000     IF IPF-TEACH-ADJ = 1.00                                      08100007
081100        MOVE ZEROES TO WK-ADJ-PER-DIEM-STEP1                      08110007
081200                       WK-TEACH-PORTION                           08120007
081300        GO TO 3000-BYPASS-TEACH.                                  08130007
081400                                                                  08140007
081500***************************************************************   08150007
081600***  STEP 1                                                       08160007
081700***  CALCULATE ADJUSTED PER DIEM AMOUNT WITH TEACHING-ADJ         08170007
081800***  CALCULATE ADJUSTED PER DIEM AMOUNT WITH TEACHING-ADJ         08180007
081900                                                                  08190007
082000     COMPUTE WK-ADJ-PER-DIEM-STEP1 ROUNDED =                      08200007
082100          (IPF-COMORB-FACTOR *                                    08210007
082200           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         08220007
082300           IPF-TEACH-ADJ * IPF-GEO-RURAL-ADJ)                     08230007
082400                         *                                        08240007
082500                IPF-WAGE-ADJ-AMT.                                 08250007
082600                                                                  08260007
082700                                                                  08270007
082800***************************************************************   08280007
082900***  STEP 3                                                       08290007
083000     COMPUTE  WK-PER-DIEM-AMT ROUNDED =                           08300007
083100             WK-ADJ-PER-DIEM-STEP1 - WK-ADJ-PER-DIEM-STEP2.       08310007
083200                                                                  08320007
083300     MOVE WK-ADJ-PER-DIEM-STEP1 TO IPF-ADJUSTED-PER-DIEM-AMT.     08330007
083400                                                                  08340007
083500***************************************************************   08350007
083600***  STEP 5                                                       08360007
083700***  CALCULATE THE DAY LOS FOR TEACH ONLY                         08370007
083800***  CALCULATE THE DAY LOS FOR TEACH ONLY                         08380007
083900                                                                  08390007
084000     MOVE ZEROES TO DAYS-UPTO-21                                  08400007
084100                    DAYS-OVER-21                                  08410007
084200                    IPF-FED-PAYMENT.                              08420007
084300     MOVE 001    TO SUB                                           08430007
084400                    SUB2.                                         08440007
084500                                                                  08450007
084600     IF BILL-LOS > 21                                             08460007
084700        COMPUTE DAYS-OVER-21 = (BILL-LOS - 21)                    08470007
084800        MOVE 21 TO DAYS-UPTO-21                                   08480007
084900     ELSE                                                         08490007
085000        MOVE BILL-LOS TO DAYS-UPTO-21.                            08500007
085100                                                                  08510007
085200     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            08520007
085300             SUB FROM SUB2 BY 1 UNTIL                             08530007
085400             SUB > DAYS-UPTO-21.                                  08540007
085500                                                                  08550007
085600     IF BILL-LOS > 21                                             08560007
085700        COMPUTE IPF-FED-PAYMENT ROUNDED =                         08570007
085800                IPF-FED-PAYMENT +                                 08580007
085900       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         08590007
086000                         DAY-VALUE2 (22))).                       08600007
086100                                                                  08610007
086200     MOVE IPF-FED-PAYMENT TO WK-TEACH-PORTION.                    08620007
086300                                                                  08630007
086400     MOVE ZEROES TO IPF-FED-PAYMENT.                              08640007
086500***************************************************************   08650007
086600 3000-BYPASS-TEACH.                                               08660007
086700***  STEP 6                                                       08670007
086800***  ADD FED AND TEACHING INPUT TO OULTLIER                       08680007
086900***  ADD FED AND TEACHING INPUT TO OULTLIER                       08690007
087000                                                                  08700007
087100     COMPUTE IPF-FED-PAYMENT ROUNDED =                            08710007
087200                      WK-FED-PORTION + WK-TEACH-PORTION.          08720007
087300                                                                  08730007
087400***************************************************************   08740007
087500***  CHECK FOR OUTLIER TO BE APPLIED                              08750007
087600***  CHECK FOR OUTLIER TO BE APPLIED                              08760007
087700                                                                  08770007
087800     IF ((BILL-PATIENT-STATUS = '30' AND                          08780007
087900          BILL-OUTL-OCCUR-IND  = 'Y')                             08790007
088000                     OR                                           08800007
088100         (BILL-PATIENT-STATUS NOT = '30'))                        08810007
088200          PERFORM 3050-GET-OULIER THRU 3050-EXIT.                 08820007
088300                                                                  08830007
088400***************************************************************   08840007
088500***  RETURN 100% PPS AMOUNT  FOR STOP LOSS PROVISION              08850007
088600***  RETURN 100% PPS AMOUNT  FOR STOP LOSS PROVISION              08860007
088700***  NOT BLENDED                                                  08870007
088800                                                                  08880007
088900      COMPUTE IPF-100PCT-STOPLOS-AMT ROUNDED =                    08890007
089000              WK-FED-PORTION + IPF-OUTLIER-PAYMENT +              08900007
089100              IPF-ECT-PAYMENT + WK-TEACH-PORTION.                 08910007
089200                                                                  08920007
089300***************************************************************   08930007
089400***  CHECK FOR FED PPS BLEND IND FOR FED AND FACILITY PCT         08940007
089500***  CHECK FOR FED PPS BLEND IND FOR FED AND FACILITY PCT         08950007
089600                                                                  08960007
089700     MOVE P-NEW-FED-PPS-BLEND-IND TO                              08970007
089800                                  IPF-FED-PPS-BLEND-IND.          08980007
089900                                                                  08990007
090000     IF P-NEW-FED-PPS-BLEND-IND = 1                               09000007
090100        COMPUTE IPF-FED-PAYMENT ROUNDED =                         09010007
090200                WK-FED-PORTION * .25                              09020007
090300        COMPUTE IPF-ECT-PAYMENT ROUNDED =                         09030007
090400                IPF-ECT-PAYMENT * .25                             09040007
090500        COMPUTE IPF-TEACH-PAYMENT ROUNDED =                       09050007
090600                WK-TEACH-PORTION * .25                            09060007
090700        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     09070007
090800                IPF-OUTLIER-PAYMENT * .25                         09080007
090900        COMPUTE IPF-FAC-PAYMENT ROUNDED =                         09090007
091000                P-NEW-FAC-SPEC-RATE * .75.                        09100007
091100                                                                  09110007
091200     IF P-NEW-FED-PPS-BLEND-IND = 2                               09120007
091300        COMPUTE IPF-FED-PAYMENT ROUNDED =                         09130007
091400                WK-FED-PORTION * .50                              09140007
091500        COMPUTE IPF-ECT-PAYMENT ROUNDED =                         09150007
091600                IPF-ECT-PAYMENT * .50                             09160007
091700        COMPUTE IPF-TEACH-PAYMENT ROUNDED =                       09170007
091800                WK-TEACH-PORTION * .50                            09180007
091900        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     09190007
092000                IPF-OUTLIER-PAYMENT * .50                         09200007
092100        COMPUTE IPF-FAC-PAYMENT ROUNDED =                         09210007
092200                P-NEW-FAC-SPEC-RATE * .50.                        09220007
092300                                                                  09230007
092400     IF P-NEW-FED-PPS-BLEND-IND = 3                               09240007
092500        COMPUTE IPF-FED-PAYMENT ROUNDED =                         09250007
092600                WK-FED-PORTION * .75                              09260007
092700        COMPUTE IPF-ECT-PAYMENT ROUNDED =                         09270007
092800                IPF-ECT-PAYMENT * .75                             09280007
092900        COMPUTE IPF-TEACH-PAYMENT ROUNDED =                       09290007
093000                WK-TEACH-PORTION * .75                            09300007
093100        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     09310007
093200                IPF-OUTLIER-PAYMENT * .75                         09320007
093300        COMPUTE IPF-FAC-PAYMENT ROUNDED =                         09330007
093400                P-NEW-FAC-SPEC-RATE * .25.                        09340007
093500                                                                  09350007
093600     IF P-NEW-FED-PPS-BLEND-IND = 4                               09360007
093700        COMPUTE IPF-FED-PAYMENT ROUNDED =                         09370007
093800                WK-FED-PORTION * 1.00                             09380007
093900        COMPUTE IPF-ECT-PAYMENT ROUNDED =                         09390007
094000                IPF-ECT-PAYMENT * 1.00                            09400007
094100        COMPUTE IPF-TEACH-PAYMENT ROUNDED =                       09410007
094200                WK-TEACH-PORTION * 1.00                           09420007
094300        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     09430007
094400                IPF-OUTLIER-PAYMENT * 1.00                        09440007
094500        COMPUTE IPF-FAC-PAYMENT ROUNDED =                         09450007
094600                P-NEW-FAC-SPEC-RATE * .0.                         09460007
094700                                                                  09470007
094800     COMPUTE IPF-TOT-PAYMENT ROUNDED =                            09480007
094900             IPF-FED-PAYMENT + IPF-FAC-PAYMENT +                  09490007
095000             IPF-ECT-PAYMENT + IPF-TEACH-PAYMENT +                09500007
095100             IPF-OUTLIER-PAYMENT.                                 09510007
095200                                                                  09520007
095300**  NOTE> IPF-FED-PAYMENT  AND IPF-TEACH-PAYMENT AND              09530007
095400**        IPF-ECT-PAYMENT  AND IPF-FAC-PAYMENT AND                09540007
095500**        IPF-OUTLIER-PAYMENT HAVE JUST BEEN BLENDED              09550007
095600**           AT THIS POINT IN THE PROGRAM LOGIC                   09560007
095700                                                                  09570007
095800 3000-EXIT.   EXIT.                                               09580007
095900                                                                  09590007
096000 3050-GET-OULIER.                                                 09600007
096100************************************                              09610007
096200***  CALCULATE THE OUTLIER PAYMENT                                09620007
096300***  CALCULATE THE OUTLIER PAYMENT                                09630007
096400                                                                  09640007
096500************************************                              09650007
096600** CALCULATE THE ADJUSTED FIXED                                   09660007
096700**    DOLLAR LOSS THRESHOLD                                       09670007
096800************************************                              09680007
096900                                                                  09690007
097000     COMPUTE IPF-OUTL-LABOR-BASE-AMT ROUNDED =                    09700007
097100                ((IPF-OUTL-THRES-AMT * IPF-LABOR-SHARE) *         09710007
097200                     W-CBSA-WAGE-INDEX).                          09720007
097300                                                                  09730007
097400     COMPUTE IPF-OUTL-NLABOR-BASE-AMT ROUNDED =                   09740007
097500                ((IPF-OUTL-THRES-AMT * IPF-NLABOR-SHARE) *        09750007
097600                     IPF-COLA).                                   09760007
097700                                                                  09770007
097800     COMPUTE IPF-OUTL-THRES-ADJ-AMT ROUNDED =                     09780007
097900           ((IPF-OUTL-LABOR-BASE-AMT +                            09790007
098000             IPF-OUTL-NLABOR-BASE-AMT) *                          09800007
098100             IPF-GEO-RURAL-ADJ *                                  09810007
098200             IPF-TEACH-ADJ) +                                     09820007
098300             IPF-FED-PAYMENT +                                    09830007
098400             IPF-ECT-PAYMENT.                                     09840007
098500                                                                  09850007
098600**  NOTE> IPF-FED-PAYMENT CONTAINS NO ECT OR OUTL PAYMENT         09860007
098700**           AT THIS POINT IN THE PROGRAM LOGIC                   09870007
098800                                                                  09880007
098900************************************                              09890007
099000** CALCULATE ELIGIBLE OUTLIER COSTS                               09900007
099100************************************                              09910007
099200                                                                  09920007
099300     COMPUTE IPF-OUTL-COST ROUNDED =                              09930007
099400             (BILL-CHARGES-CLAIMED * P-NEW-OPER-CSTCHG-RATIO).    09940007
099500                                                                  09950007
099600     MOVE '02' TO IPF-RTC.                                        09960007
099700                                                                  09970007
099800     IF IPF-OUTL-COST < IPF-OUTL-THRES-ADJ-AMT                    09980007
099900        MOVE '00' TO IPF-RTC                                      09990007
100000        MOVE ZEROES TO IPF-OUTLIER-PAYMENT                        10000007
100100        GO TO 3050-EXIT.                                          10010007
100200                                                                  10020007
100300     COMPUTE IPF-OUTL-ADJ-COST ROUNDED =                          10030007
100400             (IPF-OUTL-COST - IPF-OUTL-THRES-ADJ-AMT).            10040007
100500                                                                  10050007
100600     COMPUTE IPF-OUTL-PER-DIEM-AMT ROUNDED =                      10060007
100700            (IPF-OUTL-ADJ-COST / BILL-LOS).                       10070007
100800                                                                  10080007
100900     MOVE ZEROES TO DAYS-UPTO-9                                   10090007
101000                    DAYS-OVER-9.                                  10100007
101100                                                                  10110007
101200     IF BILL-LOS > 9                                              10120007
101300        COMPUTE DAYS-OVER-9 = (BILL-LOS - 9)                      10130007
101400        MOVE 9 TO DAYS-UPTO-9                                     10140007
101500     ELSE                                                         10150007
101600        MOVE BILL-LOS TO DAYS-UPTO-9.                             10160007
101700                                                                  10170007
101800     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        10180007
101900            (DAYS-UPTO-9 * (IPF-OUTL-PER-DIEM-AMT * .80)).        10190007
102000                                                                  10200007
102100     IF BILL-LOS > 9                                              10210007
102200        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     10220007
102300                IPF-OUTLIER-PAYMENT +                             10230007
102400       (DAYS-OVER-9 * (IPF-OUTL-PER-DIEM-AMT * .60)).             10240007
102500                                                                  10250007
102600     IF IPF-OUTLIER-PAYMENT = ZEROES                              10260007
102700        MOVE '00' TO IPF-RTC.                                     10270007
102800                                                                  10280007
102900 3050-EXIT.   EXIT.                                               10290007
103000 3100-GET-EACH-DAY.                                               10300007
103100                                                                  10310007
103200     COMPUTE IPF-FED-PAYMENT ROUNDED =                            10320007
103300             IPF-FED-PAYMENT + (WK-PER-DIEM-AMT *                 10330007
103400                                  DAY-VALUE2 (SUB)).              10340007
103500                                                                  10350007
103600 3100-EXIT.   EXIT.                                               10360007
103700                                                                  10370007
103800 3300-GET-COMORBIDITY.                                            10380007
103900                                                                  10390007
104000     MOVE BILL-DIAG-PROC-DATA TO WK-COMORBIDITY-DATA.             10400007
104100     MOVE 01.0000 TO HOLDADJ.                                     10410007
104200                                                                  10420007
104300     PERFORM 3400-ALTER-COMB-DATA THRU 3400-EXIT                  10430007
104400         VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                    10440008
104500                                                                  10450007
104600                                                                  10460007
104700     PERFORM CAT1-SEARCH THRU CAT1-SEARCH-EXIT                    10470007
104800       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10480008
104900                                                                  10490007
105000     PERFORM CAT2-SEARCH THRU CAT2-SEARCH-EXIT                    10500007
105100       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10510008
105200                                                                  10520007
105300     PERFORM CAT3-SEARCH-2 THRU CAT3-SEARCH-2-EXIT                10530007
105400       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10540008
105500                                                                  10550007
105600     PERFORM CAT4-SEARCH THRU CAT4-SEARCH-EXIT                    10560007
105700       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10570008
105800                                                                  10580007
105900     PERFORM CAT5-SEARCH-100105 THRU CAT5-SEARCH-100105-EXIT      10590007
106000              VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.               10600008
106100                                                                  10610007
106200     PERFORM CAT6-SEARCH-2 THRU CAT6-SEARCH-2-EXIT                10620007
106300       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25                       10630008
106400         AFTER X2 FROM 1 BY 1 UNTIL X2 > 25.                      10640008
106500                                                                  10650007
106600     PERFORM CAT7-SEARCH THRU CAT7-SEARCH-EXIT                    10660007
106700       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10670008
106800                                                                  10680007
106900     PERFORM CAT8-SEARCH THRU CAT8-SEARCH-EXIT                    10690007
107000       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10700008
107100                                                                  10710007
107200     PERFORM CAT9-SEARCH THRU CAT9-SEARCH-EXIT                    10720007
107300       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10730008
107400                                                                  10740007
107500     PERFORM CAT10-SEARCH THRU CAT10-SEARCH-EXIT                  10750007
107600       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10760008
107700                                                                  10770007
107800     PERFORM CAT11-SEARCH THRU CAT11-SEARCH-EXIT                  10780007
107900       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10790008
108000                                                                  10800007
108100     PERFORM CAT12-SEARCH THRU CAT12-SEARCH-EXIT                  10810007
108200       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10820008
108300                                                                  10830007
108400     PERFORM CAT13-SEARCH THRU CAT13-SEARCH-EXIT                  10840007
108500       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10850008
108600                                                                  10860007
108700     PERFORM CAT14-SEARCH-100105 THRU CAT14-SEARCH-100105-EXIT    10870007
108800          VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                   10880008
108900                                                                  10890007
109000     PERFORM CAT15-SEARCH THRU CAT15-SEARCH-EXIT                  10900007
109100       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10910008
109200                                                                  10920007
109300     PERFORM CAT16-SEARCH THRU CAT16-SEARCH-EXIT                  10930007
109400       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10940008
109500                                                                  10950007
109600     PERFORM CAT17-SEARCH THRU CAT17-SEARCH-EXIT                  10960007
109700       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25.                      10970008
109800                                                                  10980007
109900     MOVE HOLDADJ TO IPF-COMORB-FACTOR.                           10990007
110000                                                                  11000007
110100 3300-EXIT.   EXIT.                                               11010007
110200                                                                  11020007
110300 3400-ALTER-COMB-DATA.                                            11030007
110400*                                                                 11040007
110500     IF BILL-DDXX-1ST(X1) = 'V'                                   11050007
110600        GO TO 3400-EXIT                                           11060007
110700     ELSE                                                         11070007
110800        PERFORM 3500-ZERO-FILL-DDXX THRU 3500-EXIT.               11080007
110900                                                                  11090007
111000 3400-EXIT.    EXIT.                                              11100007
111100                                                                  11110007
111200 3500-ZERO-FILL-DDXX.                                             11120007
111300     MOVE SPACES TO OUT-DDXX-ZERO.                                11130007
111400     IF WK-DDXX7(X1) > SPACES                                     11140007
111500        GO TO 3500-EXIT                                           11150007
111600     ELSE                                                         11160007
111700     IF WK-DDXX6(X1) > SPACES                                     11170007
111800        MOVE WK-DDXX6(X1) TO OUT-Z-DDXX7                          11180007
111900        MOVE WK-DDXX5(X1) TO OUT-Z-DDXX6                          11190007
112000        MOVE WK-DDXX4(X1) TO OUT-Z-DDXX5                          11200007
112100        MOVE WK-DDXX3(X1) TO OUT-Z-DDXX4                          11210007
112200        MOVE WK-DDXX2(X1) TO OUT-Z-DDXX3                          11220007
112300        MOVE WK-DDXX1(X1) TO OUT-Z-DDXX2                          11230007
112400        MOVE SPACE        TO OUT-Z-DDXX1                          11240007
112500        MOVE OUT-DDXX-ZERO TO DDXX(X1)                            11250007
112600        GO TO 3500-EXIT                                           11260007
112700     ELSE                                                         11270007
112800     IF WK-DDXX5(X1) > SPACES                                     11280007
112900        MOVE WK-DDXX5(X1) TO OUT-Z-DDXX7                          11290007
113000        MOVE WK-DDXX4(X1) TO OUT-Z-DDXX6                          11300007
113100        MOVE WK-DDXX3(X1) TO OUT-Z-DDXX5                          11310007
113200        MOVE WK-DDXX2(X1) TO OUT-Z-DDXX4                          11320007
113300        MOVE WK-DDXX1(X1) TO OUT-Z-DDXX3                          11330007
113400        MOVE SPACE        TO OUT-Z-DDXX2                          11340007
113500                             OUT-Z-DDXX1                          11350007
113600        MOVE OUT-DDXX-ZERO TO DDXX(X1)                            11360007
113700        GO TO 3500-EXIT                                           11370007
113800     ELSE                                                         11380007
113900     IF WK-DDXX4(X1) > SPACES                                     11390007
114000        MOVE WK-DDXX4(X1) TO OUT-Z-DDXX7                          11400007
114100        MOVE WK-DDXX3(X1) TO OUT-Z-DDXX6                          11410007
114200        MOVE WK-DDXX2(X1) TO OUT-Z-DDXX5                          11420007
114300        MOVE WK-DDXX1(X1) TO OUT-Z-DDXX4                          11430007
114400        MOVE SPACE        TO OUT-Z-DDXX3                          11440007
114500                             OUT-Z-DDXX2                          11450007
114600                             OUT-Z-DDXX1                          11460007
114700        MOVE OUT-DDXX-ZERO TO DDXX(X1)                            11470007
114800        GO TO 3500-EXIT                                           11480007
114900     ELSE                                                         11490007
115000     IF WK-DDXX3(X1) > SPACES                                     11500007
115100        MOVE WK-DDXX3(X1) TO OUT-Z-DDXX7                          11510007
115200        MOVE WK-DDXX2(X1) TO OUT-Z-DDXX6                          11520007
115300        MOVE WK-DDXX1(X1) TO OUT-Z-DDXX5                          11530007
115400        MOVE SPACE        TO OUT-Z-DDXX4                          11540007
115500                             OUT-Z-DDXX3                          11550007
115600                             OUT-Z-DDXX2                          11560007
115700                             OUT-Z-DDXX1                          11570007
115800        MOVE OUT-DDXX-ZERO TO DDXX(X1)                            11580007
115900        GO TO 3500-EXIT                                           11590007
116000     ELSE                                                         11600007
116100     IF WK-DDXX2(X1) > SPACES                                     11610007
116200        MOVE WK-DDXX2(X1) TO OUT-Z-DDXX7                          11620007
116300        MOVE WK-DDXX1(X1) TO OUT-Z-DDXX6                          11630007
116400        MOVE SPACE        TO OUT-Z-DDXX5                          11640007
116500                             OUT-Z-DDXX4                          11650007
116600                             OUT-Z-DDXX3                          11660007
116700                             OUT-Z-DDXX2                          11670007
116800                             OUT-Z-DDXX1                          11680007
116900        MOVE OUT-DDXX-ZERO TO DDXX(X1)                            11690007
117000        GO TO 3500-EXIT                                           11700007
117100      ELSE                                                        11710007
117200        MOVE SPACES TO DDXX(X1).                                  11720007
117300 3500-EXIT.    EXIT.                                              11730007
117400                                                                  11740007
117500* DEVELOPMENTAL DISABILITIES                                      11750007
117600 CAT1-SEARCH.                                                     11760007
117700     IF  (DDXX (X1) = '    317' OR '   3180' OR '   3181' OR      11770007
117800                      '   3182' OR '    319')                     11780007
117900         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.04                 11790007
118000         MOVE 26 TO X1.                                           11800009
118100 CAT1-SEARCH-EXIT.   EXIT.                                        11810007
118200                                                                  11820007
118300*CONGULATION FACTOR DEFICITS                                      11830007
118400 CAT2-SEARCH.                                                     11840007
118500     IF  (DDXX (X1) = '   2860' OR '   2861' OR '   2862' OR      11850007
118600                      '   2863' OR '   2864')                     11860007
118700         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                 11870007
118800         MOVE 26 TO X1.                                           11880008
118900 CAT2-SEARCH-EXIT.   EXIT.                                        11890007
119000                                                                  11900007
119100*TRACHEOSTOMY                                                     11910007
119200 CAT3-SEARCH-2.                                                   11920007
119300      IF  (DDXX (X1) = '  51900' OR '  51901' OR '  51909' OR     11930007
119400                       '  51902' OR                               11940007
119500                       'V440')                                    11950007
119600          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.06                11960007
119700          MOVE 26 TO X1.                                          11970008
119800 CAT3-SEARCH-2-EXIT.   EXIT.                                      11980007
119900                                                                  11990007
120000*  RENAL FAILURE, ACUTE                                           12000007
120100 CAT4-SEARCH.                                                     12010007
120200      IF   (DDXX (X1) = '  63630' OR '  63631' OR '  63632' OR    12020007
120300                        '  63730' OR '  63731' OR '  63732' OR    12030007
120400                        '   6383' OR                              12040007
120500                        '   6393' OR '  66932' OR '  66934' OR    12050007
120600                        '   5845' OR '   5846' OR '   5847' OR    12060007
120700                        '   5848' OR '   5849' OR                 12070007
120800                        '   9585')                                12080007
120900          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                12090007
121000          MOVE 26 TO X1.                                          12100008
121100 CAT4-SEARCH-EXIT.   EXIT.                                        12110007
121200                                                                  12120007
121300* RENAL FAILURE, CHRONIC EFFECTIVE 10/01/2005                     12130007
121400 CAT5-SEARCH-100105.                                              12140007
121500      IF  (DDXX (X1) = '  40301' OR '  40311' OR '  40391' OR     12150007
121600                       '  40402' OR '  40412' OR                  12160007
121700                       '  40413' OR '  40492' OR '  40493' OR     12170007
121800                       '   5853' OR '   5854' OR                  12180007
121900                       '   5855' OR '   5856' OR                  12190007
122000                       '   5859' OR '    586' OR                  12200007
122100                       'V4511' OR 'V4512' OR                      12210007
122200                       'V560'  OR                                 12220007
122300                       'V561'  OR 'V562')                         12230007
122400          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                12240007
122500          MOVE 26 TO X1.                                          12250008
122600                                                                  12260007
122700 CAT5-SEARCH-100105-EXIT.   EXIT.                                 12270007
122800                                                                  12280007
122900* ONCOLOGY TREATMENT                                              12290007
123000 CAT6-SEARCH-2.                                                   12300007
123100     IF (((DDXX (X1) > '   1399' AND < '   1770')  OR             12310007
123200          (DDXX (X1) > '   1799' AND < '   1810')  OR             12320007
123300          (DDXX (X1) > '   1819' AND < '   1850')  OR             12330007
123400          (DDXX (X1) > '   1859' AND < '   1930')  OR             12340007
123500          (DDXX (X1) > '   1939' AND < '   1988')  OR             12350007
123600          (DDXX (X1) > '   2099' AND < '   2170')  OR             12360007
123700          (DDXX (X1) > '   2179' AND < '   2200')  OR             12370007
123800          (DDXX (X1) > '   2209' AND < '   2234')  OR             12380007
123900          (DDXX (X1) > '   2238' AND < '   2260')  OR             12390007
124000          (DDXX (X1) > '   2269' AND < '   2280')  OR             12400007
124100          (DDXX (X1) > '   2280' AND < '   2333')  OR             12410007
124200          (DDXX (X1) > '   2333' AND < '   2368')  OR             12420007
124300          (DDXX (X1) > '   2369' AND < '   2377')  OR             12430007
124400          (DDXX (X1) > '   2378' AND < '   2387')  OR             12440007
124500          (DDXX (X1) > '   2387' AND < '   2398')  OR             12450007
124600          (DDXX (X1) > '  19880' AND < '  19890')  OR             12460007
124700          (DDXX (X1) > '  19999' AND < '  20892')  OR             12470007
124800          (DDXX (X1) > '  20029' AND < '  20079')  OR             12480007
124900          (DDXX (X1) > '  20269' AND < '  20279')  OR             12490007
125000          (DDXX (X1) > '  20930' AND < '  20937')  OR             12500007
125100          (DDXX (X1) > '  20969' AND < '  20980')  OR             12510007
125200          (DDXX (X1) > '  22799' AND < '  22810')  OR             12520007
125300          (DDXX (X1) > '  23329' AND < '  23333')  OR             12530007
125400          (DDXX (X1) > '  23689' AND < '  23700')  OR             12540007
125500          (DDXX (X1) > '  23769' AND < '  23773')  OR             12550007
125600          (DDXX (X1) > '  23870' AND < '  23880')  OR             12560007
125610          (DDXX (X1) = '  22381' OR '  22389' OR '  23339' OR     12561007
125620                       '    179' OR '    181' OR '    185' OR     12562007
125630                       '    193' OR '    217' OR '    220' OR     12563007
125640                       '   1990' OR '   1991' OR                  12564007
125650                       '   1992' OR '   2399' OR                  12565007
125660                       '  20302' OR '  20312' OR                  12566007
125670                       '  20382' OR '  20402' OR                  12567007
125680                       '  20412' OR '  20422' OR '  20482' OR     12568007
125690                       '  20492' OR '  20502' OR '  20512' OR     12569007
125700                       '  20522' OR '  20532' OR                  12570007
125800                       '  20582' OR '  20592' OR '  20602' OR     12580007
125900                       '  20612' OR '  20622' OR '  20682' OR     12590007
126000                       '  20692' OR '  20702' OR                  12600007
126100                       '  20712' OR '  20722' OR '  20782' OR     12610007
126200                       '  20802' OR '  20812' OR '  20822' OR     12620007
126300                       '  20882' OR '  20892' OR                  12630007
126400                       '  20900' OR '  20901' OR '  20902' OR     12640007
126500                       '  20903' OR '  20910' OR '  20911' OR     12650007
126600                       '  20912' OR '  20913' OR                  12660007
126700                       '  20914' OR '  20915' OR '  20916' OR     12670007
126800                       '  20917' OR '  20920' OR '  20921' OR     12680007
126900                       '  20922' OR '  20923' OR                  12690007
127000                       '  20924' OR '  20925' OR '  20926' OR     12700007
127100                       '  20927' OR '  20929' OR '  20930' OR     12710007
127200                       '  20940' OR '  20941' OR                  12720007
127300                       '  20942' OR '  20943' OR '  20950' OR     12730007
127400                       '  20951' OR '  20952' OR '  20953' OR     12740007
127500                       '  20954' OR '  20955' OR                  12750007
127600                       '  20956' OR '  20957' OR '  20960' OR     12760007
127700                       '  20961' OR '  20962' OR '  20963' OR     12770007
127800                       '  20964' OR '  20965' OR                  12780007
127900                       '  20966' OR '  20967' OR '  20969' OR     12790007
128000                       '  23877' OR '  23981' OR '  23989' OR     12800007
128100                       '    226' OR '  23873'))                   12810007
128200      AND                                                         12820007
128300          (SRGX (X2) = '9221' OR '9222' OR                        12830007
128400                       '9223' OR '9224' OR                        12840007
128500                       '9225' OR '9226' OR                        12850007
128600                       '9227' OR '9228' OR                        12860007
128700                       '9229' OR '9925'))                         12870007
128800         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                 12880007
128900         MOVE 26 TO X2                                            12890008
129000         MOVE 26 TO X1.                                           12900008
129100 CAT6-SEARCH-2-EXIT.   EXIT.                                      12910007
129200                                                                  12920007
129300* UNCONTROLLED DIABETES-MELLITUS W OR WO COMPLICTIONS             12930007
129400 CAT7-SEARCH.                                                     12940007
129500     IF  (DDXX (X1) = '  25002' OR '  25003' OR '  25012' OR      12950007
129600                      '  25013' OR '  25022' OR '  25023' OR      12960007
129700                      '  25032' OR '  25033' OR '  25042' OR      12970007
129800                      '  25043' OR '  25052' OR '  25053' OR      12980007
129900                      '  25062' OR '  25063' OR '  25072' OR      12990007
130000                      '  25073' OR '  25082' OR '  25083' OR      13000007
130100                      '  25092' OR '  25093')                     13010007
130200         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.05                 13020007
130300         MOVE 26 TO X1.                                           13030008
130400 CAT7-SEARCH-EXIT.   EXIT.                                        13040007
130500                                                                  13050007
130600* SEVERE PROTEIN CALORIE MALNUTRITION                             13060007
130700 CAT8-SEARCH.                                                     13070007
130800     IF  (DDXX (X1) = '    260' OR '    261' OR '    262')        13080007
130900         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                 13090007
131000         MOVE 26 TO X1.                                           13100008
131100 CAT8-SEARCH-EXIT.   EXIT.                                        13110007
131200                                                                  13120007
131300* EATING AND CONDUCT DISORDERS                                    13130007
131400 CAT9-SEARCH.                                                     13140007
131500     IF  (DDXX (X1) = '   3071' OR '  30750' OR '  31203' OR      13150007
131600                      '  31233' OR '  31234')                     13160007
131700         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                 13170007
131800         MOVE 26 TO X1.                                           13180008
131900 CAT9-SEARCH-EXIT.   EXIT.                                        13190007
132000                                                                  13200007
132100* INFECTIOUS DISEASE                                              13210007
132200 CAT10-SEARCH.                                                    13220007
132300     IF ((DDXX (X1) > '  00999' AND < '  01897') OR               13230007
132400         (DDXX (X1) > '   0199' AND < '   0240') OR               13240007
132500         (DDXX (X1) > '   0259' AND < '   0324') OR               13250007
132600         (DDXX (X1) > '   0328' AND < '   0342') OR               13260007
132700         (DDXX (X1) > '   0359' AND < '   0364') OR               13270007
132800         (DDXX (X1) > '   0387' AND < '   0404') OR               13280007
132900         (DDXX (X1) > '   0459' AND < '   0461') OR               13290007
133000         (DDXX (X1) > '   0461' AND < '   0480') OR               13300007
133100         (DDXX (X1) > '   0489' AND < '   0510') OR               13310007
133200         (DDXX (X1) > '   0510' AND < '   0531') OR               13320007
133300         (DDXX (X1) > '   0549' AND < '   0553') OR               13330007
133400         (DDXX (X1) > '   0567' AND < '   0580') OR               13340007
133500         (DDXX (X1) > '   0599' AND < '   0610') OR               13350007
133600         (DDXX (X1) > '   0619' AND < '   0640') OR               13360007
133700         (DDXX (X1) > '   0649' AND < '   0664') OR               13370007
133800         (DDXX (X1) > '   0719' AND < '   0724') OR               13380007
133900         (DDXX (X1) > '   0727' AND < '   0742') OR               13390007
134000         (DDXX (X1) > '   0759' AND < '   0771') OR               13400007
134100         (DDXX (X1) > '   0781' AND < '   0788') OR               13410007
134200         (DDXX (X1) > '  03280' AND < '  03290') OR               13420007
134300         (DDXX (X1) > '  03639' AND < '  03644') OR               13430007
134400         (DDXX (X1) > '  03680' AND < '  03690') OR               13440007
134500         (DDXX (X1) > '  03809' AND < '  03820') OR               13450007
134600         (DDXX (X1) > '  03839' AND < '  03850') OR               13460007
134700         (DDXX (X1) > '  04040' AND < '  04043') OR               13470007
134800         (DDXX (X1) > '  04080' AND < '  04090') OR               13480007
134900         (DDXX (X1) > '  04099' AND < '  04111') OR               13490007
135000         (DDXX (X1) > '  04499' AND < '  04594') OR               13500007
135100         (DDXX (X1) > '  05309' AND < '  05320') OR               13510007
135200         (DDXX (X1) > '  05439' AND < '  05450') OR               13520007
135300         (DDXX (X1) > '  05570' AND < '  05580') OR               13530007
135400         (DDXX (X1) > '  05599' AND < '  05610') OR               13540007
135500         (DDXX (X1) > '  05670' AND < '  05680') OR               13550007
135600         (DDXX (X1) > '  05809' AND < '  05813') OR               13560007
135700         (DDXX (X1) > '  05880' AND < '  05883') OR               13570007
135800         (DDXX (X1) > '  06639' AND < '  06650') OR               13580007
135900         (DDXX (X1) > '  07019' AND < '  07060') OR               13590007
136000         (DDXX (X1) > '  07270' AND < '  07280') OR               13600007
136100         (DDXX (X1) > '  07419' AND < '  07424') OR               13610007
136200         (DDXX (X1) > '  07880' AND < '  07890') OR               13620007
136300         (DDXX (X1) > '  07949' AND < '  07960') OR               13630007
136400         (DDXX (X1) = '    042' OR '    024' OR '    025' OR      13640007
136500                      '    035' OR '    037' OR '    048' OR      13650007
136600                      '    061' OR '    064' OR '    071' OR      13660007
136700                      '   0382' OR '   0383' OR '   0558' OR      13670007
136800                      '   0559' OR '   0668' OR '   0669' OR      13680007
136900                      '   0700' OR '   0701' OR '   0706' OR      13690007
137000                      '  07070' OR '  07071' OR '   0709' OR      13700007
137100                      '  05821' OR '  05829' OR '  05889' OR      13710007
137200                      '   0743' OR '   0748' OR '    075' OR      13720007
137300                      '  05900' OR '  03812' OR '  04611' OR      13730007
137400                      '  04619' OR '  04671' OR '  04672' OR      13740007
137500                      '  04679' OR '  05101' OR '  05102' OR      13750007
137600                      '  05901' OR '  05909' OR '  05910' OR      13760007
137700                      '  05911' OR '  05912' OR '  05919' OR      13770007
137800                      '  05920' OR '  05921' OR '  05922' OR      13780007
137900                      '   0598' OR '   0599' OR                   13790007
138000                      '   0380'))                                 13800007
138100         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                 13810007
138200         MOVE 26 TO X1.                                           13820008
138300 CAT10-SEARCH-EXIT.   EXIT.                                       13830007
138400                                                                  13840007
138500* DRUG AND/OR ALCOHOL INDUCED MENTAL DISORDERS                    13850007
138600 CAT11-SEARCH.                                                    13860007
138700     IF  (DDXX (X1) = '   2910' OR '   2920' OR '  29212' OR      13870007
138800                      '   2922' OR '  30300' OR                   13880007
138900                      '  30400')                                  13890007
139000         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.03                 13900007
139100         MOVE 26 TO X1.                                           13910008
139200 CAT11-SEARCH-EXIT.   EXIT.                                       13920007
139300                                                                  13930007
139400* CARDIAC CONDITIONS                                              13940007
139500 CAT12-SEARCH.                                                    13950007
139600     IF  (DDXX (X1) = '   3910' OR '   3911' OR '   3912' OR      13960007
139700                      '  40201' OR '  40403' OR '   4160' OR      13970007
139800                      '   4210' OR '   4211' OR '   4219')        13980007
139900         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                 13990007
140000         MOVE 26 TO X1.                                           14000008
140100 CAT12-SEARCH-EXIT.   EXIT.                                       14010007
140200                                                                  14020007
140300* GANGRENE                                                        14030007
140400 CAT13-SEARCH.                                                    14040007
140500     IF  (DDXX (X1) = '  44024' OR '   7854')                     14050007
140600         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.10                 14060007
140700         MOVE 26 TO X1.                                           14070008
140800 CAT13-SEARCH-EXIT.   EXIT.                                       14080007
140900                                                                  14090007
141000* CHRONIC OBSTRUCTIVE PULMONARY DISEASE EFFECTIVE 10/01/2005      14100007
141100 CAT14-SEARCH-100105.                                             14110007
141200     IF  (DDXX (X1) = '  49121' OR '   4941' OR '   5100' OR      14120007
141300                      '  51883' OR '  51884' OR                   14130007
141400                      'V4611' OR 'V4612' OR                       14140007
141500                      'V4613' OR 'V4614')                         14150007
141600         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                 14160007
141700         MOVE 26 TO X1.                                           14170008
141800 CAT14-SEARCH-100105-EXIT.   EXIT.                                14180007
141900                                                                  14190007
142000* ARTIFICIAL OPENINGS - DIGESTIVE AND URINARY                     14200007
142100 CAT15-SEARCH.                                                    14210007
142200     IF  (DDXX (X1) = '  56960' OR '  56961' OR                   14220007
142300                      '  56962' OR '  56969' OR '   9975'  OR     14230007
142400                      'V441'  OR 'V442'  OR 'V443'  OR            14240007
142500                      'V444'  OR 'V4450' OR 'V4451' OR            14250007
142600                      'V4452' OR 'V4459' OR 'V446')               14260007
142700         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.08                 14270007
142800         MOVE 26 TO X1.                                           14280008
142900 CAT15-SEARCH-EXIT.   EXIT.                                       14290007
143000                                                                  14300007
143100* SEVERE MUSCLOSKELETAL AND CONNECTIVE TISSUE                     14310007
143200 CAT16-SEARCH.                                                    14320007
143300     IF  ((DDXX (X1) > '  72999' AND < '  73030') OR              14330007
143400          (DDXX (X1) = '   6960' OR '   7100'))                   14340007
143500         COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.09                 14350007
143600         MOVE 26 TO X1.                                           14360008
143700 CAT16-SEARCH-EXIT.   EXIT.                                       14370007
143800                                                                  14380007
143900* POISONING                                                       14390007
144000 CAT17-SEARCH.                                                    14400007
144100     IF ((DDXX (X1) > '   9669'  AND < '   9690')  OR             14410007
144200         (DDXX (X1) > '   9799'  AND < '   9810')  OR             14420007
144300         (DDXX (X1) > '   9829'  AND < '   9840')  OR             14430007
144400         (DDXX (X1) > '   9889'  AND < '   9898')  OR             14440007
144500         (DDXX (X1) > '  96499'  AND < '  96510')  OR             14450007
144600         (DDXX (X1) > '  96899'  AND < '  96906')  OR             14460007
144700         (DDXX (X1) > '  96969'  AND < '  96974')  OR             14470007
144800         (DDXX (X1) = '   9691' OR '   9692' OR '   9693' OR      14480007
144900                      '   9694' OR '   9695' OR '   9696' OR      14490007
145000                      '   9698' OR '   9699' OR                   14500007
145100                      '   9654' OR '    986' OR '   9770' OR      14510007
145200                      '  96909' OR '  96979'))                    14520007
145300        COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                  14530007
145400        MOVE 26 TO X1.                                            14540008
145500 CAT17-SEARCH-EXIT.   EXIT.                                       14550007
145600***************************************************************   14560007
145700******       L A S T   S O U R C E   S T A T E M E N T    *****   14570007
