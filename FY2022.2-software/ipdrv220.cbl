000100 IDENTIFICATION DIVISION.                                         00010037
000200 PROGRAM-ID.    IPDRV220.                                         00020037
000300******************************************************************00030037
000400* THIS PROGRAM CALLS THE IP CALC PROGRAM                          00040037
000500******************************************************************00050037
000600*--------- FY 2022 UPDATE ----------------------------------------00060038
000700*  UPDATED TO CALL IPCAL220                                       00070038
000900******************************************************************00090037
001000 DATE-COMPILED.                                                   00100037
001100 ENVIRONMENT DIVISION.                                            00110037
001200 CONFIGURATION SECTION.                                           00120037
001300 SOURCE-COMPUTER.            IBM-370.                             00130037
001400 OBJECT-COMPUTER.            IBM-370.                             00140037
001500 INPUT-OUTPUT  SECTION.                                           00150037
001600 FILE-CONTROL.                                                    00160037
001700 DATA DIVISION.                                                   00170037
001800 FILE SECTION.                                                    00180037
001900                                                                  00190037
002000 WORKING-STORAGE SECTION.                                         00200037
002100 01  FILLER                PIC X(40)  VALUE                       00210037
002200     'IPDRV220 - W O R K I N G   S T O R A G E'.                  00220037
002300 01  DRV-VERSION           PIC X(05) VALUE 'D22.0'.               00230037
002400 01  IPCAL220              PIC X(08) VALUE 'IPCAL220'.            00240037
002410 01  IPCAL210              PIC X(08) VALUE 'IPCAL210'.            00241037
002500 01  IPCAL202              PIC X(08) VALUE 'IPCAL202'.            00250037
002600 01  IPCAL191              PIC X(08) VALUE 'IPCAL191'.            00260037
002700 01  IPCAL180              PIC X(08) VALUE 'IPCAL180'.            00270037
002800 01  IPCAL170              PIC X(08) VALUE 'IPCAL170'.            00280037
002900 01  IPCAL161              PIC X(08) VALUE 'IPCAL161'.            00290037
003000 01  IPCAL150              PIC X(08) VALUE 'IPCAL150'.            00300037
003100 01  IPCAL140              PIC X(08) VALUE 'IPCAL140'.            00310037
003200 01  IPCAL130              PIC X(08) VALUE 'IPCAL130'.            00320037
003300 01  IPCAL121              PIC X(08) VALUE 'IPCAL121'.            00330037
003400 01  IPCAL120              PIC X(08) VALUE 'IPCAL120'.            00340037
003500 01  IPCAL112              PIC X(08) VALUE 'IPCAL112'.            00350037
003600 01  IPCAL111              PIC X(08) VALUE 'IPCAL111'.            00360037
003700 01  IPCAL110              PIC X(08) VALUE 'IPCAL110'.            00370037
003800 01  IPCAL102              PIC X(08) VALUE 'IPCAL102'.            00380037
003900 01  IPCAL100              PIC X(08) VALUE 'IPCAL100'.            00390037
004000 01  IPCAL094              PIC X(08) VALUE 'IPCAL094'.            00400037
004100 01  IPCAL09A              PIC X(08) VALUE 'IPCAL09A'.            00410037
004200 01  IPCAL08A              PIC X(08) VALUE 'IPCAL08A'.            00420037
004300 01  IPCAL086              PIC X(08) VALUE 'IPCAL086'.            00430037
004400 01  IPCAL076              PIC X(08) VALUE 'IPCAL076'.            00440037
004500 01  IPCAL057              PIC X(08) VALUE 'IPCAL057'.            00450037
004600*01  W-WI-PCT-REDUC-FY2020 PIC S9(01)V9(02) VALUE -0.05.          00460038
004700*01  W-WI-PCT-ADJ-FY2020   PIC 9(01)V9(02)  VALUE 0.95.           00470038
004800*01  W-FY2021-BEGIN-DT     PIC 9(08) VALUE 20201001.              00480038
004900*01  W-FY2021-END-DT       PIC 9(08) VALUE 20210930.              00490038
005000 01  TABLES-LOADED-SW      PIC 9(01)  VALUE 0.                    00500037
005100 01  EOF-SW                PIC 9(01)  VALUE 0.                    00510037
005200 01  PROV-STAT.                                                   00520037
005300     02  PROV-STAT1     PIC X.                                    00530037
005400     02  PROV-STAT2     PIC X.                                    00540037
005500                                                                  00550037
005600 01  MSAX-STAT.                                                   00560037
005700     02  MSAX-STAT1     PIC X.                                    00570037
005800     02  MSAX-STAT2     PIC X.                                    00580037
005900                                                                  00590037
006000 01  CBSA-STAT.                                                   00600037
006100     02  CBSA-STAT1     PIC X.                                    00610037
006200     02  CBSA-STAT2     PIC X.                                    00620037
006300                                                                  00630037
006400 01  HOLD-PROV-MSAX.                                              00640037
006500         10  H-MSAX-PROV-BLANK   PIC X(2).                        00650037
006600         10  H-MSAX-PROV-STATE.                                   00660037
006700             15  FILLER          PIC X.                           00670037
006800             15  H-MSAX-LAST-POS PIC X.                           00680037
006900                                                                  00690037
007000 01  HOLD-PROV-CBSA.                                              00700037
007100         10  H-CBSA-PROV-BLANK   PIC X(3).                        00710037
007200         10  H-CBSA-PROV-STATE.                                   00720037
007300             15  FILLER          PIC X.                           00730037
007400             15  H-CBSA-LAST-POS PIC X.                           00740037
007500                                                                  00750037
007600**================================================================00760037
007700*      THIS IS THE WAGE-INDEX RECORD THAT WILL BE PASSED TO   *   00770037
007800*      THE IPCAL056 PROGRAM FOR PROCESSING                        00780037
007900**================================================================00790037
008000 01  WAGE-NEW-INDEX-RECORD.                                       00800037
008100     05  W-NEW-MSA               PIC 9(4).                        00810037
008200     05  W-NEW-SIZE              PIC X(01).                       00820037
008300         88  NEW-LARGE-URBAN       VALUE 'L'.                     00830037
008400         88  NEW-OTHER-URBAN       VALUE 'O'.                     00840037
008500         88  NEW-ALL-RURAL         VALUE 'R'.                     00850037
008600     05  W-NEW-EFF-DATE.                                          00860037
008700          10  W-NEW-EFF-DATE-CC   PIC 9(2).                       00870037
008800          10  W-NEW-EFF-DATE-YMD.                                 00880037
008900              15  W-NEW-EFF-DATE-YY   PIC 9(2).                   00890037
009000              15  W-NEW-EFF-DATE-MM   PIC 9(2).                   00900037
009100              15  W-NEW-EFF-DATE-DD   PIC 9(2).                   00910037
009200     05  FILLER              PIC X.                               00920037
009300     05  W-NEW-INDEX-RECORD      PIC S9(02)V9(04).                00930037
009400     05  FILLER                  PIC S9(02)V9(04).                00940037
009500                                                                  00950037
009600**================================================================00960037
009700*      THIS IS THE WAGE-INDEX RECORD THAT WILL BE PASSED TO   *   00970037
009800*      THE IPCAL    PROGRAM FOR PROCESSING                        00980037
009900**================================================================00990037
010000 01  CBSA-WAGE-INDEX-RECORD.                                      01000037
010100     05  W-CBSA               PIC 9(5).                           01010037
010200     05  W-CBSA-X  REDEFINES W-CBSA PIC X(05).                    01020037
010300     05  W-CBSA-SIZE             PIC X(01).                       01030037
010400         88  W-CBSA-LARGE-URBAN       VALUE 'L'.                  01040037
010500         88  W-CBSA-OTHER-URBAN       VALUE 'O'.                  01050037
010600         88  W-CBSA-ALL-RURAL         VALUE 'R'.                  01060037
010700     05  W-CBSA-EFF-DATE.                                         01070037
010800          10  W-CBSA-EFF-DATE-CC       PIC 9(2).                  01080037
010900          10  W-CBSA-EFF-DATE-YMD.                                01090037
011000              15  W-CBSA-EFF-DATE-YY   PIC 9(2).                  01100037
011100              15  W-CBSA-EFF-DATE-MM   PIC 9(2).                  01110037
011200              15  W-CBSA-EFF-DATE-DD   PIC 9(2).                  01120037
011300     05  FILLER             PIC X.                                01130037
011400     05  W-CBSA-INDEX       PIC S9(02)V9(04).                     01140037
011500     05  FILLER             PIC S9(02)V9(04).                     01150037
011600                                                                  01160037
011700                                                                  01170037
011800**==============================================================**01180037
011900*   MSAX RECORD PASSED OPTION B                                   01190037
012000**==============================================================**01200037
012100 01  MSAX-TABLE-FROM-USER.                                        01210037
012200     05  FILLER                     PIC X(32000).                 01220037
012300     05  FILLER                     PIC X(30000).                 01230037
012400     05  FILLER                     PIC X(30000).                 01240037
012500                                                                  01250037
012600**==============================================================**01260037
012700*   CBSA RECORD PASSED OPTION B                                   01270037
012800**==============================================================**01280037
012900 01  CBSA-TABLE-FROM-USER.                                        01290037
013000     05  FILLER                     PIC X(32000).                 01300037
013100     05  FILLER                     PIC X(30000).                 01310037
013200     05  FILLER                     PIC X(30000).                 01320037
013300                                                                  01330037
013400**==============================================================**01340037
013500*   PROV RECORD PASSED OPTION P                                   01350037
013600**==============================================================**01360037
013700 01  PROV-NEW-HOLD.                                               01370037
013800     02  PROV-NEWREC-HOLD1.                                       01380037
013900         05  P-NEW-NPI10.                                         01390037
014000             10  P-NEW-NPI8             PIC X(08).                01400037
014100             10  P-NEW-NPI-FILLER       PIC X(02).                01410037
014200         05  P-NEW-PROVIDER-NO.                                   01420037
014300             10  P-NEW-STATE            PIC 9(02).                01430037
014400             10  FILLER                 PIC X(04).                01440037
014500         05  P-NEW-DATE-DATA.                                     01450037
014600             10  P-NEW-EFF-DATE.                                  01460037
014700                 15  P-NEW-EFF-DT-CC    PIC 9(02).                01470037
014800                 15  P-NEW-EFF-DT-YY    PIC 9(02).                01480037
014900                 15  P-NEW-EFF-DT-MM    PIC 9(02).                01490037
015000                 15  P-NEW-EFF-DT-DD    PIC 9(02).                01500037
015100             10  P-NEW-FY-BEGIN-DATE.                             01510037
015200                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).                01520037
015300                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).                01530037
015400                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).                01540037
015500                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).                01550037
015600             10  P-NEW-REPORT-DATE.                               01560037
015700                 15  P-NEW-REPORT-DT-CC PIC 9(02).                01570037
015800                 15  P-NEW-REPORT-DT-YY PIC 9(02).                01580037
015900                 15  P-NEW-REPORT-DT-MM PIC 9(02).                01590037
016000                 15  P-NEW-REPORT-DT-DD PIC 9(02).                01600037
016100             10  P-NEW-TERMINATION-DATE.                          01610037
016200                 15  P-NEW-TERM-DT-CC   PIC 9(02).                01620037
016300                 15  P-NEW-TERM-DT-YY   PIC 9(02).                01630037
016400                 15  P-NEW-TERM-DT-MM   PIC 9(02).                01640037
016500                 15  P-NEW-TERM-DT-DD   PIC 9(02).                01650037
016600         05  P-NEW-WAIVER-CODE          PIC X(01).                01660037
016700             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              01670037
016800         05  P-NEW-INTER-NO             PIC 9(05).                01680037
016900         05  P-NEW-PROVIDER-TYPE        PIC X(02).                01690037
017000             88  P-N-SOLE-COMMUNITY-PROV    VALUE '01' '11'.      01700037
017100             88  P-N-REFERRAL-CENTER        VALUE '07' '11'       01710037
017200                                                  '15' '17'       01720037
017300                                                  '22'.           01730037
017400             88  P-N-INDIAN-HEALTH-SERVICE  VALUE '08'.           01740037
017500             88  P-N-REDESIGNATED-RURAL-YR1 VALUE '09'.           01750037
017600             88  P-N-REDESIGNATED-RURAL-YR2 VALUE '10'.           01760037
017700             88  P-N-SOLE-COM-REF-CENT      VALUE '11'.           01770037
017800             88  P-N-MDH-REBASED-FY90       VALUE '14' '15'.      01780037
017900             88  P-N-MDH-RRC-REBASED-FY90   VALUE '15'.           01790037
018000             88  P-N-SCH-REBASED-FY90       VALUE '16' '17'.      01800037
018100             88  P-N-SCH-RRC-REBASED-FY90   VALUE '17'.           01810037
018200             88  P-N-MEDICAL-ASSIST-FACIL   VALUE '18'.           01820037
018300             88  P-N-EACH                   VALUE '21' '22'.      01830037
018400             88  P-N-EACH-REFERRAL-CENTER   VALUE '22'.           01840037
018500             88  P-N-NHCMQ-II-SNF           VALUE '32'.           01850037
018600             88  P-N-NHCMQ-III-SNF          VALUE '33'.           01860037
018700         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).                01870037
018800             88  P-N-NEW-ENGLAND            VALUE  1.             01880037
018900             88  P-N-MIDDLE-ATLANTIC        VALUE  2.             01890037
019000             88  P-N-SOUTH-ATLANTIC         VALUE  3.             01900037
019100             88  P-N-EAST-NORTH-CENTRAL     VALUE  4.             01910037
019200             88  P-N-EAST-SOUTH-CENTRAL     VALUE  5.             01920037
019300             88  P-N-WEST-NORTH-CENTRAL     VALUE  6.             01930037
019400             88  P-N-WEST-SOUTH-CENTRAL     VALUE  7.             01940037
019500             88  P-N-MOUNTAIN               VALUE  8.             01950037
019600             88  P-N-PACIFIC                VALUE  9.             01960037
019700         05  P-NEW-CURRENT-DIV   REDEFINES                        01970037
019800                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).         01980037
019900             88  P-N-VALID-CENSUS-DIV    VALUE 1 THRU 9.          01990037
020000         05  P-NEW-MSA-DATA.                                      02000037
020100             10  P-NEW-CHG-CODE-INDEX       PIC X.                02010037
020200             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 02020037
020300             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   02030037
020400                             P-NEW-GEO-LOC-MSAX  PIC 9(04).       02040037
020500             10  P-NEW-GEO-LOC-MSA-AST REDEFINES                  02050037
020600                             P-NEW-GEO-LOC-MSA9.                  02060037
020700                 15  P-NEW-GEO-MSA-1ST    PIC X.                  02070037
020800                 15  P-NEW-GEO-MSA-2ND    PIC X.                  02080037
020900                 15  P-NEW-GEO-MSA-3RD    PIC X.                  02090037
021000                 15  P-NEW-GEO-MSA-4TH    PIC X.                  02100037
021100             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 02110037
021200             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 02120037
021300             10  P-NEW-STAND-AMT-LOC-MSA9                         02130037
021400       REDEFINES P-NEW-STAND-AMT-LOC-MSA.                         02140037
021500                 15  P-NEW-RURAL-1ST.                             02150037
021600                     20  P-NEW-STAND-RURAL  PIC XX.               02160037
021700                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    02170037
021800                 15  P-NEW-RURAL-2ND        PIC XX.               02180037
021900         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                    02190037
022000                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           02200037
022100                 88  P-NEW-SCH-YR82       VALUE   '82'.           02210037
022200                 88  P-NEW-SCH-YR87       VALUE   '87'.           02220037
022300         05  P-NEW-LUGAR                    PIC X.                02230037
022400         05  P-NEW-TEMP-RELIEF-IND          PIC X.                02240037
022500             88  P-NEW-LOW-VOL25PCT     VALUE 'Y'.                02250037
022600***          Y = LOW VOLUME PERCENTAGE  25 % ADD ON               02260037
022700         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                02270037
022800         05  FILLER                         PIC X(05).            02280037
022900     02  PROV-NEWREC-HOLD2.                                       02290037
023000         05  P-NEW-VARIABLES.                                     02300037
023100             10  P-NEW-CMI-ADJ-CPD       PIC  9(05)V9(02).        02310037
023200             10  P-NEW-COLA              PIC  9(01)V9(03).        02320037
023300             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).        02330037
023400             10  P-NEW-BED-SIZE          PIC  9(05).              02340037
023500             10  P-NEW-CCR               PIC  9(01)V9(03).        02350037
023600             10  P-NEW-CMI               PIC  9(01)V9(04).        02360037
023700             10  P-NEW-SSI-RATIO         PIC  V9(04).             02370037
023800             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).             02380037
023900             10  P-NEW-PPS-BLEND-YR-IND  PIC  X(01).              02390037
024000             10  P-NEW-PRUP-UPDTE-FACTOR PIC  9(01)V9(05).        02400037
024100             10  P-NEW-DSH-PERCENT       PIC  V9(04).             02410037
024200             10  P-NEW-FYE-DATE.                                  02420037
024300                 15  P-NEW-FYE-CC        PIC 99.                  02430037
024400                 15  P-NEW-FYE-YY        PIC 99.                  02440037
024500                 15  P-NEW-FYE-MM        PIC 99.                  02450037
024600                 15  P-NEW-FYE-DD        PIC 99.                  02460037
024700         05  P-NEW-CBSA-DATA.                                     02470037
024800             10  P-NEW-CBSA-SPEC-PAY-IND    PIC X.                02480037
024900                 88  P-NEW-CBSA-WI-GEO        VALUE 'N'.          02490037
025000                 88  P-NEW-CBSA-WI-RECLASS    VALUE 'Y'.          02500037
025100                 88  P-NEW-CBSA-WI-SPECIAL    VALUE '1' '2'.      02510037
025200***                  1 = ANYTHING OR HOLD HARMLESS WITH SPEC WI   02520037
025300***                  2 = RECLASS WITH SPEC WI                     02530037
025400             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.                 02540037
025500                 88  P-NEW-CBSA-HOSP-QUAL-MET   VALUE '1'.        02550037
025600                 88  P-NEW-CBSA-HOSP-QUAL-25PER VALUE '2'.        02560037
025700                 88  P-NEW-CBSA-HOSP-QUAL-BOTH  VALUE '3'.        02570037
025800             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.  02580037
025900             10  P-NEW-CBSA-GEO-LOC9  REDEFINES                   02590037
026000                             P-NEW-CBSA-GEO-LOC  PIC 9(05).       02600037
026100             10  P-NEW-CBSA-GEO-LOC-AST REDEFINES                 02610037
026200                             P-NEW-CBSA-GEO-LOC9.                 02620037
026300                 15  P-NEW-CBSA-GEO-1ST    PIC X.                 02630037
026400                 15  P-NEW-CBSA-GEO-2ND    PIC X.                 02640037
026500                 15  P-NEW-CBSA-GEO-3RD    PIC X.                 02650037
026600                 15  P-NEW-CBSA-GEO-4TH    PIC X.                 02660037
026700                 15  P-NEW-CBSA-GEO-5TH    PIC X.                 02670037
026800             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.  02680037
026900             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.  02690037
027000             10  P-NEW-CBSA-STAND-AMT-LOC-MSA9                    02700037
027100       REDEFINES P-NEW-CBSA-STAND-AMT-LOC.                        02710037
027200               15  P-NEW-CBSA-RURAL-1ST.                          02720037
027300                   20  P-NEW-CBSA-STAND-RURAL  PIC XXX.           02730037
027400                      88  P-NEW-CBSA-STD-RURAL-CHECK VALUE '   '. 02740037
027500               15  P-NEW-CBSA-RURAL-2ND    PIC XX.                02750037
027600             10  P-NEW-CBSA-SPEC-WI          PIC 9(02)V9(04).     02760037
027700             10  P-NEW-CBSA-SPEC-WI-N  REDEFINES                  02770037
027800                 P-NEW-CBSA-SPEC-WI          PIC 9(06).           02780037
027900     02  PROV-NEWREC-HOLD3.                                       02790037
028000         05  P-NEW-PASS-AMT-DATA.                                 02800037
028100             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.          02810037
028200             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.          02820037
028300             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.          02830037
028400             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          02840037
028500         05  P-NEW-CAPI-DATA.                                     02850037
028600             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 02860037
028700             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          02870037
028800             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          02880037
028900             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        02890037
029000             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             02900037
029100             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 02910037
029200             15  P-NEW-CAPI-IME            PIC 9V9999.            02920037
029300             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          02930037
029400             15  P-VAL-BASED-PURCH-SCORE    PIC 9V999.            02940037
029500*-----------------------------------------------------------------02950037
029600*                SUPPLEMENTAL WAGE INDEX                          02960037
029700*    1=PRIOR YEAR WAGE INDEX                                      02970037
029800*    2=CURRENT YEAR IPPS-COMPARABLE WAGE INDEX (LTCHS ONLY)       02980037
029900*    3=FUTURE USE                                                 02990037
030000*    4=FUTURE USE                                                 03000037
030100         05  P-NEW-SUPPLEMENTAL-WI.                               03010037
030200             10  P-NEW-SUPP-WI-IND         PIC X.                 03020037
030300                 88 SUPP-WI-PRIOR-YEAR     VALUE '1'.             03030037
030400             10  P-NEW-SUPP-WI             PIC 9(2)V9(04).        03040037
030500         05  FILLER                        PIC X(11).             03050037
030600**================================================================03060037
030700                                                                  03070037
030800 LINKAGE SECTION.                                                 03080037
030900                                                                  03090037
031000**========================================================        03100037
031100*    PASSED AND RETURNED BY IPCAL                     *           03110037
031200**==============================*========================*        03120037
031300 01  BILL-INPUT-DATA.                                             03130037
031400     05  BILL-IN-DATA.                                            03140037
031500         10  BILL-NPI-NUMBER.                                     03150037
031600             15  BILL-NPI            PIC X(08).                   03160037
031700             15  BILL-NPI-FILLER     PIC X(02).                   03170037
031800         10  BILL-PROVIDER-NO        PIC X(06).                   03180037
031900         10  BILL-HIC-NO             PIC X(12).                   03190037
032000         10  BILL-DISCHARGE-DATE.                                 03200037
032100             15  BILL-D-CC           PIC 9(02).                   03210037
032200             15  BILL-D-YY           PIC 9(02).                   03220037
032300             15  BILL-D-MM           PIC 9(02).                   03230037
032400             15  BILL-D-DD           PIC 9(02).                   03240037
032500         10  BILL-PATIENT-STATUS     PIC X(02).                   03250037
032600         10  BILL-AGE                PIC 9(03).                   03260037
032700         10  BILL-DRG                PIC 9(03).                   03270037
032800         10  BILL-LOS                PIC 9(05).                   03280037
032900         10  BILL-OUTL-OCCUR-IND     PIC X(01).                   03290037
033000         10  BILL-SRC-OF-ADMISSION   PIC X(01).                   03300037
033100         10  BILL-ECT-NO-OF-UNITS    PIC 9(03).                   03310037
033200         10  BILL-CHARGES-CLAIMED    PIC 9(07)V9(02).             03320037
033300         10  BILL-OTHER-DIAG-DATA    PIC X(175).                  03330037
033400         10  BILL-OTHER-PROC-DATA    PIC X(175).                  03340037
033500         10  BILL-PRIOR-DAYS         PIC 9(03).                   03350037
033600**========================================================        03360037
033700*    PASSED AND RETURNED BY IPCAL                     *           03370037
033800**======================================================**        03380037
033900 01  IPF-DATA-VARIABLES.                                          03390037
034000         10  IPF-RTC                 PIC 9(02).                   03400037
034100         10  IPF-MSA-CBSA            PIC X(05).                   03410037
034200         10  IPF-MSA-CODE REDEFINES IPF-MSA-CBSA.                 03420037
034300             15  IPF-MSA             PIC X(04).                   03430037
034400             15  FILLER              PIC X.                       03440037
034500         10  IPF-CBSA-CODE REDEFINES IPF-MSA-CBSA.                03450037
034600             15  IPF-CBSA            PIC X(05).                   03460037
034700         10  IPF-WAGE-INDX           PIC 9(02)V9(04).             03470037
034800         10  IPF-LABOR-SHARE         PIC 9(01)V9(05).             03480037
034900         10  IPF-NLABOR-SHARE        PIC 9(01)V9(05).             03490037
035000         10  IPF-COLA                PIC 9(01)V9(03).             03500037
035100         10  IPF-STD-FACTOR          PIC 9(01)V9(05).             03510037
035200         10  IPF-COMORB-FACTOR       PIC 9(01)V9(05).             03520037
035300         10  IPF-AGE-ADJ             PIC 9(01)V9(02).             03530037
035400         10  IPF-DRG-FACTOR          PIC 9(01)V9(02).             03540037
035500         10  IPF-GEO-RURAL-ADJ       PIC 9(01)V9(02).             03550037
035600         10  IPF-EMERG-ADJ           PIC 9(01)V9(02).             03560037
035700         10  IPF-TEACH-ADJ           PIC 9(01)V9(02).             03570037
035800         10  IPF-FED-PPS-BLEND-IND   PIC X.                       03580037
035900         10  IPF-CAL-VERSION         PIC X(05).                   03590037
036000         10  IPF-CSTCHG-RATIO        PIC 9(01)V9(03).             03600037
036100         10  FILLER                  PIC X(08).                   03610037
036200                                                                  03620037
036300**======================================================**        03630037
036400*    PASSED AND RETURNED BY IPCAL                     *           03640037
036500**======================================================**        03650037
036600 01  IPF-ADDITIONAL-VARIABLES.                                    03660037
036700     02  IPF-MF-VARIABLES.                                        03670037
036800         10  IPF-100PCT-STOPLOS-AMT     PIC 9(07)V9(02).          03680037
036900         10  IPF-TOT-PAYMENT            PIC 9(07)V9(02).          03690037
037000         10  IPF-FED-PAYMENT            PIC 9(07)V9(02).          03700037
037100         10  IPF-FAC-PAYMENT            PIC 9(07)V9(02).          03710037
037200         10  IPF-ECT-PAYMENT            PIC 9(07)V9(02).          03720037
037300         10  IPF-OUTLIER-PAYMENT        PIC 9(07)V9(02).          03730037
037400         10  IPF-OUTL-COST              PIC 9(07)V9(02).          03740037
037500         10  IPF-OUTL-ADJ-COST          PIC 9(07)V9(02).          03750037
037600         10  IPF-OUTL-PER-DIEM-AMT      PIC 9(07)V9(02).          03760037
037700         10  IPF-OUTL-THRES-AMT         PIC 9(07)V9(02).          03770037
037800         10  IPF-OUTL-THRES-ADJ-AMT     PIC 9(07)V9(02).          03780037
037900         10  IPF-ADJUSTED-PER-DIEM-AMT  PIC 9(07)V9(02).          03790037
038000         10  IPF-WAGE-ADJ-AMT           PIC 9(07)V9(02).          03800037
038100         10  IPF-LABOR-BASE-AMT         PIC 9(07)V9(05).          03810037
038200         10  IPF-NLABOR-BASE-AMT        PIC 9(07)V9(05).          03820037
038300         10  IPF-OUTL-LABOR-BASE-AMT    PIC 9(07)V9(05).          03830037
038400         10  IPF-OUTL-NLABOR-BASE-AMT   PIC 9(07)V9(05).          03840037
038500         10  IPF-BUDGNUT-RATE-AMT       PIC 9(05)V9(02).          03850037
038600         10  IPF-ECT-RATE-AMT           PIC 9(05)V9(02).          03860037
038700         10  IPF-TEACH-PAYMENT          PIC 9(07)V9(02).          03870037
038800         10  FILLER                     PIC X(01).                03880037
038900      02 IPF-PC-VARIABLES.                                        03890037
039000         10  IPF-PC-DATA                PIC X(44).                03900037
039100                                                                  03910037
039200 01  PRICER-OPT-VERS-SW.                                          03920037
039300     02  PRICER-OPTION-SW               PIC X(01).                03930037
039400         88  VARIABLES                  VALUE 'S'.                03940037
039500         88  PROV-RECORD-PASSED         VALUE 'P'.                03950037
039600         88  ALL-TABLES-PASSED          VALUE 'B'.                03960037
039700     02  IPF-VERSIONS.                                            03970037
039800         10  IPDRV-VERSION              PIC X(05).                03980037
039900                                                                  03990037
040000**===============================================================*04000037
040100* THE PROVIDER SPECIFIC PASSED FROM CALLING PROGRAM              *04010037
040200**===============================================================*04020037
040300 01  PROV-RECORD-FROM-USER.                                       04030037
040400     02  PROV-FROM-USER-HOLD1           PIC X(80).                04040037
040500     02  PROV-FROM-USER-HOLD2           PIC X(80).                04050037
040600     02  PROV-FROM-USER-HOLD3           PIC X(80).                04060037
040700                                                                  04070037
040800 01  MSAX-WI-TABLE.                                               04080037
040900     05  M-MSAX-DATA                OCCURS 4000                   04090037
041000                                    INDEXED BY MU1 MU2 MU3.       04100037
041100         10  M-MSAX-MSA             PIC X(4).                     04110037
041200         10  M-MSAX-SIZE            PIC X(01).                    04120037
041300         10  M-MSAX-EFF-DATE        PIC X(08).                    04130037
041400         10  M-MSAX-WAGE-INDX1      PIC S9(02)V9(04).             04140037
041500         10  M-MSAX-WAGE-INDX2      PIC S9(02)V9(04).             04150037
041600                                                                  04160037
041700 01  CBSA-WI-TABLE.                                               04170037
041800     05  TB-CBSA-DATA                OCCURS 7000                  04180037
041900                                    INDEXED BY MA1 MA2 MA3.       04190037
042000         10  TB-CBSA                PIC X(5).                     04200037
042100         10  TB-CBSA-SIZE           PIC X(01).                    04210037
042200         10  TB-CBSA-EFF-DATE       PIC X(08).                    04220037
042300         10  TB-CBSA-WAGE-INDX1     PIC S9(02)V9(04).             04230037
042400         10  TB-CBSA-WAGE-INDX2     PIC S9(02)V9(04).             04240037
042500                                                                  04250037
042600**============================================================    04260037
042700 PROCEDURE DIVISION  USING BILL-INPUT-DATA                        04270037
042800                           IPF-DATA-VARIABLES                     04280037
042900                           IPF-ADDITIONAL-VARIABLES               04290037
043000                           PRICER-OPT-VERS-SW                     04300037
043100                           PROV-RECORD-FROM-USER                  04310037
043200                           MSAX-WI-TABLE                          04320037
043300                           CBSA-WI-TABLE.                         04330037
043400                                                                  04340037
043500**==============================================================**04350037
043600*    PROCESSING:                                                  04360037
043700*        A. THIS MODULE WILL CALL THE IPCAL MODULES.              04370037
043800*        B. THIS MODULE WILL LOAD ALL TABLES THE FIRST TIME THIS  04380037
043900*           SUBROUTINE IS CALLED.                                 04390037
044000*        C. THE PROV-RECORD AND WAGE-INDEX-RECORD ASSOCIATED WITH*04400037
044100*           EACH BILL WILL BE PASSED TO THE IPCAL PROGRAMS.       04410037
044200*        D. CALL COMORBIDITY GROUPER AND RETURN A                 04420037
044300*           APPLIED COMORBIDITY ADJUSTER                          04430037
044400**==============================================================**04440037
044500                                                                  04450037
044600     MOVE DRV-VERSION TO IPDRV-VERSION.                           04460037
044700                                                                  04470037
044800     MOVE ALL '0' TO IPF-ADDITIONAL-VARIABLES                     04480037
044900                     IPF-DATA-VARIABLES.                          04490037
045020                                                                  04502039
045100**==============================================================**04510037
045200***     RTC = 98 >> A BILL LESS THEN 20050101                     04520037
045300                                                                  04530037
045400     IF BILL-DISCHARGE-DATE < 20050101                            04540037
045500             MOVE ALL '0' TO  IPF-ADDITIONAL-VARIABLES            04550037
045600                              IPF-DATA-VARIABLES                  04560037
045700             MOVE 98 TO IPF-RTC                                   04570037
045800             GOBACK.                                              04580037
045900**==============================================================**04590037
046000                                                                  04600037
046100 0010-PROCESS-RECORDS.                                            04610037
046200**==============================================================**04620037
046300***  GET THE PROVIDER RECORD                                      04630037
046400                                                                  04640037
046500     MOVE PROV-RECORD-FROM-USER TO PROV-NEW-HOLD.                 04650037
046600     IF PROV-RECORD-FROM-USER <= SPACES                           04660037
046700        MOVE 51 TO IPF-RTC                                        04670037
046800        MOVE ALL '0' TO  IPF-ADDITIONAL-VARIABLES                 04680037
046900        GOBACK                                                    04690037
047000     END-IF.                                                      04700037
047100                                                                  04710037
047200     PERFORM 1350-N-CHECK-MSA THRU 1350-N-EXIT.                   04720037
047300                                                                  04730037
047400     IF BILL-DISCHARGE-DATE < P-NEW-EFF-DATE                      04740037
047500        MOVE 55 TO IPF-RTC                                        04750037
047600        GOBACK.                                                   04760037
047700                                                                  04770037
047800     IF BILL-DISCHARGE-DATE > 20060630 AND                        04780037
047900        P-NEW-EFF-DATE < 20060701                                 04790037
048000        MOVE 55 TO IPF-RTC                                        04800037
048100        GOBACK.                                                   04810037
048200                                                                  04820037
048300     IF P-NEW-EFF-DATE < 20060701                                 04830037
048400        PERFORM 0500-GET-MSA THRU 0500-EXIT                       04840037
048500     ELSE                                                         04850037
048600        PERFORM 0550-GET-CBSA THRU 0550-EXIT.                     04860037
048700                                                                  04870037
048800***     RTC = 52  --  WAGE-INDEX NOT FOUND                        04880037
048900                                                                  04890037
049000     IF IPF-RTC = 52                                              04900037
049100          MOVE ALL '0' TO  IPF-ADDITIONAL-VARIABLES               04910037
049200          GOBACK.                                                 04920037
049300                                                                  04930037
049400**==============================================================**04940037
049500** MAKE SURE DATE IS CODED THE DAY BEFORE THE EFFECTIVE DATE    **04950037
049600**==============================================================**04960037
049700** THIS NEXT CALL WILL PROCESS 2022 BILLS WITH                    04970038
049800**      A DISCHARGE DATE ON OR AFTER 20211001                     04980038
049900**==============================================================**04990037
050000     IF BILL-DISCHARGE-DATE                                       05000037
050100              > 20210930                                          05010037
050200         CALL  IPCAL220 USING BILL-INPUT-DATA                     05020037
050300                              IPF-DATA-VARIABLES                  05030037
050400                              IPF-ADDITIONAL-VARIABLES            05040037
050500                              PRICER-OPT-VERS-SW                  05050037
050600                              PROV-NEW-HOLD                       05060037
050700                              CBSA-WAGE-INDEX-RECORD              05070037
050800         GOBACK.                                                  05080037
050810**==============================================================**05081037
050820**          THIS NEXT CALL WILL PROCESS 2021 BILLS WITH           05082037
050830**              A DISCHARGE DATE ON OR AFTER 20201001             05083037
050840**==============================================================**05084037
050850     IF BILL-DISCHARGE-DATE                                       05085037
050860              > 20200930                                          05086037
050870         CALL  IPCAL210 USING BILL-INPUT-DATA                     05087037
050880                              IPF-DATA-VARIABLES                  05088037
050890                              IPF-ADDITIONAL-VARIABLES            05089037
050891                              PRICER-OPT-VERS-SW                  05089137
050892                              PROV-NEW-HOLD                       05089237
050893                              CBSA-WAGE-INDEX-RECORD              05089337
050894         GOBACK.                                                  05089437
050900**==============================================================**05090037
051000**          THIS NEXT CALL WILL PROCESS 2020 BILLS WITH           05100037
051100**              A DISCHARGE DATE ON OR AFTER 20191001             05110037
051200**==============================================================**05120037
051300     IF BILL-DISCHARGE-DATE                                       05130037
051400              > 20190930                                          05140037
051500         CALL  IPCAL202 USING BILL-INPUT-DATA                     05150037
051600                              IPF-DATA-VARIABLES                  05160037
051700                              IPF-ADDITIONAL-VARIABLES            05170037
051800                              PRICER-OPT-VERS-SW                  05180037
051900                              PROV-NEW-HOLD                       05190037
052000                              CBSA-WAGE-INDEX-RECORD              05200037
052100         GOBACK.                                                  05210037
052200                                                                  05220037
052300**==============================================================**05230037
052400**          THIS NEXT CALL WILL PROCESS 2019 BILLS WITH           05240037
052500**              A DISCHARGE DATE ON OR AFTER 20181001             05250037
052600**==============================================================**05260037
052700     IF BILL-DISCHARGE-DATE                                       05270037
052800              > 20180930                                          05280037
052900         CALL  IPCAL191 USING BILL-INPUT-DATA                     05290037
053000                              IPF-DATA-VARIABLES                  05300037
053100                              IPF-ADDITIONAL-VARIABLES            05310037
053200                              PRICER-OPT-VERS-SW                  05320037
053300                              PROV-NEW-HOLD                       05330037
053400                              CBSA-WAGE-INDEX-RECORD              05340037
053500         GOBACK.                                                  05350037
053600**==============================================================**05360037
053700**          THIS NEXT CALL WILL PROCESS 2018 BILLS WITH           05370037
053800**              A DISCHARGE DATE ON OR AFTER 20171001             05380037
053900**==============================================================**05390037
054000     IF BILL-DISCHARGE-DATE                                       05400037
054100              > 20170930                                          05410037
054200         CALL  IPCAL180 USING BILL-INPUT-DATA                     05420037
054300                              IPF-DATA-VARIABLES                  05430037
054400                              IPF-ADDITIONAL-VARIABLES            05440037
054500                              PRICER-OPT-VERS-SW                  05450037
054600                              PROV-NEW-HOLD                       05460037
054700                              CBSA-WAGE-INDEX-RECORD              05470037
054800         GOBACK.                                                  05480037
054900**==============================================================**05490037
055000**          THIS NEXT CALL WILL PROCESS 2017 BILLS WITH           05500037
055100**              A DISCHARGE DATE ON OR AFTER 20161001             05510037
055200**==============================================================**05520037
055300     IF BILL-DISCHARGE-DATE                                       05530037
055400              > 20160930                                          05540037
055500         CALL  IPCAL170 USING BILL-INPUT-DATA                     05550037
055600                              IPF-DATA-VARIABLES                  05560037
055700                              IPF-ADDITIONAL-VARIABLES            05570037
055800                              PRICER-OPT-VERS-SW                  05580037
055900                              PROV-NEW-HOLD                       05590037
056000                              CBSA-WAGE-INDEX-RECORD              05600037
056100         GOBACK.                                                  05610037
056200**==============================================================**05620037
056300**          THIS NEXT CALL WILL PROCESS 2016 BILLS WITH           05630037
056400**              A DISCHARGE DATE ON OR AFTER 20151001             05640037
056500**==============================================================**05650037
056600     IF BILL-DISCHARGE-DATE                                       05660037
056700              > 20150930                                          05670037
056800         CALL  IPCAL161 USING BILL-INPUT-DATA                     05680037
056900                              IPF-DATA-VARIABLES                  05690037
057000                              IPF-ADDITIONAL-VARIABLES            05700037
057100                              PRICER-OPT-VERS-SW                  05710037
057200                              PROV-NEW-HOLD                       05720037
057300                              CBSA-WAGE-INDEX-RECORD              05730037
057400         GOBACK.                                                  05740037
057500**==============================================================**05750037
057600**          THIS NEXT CALL WILL PROCESS 2015 BILLS WITH           05760037
057700**              A DISCHARGE DATE ON OR AFTER 20141001             05770037
057800**==============================================================**05780037
057900     IF BILL-DISCHARGE-DATE                                       05790037
058000              > 20140930                                          05800037
058100         CALL  IPCAL150 USING BILL-INPUT-DATA                     05810037
058200                              IPF-DATA-VARIABLES                  05820037
058300                              IPF-ADDITIONAL-VARIABLES            05830037
058400                              PRICER-OPT-VERS-SW                  05840037
058500                              PROV-NEW-HOLD                       05850037
058600                              CBSA-WAGE-INDEX-RECORD              05860037
058700         GOBACK.                                                  05870037
058800**==============================================================**05880037
058900**          THIS NEXT CALL WILL PROCESS 2014 BILLS WITH           05890037
059000**              A DISCHARGE DATE ON OR AFTER 20131001             05900037
059100**==============================================================**05910037
059200     IF BILL-DISCHARGE-DATE                                       05920037
059300              > 20130930                                          05930037
059400         CALL  IPCAL140 USING BILL-INPUT-DATA                     05940037
059500                              IPF-DATA-VARIABLES                  05950037
059600                              IPF-ADDITIONAL-VARIABLES            05960037
059700                              PRICER-OPT-VERS-SW                  05970037
059800                              PROV-NEW-HOLD                       05980037
059900                              CBSA-WAGE-INDEX-RECORD              05990037
060000         GOBACK.                                                  06000037
060100**==============================================================**06010037
060200**          THIS NEXT CALL WILL PROCESS 2013 BILLS WITH           06020037
060300**              A DISCHARGE DATE ON OR AFTER 20121001             06030037
060400**==============================================================**06040037
060500     IF BILL-DISCHARGE-DATE                                       06050037
060600              > 20120930                                          06060037
060700         CALL  IPCAL130 USING BILL-INPUT-DATA                     06070037
060800                              IPF-DATA-VARIABLES                  06080037
060900                              IPF-ADDITIONAL-VARIABLES            06090037
061000                              PRICER-OPT-VERS-SW                  06100037
061100                              PROV-NEW-HOLD                       06110037
061200                              CBSA-WAGE-INDEX-RECORD              06120037
061300         GOBACK.                                                  06130037
061400**==============================================================**06140037
061500**          THIS NEXT CALL WILL PROCESS 2012 BILLS WITH           06150037
061600**              A DISCHARGE DATE ON OR AFTER 20111001             06160037
061700**==============================================================**06170037
061800     IF BILL-DISCHARGE-DATE                                       06180037
061900              > 20110930                                          06190037
062000         CALL  IPCAL121 USING BILL-INPUT-DATA                     06200037
062100                              IPF-DATA-VARIABLES                  06210037
062200                              IPF-ADDITIONAL-VARIABLES            06220037
062300                              PRICER-OPT-VERS-SW                  06230037
062400                              PROV-NEW-HOLD                       06240037
062500                              CBSA-WAGE-INDEX-RECORD              06250037
062600         GOBACK.                                                  06260037
062700**==============================================================**06270037
062800**          THIS NEXT CALL WILL PROCESS 2011 BILLS WITH           06280037
062900**              A DISCHARGE DATE ON OR AFTER 20110701             06290037
063000**==============================================================**06300037
063100     IF BILL-DISCHARGE-DATE                                       06310037
063200              > 20110630                                          06320037
063300         CALL  IPCAL120 USING BILL-INPUT-DATA                     06330037
063400                              IPF-DATA-VARIABLES                  06340037
063500                              IPF-ADDITIONAL-VARIABLES            06350037
063600                              PRICER-OPT-VERS-SW                  06360037
063700                              PROV-NEW-HOLD                       06370037
063800                              CBSA-WAGE-INDEX-RECORD              06380037
063900         GOBACK.                                                  06390037
064000**==============================================================**06400037
064100**          THIS NEXT CALL WILL PROCESS 2011 BILLS WITH           06410037
064200**              A DISCHARGE DATE ON OR AFTER 20110101             06420037
064300**==============================================================**06430037
064400     IF BILL-DISCHARGE-DATE                                       06440037
064500              > 20101231                                          06450037
064600         CALL  IPCAL112 USING BILL-INPUT-DATA                     06460037
064700                              IPF-DATA-VARIABLES                  06470037
064800                              IPF-ADDITIONAL-VARIABLES            06480037
064900                              PRICER-OPT-VERS-SW                  06490037
065000                              PROV-NEW-HOLD                       06500037
065100                              CBSA-WAGE-INDEX-RECORD              06510037
065200         GOBACK.                                                  06520037
065300**==============================================================**06530037
065400**          THIS NEXT CALL WILL PROCESS 2010 BILLS  WITH          06540037
065500**              A DISCHARGE DATE ON OR AFTER 20101001             06550037
065600**              TO TAKE ADVANTAGE OF THE DRG' CHANGES EFFECTIVE   06560037
065700**              USES THE CBSA FOR WAGE INDEXES                    06570037
065800**      FOR RY 2011 10/01/2010 TO 06/30/2011                      06580037
065900**==============================================================**06590037
066000     IF BILL-DISCHARGE-DATE                                       06600037
066100              > 20100930                                          06610037
066200         CALL  IPCAL111 USING BILL-INPUT-DATA                     06620037
066300                              IPF-DATA-VARIABLES                  06630037
066400                              IPF-ADDITIONAL-VARIABLES            06640037
066500                              PRICER-OPT-VERS-SW                  06650037
066600                              PROV-NEW-HOLD                       06660037
066700                              CBSA-WAGE-INDEX-RECORD              06670037
066800         GOBACK.                                                  06680037
066900                                                                  06690037
067000**==============================================================**06700037
067100**          THIS NEXT CALL WILL PROCESS 2010 BILLS  WITH          06710037
067200**              A DISCHARGE DATE ON OR AFTER 20101001             06720037
067300**              TO TAKE ADVANTAGE OF THE DRG' CHANGES EFFECTIVE   06730037
067400**              USES THE CBSA FOR WAGE INDEXES                    06740037
067500**      FOR RY 2011 07/01/2010 TO 06/30/2011                      06750037
067600**==============================================================**06760037
067700     IF BILL-DISCHARGE-DATE                                       06770037
067800              > 20100630                                          06780037
067900         CALL  IPCAL110 USING BILL-INPUT-DATA                     06790037
068000                              IPF-DATA-VARIABLES                  06800037
068100                              IPF-ADDITIONAL-VARIABLES            06810037
068200                              PRICER-OPT-VERS-SW                  06820037
068300                              PROV-NEW-HOLD                       06830037
068400                              CBSA-WAGE-INDEX-RECORD              06840037
068500         GOBACK.                                                  06850037
068600**==============================================================**06860037
068700**          THIS NEXT CALL WILL PROCESS 2009 BILLS  WITH          06870037
068800**              A DISCHARGE DATE ON OR AFTER 20091001             06880037
068900**              TO TAKE ADVANTAGE OF THE DRG' CHANGES EFFECTIVE   06890037
069000**              USES THE CBSA FOR WAGE INDEXES                    06900037
069100**      FOR RY 2010 10/01/2010 TO 06/30/2010                      06910037
069200**==============================================================**06920037
069300     IF BILL-DISCHARGE-DATE                                       06930037
069400              > 20090930                                          06940037
069500         CALL  IPCAL102 USING BILL-INPUT-DATA                     06950037
069600                              IPF-DATA-VARIABLES                  06960037
069700                              IPF-ADDITIONAL-VARIABLES            06970037
069800                              PRICER-OPT-VERS-SW                  06980037
069900                              PROV-NEW-HOLD                       06990037
070000                              CBSA-WAGE-INDEX-RECORD              07000037
070100         GOBACK.                                                  07010037
070200**==============================================================**07020037
070300**          THIS NEXT CALL WILL PROCESS 2009 BILLS  WITH          07030037
070400**              A DISCHARGE DATE ON OR AFTER 20090701             07040037
070500**              TO TAKE ADVANTAGE OF THE DRG' CHANGES EFFECTIVE   07050037
070600**              USES THE CBSA FOR WAGE INDEXES                    07060037
070700**      FOR RY 2010 07/01/2009 TO 06/30/2010                      07070037
070800**==============================================================**07080037
070900     IF BILL-DISCHARGE-DATE                                       07090037
071000              > 20090630                                          07100037
071100         CALL  IPCAL100 USING BILL-INPUT-DATA                     07110037
071200                              IPF-DATA-VARIABLES                  07120037
071300                              IPF-ADDITIONAL-VARIABLES            07130037
071400                              PRICER-OPT-VERS-SW                  07140037
071500                              PROV-NEW-HOLD                       07150037
071600                              CBSA-WAGE-INDEX-RECORD              07160037
071700         GOBACK.                                                  07170037
071800**==============================================================**07180037
071900**          THIS NEXT CALL WILL PROCESS 2009 BILLS  WITH          07190037
072000**              A DISCHARGE DATE ON OR AFTER 20080930             07200037
072100**              TO TAKE ADVANTAGE OF THE DRG' CHANGES EFFECTIVE   07210037
072200**              USES THE CBSA FOR WAGE INDEXES                    07220037
072300**      FOR RY 2009 10/01/2008 TO 06/30/2009                      07230037
072400**==============================================================**07240037
072500     IF BILL-DISCHARGE-DATE                                       07250037
072600              > 20080930                                          07260037
072700         CALL  IPCAL094 USING BILL-INPUT-DATA                     07270037
072800                              IPF-DATA-VARIABLES                  07280037
072900                              IPF-ADDITIONAL-VARIABLES            07290037
073000                              PRICER-OPT-VERS-SW                  07300037
073100                              PROV-NEW-HOLD                       07310037
073200                              CBSA-WAGE-INDEX-RECORD              07320037
073300         GOBACK.                                                  07330037
073400**==============================================================**07340037
073500**          THIS NEXT CALL WILL PROCESS 2009 BILLS  WITH          07350037
073600**              A DISCHARGE DATE ON OR AFTER 20080630             07360037
073700**              TO TAKE ADVANTAGE OF THE DRG' CHANGES EFFECTIVE   07370037
073800**              USES THE CBSA FOR WAGE INDEXES                    07380037
073900**      FOR RY 2009 07/01/2008 TO 09/30/2009                      07390037
074000**==============================================================**07400037
074100     IF BILL-DISCHARGE-DATE                                       07410037
074200              > 20080630                                          07420037
074300         CALL  IPCAL09A USING BILL-INPUT-DATA                     07430037
074400                              IPF-DATA-VARIABLES                  07440037
074500                              IPF-ADDITIONAL-VARIABLES            07450037
074600                              PRICER-OPT-VERS-SW                  07460037
074700                              PROV-NEW-HOLD                       07470037
074800                              CBSA-WAGE-INDEX-RECORD              07480037
074900         GOBACK.                                                  07490037
075000**==============================================================**07500037
075100**          THIS NEXT CALL WILL PROCESS 2008 BILLS  WITH          07510037
075200**              A DISCHARGE DATE ON OR AFTER 20070630             07520037
075300**              TO TAKE ADVANTAGE OF THE DRG' CHANGES EFFECTIVE   07530037
075400**              USES THE CBSA FOR WAGE INDEXES                    07540037
075500**      FOR RY 2008 10/01/2007 TO 07/01/2008                      07550037
075600**==============================================================**07560037
075700     IF BILL-DISCHARGE-DATE                                       07570037
075800              > 20070930                                          07580037
075900         CALL  IPCAL086 USING BILL-INPUT-DATA                     07590037
076000                              IPF-DATA-VARIABLES                  07600037
076100                              IPF-ADDITIONAL-VARIABLES            07610037
076200                              PRICER-OPT-VERS-SW                  07620037
076300                              PROV-NEW-HOLD                       07630037
076400                              CBSA-WAGE-INDEX-RECORD              07640037
076500         GOBACK.                                                  07650037
076600**==============================================================**07660037
076700**          THIS NEXT CALL WILL PROCESS 2008 BILLS  WITH          07670037
076800**              A DISCHARGE DATE ON OR AFTER 20070630             07680037
076900**              BUT BEFORE 20071001 WHEN DRG'S ARE REVISED        07690037
077000**              USES THE CBSA FOR WAGE INDEXES                    07700037
077100**      FOR RY 2008 07/01/2007 TO 10/01/2007                      07710037
077200**==============================================================**07720037
077300     IF BILL-DISCHARGE-DATE                                       07730037
077400              > 20070630                                          07740037
077500         CALL  IPCAL08A USING BILL-INPUT-DATA                     07750037
077600                              IPF-DATA-VARIABLES                  07760037
077700                              IPF-ADDITIONAL-VARIABLES            07770037
077800                              PRICER-OPT-VERS-SW                  07780037
077900                              PROV-NEW-HOLD                       07790037
078000                              CBSA-WAGE-INDEX-RECORD              07800037
078100         GOBACK.                                                  07810037
078200**==============================================================**07820037
078300**          THIS NEXT CALL WILL PROCESS 2007 BILLS  WITH          07830037
078400**              A DISCHARGE DATE ON OR AFTER 20060630             07840037
078500**              USES THE CBSA FOR WAGE INDEXES                    07850037
078600**      FOR RY 2007                                               07860037
078700**==============================================================**07870037
078800     IF BILL-DISCHARGE-DATE                                       07880037
078900              > 20060630                                          07890037
079000         CALL  IPCAL076 USING BILL-INPUT-DATA                     07900037
079100                              IPF-DATA-VARIABLES                  07910037
079200                              IPF-ADDITIONAL-VARIABLES            07920037
079300                              PRICER-OPT-VERS-SW                  07930037
079400                              PROV-NEW-HOLD                       07940037
079500                              CBSA-WAGE-INDEX-RECORD              07950037
079600         GOBACK.                                                  07960037
079700**==============================================================**07970037
079800**          THIS NEXT CALL WILL PROCESS 2005 BILLS  WITH          07980037
079900**              A DISCHARGE DATE ON OR AFTER 20050101             07990037
080000**              USES MSA FILE FOR WAGE INDEX                      08000037
080100**==============================================================**08010037
080200     IF BILL-DISCHARGE-DATE                                       08020037
080300              > 20041231                                          08030037
080400         CALL  IPCAL057 USING BILL-INPUT-DATA                     08040037
080500                              IPF-DATA-VARIABLES                  08050037
080600                              IPF-ADDITIONAL-VARIABLES            08060037
080700                              PRICER-OPT-VERS-SW                  08070037
080800                              PROV-NEW-HOLD                       08080037
080900                              WAGE-NEW-INDEX-RECORD               08090037
081000         GOBACK.                                                  08100037
081100**==============================================================**08110037
081200     MOVE 98 TO IPF-RTC.                                          08120037
081300     GOBACK.                                                      08130037
081400                                                                  08140037
081500 0100-GET-MSA.                                                    08150037
081600     SET MU1 TO 1.                                                08160037
081700                                                                  08170037
081800     SEARCH M-MSAX-DATA VARYING MU1                               08180037
081900     AT END                                                       08190037
082000          MOVE 999999 TO P-NEW-PROVIDER-NO                        08200037
082100          MOVE 52     TO IPF-RTC                                  08210037
082200          GO TO 0100-EXIT                                         08220037
082300     WHEN M-MSAX-MSA (MU1) = HOLD-PROV-MSAX                       08230037
082400          SET MU2 TO MU1.                                         08240037
082500                                                                  08250037
082600 0100-EXIT.  EXIT.                                                08260037
082700                                                                  08270037
082800 0150-GET-CBSA.                                                   08280037
082900     SET MA1 TO 1.                                                08290037
083000                                                                  08300037
083100     SEARCH TB-CBSA-DATA VARYING MA1                              08310037
083200     AT END                                                       08320037
083300          MOVE 999999 TO P-NEW-PROVIDER-NO                        08330037
083400          MOVE 52     TO IPF-RTC                                  08340037
083500          GO TO 0150-EXIT                                         08350037
083600     WHEN TB-CBSA (MA1) = HOLD-PROV-CBSA                          08360037
083700          SET MA2 TO MA1.                                         08370037
083800                                                                  08380037
083900 0150-EXIT.  EXIT.                                                08390037
084000                                                                  08400037
084100 0500-GET-MSA.                                                    08410037
084200     IF P-NEW-CHG-CODE-INDEX = 'Y'                                08420037
084300        MOVE P-NEW-WAGE-INDEX-LOC-MSA TO HOLD-PROV-MSAX           08430037
084400                                         IPF-MSA                  08440037
084500     ELSE                                                         08450037
084600        MOVE P-NEW-GEO-LOC-MSA9 TO HOLD-PROV-MSAX                 08460037
084700                                   IPF-MSA.                       08470037
084800                                                                  08480037
084900     PERFORM 0100-GET-MSA THRU 0100-EXIT.                         08490037
085000                                                                  08500037
085100***     RTC = 52  --  MSA NOT FOUND                               08510037
085200     IF IPF-RTC = 52    GOBACK.                                   08520037
085300                                                                  08530037
085400     IF IPF-RTC = 00                                              08540037
085500        PERFORM 0600-N-GET-WAGE-INDX                              08550037
085600           THRU 0600-N-EXIT VARYING MU2                           08560037
085700           FROM MU1 BY 1 UNTIL                                    08570037
085800           M-MSAX-MSA (MU2) NOT = HOLD-PROV-MSAX.                 08580037
085900                                                                  08590037
086000***     RTC = 52  --  WAGE-INDEX NOT FOUND                        08600037
086100     IF IPF-RTC = 52    GOBACK.                                   08610037
086200                                                                  08620037
086300     IF W-NEW-INDEX-RECORD = 00.0000                              08630037
086400        MOVE 52 TO IPF-RTC.                                       08640037
086500                                                                  08650037
086600***  GET THE WAGE-SIZE                                            08660037
086700                                                                  08670037
086800     MOVE P-NEW-STAND-AMT-LOC-MSA TO HOLD-PROV-MSAX.              08680037
086900                                                                  08690037
087000     PERFORM 0100-GET-MSA THRU 0100-EXIT.                         08700037
087100                                                                  08710037
087200     IF IPF-RTC = 00                                              08720037
087300         PERFORM 0700-N-GET-WAGE-SIZE                             08730037
087400           THRU 0700-N-EXIT VARYING MU2                           08740037
087500           FROM MU1 BY 1 UNTIL                                    08750037
087600           M-MSAX-MSA (MU2) NOT = HOLD-PROV-MSAX.                 08760037
087700                                                                  08770037
087800***     RTC = 52  --  PR-WAGE-INDEX NOT FOUND                     08780037
087900     IF IPF-RTC = 52                                              08790037
088000          MOVE ALL '0' TO  IPF-ADDITIONAL-VARIABLES               08800037
088100          GOBACK.                                                 08810037
088200                                                                  08820037
088300 0500-EXIT.  EXIT.                                                08830037
088400                                                                  08840037
088500 0550-GET-CBSA.                                                   08850037
088600                                                                  08860037
088700     MOVE P-NEW-CBSA-GEO-LOC TO HOLD-PROV-CBSA                    08870037
088800                                IPF-CBSA.                         08880037
088900                                                                  08890037
089000*    SPECIAL WAGE INDEX EDIT                                      08900037
089100                                                                  08910037
089200     IF (P-NEW-CBSA-WI-SPECIAL AND                                08920037
089300         P-NEW-CBSA-SPEC-WI-N NOT NUMERIC)                        08930037
089400         MOVE 52 TO IPF-RTC                                       08940037
089500         GOBACK.                                                  08950037
089600                                                                  08960037
089700     IF (P-NEW-CBSA-WI-SPECIAL AND                                08970037
089800         P-NEW-CBSA-SPEC-WI-N = ZEROES)                           08980037
089900         MOVE 52 TO IPF-RTC                                       08990037
090000         GOBACK.                                                  09000037
090100                                                                  09010037
090200     IF P-NEW-CBSA-WI-SPECIAL                                     09020037
090300        MOVE 'SPEC*'  TO W-CBSA-X                                 09030037
090400        MOVE P-NEW-EFF-DATE TO W-CBSA-EFF-DATE                    09040037
090500        MOVE P-NEW-CBSA-SPEC-WI TO W-CBSA-INDEX                   09050037
090600        GO TO 0550-EXIT.                                          09060037
090700                                                                  09070037
090800*    SUPPLEMENTAL WAGE INDEX EDIT                                 09080037
090900                                                                  09090037
091000*    IF BILL-DISCHARGE-DATE > W-FY2021-BEGIN-DT                   09100038
091100*    OR BILL-DISCHARGE-DATE = W-FY2021-BEGIN-DT                   09110038
091200*       IF P-NEW-SUPP-WI-IND = '1'                                09120038
091300*          IF P-NEW-SUPP-WI  > ZERO                               09130038
091400*              NEXT SENTENCE                                      09140038
091500*          ELSE                                                   09150038
091600*              MOVE 52 TO IPF-RTC                                 09160038
091700*              GOBACK.                                            09170038
091800                                                                  09180037
091900*    IF BILL-DISCHARGE-DATE > W-FY2021-BEGIN-DT                   09190038
092000*    OR BILL-DISCHARGE-DATE = W-FY2021-BEGIN-DT                   09200038
092100*       IF P-NEW-SUPP-WI-IND = '1'                                09210038
092200*          IF P-NEW-EFF-DATE < W-FY2021-BEGIN-DT                  09220038
092300*          OR P-NEW-EFF-DATE > W-FY2021-END-DT                    09230038
092400*              MOVE 52 TO IPF-RTC                                 09240038
092500*              GOBACK.                                            09250038
092600                                                                  09260037
092700*    RETRIEVE THE CBSA DATA                                       09270037
092800                                                                  09280037
092900     PERFORM 0150-GET-CBSA THRU 0150-EXIT.                        09290037
093000                                                                  09300037
093100***     RTC = 52  --  CBSA NOT FOUND                              09310037
093200     IF IPF-RTC = 52    GOBACK.                                   09320037
093300                                                                  09330037
093400     IF IPF-RTC = 00                                              09340037
093500        PERFORM 0650-N-GET-WAGE-INDX                              09350037
093600           THRU 0650-N-EXIT VARYING MA2                           09360037
093700           FROM MA1 BY 1 UNTIL                                    09370037
093800           TB-CBSA (MA2) NOT = HOLD-PROV-CBSA.                    09380037
093900                                                                  09390037
094000***     RTC = 52  --  WAGE-INDEX NOT FOUND                        09400037
094100     IF IPF-RTC = 52    GOBACK.                                   09410037
094200                                                                  09420037
094300     IF W-CBSA-INDEX       = 00.0000                              09430037
094400        MOVE 52 TO IPF-RTC.                                       09440037
094500***  CHECK IF SUPPLMENTAL WAGE INDEX SHOULD BE USED               09450037
094600***  TO CALCULATE THE EFFECTIVE WAGE INDEX                        09460037
094700***           ONLY FOR FY20201                                    09470037
094800                                                                  09480037
094900*    IF IPF-RTC = 00                                              09490038
095000*       IF BILL-DISCHARGE-DATE > W-FY2021-BEGIN-DT                09500038
095100*       OR BILL-DISCHARGE-DATE = W-FY2021-BEGIN-DT                09510038
095200*          PERFORM 0560-SUPP-WAGE-INDEX THRU 0560-EXIT.           09520038
095300                                                                  09530037
095400 0550-EXIT.  EXIT.                                                09540037
095500                                                                  09550037
095600*0560-SUPP-WAGE-INDEX.                                            09560038
095700*                                                                 09570038
095800*    IF SUPP-WI-PRIOR-YEAR                                        09580038
095900*                                                                 09590038
096000*       IF (( W-CBSA-INDEX - P-NEW-SUPP-WI) / P-NEW-SUPP-WI )     09600038
096100*           < W-WI-PCT-REDUC-FY2020                               09610038
096200*                                                                 09620038
096300*           COMPUTE W-CBSA-INDEX ROUNDED = P-NEW-SUPP-WI *        09630038
096400*                                          W-WI-PCT-ADJ-FY2020    09640038
096500*           END-COMPUTE                                           09650038
096600*                                                                 09660038
096700*       END-IF                                                    09670038
096800*                                                                 09680038
096900*    END-IF.                                                      09690038
097000*                                                                 09700038
097100*0560-EXIT.  EXIT.                                                09710038
097200                                                                  09720037
097300 0600-N-GET-WAGE-INDX.                                            09730037
097400                                                                  09740037
097500     IF  BILL-DISCHARGE-DATE NOT < M-MSAX-EFF-DATE (MU2)          09750037
097600         MOVE M-MSAX-MSA        (MU2) TO W-NEW-MSA                09760037
097700         MOVE M-MSAX-EFF-DATE   (MU2) TO W-NEW-EFF-DATE           09770037
097800         MOVE M-MSAX-WAGE-INDX1 (MU2) TO W-NEW-INDEX-RECORD       09780037
097900         IF P-NEW-CHG-CODE-INDEX  = 'Y'                           09790037
098000            MOVE M-MSAX-WAGE-INDX2 (MU2) TO W-NEW-INDEX-RECORD.   09800037
098100                                                                  09810037
098200 0600-N-EXIT.  EXIT.                                              09820037
098300                                                                  09830037
098400 0650-N-GET-WAGE-INDX.                                            09840037
098500                                                                  09850037
098600     IF  BILL-DISCHARGE-DATE NOT < TB-CBSA-EFF-DATE (MA2)         09860037
098700         MOVE TB-CBSA            (MA2) TO W-CBSA                  09870037
098800         MOVE TB-CBSA-EFF-DATE   (MA2) TO W-CBSA-EFF-DATE         09880037
098900         MOVE TB-CBSA-WAGE-INDX1 (MA2) TO W-CBSA-INDEX.           09890037
099000                                                                  09900037
099100 0650-N-EXIT.  EXIT.                                              09910037
099200                                                                  09920037
099300                                                                  09930037
099400 0700-N-GET-WAGE-SIZE.                                            09940037
099500                                                                  09950037
099600     IF  BILL-DISCHARGE-DATE NOT < M-MSAX-EFF-DATE (MU2)          09960037
099700         IF  P-NEW-STD-RURAL-CHECK                                09970037
099800             MOVE 'R' TO W-NEW-SIZE                               09980037
099900         ELSE                                                     09990037
100000         IF  M-MSAX-SIZE (MU2) = 'L'                              10000037
100100             MOVE 'L' TO W-NEW-SIZE                               10010037
100200         ELSE                                                     10020037
100300             MOVE 'O' TO W-NEW-SIZE.                              10030037
100400                                                                  10040037
100500 0700-N-EXIT.  EXIT.                                              10050037
100600                                                                  10060037
100700 1350-N-CHECK-MSA.                                                10070037
100800     IF P-NEW-EFF-DATE < 20050701                                 10080037
100900        IF (P-NEW-WAGE-INDEX-LOC-MSA = '    ' OR                  10090037
101000            P-NEW-WAGE-INDEX-LOC-MSA = '0000')                    10100037
101100            MOVE P-NEW-GEO-LOC-MSA9 TO P-NEW-WAGE-INDEX-LOC-MSA.  10110037
101200     IF P-NEW-EFF-DATE < 20050701                                 10120037
101300        IF (P-NEW-STAND-AMT-LOC-MSA = '    ' OR                   10130037
101400            P-NEW-STAND-AMT-LOC-MSA = '0000')                     10140037
101500            MOVE P-NEW-GEO-LOC-MSA9 TO P-NEW-STAND-AMT-LOC-MSA.   10150037
101600                                                                  10160037
101700     IF P-NEW-EFF-DATE < 20050701                                 10170037
101800        IF (P-NEW-CBSA-RECLASS-LOC = '     ' OR                   10180037
101900            P-NEW-CBSA-RECLASS-LOC = '00000')                     10190037
102000            MOVE P-NEW-CBSA-GEO-LOC9 TO P-NEW-CBSA-RECLASS-LOC.   10200037
102100     IF P-NEW-EFF-DATE < 20050701                                 10210037
102200        IF (P-NEW-CBSA-STAND-AMT-LOC = '     ' OR                 10220037
102300            P-NEW-CBSA-STAND-AMT-LOC = '00000')                   10230037
102400            MOVE P-NEW-CBSA-GEO-LOC9 TO P-NEW-CBSA-STAND-AMT-LOC. 10240037
102500                                                                  10250037
102600 1350-N-EXIT.  EXIT.                                              10260037
102700                                                                  10270037
102800**==============================================================**10280037
102900**           L A S T   S O U R C E   S T A T E M E N T          **10290037
103000**==============================================================**10300037
