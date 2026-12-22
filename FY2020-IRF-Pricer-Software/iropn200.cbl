000100 IDENTIFICATION DIVISION.                                         00010000
000200 PROGRAM-ID.  IROPN190.                                           00020000
000300*AUTHOR.      PBG/DDS.                                            00030000
000400*      CENTERS FOR MEDICARE AND MEDICAID SERVICES                 00040000
000500*REMARKS.  - CALLS THE IRDRV__ MODULE                             00050000
000600*          - LOADS THE PPS TABLES AND THE MSAX TABLES             00060000
000700*          - FINDS PROV RECORD AND WAGE-INDEX RECORD FOR          00070000
000800*             GIVEN BILL TO BE PASSED TO IRDRV__ MODULE.          00080000
000900 DATE-COMPILED.                                                   00090000
001000****************************************************************  00100000
001010*                  *  *  *  *  *  *  *  *                      *  00101000
001020*   THIS SUBROUTINE IS FURNISHED BY THE CENTERS FOR MEDICARE   *  00102000
001030*   AND MEDICAID SERVICES.                                     *  00103000
001040*   IT IS TO BE USED AS AN AID IN IMPLEMENTING PROSPECTIVE     *  00104000
001050*   PAYMENT FOR INPATIENT REHABILITATION FACILITIES.           *  00105000
001060*   THE RESPONSIBILITY FOR INSTALLING, MODIFYING, TESTING,     *  00106000
001070*   MAINTAINING, AND VERIFYING THE ACCURACY OF THIS PROGRAM    *  00107000
001080*   IS THAT OF THE USER.                                       *  00108000
001090*                  *  *  *  *  *  *  *  *                      *  00109000
001100*   ONCE GROUPED THE PROSPECTIVE PAYMENT SUBROUTINE IS CALLED  *  00110000
001200*   TO CALCULATE THE TOTAL PAYMENT PRIOR TO DEDUCTIBLE,        *  00120000
001300*   CO-INSURANCE, AND CASES WHERE MEDICARE IS SECONDARY PAYOR. *  00130000
001400*   THE PROGRAM WILL:                                          *  00140000
001500*       1. LOAD THE TABLES USED TO CALCULATE PPS.              *  00150000
001600*       2. EDIT THE BILL INFORMATION.                          *  00160000
001700*       3. PASS BACK RETURN CODES.                             *  00170000
001800*       4. CALCULATE WHEN APPLICABLE                           *  00180000
001900*          A. THE HOSPITAL SPECIFIC PART OF PAYMENT.           *  00190000
002000*          B. THE FEDERAL SPECIFIC PART OF PAYMENT.            *  00200000
002100*          C. THE OUTLIER PORTION.                             *  00210000
002200*          D. TOTAL PAYMENT (B + C + D  ABOVE).                *  00220000
002300*          E. DISPROPORTIONATE SHARE ADJUSTMENT                *  00230000
002400*                  *  *  *  *  *  *  *  *                      *  00240000
002500*   THIS SUBROUTINE CALCULATES THE PROVIDER SPECIFIC           *  00250000
002600*   ELEMENTS ON A PROVIDER BREAK, THEREFORE IT WILL RUN FASTER *  00260000
002700*   WHEN BILLS ARE BATCHED BY PROVIDER.                        *  00270000
002800*                  *  *  *  *  *  *  *  *                      *  00280000
002900*   CHANGE LOG:                                                *  00290012
003000*                                                              *  00300000
003100*   V190 - INCREASED CBSA OCCURS FROM 6000 TO 7000             *  00310012
003200*                                                              *  00320000
003300****************************************************************  00330000
003400 ENVIRONMENT DIVISION.                                            00340000
003500 CONFIGURATION SECTION.                                           00350000
003600 SOURCE-COMPUTER.            IBM-370.                             00360000
003700 OBJECT-COMPUTER.            IBM-370.                             00370000
003800 INPUT-OUTPUT  SECTION.                                           00380000
003900 FILE-CONTROL.                                                    00390000
004000                                                                  00400000
004100     SELECT PROV-FILE ASSIGN      TO  UT-S-PPSPROV                00410000
004200            FILE STATUS IS PROV-STAT.                             00420000
004300     SELECT MSAX-FILE ASSIGN      TO  UT-S-PPSMSAX                00430000
004400            FILE STATUS IS MSAX-STAT.                             00440000
004500     SELECT CBSAX-FILE ASSIGN     TO  UT-S-PPSCBSAX               00450000
004600            FILE STATUS IS CBSAX-STAT.                            00460000
004700                                                                  00470000
004800 DATA DIVISION.                                                   00480000
004900 FILE SECTION.                                                    00490000
005000                                                                  00500000
005100 FD  PROV-FILE                                                    00510000
005200     RECORDING MODE IS F                                          00520000
005300     LABEL RECORDS ARE STANDARD                                   00530000
005400     BLOCK CONTAINS 0 RECORDS.                                    00540000
005500 01  PROV-REC.                                                    00550000
005600     05  PROV-PART1                 PIC X(80).                    00560000
005700     05  PROV-PART2                 PIC X(80).                    00570000
005800     05  PROV-PART3                 PIC X(80).                    00580000
005900                                                                  00590000
006000 FD  MSAX-FILE                                                    00600000
006100     RECORDING MODE IS F                                          00610000
006200     LABEL RECORDS ARE STANDARD                                   00620000
006300     BLOCK CONTAINS 0 RECORDS.                                    00630000
006400***************************************************************   00640000
006500*    THIS RECORD IS SUPPLIED BY CMS AND CONTAINS              *   00650000
006600*    THE WAGE INDEX FOR THE STATES (RURAL) AND MSA'S (URBAN). *   00660000
006700***************************************************************   00670000
006800 01  MSAX-REC.                                                    00680000
006900     05  X-MSA-X.                                                 00690000
007000         10  M-BLANK                PIC X(02).                    00700000
007100         10  M-STATE                PIC 9(02).                    00710000
007200     05  X-MSA REDEFINES X-MSA-X    PIC 9(04).                    00720000
007300     05  FILLER                     PIC X(01).                    00730000
007400     05  XE-DATE.                                                 00740000
007500         10  XE-CC                  PIC 9(02).                    00750000
007600         10  XE-YY                  PIC 9(02).                    00760000
007700         10  XE-MM                  PIC 9(02).                    00770000
007800         10  XE-DD                  PIC 9(02).                    00780000
007900     05  FILLER                     PIC X(01).                    00790000
008000     05  X-WAGE-INDEX               PIC S9(02)V9(04).             00800000
008100     05  FILLER                     PIC X(08).                    00810000
008200     05  X-STATE-MSA-NAME           PIC X(51).                    00820000
008300     05  FILLER                     PIC X(01).                    00830000
008400                                                                  00840000
008500 FD  CBSAX-FILE                                                   00850000
008600     RECORDING MODE IS F                                          00860000
008700     LABEL RECORDS ARE STANDARD                                   00870000
008800     BLOCK CONTAINS 0 RECORDS.                                    00880000
008900***************************************************************   00890000
009000*    THIS RECORD IS SUPPLIED BY CMS AND CONTAINS              *   00900000
009100*    THE WAGE INDEX FOR THE STATES (RURAL) AND CBSA'S (URBAN).*   00910000
009200***************************************************************   00920000
009300 01  CBSAX-REC.                                                   00930000
009400     05  X-CBSA-X.                                                00940000
009500         10  C-BLANK                PIC X(03).                    00950000
009600         10  C-STATE                PIC 9(02).                    00960000
009700     05  X-CBSA REDEFINES X-CBSA-X  PIC 9(05).                    00970000
009800     05  FILLER                     PIC X(01).                    00980000
009900     05  CE-DATE.                                                 00990000
010000         10  CE-CC                  PIC 9(02).                    01000000
010100         10  CE-YY                  PIC 9(02).                    01010000
010200         10  CE-MM                  PIC 9(02).                    01020000
010300         10  CE-DD                  PIC 9(02).                    01030000
010400     05  FILLER                     PIC X(01).                    01040000
010500     05  C-WAGE-INDEX               PIC S9(02)V9(04).             01050000
010600     05  FILLER                     PIC X(08).                    01060000
010700     05  C-STATE-CBSA-NAME          PIC X(50).                    01070000
010800     05  FILLER                     PIC X(01).                    01080000
010900                                                                  01090000
011000 WORKING-STORAGE SECTION.                                         01100000
011100 77  W-STORAGE-REF                  PIC X(48)  VALUE              01110000
011200     'I R O P N - W O R K I N G   S T O R A G E'.                 01120000
011300 01  OPN-VERSION                    PIC X(05) VALUE 'V20.0'.      01130020
011400 01  IRDRV200                       PIC X(08) VALUE 'IRDRV200'.   01140020
011500 01  TABLES-LOADED-SW               PIC 9(01)  VALUE 0.           01150000
011600 01  EOF-SW                         PIC 9(01)  VALUE 0.           01160000
011700 01  EOF-SW1                        PIC 9(01)  VALUE 0.           01170000
011800                                                                  01180000
011900 01  PROV-STAT.                                                   01190000
012000     02  PROV-STAT1                          PIC X.               01200000
012100     02  PROV-STAT2                          PIC X.               01210000
012200                                                                  01220000
012300 01  CBSAX-STAT.                                                  01230000
012400     02  CBSAX-STAT1                         PIC X.               01240000
012500     02  CBSAX-STAT2                         PIC X.               01250000
012600                                                                  01260000
012700 01  MSAX-STAT.                                                   01270000
012800     02  MSAX-STAT1                          PIC X.               01280000
012900     02  MSAX-STAT2                          PIC X.               01290000
013000                                                                  01300000
013100 01  HOLD-PROV-MSA.                                               01310000
013200     10  H-MSA-PROV-BLANK                    PIC X(2).            01320000
013300     10  H-MSA-PROV-STATE.                                        01330000
013400         15  FILLER                          PIC X.               01340000
013500         15  HOLD-LAST-MSA-POS               PIC X.               01350000
013600                                                                  01360000
013700 01  HOLD-PROV-CBSA.                                              01370000
013800     10  H-CBSA-PROV-BLANK                   PIC X(3).            01380000
013900     10  H-CBSA-PROV-STATE.                                       01390000
014000         15  FILLER                          PIC X.               01400000
014100         15  HOLD-LAST-CBSA-POS              PIC X.               01410000
014200                                                                  01420000
014300 01  MSA-WI-TABLE.                                                01430000
014400     05  M-MSA-DATA    OCCURS 4000 TIMES                          01440000
014500                       INDEXED BY MU1 MU2.                        01450000
014600         10  MSAX-MSA                        PIC X(4).            01460000
014700         10  MSAX-EFF-DATE                   PIC X(08).           01470000
014800         10  MSAX-WAGE-INDEX                 PIC S9(02)V9(04).    01480000
014900                                                                  01490000
015000 01  CBSA-WI-TABLE.                                               01500000
015100     05  M-CBSA-DATA   OCCURS 7000 TIMES                          01510001
015200                       INDEXED BY MU3 MU4.                        01520000
015300         10  CBSAX-CBSA                      PIC X(5).            01530000
015400         10  CBSAX-EFF-DATE                  PIC X(08).           01540000
015500         10  CBSAX-WAGE-INDEX                PIC S9(02)V9(04).    01550000
015600                                                                  01560000
015700 01  WORK-COUNTERS.                                               01570000
015800     05  CBSA-CNT                            PIC 9(5) VALUE ZERO. 01580000
015900     05  MSA-CNT                             PIC 9(5) VALUE ZERO. 01590000
016000     05  PROV-CNT                            PIC 9(5) VALUE ZERO. 01600000
016100***************************************************************   01610000
016200*    THE PROVIDER SPECIFIC INFORMATION TABLE IS INITIALLY     *   01620000
016300*    SET TO OCCUR 2400 TIMES. THIS NUMBER SHOULD BE ADJUSTED  *   01630000
016400*    BY THE USER TO REFLECT THE NUMBER OF PROVIDER RECORDS    *   01640000
016500*    PLUS EXPANSION. EACH ENTRY COSTS 240 BYTES OF MEMORY.    *   01650000
016600*    THIS FILE MUST BE IN PROVIDER NUMBER, EFFECTIVE-DATE     *   01660000
016700*    SEQUENCE.                                                *   01670000
016800***************************************************************   01680000
016900 01  PROV-TABLE.                                                  01690000
017000     05  PROV-ENTRIES       OCCURS 0 TO 2400 TIMES                01700000
017100                            DEPENDING ON PROV-CNT                 01710000
017200                            ASCENDING KEY IS PROV-NO              01720000
017300                            INDEXED BY PX1.                       01730000
017400         10  PROV-DATA1.                                          01740000
017500             15  PROV-NPI10.                                      01750000
017600                 20  PROV-NPI8               PIC X(08).           01760000
017700                 20  PROV-NPI-FILLER         PIC X(02).           01770000
017800             15  PROV-NO                     PIC X(06).           01780000
017900             15  PROV-EFF-DATE               PIC X(08).           01790000
018000             15  FILLER                      PIC X(56).           01800000
018100 01  PROV-DATA-2.                                                 01810000
018200     05  PROV-ENTRIES2      OCCURS 0 TO 2400 TIMES                01820000
018300                            DEPENDING ON PROV-CNT                 01830000
018400                            INDEXED BY PD2.                       01840000
018500         10  PROV-DATA2                      PIC X(80).           01850000
018600 01  PROV-DATA-3.                                                 01860000
018700     05  PROV-ENTRIES3      OCCURS 0 TO 2400 TIMES                01870000
018800                            DEPENDING ON PROV-CNT                 01880000
018900                            INDEXED BY PD3.                       01890000
019000         10  PROV-DATA3                      PIC X(80).           01900000
019100                                                                  01910000
019200***************************************************************   01920000
019300*      THIS IS THE WAGE-INDEX RECORD THAT WILL BE PASSED TO   *   01930000
019400*      THE IRCAL___ PROGRAM FOR PROCESSING MSA'S              *   01940000
019500***************************************************************   01950000
019600 01  WAGE-NEW-INDEX-RECORD.                                       01960000
019700     05  W-NEW-MSA                           PIC 9(4).            01970000
019800     05  W-NEW-EFF-DATE.                                          01980000
019900          10  W-NEW-EFF-DATE-CC              PIC 9(2).            01990000
020000          10  W-NEW-EFF-DATE-YMD.                                 02000000
020100              15  W-NEW-EFF-DATE-YY          PIC 9(2).            02010000
020200              15  W-NEW-EFF-DATE-MM          PIC 9(2).            02020000
020300              15  W-NEW-EFF-DATE-DD          PIC 9(2).            02030000
020400     05  W-NEW-INDEX-RECORD                  PIC S9(02)V9(04).    02040000
020500                                                                  02050000
020600***************************************************************   02060000
020700*      THIS IS THE WAGE-INDEX RECORD THAT WILL BE PASSED TO   *   02070000
020800*      THE IRCAL___ PROGRAM FOR PROCESSING CBSA'S             *   02080000
020900***************************************************************   02090000
021000 01  WAGE-NEW-INDEX-RECORD-CBSA.                                  02100000
021100     05  W-NEW-CBSA                          PIC 9(5).            02110000
021200     05  W-NEW-EFF-DATE-C.                                        02120000
021300          10  W-NEW-EFF-DATE-CC-C            PIC 9(2).            02130000
021400          10  W-NEW-EFF-DATE-YMD-C.                               02140000
021500              15  W-NEW-EFF-DATE-YY-C        PIC 9(2).            02150000
021600              15  W-NEW-EFF-DATE-MM-C        PIC 9(2).            02160000
021700              15  W-NEW-EFF-DATE-DD-C        PIC 9(2).            02170000
021800     05  W-NEW-INDEX-RECORD-C                PIC S9(02)V9(04).    02180000
021900                                                                  02190000
022000**************************************************************    02200000
022100*      THIS IS THE PROV-RECORD THAT WILL BE PASSED TO        *    02210000
022200*      THE IRCAL___ PROGRAM                                  *    02220000
022300**************************************************************    02230000
022400 01  PROV-NEW-HOLD.                                               02240000
022500     02  PROV-NEWREC-HOLD1.                                       02250000
022600         05  P-NEW-NPI10.                                         02260000
022700             10  P-NEW-NPI8                 PIC X(08).            02270000
022800             10  P-NEW-NPI-FILLER           PIC X(02).            02280000
022900         05  P-NEW-PROVIDER-NO.                                   02290000
023000             10  P-NEW-STATE                PIC 9(02).            02300000
023100             10  FILLER                     PIC X(04).            02310000
023200         05  P-NEW-DATE-DATA.                                     02320000
023300             10  P-NEW-EFF-DATE.                                  02330000
023400                 15  P-NEW-EFF-DT-CC        PIC 9(02).            02340000
023500                 15  P-NEW-EFF-DT-YY        PIC 9(02).            02350000
023600                 15  P-NEW-EFF-DT-MM        PIC 9(02).            02360000
023700                 15  P-NEW-EFF-DT-DD        PIC 9(02).            02370000
023800             10  P-NEW-FY-BEGIN-DATE.                             02380000
023900                 15  P-NEW-FY-BEG-DT-CC     PIC 9(02).            02390000
024000                 15  P-NEW-FY-BEG-DT-YY     PIC 9(02).            02400000
024100                 15  P-NEW-FY-BEG-DT-MM     PIC 9(02).            02410000
024200                 15  P-NEW-FY-BEG-DT-DD     PIC 9(02).            02420000
024300             10  P-NEW-REPORT-DATE.                               02430000
024400                 15  P-NEW-REPORT-DT-CC     PIC 9(02).            02440000
024500                 15  P-NEW-REPORT-DT-YY     PIC 9(02).            02450000
024600                 15  P-NEW-REPORT-DT-MM     PIC 9(02).            02460000
024700                 15  P-NEW-REPORT-DT-DD     PIC 9(02).            02470000
024800             10  P-NEW-TERMINATION-DATE.                          02480000
024900                 15  P-NEW-TERM-DT-CC       PIC 9(02).            02490000
025000                 15  P-NEW-TERM-DT-YY       PIC 9(02).            02500000
025100                 15  P-NEW-TERM-DT-MM       PIC 9(02).            02510000
025200                 15  P-NEW-TERM-DT-DD       PIC 9(02).            02520000
025300         05  P-NEW-WAIVER-CODE              PIC X(01).            02530000
025400             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              02540000
025500         05  P-NEW-INTER-NO                 PIC 9(05).            02550000
025600         05  P-NEW-PROVIDER-TYPE            PIC X(02).            02560000
025700         05  P-NEW-CURRENT-CENSUS-DIV       PIC 9(01).            02570000
025800         05  P-NEW-CURRENT-DIV   REDEFINES                        02580000
025900                 P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).            02590000
026000         05  P-NEW-MSA-DATA.                                      02600000
026100             10  P-NEW-CHG-CODE-INDEX       PIC X.                02610000
026200             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 02620000
026300             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   02630000
026400                        P-NEW-GEO-LOC-MSAX  PIC 9(04).            02640000
026500             10  P-NEW-GEO-LOC-MSA-AST REDEFINES                  02650000
026600                        P-NEW-GEO-LOC-MSA9.                       02660000
026700                 15  P-NEW-GEO-MSA-1ST      PIC X.                02670000
026800                 15  P-NEW-GEO-MSA-2ND      PIC X.                02680000
026900                 15  P-NEW-GEO-MSA-3RD      PIC X.                02690000
027000                 15  P-NEW-GEO-MSA-4TH      PIC X.                02700000
027100             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 02710000
027200             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 02720000
027300             10  P-NEW-STAND-AMT-LOC-MSA9                         02730000
027400                   REDEFINES P-NEW-STAND-AMT-LOC-MSA.             02740000
027500                 15  P-NEW-RURAL-1ST.                             02750000
027600                     20  P-NEW-STAND-RURAL  PIC XX.               02760000
027700                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    02770000
027800                 15  P-NEW-RURAL-2ND        PIC XX.               02780000
027900         05  P-NEW-SOL-COM-DEP-HOSP-YR      PIC XX.               02790000
028000                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           02800000
028100                 88  P-NEW-SCH-YR82       VALUE   '82'.           02810000
028200                 88  P-NEW-SCH-YR87       VALUE   '87'.           02820000
028300         05  P-NEW-LUGAR                    PIC X.                02830000
028400         05  P-NEW-TEMP-RELIEF-IND          PIC X.                02840000
028500         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                02850000
028600         05  FILLER                         PIC X(05).            02860000
028700     02  PROV-NEWREC-HOLD2.                                       02870000
028800         05  P-NEW-VARIABLES.                                     02880000
028900             10  P-NEW-FAC-SPEC-RATE        PIC  9(05)V9(02).     02890000
029000             10  P-NEW-COLA                 PIC  9(01)V9(03).     02900000
029100             10  P-NEW-INTERN-RATIO         PIC  9(01)V9(04).     02910000
029200             10  P-NEW-BED-SIZE             PIC  9(05).           02920000
029300             10  P-NEW-CCR                  PIC  9(01)V9(03).     02930000
029400             10  P-NEW-CMI                  PIC  9(01)V9(04).     02940000
029500             10  P-NEW-SSI-RATIO            PIC  V9(04).          02950000
029600             10  P-NEW-MEDICAID-RATIO       PIC  V9(04).          02960000
029700             10  P-NEW-PPS-BLEND-YR-IND     PIC  X(01).           02970000
029800             10  P-NEW-PRUP-UPDTE-FACTOR    PIC  9(01)V9(05).     02980000
029900             10  P-NEW-DSH-PERCENT          PIC  V9(04).          02990000
030000             10  P-NEW-FYE-DATE.                                  03000000
030100                 15  P-NEW-FYE-CC           PIC 99.               03010000
030200                 15  P-NEW-FYE-YY           PIC 99.               03020000
030300                 15  P-NEW-FYE-MM           PIC 99.               03030000
030400                 15  P-NEW-FYE-DD           PIC 99.               03040000
030500         05  P-NEW-CBSA-DATA.                                     03050000
030600             10  P-NEW-CBSA-SPEC-PAY-IND    PIC X.                03060000
030700             10  P-NEW-CBSA-HOSP-QUAL-IND   PIC X.                03070000
030800             10  P-NEW-CBSA-GEO-LOC       PIC X(05) JUST RIGHT.   03080000
030900             10  P-NEW-GEO-LOC-CBSA9   REDEFINES                  03090000
031000                        P-NEW-CBSA-GEO-LOC  PIC 9(05).            03100000
031100             10  P-NEW-CBSA-RECLASS-LOC   PIC X(05) JUST RIGHT.   03110000
031200             10  P-NEW-CBSA-STAND-AMT-LOC PIC X(05) JUST RIGHT.   03120000
031300             10  P-NEW-CBSA-STAND-AMT-LOC9                        03130000
031400                 REDEFINES P-NEW-CBSA-STAND-AMT-LOC.              03140000
031500                 15  P-NEW-CBSA-RURAL-1ST.                        03150000
031600                     20  P-NEW-CBSA-STAND-RURAL PIC 999.          03160000
031700                 15  P-NEW-CBSA-RURAL-2ND    PIC 99.              03170000
031800             10  P-NEW-CBSA-WAGE-INDEX       PIC 9(02)V9(04).     03180000
031900     02  PROV-NEWREC-HOLD3.                                       03190000
032000         05  P-NEW-PASS-AMT-DATA.                                 03200000
032100             10  P-NEW-PASS-AMT-CAPITAL     PIC 9(04)V99.         03210000
032200             10  P-NEW-PASS-AMT-DIR-MED-ED  PIC 9(04)V99.         03220000
032300             10  P-NEW-PASS-AMT-ORGAN-ACQ   PIC 9(04)V99.         03230000
032400             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          03240000
032500         05  P-NEW-CAPI-DATA.                                     03250000
032600             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 03260000
032700             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          03270000
032800             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          03280000
032900             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        03290000
033000             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             03300000
033100             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 03310000
033200             15  P-NEW-CAPI-IME            PIC 9V9999.            03320000
033300             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          03330000
033400             15  P-VAL-BASED-PURCH-SCORE   PIC 9V999.             03340000
033500         05  FILLER                        PIC X(18).             03350000
033600                                                                  03360000
033700 LINKAGE SECTION.                                                 03370000
033800**************************************************************    03380000
033900*      THIS IS THE BILL-RECORD THAT WILL BE PASSED TO        *    03390000
034000*      THE IRCAL___ PROGRAM                                  *    03400000
034100**************************************************************    03410000
034200 01  BILL-NEW-DATA.                                               03420000
034300     05  B-NPI10.                                                 03430000
034400         10  B-NPI8                   PIC X(08).                  03440000
034500         10  B-NPI-FILLER             PIC X(02).                  03450000
034600     05  B-PROVIDER-NO                PIC X(06).                  03460000
034700     05  B-PATIENT-STATUS             PIC X(02).                  03470000
034800     05  B-CMG-CODE                   PIC X(05).                  03480000
034900     05  B-LOS                        PIC 9(03).                  03490000
035000     05  B-COVERED-DAYS               PIC 9(03).                  03500000
035100     05  B-LTR-DAYS                   PIC 9(02).                  03510000
035200     05  B-SPEC-PYMT-IND              PIC X(01).                  03520000
035300     05  B-DISCHARGE-DATE.                                        03530000
035400         10  B-DISCHG-CC              PIC 9(02).                  03540000
035500         10  B-DISCHG-YY              PIC 9(02).                  03550000
035600         10  B-DISCHG-MM              PIC 9(02).                  03560000
035700         10  B-DISCHG-DD              PIC 9(02).                  03570000
035800     05  B-COVERED-CHARGES            PIC 9(07)V9(02).            03580000
035900     05  FILLER                       PIC X(11).                  03590000
036000                                                                  03600000
036100 01  PPS-DATA-ALL.                                                03610000
036200     05  PPS-RTC                      PIC 9(02).                  03620000
036300     05  PPS-DATA.                                                03630000
036400         10  PPS-MSA                  PIC X(04).                  03640000
036500         10  PPS-WAGE-INDEX           PIC 9(02)V9(04).            03650000
036600         10  PPS-AVG-LOS              PIC 9(02).                  03660000
036700         10  PPS-RELATIVE-WGT         PIC 9(01)V9(04).            03670000
036800         10  PPS-TOTAL-PAY-AMT        PIC 9(07)V9(02).            03680000
036900         10  PPS-FED-PAY-AMT          PIC 9(07)V9(02).            03690000
037000         10  PPS-FAC-SPEC-PAY-AMT     PIC 9(07)V9(02).            03700000
037100         10  PPS-OUTLIER-PAY-AMT      PIC 9(07)V9(02).            03710000
037200         10  PPS-LIP-PAY-AMT          PIC 9(07)V9(02).            03720000
037300         10  PPS-LIP-PCT              PIC 9(01)V9(04).            03730000
037400         10  PPS-LOS                  PIC 9(03).                  03740000
037500         10  PPS-REG-DAYS-USED        PIC 9(03).                  03750000
037600         10  PPS-LTR-DAYS-USED        PIC 9(03).                  03760000
037700         10  PPS-TRANSFER-PCT         PIC 9(01)V9(04).            03770000
037800         10  PPS-FAC-SPEC-RT-PREBLEND PIC 9(05)V9(02).            03780000
037900         10  PPS-STANDARD-PAY-AMT     PIC 9(07)V9(02).            03790000
038000         10  PPS-FAC-COSTS            PIC 9(07)V9(02).            03800000
038100         10  PPS-OUTLIER-THRESHOLD    PIC 9(07)V9(02).            03810000
038200         10  PPS-CHG-OUTLIER-THRESHOLD PIC 9(07)V9(02).           03820000
038300         10  PPS-TOTAL-PENALTY-AMT    PIC 9(07)V9(02).            03830000
038400         10  PPS-FED-PENALTY-AMT      PIC 9(07)V9(02).            03840000
038500         10  PPS-LIP-PENALTY-AMT      PIC 9(07)V9(02).            03850000
038600         10  PPS-OUT-PENALTY-AMT      PIC 9(07)V9(02).            03860000
038700         10  PPS-SUBM-CMG-CODE        PIC X(05).                  03870000
038800         10  PPS-CMG-CODE-REDEF REDEFINES PPS-SUBM-CMG-CODE.      03880000
038900             15  PPS-CMG-ALPHA        PIC X(01).                  03890000
039000             15  PPS-CMG-NUMERIC.                                 03900000
039100                20  PPS-CMG-RIC       PIC X(02).                  03910000
039200                20  FILLER            PIC X(02).                  03920000
039300         10  PPS-PRICED-CMG-CODE      PIC X(05).                  03930000
039400         10  PPS-CALC-VERS-CD         PIC X(05).                  03940000
039500         10  PPS-CBSA                 PIC X(05).                  03950000
039600         10  FILLER                   PIC X(08).                  03960000
039700    05  PPS-OTHER-DATA.                                           03970000
039800         10  PPS-NAT-LABOR-PCT        PIC 9(01)V9(05).            03980000
039900         10  PPS-NAT-NONLABOR-PCT     PIC 9(01)V9(05).            03990000
040000         10  PPS-NAT-THRESHOLD-ADJ    PIC 9(05)V9(02).            04000000
040100         10  PPS-BDGT-NEUT-CONV-AMT   PIC 9(05)V9(02).            04010000
040200         10  PPS-FED-RATE-PCT         PIC 9(01)V9(04).            04020000
040300         10  PPS-FAC-RATE-PCT         PIC 9(01)V9(04).            04030000
040400         10  PPS-RURAL-ADJUSTMENT     PIC 9(01)V9(04).            04040000
040500         10  PPS-TEACH-PAY-AMT        PIC 9(07)V9(02).            04050000
040600         10  PPS-TEACH-PENALTY-AMT    PIC 9(07)V9(02).            04060000
040700         10  FILLER                   PIC X(02).                  04070000
040800    05  PPS-PC-DATA.                                              04080000
040900         10  PPS-COT-IND              PIC X(01).                  04090000
041000         10  FILLER                   PIC X(20).                  04100000
041100                                                                  04110000
041200***************************************************************** 04120000
041300*            THESE ARE THE VERSIONS OF THE IRDRV___               04130000
041400*           PROGRAMS THAT WILL BE PASSED BACK----                 04140000
041500*          ASSOCIATED WITH THE BILL BEING PROCESSED               04150000
041600***************************************************************** 04160000
041700                                                                  04170000
041800 01  PRICER-OPT-VERS-SW.                                          04180000
041900     05  PRICER-OPTION-SW               PIC X(01).                04190000
042000         88  ALL-TABLES-PASSED          VALUE 'A'.                04200000
042100         88  PROV-RECORD-PASSED         VALUE 'P'.                04210000
042200     05  PPS-VERSIONS.                                            04220000
042300         10  PPDRV-VERSION              PIC X(05).                04230000
042400                                                                  04240000
042500**************************************************************    04250000
042600*      PROVIDER SPECIFIC RECORD                           *       04260000
042700**************************************************************    04270000
042800 01  PROV-RECORD-FROM-USER.                                       04280000
042900     05  PROV-REC1                  PIC X(80).                    04290000
043000     05  PROV-REC2                  PIC X(80).                    04300000
043100     05  PROV-REC3                  PIC X(80).                    04310000
043200                                                                  04320000
043300**************************************************************    04330000
043400*      METROPOLITAN STATISTICAL AREA RECORD                 *     04340000
043500**************************************************************    04350000
043600 01  MSAX-TABLE-FROM-USER.                                        04360000
043700     05  FILLER                     PIC X(32000).                 04370000
043800     05  FILLER                     PIC X(30000).                 04380000
043900     05  FILLER                     PIC X(30000).                 04390000
044000                                                                  04400000
044100**************************************************************    04410000
044200*      CBSA RECORD                                           *    04420000
044300**************************************************************    04430000
044400 01  CBSAX-TABLE-FROM-USER.                                       04440000
044500     05  FILLER                     PIC X(32000).                 04450000
044600     05  FILLER                     PIC X(30000).                 04460000
044700     05  FILLER                     PIC X(30000).                 04470000
044800                                                                  04480000
044900 PROCEDURE DIVISION  USING BILL-NEW-DATA                          04490000
045000                           PPS-DATA-ALL                           04500000
045100                           PRICER-OPT-VERS-SW                     04510000
045200                           PROV-RECORD-FROM-USER                  04520000
045300                           MSAX-TABLE-FROM-USER                   04530000
045400                           CBSAX-TABLE-FROM-USER.                 04540000
045500                                                                  04550000
045600******************************************************************04560000
045700*    PROCESSING:                                                  04570000
045800*        A. THIS MODULE WILL CALL THE IRDRV MODULE.               04580000
045900*        B. THIS MODULE WILL LOAD ALL TABLES THE FIRST TIME THIS  04590000
046000*           SUBROUTINE IS CALLED.                                 04600000
046100*        C. ALL FILES WILL BE PASSED TO THE IRDRV___ PROGRAM.     04610000
046200******************************************************************04620000
046300     MOVE OPN-VERSION TO PPDRV-VERSION.                           04630000
046400                                                                  04640000
046500     INITIALIZE PPS-DATA-ALL.                                     04650000
046600     INITIALIZE PROV-NEW-HOLD.                                    04660000
046700                                                                  04670000
046800******************************************************************04680000
046900 0000-TEST-PRICER-OPTION-SW.                                      04690000
047000                                                                  04700000
047100     IF  PRICER-OPTION-SW  = 'A'                                  04710000
047200         PERFORM 1900-OPTION-SW-A THRU 1900-EXIT                  04720000
047300     ELSE                                                         04730000
047400     IF  PRICER-OPTION-SW  = 'P'                                  04740000
047500         PERFORM 2000-OPTION-SW-P THRU 2000-EXIT                  04750000
047600     ELSE                                                         04760000
047700         PERFORM 2100-OPTION-SW THRU 2100-EXIT.                   04770000
047800                                                                  04780000
047900******************************************************************04790000
048000***  GET THE PROVIDER RECORD                                      04800000
048100                                                                  04810000
048200     IF PROV-RECORD-PASSED OR ALL-TABLES-PASSED                   04820000
048300        MOVE 00 TO PPS-RTC                                        04830000
048400     ELSE                                                         04840000
048500        PERFORM 1200-GET-THIS-PROVIDER THRU 1200-EXIT.            04850000
048600                                                                  04860000
048700***     RTC = 59  --  PROVIDER NOT FOUND                          04870000
048800     IF PPS-RTC = 59                                              04880000
048900          GOBACK.                                                 04890000
049000                                                                  04900000
049100******************************************************************04910000
049200**  THE NEXT LOGIC WILL PROCESS THE PROPER IRCAL MODULE         **04920000
049300**      BASED ON THE DISCHARGE DATE.                            **04930000
049400**  CHANGE TO NEW MODULE NAME EVERY YEAR.                       **04940000
049500******************************************************************04950000
049600                                                                  04960000
049700     CALL  IRDRV200 USING BILL-NEW-DATA                           04970020
049800                              PPS-DATA-ALL                        04980000
049900                              PRICER-OPT-VERS-SW                  04990000
050000                              PROV-NEW-HOLD                       05000000
050100                              MSA-WI-TABLE                        05010000
050200                              CBSA-WI-TABLE.                      05020000
050300                                                                  05030000
050400         GOBACK.                                                  05040000
050500                                                                  05050000
050600 1200-GET-THIS-PROVIDER.                                          05060000
050700***************************************************************   05070000
050800*    ON A PROVIDER BREAK:                                     *   05080000
050900*        FIND THE NEW PROVIDER SPECIFIC DATA ELEMENTS         *   05090000
051000*    NOTE: IF BILLS ARE SORTED/BATCHED BY PROVIDER, FEWER     *   05100000
051100*             TABLE SEARCHES WILL BE NECESSARY.               *   05110000
051200***************************************************************   05120000
051300                                                                  05130000
051400     IF B-PROVIDER-NO NOT = P-NEW-PROVIDER-NO                     05140000
051500        SEARCH ALL PROV-ENTRIES                                   05150000
051600          AT END                                                  05160000
051700             MOVE 59 TO PPS-RTC                                   05170000
051800             GO TO 1200-EXIT                                      05180000
051900        WHEN PROV-NO (PX1) = B-PROVIDER-NO                        05190000
052000           MOVE 00 TO PPS-RTC.                                    05200000
052100                                                                  05210000
052200        MOVE PROV-DATA1 (PX1) TO PROV-NEWREC-HOLD1.               05220000
052300        SET PD2 TO PX1.                                           05230000
052400        SET PD3 TO PX1.                                           05240000
052500        MOVE PROV-DATA2 (PD2) TO PROV-NEWREC-HOLD2.               05250000
052600        MOVE PROV-DATA3 (PD3) TO PROV-NEWREC-HOLD3.               05260000
052700                                                                  05270000
052800        PERFORM 1300-GET-CURR-PROV THRU 1300-EXIT                 05280000
052900          VARYING PX1 FROM PX1 BY 1                               05290000
053000            UNTIL PROV-NO (PX1) NOT = B-PROVIDER-NO               05300000
053100              OR PROV-NO (PX1) = '999999'.                        05310000
053200                                                                  05320000
053300 1200-EXIT.                                                       05330000
053400      EXIT.                                                       05340000
053500                                                                  05350000
053600 1300-GET-CURR-PROV.                                              05360000
053700                                                                  05370000
053800     IF B-DISCHARGE-DATE NOT < PROV-EFF-DATE (PX1)                05380000
053900         MOVE PROV-DATA1 (PX1) TO PROV-NEWREC-HOLD1               05390000
054000         SET PD2 TO PX1                                           05400000
054100         SET PD3 TO PX1                                           05410000
054200         MOVE PROV-DATA2 (PD2) TO PROV-NEWREC-HOLD2               05420000
054300         MOVE PROV-DATA3 (PD3) TO PROV-NEWREC-HOLD3.              05430000
054400                                                                  05440000
054500 1300-EXIT.                                                       05450000
054600      EXIT.                                                       05460000
054700                                                                  05470000
054800 1500-LOAD-BOTH-TABLES.                                           05480000
054900***************************************************************   05490000
055000*    THE FIRST TIME CALLED:                                   *   05500000
055100*        LOAD MSA TABLE SUPPLIED BY CMS                       *   05510000
055200*        LOAD THE PROVIDER SPECIFIC TABLE SUPPLIED BY         *   05520000
055300*             THE INTERMEDIARY/USER.                          *   05530000
055400***************************************************************   05540000
055500     MOVE HIGH-VALUES TO MSA-WI-TABLE.                            05550000
055600     MOVE HIGH-VALUES TO CBSA-WI-TABLE.                           05560000
055700     MOVE ALL '9' TO PROV-NEW-HOLD.                               05570000
055800     MOVE ALL '9' TO PROV-TABLE.                                  05580000
055900     MOVE ALL '9' TO PROV-DATA-2.                                 05590000
056000     MOVE ALL '9' TO PROV-DATA-3.                                 05600000
056100                                                                  05610000
056200     OPEN INPUT PROV-FILE.                                        05620000
056300                                                                  05630000
056400     MOVE 0 TO EOF-SW EOF-SW1.                                    05640000
056500     SET PX1 TO EOF-SW.                                           05650000
056600                                                                  05660000
056700     PERFORM 1600-READ-PROV-FILE THRU 1600-EXIT                   05670000
056800                           UNTIL EOF-SW = 1.                      05680000
056900                                                                  05690000
057000     CLOSE PROV-FILE.                                             05700000
057100                                                                  05710000
057200     PERFORM 1700-LOAD-MSAX-FILE THRU 1700-EXIT.                  05720000
057300                                                                  05730000
057400 1500-EXIT.                                                       05740000
057500      EXIT.                                                       05750000
057600                                                                  05760000
057700 1600-READ-PROV-FILE.                                             05770000
057800                                                                  05780000
057900     READ PROV-FILE                                               05790000
058000         AT END                                                   05800000
058100             SET PX1 UP BY 1                                      05810000
058200             MOVE ALL '9' TO PROV-DATA1 (PX1)                     05820000
058300             SET PD2 TO PX1                                       05830000
058400             SET PD3 TO PX1                                       05840000
058500             MOVE ALL '9' TO PROV-DATA2 (PD2)                     05850000
058600             MOVE ALL '9' TO PROV-DATA3 (PD3)                     05860000
058700             MOVE 1 TO EOF-SW                                     05870000
058800             DISPLAY 'NUMBER OF PROVIDERS   = ' PROV-CNT.         05880000
058900                                                                  05890000
059000     IF  EOF-SW = 0                                               05900000
059100         ADD 1 TO PROV-CNT                                        05910000
059200         SET PX1 UP BY 1                                          05920000
059300         MOVE PROV-PART1 TO PROV-DATA1 (PX1)                      05930000
059400         SET PD2 TO PX1                                           05940000
059500         SET PD3 TO PX1                                           05950000
059600         MOVE PROV-PART2 TO PROV-DATA2 (PD2)                      05960000
059700         MOVE PROV-PART3 TO PROV-DATA3 (PD3).                     05970000
059800                                                                  05980000
059900 1600-EXIT.                                                       05990000
060000      EXIT.                                                       06000000
060100                                                                  06010000
060200 1700-LOAD-MSAX-FILE.                                             06020000
060300                                                                  06030000
060400      OPEN INPUT MSAX-FILE.                                       06040000
060500      MOVE 0 TO EOF-SW.                                           06050000
060600      SET MU1 TO EOF-SW.                                          06060000
060700                                                                  06070000
060800      PERFORM 1800-READ-MSAX-FILE THRU 1800-EXIT                  06080000
060900                      UNTIL EOF-SW = 1.                           06090000
061000                                                                  06100000
061100      CLOSE MSAX-FILE.                                            06110000
061200                                                                  06120000
061300      OPEN INPUT CBSAX-FILE.                                      06130000
061400      MOVE 0 TO EOF-SW1.                                          06140000
061500      SET MU3 TO EOF-SW1.                                         06150000
061501                                                                  06150117
061700      PERFORM 1850-READ-CBSAX-FILE THRU 1850-EXIT                 06170000
061800                      UNTIL EOF-SW1 = 1.                          06180000
061900      CLOSE CBSAX-FILE.                                           06190000
062000                                                                  06200000
062100 1700-EXIT.                                                       06210000
062200      EXIT.                                                       06220000
062300                                                                  06230000
062400 1800-READ-MSAX-FILE.                                             06240000
062500                                                                  06250000
062600     READ MSAX-FILE                                               06260000
062700         AT END                                                   06270000
062800             MOVE 1 TO EOF-SW                                     06280000
062900             DISPLAY 'NUMBER OF MSA RECORDS = ' MSA-CNT.          06290000
063000                                                                  06300000
063100     IF EOF-SW = 0                                                06310000
063200        ADD 1 TO MSA-CNT                                          06320000
063300        SET MU1 UP BY 1                                           06330000
063400        MOVE X-MSA-X      TO MSAX-MSA        (MU1)                06340000
063500        MOVE XE-DATE      TO MSAX-EFF-DATE   (MU1)                06350000
063600        MOVE X-WAGE-INDEX TO MSAX-WAGE-INDEX (MU1).               06360000
063700                                                                  06370000
063800 1800-EXIT.                                                       06380000
063900      EXIT.                                                       06390000
064000                                                                  06400000
064100 1850-READ-CBSAX-FILE.                                            06410000
064200                                                                  06420000
064300     READ CBSAX-FILE                                              06430000
064400         AT END                                                   06440000
064500             MOVE 1 TO EOF-SW1                                    06450000
064600             DISPLAY 'NUMBER OF CBSA RECORDS = ' CBSA-CNT.        06460000
064700                                                                  06470000
064701*    DISPLAY 'CBSAX-STAT READ: '  CBSAX-STAT.                     06470118
064720                                                                  06472015
064800     IF EOF-SW1 = 0                                               06480000
064900        ADD 1 TO CBSA-CNT                                         06490000
064910*       DISPLAY 'CBSA-CNT    : ' CBSA-CNT                         06491018
064920*       DISPLAY 'X-CBSA-X    : ' X-CBSA-X                         06492018
064930*       DISPLAY 'CE-DATE     : ' CE-DATE                          06493018
064940*       DISPLAY 'C-WAGE-INDEX: ' C-WAGE-INDEX                     06494018
065000        SET MU3 UP BY 1                                           06500000
065100        MOVE X-CBSA-X     TO CBSAX-CBSA (MU3)                     06510000
065200        MOVE CE-DATE      TO CBSAX-EFF-DATE   (MU3)               06520000
065300        MOVE C-WAGE-INDEX TO CBSAX-WAGE-INDEX (MU3).              06530000
065400                                                                  06540000
065500 1850-EXIT.                                                       06550000
065600      EXIT.                                                       06560000
065700                                                                  06570000
065800 1900-OPTION-SW-A.                                                06580000
065900                                                                  06590000
066000     MOVE ALL '9'               TO PROV-NEW-HOLD.                 06600000
066100     MOVE PROV-RECORD-FROM-USER TO PROV-NEW-HOLD.                 06610000
066200     IF (TABLES-LOADED-SW = 0) AND                                06620000
066300        (B-DISCHARGE-DATE < 20051001)                             06630000
066400         MOVE HIGH-VALUES           TO MSA-WI-TABLE               06640000
066500         MOVE MSAX-TABLE-FROM-USER  TO MSA-WI-TABLE               06650000
066600         MOVE 1 TO TABLES-LOADED-SW                               06660000
066700     ELSE                                                         06670000
066800        IF (TABLES-LOADED-SW = 0) AND                             06680000
066900           (B-DISCHARGE-DATE > 20050930)                          06690000
067000            MOVE HIGH-VALUES           TO CBSA-WI-TABLE           06700000
067100            MOVE CBSAX-TABLE-FROM-USER  TO CBSA-WI-TABLE          06710000
067200            MOVE 1 TO TABLES-LOADED-SW.                           06720000
067300                                                                  06730000
067400 1900-EXIT.                                                       06740000
067500      EXIT.                                                       06750000
067600                                                                  06760000
067700 2000-OPTION-SW-P.                                                06770000
067800                                                                  06780000
067900     MOVE ALL '9'               TO PROV-NEW-HOLD.                 06790000
068000     MOVE PROV-RECORD-FROM-USER TO PROV-NEW-HOLD.                 06800000
068100     IF TABLES-LOADED-SW = 0                                      06810000
068200         MOVE HIGH-VALUES TO MSA-WI-TABLE                         06820000
068300         PERFORM 1700-LOAD-MSAX-FILE THRU 1700-EXIT               06830000
068400         MOVE 1 TO TABLES-LOADED-SW.                              06840000
068500                                                                  06850000
068600 2000-EXIT.                                                       06860000
068700      EXIT.                                                       06870000
068800                                                                  06880000
068900 2100-OPTION-SW.                                                  06890000
069000                                                                  06900000
069100     IF TABLES-LOADED-SW = 0                                      06910000
069200         PERFORM 1500-LOAD-BOTH-TABLES THRU 1500-EXIT             06920000
069300         MOVE 1 TO TABLES-LOADED-SW.                              06930000
069400                                                                  06940000
069500 2100-EXIT.                                                       06950000
069600      EXIT.                                                       06960000
069700***************************************************************   06970000
069800******       L A S T   S O U R C E   S T A T E M E N T    *****   06980000
069900***************************************************************   06990000
