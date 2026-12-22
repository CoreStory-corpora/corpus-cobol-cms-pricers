000100 IDENTIFICATION DIVISION.                                         00010000
000200 PROGRAM-ID. IRDRV201.                                            00020000
000300*AUTHOR.     PBG/DDS.                                             00030000
000400*      CENTERS FOR MEDICARE AND MEDICAID SERVICES                 00040000
000500*REMARKS.  - CALLS THE IRCAL__ MODULES                            00050000
000600*          - CONVERTED FOR CICS PROCESSING                        00060000
000700*          - FINDS PROV RECORD AND WAGE-INDEX RECORD FOR          00070000
000800*             GIVEN BILL TO BE PASSED TO IRCAL__ MODULES.         00080000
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
001500*       1. FIND THE WAGE INDEX TO CALCULATE PPS.               *  00150000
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
002900*   CHANGE LOG:                                                *  00290000
003000*                                                              *  00300000
003100*   V20.1 - ADDED CALL TO IRCAL201                             *  00310000
003200*                                                              *  00320000
003300* IRCAL201 - A CORRECTION WAS MADE REGARDING RETURN CODES      *  00330000
003400* RELATED TO TRANSFER CASES.  PPS-TRANSFER-PCT WAS REPLACE WITH*  00340000
003500* SW-XFER-CASE 'N' IN PARAGRAPH 5000-FINAL-PAYMENTS.           *  00350000
003600****************************************************************  00360000
003700 ENVIRONMENT DIVISION.                                            00370000
003800 CONFIGURATION SECTION.                                           00380000
003900 SOURCE-COMPUTER.            IBM-370.                             00390000
004000 OBJECT-COMPUTER.            IBM-370.                             00400000
004100 INPUT-OUTPUT  SECTION.                                           00410000
004200 FILE-CONTROL.                                                    00420000
004300 DATA DIVISION.                                                   00430000
004400 FILE SECTION.                                                    00440000
004500                                                                  00450000
004600 WORKING-STORAGE SECTION.                                         00460000
004700 77  W-STORAGE-REF                  PIC X(48)  VALUE              00470000
004800     'I R D R I V E R - W O R K I N G   S T O R A G E'.           00480000
004900 01  DRV-VERSION                    PIC X(05) VALUE 'V20.1'.      00490000
005000 01  IRCAL021                       PIC X(08) VALUE 'IRCAL021'.   00500000
005100 01  IRCAL031                       PIC X(08) VALUE 'IRCAL031'.   00510000
005200 01  IRCAL041                       PIC X(08) VALUE 'IRCAL041'.   00520000
005300 01  IRCAL051                       PIC X(08) VALUE 'IRCAL051'.   00530000
005400 01  IRCAL064                       PIC X(08) VALUE 'IRCAL064'.   00540000
005500 01  IRCAL070                       PIC X(08) VALUE 'IRCAL070'.   00550000
005600 01  IRCAL080                       PIC X(08) VALUE 'IRCAL080'.   00560000
005700 01  IRCAL090                       PIC X(08) VALUE 'IRCAL090'.   00570000
005800 01  IRCAL100                       PIC X(08) VALUE 'IRCAL100'.   00580000
005900 01  IRCAL110                       PIC X(08) VALUE 'IRCAL110'.   00590000
006000 01  IRCAL120                       PIC X(08) VALUE 'IRCAL120'.   00600000
006100 01  IRCAL130                       PIC X(08) VALUE 'IRCAL130'.   00610000
006110 01  IRCAL140                       PIC X(08) VALUE 'IRCAL140'.   00611000
006120 01  IRCAL150                       PIC X(08) VALUE 'IRCAL150'.   00612000
006130 01  IRCAL160                       PIC X(08) VALUE 'IRCAL160'.   00613000
006140 01  IRCAL170                       PIC X(08) VALUE 'IRCAL170'.   00614000
006150 01  IRCAL180                       PIC X(08) VALUE 'IRCAL180'.   00615000
006160 01  IRCAL190                       PIC X(08) VALUE 'IRCAL190'.   00616000
006170 01  IRCAL200                       PIC X(08) VALUE 'IRCAL200'.   00617000
006180 01  IRCAL201                       PIC X(08) VALUE 'IRCAL201'.   00618000
006190 01  TABLES-LOADED-SW               PIC 9(01)  VALUE 0.           00619000
006200 01  EOF-SW                         PIC 9(01)  VALUE 0.           00620000
006300 01  EOF-SW1                        PIC 9(01)  VALUE 0.           00630000
006400                                                                  00640000
006500 01  W-PROV-NEW-HOLD.                                             00650000
006600     02  W-PROV-NEWREC-HOLD1.                                     00660000
006700         05  W-P-NEW-NPI10.                                       00670000
006800             10  W-P-NEW-NPI8           PIC X(08).                00680000
006900             10  W-P-NEW-NPI-FILLER     PIC X(02).                00690000
007000         05  W-P-NEW-PROVIDER-OSCAR-NO.                           00700000
007100             10  W-P-NEW-STATE          PIC X(02).                00710000
007200             10  FILLER                 PIC X(04).                00720000
007300         05  W-P-NEW-DATE-DATA.                                   00730000
007400             10  W-P-NEW-EFF-DATE.                                00740000
007500                 15  W-P-NEW-EFF-DT-CC    PIC 9(02).              00750000
007600                 15  W-P-NEW-EFF-DT-YY    PIC 9(02).              00760000
007700                 15  W-P-NEW-EFF-DT-MM    PIC 9(02).              00770000
007800                 15  W-P-NEW-EFF-DT-DD    PIC 9(02).              00780000
007900             10  W-P-NEW-FY-BEGIN-DATE.                           00790000
008000                 15  W-P-NEW-FY-BEG-DT-CC PIC 9(02).              00800000
008100                 15  W-P-NEW-FY-BEG-DT-YY PIC 9(02).              00810000
008200                 15  W-P-NEW-FY-BEG-DT-MM PIC 9(02).              00820000
008300                 15  W-P-NEW-FY-BEG-DT-DD PIC 9(02).              00830000
008400             10  W-P-NEW-REPORT-DATE.                             00840000
008500                 15  W-P-NEW-REPORT-DT-CC PIC 9(02).              00850000
008600                 15  W-P-NEW-REPORT-DT-YY PIC 9(02).              00860000
008700                 15  W-P-NEW-REPORT-DT-MM PIC 9(02).              00870000
008800                 15  W-P-NEW-REPORT-DT-DD PIC 9(02).              00880000
008900             10  W-P-NEW-TERMINATION-DATE.                        00890000
009000                 15  W-P-NEW-TERM-DT-CC   PIC 9(02).              00900000
009100                 15  W-P-NEW-TERM-DT-YY   PIC 9(02).              00910000
009200                 15  W-P-NEW-TERM-DT-MM   PIC 9(02).              00920000
009300                 15  W-P-NEW-TERM-DT-DD   PIC 9(02).              00930000
009400         05  W-P-NEW-WAIVER-CODE          PIC X(01).              00940000
009500             88  W-P-NEW-WAIVER-STATE       VALUE 'Y'.            00950000
009600         05  W-P-NEW-INTER-NO             PIC X(05).              00960000
009700         05  W-P-NEW-PROVIDER-TYPE        PIC X(02).              00970000
009800         05  W-P-NEW-CURRENT-CENSUS-DIV   PIC X(01).              00980000
009900         05  W-P-NEW-MSA-DATA.                                    00990000
010000             10  W-P-NEW-CHG-CODE-INDEX    PIC X.                 01000000
010100             10  W-P-NEW-GEO-LOC-MSA        PIC X(04) JUST RIGHT. 01010000
010200             10  W-P-NEW-WAGE-INDEX-LOC-MSA PIC X(04) JUST RIGHT. 01020000
010300             10  W-P-NEW-STAND-AMT-LOC-MSA  PIC X(04) JUST RIGHT. 01030000
010400             10  W-P-NEW-STAND-AMT-LOC-MSA9                       01040000
010500       REDEFINES W-P-NEW-STAND-AMT-LOC-MSA.                       01050000
010600                 15  W-P-NEW-RURAL-1ST.                           01060000
010700                     20  W-P-NEW-STAND-RURAL  PIC XX.             01070000
010800                 15  W-P-NEW-RURAL-2ND        PIC XX.             01080000
010900         05  W-P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                  01090000
011000         05  W-P-NEW-LUGAR               PIC X.                   01100000
011100         05  W-P-NEW-TEMP-RELIEF-IND     PIC X.                   01110000
011200         05  W-P-NEW-FED-PPS-BLEND-IND   PIC X.                   01120000
011300         05  FILLER                      PIC X(05).               01130000
011400     02  W-PROV-NEWREC-HOLD2.                                     01140000
011500         05  W-P-NEW-VARIABLES.                                   01150000
011600             10  W-P-NEW-FAC-SPEC-RATE     PIC  X(07).            01160000
011700             10  W-P-NEW-COLA              PIC  X(04).            01170000
011800             10  W-P-NEW-INTERN-RATIO      PIC  X(05).            01180000
011900             10  W-P-NEW-BED-SIZE          PIC  X(05).            01190000
012000             10  W-P-NEW-CCR               PIC  X(04).            01200000
012100             10  W-P-NEW-CMI               PIC  X(05).            01210000
012200             10  W-P-NEW-SSI-RATIO         PIC  X(04).            01220000
012300             10  W-P-NEW-MEDICAID-RATIO    PIC  X(04).            01230000
012400             10  W-P-NEW-PPS-BLEND-YR-IND  PIC  X(01).            01240000
012500             10  W-P-NEW-PRUP-UPDTE-FACTOR PIC  9(01)V9(05).      01250000
012600             10  W-P-NEW-DSH-PERCENT       PIC  V9(04).           01260000
012700             10  W-P-NEW-FYE-DATE.                                01270000
012800                 15  W-P-NEW-FYE-CC        PIC 99.                01280000
012900                 15  W-P-NEW-FYE-YY        PIC 99.                01290000
013000                 15  W-P-NEW-FYE-MM        PIC 99.                01300000
013100                 15  W-P-NEW-FYE-DD        PIC 99.                01310000
013200         05  W-P-NEW-CBSA-DATA.                                   01320000
013300             10  W-P-NEW-CBSA-SPEC-PAY-IND   PIC X.               01330000
013400             10  W-P-NEW-CBSA-HOSP-QUAL-IND  PIC X.               01340000
013500             10  W-P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.01350000
013600             10  W-P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.01360000
013700             10  W-P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.01370000
013800             10  W-P-NEW-CBSA-STAND-AMT-LOC9                      01380000
013900                 REDEFINES W-P-NEW-CBSA-STAND-AMT-LOC.            01390000
014000                 15  W-P-NEW-CBSA-RURAL-1ST.                      01400000
014100                     20  W-P-NEW-CBSA-STAND-RURAL PIC 999.        01410000
014200                 15  W-P-NEW-CBSA-RURAL-2ND       PIC 99.         01420000
014300             10  W-P-NEW-CBSA-SPEC-WAGE-INDEX     PIC 9(02)V9(04).01430000
014400     02  W-PROV-NEWREC-HOLD3.                                     01440000
014500         05  W-P-NEW-PASS-AMT-DATA.                               01450000
014600             10  W-P-NEW-PASS-AMT-CAPITAL    PIC X(06).           01460000
014700             10  W-P-NEW-PASS-AMT-DIR-MED-ED PIC X(06).           01470000
014800             10  W-P-NEW-PASS-AMT-ORGAN-ACQ  PIC X(06).           01480000
014900             10  W-P-NEW-PASS-AMT-PLUS-MISC  PIC X(06).           01490000
015000         05  W-P-NEW-CAPI-DATA.                                   01500000
015100             15  W-P-NEW-CAPI-PPS-PAY-CODE   PIC X.               01510000
015200             15  W-P-NEW-CAPI-HOSP-SPEC-RATE PIC X(6).            01520000
015300             15  W-P-NEW-CAPI-OLD-HARM-RATE  PIC X(6).            01530000
015400             15  W-P-NEW-CAPI-NEW-HARM-RATIO PIC X(5).            01540000
015500             15  W-P-NEW-CAPI-CSTCHG-RATIO   PIC X(04).           01550000
015600             15  W-P-NEW-CAPI-NEW-HOSP       PIC X.               01560000
015700             15  W-P-NEW-CAPI-IME            PIC X(05).           01570000
015800             15  W-P-NEW-CAPI-EXCEPTIONS     PIC X(6).            01580000
015900             15  W-P-VAL-BASED-PURCH-SCORE   PIC 9V999.           01590000
016000         05  FILLER                          PIC X(18).           01600000
016100                                                                  01610000
016200 01  PROV-STAT.                                                   01620000
016300     02  PROV-STAT1                          PIC X.               01630000
016400     02  PROV-STAT2                          PIC X.               01640000
016500                                                                  01650000
016600 01  CBSAX-STAT.                                                  01660000
016700     02  CBSAX-STAT1                         PIC X.               01670000
016800     02  CBSAX-STAT2                         PIC X.               01680000
016900                                                                  01690000
017000 01  MSAX-STAT.                                                   01700000
017100     02  MSAX-STAT1                          PIC X.               01710000
017200     02  MSAX-STAT2                          PIC X.               01720000
017300                                                                  01730000
017400 01  HOLD-PROV-MSA.                                               01740000
017500     10  H-MSA-PROV-BLANK                    PIC X(2).            01750000
017600     10  H-MSA-PROV-STATE.                                        01760000
017700         15  FILLER                          PIC X.               01770000
017800         15  HOLD-LAST-MSA-POS               PIC X.               01780000
017900                                                                  01790000
018000 01  HOLD-PROV-CBSA.                                              01800000
018100     10  H-CBSA-PROV-BLANK                   PIC X(3).            01810000
018200     10  H-CBSA-PROV-STATE.                                       01820000
018300         15  FILLER                          PIC X.               01830000
018400         15  HOLD-LAST-CBSA-POS              PIC X.               01840000
018500                                                                  01850000
018600 01  WORK-COUNTERS.                                               01860000
018700     05  CBSA-CNT                            PIC 9(5) VALUE ZERO. 01870000
018800     05  MSA-CNT                             PIC 9(5) VALUE ZERO. 01880000
018900     05  PROV-CNT                            PIC 9(5) VALUE ZERO. 01890000
019000***************************************************************   01900000
019100*    THE PROVIDER SPECIFIC INFORMATION TABLE IS INITIALLY     *   01910000
019200*    SET TO OCCUR 2400 TIMES. THIS NUMBER SHOULD BE ADJUSTED  *   01920000
019300*    BY THE USER TO REFLECT THE NUMBER OF PROVIDER RECORDS    *   01930000
019400*    PLUS EXPANSION. EACH ENTRY COSTS 240 BYTES OF MEMORY.    *   01940000
019500*    THIS FILE MUST BE IN PROVIDER NUMBER, EFFECTIVE-DATE     *   01950000
019600*    SEQUENCE.                                                *   01960000
019700***************************************************************   01970000
019800*01  PROV-TABLE.                                                  01980000
019900*    05  PROV-ENTRIES       OCCURS 0 TO 2400 TIMES                01990000
020000*                           DEPENDING ON PROV-CNT                 02000000
020100*                           ASCENDING KEY IS PROV-NO              02010000
020200*                           INDEXED BY PX1.                       02020000
020300 01  PROV-TABLE.                                                  02030000
020400     05  PROV-ENTRIES       OCCURS 2400 TIMES                     02040000
020500                            INDEXED BY PX1.                       02050000
020600         10  PROV-DATA1.                                          02060000
020700             15  PROV-NPI10.                                      02070000
020800                 20  PROV-NPI8               PIC X(08).           02080000
020900                 20  PROV-NPI-FILLER         PIC X(02).           02090000
021000             15  PROV-NO                     PIC X(06).           02100000
021100             15  PROV-EFF-DATE               PIC X(08).           02110000
021200             15  FILLER                      PIC X(56).           02120000
021300 01  PROV-DATA-2.                                                 02130000
021400     05  PROV-ENTRIES2      OCCURS 2400 TIMES                     02140000
021500                            INDEXED BY PD2.                       02150000
021600         10  PROV-DATA2                      PIC X(80).           02160000
021700 01  PROV-DATA-3.                                                 02170000
021800     05  PROV-ENTRIES3      OCCURS 2400 TIMES                     02180000
021900                            INDEXED BY PD3.                       02190000
022000         10  PROV-DATA3                      PIC X(80).           02200000
022100                                                                  02210000
022200***************************************************************   02220000
022300*      THIS IS THE WAGE-INDEX RECORD THAT WILL BE PASSED TO   *   02230000
022400*      THE IRCAL___ PROGRAM FOR PROCESSING MSA'S              *   02240000
022500***************************************************************   02250000
022600 01  WAGE-NEW-INDEX-RECORD.                                       02260000
022700     05  W-NEW-MSA                           PIC 9(4).            02270000
022800     05  W-NEW-EFF-DATE.                                          02280000
022900          10  W-NEW-EFF-DATE-CC              PIC 9(2).            02290000
023000          10  W-NEW-EFF-DATE-YMD.                                 02300000
023100              15  W-NEW-EFF-DATE-YY          PIC 9(2).            02310000
023200              15  W-NEW-EFF-DATE-MM          PIC 9(2).            02320000
023300              15  W-NEW-EFF-DATE-DD          PIC 9(2).            02330000
023400     05  W-NEW-INDEX-RECORD                  PIC S9(02)V9(04).    02340000
023500                                                                  02350000
023600***************************************************************   02360000
023700*      THIS IS THE WAGE-INDEX RECORD THAT WILL BE PASSED TO   *   02370000
023800*      THE IRCAL___ PROGRAM FOR PROCESSING CBSA'S             *   02380000
023900***************************************************************   02390000
024000 01  WAGE-NEW-INDEX-RECORD-CBSA.                                  02400000
024100     05  W-NEW-CBSA                          PIC 9(5).            02410000
024200     05  W-NEW-EFF-DATE-C.                                        02420000
024300          10  W-NEW-EFF-DATE-CC-C            PIC 9(2).            02430000
024400          10  W-NEW-EFF-DATE-YMD-C.                               02440000
024500              15  W-NEW-EFF-DATE-YY-C        PIC 9(2).            02450000
024600              15  W-NEW-EFF-DATE-MM-C        PIC 9(2).            02460000
024700              15  W-NEW-EFF-DATE-DD-C        PIC 9(2).            02470000
024800     05  W-NEW-INDEX-RECORD-C                PIC S9(02)V9(04).    02480000
024900                                                                  02490000
025000**************************************************************    02500000
025100*      THIS IS THE PROV-RECORD THAT WILL BE PASSED TO        *    02510000
025200*      THE IRCAL___ PROGRAM                                  *    02520000
025300**************************************************************    02530000
025400 01  PROV-NEW-HOLD.                                               02540000
025500     02  PROV-NEWREC-HOLD1.                                       02550000
025600         05  P-NEW-NPI10.                                         02560000
025700             10  P-NEW-NPI8                 PIC X(08).            02570000
025800             10  P-NEW-NPI-FILLER           PIC X(02).            02580000
025900         05  P-NEW-PROVIDER-NO.                                   02590000
026000             10  P-NEW-STATE                PIC 9(02).            02600000
026100             10  FILLER                     PIC X(04).            02610000
026200         05  P-NEW-DATE-DATA.                                     02620000
026300             10  P-NEW-EFF-DATE.                                  02630000
026400                 15  P-NEW-EFF-DT-CC        PIC 9(02).            02640000
026500                 15  P-NEW-EFF-DT-YY        PIC 9(02).            02650000
026600                 15  P-NEW-EFF-DT-MM        PIC 9(02).            02660000
026700                 15  P-NEW-EFF-DT-DD        PIC 9(02).            02670000
026800             10  P-NEW-FY-BEGIN-DATE.                             02680000
026900                 15  P-NEW-FY-BEG-DT-CC     PIC 9(02).            02690000
027000                 15  P-NEW-FY-BEG-DT-YY     PIC 9(02).            02700000
027100                 15  P-NEW-FY-BEG-DT-MM     PIC 9(02).            02710000
027200                 15  P-NEW-FY-BEG-DT-DD     PIC 9(02).            02720000
027300             10  P-NEW-REPORT-DATE.                               02730000
027400                 15  P-NEW-REPORT-DT-CC     PIC 9(02).            02740000
027500                 15  P-NEW-REPORT-DT-YY     PIC 9(02).            02750000
027600                 15  P-NEW-REPORT-DT-MM     PIC 9(02).            02760000
027700                 15  P-NEW-REPORT-DT-DD     PIC 9(02).            02770000
027800             10  P-NEW-TERMINATION-DATE.                          02780000
027900                 15  P-NEW-TERM-DT-CC       PIC 9(02).            02790000
028000                 15  P-NEW-TERM-DT-YY       PIC 9(02).            02800000
028100                 15  P-NEW-TERM-DT-MM       PIC 9(02).            02810000
028200                 15  P-NEW-TERM-DT-DD       PIC 9(02).            02820000
028300         05  P-NEW-WAIVER-CODE              PIC X(01).            02830000
028400             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              02840000
028500         05  P-NEW-INTER-NO                 PIC 9(05).            02850000
028600         05  P-NEW-PROVIDER-TYPE            PIC X(02).            02860000
028700         05  P-NEW-CURRENT-CENSUS-DIV       PIC 9(01).            02870000
028800         05  P-NEW-CURRENT-DIV   REDEFINES                        02880000
028900                 P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).            02890000
029000         05  P-NEW-MSA-DATA.                                      02900000
029100             10  P-NEW-CHG-CODE-INDEX       PIC X.                02910000
029200             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 02920000
029300             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   02930000
029400                        P-NEW-GEO-LOC-MSAX  PIC 9(04).            02940000
029500             10  P-NEW-GEO-LOC-MSA-AST REDEFINES                  02950000
029600                        P-NEW-GEO-LOC-MSA9.                       02960000
029700                 15  P-NEW-GEO-MSA-1ST      PIC X.                02970000
029800                 15  P-NEW-GEO-MSA-2ND      PIC X.                02980000
029900                 15  P-NEW-GEO-MSA-3RD      PIC X.                02990000
030000                 15  P-NEW-GEO-MSA-4TH      PIC X.                03000000
030100             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 03010000
030200             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 03020000
030300             10  P-NEW-STAND-AMT-LOC-MSA9                         03030000
030400                   REDEFINES P-NEW-STAND-AMT-LOC-MSA.             03040000
030500                 15  P-NEW-RURAL-1ST.                             03050000
030600                     20  P-NEW-STAND-RURAL  PIC XX.               03060000
030700                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    03070000
030800                 15  P-NEW-RURAL-2ND        PIC XX.               03080000
030900         05  P-NEW-SOL-COM-DEP-HOSP-YR      PIC XX.               03090000
031000                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           03100000
031100                 88  P-NEW-SCH-YR82       VALUE   '82'.           03110000
031200                 88  P-NEW-SCH-YR87       VALUE   '87'.           03120000
031300         05  P-NEW-LUGAR                    PIC X.                03130000
031400         05  P-NEW-TEMP-RELIEF-IND          PIC X.                03140000
031500         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                03150000
031600         05  FILLER                         PIC X(05).            03160000
031700     02  PROV-NEWREC-HOLD2.                                       03170000
031800         05  P-NEW-VARIABLES.                                     03180000
031900             10  P-NEW-FAC-SPEC-RATE        PIC  9(05)V9(02).     03190000
032000             10  P-NEW-COLA                 PIC  9(01)V9(03).     03200000
032100             10  P-NEW-INTERN-RATIO         PIC  9(01)V9(04).     03210000
032200             10  P-NEW-BED-SIZE             PIC  9(05).           03220000
032300             10  P-NEW-CCR                  PIC  9(01)V9(03).     03230000
032400             10  P-NEW-CMI                  PIC  9(01)V9(04).     03240000
032500             10  P-NEW-SSI-RATIO            PIC  V9(04).          03250000
032600             10  P-NEW-MEDICAID-RATIO       PIC  V9(04).          03260000
032700             10  P-NEW-PPS-BLEND-YR-IND     PIC  X(01).           03270000
032800             10  P-NEW-PRUP-UPDTE-FACTOR    PIC  9(01)V9(05).     03280000
032900             10  P-NEW-DSH-PERCENT          PIC  V9(04).          03290000
033000             10  P-NEW-FYE-DATE.                                  03300000
033100                 15  P-NEW-FYE-CC           PIC 99.               03310000
033200                 15  P-NEW-FYE-YY           PIC 99.               03320000
033300                 15  P-NEW-FYE-MM           PIC 99.               03330000
033400                 15  P-NEW-FYE-DD           PIC 99.               03340000
033500         05  P-NEW-CBSA-DATA.                                     03350000
033600             10  P-NEW-CBSA-SPEC-PAY-IND    PIC X.                03360000
033700             10  P-NEW-CBSA-HOSP-QUAL-IND   PIC X.                03370000
033800             10  P-NEW-CBSA-GEO-LOC       PIC X(05) JUST RIGHT.   03380000
033900             10  P-NEW-GEO-LOC-CBSA9   REDEFINES                  03390000
034000                        P-NEW-CBSA-GEO-LOC  PIC 9(05).            03400000
034100             10  P-NEW-CBSA-RECLASS-LOC   PIC X(05) JUST RIGHT.   03410000
034200             10  P-NEW-CBSA-STAND-AMT-LOC PIC X(05) JUST RIGHT.   03420000
034300             10  P-NEW-CBSA-STAND-AMT-LOC9                        03430000
034400                 REDEFINES P-NEW-CBSA-STAND-AMT-LOC.              03440000
034500                 15  P-NEW-CBSA-RURAL-1ST.                        03450000
034600                     20  P-NEW-CBSA-STAND-RURAL PIC 999.          03460000
034700                 15  P-NEW-CBSA-RURAL-2ND    PIC 99.              03470000
034800             10  P-NEW-CBSA-WAGE-INDEX       PIC 9(02)V9(04).     03480000
034900     02  PROV-NEWREC-HOLD3.                                       03490000
035000         05  P-NEW-PASS-AMT-DATA.                                 03500000
035100             10  P-NEW-PASS-AMT-CAPITAL     PIC 9(04)V99.         03510000
035200             10  P-NEW-PASS-AMT-DIR-MED-ED  PIC 9(04)V99.         03520000
035300             10  P-NEW-PASS-AMT-ORGAN-ACQ   PIC 9(04)V99.         03530000
035400             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          03540000
035500         05  P-NEW-CAPI-DATA.                                     03550000
035600             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 03560000
035700             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          03570000
035800             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          03580000
035900             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        03590000
036000             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             03600000
036100             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 03610000
036200             15  P-NEW-CAPI-IME            PIC 9V9999.            03620000
036300             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          03630000
036400         05  FILLER                        PIC X(22).             03640000
036500                                                                  03650000
036600***************************************************************   03660000
036700 LINKAGE SECTION.                                                 03670000
036800                                                                  03680000
036900**************************************************************    03690000
037000*      THIS IS THE BILL-RECORD THAT WILL BE PASSED TO        *    03700000
037100*      THE IRCAL___ PROGRAM                                  *    03710000
037200**************************************************************    03720000
037300 01  BILL-NEW-DATA.                                               03730000
037400     05  B-NPI10.                                                 03740000
037500         10  B-NPI8                   PIC X(08).                  03750000
037600         10  B-NPI-FILLER             PIC X(02).                  03760000
037700     05  B-PROVIDER-NO                PIC X(06).                  03770000
037800     05  B-PATIENT-STATUS             PIC X(02).                  03780000
037900     05  B-CMG-CODE                   PIC X(05).                  03790000
038000     05  B-LOS                        PIC 9(03).                  03800000
038100     05  B-COVERED-DAYS               PIC 9(03).                  03810000
038200     05  B-LTR-DAYS                   PIC 9(02).                  03820000
038300     05  B-SPEC-PYMT-IND              PIC X(01).                  03830000
038400     05  B-DISCHARGE-DATE.                                        03840000
038500         10  B-DISCHG-CC              PIC 9(02).                  03850000
038600         10  B-DISCHG-YY              PIC 9(02).                  03860000
038700         10  B-DISCHG-MM              PIC 9(02).                  03870000
038800         10  B-DISCHG-DD              PIC 9(02).                  03880000
038900     05  B-COVERED-CHARGES            PIC 9(07)V9(02).            03890000
039000     05  FILLER                       PIC X(11).                  03900000
039100                                                                  03910000
039200 01  PPS-DATA-ALL.                                                03920000
039300     05  PPS-RTC                      PIC 9(02).                  03930000
039400     05  PPS-DATA.                                                03940000
039500         10  PPS-MSA                  PIC X(04).                  03950000
039600         10  PPS-WAGE-INDEX           PIC 9(02)V9(04).            03960000
039700         10  PPS-AVG-LOS              PIC 9(02).                  03970000
039800         10  PPS-RELATIVE-WGT         PIC 9(01)V9(04).            03980000
039900         10  PPS-TOTAL-PAY-AMT        PIC 9(07)V9(02).            03990000
040000         10  PPS-FED-PAY-AMT          PIC 9(07)V9(02).            04000000
040100         10  PPS-FAC-SPEC-PAY-AMT     PIC 9(07)V9(02).            04010000
040200         10  PPS-OUTLIER-PAY-AMT      PIC 9(07)V9(02).            04020000
040300         10  PPS-LIP-PAY-AMT          PIC 9(07)V9(02).            04030000
040400         10  PPS-LIP-PCT              PIC 9(01)V9(04).            04040000
040500         10  PPS-LOS                  PIC 9(03).                  04050000
040600         10  PPS-REG-DAYS-USED        PIC 9(03).                  04060000
040700         10  PPS-LTR-DAYS-USED        PIC 9(03).                  04070000
040800         10  PPS-TRANSFER-PCT         PIC 9(01)V9(04).            04080000
040900         10  PPS-FAC-SPEC-RT-PREBLEND PIC 9(05)V9(02).            04090000
041000         10  PPS-STANDARD-PAY-AMT     PIC 9(07)V9(02).            04100000
041100         10  PPS-FAC-COSTS            PIC 9(07)V9(02).            04110000
041200         10  PPS-OUTLIER-THRESHOLD    PIC 9(07)V9(02).            04120000
041300         10  PPS-CHG-OUTLIER-THRESHOLD PIC 9(07)V9(02).           04130000
041400         10  PPS-TOTAL-PENALTY-AMT    PIC 9(07)V9(02).            04140000
041500         10  PPS-FED-PENALTY-AMT      PIC 9(07)V9(02).            04150000
041600         10  PPS-LIP-PENALTY-AMT      PIC 9(07)V9(02).            04160000
041700         10  PPS-OUT-PENALTY-AMT      PIC 9(07)V9(02).            04170000
041800         10  PPS-SUBM-CMG-CODE        PIC X(05).                  04180000
041900         10  PPS-CMG-CODE-REDEF REDEFINES PPS-SUBM-CMG-CODE.      04190000
042000             15  PPS-CMG-ALPHA        PIC X(01).                  04200000
042100             15  PPS-CMG-NUMERIC.                                 04210000
042200                20  PPS-CMG-RIC       PIC X(02).                  04220000
042300                20  FILLER            PIC X(02).                  04230000
042400         10  PPS-PRICED-CMG-CODE      PIC X(05).                  04240000
042500         10  PPS-CALC-VERS-CD         PIC X(05).                  04250000
042600         10  PPS-CBSA                 PIC X(05).                  04260000
042700         10  FILLER                   PIC X(08).                  04270000
042800    05  PPS-OTHER-DATA.                                           04280000
042900         10  PPS-NAT-LABOR-PCT        PIC 9(01)V9(05).            04290000
043000         10  PPS-NAT-NONLABOR-PCT     PIC 9(01)V9(05).            04300000
043100         10  PPS-NAT-THRESHOLD-ADJ    PIC 9(05)V9(02).            04310000
043200         10  PPS-BDGT-NEUT-CONV-AMT   PIC 9(05)V9(02).            04320000
043300         10  PPS-FED-RATE-PCT         PIC 9(01)V9(04).            04330000
043400         10  PPS-FAC-RATE-PCT         PIC 9(01)V9(04).            04340000
043500         10  PPS-RURAL-ADJUSTMENT     PIC 9(01)V9(04).            04350000
043600         10  PPS-TEACH-PAY-AMT        PIC 9(07)V9(02).            04360000
043700         10  PPS-TEACH-PENALTY-AMT    PIC 9(07)V9(02).            04370000
043800         10  FILLER                   PIC X(02).                  04380000
043900    05  PPS-PC-DATA.                                              04390000
044000         10  PPS-COT-IND              PIC X(01).                  04400000
044100         10  FILLER                   PIC X(20).                  04410000
044200                                                                  04420000
044300***************************************************************** 04430000
044400*            THESE ARE THE VERSIONS OF THE IRDRV050               04440000
044500*           PROGRAMS THAT WILL BE PASSED BACK----                 04450000
044600*          ASSOCIATED WITH THE BILL BEING PROCESSED               04460000
044700***************************************************************** 04470000
044800                                                                  04480000
044900 01  PRICER-OPT-VERS-SW.                                          04490000
045000     05  PRICER-OPTION-SW               PIC X(01).                04500000
045100         88  ALL-TABLES-PASSED          VALUE 'A'.                04510000
045200         88  PROV-RECORD-PASSED         VALUE 'P'.                04520000
045300     05  PPS-VERSIONS.                                            04530000
045400         10  PPDRV-VERSION              PIC X(05).                04540000
045500                                                                  04550000
045600**************************************************************    04560000
045700*      PROVIDER SPECIFIC RECORD                              *    04570000
045800**************************************************************    04580000
045900 01  PROV-RECORD.                                                 04590000
046000     05  PROV-REC1                  PIC X(80).                    04600000
046100     05  PROV-REC2                  PIC X(80).                    04610000
046200     05  PROV-REC3                  PIC X(80).                    04620000
046300                                                                  04630000
046400**************************************************************    04640000
046500*      METROPOLITAN STATISTICAL AREA TABLE                   *    04650000
046600**************************************************************    04660000
046700*01  MSA-WI-TABLE.                                                04670000
046800*    05  M-MSA-DATA    OCCURS 0 TO 4000 TIMES                     04680000
046900*                      DEPENDING ON MSA-CNT                       04690000
047000*                      ASCENDING KEY IS MSAX-MSA                  04700000
047100*                      INDEXED BY MU1 MU2.                        04710000
047200 01  MSA-WI-TABLE.                                                04720000
047300     05  M-MSA-DATA    OCCURS 4000 TIMES                          04730000
047400                       INDEXED BY MU1 MU2.                        04740000
047500         10  MSAX-MSA                        PIC X(4).            04750000
047600         10  MSAX-EFF-DATE                   PIC X(08).           04760000
047700         10  MSAX-WAGE-INDEX                 PIC S9(02)V9(04).    04770000
047800                                                                  04780000
047900**************************************************************    04790000
048000*      CORE BASED STATISTICAL AREA TABLE                     *    04800000
048100**************************************************************    04810000
048200*01  CBSA-WI-TABLE.                                               04820000
048300*    05  M-CBSA-DATA   OCCURS 0 TO 6000 TIMES                     04830000
048400*                      DEPENDING ON CBSA-CNT                      04840000
048500*                      ASCENDING KEY IS CBSAX-CBSA                04850000
048600*                      INDEXED BY MU3 MU4.                        04860000
048700 01  CBSA-WI-TABLE.                                               04870000
048800     05  M-CBSA-DATA   OCCURS 7000 TIMES                          04880000
048900                       INDEXED BY MU3 MU4.                        04890000
049000         10  CBSAX-CBSA                      PIC X(5).            04900000
049100         10  CBSAX-EFF-DATE                  PIC X(08).           04910000
049200         10  CBSAX-WAGE-INDEX                PIC S9(02)V9(04).    04920000
049300                                                                  04930000
049400 PROCEDURE DIVISION  USING BILL-NEW-DATA                          04940000
049500                           PPS-DATA-ALL                           04950000
049600                           PRICER-OPT-VERS-SW                     04960000
049700                           PROV-RECORD                            04970000
049800                           MSA-WI-TABLE                           04980000
049900                           CBSA-WI-TABLE.                         04990000
050000                                                                  05000000
050100******************************************************************05010000
050200*    PROCESSING:                                                  05020000
050300*        A. THIS MODULE WILL CALL THE IRCAL MODULES.              05030000
050400*        B. THIS MODULE WILL LOAD ALL TABLES THE FIRST TIME THIS  05040000
050500*           SUBROUTINE IS CALLED.                                 05050000
050600*        C. THE PROV-RECORD AND WAGE-INDEX-RECORD ASSOCIATED WITH 05060000
050700*           EACH BILL WILL BE PASSED TO THE IRCAL PROGRAMS.       05070000
050800******************************************************************05080000
050900     INITIALIZE PPS-DATA-ALL.                                     05090000
051000     INITIALIZE PROV-NEW-HOLD.                                    05100000
051010     INITIALIZE WAGE-NEW-INDEX-RECORD-CBSA.                       05101000
051020     MOVE DRV-VERSION TO PPDRV-VERSION.                           05102000
051030     MOVE PROV-RECORD TO PROV-NEW-HOLD.                           05103000
051040                                                                  05104000
051050******************************************************************05105000
051060***     RTC = 98  --  THIS IS A BILL OLDER THAN 20020101       ***05106000
051070******************************************************************05107000
051080                                                                  05108000
051090     IF B-DISCHARGE-DATE > 20011231                               05109000
051100        CONTINUE                                                  05110000
051200     ELSE                                                         05120000
051300         MOVE 98 TO PPS-RTC                                       05130000
051400         GOBACK.                                                  05140000
051500                                                                  05150000
051600******************************************************************05160000
051700***  GET THE WAGE-INDEX                                           05170000
051800******************************************************************05180000
051900                                                                  05190000
052000     SET MU1 MU3 TO 1.                                            05200000
052100     IF B-DISCHARGE-DATE > 20050930                               05210000
052200        PERFORM 0550-GET-CBSA THRU 0550-EXIT                      05220000
052300     ELSE                                                         05230000
052400        PERFORM 0500-GET-MSA THRU 0500-EXIT.                      05240000
052500                                                                  05250000
052600***     RTC = 60  --  WAGE-INDEX NOT FOUND                        05260000
052700     IF PPS-RTC = 60                                              05270000
052800          GOBACK.                                                 05280000
052900                                                                  05290000
053000******************************************************************05300000
053100**          THE NEXT LOGIC WILL PROCESS THE PROPER IRCAL MODULE   05310000
053200**          BASED ON THE DISCHARGE DATE.                          05320000
053300******************************************************************05330000
053400*                ADD LOGIC EVERY YEAR FOR NEW MODULE              05340000
053500                                                                  05350000
053600     IF (B-DISCHARGE-DATE > 20190930 AND                          05360000
053700         B-DISCHARGE-DATE < 20201001)                             05370000
053800         CALL  IRCAL201 USING BILL-NEW-DATA                       05380000
053900                              PPS-DATA-ALL                        05390000
054000                              PRICER-OPT-VERS-SW                  05400000
054100                              PROV-NEW-HOLD                       05410000
054200                              WAGE-NEW-INDEX-RECORD-CBSA.         05420000
054300                                                                  05430000
054400     IF (B-DISCHARGE-DATE > 20180930 AND                          05440000
054500         B-DISCHARGE-DATE < 20191001)                             05450000
054600         CALL  IRCAL190 USING BILL-NEW-DATA                       05460000
054700                              PPS-DATA-ALL                        05470000
054701                              PRICER-OPT-VERS-SW                  05470100
054702                              PROV-NEW-HOLD                       05470200
054703                              WAGE-NEW-INDEX-RECORD-CBSA.         05470300
054704                                                                  05470400
054705     IF (B-DISCHARGE-DATE > 20170930 AND                          05470500
054706         B-DISCHARGE-DATE < 20181001)                             05470600
054707         CALL  IRCAL180 USING BILL-NEW-DATA                       05470700
054708                              PPS-DATA-ALL                        05470800
054709                              PRICER-OPT-VERS-SW                  05470900
054710                              PROV-NEW-HOLD                       05471000
054711                              WAGE-NEW-INDEX-RECORD-CBSA.         05471100
054712                                                                  05471200
054713     IF (B-DISCHARGE-DATE > 20160930 AND                          05471300
054714         B-DISCHARGE-DATE < 20171001)                             05471400
054715         CALL  IRCAL170 USING BILL-NEW-DATA                       05471500
054716                              PPS-DATA-ALL                        05471600
054717                              PRICER-OPT-VERS-SW                  05471700
054718                              PROV-NEW-HOLD                       05471800
054719                              WAGE-NEW-INDEX-RECORD-CBSA.         05471900
054720                                                                  05472000
054721     IF (B-DISCHARGE-DATE > 20150930 AND                          05472100
054722         B-DISCHARGE-DATE < 20161001)                             05472200
054723         CALL  IRCAL160 USING BILL-NEW-DATA                       05472300
054724                              PPS-DATA-ALL                        05472400
054725                              PRICER-OPT-VERS-SW                  05472500
054726                              PROV-NEW-HOLD                       05472600
054727                              WAGE-NEW-INDEX-RECORD-CBSA.         05472700
054728                                                                  05472800
054729     IF (B-DISCHARGE-DATE > 20140930 AND                          05472900
054730         B-DISCHARGE-DATE < 20151001)                             05473000
054731         CALL  IRCAL150 USING BILL-NEW-DATA                       05473100
054732                              PPS-DATA-ALL                        05473200
054733                              PRICER-OPT-VERS-SW                  05473300
054734                              PROV-NEW-HOLD                       05473400
054735                              WAGE-NEW-INDEX-RECORD-CBSA.         05473500
054736                                                                  05473600
054737     IF (B-DISCHARGE-DATE > 20130930 AND                          05473700
054738         B-DISCHARGE-DATE < 20141001)                             05473800
054739         CALL  IRCAL140 USING BILL-NEW-DATA                       05473900
054740                              PPS-DATA-ALL                        05474000
054741                              PRICER-OPT-VERS-SW                  05474100
054742                              PROV-NEW-HOLD                       05474200
054743                              WAGE-NEW-INDEX-RECORD-CBSA.         05474300
054744                                                                  05474400
054745     IF (B-DISCHARGE-DATE > 20120930 AND                          05474500
054746         B-DISCHARGE-DATE < 20131001)                             05474600
054747         CALL  IRCAL130 USING BILL-NEW-DATA                       05474700
054748                              PPS-DATA-ALL                        05474800
054749                              PRICER-OPT-VERS-SW                  05474900
054750                              PROV-NEW-HOLD                       05475000
054751                              WAGE-NEW-INDEX-RECORD-CBSA.         05475100
054752                                                                  05475200
054753     IF (B-DISCHARGE-DATE > 20110930 AND                          05475300
054754         B-DISCHARGE-DATE < 20121001)                             05475400
054755         CALL  IRCAL120 USING BILL-NEW-DATA                       05475500
054756                              PPS-DATA-ALL                        05475600
054757                              PRICER-OPT-VERS-SW                  05475700
054758                              PROV-NEW-HOLD                       05475800
054759                              WAGE-NEW-INDEX-RECORD-CBSA.         05475900
054760                                                                  05476000
054761     IF (B-DISCHARGE-DATE > 20100930 AND                          05476100
054762         B-DISCHARGE-DATE < 20111001)                             05476200
054763         CALL  IRCAL110 USING BILL-NEW-DATA                       05476300
054764                              PPS-DATA-ALL                        05476400
054765                              PRICER-OPT-VERS-SW                  05476500
054766                              PROV-NEW-HOLD                       05476600
054767                              WAGE-NEW-INDEX-RECORD-CBSA.         05476700
054768                                                                  05476800
054769     IF (B-DISCHARGE-DATE > 20090930 AND                          05476900
054770         B-DISCHARGE-DATE < 20101001)                             05477000
054771         CALL  IRCAL100 USING BILL-NEW-DATA                       05477100
054772                              PPS-DATA-ALL                        05477200
054773                              PRICER-OPT-VERS-SW                  05477300
054774                              PROV-NEW-HOLD                       05477400
054775                              WAGE-NEW-INDEX-RECORD-CBSA.         05477500
054776                                                                  05477600
054777     IF (B-DISCHARGE-DATE > 20080930 AND                          05477700
054778         B-DISCHARGE-DATE < 20091001)                             05477800
054779         CALL  IRCAL090 USING BILL-NEW-DATA                       05477900
054780                              PPS-DATA-ALL                        05478000
054781                              PRICER-OPT-VERS-SW                  05478100
054782                              PROV-NEW-HOLD                       05478200
054783                              WAGE-NEW-INDEX-RECORD-CBSA.         05478300
054784                                                                  05478400
054785     IF (B-DISCHARGE-DATE > 20070930 AND                          05478500
054786         B-DISCHARGE-DATE < 20081001)                             05478600
054787         CALL  IRCAL080 USING BILL-NEW-DATA                       05478700
054788                              PPS-DATA-ALL                        05478800
054789                              PRICER-OPT-VERS-SW                  05478900
054790                              PROV-NEW-HOLD                       05479000
054791                              WAGE-NEW-INDEX-RECORD-CBSA.         05479100
054792                                                                  05479200
054793     IF (B-DISCHARGE-DATE > 20060930 AND                          05479300
054794         B-DISCHARGE-DATE < 20071001)                             05479400
054795         CALL  IRCAL070 USING BILL-NEW-DATA                       05479500
054796                              PPS-DATA-ALL                        05479600
054797                              PRICER-OPT-VERS-SW                  05479700
054798                              PROV-NEW-HOLD                       05479800
054799                              WAGE-NEW-INDEX-RECORD-CBSA.         05479900
054800                                                                  05480000
054900     IF (B-DISCHARGE-DATE > 20050930 AND                          05490000
055000         B-DISCHARGE-DATE < 20061001)                             05500000
055100         CALL  IRCAL064 USING BILL-NEW-DATA                       05510000
055200                              PPS-DATA-ALL                        05520000
055300                              PRICER-OPT-VERS-SW                  05530000
055400                              PROV-NEW-HOLD                       05540000
055500                              WAGE-NEW-INDEX-RECORD-CBSA.         05550000
055600                                                                  05560000
055700     IF (B-DISCHARGE-DATE > 20040930 AND                          05570000
055800         B-DISCHARGE-DATE < 20051001)                             05580000
055900         CALL  IRCAL051 USING BILL-NEW-DATA                       05590000
056000                              PPS-DATA-ALL                        05600000
056100                              PRICER-OPT-VERS-SW                  05610000
056200                              PROV-NEW-HOLD                       05620000
056300                              WAGE-NEW-INDEX-RECORD.              05630000
056400                                                                  05640000
056500     IF (B-DISCHARGE-DATE > 20030930 AND                          05650000
056600         B-DISCHARGE-DATE < 20041001)                             05660000
056700         CALL  IRCAL041 USING BILL-NEW-DATA                       05670000
056800                              PPS-DATA-ALL                        05680000
056900                              PRICER-OPT-VERS-SW                  05690000
057000                              PROV-NEW-HOLD                       05700000
057100                              WAGE-NEW-INDEX-RECORD.              05710000
057200                                                                  05720000
057300     IF (B-DISCHARGE-DATE > 20020930 AND                          05730000
057400         B-DISCHARGE-DATE < 20031001)                             05740000
057500         CALL  IRCAL031 USING BILL-NEW-DATA                       05750000
057600                              PPS-DATA-ALL                        05760000
057700                              PRICER-OPT-VERS-SW                  05770000
057800                              PROV-NEW-HOLD                       05780000
057900                              WAGE-NEW-INDEX-RECORD.              05790000
058000                                                                  05800000
058100     IF (B-DISCHARGE-DATE > 20011231 AND                          05810000
058200         B-DISCHARGE-DATE < 20021001)                             05820000
058300         CALL  IRCAL021 USING BILL-NEW-DATA                       05830000
058400                              PPS-DATA-ALL                        05840000
058500                              PRICER-OPT-VERS-SW                  05850000
058600                              PROV-NEW-HOLD                       05860000
058700                              WAGE-NEW-INDEX-RECORD.              05870000
058800         GOBACK.                                                  05880000
058900******************************************************************05890000
059000                                                                  05900000
059100 0500-GET-MSA.                                                    05910000
059200                                                                  05920000
059300     MOVE P-NEW-GEO-LOC-MSA9 TO HOLD-PROV-MSA.                    05930000
059400                                                                  05940000
059500     SEARCH M-MSA-DATA VARYING MU1                                05950000
059600       AT END                                                     05960000
059700          MOVE 60 TO PPS-RTC                                      05970000
059800          GO TO 0500-EXIT                                         05980000
059900       WHEN MSAX-MSA (MU1) = HOLD-PROV-MSA                        05990000
060000          SET MU2 TO MU1.                                         06000000
060100                                                                  06010000
060200       PERFORM 0600-N-GET-WAGE-INDX                               06020000
060300         THRU 0600-N-EXIT VARYING MU2                             06030000
060400           FROM MU1 BY 1 UNTIL                                    06040000
060500            MSAX-MSA (MU2) NOT = HOLD-PROV-MSA.                   06050000
060600                                                                  06060000
060700 0500-EXIT.                                                       06070000
060800      EXIT.                                                       06080000
060900                                                                  06090000
061000 0550-GET-CBSA.                                                   06100000
061100                                                                  06110000
061200      IF P-NEW-CBSA-SPEC-PAY-IND = '1'                            06120000
061300         MOVE P-NEW-CBSA-WAGE-INDEX TO                            06130000
061400              W-NEW-INDEX-RECORD-C                                06140000
061500         MOVE P-NEW-GEO-LOC-CBSA9 TO W-NEW-CBSA                   06150000
061600         MOVE 00 TO PPS-RTC                                       06160000
061700         GO TO 0550-EXIT.                                         06170000
061800                                                                  06180000
061900      MOVE P-NEW-GEO-LOC-CBSA9 TO HOLD-PROV-CBSA.                 06190000
062000                                                                  06200000
062100      SEARCH M-CBSA-DATA VARYING MU3                              06210000
062200        AT END                                                    06220000
062300           MOVE 60 TO PPS-RTC                                     06230000
062400           GO TO 0550-EXIT                                        06240000
062500        WHEN CBSAX-CBSA (MU3) = HOLD-PROV-CBSA                    06250000
062600           SET MU4 TO MU3.                                        06260000
062700                                                                  06270000
062800      PERFORM 0650-N-GET-WAGE-INDX                                06280000
062900        THRU 0650-N-EXIT VARYING MU4                              06290000
063000          FROM MU3 BY 1 UNTIL                                     06300000
063100           CBSAX-CBSA (MU4) NOT = HOLD-PROV-CBSA.                 06310000
063200                                                                  06320000
063300 0550-EXIT.                                                       06330000
063400      EXIT.                                                       06340000
063500                                                                  06350000
063600 0600-N-GET-WAGE-INDX.                                            06360000
063700                                                                  06370000
063800     IF  B-DISCHARGE-DATE NOT < MSAX-EFF-DATE (MU2)               06380000
063900         MOVE MSAX-MSA (MU2)        TO W-NEW-MSA                  06390000
064000         MOVE MSAX-EFF-DATE (MU2)   TO W-NEW-EFF-DATE             06400000
064100         MOVE MSAX-WAGE-INDEX (MU2) TO W-NEW-INDEX-RECORD.        06410000
064200                                                                  06420000
064300 0600-N-EXIT.                                                     06430000
064400     EXIT.                                                        06440000
064500                                                                  06450000
064600 0650-N-GET-WAGE-INDX.                                            06460000
064700                                                                  06470000
064800     IF  B-DISCHARGE-DATE NOT < CBSAX-EFF-DATE (MU4)              06480000
064900         MOVE CBSAX-CBSA (MU4)       TO W-NEW-CBSA                06490000
065000         MOVE CBSAX-EFF-DATE (MU4)   TO W-NEW-EFF-DATE-C          06500000
065100         MOVE CBSAX-WAGE-INDEX (MU4) TO W-NEW-INDEX-RECORD-C.     06510000
065200                                                                  06520000
065300 0650-N-EXIT.                                                     06530000
065400     EXIT.                                                        06540000
065500***************************************************************   06550000
065600******       L A S T   S O U R C E   S T A T E M E N T    *****   06560000
065700***************************************************************   06570000
