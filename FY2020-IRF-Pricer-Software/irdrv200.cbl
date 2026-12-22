000100 IDENTIFICATION DIVISION.
000200 PROGRAM-ID. IRDRV200.
000300*AUTHOR.     PBG/DDS.
000400*      CENTERS FOR MEDICARE AND MEDICAID SERVICES
000500*REMARKS.  - CALLS THE IRCAL__ MODULES
000600*          - CONVERTED FOR CICS PROCESSING
000700*          - FINDS PROV RECORD AND WAGE-INDEX RECORD FOR
000800*             GIVEN BILL TO BE PASSED TO IRCAL__ MODULES.
000900 DATE-COMPILED.
001000****************************************************************
001010*                  *  *  *  *  *  *  *  *                      *
001100*   THIS SUBROUTINE IS FURNISHED BY THE CENTERS FOR MEDICARE   *
001200*   AND MEDICAID SERVICES.                                     *
001300*   IT IS TO BE USED AS AN AID IN IMPLEMENTING PROSPECTIVE     *
001400*   PAYMENT FOR INPATIENT REHABILITATION FACILITIES.           *
001500*   THE RESPONSIBILITY FOR INSTALLING, MODIFYING, TESTING,     *
001600*   MAINTAINING, AND VERIFYING THE ACCURACY OF THIS PROGRAM    *
001700*   IS THAT OF THE USER.                                       *
001800*                  *  *  *  *  *  *  *  *                      *
001900*   ONCE GROUPED THE PROSPECTIVE PAYMENT SUBROUTINE IS CALLED  *
002000*   TO CALCULATE THE TOTAL PAYMENT PRIOR TO DEDUCTIBLE,        *
002100*   CO-INSURANCE, AND CASES WHERE MEDICARE IS SECONDARY PAYOR. *
002200*   THE PROGRAM WILL:                                          *
002300*       1. FIND THE WAGE INDEX TO CALCULATE PPS.               *
002400*       2. EDIT THE BILL INFORMATION.                          *
002500*       3. PASS BACK RETURN CODES.                             *
002600*       4. CALCULATE WHEN APPLICABLE                           *
002700*          A. THE HOSPITAL SPECIFIC PART OF PAYMENT.           *
002800*          B. THE FEDERAL SPECIFIC PART OF PAYMENT.            *
002900*          C. THE OUTLIER PORTION.                             *
003000*          D. TOTAL PAYMENT (B + C + D  ABOVE).                *
003100*          E. DISPROPORTIONATE SHARE ADJUSTMENT                *
003200*                  *  *  *  *  *  *  *  *                      *
003300*   THIS SUBROUTINE CALCULATES THE PROVIDER SPECIFIC           *
003400*   ELEMENTS ON A PROVIDER BREAK, THEREFORE IT WILL RUN FASTER *
003500*   WHEN BILLS ARE BATCHED BY PROVIDER.                        *
003600*                  *  *  *  *  *  *  *  *                      *
003700*   CHANGE LOG:                                                *
003800*                                                              *
003900*   V20.0 - ADDED CALL TO IRCAL200                             *
004000*                                                              *
004100****************************************************************
004200 ENVIRONMENT DIVISION.
004300 CONFIGURATION SECTION.
004400 SOURCE-COMPUTER.            IBM-370.
004500 OBJECT-COMPUTER.            IBM-370.
004600 INPUT-OUTPUT  SECTION.
004700 FILE-CONTROL.
004800 DATA DIVISION.
004900 FILE SECTION.
005100
005200 WORKING-STORAGE SECTION.
005300 77  W-STORAGE-REF                  PIC X(48)  VALUE
005400     'I R D R I V E R - W O R K I N G   S T O R A G E'.
005500 01  DRV-VERSION                    PIC X(05) VALUE 'V20.0'.
005600 01  IRCAL021                       PIC X(08) VALUE 'IRCAL021'.
005700 01  IRCAL031                       PIC X(08) VALUE 'IRCAL031'.
005800 01  IRCAL041                       PIC X(08) VALUE 'IRCAL041'.
005900 01  IRCAL051                       PIC X(08) VALUE 'IRCAL051'.
006000 01  IRCAL064                       PIC X(08) VALUE 'IRCAL064'.
006100 01  IRCAL070                       PIC X(08) VALUE 'IRCAL070'.
006110 01  IRCAL080                       PIC X(08) VALUE 'IRCAL080'.
006120 01  IRCAL090                       PIC X(08) VALUE 'IRCAL090'.
006130 01  IRCAL100                       PIC X(08) VALUE 'IRCAL100'.
006140 01  IRCAL110                       PIC X(08) VALUE 'IRCAL110'.
006150 01  IRCAL120                       PIC X(08) VALUE 'IRCAL120'.
006160 01  IRCAL130                       PIC X(08) VALUE 'IRCAL130'.
006170 01  IRCAL140                       PIC X(08) VALUE 'IRCAL140'.
006180 01  IRCAL150                       PIC X(08) VALUE 'IRCAL150'.
006190 01  IRCAL160                       PIC X(08) VALUE 'IRCAL160'.
006191 01  IRCAL170                       PIC X(08) VALUE 'IRCAL170'.
006192 01  IRCAL180                       PIC X(08) VALUE 'IRCAL180'.
006193 01  IRCAL190                       PIC X(08) VALUE 'IRCAL190'.
006194 01  IRCAL200                       PIC X(08) VALUE 'IRCAL200'.
006200 01  TABLES-LOADED-SW               PIC 9(01)  VALUE 0.
006300 01  EOF-SW                         PIC 9(01)  VALUE 0.
006400 01  EOF-SW1                        PIC 9(01)  VALUE 0.
006500
006600 01  W-PROV-NEW-HOLD.
006700     02  W-PROV-NEWREC-HOLD1.
006800         05  W-P-NEW-NPI10.
006900             10  W-P-NEW-NPI8           PIC X(08).
007000             10  W-P-NEW-NPI-FILLER     PIC X(02).
007100         05  W-P-NEW-PROVIDER-OSCAR-NO.
007200             10  W-P-NEW-STATE          PIC X(02).
007300             10  FILLER                 PIC X(04).
007400         05  W-P-NEW-DATE-DATA.
007500             10  W-P-NEW-EFF-DATE.
007600                 15  W-P-NEW-EFF-DT-CC    PIC 9(02).
007700                 15  W-P-NEW-EFF-DT-YY    PIC 9(02).
007800                 15  W-P-NEW-EFF-DT-MM    PIC 9(02).
007900                 15  W-P-NEW-EFF-DT-DD    PIC 9(02).
008000             10  W-P-NEW-FY-BEGIN-DATE.
008100                 15  W-P-NEW-FY-BEG-DT-CC PIC 9(02).
008200                 15  W-P-NEW-FY-BEG-DT-YY PIC 9(02).
008300                 15  W-P-NEW-FY-BEG-DT-MM PIC 9(02).
008400                 15  W-P-NEW-FY-BEG-DT-DD PIC 9(02).
008500             10  W-P-NEW-REPORT-DATE.
008600                 15  W-P-NEW-REPORT-DT-CC PIC 9(02).
008700                 15  W-P-NEW-REPORT-DT-YY PIC 9(02).
008800                 15  W-P-NEW-REPORT-DT-MM PIC 9(02).
008900                 15  W-P-NEW-REPORT-DT-DD PIC 9(02).
009000             10  W-P-NEW-TERMINATION-DATE.
009100                 15  W-P-NEW-TERM-DT-CC   PIC 9(02).
009200                 15  W-P-NEW-TERM-DT-YY   PIC 9(02).
009300                 15  W-P-NEW-TERM-DT-MM   PIC 9(02).
009400                 15  W-P-NEW-TERM-DT-DD   PIC 9(02).
009500         05  W-P-NEW-WAIVER-CODE          PIC X(01).
009600             88  W-P-NEW-WAIVER-STATE       VALUE 'Y'.
009700         05  W-P-NEW-INTER-NO             PIC X(05).
009800         05  W-P-NEW-PROVIDER-TYPE        PIC X(02).
009900         05  W-P-NEW-CURRENT-CENSUS-DIV   PIC X(01).
010000         05  W-P-NEW-MSA-DATA.
010100             10  W-P-NEW-CHG-CODE-INDEX    PIC X.
010200             10  W-P-NEW-GEO-LOC-MSA        PIC X(04) JUST RIGHT.
010300             10  W-P-NEW-WAGE-INDEX-LOC-MSA PIC X(04) JUST RIGHT.
010400             10  W-P-NEW-STAND-AMT-LOC-MSA  PIC X(04) JUST RIGHT.
010500             10  W-P-NEW-STAND-AMT-LOC-MSA9
010600       REDEFINES W-P-NEW-STAND-AMT-LOC-MSA.
010700                 15  W-P-NEW-RURAL-1ST.
010800                     20  W-P-NEW-STAND-RURAL  PIC XX.
010900                 15  W-P-NEW-RURAL-2ND        PIC XX.
011000         05  W-P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.
011100         05  W-P-NEW-LUGAR               PIC X.
011200         05  W-P-NEW-TEMP-RELIEF-IND     PIC X.
011300         05  W-P-NEW-FED-PPS-BLEND-IND   PIC X.
011400         05  FILLER                      PIC X(05).
011500     02  W-PROV-NEWREC-HOLD2.
011600         05  W-P-NEW-VARIABLES.
011700             10  W-P-NEW-FAC-SPEC-RATE     PIC  X(07).
011800             10  W-P-NEW-COLA              PIC  X(04).
011900             10  W-P-NEW-INTERN-RATIO      PIC  X(05).
012000             10  W-P-NEW-BED-SIZE          PIC  X(05).
012100             10  W-P-NEW-CCR               PIC  X(04).
012200             10  W-P-NEW-CMI               PIC  X(05).
012300             10  W-P-NEW-SSI-RATIO         PIC  X(04).
012400             10  W-P-NEW-MEDICAID-RATIO    PIC  X(04).
012500             10  W-P-NEW-PPS-BLEND-YR-IND  PIC  X(01).
012600             10  W-P-NEW-PRUP-UPDTE-FACTOR PIC  9(01)V9(05).
012700             10  W-P-NEW-DSH-PERCENT       PIC  V9(04).
012800             10  W-P-NEW-FYE-DATE.
012900                 15  W-P-NEW-FYE-CC        PIC 99.
013000                 15  W-P-NEW-FYE-YY        PIC 99.
013100                 15  W-P-NEW-FYE-MM        PIC 99.
013200                 15  W-P-NEW-FYE-DD        PIC 99.
013300         05  W-P-NEW-CBSA-DATA.
013400             10  W-P-NEW-CBSA-SPEC-PAY-IND   PIC X.
013500             10  W-P-NEW-CBSA-HOSP-QUAL-IND  PIC X.
013600             10  W-P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.
013700             10  W-P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.
013800             10  W-P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.
013900             10  W-P-NEW-CBSA-STAND-AMT-LOC9
014000                 REDEFINES W-P-NEW-CBSA-STAND-AMT-LOC.
014100                 15  W-P-NEW-CBSA-RURAL-1ST.
014200                     20  W-P-NEW-CBSA-STAND-RURAL PIC 999.
014300                 15  W-P-NEW-CBSA-RURAL-2ND       PIC 99.
014400             10  W-P-NEW-CBSA-SPEC-WAGE-INDEX     PIC 9(02)V9(04).
014500     02  W-PROV-NEWREC-HOLD3.
014600         05  W-P-NEW-PASS-AMT-DATA.
014700             10  W-P-NEW-PASS-AMT-CAPITAL    PIC X(06).
014800             10  W-P-NEW-PASS-AMT-DIR-MED-ED PIC X(06).
014900             10  W-P-NEW-PASS-AMT-ORGAN-ACQ  PIC X(06).
015000             10  W-P-NEW-PASS-AMT-PLUS-MISC  PIC X(06).
015100         05  W-P-NEW-CAPI-DATA.
015200             15  W-P-NEW-CAPI-PPS-PAY-CODE   PIC X.
015300             15  W-P-NEW-CAPI-HOSP-SPEC-RATE PIC X(6).
015400             15  W-P-NEW-CAPI-OLD-HARM-RATE  PIC X(6).
015500             15  W-P-NEW-CAPI-NEW-HARM-RATIO PIC X(5).
015600             15  W-P-NEW-CAPI-CSTCHG-RATIO   PIC X(04).
015700             15  W-P-NEW-CAPI-NEW-HOSP       PIC X.
015800             15  W-P-NEW-CAPI-IME            PIC X(05).
015900             15  W-P-NEW-CAPI-EXCEPTIONS     PIC X(6).
015910             15  W-P-VAL-BASED-PURCH-SCORE   PIC 9V999.
016000         05  FILLER                          PIC X(18).
016100
016200 01  PROV-STAT.
016300     02  PROV-STAT1                          PIC X.
016400     02  PROV-STAT2                          PIC X.
016500
016600 01  CBSAX-STAT.
016700     02  CBSAX-STAT1                         PIC X.
016800     02  CBSAX-STAT2                         PIC X.
016900
017000 01  MSAX-STAT.
017100     02  MSAX-STAT1                          PIC X.
017200     02  MSAX-STAT2                          PIC X.
017300
017400 01  HOLD-PROV-MSA.
017500     10  H-MSA-PROV-BLANK                    PIC X(2).
017600     10  H-MSA-PROV-STATE.
017700         15  FILLER                          PIC X.
017800         15  HOLD-LAST-MSA-POS               PIC X.
017900
018000 01  HOLD-PROV-CBSA.
018100     10  H-CBSA-PROV-BLANK                   PIC X(3).
018200     10  H-CBSA-PROV-STATE.
018300         15  FILLER                          PIC X.
018400         15  HOLD-LAST-CBSA-POS              PIC X.
018500
018600 01  WORK-COUNTERS.
018700     05  CBSA-CNT                            PIC 9(5) VALUE ZERO.
018800     05  MSA-CNT                             PIC 9(5) VALUE ZERO.
018900     05  PROV-CNT                            PIC 9(5) VALUE ZERO.
019000***************************************************************
019100*    THE PROVIDER SPECIFIC INFORMATION TABLE IS INITIALLY     *
019200*    SET TO OCCUR 2400 TIMES. THIS NUMBER SHOULD BE ADJUSTED  *
019300*    BY THE USER TO REFLECT THE NUMBER OF PROVIDER RECORDS    *
019400*    PLUS EXPANSION. EACH ENTRY COSTS 240 BYTES OF MEMORY.    *
019500*    THIS FILE MUST BE IN PROVIDER NUMBER, EFFECTIVE-DATE     *
019600*    SEQUENCE.                                                *
019700***************************************************************
019800*01  PROV-TABLE.
019900*    05  PROV-ENTRIES       OCCURS 0 TO 2400 TIMES
020000*                           DEPENDING ON PROV-CNT
020100*                           ASCENDING KEY IS PROV-NO
020200*                           INDEXED BY PX1.
020300 01  PROV-TABLE.
020400     05  PROV-ENTRIES       OCCURS 2400 TIMES
020500                            INDEXED BY PX1.
020600         10  PROV-DATA1.
020700             15  PROV-NPI10.
020800                 20  PROV-NPI8               PIC X(08).
020900                 20  PROV-NPI-FILLER         PIC X(02).
021000             15  PROV-NO                     PIC X(06).
021100             15  PROV-EFF-DATE               PIC X(08).
021200             15  FILLER                      PIC X(56).
021300 01  PROV-DATA-2.
021400     05  PROV-ENTRIES2      OCCURS 2400 TIMES
021500                            INDEXED BY PD2.
021600         10  PROV-DATA2                      PIC X(80).
021700 01  PROV-DATA-3.
021800     05  PROV-ENTRIES3      OCCURS 2400 TIMES
021900                            INDEXED BY PD3.
022000         10  PROV-DATA3                      PIC X(80).
022100
022200***************************************************************
022300*      THIS IS THE WAGE-INDEX RECORD THAT WILL BE PASSED TO   *
022400*      THE IRCAL___ PROGRAM FOR PROCESSING MSA'S              *
022500***************************************************************
022600 01  WAGE-NEW-INDEX-RECORD.
022700     05  W-NEW-MSA                           PIC 9(4).
022800     05  W-NEW-EFF-DATE.
022900          10  W-NEW-EFF-DATE-CC              PIC 9(2).
023000          10  W-NEW-EFF-DATE-YMD.
023100              15  W-NEW-EFF-DATE-YY          PIC 9(2).
023200              15  W-NEW-EFF-DATE-MM          PIC 9(2).
023300              15  W-NEW-EFF-DATE-DD          PIC 9(2).
023400     05  W-NEW-INDEX-RECORD                  PIC S9(02)V9(04).
023500
023600***************************************************************
023700*      THIS IS THE WAGE-INDEX RECORD THAT WILL BE PASSED TO   *
023800*      THE IRCAL___ PROGRAM FOR PROCESSING CBSA'S             *
023900***************************************************************
024000 01  WAGE-NEW-INDEX-RECORD-CBSA.
024100     05  W-NEW-CBSA                          PIC 9(5).
024200     05  W-NEW-EFF-DATE-C.
024300          10  W-NEW-EFF-DATE-CC-C            PIC 9(2).
024400          10  W-NEW-EFF-DATE-YMD-C.
024500              15  W-NEW-EFF-DATE-YY-C        PIC 9(2).
024600              15  W-NEW-EFF-DATE-MM-C        PIC 9(2).
024700              15  W-NEW-EFF-DATE-DD-C        PIC 9(2).
024800     05  W-NEW-INDEX-RECORD-C                PIC S9(02)V9(04).
024900
025000**************************************************************
025100*      THIS IS THE PROV-RECORD THAT WILL BE PASSED TO        *
025200*      THE IRCAL___ PROGRAM                                  *
025300**************************************************************
025400 01  PROV-NEW-HOLD.
025500     02  PROV-NEWREC-HOLD1.
025600         05  P-NEW-NPI10.
025700             10  P-NEW-NPI8                 PIC X(08).
025800             10  P-NEW-NPI-FILLER           PIC X(02).
025900         05  P-NEW-PROVIDER-NO.
026000             10  P-NEW-STATE                PIC 9(02).
026100             10  FILLER                     PIC X(04).
026200         05  P-NEW-DATE-DATA.
026300             10  P-NEW-EFF-DATE.
026400                 15  P-NEW-EFF-DT-CC        PIC 9(02).
026500                 15  P-NEW-EFF-DT-YY        PIC 9(02).
026600                 15  P-NEW-EFF-DT-MM        PIC 9(02).
026700                 15  P-NEW-EFF-DT-DD        PIC 9(02).
026800             10  P-NEW-FY-BEGIN-DATE.
026900                 15  P-NEW-FY-BEG-DT-CC     PIC 9(02).
027000                 15  P-NEW-FY-BEG-DT-YY     PIC 9(02).
027100                 15  P-NEW-FY-BEG-DT-MM     PIC 9(02).
027200                 15  P-NEW-FY-BEG-DT-DD     PIC 9(02).
027300             10  P-NEW-REPORT-DATE.
027400                 15  P-NEW-REPORT-DT-CC     PIC 9(02).
027500                 15  P-NEW-REPORT-DT-YY     PIC 9(02).
027600                 15  P-NEW-REPORT-DT-MM     PIC 9(02).
027700                 15  P-NEW-REPORT-DT-DD     PIC 9(02).
027800             10  P-NEW-TERMINATION-DATE.
027900                 15  P-NEW-TERM-DT-CC       PIC 9(02).
028000                 15  P-NEW-TERM-DT-YY       PIC 9(02).
028100                 15  P-NEW-TERM-DT-MM       PIC 9(02).
028200                 15  P-NEW-TERM-DT-DD       PIC 9(02).
028300         05  P-NEW-WAIVER-CODE              PIC X(01).
028400             88  P-NEW-WAIVER-STATE       VALUE 'Y'.
028500         05  P-NEW-INTER-NO                 PIC 9(05).
028600         05  P-NEW-PROVIDER-TYPE            PIC X(02).
028700         05  P-NEW-CURRENT-CENSUS-DIV       PIC 9(01).
028800         05  P-NEW-CURRENT-DIV   REDEFINES
028900                 P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).
029000         05  P-NEW-MSA-DATA.
029100             10  P-NEW-CHG-CODE-INDEX       PIC X.
029200             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT.
029300             10  P-NEW-GEO-LOC-MSA9   REDEFINES
029400                        P-NEW-GEO-LOC-MSAX  PIC 9(04).
029500             10  P-NEW-GEO-LOC-MSA-AST REDEFINES
029600                        P-NEW-GEO-LOC-MSA9.
029700                 15  P-NEW-GEO-MSA-1ST      PIC X.
029800                 15  P-NEW-GEO-MSA-2ND      PIC X.
029900                 15  P-NEW-GEO-MSA-3RD      PIC X.
030000                 15  P-NEW-GEO-MSA-4TH      PIC X.
030100             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT.
030200             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT.
030300             10  P-NEW-STAND-AMT-LOC-MSA9
030400                   REDEFINES P-NEW-STAND-AMT-LOC-MSA.
030500                 15  P-NEW-RURAL-1ST.
030600                     20  P-NEW-STAND-RURAL  PIC XX.
030700                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.
030800                 15  P-NEW-RURAL-2ND        PIC XX.
030900         05  P-NEW-SOL-COM-DEP-HOSP-YR      PIC XX.
031000                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.
031100                 88  P-NEW-SCH-YR82       VALUE   '82'.
031200                 88  P-NEW-SCH-YR87       VALUE   '87'.
031300         05  P-NEW-LUGAR                    PIC X.
031400         05  P-NEW-TEMP-RELIEF-IND          PIC X.
031500         05  P-NEW-FED-PPS-BLEND-IND        PIC X.
031600         05  FILLER                         PIC X(05).
031700     02  PROV-NEWREC-HOLD2.
031800         05  P-NEW-VARIABLES.
031900             10  P-NEW-FAC-SPEC-RATE        PIC  9(05)V9(02).
032000             10  P-NEW-COLA                 PIC  9(01)V9(03).
032100             10  P-NEW-INTERN-RATIO         PIC  9(01)V9(04).
032200             10  P-NEW-BED-SIZE             PIC  9(05).
032300             10  P-NEW-CCR                  PIC  9(01)V9(03).
032400             10  P-NEW-CMI                  PIC  9(01)V9(04).
032500             10  P-NEW-SSI-RATIO            PIC  V9(04).
032600             10  P-NEW-MEDICAID-RATIO       PIC  V9(04).
032700             10  P-NEW-PPS-BLEND-YR-IND     PIC  X(01).
032800             10  P-NEW-PRUP-UPDTE-FACTOR    PIC  9(01)V9(05).
032900             10  P-NEW-DSH-PERCENT          PIC  V9(04).
033000             10  P-NEW-FYE-DATE.
033100                 15  P-NEW-FYE-CC           PIC 99.
033200                 15  P-NEW-FYE-YY           PIC 99.
033300                 15  P-NEW-FYE-MM           PIC 99.
033400                 15  P-NEW-FYE-DD           PIC 99.
033500         05  P-NEW-CBSA-DATA.
033600             10  P-NEW-CBSA-SPEC-PAY-IND    PIC X.
033700             10  P-NEW-CBSA-HOSP-QUAL-IND   PIC X.
033800             10  P-NEW-CBSA-GEO-LOC       PIC X(05) JUST RIGHT.
033900             10  P-NEW-GEO-LOC-CBSA9   REDEFINES
034000                        P-NEW-CBSA-GEO-LOC  PIC 9(05).
034100             10  P-NEW-CBSA-RECLASS-LOC   PIC X(05) JUST RIGHT.
034200             10  P-NEW-CBSA-STAND-AMT-LOC PIC X(05) JUST RIGHT.
034300             10  P-NEW-CBSA-STAND-AMT-LOC9
034400                 REDEFINES P-NEW-CBSA-STAND-AMT-LOC.
034500                 15  P-NEW-CBSA-RURAL-1ST.
034600                     20  P-NEW-CBSA-STAND-RURAL PIC 999.
034700                 15  P-NEW-CBSA-RURAL-2ND    PIC 99.
034800             10  P-NEW-CBSA-WAGE-INDEX       PIC 9(02)V9(04).
034900     02  PROV-NEWREC-HOLD3.
035000         05  P-NEW-PASS-AMT-DATA.
035100             10  P-NEW-PASS-AMT-CAPITAL     PIC 9(04)V99.
035200             10  P-NEW-PASS-AMT-DIR-MED-ED  PIC 9(04)V99.
035300             10  P-NEW-PASS-AMT-ORGAN-ACQ   PIC 9(04)V99.
035400             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.
035500         05  P-NEW-CAPI-DATA.
035600             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.
035700             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.
035800             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.
035900             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.
036000             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.
036100             15  P-NEW-CAPI-NEW-HOSP       PIC X.
036200             15  P-NEW-CAPI-IME            PIC 9V9999.
036300             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.
036400         05  FILLER                        PIC X(22).
036500
036600***************************************************************
036700 LINKAGE SECTION.
036800
036900**************************************************************
037000*      THIS IS THE BILL-RECORD THAT WILL BE PASSED TO        *
037100*      THE IRCAL___ PROGRAM                                  *
037200**************************************************************
037300 01  BILL-NEW-DATA.
037400     05  B-NPI10.
037500         10  B-NPI8                   PIC X(08).
037600         10  B-NPI-FILLER             PIC X(02).
037700     05  B-PROVIDER-NO                PIC X(06).
037800     05  B-PATIENT-STATUS             PIC X(02).
037900     05  B-CMG-CODE                   PIC X(05).
038000     05  B-LOS                        PIC 9(03).
038100     05  B-COVERED-DAYS               PIC 9(03).
038200     05  B-LTR-DAYS                   PIC 9(02).
038300     05  B-SPEC-PYMT-IND              PIC X(01).
038400     05  B-DISCHARGE-DATE.
038500         10  B-DISCHG-CC              PIC 9(02).
038600         10  B-DISCHG-YY              PIC 9(02).
038700         10  B-DISCHG-MM              PIC 9(02).
038800         10  B-DISCHG-DD              PIC 9(02).
038900     05  B-COVERED-CHARGES            PIC 9(07)V9(02).
039000     05  FILLER                       PIC X(11).
039100
039200 01  PPS-DATA-ALL.
039300     05  PPS-RTC                      PIC 9(02).
039400     05  PPS-DATA.
039500         10  PPS-MSA                  PIC X(04).
039600         10  PPS-WAGE-INDEX           PIC 9(02)V9(04).
039700         10  PPS-AVG-LOS              PIC 9(02).
039800         10  PPS-RELATIVE-WGT         PIC 9(01)V9(04).
039900         10  PPS-TOTAL-PAY-AMT        PIC 9(07)V9(02).
040000         10  PPS-FED-PAY-AMT          PIC 9(07)V9(02).
040100         10  PPS-FAC-SPEC-PAY-AMT     PIC 9(07)V9(02).
040200         10  PPS-OUTLIER-PAY-AMT      PIC 9(07)V9(02).
040300         10  PPS-LIP-PAY-AMT          PIC 9(07)V9(02).
040400         10  PPS-LIP-PCT              PIC 9(01)V9(04).
040500         10  PPS-LOS                  PIC 9(03).
040600         10  PPS-REG-DAYS-USED        PIC 9(03).
040700         10  PPS-LTR-DAYS-USED        PIC 9(03).
040800         10  PPS-TRANSFER-PCT         PIC 9(01)V9(04).
040900         10  PPS-FAC-SPEC-RT-PREBLEND PIC 9(05)V9(02).
041000         10  PPS-STANDARD-PAY-AMT     PIC 9(07)V9(02).
041100         10  PPS-FAC-COSTS            PIC 9(07)V9(02).
041200         10  PPS-OUTLIER-THRESHOLD    PIC 9(07)V9(02).
041300         10  PPS-CHG-OUTLIER-THRESHOLD PIC 9(07)V9(02).
041400         10  PPS-TOTAL-PENALTY-AMT    PIC 9(07)V9(02).
041500         10  PPS-FED-PENALTY-AMT      PIC 9(07)V9(02).
041600         10  PPS-LIP-PENALTY-AMT      PIC 9(07)V9(02).
041700         10  PPS-OUT-PENALTY-AMT      PIC 9(07)V9(02).
041800         10  PPS-SUBM-CMG-CODE        PIC X(05).
041900         10  PPS-CMG-CODE-REDEF REDEFINES PPS-SUBM-CMG-CODE.
042000             15  PPS-CMG-ALPHA        PIC X(01).
042100             15  PPS-CMG-NUMERIC.
042200                20  PPS-CMG-RIC       PIC X(02).
042300                20  FILLER            PIC X(02).
042400         10  PPS-PRICED-CMG-CODE      PIC X(05).
042500         10  PPS-CALC-VERS-CD         PIC X(05).
042600         10  PPS-CBSA                 PIC X(05).
042700         10  FILLER                   PIC X(08).
042800    05  PPS-OTHER-DATA.
042900         10  PPS-NAT-LABOR-PCT        PIC 9(01)V9(05).
043000         10  PPS-NAT-NONLABOR-PCT     PIC 9(01)V9(05).
043100         10  PPS-NAT-THRESHOLD-ADJ    PIC 9(05)V9(02).
043200         10  PPS-BDGT-NEUT-CONV-AMT   PIC 9(05)V9(02).
043300         10  PPS-FED-RATE-PCT         PIC 9(01)V9(04).
043400         10  PPS-FAC-RATE-PCT         PIC 9(01)V9(04).
043500         10  PPS-RURAL-ADJUSTMENT     PIC 9(01)V9(04).
043600         10  PPS-TEACH-PAY-AMT        PIC 9(07)V9(02).
043700         10  PPS-TEACH-PENALTY-AMT    PIC 9(07)V9(02).
043800         10  FILLER                   PIC X(02).
043900    05  PPS-PC-DATA.
044000         10  PPS-COT-IND              PIC X(01).
044100         10  FILLER                   PIC X(20).
044200
044300*****************************************************************
044400*            THESE ARE THE VERSIONS OF THE IRDRV050
044500*           PROGRAMS THAT WILL BE PASSED BACK----
044600*          ASSOCIATED WITH THE BILL BEING PROCESSED
044700*****************************************************************
044800
044900 01  PRICER-OPT-VERS-SW.
045000     05  PRICER-OPTION-SW               PIC X(01).
045100         88  ALL-TABLES-PASSED          VALUE 'A'.
045200         88  PROV-RECORD-PASSED         VALUE 'P'.
045300     05  PPS-VERSIONS.
045400         10  PPDRV-VERSION              PIC X(05).
045500
045600**************************************************************
045700*      PROVIDER SPECIFIC RECORD                              *
045800**************************************************************
045900 01  PROV-RECORD.
046000     05  PROV-REC1                  PIC X(80).
046100     05  PROV-REC2                  PIC X(80).
046200     05  PROV-REC3                  PIC X(80).
046300
046400**************************************************************
046500*      METROPOLITAN STATISTICAL AREA TABLE                   *
046600**************************************************************
046700*01  MSA-WI-TABLE.
046800*    05  M-MSA-DATA    OCCURS 0 TO 4000 TIMES
046900*                      DEPENDING ON MSA-CNT
047000*                      ASCENDING KEY IS MSAX-MSA
047100*                      INDEXED BY MU1 MU2.
047200 01  MSA-WI-TABLE.
047300     05  M-MSA-DATA    OCCURS 4000 TIMES
047400                       INDEXED BY MU1 MU2.
047500         10  MSAX-MSA                        PIC X(4).
047600         10  MSAX-EFF-DATE                   PIC X(08).
047700         10  MSAX-WAGE-INDEX                 PIC S9(02)V9(04).
047800
047900**************************************************************
048000*      CORE BASED STATISTICAL AREA TABLE                     *
048100**************************************************************
048200*01  CBSA-WI-TABLE.
048300*    05  M-CBSA-DATA   OCCURS 0 TO 6000 TIMES
048400*                      DEPENDING ON CBSA-CNT
048500*                      ASCENDING KEY IS CBSAX-CBSA
048600*                      INDEXED BY MU3 MU4.
048700 01  CBSA-WI-TABLE.
048800     05  M-CBSA-DATA   OCCURS 7000 TIMES
048900                       INDEXED BY MU3 MU4.
049000         10  CBSAX-CBSA                      PIC X(5).
049100         10  CBSAX-EFF-DATE                  PIC X(08).
049200         10  CBSAX-WAGE-INDEX                PIC S9(02)V9(04).
049300
049400 PROCEDURE DIVISION  USING BILL-NEW-DATA
049500                           PPS-DATA-ALL
049600                           PRICER-OPT-VERS-SW
049700                           PROV-RECORD
049800                           MSA-WI-TABLE
049900                           CBSA-WI-TABLE.
050000
050100******************************************************************
050200*    PROCESSING:
050300*        A. THIS MODULE WILL CALL THE IRCAL MODULES.
050400*        B. THIS MODULE WILL LOAD ALL TABLES THE FIRST TIME THIS
050500*           SUBROUTINE IS CALLED.
050600*        C. THE PROV-RECORD AND WAGE-INDEX-RECORD ASSOCIATED WITH
050700*           EACH BILL WILL BE PASSED TO THE IRCAL PROGRAMS.
050800******************************************************************
050900     INITIALIZE PPS-DATA-ALL.
051000     INITIALIZE PROV-NEW-HOLD.
051010     INITIALIZE WAGE-NEW-INDEX-RECORD-CBSA.
051100     MOVE DRV-VERSION TO PPDRV-VERSION.
051200     MOVE PROV-RECORD TO PROV-NEW-HOLD.
051300
051310******************************************************************
051400***     RTC = 98  --  THIS IS A BILL OLDER THAN 20020101       ***
051500******************************************************************
051510
051520     IF B-DISCHARGE-DATE > 20011231
051530        CONTINUE
051540     ELSE
051550         MOVE 98 TO PPS-RTC
051600         GOBACK.
052000
052100******************************************************************
052200***  GET THE WAGE-INDEX
052300******************************************************************
052400
052500     SET MU1 MU3 TO 1.
052600     IF B-DISCHARGE-DATE > 20050930
052700        PERFORM 0550-GET-CBSA THRU 0550-EXIT
052800     ELSE
052900        PERFORM 0500-GET-MSA THRU 0500-EXIT.
053000
053100***     RTC = 60  --  WAGE-INDEX NOT FOUND
053200     IF PPS-RTC = 60
053300          GOBACK.
053400
053600******************************************************************
053700**          THE NEXT LOGIC WILL PROCESS THE PROPER IRCAL MODULE
053800**          BASED ON THE DISCHARGE DATE.
053900******************************************************************
053910*                ADD LOGIC EVERY YEAR FOR NEW MODULE
054201
054220     IF (B-DISCHARGE-DATE > 20190930 AND
054230         B-DISCHARGE-DATE < 20201001)
054300         CALL  IRCAL200 USING BILL-NEW-DATA
054400                              PPS-DATA-ALL
054500                              PRICER-OPT-VERS-SW
054600                              PROV-NEW-HOLD
054700                              WAGE-NEW-INDEX-RECORD-CBSA.
054701
054702     IF (B-DISCHARGE-DATE > 20180930 AND
054703         B-DISCHARGE-DATE < 20191001)
054704         CALL  IRCAL190 USING BILL-NEW-DATA
054705                              PPS-DATA-ALL
054706                              PRICER-OPT-VERS-SW
054707                              PROV-NEW-HOLD
054708                              WAGE-NEW-INDEX-RECORD-CBSA.
054709
054710     IF (B-DISCHARGE-DATE > 20170930 AND
054711         B-DISCHARGE-DATE < 20181001)
054712         CALL  IRCAL180 USING BILL-NEW-DATA
054713                              PPS-DATA-ALL
054714                              PRICER-OPT-VERS-SW
054715                              PROV-NEW-HOLD
054716                              WAGE-NEW-INDEX-RECORD-CBSA.
054717
054718     IF (B-DISCHARGE-DATE > 20160930 AND
054719         B-DISCHARGE-DATE < 20171001)
054720         CALL  IRCAL170 USING BILL-NEW-DATA
054721                              PPS-DATA-ALL
054722                              PRICER-OPT-VERS-SW
054723                              PROV-NEW-HOLD
054724                              WAGE-NEW-INDEX-RECORD-CBSA.
054725
054726     IF (B-DISCHARGE-DATE > 20150930 AND
054727         B-DISCHARGE-DATE < 20161001)
054728         CALL  IRCAL160 USING BILL-NEW-DATA
054729                              PPS-DATA-ALL
054730                              PRICER-OPT-VERS-SW
054731                              PROV-NEW-HOLD
054732                              WAGE-NEW-INDEX-RECORD-CBSA.
054733
054734     IF (B-DISCHARGE-DATE > 20140930 AND
054735         B-DISCHARGE-DATE < 20151001)
054736         CALL  IRCAL150 USING BILL-NEW-DATA
054737                              PPS-DATA-ALL
054738                              PRICER-OPT-VERS-SW
054739                              PROV-NEW-HOLD
054740                              WAGE-NEW-INDEX-RECORD-CBSA.
054741
054742     IF (B-DISCHARGE-DATE > 20130930 AND
054743         B-DISCHARGE-DATE < 20141001)
054744         CALL  IRCAL140 USING BILL-NEW-DATA
054745                              PPS-DATA-ALL
054746                              PRICER-OPT-VERS-SW
054747                              PROV-NEW-HOLD
054748                              WAGE-NEW-INDEX-RECORD-CBSA.
054749
054750     IF (B-DISCHARGE-DATE > 20120930 AND
054751         B-DISCHARGE-DATE < 20131001)
054752         CALL  IRCAL130 USING BILL-NEW-DATA
054753                              PPS-DATA-ALL
054754                              PRICER-OPT-VERS-SW
054755                              PROV-NEW-HOLD
054756                              WAGE-NEW-INDEX-RECORD-CBSA.
054757
054758     IF (B-DISCHARGE-DATE > 20110930 AND
054759         B-DISCHARGE-DATE < 20121001)
054760         CALL  IRCAL120 USING BILL-NEW-DATA
054761                              PPS-DATA-ALL
054762                              PRICER-OPT-VERS-SW
054763                              PROV-NEW-HOLD
054764                              WAGE-NEW-INDEX-RECORD-CBSA.
054765
054766     IF (B-DISCHARGE-DATE > 20100930 AND
054767         B-DISCHARGE-DATE < 20111001)
054768         CALL  IRCAL110 USING BILL-NEW-DATA
054769                              PPS-DATA-ALL
054770                              PRICER-OPT-VERS-SW
054771                              PROV-NEW-HOLD
054772                              WAGE-NEW-INDEX-RECORD-CBSA.
054773
054774     IF (B-DISCHARGE-DATE > 20090930 AND
054775         B-DISCHARGE-DATE < 20101001)
054776         CALL  IRCAL100 USING BILL-NEW-DATA
054777                              PPS-DATA-ALL
054778                              PRICER-OPT-VERS-SW
054779                              PROV-NEW-HOLD
054780                              WAGE-NEW-INDEX-RECORD-CBSA.
054781
054782     IF (B-DISCHARGE-DATE > 20080930 AND
054783         B-DISCHARGE-DATE < 20091001)
054784         CALL  IRCAL090 USING BILL-NEW-DATA
054785                              PPS-DATA-ALL
054786                              PRICER-OPT-VERS-SW
054787                              PROV-NEW-HOLD
054788                              WAGE-NEW-INDEX-RECORD-CBSA.
054789
054790     IF (B-DISCHARGE-DATE > 20070930 AND
054791         B-DISCHARGE-DATE < 20081001)
054792         CALL  IRCAL080 USING BILL-NEW-DATA
054793                              PPS-DATA-ALL
054794                              PRICER-OPT-VERS-SW
054795                              PROV-NEW-HOLD
054796                              WAGE-NEW-INDEX-RECORD-CBSA.
054800
054810     IF (B-DISCHARGE-DATE > 20060930 AND
054820         B-DISCHARGE-DATE < 20071001)
054830         CALL  IRCAL070 USING BILL-NEW-DATA
054840                              PPS-DATA-ALL
054850                              PRICER-OPT-VERS-SW
054860                              PROV-NEW-HOLD
054870                              WAGE-NEW-INDEX-RECORD-CBSA.
054880
054900     IF (B-DISCHARGE-DATE > 20050930 AND
055000         B-DISCHARGE-DATE < 20061001)
055100         CALL  IRCAL064 USING BILL-NEW-DATA
055200                              PPS-DATA-ALL
055300                              PRICER-OPT-VERS-SW
055400                              PROV-NEW-HOLD
055500                              WAGE-NEW-INDEX-RECORD-CBSA.
055600
055700     IF (B-DISCHARGE-DATE > 20040930 AND
055800         B-DISCHARGE-DATE < 20051001)
055900         CALL  IRCAL051 USING BILL-NEW-DATA
056000                              PPS-DATA-ALL
056100                              PRICER-OPT-VERS-SW
056200                              PROV-NEW-HOLD
056300                              WAGE-NEW-INDEX-RECORD.
056400
056500     IF (B-DISCHARGE-DATE > 20030930 AND
056600         B-DISCHARGE-DATE < 20041001)
056700         CALL  IRCAL041 USING BILL-NEW-DATA
056800                              PPS-DATA-ALL
056900                              PRICER-OPT-VERS-SW
057000                              PROV-NEW-HOLD
057100                              WAGE-NEW-INDEX-RECORD.
057200
057300     IF (B-DISCHARGE-DATE > 20020930 AND
057400         B-DISCHARGE-DATE < 20031001)
057500         CALL  IRCAL031 USING BILL-NEW-DATA
057600                              PPS-DATA-ALL
057700                              PRICER-OPT-VERS-SW
057800                              PROV-NEW-HOLD
057900                              WAGE-NEW-INDEX-RECORD.
058000
058100     IF (B-DISCHARGE-DATE > 20011231 AND
058200         B-DISCHARGE-DATE < 20021001)
058300         CALL  IRCAL021 USING BILL-NEW-DATA
058400                              PPS-DATA-ALL
058500                              PRICER-OPT-VERS-SW
058600                              PROV-NEW-HOLD
058700                              WAGE-NEW-INDEX-RECORD.
058800         GOBACK.
058900******************************************************************
059000
059100 0500-GET-MSA.
059200
059300     MOVE P-NEW-GEO-LOC-MSA9 TO HOLD-PROV-MSA.
059400
059500     SEARCH M-MSA-DATA VARYING MU1
059600       AT END
059700          MOVE 60 TO PPS-RTC
059800          GO TO 0500-EXIT
059900       WHEN MSAX-MSA (MU1) = HOLD-PROV-MSA
060000          SET MU2 TO MU1.
060100
060200       PERFORM 0600-N-GET-WAGE-INDX
060300         THRU 0600-N-EXIT VARYING MU2
060400           FROM MU1 BY 1 UNTIL
060500            MSAX-MSA (MU2) NOT = HOLD-PROV-MSA.
060600
060700 0500-EXIT.
060800      EXIT.
060900
061000 0550-GET-CBSA.
061120
061200      IF P-NEW-CBSA-SPEC-PAY-IND = '1'
061300         MOVE P-NEW-CBSA-WAGE-INDEX TO
061400              W-NEW-INDEX-RECORD-C
061500         MOVE P-NEW-GEO-LOC-CBSA9 TO W-NEW-CBSA
061600         MOVE 00 TO PPS-RTC
061700         GO TO 0550-EXIT.
061800
061900      MOVE P-NEW-GEO-LOC-CBSA9 TO HOLD-PROV-CBSA.
062000
062100      SEARCH M-CBSA-DATA VARYING MU3
062200        AT END
062300           MOVE 60 TO PPS-RTC
062400           GO TO 0550-EXIT
062500        WHEN CBSAX-CBSA (MU3) = HOLD-PROV-CBSA
062600           SET MU4 TO MU3.
062700
062800      PERFORM 0650-N-GET-WAGE-INDX
062900        THRU 0650-N-EXIT VARYING MU4
063000          FROM MU3 BY 1 UNTIL
063100           CBSAX-CBSA (MU4) NOT = HOLD-PROV-CBSA.
063200
063300 0550-EXIT.
063400      EXIT.
063500
063600 0600-N-GET-WAGE-INDX.
063700
063800     IF  B-DISCHARGE-DATE NOT < MSAX-EFF-DATE (MU2)
063900         MOVE MSAX-MSA (MU2)        TO W-NEW-MSA
064000         MOVE MSAX-EFF-DATE (MU2)   TO W-NEW-EFF-DATE
064100         MOVE MSAX-WAGE-INDEX (MU2) TO W-NEW-INDEX-RECORD.
064200
064300 0600-N-EXIT.
064400     EXIT.
064500
064600 0650-N-GET-WAGE-INDX.
064700
064800     IF  B-DISCHARGE-DATE NOT < CBSAX-EFF-DATE (MU4)
064900         MOVE CBSAX-CBSA (MU4)       TO W-NEW-CBSA
065000         MOVE CBSAX-EFF-DATE (MU4)   TO W-NEW-EFF-DATE-C
065100         MOVE CBSAX-WAGE-INDEX (MU4) TO W-NEW-INDEX-RECORD-C.
065200
065300 0650-N-EXIT.
065400     EXIT.
065500***************************************************************
065600******       L A S T   S O U R C E   S T A T E M E N T    *****
065700***************************************************************
