000100 IDENTIFICATION DIVISION.
000200 PROGRAM-ID.    IRCAL170.
000300*AUTHOR.        PBG/DDS.
000400*REMARKS.       CMS.
000500
000600 DATE-COMPILED.
000700******************************************************************
000800* CHANGES FOR 2017 - EFFECTIVE 10/01/2016                        *
000900*                                                                *
001000* UPDATED CMG-TABLE                                              *
001100*                                                                *
001200* UPDATED RURAL-TO-URBAN PROVIDER LIST                           *
001300*                                                                *
001400* UPDATED 0100-INITIAL-ROUTINE                                   *
001500*                                                                *
001600*   MOVE .70900 TO PPS-NAT-LABOR-PCT.                            *
001700*   MOVE .29100 TO PPS-NAT-NONLABOR-PCT.                         *
001800*   MOVE  7984  TO PPS-NAT-THRESHOLD-ADJ.                        *
001900*   IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'                  *
002000*      MOVE 15708  TO PPS-BDGT-NEUT-CONV-AMT                     *
002100*   ELSE                                                         *
002200*      MOVE 15399  TO PPS-BDGT-NEUT-CONV-AMT                     *
002300*   END-IF.                                                      *
002400*                                                                *
002500* UPDATED 3000-CALC-PAYMENT                                      *
002600*   NO CHANGE TO LOW INCOME PATIENT (LIP) ADJ = 0.3177           *
002700*   NO CHANGE TO TEACHING ADJ = 1.10163                          *
002800*                                                                *
002900* UPDATED 3510-CHECK-RURAL-ADJ                                   *
003000*   CHECK FOR RURAL-TO-URBAN PROVIDER                            *
003100*                                                                *
003200******************************************************************
003300     EJECT
003400 ENVIRONMENT DIVISION.
003500 CONFIGURATION SECTION.
003600 SOURCE-COMPUTER.            IBM-370.
003700 OBJECT-COMPUTER.            IBM-370.
003800 INPUT-OUTPUT  SECTION.
003900 FILE-CONTROL.
004000
004100 DATA DIVISION.
004200 FILE SECTION.
004300
004400 WORKING-STORAGE SECTION.
004500 01  W-STORAGE-REF                  PIC X(46)  VALUE
004600     'IRCAL170      - W O R K I N G   S T O R A G E'.
004700 01  CAL-VERSION                    PIC X(05)  VALUE 'V17.0'.
004800     EJECT
004900 COPY R2UIRFS.
005000     EJECT
005100***************************************************************
005200*    LAYUP TABLE AREA FOR FY2017 CMGS                         *
005300***************************************************************
005400 01  CMG-TABLE.
005500     05  CMG-TABLE-DATA.
005600         10                      PIC X(32)   VALUE
005700           '01010799207117065110621508090908'.
005800         10                      PIC X(32)   VALUE
005900           '01021013009020082520787711121010'.
006000         10                      PIC X(32)   VALUE
006100           '01031183610540096420920411131212'.
006200         10                      PIC X(32)   VALUE
006300           '01041259811218102630979612121212'.
006400         10                      PIC X(32)   VALUE
006500           '01051457212976118711133114151414'.
006600         10                      PIC X(32)   VALUE
006700           '01061629614511132751267116161515'.
006800         10                      PIC X(32)   VALUE
006900           '01071818716195148151414217191717'.
007000         10                      PIC X(32)   VALUE
007100           '01082289320386186491780121222120'.
007200         10                      PIC X(32)   VALUE
007300           '01092058418329167681600519201819'.
007400         10                      PIC X(32)   VALUE
007500           '01102732024327222552124329272424'.
007600         10                      PIC X(32)   VALUE
007700           '02010775306341057150534308080807'.
007800         10                      PIC X(32)   VALUE
007900           '02021094508951080670754212100910'.
008000         10                      PIC X(32)   VALUE
008100           '02031217309955089730838811121111'.
008200         10                      PIC X(32)   VALUE
008300           '02041345511003099180927216131211'.
008400         10                      PIC X(32)   VALUE
008500           '02051622413269119591118114151413'.
008600         10                      PIC X(32)   VALUE
008700           '02061923915734141821325819181615'.
008800         10                      PIC X(32)   VALUE
008900           '02072528420678186371742431232019'.
009000         10                      PIC X(32)   VALUE
009100           '03011142409432085710800210111010'.
009200         10                      PIC X(32)   VALUE
009300           '03021406311610105510985013131212'.
009400         10                      PIC X(32)   VALUE
009500           '03031649013614123721155015151414'.
009600         10                      PIC X(32)   VALUE
009700           '03042133617614160071494421201716'.
009800         10                      PIC X(32)   VALUE
009900           '04010979908616079470721311111009'.
010000         10                      PIC X(32)   VALUE
010100           '04021405212357113961034414141413'.
010200         10                      PIC X(32)   VALUE
010300           '04032216519492179761631620212019'.
010400         10                      PIC X(32)   VALUE
010500           '04043870234033313872848946373431'.
010600         10                      PIC X(32)   VALUE
010700           '04053439530246278942531949332828'.
010800         10                      PIC X(32)   VALUE
010900           '05010852406715063950575109080708'.
011000         10                      PIC X(32)   VALUE
011100           '05021160009139087030782711111010'.
011200         10                      PIC X(32)   VALUE
011300           '05031455711469109210982214131312'.
011400         10                      PIC X(32)   VALUE
011500           '05041708713462128191152919161414'.
011600         10                      PIC X(32)   VALUE
011700           '05051960715447147091322920171716'.
011800         10                      PIC X(32)   VALUE
011900           '05062715121391203691832028242221'.
012000         10                      PIC X(32)   VALUE
012100           '06011035208205075770693910090909'.
012200         10                      PIC X(32)   VALUE
012300           '06021332210560097510893012121111'.
012400         10                      PIC X(32)   VALUE
012500           '06031641113008120121100114141313'.
012600         10                      PIC X(32)   VALUE
012700           '06042175217241159221458120181716'.
012800         10                      PIC X(32)   VALUE
012900           '07010999108136077670705210090909'.
013000         10                      PIC X(32)   VALUE
013100           '07021275910390099190900612121211'.
013200         10                      PIC X(32)   VALUE
013300           '07031538312527119581085815141413'.
013400         10                      PIC X(32)   VALUE
013500           '07041994316240155031407618181716'.
013600         10                      PIC X(32)   VALUE
013700           '08010798306443059580547608080707'.
013800         10                      PIC X(32)   VALUE
013900           '08021033308340077130708911100909'.
014000         10                      PIC X(32)   VALUE
014100           '08031382311156103170948213131212'.
014200         10                      PIC X(32)   VALUE
014300           '08041244510044092890853712121110'.
014400         10                      PIC X(32)   VALUE
014500           '08051480611949110511015715131212'.
014600         10                      PIC X(32)   VALUE
014700           '08061798714517134251233916161514'.
014800         10                      PIC X(32)   VALUE
014900           '09010983907940073560669311100908'.
015000         10                      PIC X(32)   VALUE
015100           '09021258310155094080856012121110'.
015200         10                      PIC X(32)   VALUE
015300           '09031581012760118211075515151313'.
015400         10                      PIC X(32)   VALUE
015500           '09042001416153149651361518181616'.
015600         10                      PIC X(32)   VALUE
015700           '10011071509448081990740011111009'.
015800         10                      PIC X(32)   VALUE
015900           '10021390612261106410960414151212'.
016000         10                      PIC X(32)   VALUE
016100           '10031963917317150291356418191716'.
016200         10                      PIC X(32)   VALUE
016300           '11011322211985097390884212121011'.
016400         10                      PIC X(32)   VALUE
016500           '11021895317181139611267617161614'.
016600         10                      PIC X(32)   VALUE
016700           '12011037910241093060823110111110'.
016800         10                      PIC X(32)   VALUE
016900           '12021206111900108130956412131211'.
017000         10                      PIC X(32)   VALUE
017100           '12031537015165137801218814171514'.
017200         10                      PIC X(32)   VALUE
017300           '13011193909393086900800713101010'.
017400         10                      PIC X(32)   VALUE
017500           '13021639712900119351099714151313'.
017600         10                      PIC X(32)   VALUE
017700           '13032021515904147151355816201515'.
017800         10                      PIC X(32)   VALUE
017900           '14010866607324066390602509070808'.
018000         10                      PIC X(32)   VALUE
018100           '14021181009981090470821111111110'.
018200         10                      PIC X(32)   VALUE
018300           '14031407911899107850978813131211'.
018400         10                      PIC X(32)   VALUE
018500           '14041780515048136401237917161514'.
018600         10                      PIC X(32)   VALUE
018700           '15011008908543078880743610090908'.
018800         10                      PIC X(32)   VALUE
018900           '15021274610793099660939411111110'.
019000         10                      PIC X(32)   VALUE
019100           '15031554313162121531145615141212'.
019200         10                      PIC X(32)   VALUE
019300           '15041937016402151451427619171514'.
019400         10                      PIC X(32)   VALUE
019500           '16010988908933083210767709091009'.
019600         10                      PIC X(32)   VALUE
019700           '16021290111654108551001512131212'.
019800         10                      PIC X(32)   VALUE
019900           '16031615514592135921254013171514'.
020000         10                      PIC X(32)   VALUE
020100           '17011134509258085200767116101010'.
020200         10                      PIC X(32)   VALUE
020300           '17021425311631107040963713141312'.
020400         10                      PIC X(32)   VALUE
020500           '17031698713862127581148616151514'.
020600         10                      PIC X(32)   VALUE
020700           '17042182117806163871475322191817'.
020800         10                      PIC X(32)   VALUE
020900           '18011293210595092030825414131210'.
021000         10                      PIC X(32)   VALUE
021100           '18021823414939129761163917171514'.
021200         10                      PIC X(32)   VALUE
021300           '18032869223507204191831431272120'.
021400         10                      PIC X(32)   VALUE
021500           '19011226710516092700913414131111'.
021600         10                      PIC X(32)   VALUE
021700           '19022228819106168431659520221919'.
021800         10                      PIC X(32)   VALUE
021900           '19033668431447277222731552313230'.
022000         10                      PIC X(32)   VALUE
022100           '20010922507562069420628509090808'.
022200         10                      PIC X(32)   VALUE
022300           '20021209709916091040824112111110'.
022400         10                      PIC X(32)   VALUE
022500           '20031512412397113811030314141312'.
022600         10                      PIC X(32)   VALUE
022700           '20041941215912146081322419171615'.
022800         10                      PIC X(32)   VALUE
022900           '21011689916899150611381324181617'.
023000         10                      PIC X(32)   VALUE
023100           '50010000000000000000158500000002'.
023200         10                      PIC X(32)   VALUE
023300           '51010000000000000000678500000007'.
023400         10                      PIC X(32)   VALUE
023500           '51020000000000000001660600000016'.
023600         10                      PIC X(32)   VALUE
023700           '51030000000000000000800200000008'.
023800         10                      PIC X(32)   VALUE
023900           '51040000000000000002120000000021'.
024000         10                      PIC X(32)   VALUE
024100           '99990000000000000000000000000000'.
024200     05  W-CMG-TABLE REDEFINES CMG-TABLE-DATA.
024300         10  CMG-DATA            OCCURS 93 TIMES
024400                                 ASCENDING KEY IS CMG-NUM
024500                                 INDEXED BY DX6.
024600             15  CMG-NUM         PIC X(4).
024700             15  CMG-NUM-REDEF REDEFINES CMG-NUM.
024800                 20  CMG-RIC     PIC XX.
024900                 20  FILLER      PIC XX.
025000             15  B-REL-WGT       PIC 9(1)V9(4).
025100             15  C-REL-WGT       PIC 9(1)V9(4).
025200             15  D-REL-WGT       PIC 9(1)V9(4).
025300             15  A-REL-WGT       PIC 9(1)V9(4).
025400             15  B-LOS-TABLE     PIC 9(2).
025500             15  C-LOS-TABLE     PIC 9(2).
025600             15  D-LOS-TABLE     PIC 9(2).
025700             15  A-LOS-TABLE     PIC 9(2).
025800     EJECT
025900 01  HOLD-PPS-COMPONENTS.
026000     05  H-LOS                        PIC 9(05).
026100     05  H-WK-DSH                     PIC 9(01)V9(04).
026200     05  H-TEACH-PCT                  PIC 9(01)V9(04).
026300     05  H-LABOR-PORTION              PIC 9(07)V9(06).
026400     05  H-NONLABOR-PORTION           PIC 9(07)V9(06).
026500     05  H-OUTLIER-LABOR-PORTION      PIC 9(07)V9(06).
026600     05  H-OUTLIER-NONLABOR-PORTION   PIC 9(07)V9(06).
026700     05  H-FP-OUTLIER-THRESHOLD       PIC 9(07)V9(06).
026800     05  H-OUTLIER-THRESHOLD          PIC 9(07)V9(06).
026900     05  H-CHG-OUTLIER-THRESHOLD      PIC 9(07)V9(04).
027000     05  H-FY-BEGIN-DATE              PIC 9(08).
027100     05  H-DISCHARGE-DATE             PIC 9(08).
027200
027300 LINKAGE SECTION.
027400**************************************************************
027500*      THIS IS THE BILL-RECORD THAT WILL BE PASSED FROM      *
027600*      THE IRCAL___ PROGRAM                                  *
027700**************************************************************
027800 01  BILL-NEW-DATA.
027900         10  B-NPI10.
028000             15  B-NPI8             PIC X(08).
028100             15  B-NPI-FILLER       PIC X(02).
028200         10  B-PROVIDER-NO          PIC X(06).
028300         10  B-PATIENT-STATUS       PIC X(02).
028400         10  B-CMG-CODE             PIC X(05).
028500         10  B-LOS                  PIC 9(03).
028600         10  B-COV-DAYS             PIC 9(03).
028700         10  B-LTR-DAYS             PIC 9(02).
028800         10  B-SPEC-PAY-IND         PIC X(01).
028900         10  B-DISCHARGE-DATE.
029000             15  B-DISCHG-CC        PIC 9(02).
029100             15  B-DISCHG-YY        PIC 9(02).
029200             15  B-DISCHG-MM        PIC 9(02).
029300             15  B-DISCHG-DD        PIC 9(02).
029400         10  B-COV-CHARGES          PIC 9(07)V9(02).
029500         10  FILLER                 PIC X(11).
029600
029700***************************************************************
029800*    THIS DATA IS CALCULATED BY THIS IRCAL SUBROUTINE         *
029900*    AND PASSED BACK TO THE CALLING PROGRAM                   *
030000*            RETURN CODE VALUES (PPS-RTC)                     *
030100*                                                             *
030200*     ****   PPS-RTC 00-49 = HOW THE BILL WAS PAID            *
030300*              00 = PAID NORMAL CMG PAYMENT WITHOUT OUTLIER   *
030400*                                                             *
030500*              01 = PAID NORMAL CMG PAYMENT WITH OUTLIER      *
030600*                                                             *
030700*              02 = TRANSFER PAID ON A PERDIEM BASIS WITHOUT  *
030800*                   OUTLIER                                   *
030900*              03 = TRANSFER PAID ON A PERDIEM BASIS WITH     *
031000*                   OUTLIER                                   *
031100*              04 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *
031200*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *
031300*                   WITHOUT OUTLIER                           *
031400*              05 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *
031500*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *
031600*                   WITH OUTLIER                              *
031700*              06 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *
031800*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *
031900*                   RATE -- WITHOUT OUTLIER                   *
032000*              07 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *
032100*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *
032200*                   RATE -- WITH OUTLIER                      *
032300*       **** NEW RT CODES FOR PAYMENT WITH PENALTIES          *
032400*              10 = PAID NORMAL CMG PAYMENT WITH PENALTY      *
032500*                   WITHOUT OUTLIER                           *
032600*              11 = PAID NORMAL CMG PAYMENT WITH PENALTY      *
032700*                   WITH OUTLIER                              *
032800*              12 = TRANSFER PAID ON A PERDIEM BASIS WITH     *
032900*                   PENALTY WITHOUT OUTLIER                   *
033000*              13 = TRANSFER PAID ON A PERDIEM BASIS WITH     *
033100*                   PENALTY WITH OUTLIER                      *
033200*              14 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *
033300*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *
033400*                   WITH PENALTY WITHOUT OUTLIER              *
033500*              15 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *
033600*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *
033700*                   WITH PENALTY WITH OUTLIER                 *
033800*              16 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *
033900*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *
034000*                   RATE -- WITH PENALTY WITHOUT OUTLIER      *
034100*              17 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *
034200*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *
034300*                   RATE -- WITH PENALTY WITH OUTLIER         *
034400*                                                             *
034500*      ****  PPS-RTC 50-99 = WHY THE BILL WAS NOT PAID        *
034600*              50 = PROVIDER SPECIFIC RATE NOT NUMERIC        *
034700*              51 = PROVIDER RECORD TERMINATED                *
034800*              52 = INVALID WAGE INDEX                        *
034900*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *
035000*              54 = CMG ON CLAIM NOT FOUND IN TABLE           *
035100*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *
035200*                                      OR                     *
035300*                   DISCHARGE DATE < MSA EFF START DATE       *
035400*                   FOR PPS                                   *
035500*              56 = INVALID LENGTH OF STAY                    *
035600*              57 = PROVIDER SPECIFIC RATE ZERO WHEN BLENDED  *
035700*                   PAYMENT REQUESTED                         *
035800*              58 = TOTAL COVERED CHARGES NOT NUMERIC         *
035900*              59 = PROVIDER SPECIFIC RECORD NOT FOUND        *
036000*              60 = MSA WAGE INDEX RECORD NOT FOUND           *
036100*              61 = LIFETIME RESERVE DAYS NOT NUMERIC         *
036200*                   OR BILL-LTR-DAYS > 60                     *
036300*              62 = INVALID NUMBER OF COVERED DAYS            *
036400*              65 = OPERATING COST-TO-CHARGE RATIO NOT NUMERIC*
036500*              67 = COST OUTLIER WITH LOS > COVERED DAYS      *
036600*                   OR COST OUTLIER THRESHOLD CALCULATION     *
036700*              72 = INVALID BLEND INDICATOR (NOT 3 OR 4)      *
036800*              73 = DISCHARGED BEFORE PROVIDER FY BEGIN       *
036900*              74 = PROVIDER FY BEGIN DATE NOT IN 2002        *
037000***************************************************************
037100 01  PPS-DATA-ALL.
037200     05  PPS-RTC                      PIC 9(02).
037300     05  PPS-DATA.
037400         10  PPS-MSA                  PIC X(04).
037500         10  PPS-WAGE-INDEX           PIC 9(02)V9(04).
037600         10  PPS-AVG-LOS              PIC 9(02).
037700         10  PPS-RELATIVE-WGT         PIC 9(01)V9(04).
037800         10  PPS-TOTAL-PAY-AMT        PIC 9(07)V9(02).
037900         10  PPS-FED-PAY-AMT          PIC 9(07)V9(02).
038000         10  PPS-FAC-SPEC-PAY-AMT     PIC 9(07)V9(02).
038100         10  PPS-OUTLIER-PAY-AMT      PIC 9(07)V9(02).
038200         10  PPS-LIP-PAY-AMT          PIC 9(07)V9(02).
038300         10  PPS-LIP-PCT              PIC 9(01)V9(04).
038400         10  PPS-LOS                  PIC 9(03).
038500         10  PPS-REG-DAYS-USED        PIC 9(03).
038600         10  PPS-LTR-DAYS-USED        PIC 9(03).
038700         10  PPS-TRANSFER-PCT         PIC 9(01)V9(04).
038800         10  PPS-FAC-SPEC-RT-PREBLEND PIC 9(05)V9(02).
038900         10  PPS-STANDARD-PAY-AMT     PIC 9(07)V9(02).
039000         10  PPS-FAC-COSTS            PIC 9(07)V9(02).
039100         10  PPS-OUTLIER-THRESHOLD    PIC 9(07)V9(02).
039200         10  PPS-CHG-OUTLIER-THRESHOLD PIC 9(07)V9(02).
039300         10  PPS-TOTAL-PENALTY-AMT    PIC 9(07)V9(02).
039400         10  PPS-FED-PENALTY-AMT      PIC 9(07)V9(02).
039500         10  PPS-LIP-PENALTY-AMT      PIC 9(07)V9(02).
039600         10  PPS-OUT-PENALTY-AMT      PIC 9(07)V9(02).
039700         10  PPS-SUBM-CMG-CODE        PIC X(05).
039800         10  PPS-CMG-CODE-REDEF REDEFINES PPS-SUBM-CMG-CODE.
039900            15  PPS-CMG-ALPHA         PIC X(01).
040000            15  PPS-CMG-NUMERIC.
040100               20  PPS-CMG-RIC        PIC X(02).
040200               20  FILLER             PIC X(02).
040300         10  PPS-PRICED-CMG-CODE      PIC X(05).
040400         10  PPS-CALC-VERS-CD         PIC X(05).
040500         10  PPS-CBSA                 PIC X(05).
040600         10  FILLER                   PIC X(08).
040700     05  PPS-OTHER-DATA.
040800         10  PPS-NAT-LABOR-PCT        PIC 9(01)V9(05).
040900         10  PPS-NAT-NONLABOR-PCT     PIC 9(01)V9(05).
041000         10  PPS-NAT-THRESHOLD-ADJ    PIC 9(05)V9(02).
041100         10  PPS-BDGT-NEUT-CONV-AMT   PIC 9(05)V9(02).
041200         10  PPS-FED-RATE-PCT         PIC 9(01)V9(04).
041300         10  PPS-FAC-RATE-PCT         PIC 9(01)V9(04).
041400         10  PPS-RURAL-ADJUSTMENT     PIC 9(01)V9(04).
041500         10  PPS-TEACH-PAY-AMT        PIC 9(07)V9(02).
041600         10  PPS-TEACH-PENALTY-AMT    PIC 9(07)V9(02).
041700         10  FILLER                   PIC X(02).
041800     05  PPS-PC-DATA.
041900         10  PPS-COT-IND              PIC X(01).
042000         10  FILLER                   PIC X(20).
042100
042200******************************************************************
042300*            THESE ARE THE VERSIONS OF THE IRDRV___
042400*           PROGRAMS THAT WILL BE PASSED BACK----
042500*          ASSOCIATED WITH THE BILL BEING PROCESSED
042600******************************************************************
042700 01  PRICER-OPT-VERS-SW.
042800     05  PRICER-OPTION-SW          PIC X(01).
042900         88  ALL-TABLES-PASSED          VALUE 'A'.
043000         88  PROV-RECORD-PASSED         VALUE 'P'.
043100     05  PPS-VERSIONS.
043200         10  PPDRV-VERSION         PIC X(05).
043300
043400**************************************************************
043500*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BY        *
043600*      THE IRCAL___ PROGRAM                                  *
043700**************************************************************
043800 01  PROV-NEW-HOLD.
043900     02  PROV-NEWREC-HOLD1.
044000         05  P-NEW-NPI10.
044100             10  P-NEW-NPI8             PIC X(08).
044200             10  P-NEW-NPI-FILLER       PIC X(02).
044300         05  P-NEW-PROVIDER-NO.
044400             10  P-NEW-STATE            PIC 9(02).
044500             10  FILLER                 PIC X(04).
044600         05  P-NEW-DATE-DATA.
044700             10  P-NEW-EFF-DATE.
044800                 15  P-NEW-EFF-DT-CC    PIC 9(02).
044900                 15  P-NEW-EFF-DT-YY    PIC 9(02).
045000                 15  P-NEW-EFF-DT-MM    PIC 9(02).
045100                 15  P-NEW-EFF-DT-DD    PIC 9(02).
045200             10  P-NEW-FY-BEGIN-DATE.
045300                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).
045400                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).
045500                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).
045600                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).
045700             10  P-NEW-REPORT-DATE.
045800                 15  P-NEW-REPORT-DT-CC PIC 9(02).
045900                 15  P-NEW-REPORT-DT-YY PIC 9(02).
046000                 15  P-NEW-REPORT-DT-MM PIC 9(02).
046100                 15  P-NEW-REPORT-DT-DD PIC 9(02).
046200             10  P-NEW-TERMINATION-DATE.
046300                 15  P-NEW-TERM-DT-CC   PIC 9(02).
046400                 15  P-NEW-TERM-DT-YY   PIC 9(02).
046500                 15  P-NEW-TERM-DT-MM   PIC 9(02).
046600                 15  P-NEW-TERM-DT-DD   PIC 9(02).
046700         05  P-NEW-WAIVER-CODE          PIC X(01).
046800             88  P-NEW-WAIVER-STATE       VALUE 'Y'.
046900         05  P-NEW-INTER-NO             PIC 9(05).
047000         05  P-NEW-PROVIDER-TYPE        PIC X(02).
047100         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).
047200         05  P-NEW-CURRENT-DIV   REDEFINES
047300                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).
047400         05  P-NEW-MSA-DATA.
047500             10  P-NEW-CHG-CODE-INDEX       PIC X.
047600             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT.
047700             10  P-NEW-GEO-LOC-MSA9   REDEFINES
047800                             P-NEW-GEO-LOC-MSAX  PIC 9(04).
047900             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT.
048000             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT.
048100             10  P-NEW-STAND-AMT-LOC-MSA9
048200                 REDEFINES P-NEW-STAND-AMT-LOC-MSA.
048300                 15  P-NEW-RURAL-1ST.
048400                     20  P-NEW-STAND-RURAL  PIC XX.
048500                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.
048600                 15  P-NEW-RURAL-2ND        PIC XX.
048700         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.
048800         05  P-NEW-LUGAR                    PIC X.
048900         05  P-NEW-TEMP-RELIEF-IND          PIC X.
049000         05  P-NEW-FED-PPS-BLEND-IND        PIC X.
049100         05  FILLER                         PIC X(05).
049200     02  PROV-NEWREC-HOLD2.
049300         05  P-NEW-VARIABLES.
049400             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).
049500             10  P-NEW-COLA              PIC  9(01)V9(03).
049600             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).
049700             10  P-NEW-BED-SIZE          PIC  9(05).
049800             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).
049900             10  P-NEW-CMI               PIC  9(01)V9(04).
050000             10  P-NEW-SSI-RATIO         PIC  V9(04).
050100             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).
050200             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).
050300             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).
050400             10  P-NEW-DSH-PERCENT       PIC  V9(04).
050500             10  P-NEW-FYE-DATE          PIC  X(08).
050600         05  P-NEW-CBSA-DATA.
050700             10  P-NEW-CBSA-SPEC-PAY-IND   PIC X.
050800             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.
050900             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.
051000             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.
051100             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.
051200             10  P-NEW-CBSA-STAND-AMT-LOC9
051300                 REDEFINES P-NEW-CBSA-STAND-AMT-LOC.
051400                 15  P-NEW-CBSA-RURAL-1ST.
051500                     20  P-NEW-CBSA-STAND-RURAL PIC 999.
051600                 15  P-NEW-CBSA-RURAL-2ND       PIC 99.
051700             10  P-NEW-CBSA-SPEC-WAGE-INDEX     PIC 9(02)V9(04).
051800     02  PROV-NEWREC-HOLD3.
051900         05  P-NEW-PASS-AMT-DATA.
052000             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.
052100             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.
052200             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.
052300             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.
052400         05  P-NEW-CAPI-DATA.
052500             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.
052600             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.
052700             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.
052800             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.
052900             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.
053000             15  P-NEW-CAPI-NEW-HOSP       PIC X.
053100             15  P-NEW-CAPI-IME            PIC 9V9999.
053200             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.
053300             15  P-VAL-BASED-PURCH-SCORE   PIC 9V999.
053400         05  FILLER                        PIC X(18).
053500******************************************************************
053600*                   THIS IS THE WAGE-INDEX
053700*          ASSOCIATED WITH THE BILL BEING PROCESSED
053800*
053900******************************************************************
054000 01  WAGE-NEW-INDEX-RECORD-CBSA.
054100     05  W-NEW-CBSA                    PIC X(5).
054200*       88  VALID-RURAL-CBSA    VALUE
054300*             '50001' '50007' '50016' '50020' '50031'
054400*             '50036' '50054' '50060' '50067' '50087'
054500*             '50089' '50091' '50092' '50100' '50104'
054600*             '50108' '50114' '50121' '50125' '50140'
054700*             '50145' '50152' '50164' '50170' '50192'
054800*             '50199' '50206' '50210' '50214' '50218'
054900*             '50222' '50225' '50226' '50231' '50234'
055000*             '50237' '50243' '50248' '50250' '50255'
055100*             '50256' '50257' '50260' '50261' '50262'
055200*             '50263' '50266' '50268' '50272' '50275'
055300*             '50281' '50286' '50293' '50313' '50314'
055400*             '50316' '50325' '50326' '50327' '50329'
055500*             '50336' '50344' '50352'.
055600     05  W-NEW-EFF-DATE-C              PIC X(8).
055700     05  W-NEW-WAGE-INDEX-C            PIC S9(02)V9(04).
055800
055900 PROCEDURE DIVISION  USING BILL-NEW-DATA
056000                           PPS-DATA-ALL
056100                           PRICER-OPT-VERS-SW
056200                           PROV-NEW-HOLD
056300                           WAGE-NEW-INDEX-RECORD-CBSA.
056400***************************************************************
056500*    PROCESSING:                                              *
056600*        A. WILL PROCESS CLAIMS BASED ON DISCHARGE DATE       *
056700*        B. INITIALIZE IRCAL HOLD VARIABLES.                  *
056800*        C. EDIT THE DATA PASSED FROM THE CLAIM BEFORE        *
056900*           ATTEMPTING TO CALCULATE PPS. IF THIS CLAIM        *
057000*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *
057100*           GOBACK.                                           *
057200*        D. ASSEMBLE PRICING COMPONENTS.                      *
057300*        E. CALCULATE THE PRICE.                              *
057400*        F. CALCULATE OUTLIERS IF APPLICABLE.                 *
057500***************************************************************
057600
057700 0000-MAINLINE-CONTROL.
057800
057900     PERFORM 0100-INITIAL-ROUTINE
058000        THRU 0100-EXIT.
058100
058200     PERFORM 1000-EDIT-THE-BILL-INFO
058300        THRU 1000-EXIT.
058400
058500     IF PPS-RTC = 00
058600        PERFORM 1700-EDIT-CMG-CODE
058700           THRU 1700-EXIT.
058800
058900     IF PPS-RTC = 00
059000        PERFORM 2000-ASSEMBLE-PPS-VARIABLES
059100           THRU 2000-EXIT.
059200
059300     IF PPS-RTC = 00
059400        PERFORM 3000-CALC-PAYMENT
059500           THRU 3000-EXIT
059600        PERFORM 3500-CONTINUE-CALC
059700           THRU 3500-EXIT
059800        PERFORM 4000-CALC-OUTLIER
059900           THRU 4000-EXIT
060000        PERFORM 5000-FINAL-PAYMENTS
060100           THRU 5000-EXIT.
060200
060300     PERFORM 9000-MOVE-RESULTS
060400        THRU 9000-EXIT.
060500
060600     GOBACK.
060700
060800 0100-INITIAL-ROUTINE.
060900
061000     MOVE ZEROS TO PPS-RTC.
061100     INITIALIZE PPS-DATA.
061200     INITIALIZE PPS-OTHER-DATA.
061300     INITIALIZE HOLD-PPS-COMPONENTS.
061400***************************************************************
061500*    UPDATE THE VALUES BELOW FOR EACH FY RELEASE              *
061600*     - VALUES PER POLICY                                     *
061700***************************************************************
061800     MOVE .70900 TO PPS-NAT-LABOR-PCT.
061900     MOVE .29100 TO PPS-NAT-NONLABOR-PCT.
062000     MOVE  7984  TO PPS-NAT-THRESHOLD-ADJ.
062100     IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'
062200        MOVE 15708  TO PPS-BDGT-NEUT-CONV-AMT
062300     ELSE
062400        MOVE 15399  TO PPS-BDGT-NEUT-CONV-AMT
062500     END-IF.
062600
062700 0100-EXIT.
062800      EXIT.
062900
063000 1000-EDIT-THE-BILL-INFO.
063100***************************************************************
063200*    BILL DATA EDITS IF ANY FAIL SET PPS-RTC                  *
063300*    AND DO NOT ATTEMPT TO PRICE.                             *
063400***************************************************************
063500
063600     MOVE B-CMG-CODE TO PPS-SUBM-CMG-CODE.
063700
063800     IF (B-LOS NUMERIC) AND (B-LOS > 0)
063900        MOVE B-LOS TO H-LOS
064000     ELSE
064100        IF B-LOS = 0
064200           MOVE 1 TO H-LOS
064300        ELSE
064400           MOVE 56 TO PPS-RTC.
064500
064600     MOVE P-NEW-FY-BEGIN-DATE TO H-FY-BEGIN-DATE.
064700     IF H-FY-BEGIN-DATE (5:2) < 11
064800       COMPUTE H-FY-BEGIN-DATE = H-FY-BEGIN-DATE + 10200
064900     ELSE
065000       COMPUTE H-FY-BEGIN-DATE = H-FY-BEGIN-DATE + 19000.
065100     MOVE B-DISCHARGE-DATE TO H-DISCHARGE-DATE.
065200     IF (H-DISCHARGE-DATE > H-FY-BEGIN-DATE)
065300        OR (P-NEW-FY-BEGIN-DATE > 20020930 AND
065400            P-NEW-FY-BEGIN-DATE < 20030101)
065500        MOVE '4' TO P-NEW-FED-PPS-BLEND-IND.
065600     IF P-NEW-FY-BEGIN-DATE > 20011231
065700        IF (P-NEW-FY-BEGIN-DATE <= B-DISCHARGE-DATE)
065800           IF P-NEW-FED-PPS-BLEND-IND = '4'
065900              MOVE 1.0000 TO PPS-FED-RATE-PCT
066000              MOVE 0.0000 TO PPS-FAC-RATE-PCT
066100           ELSE
066200             IF P-NEW-FED-PPS-BLEND-IND = '3'
066300                MOVE .6667 TO PPS-FED-RATE-PCT
066400                MOVE .3333 TO PPS-FAC-RATE-PCT
066500             ELSE
066600               MOVE 72 TO PPS-RTC
066700        ELSE
066800           MOVE 73 TO PPS-RTC
066900     ELSE
067000        MOVE 74 TO PPS-RTC.
067100
067200     IF PPS-RTC = 00
067300       IF P-NEW-WAIVER-STATE
067400          MOVE 53 TO PPS-RTC.
067500
067600     IF PPS-RTC = 00
067700         IF ((B-DISCHARGE-DATE < P-NEW-EFF-DATE) OR
067800            (B-DISCHARGE-DATE < W-NEW-EFF-DATE-C))
067900            MOVE 55 TO PPS-RTC.
068000
068100     IF PPS-RTC = 00
068200         IF P-NEW-TERMINATION-DATE > 00000000
068300            IF B-DISCHARGE-DATE >= P-NEW-TERMINATION-DATE
068400               MOVE 51 TO PPS-RTC.
068500
068600     IF PPS-RTC = 00
068700         IF B-COV-CHARGES NOT NUMERIC
068800            MOVE 58 TO PPS-RTC.
068900
069000     IF PPS-RTC = 00
069100        IF B-LTR-DAYS NOT NUMERIC OR B-LTR-DAYS > 60
069200           MOVE 61 TO PPS-RTC
069300        ELSE
069400           MOVE B-LTR-DAYS TO PPS-LTR-DAYS-USED.
069500
069600     IF PPS-RTC = 00
069700        IF B-COV-DAYS NOT NUMERIC
069800             MOVE 62 TO PPS-RTC
069900        ELSE
070000          IF B-COV-DAYS = 0 AND H-LOS > 0
070100             MOVE 62 TO PPS-RTC.
070200
070300     IF PPS-RTC = 00
070400        IF B-LTR-DAYS  > B-COV-DAYS
070500           MOVE 62 TO PPS-RTC
070600        ELSE
070700           COMPUTE PPS-REG-DAYS-USED = B-COV-DAYS - B-LTR-DAYS.
070800
070900     IF PPS-RTC = 00
071000        IF PPS-REG-DAYS-USED > 0
071100           IF PPS-REG-DAYS-USED > H-LOS
071200              MOVE H-LOS TO PPS-REG-DAYS-USED
071300           ELSE
071400              NEXT SENTENCE
071500        ELSE
071600           IF B-LTR-DAYS > H-LOS
071700              MOVE H-LOS TO PPS-LTR-DAYS-USED
071800           ELSE
071900              MOVE B-LTR-DAYS TO PPS-LTR-DAYS-USED.
072000
072100 1000-EXIT.
072200      EXIT.
072300
072400***************************************************************
072500*    FINDS THE CMG CODE IN THE TABLE                          *
072600***************************************************************
072700 1700-EDIT-CMG-CODE.
072800* 01/2010 - ADDED 5001 PER C.R. # 6699
072900
073000     IF PPS-CMG-NUMERIC = '9999' OR '5001'
073100        NEXT SENTENCE
073200     ELSE
073300        IF PPS-CMG-NUMERIC < '2103'
073400           NEXT SENTENCE
073500        ELSE
073600           MOVE 54 TO PPS-RTC.
073700
073800     IF PPS-RTC = 00
073900        SEARCH ALL CMG-DATA
074000           AT END
074100             MOVE 54 TO PPS-RTC
074200        WHEN CMG-NUM (DX6) = PPS-CMG-NUMERIC
074300             PERFORM 1750-FIND-VALUE
074400                THRU 1750-EXIT
074500        END-SEARCH.
074600
074700 1700-EXIT.
074800      EXIT.
074900
075000***************************************************************
075100*    FINDS THE VALUE IN THE CMG CODE IN THE TABLE             *
075200***************************************************************
075300 1750-FIND-VALUE.
075400
075500      IF PPS-CMG-ALPHA = 'A'
075600         MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
075700         MOVE A-LOS-TABLE (DX6) TO PPS-AVG-LOS
075800      ELSE
075900         IF PPS-CMG-ALPHA = 'B'
076000            MOVE B-REL-WGT (DX6) TO PPS-RELATIVE-WGT
076100            MOVE B-LOS-TABLE (DX6) TO PPS-AVG-LOS
076200         ELSE
076300            IF PPS-CMG-ALPHA = 'C'
076400               MOVE C-REL-WGT (DX6) TO PPS-RELATIVE-WGT
076500               MOVE C-LOS-TABLE (DX6) TO PPS-AVG-LOS
076600            ELSE
076700               IF PPS-CMG-ALPHA = 'D'
076800                  MOVE D-REL-WGT (DX6) TO PPS-RELATIVE-WGT
076900                  MOVE D-LOS-TABLE (DX6) TO PPS-AVG-LOS
077000               ELSE
077100                  MOVE 54 TO PPS-RTC.
077200
077300 1750-EXIT.
077400      EXIT.
077500
077600***************************************************************
077700*    THE APPROPRIATE SET OF THESE PPS VARIABLES ARE SELECTED  *
077800*    DEPENDING ON THE BILL DISCHARGE DATE AND EFFECTIVE DATE  *
077900*    OF THAT VARIABLE.                                        *
078000***************************************************************
078100***  GET THE PROVIDER SPECIFIC VARIABLE AND WAGE INDEX
078200***************************************************************
078300 2000-ASSEMBLE-PPS-VARIABLES.
078400
078500     IF P-NEW-FAC-SPEC-RATE NUMERIC
078600        MOVE P-NEW-FAC-SPEC-RATE TO PPS-FAC-SPEC-RT-PREBLEND
078700     ELSE
078800        MOVE 50 TO PPS-RTC
078900        GO TO 2000-EXIT.
079000
079100     IF P-NEW-FED-PPS-BLEND-IND = '3'
079200        IF PPS-FAC-SPEC-RT-PREBLEND = 0
079300          MOVE 57 TO PPS-RTC
079400          GO TO 2000-EXIT.
079500
079600     IF W-NEW-WAGE-INDEX-C NUMERIC
079700            AND W-NEW-WAGE-INDEX-C > 0
079800        MOVE W-NEW-WAGE-INDEX-C TO PPS-WAGE-INDEX
079900     ELSE
080000        MOVE 52 TO PPS-RTC
080100        GO TO 2000-EXIT.
080200
080300     IF P-NEW-OPER-CSTCHG-RATIO NOT NUMERIC
080400        MOVE 65 TO PPS-RTC.
080500
080600 2000-EXIT.
080700      EXIT.
080800
080900***************************************************************
081000*    IF THE BILL DATA HAS PASSED ALL EDITS (RTC=00)           *
081100*        CALCULATE THE FEDERAL PORTION.                       *
081200*        CALCULATE THE HOSPITAL PORTION.                      *
081300*        CALCULATE THE COST-OUTLIER PORTION.                  *
081400*        CALCULATE THE LIP ADJUSTMENT PERCENTAGE.             *
081500*-------------------------------------------------------------*
081600*    NO CHANGE TO LIP FROM 2014 AT  .3177                     *
081700*    NO CHANGE TO TCH FROM 2014 AT 1.0163                     *
081800***************************************************************
081900 3000-CALC-PAYMENT.
082000
082100***  LIP ( LOW INCOME PATIENT ) CALCULATION                   *
082200
082300      COMPUTE H-WK-DSH = (P-NEW-SSI-RATIO
082400                           + P-NEW-MEDICAID-RATIO).
082500
082600      COMPUTE PPS-LIP-PCT ROUNDED =
082700            ((1 + H-WK-DSH) ** .3177) - 1.
082800
082900      COMPUTE H-TEACH-PCT ROUNDED =
083000            ((1 + P-NEW-CAPI-IME) ** 1.0163) - 1.
083100
083200***************************************************************
083300
083400     MOVE 1.0000 TO PPS-TRANSFER-PCT.
083500
083600     IF B-PATIENT-STATUS =
083700          '02' OR '03' OR '61' OR '62' OR '63' OR '64' OR
083800          '82' OR '83' OR '89' OR '90' OR '91' OR '92'
083900        IF H-LOS < PPS-AVG-LOS
084000           COMPUTE PPS-TRANSFER-PCT =
084100               ((H-LOS + .5) / PPS-AVG-LOS)
084200           MOVE PPS-SUBM-CMG-CODE TO PPS-PRICED-CMG-CODE
084300           GO TO 3000-EXIT.
084400
084500     IF H-LOS > 3
084600        NEXT SENTENCE
084700     ELSE
084800        MOVE 'A5001' TO PPS-PRICED-CMG-CODE
084900        SET DX6 TO 88
085000        MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
085100        GO TO 3000-EXIT.
085200
085300     IF B-PATIENT-STATUS = '20'
085400        NEXT SENTENCE
085500     ELSE
085600        MOVE PPS-SUBM-CMG-CODE TO PPS-PRICED-CMG-CODE
085700        GO TO 3000-EXIT.
085800
085900     IF PPS-CMG-RIC = ('07' OR '08' OR '09')
086000        IF H-LOS < 14
086100           MOVE 'A5101' TO PPS-PRICED-CMG-CODE
086200           SET DX6 TO 89
086300           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
086400        ELSE
086500           MOVE 'A5102' TO PPS-PRICED-CMG-CODE
086600           SET DX6 TO 90
086700           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
086800     ELSE
086900        IF H-LOS < 16
087000           MOVE 'A5103' TO PPS-PRICED-CMG-CODE
087100           SET DX6 TO 91
087200           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
087300        ELSE
087400           MOVE 'A5104' TO PPS-PRICED-CMG-CODE
087500           SET DX6 TO 92
087600           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT.
087700
087800 3000-EXIT.
087900      EXIT.
088000
088100 3500-CONTINUE-CALC.
088200
088300     COMPUTE PPS-STANDARD-PAY-AMT =
088400            (PPS-TRANSFER-PCT * PPS-RELATIVE-WGT
088500                      * PPS-BDGT-NEUT-CONV-AMT).
088600
088700***************************************************************
088800*      CHANGE RURAL ADJUSTMENT AMOUNT IF NECESSARY            *
088900***************************************************************
089000     PERFORM 3510-CHECK-RURAL-ADJ         THRU 3510-EXIT.
089100
089200***************************************************************
089300*      CHANGE RURAL ADJUSTMENT BASED ON RELIEF INDICATOR      *
089400*       IF NECESSARY - PER CHANGE REQUEST                     *
089500***************************************************************
089600** REMOVED FOR 2008 RELEASE
089700**   IF P-NEW-TEMP-RELIEF-IND = 'Y'
089800**      MOVE 1.0638 TO PPS-RURAL-ADJUSTMENT.
089900
090000     COMPUTE H-LABOR-PORTION =
090100        (PPS-STANDARD-PAY-AMT * PPS-NAT-LABOR-PCT)
090200          * PPS-WAGE-INDEX.
090300
090400     COMPUTE H-NONLABOR-PORTION =
090500        (PPS-STANDARD-PAY-AMT * PPS-NAT-NONLABOR-PCT).
090600
090700     COMPUTE PPS-FED-PAY-AMT ROUNDED =
090800        ((H-LABOR-PORTION + H-NONLABOR-PORTION) *
090900         PPS-RURAL-ADJUSTMENT).
091000
091100     COMPUTE PPS-LIP-PAY-AMT ROUNDED =
091200        (PPS-FED-PAY-AMT * PPS-LIP-PCT).
091300
091400     COMPUTE PPS-TEACH-PAY-AMT ROUNDED =
091500        (PPS-FED-PAY-AMT * H-TEACH-PCT).
091600
091700 3500-EXIT.
091800      EXIT.
091900
092000***************************************************************
092100* FOR FY17, IF PROVIDER IS FOUND ON TABLE, USE 1.0497         *
092200***************************************************************
092300 3510-CHECK-RURAL-ADJ.
092400
092500     MOVE 1.0000          TO PPS-RURAL-ADJUSTMENT
092600
092700*----------------------------------------------------------------*
092800* IF VALID RURAL TO URBAN PROVIDER, USE THE 1/3 ADJUSTMENT       *
092900*----------------------------------------------------------------*
093000     MOVE B-PROVIDER-NO   TO PROV-NUM.
093100     IF VALID-PROV-NUM
093200        MOVE 1.0497       TO PPS-RURAL-ADJUSTMENT
093300        GO  TO 3510-EXIT
093400     END-IF.
093500
093600     IF W-NEW-CBSA (1:3) = '   '
093700        MOVE 1.1490 TO PPS-RURAL-ADJUSTMENT
093800     ELSE
093900        MOVE 1.0000 TO PPS-RURAL-ADJUSTMENT.
094000
094100 3510-EXIT.
094200      EXIT.
094300
094400 4000-CALC-OUTLIER.
094500
094600     COMPUTE PPS-FAC-COSTS ROUNDED =
094700         (B-COV-CHARGES * P-NEW-OPER-CSTCHG-RATIO).
094800
094900     COMPUTE H-OUTLIER-LABOR-PORTION =
095000        (PPS-NAT-THRESHOLD-ADJ * PPS-NAT-LABOR-PCT)
095100              * PPS-WAGE-INDEX.
095200
095300     COMPUTE H-OUTLIER-NONLABOR-PORTION =
095400        (PPS-NAT-THRESHOLD-ADJ * PPS-NAT-NONLABOR-PCT).
095500
095600     COMPUTE H-FP-OUTLIER-THRESHOLD ROUNDED =
095700        ((H-OUTLIER-LABOR-PORTION + H-OUTLIER-NONLABOR-PORTION) *
095800         PPS-RURAL-ADJUSTMENT * (PPS-LIP-PCT + H-TEACH-PCT + 1)).
095900
096000     COMPUTE H-OUTLIER-THRESHOLD ROUNDED =
096100        (PPS-FED-PAY-AMT + H-FP-OUTLIER-THRESHOLD +
096200         PPS-LIP-PAY-AMT + PPS-TEACH-PAY-AMT).
096300
096400     IF PPS-FAC-COSTS > H-OUTLIER-THRESHOLD
096500        COMPUTE PPS-OUTLIER-PAY-AMT ROUNDED =
096600           ((PPS-FAC-COSTS - H-OUTLIER-THRESHOLD) * .8).
096700
096800     COMPUTE H-CHG-OUTLIER-THRESHOLD ROUNDED =
096900         H-OUTLIER-THRESHOLD / P-NEW-OPER-CSTCHG-RATIO.
097000
097100
097200 4000-EXIT.
097300      EXIT.
097400
097500 5000-FINAL-PAYMENTS.
097600
097700     IF B-SPEC-PAY-IND = '1' OR '3'
097800         MOVE ZEROES TO PPS-OUTLIER-PAY-AMT.
097900
098000     IF PPS-FED-RATE-PCT = 1.0000
098100         MOVE 0 TO PPS-FAC-SPEC-PAY-AMT
098200     ELSE
098300         COMPUTE PPS-FED-PAY-AMT ROUNDED =
098400           (PPS-FED-RATE-PCT * PPS-FED-PAY-AMT)
098500         COMPUTE PPS-FAC-SPEC-PAY-AMT ROUNDED =
098600           (PPS-FAC-RATE-PCT * PPS-FAC-SPEC-RT-PREBLEND)
098700         COMPUTE PPS-OUTLIER-PAY-AMT ROUNDED =
098800           (PPS-FED-RATE-PCT * PPS-OUTLIER-PAY-AMT)
098900         COMPUTE PPS-TEACH-PAY-AMT ROUNDED =
099000           (PPS-FED-RATE-PCT * PPS-TEACH-PAY-AMT)
099100         COMPUTE PPS-LIP-PAY-AMT ROUNDED =
099200           (PPS-FED-RATE-PCT * PPS-LIP-PAY-AMT).
099300
099400     IF B-SPEC-PAY-IND = '2' OR '3'
099500        COMPUTE PPS-FED-PENALTY-AMT ROUNDED =
099600           (PPS-FED-PAY-AMT * .25)
099700        COMPUTE PPS-FED-PAY-AMT =
099800           (PPS-FED-PAY-AMT - PPS-FED-PENALTY-AMT)
099900        COMPUTE PPS-LIP-PENALTY-AMT ROUNDED =
100000           (PPS-LIP-PAY-AMT * .25)
100100        COMPUTE PPS-LIP-PAY-AMT =
100200           (PPS-LIP-PAY-AMT - PPS-LIP-PENALTY-AMT)
100300        COMPUTE PPS-OUT-PENALTY-AMT ROUNDED =
100400           (PPS-OUTLIER-PAY-AMT * .25)
100500        COMPUTE PPS-OUTLIER-PAY-AMT =
100600           (PPS-OUTLIER-PAY-AMT - PPS-OUT-PENALTY-AMT)
100700        COMPUTE PPS-TEACH-PENALTY-AMT ROUNDED =
100800           (PPS-TEACH-PAY-AMT * .25)
100900        COMPUTE PPS-TEACH-PAY-AMT =
101000           (PPS-TEACH-PAY-AMT - PPS-TEACH-PENALTY-AMT)
101100        COMPUTE PPS-TOTAL-PENALTY-AMT =
101200           (PPS-FED-PENALTY-AMT + PPS-LIP-PENALTY-AMT
101300           + PPS-OUT-PENALTY-AMT + PPS-TEACH-PENALTY-AMT).
101400
101500     COMPUTE PPS-TOTAL-PAY-AMT ROUNDED =
101600        (PPS-FED-PAY-AMT + PPS-FAC-SPEC-PAY-AMT
101700         + PPS-OUTLIER-PAY-AMT + PPS-LIP-PAY-AMT +
101800         PPS-TEACH-PAY-AMT).
101900
102000     IF PPS-FED-RATE-PCT = 1.0000
102100        IF PPS-TRANSFER-PCT = 1.0000
102200           IF PPS-OUTLIER-PAY-AMT > 0.0
102300              MOVE 01 TO PPS-RTC
102400           ELSE
102500              MOVE 00 TO PPS-RTC
102600        ELSE
102700           IF PPS-OUTLIER-PAY-AMT > 0.0
102800              MOVE 03 TO PPS-RTC
102900           ELSE
103000              MOVE 02 TO PPS-RTC
103100     ELSE
103200        IF PPS-TRANSFER-PCT = 1.0000
103300           IF PPS-OUTLIER-PAY-AMT > 0.0
103400              MOVE 05 TO PPS-RTC
103500           ELSE
103600              MOVE 04 TO PPS-RTC
103700        ELSE
103800           IF PPS-OUTLIER-PAY-AMT > 0.0
103900              MOVE 07 TO PPS-RTC
104000           ELSE
104100              MOVE 06 TO PPS-RTC.
104200
104300     IF B-SPEC-PAY-IND = '2' OR '3'
104400        COMPUTE PPS-RTC = PPS-RTC + 10.
104500     IF PPS-RTC = (01 OR 03 OR 05 OR 07
104600                OR 11 OR 13 OR 15 OR 17)
104700        IF ((PPS-REG-DAYS-USED + PPS-LTR-DAYS-USED) < H-LOS)
104800           OR PPS-COT-IND = 'Y'
104900            MOVE 67 TO PPS-RTC.
105000
105100 5000-EXIT.
105200      EXIT.
105300
105400 9000-MOVE-RESULTS.
105500
105600     IF PPS-RTC < 50
105700      MOVE H-LOS                   TO  PPS-LOS
105800      MOVE H-OUTLIER-THRESHOLD     TO  PPS-OUTLIER-THRESHOLD
105900      MOVE H-CHG-OUTLIER-THRESHOLD TO PPS-CHG-OUTLIER-THRESHOLD
106000      MOVE W-NEW-CBSA              TO  PPS-CBSA
106100      MOVE 'V17.0'                 TO  PPS-CALC-VERS-CD
106200     ELSE
106300       INITIALIZE PPS-DATA
106400       INITIALIZE PPS-OTHER-DATA
106500       MOVE 'V17.0'                TO  PPS-CALC-VERS-CD.
106600
106700     IF PPS-RTC = 67
106800       MOVE H-CHG-OUTLIER-THRESHOLD TO PPS-CHG-OUTLIER-THRESHOLD.
106900
107000 9000-EXIT.
107100      EXIT.
107200***************************************************************
107300******        L A S T   S O U R C E   S T A T E M E N T   *****
107400***************************************************************
