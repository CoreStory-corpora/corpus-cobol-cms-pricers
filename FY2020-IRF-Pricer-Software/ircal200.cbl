000100 IDENTIFICATION DIVISION.
000200 PROGRAM-ID.    IRCAL200.
000300*AUTHOR.        PBG/DDS.
000400*REMARKS.       CMS.
000500
000600 DATE-COMPILED.
000610******************************************************************
000620* CHANGES FOR FY2020 - EFFECTIVE 10/01/2019                      *
000630*----------------------------------------------------------------*
000631* UPDATED CMG-TABLE - ADDED 8 ADDITIONAL CMG'S                   *
000632* UPDATED 0100-INITIAL-ROUTINE                                   *
000633*                                                                *
000634*   MOVE .72700 TO PPS-NAT-LABOR-PCT.                            *
000635*   MOVE .27300 TO PPS-NAT-NONLABOR-PCT.                         *
000636*   MOVE  9300  TO PPS-NAT-THRESHOLD-ADJ.                        *
000637*   IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'                  *
000638*      MOVE 16489  TO PPS-BDGT-NEUT-CONV-AMT                     *
000639*   ELSE                                                         *
000640*      MOVE 16167  TO PPS-BDGT-NEUT-CONV-AMT                     *
000641*   END-IF.                                                      *
000642*                                                                *
000643*   NO CHANGE TO LOW INCOME PATIENT (LIP) ADJ = 0.3177           *
000644*   NO CHANGE TO TEACHING ADJ = 1.0163                           *
000645*   NO CHANGE TO RURAL-ADJUSTMENT                                *
000646*   IF W-NEW-CBSA (1:3) = '   '                                  *
000647*     MOVE 1.1490 TO PPS-RURAL-ADJUSTMENT                        *
000648*   ELSE                                                         *
000649*     MOVE 1.0000 TO PPS-RURAL-ADJUSTMENT.                       *
000650*                                                                *
000660*   FOR TRANSFER CASES, THE STANDARD PAYMENT IS NOW COMPUTED     *
000661*   USING THE PER DIEM - 3000-CALC-PAYMENT                       *
000662*                                                                *
000663******************************************************************
000664     EJECT
000665 ENVIRONMENT DIVISION.
000666 CONFIGURATION SECTION.
000667 SOURCE-COMPUTER.            IBM-370.
000668 OBJECT-COMPUTER.            IBM-370.
000669 INPUT-OUTPUT  SECTION.
000670 FILE-CONTROL.
000671
000672 DATA DIVISION.
000673 FILE SECTION.
000674
000675 WORKING-STORAGE SECTION.
000676 01  W-STORAGE-REF                  PIC X(46)  VALUE
000677     'IRCAL200      - W O R K I N G   S T O R A G E'.
000678 01  CAL-VERSION                    PIC X(05)  VALUE 'V20.0'.
000679 01  SW-XFER-CASE                   PIC X(01)  VALUE 'N'.
000680     EJECT
000690***************************************************************
000700*    FY2020 CMG TABLE                                         *
000800***************************************************************
000900 01  CMG-TABLE.
001000     05  CMG-TABLE-DATA.
001100         10                      PIC X(32)   VALUE
001110           '01011035108965083000790611111009'.
001120         10                      PIC X(32)   VALUE
001130           '01021315011389105451004513131212'.
001140         10                      PIC X(32)   VALUE
001141           '01031679014541134641282515161515'.
001142         10                      PIC X(32)   VALUE
001143           '01042195819017176081677219201919'.
001144         10                      PIC X(32)   VALUE
001145           '01052430021046194871856222222120'.
001146         10                      PIC X(32)   VALUE
001147           '01062836024562227422166327262424'.
001148         10                      PIC X(32)   VALUE
001149           '02011159309500085680799211111010'.
001150         10                      PIC X(32)   VALUE
001151           '02021436611772106180990313131212'.
001152         10                      PIC X(32)   VALUE
001153           '02031748714330129241205515161414'.
001154         10                      PIC X(32)   VALUE
001155           '02042133917487157721471021191716'.
001156         10                      PIC X(32)   VALUE
001157           '02052663121823196831835831242119'.
001158         10                      PIC X(32)   VALUE
001159           '03011228009995092180861811111010'.
001160         10                      PIC X(32)   VALUE
001161           '03021560312700117121095014141313'.
001162         10                      PIC X(32)   VALUE
001163           '03031881415313141231320317161515'.
001164         10                      PIC X(32)   VALUE
001165           '03042109717171158361480520181716'.
001166         10                      PIC X(32)   VALUE
001167           '03052288918630171821606321201817'.
001168         10                      PIC X(32)   VALUE
001169           '04011370211748107530986014131212'.
001170         10                      PIC X(32)   VALUE
001171           '04021798715423141171294415181615'.
001172         10                      PIC X(32)   VALUE
001173           '04032174918649170701565220201918'.
001174         10                      PIC X(32)   VALUE
001175           '04043194427390250702298836312723'.
001176         10                      PIC X(32)   VALUE
001177           '04052720623328213521957827272321'.
001178         10                      PIC X(32)   VALUE
001179           '04063326628523261082393939322726'.
001180         10                      PIC X(32)   VALUE
001181           '04074120335330323372965149373236'.
001182         10                      PIC X(32)   VALUE
001183           '05011269610371096140879813121110'.
001184         10                      PIC X(32)   VALUE
001185           '05021585912954120091099015141313'.
001186         10                      PIC X(32)   VALUE
001187           '05031827314926138371266317151514'.
001188         10                      PIC X(32)   VALUE
001189           '05042220918141168171539020191817'.
001190         10                      PIC X(32)   VALUE
001191           '05052836223166214771965430242321'.
001192         10                      PIC X(32)   VALUE
001193           '06011343110441097480886412111110'.
001194         10                      PIC X(32)   VALUE
001195           '06021664112937120781098314141312'.
001196         10                      PIC X(32)   VALUE
001197           '06031960615242142301294016161514'.
001198         10                      PIC X(32)   VALUE
001199           '06042253517519163561487320181716'.
001200         10                      PIC X(32)   VALUE
001201           '07011251110096096440877112121110'.
001202         10                      PIC X(32)   VALUE
001203           '07021566012636120721097814141313'.
001204         10                      PIC X(32)   VALUE
001205           '07031896015299146151329117171615'.
001206         10                      PIC X(32)   VALUE
001207           '07042144317303165291503218181817'.
001208         10                      PIC X(32)   VALUE
001209           '08011061108826079920743410100909'.
001210         10                      PIC X(32)   VALUE
001211           '08021250610402094190876211121110'.
001212         10                      PIC X(32)   VALUE
001213           '08031402811669105660982913131211'.
001214         10                      PIC X(32)   VALUE
001215           '08041613313419121511130415151313'.
001216         10                      PIC X(32)   VALUE
001217           '08051920215973144631345416171515'.
001218         10                      PIC X(32)   VALUE
001219           '09011206609641089500824311111010'.
001220         10                      PIC X(32)   VALUE
001221           '09021526212196113211042713141312'.
001222         10                      PIC X(32)   VALUE
001223           '09031793714333133051225415151414'.
001224         10                      PIC X(32)   VALUE
001225           '09042035816268151011390818171615'.
001226         10                      PIC X(32)   VALUE
001227           '10011285410952099150911012131111'.
001228         10                      PIC X(32)   VALUE
001229           '10021601913648123571135315151313'.
001230         10                      PIC X(32)   VALUE
001231           '10031848315748142581310016171615'.
001232         10                      PIC X(32)   VALUE
001233           '10042148018301165701522418191816'.
001234         10                      PIC X(32)   VALUE
001235           '11011420211802106830894313131210'.
001236         10                      PIC X(32)   VALUE
001237           '11021763314653132641110315141413'.
001238         10                      PIC X(32)   VALUE
001239           '11032022316806152121273417191514'.
001240         10                      PIC X(32)   VALUE
001241           '12011237809532092560860011111010'.
001242         10                      PIC X(32)   VALUE
001243           '12021575312131117801094414141313'.
001244         10                      PIC X(32)   VALUE
001245           '12031799813860134591250515161514'.
001246         10                      PIC X(32)   VALUE
001247           '12041914814746143181330315151615'.
001248         10                      PIC X(32)   VALUE
001249           '13011166709831093150857911111010'.
001250         10                      PIC X(32)   VALUE
001251           '13021426912023113921049212141212'.
001252         10                      PIC X(32)   VALUE
001253           '13031681614169134251236513151414'.
001254         10                      PIC X(32)   VALUE
001255           '13041903616040151981399716171615'.
001256         10                      PIC X(32)   VALUE
001257           '13051876815814149841380014171614'.
001258         10                      PIC X(32)   VALUE
001259           '14011142509303085760770711111009'.
001260         10                      PIC X(32)   VALUE
001261           '14021437611706107920969813131211'.
001262         10                      PIC X(32)   VALUE
001263           '14031734614125130211170215151413'.
001264         10                      PIC X(32)   VALUE
001265           '14042020116450151651362818171615'.
001266         10                      PIC X(32)   VALUE
001267           '15011244610612097690928011111010'.
001268         10                      PIC X(32)   VALUE
001269           '15021508212859118381124513131212'.
001270         10                      PIC X(32)   VALUE
001271           '15031776115143139401324215141413'.
001272         10                      PIC X(32)   VALUE
001273           '15042039117385160051520320171515'.
001274         10                      PIC X(32)   VALUE
001275           '16011131208992084920783610111009'.
001276         10                      PIC X(32)   VALUE
001277           '16021396311099104820967211111211'.
001278         10                      PIC X(32)   VALUE
001279           '16031623412904121871124513141313'.
001280         10                      PIC X(32)   VALUE
001281           '16041891015031141961309814151514'.
001282         10                      PIC X(32)   VALUE
001283           '17011409811015103100940412121211'.
001284         10                      PIC X(32)   VALUE
001285           '17021729313512126471153615141413'.
001286         10                      PIC X(32)   VALUE
001287           '17032009215699146941340317171615'.
001288         10                      PIC X(32)   VALUE
001289           '17042223117369162581482920181717'.
001290         10                      PIC X(32)   VALUE
001291           '17052414018861176541610321201917'.
001292         10                      PIC X(32)   VALUE
001293           '18011178809975089080815113111010'.
001294         10                      PIC X(32)   VALUE
001295           '18021525812911115301055115151312'.
001296         10                      PIC X(32)   VALUE
001297           '18031889115984142751306319181515'.
001298         10                      PIC X(32)   VALUE
001299           '18042188818521165411513626211816'.
001300         10                      PIC X(32)   VALUE
001301           '18052576021797194671781327222020'.
001302         10                      PIC X(32)   VALUE
001303           '18063440129109259962378840312825'.
001304         10                      PIC X(32)   VALUE
001305           '19011229709638092580902613111111'.
001306         10                      PIC X(32)   VALUE
001307           '19021729913558130241269717171415'.
001308         10                      PIC X(32)   VALUE
001309           '19032627020589197781928226232221'.
001310         10                      PIC X(32)   VALUE
001311           '19043727429213280632735944302930'.
001312         10                      PIC X(32)   VALUE
001313           '20011212709812091070826811111010'.
001314         10                      PIC X(32)   VALUE
001315           '20021494812094112251019213131212'.
001316         10                      PIC X(32)   VALUE
001317           '20031751514171131521194215151413'.
001318         10                      PIC X(32)   VALUE
001319           '20041967915922147781341718171615'.
001320         10                      PIC X(32)   VALUE
001321           '20052102017007157851433219181616'.
001322         10                      PIC X(32)   VALUE
001323           '21011542312723118091061415131312'.
001324         10                      PIC X(32)   VALUE
001325           '21022203618179168731516522191617'.
001326         10                      PIC X(32)   VALUE
001327           '50010000000000000000181600000003'.
001328         10                      PIC X(32)   VALUE
001329           '51010000000000000000570300000006'.
001330         10                      PIC X(32)   VALUE
001331           '51020000000000000001793900000018'.
001332         10                      PIC X(32)   VALUE
001333           '51030000000000000000674000000007'.
001334         10                      PIC X(32)   VALUE
001335           '51040000000000000002195600000022'.
001336         10                      PIC X(32)   VALUE
001337           '99990000000000000000000000000000'.
001338     05  W-CMG-TABLE REDEFINES CMG-TABLE-DATA.
001339         10  CMG-DATA            OCCURS 101 TIMES
001340                                 ASCENDING KEY IS CMG-NUM
001341                                 INDEXED BY DX6.
001342             15  CMG-NUM         PIC X(4).
001343             15  CMG-NUM-REDEF REDEFINES CMG-NUM.
001344                 20  CMG-RIC     PIC XX.
001345                 20  FILLER      PIC XX.
001346             15  B-REL-WGT       PIC 9(1)V9(4).
001347             15  C-REL-WGT       PIC 9(1)V9(4).
001348             15  D-REL-WGT       PIC 9(1)V9(4).
001349             15  A-REL-WGT       PIC 9(1)V9(4).
001350             15  B-LOS-TABLE     PIC 9(2).
001351             15  C-LOS-TABLE     PIC 9(2).
001352             15  D-LOS-TABLE     PIC 9(2).
001353             15  A-LOS-TABLE     PIC 9(2).
001354     EJECT
001355 01  HOLD-PPS-COMPONENTS.
001356     05  H-LOS                        PIC 9(05).
001357     05  H-WK-DSH                     PIC 9(01)V9(04).
001358     05  H-TEACH-PCT                  PIC 9(01)V9(04).
001359     05  H-LABOR-PORTION              PIC 9(07)V9(06).
001360     05  H-NONLABOR-PORTION           PIC 9(07)V9(06).
001370     05  H-OUTLIER-LABOR-PORTION      PIC 9(07)V9(06).
001380     05  H-OUTLIER-NONLABOR-PORTION   PIC 9(07)V9(06).
001390     05  H-FP-OUTLIER-THRESHOLD       PIC 9(07)V9(06).
001400     05  H-OUTLIER-THRESHOLD          PIC 9(07)V9(06).
001500     05  H-CHG-OUTLIER-THRESHOLD      PIC 9(07)V9(04).
001600     05  H-FY-BEGIN-DATE              PIC 9(08).
001700     05  H-DISCHARGE-DATE             PIC 9(08).
001800
001900 LINKAGE SECTION.
002000**************************************************************
002100*      THIS IS THE BILL-RECORD THAT WILL BE PASSED FROM      *
002200*      THE IRCAL___ PROGRAM                                  *
002300**************************************************************
002400 01  BILL-NEW-DATA.
002500         10  B-NPI10.
002600             15  B-NPI8             PIC X(08).
002700             15  B-NPI-FILLER       PIC X(02).
002800         10  B-PROVIDER-NO          PIC X(06).
002900         10  B-PATIENT-STATUS       PIC X(02).
003000         10  B-CMG-CODE             PIC X(05).
003100         10  B-LOS                  PIC 9(03).
003200         10  B-COV-DAYS             PIC 9(03).
003300         10  B-LTR-DAYS             PIC 9(02).
003400         10  B-SPEC-PAY-IND         PIC X(01).
003500         10  B-DISCHARGE-DATE.
003600             15  B-DISCHG-CC        PIC 9(02).
003700             15  B-DISCHG-YY        PIC 9(02).
003800             15  B-DISCHG-MM        PIC 9(02).
003900             15  B-DISCHG-DD        PIC 9(02).
004000         10  B-COV-CHARGES          PIC 9(07)V9(02).
004100         10  FILLER                 PIC X(11).
004200
004300***************************************************************
004400*    THIS DATA IS CALCULATED BY THIS IRCAL SUBROUTINE         *
004500*    AND PASSED BACK TO THE CALLING PROGRAM                   *
004600*            RETURN CODE VALUES (PPS-RTC)                     *
004700*                                                             *
004800*     ****   PPS-RTC 00-49 = HOW THE BILL WAS PAID            *
004900*              00 = PAID NORMAL CMG PAYMENT WITHOUT OUTLIER   *
005000*                                                             *
005100*              01 = PAID NORMAL CMG PAYMENT WITH OUTLIER      *
005200*                                                             *
005300*              02 = TRANSFER PAID ON A PERDIEM BASIS WITHOUT  *
005400*                   OUTLIER                                   *
005500*              03 = TRANSFER PAID ON A PERDIEM BASIS WITH     *
005600*                   OUTLIER                                   *
005700*              04 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *
005800*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *
005900*                   WITHOUT OUTLIER                           *
006000*              05 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *
006100*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *
006200*                   WITH OUTLIER                              *
006300*              06 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *
006400*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *
006500*                   RATE -- WITHOUT OUTLIER                   *
006600*              07 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *
006700*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *
006800*                   RATE -- WITH OUTLIER                      *
006900*       **** NEW RT CODES FOR PAYMENT WITH PENALTIES          *
007000*              10 = PAID NORMAL CMG PAYMENT WITH PENALTY      *
007100*                   WITHOUT OUTLIER                           *
007200*              11 = PAID NORMAL CMG PAYMENT WITH PENALTY      *
007300*                   WITH OUTLIER                              *
007400*              12 = TRANSFER PAID ON A PERDIEM BASIS WITH     *
007500*                   PENALTY WITHOUT OUTLIER                   *
007600*              13 = TRANSFER PAID ON A PERDIEM BASIS WITH     *
007700*                   PENALTY WITH OUTLIER                      *
007800*              14 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *
007900*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *
008000*                   WITH PENALTY WITHOUT OUTLIER              *
008100*              15 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *
008200*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *
008300*                   WITH PENALTY WITH OUTLIER                 *
008400*              16 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *
008500*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *
008600*                   RATE -- WITH PENALTY WITHOUT OUTLIER      *
008700*              17 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *
008800*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *
008900*                   RATE -- WITH PENALTY WITH OUTLIER         *
009000*                                                             *
009100*      ****  PPS-RTC 50-99 = WHY THE BILL WAS NOT PAID        *
009200*              50 = PROVIDER SPECIFIC RATE NOT NUMERIC        *
009300*              51 = PROVIDER RECORD TERMINATED                *
009400*              52 = INVALID WAGE INDEX                        *
009500*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *
009600*              54 = CMG ON CLAIM NOT FOUND IN TABLE           *
009700*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *
009800*                                      OR                     *
009900*                   DISCHARGE DATE < MSA EFF START DATE       *
010000*                   FOR PPS                                   *
010100*              56 = INVALID LENGTH OF STAY                    *
010200*              57 = PROVIDER SPECIFIC RATE ZERO WHEN BLENDED  *
010300*                   PAYMENT REQUESTED                         *
010400*              58 = TOTAL COVERED CHARGES NOT NUMERIC         *
010500*              59 = PROVIDER SPECIFIC RECORD NOT FOUND        *
010600*              60 = MSA WAGE INDEX RECORD NOT FOUND           *
010700*              61 = LIFETIME RESERVE DAYS NOT NUMERIC         *
010800*                   OR BILL-LTR-DAYS > 60                     *
010900*              62 = INVALID NUMBER OF COVERED DAYS            *
011000*              65 = OPERATING COST-TO-CHARGE RATIO NOT NUMERIC*
011100*              67 = COST OUTLIER WITH LOS > COVERED DAYS      *
011200*                   OR COST OUTLIER THRESHOLD CALCULATION     *
011300*              72 = INVALID BLEND INDICATOR (NOT 3 OR 4)      *
011400*              73 = DISCHARGED BEFORE PROVIDER FY BEGIN       *
011500*              74 = PROVIDER FY BEGIN DATE NOT IN 2002        *
011600***************************************************************
011700 01  PPS-DATA-ALL.
011800     05  PPS-RTC                      PIC 9(02).
011900     05  PPS-DATA.
012000         10  PPS-MSA                  PIC X(04).
012100         10  PPS-WAGE-INDEX           PIC 9(02)V9(04).
012200         10  PPS-AVG-LOS              PIC 9(02).
012300         10  PPS-RELATIVE-WGT         PIC 9(01)V9(04).
012400         10  PPS-TOTAL-PAY-AMT        PIC 9(07)V9(02).
012500         10  PPS-FED-PAY-AMT          PIC 9(07)V9(02).
012600         10  PPS-FAC-SPEC-PAY-AMT     PIC 9(07)V9(02).
012700         10  PPS-OUTLIER-PAY-AMT      PIC 9(07)V9(02).
012800         10  PPS-LIP-PAY-AMT          PIC 9(07)V9(02).
012900         10  PPS-LIP-PCT              PIC 9(01)V9(04).
013000         10  PPS-LOS                  PIC 9(03).
013100         10  PPS-REG-DAYS-USED        PIC 9(03).
013200         10  PPS-LTR-DAYS-USED        PIC 9(03).
013300         10  PPS-TRANSFER-PCT         PIC 9(01)V9(04).
013400         10  PPS-FAC-SPEC-RT-PREBLEND PIC 9(05)V9(02).
013500         10  PPS-STANDARD-PAY-AMT     PIC 9(07)V9(02).
013600         10  PPS-FAC-COSTS            PIC 9(07)V9(02).
013700         10  PPS-OUTLIER-THRESHOLD    PIC 9(07)V9(02).
013800         10  PPS-CHG-OUTLIER-THRESHOLD PIC 9(07)V9(02).
013900         10  PPS-TOTAL-PENALTY-AMT    PIC 9(07)V9(02).
014000         10  PPS-FED-PENALTY-AMT      PIC 9(07)V9(02).
014100         10  PPS-LIP-PENALTY-AMT      PIC 9(07)V9(02).
014200         10  PPS-OUT-PENALTY-AMT      PIC 9(07)V9(02).
014300         10  PPS-SUBM-CMG-CODE        PIC X(05).
014400         10  PPS-CMG-CODE-REDEF REDEFINES PPS-SUBM-CMG-CODE.
014500            15  PPS-CMG-ALPHA         PIC X(01).
014600            15  PPS-CMG-NUMERIC.
014700               20  PPS-CMG-RIC        PIC X(02).
014800               20  FILLER             PIC X(02).
014900         10  PPS-PRICED-CMG-CODE      PIC X(05).
015000         10  PPS-CALC-VERS-CD         PIC X(05).
015100         10  PPS-CBSA                 PIC X(05).
015200         10  FILLER                   PIC X(08).
015300     05  PPS-OTHER-DATA.
015400         10  PPS-NAT-LABOR-PCT        PIC 9(01)V9(05).
015500         10  PPS-NAT-NONLABOR-PCT     PIC 9(01)V9(05).
015600         10  PPS-NAT-THRESHOLD-ADJ    PIC 9(05)V9(02).
015700         10  PPS-BDGT-NEUT-CONV-AMT   PIC 9(05)V9(02).
015800         10  PPS-FED-RATE-PCT         PIC 9(01)V9(04).
015900         10  PPS-FAC-RATE-PCT         PIC 9(01)V9(04).
016000         10  PPS-RURAL-ADJUSTMENT     PIC 9(01)V9(04).
016100         10  PPS-TEACH-PAY-AMT        PIC 9(07)V9(02).
016200         10  PPS-TEACH-PENALTY-AMT    PIC 9(07)V9(02).
016300         10  FILLER                   PIC X(02).
016400     05  PPS-PC-DATA.
016500         10  PPS-COT-IND              PIC X(01).
016600         10  FILLER                   PIC X(20).
016700
016800******************************************************************
016900*            THESE ARE THE VERSIONS OF THE IRDRV___
017000*           PROGRAMS THAT WILL BE PASSED BACK----
017100*          ASSOCIATED WITH THE BILL BEING PROCESSED
017200******************************************************************
017300 01  PRICER-OPT-VERS-SW.
017400     05  PRICER-OPTION-SW          PIC X(01).
017500         88  ALL-TABLES-PASSED          VALUE 'A'.
017600         88  PROV-RECORD-PASSED         VALUE 'P'.
017700     05  PPS-VERSIONS.
017800         10  PPDRV-VERSION         PIC X(05).
017900
018000**************************************************************
018100*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BY        *
018200*      THE IRCAL___ PROGRAM                                  *
018300**************************************************************
018400 01  PROV-NEW-HOLD.
018500     02  PROV-NEWREC-HOLD1.
018600         05  P-NEW-NPI10.
018700             10  P-NEW-NPI8             PIC X(08).
018800             10  P-NEW-NPI-FILLER       PIC X(02).
018900         05  P-NEW-PROVIDER-NO.
019000             10  P-NEW-STATE            PIC 9(02).
019100             10  FILLER                 PIC X(04).
019200         05  P-NEW-DATE-DATA.
019300             10  P-NEW-EFF-DATE.
019400                 15  P-NEW-EFF-DT-CC    PIC 9(02).
019500                 15  P-NEW-EFF-DT-YY    PIC 9(02).
019600                 15  P-NEW-EFF-DT-MM    PIC 9(02).
019700                 15  P-NEW-EFF-DT-DD    PIC 9(02).
019800             10  P-NEW-FY-BEGIN-DATE.
019900                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).
020000                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).
020100                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).
020200                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).
020300             10  P-NEW-REPORT-DATE.
020400                 15  P-NEW-REPORT-DT-CC PIC 9(02).
020500                 15  P-NEW-REPORT-DT-YY PIC 9(02).
020600                 15  P-NEW-REPORT-DT-MM PIC 9(02).
020700                 15  P-NEW-REPORT-DT-DD PIC 9(02).
020800             10  P-NEW-TERMINATION-DATE.
020900                 15  P-NEW-TERM-DT-CC   PIC 9(02).
021000                 15  P-NEW-TERM-DT-YY   PIC 9(02).
021100                 15  P-NEW-TERM-DT-MM   PIC 9(02).
021200                 15  P-NEW-TERM-DT-DD   PIC 9(02).
021300         05  P-NEW-WAIVER-CODE          PIC X(01).
021400             88  P-NEW-WAIVER-STATE       VALUE 'Y'.
021500         05  P-NEW-INTER-NO             PIC 9(05).
021600         05  P-NEW-PROVIDER-TYPE        PIC X(02).
021700         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).
021800         05  P-NEW-CURRENT-DIV   REDEFINES
021900                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).
022000         05  P-NEW-MSA-DATA.
022100             10  P-NEW-CHG-CODE-INDEX       PIC X.
022200             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT.
022300             10  P-NEW-GEO-LOC-MSA9   REDEFINES
022400                             P-NEW-GEO-LOC-MSAX  PIC 9(04).
022500             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT.
022600             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT.
022700             10  P-NEW-STAND-AMT-LOC-MSA9
022800                 REDEFINES P-NEW-STAND-AMT-LOC-MSA.
022900                 15  P-NEW-RURAL-1ST.
023000                     20  P-NEW-STAND-RURAL  PIC XX.
023100                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.
023200                 15  P-NEW-RURAL-2ND        PIC XX.
023300         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.
023400         05  P-NEW-LUGAR                    PIC X.
023500         05  P-NEW-TEMP-RELIEF-IND          PIC X.
023600         05  P-NEW-FED-PPS-BLEND-IND        PIC X.
023700         05  FILLER                         PIC X(05).
023800     02  PROV-NEWREC-HOLD2.
023900         05  P-NEW-VARIABLES.
024000             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).
024100             10  P-NEW-COLA              PIC  9(01)V9(03).
024200             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).
024300             10  P-NEW-BED-SIZE          PIC  9(05).
024400             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).
024500             10  P-NEW-CMI               PIC  9(01)V9(04).
024600             10  P-NEW-SSI-RATIO         PIC  V9(04).
024700             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).
024800             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).
024900             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).
025000             10  P-NEW-DSH-PERCENT       PIC  V9(04).
025100             10  P-NEW-FYE-DATE          PIC  X(08).
025200         05  P-NEW-CBSA-DATA.
025300             10  P-NEW-CBSA-SPEC-PAY-IND   PIC X.
025400             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.
025500             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.
025600             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.
025700             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.
025800             10  P-NEW-CBSA-STAND-AMT-LOC9
025900                 REDEFINES P-NEW-CBSA-STAND-AMT-LOC.
026000                 15  P-NEW-CBSA-RURAL-1ST.
026100                     20  P-NEW-CBSA-STAND-RURAL PIC 999.
026200                 15  P-NEW-CBSA-RURAL-2ND       PIC 99.
026300             10  P-NEW-CBSA-SPEC-WAGE-INDEX     PIC 9(02)V9(04).
026400     02  PROV-NEWREC-HOLD3.
026500         05  P-NEW-PASS-AMT-DATA.
026600             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.
026700             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.
026800             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.
026900             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.
027000         05  P-NEW-CAPI-DATA.
027100             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.
027200             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.
027300             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.
027400             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.
027500             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.
027600             15  P-NEW-CAPI-NEW-HOSP       PIC X.
027700             15  P-NEW-CAPI-IME            PIC 9V9999.
027800             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.
027900             15  P-VAL-BASED-PURCH-SCORE   PIC 9V999.
028000         05  FILLER                        PIC X(18).
028100******************************************************************
028200*                   THIS IS THE WAGE-INDEX
028300*          ASSOCIATED WITH THE BILL BEING PROCESSED
028400*
028500******************************************************************
028600 01  WAGE-NEW-INDEX-RECORD-CBSA.
028700     05  W-NEW-CBSA                    PIC X(5).
028800*       88  VALID-RURAL-CBSA    VALUE
028900*             '50001' '50007' '50016' '50020' '50031'
029000*             '50036' '50054' '50060' '50067' '50087'
029100*             '50089' '50091' '50092' '50100' '50104'
029200*             '50108' '50114' '50121' '50125' '50140'
029300*             '50145' '50152' '50164' '50170' '50192'
029400*             '50199' '50206' '50210' '50214' '50218'
029500*             '50222' '50225' '50226' '50231' '50234'
029600*             '50237' '50243' '50248' '50250' '50255'
029700*             '50256' '50257' '50260' '50261' '50262'
029800*             '50263' '50266' '50268' '50272' '50275'
029900*             '50281' '50286' '50293' '50313' '50314'
030000*             '50316' '50325' '50326' '50327' '50329'
030100*             '50336' '50344' '50352'.
030200     05  W-NEW-EFF-DATE-C              PIC X(8).
030300     05  W-NEW-WAGE-INDEX-C            PIC S9(02)V9(04).
030400
030500 PROCEDURE DIVISION  USING BILL-NEW-DATA
030600                           PPS-DATA-ALL
030700                           PRICER-OPT-VERS-SW
030800                           PROV-NEW-HOLD
030900                           WAGE-NEW-INDEX-RECORD-CBSA.
031000***************************************************************
031100*    PROCESSING:                                              *
031200*        A. WILL PROCESS CLAIMS BASED ON DISCHARGE DATE       *
031300*        B. INITIALIZE IRCAL HOLD VARIABLES.                  *
031400*        C. EDIT THE DATA PASSED FROM THE CLAIM BEFORE        *
031500*           ATTEMPTING TO CALCULATE PPS. IF THIS CLAIM        *
031600*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *
031700*           GOBACK.                                           *
031800*        D. ASSEMBLE PRICING COMPONENTS.                      *
031900*        E. CALCULATE THE PRICE.                              *
032000*        F. CALCULATE OUTLIERS IF APPLICABLE.                 *
032100***************************************************************
032200
032300 0000-MAINLINE-CONTROL.
032400
032700     PERFORM 0100-INITIAL-ROUTINE
032800        THRU 0100-EXIT.
032900
033000     PERFORM 1000-EDIT-THE-BILL-INFO
033100        THRU 1000-EXIT.
033200
033300     IF PPS-RTC = 00
033400        PERFORM 1700-EDIT-CMG-CODE
033500           THRU 1700-EXIT.
033600
033700     IF PPS-RTC = 00
033800        PERFORM 2000-ASSEMBLE-PPS-VARIABLES
033900           THRU 2000-EXIT.
034000
034100     IF PPS-RTC = 00
034200        PERFORM 3000-CALC-PAYMENT
034300           THRU 3000-EXIT
034400        PERFORM 3500-CONTINUE-CALC
034500           THRU 3500-EXIT
034600        PERFORM 4000-CALC-OUTLIER
034700           THRU 4000-EXIT
034800        PERFORM 5000-FINAL-PAYMENTS
034900           THRU 5000-EXIT.
035000
035100     PERFORM 9000-MOVE-RESULTS
035200        THRU 9000-EXIT.
035300
035400     GOBACK.
035500
035600 0100-INITIAL-ROUTINE.
035700
035800     MOVE ZEROS TO PPS-RTC.
035900     INITIALIZE PPS-DATA.
036000     INITIALIZE PPS-OTHER-DATA.
036100     INITIALIZE HOLD-PPS-COMPONENTS.
036200     MOVE 'N'   TO SW-XFER-CASE.
036300***************************************************************
036400*    UPDATE THE VALUES BELOW FOR EACH FY RELEASE              *
036500*     - VALUES PER POLICY                                     *
036600***************************************************************
036700     MOVE .72700 TO PPS-NAT-LABOR-PCT.
036800     MOVE .27300 TO PPS-NAT-NONLABOR-PCT.
036900     MOVE  9300  TO PPS-NAT-THRESHOLD-ADJ.
037000     IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'
037100        MOVE 16489  TO PPS-BDGT-NEUT-CONV-AMT
037200     ELSE
037300        MOVE 16167  TO PPS-BDGT-NEUT-CONV-AMT
037400     END-IF.
037500
037600 0100-EXIT.
037700      EXIT.
037800
037900 1000-EDIT-THE-BILL-INFO.
038000***************************************************************
038100*    BILL DATA EDITS IF ANY FAIL SET PPS-RTC                  *
038200*    AND DO NOT ATTEMPT TO PRICE.                             *
038300***************************************************************
038400
038500     MOVE B-CMG-CODE TO PPS-SUBM-CMG-CODE.
038600
038700     IF (B-LOS NUMERIC) AND (B-LOS > 0)
038800        MOVE B-LOS TO H-LOS
038900     ELSE
039000        IF B-LOS = 0
039100           MOVE 1 TO H-LOS
039200        ELSE
039300           MOVE 56 TO PPS-RTC.
039400
039500     MOVE P-NEW-FY-BEGIN-DATE TO H-FY-BEGIN-DATE.
039600     IF H-FY-BEGIN-DATE (5:2) < 11
039700       COMPUTE H-FY-BEGIN-DATE = H-FY-BEGIN-DATE + 10200
039800     ELSE
039900       COMPUTE H-FY-BEGIN-DATE = H-FY-BEGIN-DATE + 19000.
040000     MOVE B-DISCHARGE-DATE TO H-DISCHARGE-DATE.
040100     IF (H-DISCHARGE-DATE > H-FY-BEGIN-DATE)
040200        OR (P-NEW-FY-BEGIN-DATE > 20020930 AND
040300            P-NEW-FY-BEGIN-DATE < 20030101)
040400        MOVE '4' TO P-NEW-FED-PPS-BLEND-IND.
040500     IF P-NEW-FY-BEGIN-DATE > 20011231
040600        IF (P-NEW-FY-BEGIN-DATE <= B-DISCHARGE-DATE)
040700           IF P-NEW-FED-PPS-BLEND-IND = '4'
040800              MOVE 1.0000 TO PPS-FED-RATE-PCT
040900              MOVE 0.0000 TO PPS-FAC-RATE-PCT
041000           ELSE
041100             IF P-NEW-FED-PPS-BLEND-IND = '3'
041200                MOVE .6667 TO PPS-FED-RATE-PCT
041300                MOVE .3333 TO PPS-FAC-RATE-PCT
041400             ELSE
041500               MOVE 72 TO PPS-RTC
041600        ELSE
041700           MOVE 73 TO PPS-RTC
041800     ELSE
041900        MOVE 74 TO PPS-RTC.
042000
042100     IF PPS-RTC = 00
042200       IF P-NEW-WAIVER-STATE
042300          MOVE 53 TO PPS-RTC.
042400
042500     IF PPS-RTC = 00
042600         IF ((B-DISCHARGE-DATE < P-NEW-EFF-DATE) OR
042700            (B-DISCHARGE-DATE < W-NEW-EFF-DATE-C))
042800            MOVE 55 TO PPS-RTC.
042900
043000     IF PPS-RTC = 00
043100         IF P-NEW-TERMINATION-DATE > 00000000
043200            IF B-DISCHARGE-DATE >= P-NEW-TERMINATION-DATE
043300               MOVE 51 TO PPS-RTC.
043400
043500     IF PPS-RTC = 00
043600         IF B-COV-CHARGES NOT NUMERIC
043700            MOVE 58 TO PPS-RTC.
043800
043900     IF PPS-RTC = 00
044000        IF B-LTR-DAYS NOT NUMERIC OR B-LTR-DAYS > 60
044100           MOVE 61 TO PPS-RTC
044200        ELSE
044300           MOVE B-LTR-DAYS TO PPS-LTR-DAYS-USED.
044400
044500     IF PPS-RTC = 00
044600        IF B-COV-DAYS NOT NUMERIC
044700             MOVE 62 TO PPS-RTC
044800        ELSE
044900          IF B-COV-DAYS = 0 AND H-LOS > 0
045000             MOVE 62 TO PPS-RTC.
045100
045200     IF PPS-RTC = 00
045300        IF B-LTR-DAYS  > B-COV-DAYS
045400           MOVE 62 TO PPS-RTC
045500        ELSE
045600           COMPUTE PPS-REG-DAYS-USED = B-COV-DAYS - B-LTR-DAYS.
045700
045800     IF PPS-RTC = 00
045900        IF PPS-REG-DAYS-USED > 0
046000           IF PPS-REG-DAYS-USED > H-LOS
046100              MOVE H-LOS TO PPS-REG-DAYS-USED
046200           ELSE
046300              NEXT SENTENCE
046400        ELSE
046500           IF B-LTR-DAYS > H-LOS
046600              MOVE H-LOS TO PPS-LTR-DAYS-USED
046700           ELSE
046800              MOVE B-LTR-DAYS TO PPS-LTR-DAYS-USED.
046900
047000 1000-EXIT.
047100      EXIT.
047200
047300***************************************************************
047400*    FINDS THE CMG CODE IN THE TABLE                          *
047500***************************************************************
047600 1700-EDIT-CMG-CODE.
047700* 01/2010 - ADDED 5001 PER C.R. # 6699
047800
047900     IF PPS-CMG-NUMERIC = '9999' OR '5001'
048000        NEXT SENTENCE
048100     ELSE
048200        IF PPS-CMG-NUMERIC < '2103'
048300           NEXT SENTENCE
048400        ELSE
048500           MOVE 54 TO PPS-RTC.
048600
048700     IF PPS-RTC = 00
048800        SEARCH ALL CMG-DATA
048900           AT END
049000             MOVE 54 TO PPS-RTC
049100        WHEN CMG-NUM (DX6) = PPS-CMG-NUMERIC
049200             PERFORM 1750-FIND-VALUE
049300                THRU 1750-EXIT
049400        END-SEARCH.
049500
049600 1700-EXIT.
049700      EXIT.
049800
049900***************************************************************
050000*    FINDS THE VALUE IN THE CMG CODE IN THE TABLE             *
050100***************************************************************
050200 1750-FIND-VALUE.
050300
050400      IF PPS-CMG-ALPHA = 'A'
050500         MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
050600         MOVE A-LOS-TABLE (DX6) TO PPS-AVG-LOS
050700      ELSE
050800         IF PPS-CMG-ALPHA = 'B'
050900            MOVE B-REL-WGT (DX6) TO PPS-RELATIVE-WGT
051000            MOVE B-LOS-TABLE (DX6) TO PPS-AVG-LOS
051100         ELSE
051200            IF PPS-CMG-ALPHA = 'C'
051300               MOVE C-REL-WGT (DX6) TO PPS-RELATIVE-WGT
051400               MOVE C-LOS-TABLE (DX6) TO PPS-AVG-LOS
051500            ELSE
051600               IF PPS-CMG-ALPHA = 'D'
051700                  MOVE D-REL-WGT (DX6) TO PPS-RELATIVE-WGT
051800                  MOVE D-LOS-TABLE (DX6) TO PPS-AVG-LOS
051900               ELSE
052000                  MOVE 54 TO PPS-RTC.
052100
052200 1750-EXIT.
052300      EXIT.
052400
052500***************************************************************
052600*    THE APPROPRIATE SET OF THESE PPS VARIABLES ARE SELECTED  *
052700*    DEPENDING ON THE BILL DISCHARGE DATE AND EFFECTIVE DATE  *
052800*    OF THAT VARIABLE.                                        *
052900***************************************************************
053000***  GET THE PROVIDER SPECIFIC VARIABLE AND WAGE INDEX
053100***************************************************************
053200 2000-ASSEMBLE-PPS-VARIABLES.
053300
053400     IF P-NEW-FAC-SPEC-RATE NUMERIC
053500        MOVE P-NEW-FAC-SPEC-RATE TO PPS-FAC-SPEC-RT-PREBLEND
053600     ELSE
053700        MOVE 50 TO PPS-RTC
053800        GO TO 2000-EXIT.
053900
054000     IF P-NEW-FED-PPS-BLEND-IND = '3'
054100        IF PPS-FAC-SPEC-RT-PREBLEND = 0
054200          MOVE 57 TO PPS-RTC
054300          GO TO 2000-EXIT.
054400
054500     IF W-NEW-WAGE-INDEX-C NUMERIC
054600            AND W-NEW-WAGE-INDEX-C > 0
054700        MOVE W-NEW-WAGE-INDEX-C TO PPS-WAGE-INDEX
054800     ELSE
054900        MOVE 52 TO PPS-RTC
055000        GO TO 2000-EXIT.
055100
055200     IF P-NEW-OPER-CSTCHG-RATIO NOT NUMERIC
055300        MOVE 65 TO PPS-RTC.
055400
055500 2000-EXIT.
055600      EXIT.
055700
055800***************************************************************
055900*    IF THE BILL DATA HAS PASSED ALL EDITS (RTC=00)           *
056000*        CALCULATE THE FEDERAL PORTION.                       *
056100*        CALCULATE THE HOSPITAL PORTION.                      *
056200*        CALCULATE THE COST-OUTLIER PORTION.                  *
056300*        CALCULATE THE LIP ADJUSTMENT PERCENTAGE.             *
056400*-------------------------------------------------------------*
056500*    NO CHANGE TO LIP FROM 2014 AT  .3177                     *
056600*    NO CHANGE TO TCH FROM 2014 AT 1.0163                     *
056700***************************************************************
056800 3000-CALC-PAYMENT.
056900
057000***  LIP ( LOW INCOME PATIENT ) CALCULATION                   *
057100
057200      COMPUTE H-WK-DSH = (P-NEW-SSI-RATIO
057300                           + P-NEW-MEDICAID-RATIO).
057400
057500      COMPUTE PPS-LIP-PCT ROUNDED =
057600            ((1 + H-WK-DSH) ** .3177) - 1.
057700
057800      COMPUTE H-TEACH-PCT ROUNDED =
057900            ((1 + P-NEW-CAPI-IME) ** 1.0163) - 1.
058000
058100****************************************************************
058200*  IF A TRANSFER CASE, CALCULATE THE STANDARD PAYMENT USING    *
058300*  THE PER DIEM IN THE CALCULATION.                            *
058301****************************************************************
058302     MOVE 'N'   TO SW-XFER-CASE.
058303     IF B-PATIENT-STATUS =
058304        '02' OR '03' OR '61' OR '62' OR '63' OR '64' OR
058305        '82' OR '83' OR '89' OR '90' OR '91' OR '92'
058306
058307        IF H-LOS < PPS-AVG-LOS
058308           COMPUTE PPS-STANDARD-PAY-AMT =
058309              (PPS-BDGT-NEUT-CONV-AMT / PPS-AVG-LOS)
058310              * (H-LOS + .5)
058320              * PPS-RELATIVE-WGT
058330
058340           MOVE PPS-SUBM-CMG-CODE TO PPS-PRICED-CMG-CODE
058350           MOVE 'Y'               TO SW-XFER-CASE
058360           GO   TO 3000-EXIT
058370         END-IF
058380     END-IF.
058390
058400     IF H-LOS > 3
058500        NEXT SENTENCE
058600     ELSE
058700        MOVE 'A5001' TO PPS-PRICED-CMG-CODE
058800        SET DX6 TO 96
058900        MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
059000        GO TO 3000-EXIT.
059100
059200     IF B-PATIENT-STATUS = '20'
059300        NEXT SENTENCE
059400     ELSE
059500        MOVE PPS-SUBM-CMG-CODE TO PPS-PRICED-CMG-CODE
059600        GO TO 3000-EXIT.
059700
059800     IF PPS-CMG-RIC = ('07' OR '08' OR '09')
059900        IF H-LOS < 14
060000           MOVE 'A5101' TO PPS-PRICED-CMG-CODE
060100           SET DX6 TO 97
060200           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
060300        ELSE
060400           MOVE 'A5102' TO PPS-PRICED-CMG-CODE
060500           SET DX6 TO 98
060600           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
060700     ELSE
060800        IF H-LOS < 16
060900           MOVE 'A5103' TO PPS-PRICED-CMG-CODE
061000           SET DX6 TO 99
061100           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT
061200        ELSE
061300           MOVE 'A5104' TO PPS-PRICED-CMG-CODE
061400           SET DX6 TO 100
061500           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT.
061600
061700 3000-EXIT.
061800      EXIT.
061900
062000 3500-CONTINUE-CALC.
062100****************************************************************
062200*  IF A NON-TRANSFER CASE, CALCULATE THE STANDARD PAYMENT      *
062300*  AS DONE NORMALLY.                                           *
062400****************************************************************
062500     IF SW-XFER-CASE = 'Y'
062600        CONTINUE
062700     ELSE
062800        COMPUTE PPS-STANDARD-PAY-AMT =
062900                PPS-RELATIVE-WGT *
063000                PPS-BDGT-NEUT-CONV-AMT
063100     END-IF.
063200
063300***************************************************************
063400*      CHANGE RURAL ADJUSTMENT AMOUNT IF NECESSARY            *
063500***************************************************************
063600     PERFORM 3510-CHECK-RURAL-ADJ         THRU 3510-EXIT.
063700
063800***************************************************************
063900*      CHANGE RURAL ADJUSTMENT BASED ON RELIEF INDICATOR      *
064000*       IF NECESSARY - PER CHANGE REQUEST                     *
064100***************************************************************
064200
064300     COMPUTE H-LABOR-PORTION =
064400        (PPS-STANDARD-PAY-AMT * PPS-NAT-LABOR-PCT)
064500          * PPS-WAGE-INDEX.
064600
064700     COMPUTE H-NONLABOR-PORTION =
064800        (PPS-STANDARD-PAY-AMT * PPS-NAT-NONLABOR-PCT).
064900
065000     COMPUTE PPS-FED-PAY-AMT ROUNDED =
065100        ((H-LABOR-PORTION + H-NONLABOR-PORTION) *
065200         PPS-RURAL-ADJUSTMENT).
065300
065400     COMPUTE PPS-LIP-PAY-AMT ROUNDED =
065500        (PPS-FED-PAY-AMT * PPS-LIP-PCT).
065600
065700     COMPUTE PPS-TEACH-PAY-AMT ROUNDED =
065800        (PPS-FED-PAY-AMT * H-TEACH-PCT).
065900
066000 3500-EXIT.
066100      EXIT.
066200
066300***************************************************************
066400* EFFECTIVE FY2018, REMOVED RURAL-TO-URBAN CODING             *
066500***************************************************************
066600 3510-CHECK-RURAL-ADJ.
066700
066800     MOVE 1.0000          TO PPS-RURAL-ADJUSTMENT
066900
067000     IF W-NEW-CBSA (1:3) = '   '
067100        MOVE 1.1490 TO PPS-RURAL-ADJUSTMENT
067200     ELSE
067300        MOVE 1.0000 TO PPS-RURAL-ADJUSTMENT.
067400
067500 3510-EXIT.
067600      EXIT.
067700
067800 4000-CALC-OUTLIER.
067900
068000     COMPUTE PPS-FAC-COSTS ROUNDED =
068100         (B-COV-CHARGES * P-NEW-OPER-CSTCHG-RATIO).
068200
068300     COMPUTE H-OUTLIER-LABOR-PORTION =
068400        (PPS-NAT-THRESHOLD-ADJ * PPS-NAT-LABOR-PCT)
068500              * PPS-WAGE-INDEX.
068600
068700     COMPUTE H-OUTLIER-NONLABOR-PORTION =
068800        (PPS-NAT-THRESHOLD-ADJ * PPS-NAT-NONLABOR-PCT).
068810
068820     COMPUTE H-FP-OUTLIER-THRESHOLD ROUNDED =
068830        ((H-OUTLIER-LABOR-PORTION + H-OUTLIER-NONLABOR-PORTION) *
068840         PPS-RURAL-ADJUSTMENT * (PPS-LIP-PCT + H-TEACH-PCT + 1)).
068850
068860     COMPUTE H-OUTLIER-THRESHOLD ROUNDED =
068870        (PPS-FED-PAY-AMT + H-FP-OUTLIER-THRESHOLD +
068880         PPS-LIP-PAY-AMT + PPS-TEACH-PAY-AMT).
068890
068900     IF PPS-FAC-COSTS > H-OUTLIER-THRESHOLD
069000        COMPUTE PPS-OUTLIER-PAY-AMT ROUNDED =
069100           ((PPS-FAC-COSTS - H-OUTLIER-THRESHOLD) * .8).
069200
069300     COMPUTE H-CHG-OUTLIER-THRESHOLD ROUNDED =
069400         H-OUTLIER-THRESHOLD / P-NEW-OPER-CSTCHG-RATIO.
069500
069600
069700 4000-EXIT.
069800      EXIT.
069900
070000 5000-FINAL-PAYMENTS.
070100
070200     IF B-SPEC-PAY-IND = '1' OR '3'
070300         MOVE ZEROES TO PPS-OUTLIER-PAY-AMT.
070400
070500     IF PPS-FED-RATE-PCT = 1.0000
070600         MOVE 0 TO PPS-FAC-SPEC-PAY-AMT
070700     ELSE
070800         COMPUTE PPS-FED-PAY-AMT ROUNDED =
070900           (PPS-FED-RATE-PCT * PPS-FED-PAY-AMT)
071000         COMPUTE PPS-FAC-SPEC-PAY-AMT ROUNDED =
071100           (PPS-FAC-RATE-PCT * PPS-FAC-SPEC-RT-PREBLEND)
071200         COMPUTE PPS-OUTLIER-PAY-AMT ROUNDED =
071300           (PPS-FED-RATE-PCT * PPS-OUTLIER-PAY-AMT)
071400         COMPUTE PPS-TEACH-PAY-AMT ROUNDED =
071500           (PPS-FED-RATE-PCT * PPS-TEACH-PAY-AMT)
071600         COMPUTE PPS-LIP-PAY-AMT ROUNDED =
071700           (PPS-FED-RATE-PCT * PPS-LIP-PAY-AMT).
071800
071900     COMPUTE PPS-TOTAL-PAY-AMT ROUNDED =
072000        (PPS-FED-PAY-AMT + PPS-FAC-SPEC-PAY-AMT
072100         + PPS-OUTLIER-PAY-AMT + PPS-LIP-PAY-AMT +
072200         PPS-TEACH-PAY-AMT).
072300
072400     IF PPS-FED-RATE-PCT = 1.0000
072500        IF PPS-TRANSFER-PCT = 1.0000
072600           IF PPS-OUTLIER-PAY-AMT > 0.0
072700              MOVE 01 TO PPS-RTC
072800           ELSE
072900              MOVE 00 TO PPS-RTC
073000        ELSE
073100           IF PPS-OUTLIER-PAY-AMT > 0.0
073200              MOVE 03 TO PPS-RTC
073300           ELSE
073400              MOVE 02 TO PPS-RTC
073500     ELSE
073600        IF PPS-TRANSFER-PCT = 1.0000
073700           IF PPS-OUTLIER-PAY-AMT > 0.0
073800              MOVE 05 TO PPS-RTC
073900           ELSE
074000              MOVE 04 TO PPS-RTC
074100        ELSE
074200           IF PPS-OUTLIER-PAY-AMT > 0.0
074300              MOVE 07 TO PPS-RTC
074400           ELSE
074500              MOVE 06 TO PPS-RTC.
074600
074700     IF B-SPEC-PAY-IND = '2' OR '3'
074800        COMPUTE PPS-RTC = PPS-RTC + 10.
074900     IF PPS-RTC = (01 OR 03 OR 05 OR 07
075000                OR 11 OR 13 OR 15 OR 17)
075100        IF ((PPS-REG-DAYS-USED + PPS-LTR-DAYS-USED) < H-LOS)
075200           OR PPS-COT-IND = 'Y'
075300            MOVE 67 TO PPS-RTC.
075400
075500 5000-EXIT.
075600      EXIT.
075700
075800 9000-MOVE-RESULTS.
075900
076000     IF PPS-RTC < 50
076100      MOVE H-LOS                   TO  PPS-LOS
076200      MOVE H-OUTLIER-THRESHOLD     TO  PPS-OUTLIER-THRESHOLD
076300      MOVE H-CHG-OUTLIER-THRESHOLD TO PPS-CHG-OUTLIER-THRESHOLD
076400      MOVE W-NEW-CBSA              TO  PPS-CBSA
076500      MOVE 'V20.0'                 TO  PPS-CALC-VERS-CD
076600     ELSE
076700       INITIALIZE PPS-DATA
076800       INITIALIZE PPS-OTHER-DATA
076900       MOVE 'V20.0'                TO  PPS-CALC-VERS-CD.
077000
077100     IF PPS-RTC = 67
077200       MOVE H-CHG-OUTLIER-THRESHOLD TO PPS-CHG-OUTLIER-THRESHOLD.
077300
077400 9000-EXIT.
077500      EXIT.
077600***************************************************************
077700******        L A S T   S O U R C E   S T A T E M E N T   *****
077800***************************************************************
