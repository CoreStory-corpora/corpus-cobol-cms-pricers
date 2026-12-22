000100 IDENTIFICATION DIVISION.                                         00010003
000200 PROGRAM-ID.           IRCAL051.                                  00020003
000300*AUTHOR.            ED FRANEY.                                    00030003
000400*REMARKS.                CMS.                                     00040003
000500*       EFFECTIVE OCT 1 2004                                      00050003
000600 DATE-COMPILED.                                                   00060003
000700 ENVIRONMENT DIVISION.                                            00070003
000800 CONFIGURATION SECTION.                                           00080003
000900 SOURCE-COMPUTER.            IBM-370.                             00090003
001000 OBJECT-COMPUTER.            IBM-370.                             00100003
001100 INPUT-OUTPUT  SECTION.                                           00110003
001200 FILE-CONTROL.                                                    00120003
001300                                                                  00130003
001400 DATA DIVISION.                                                   00140003
001500 FILE SECTION.                                                    00150003
001600                                                                  00160003
001700 WORKING-STORAGE SECTION.                                         00170003
001800 01  W-STORAGE-REF                  PIC X(46)  VALUE              00180003
001900     'IRCAL051      - W O R K I N G   S T O R A G E'.             00190003
002000 01  CAL-VERSION                    PIC X(05)  VALUE 'C05.1'.     00200003
002100                                                                  00210003
002200***************************************************************   00220003
002300*    LAYUP TABLE AREA FOR FY2005 CMGS                         *   00230003
002400*    EFFECTIVE DATE OF OCTOBER 1, 2004                        *   00240003
002500***************************************************************   00250003
002600 01  CMG-TABLE.                                                   00260003
002700     05  CMG-TABLE-DATA.                                          00270003
002800       10  FILLER                  PIC X(32) VALUE                00280003
002900         '01010477804279040780385910090608'.                      00290003
003000       10  FILLER                  PIC X(32) VALUE                00300003
003100         '01020650605827055530525511121010'.                      00310003
003200       10  FILLER                  PIC X(32) VALUE                00320003
003300         '01030829607430070800670014121212'.                      00330003
003400       10  FILLER                  PIC X(32) VALUE                00340003
003500         '01040900708067076870727517131213'.                      00350003
003600       10  FILLER                  PIC X(32) VALUE                00360003
003700         '01051133910155096770915816171515'.                      00370003
003800       10  FILLER                  PIC X(32) VALUE                00380003
003900         '01061395112494119051126718181818'.                      00390003
004000       10  FILLER                  PIC X(32) VALUE                00400003
004100         '01071615914472137901305017202121'.                      00410003
004200       10  FILLER                  PIC X(32) VALUE                00420003
004300         '01081747715653149151411525272223'.                      00430003
004400       10  FILLER                  PIC X(32) VALUE                00440003
004500         '01091890116928161301526524242224'.                      00450003
004600       10  FILLER                  PIC X(32) VALUE                00460003
004700         '01102027518159173031637529252726'.                      00470003
004800       10  FILLER                  PIC X(32) VALUE                00480003
004900         '01112088918709178271687129262427'.                      00490003
005000       10  FILLER                  PIC X(32) VALUE                00500003
005100         '01122478222195211492001540333031'.                      00510003
005200       10  FILLER                  PIC X(32) VALUE                00520003
005300         '01132237520040190951807130272728'.                      00530003
005400       10  FILLER                  PIC X(32) VALUE                00540003
005500         '01142730224452233002205037343233'.                      00550003
005600       10  FILLER                  PIC X(32) VALUE                00560003
005700         '02010768907276067240617013141411'.                      00570003
005800       10  FILLER                  PIC X(32) VALUE                00580003
005900         '02021118110581097780897318161716'.                      00590003
006000       10  FILLER                  PIC X(32) VALUE                00600003
006100         '02031307712375114361049519201918'.                      00610003
006200       10  FILLER                  PIC X(32) VALUE                00620003
006300         '02041653415646144591326924232222'.                      00630003
006400       10  FILLER                  PIC X(32) VALUE                00640003
006500         '02052510023752219492014344363531'.                      00650003
006600       10  FILLER                  PIC X(32) VALUE                00660003
006700         '03010965508239078950719514141213'.                      00670003
006800       10  FILLER                  PIC X(32) VALUE                00680003
006900         '03021367811672111841019419171716'.                      00690003
007000       10  FILLER                  PIC X(32) VALUE                00700003
007100         '03031875216002153341397623232222'.                      00710003
007200       10  FILLER                  PIC X(32) VALUE                00720003
007300         '03042791123817228242080144323431'.                      00730003
007400       10  FILLER                  PIC X(32) VALUE                00740003
007500         '04010928208716082220690815151614'.                      00750003
007600       10  FILLER                  PIC X(32) VALUE                00760003
007700         '04021421113344125881057621182219'.                      00770003
007800       10  FILLER                  PIC X(32) VALUE                00780003
007900         '04032348522052208021747832323130'.                      00790003
008000       10  FILLER                  PIC X(32) VALUE                00800003
008100         '04043522733078312032621646436240'.                      00810003
008200       10  FILLER                  PIC X(32) VALUE                00820003
008300         '05010759006975062300536312131010'.                      00830003
008400       10  FILLER                  PIC X(32) VALUE                00840003
008500         '05020945808691077630668315171012'.                      00850003
008600       10  FILLER                  PIC X(32) VALUE                00860003
008700         '05031161310672095330820617171514'.                      00870003
008800       10  FILLER                  PIC X(32) VALUE                00880003
008900         '05041675915400137571184223212119'.                      00890003
009000       10  FILLER                  PIC X(32) VALUE                00900003
009100         '05052531423261207781788731312928'.                      00910003
009200       10  FILLER                  PIC X(32) VALUE                00920003
009300         '06010879406750066090594914131212'.                      00930003
009400       10  FILLER                  PIC X(32) VALUE                00940003
009500         '06021197909195090030810515151415'.                      00950003
009600       10  FILLER                  PIC X(32) VALUE                00960003
009700         '06031536811796115501039721181818'.                      00970003
009800       10  FILLER                  PIC X(32) VALUE                00980003
009900         '06042004515386150651356131242523'.                      00990003
010000       10  FILLER                  PIC X(32) VALUE                01000003
010100         '07010701507006067100596013131211'.                      01010003
010200       10  FILLER                  PIC X(32) VALUE                01020003
010300         '07020926409251088610787015151614'.                      01030003
010400       10  FILLER                  PIC X(32) VALUE                01040003
010500         '07031097710962105000932618171716'.                      01050003
010600       10  FILLER                  PIC X(32) VALUE                01060003
010700         '07041248812471119451060914201918'.                      01070003
010800       10  FILLER                  PIC X(32) VALUE                01080003
010900         '07051476014740141191254020222221'.                      01090003
011000       10  FILLER                  PIC X(32) VALUE                01100003
011100         '08010490904696045180389009090808'.                      01110003
011200       10  FILLER                  PIC X(32) VALUE                01120003
011300         '08020566705421052160449010100909'.                      01130003
011400       10  FILLER                  PIC X(32) VALUE                01140003
011500         '08030695606654064020551109111110'.                      01150003
011600       10  FILLER                  PIC X(32) VALUE                01160003
011700         '08040928408881085450735615141412'.                      01170003
011800       10  FILLER                  PIC X(32) VALUE                01180003
011900         '08051002709593092290794516161414'.                      01190003
012000       10  FILLER                  PIC X(32) VALUE                01200003
012100         '08061368113088125921084021201918'.                      01210003
012200       10  FILLER                  PIC X(32) VALUE                01220003
012300         '09010698806390060250521312111111'.                      01230003
012400       10  FILLER                  PIC X(32) VALUE                01240003
012500         '09020949608684081870708415151413'.                      01250003
012600       10  FILLER                  PIC X(32) VALUE                01260003
012700         '09031198710961103340894218181716'.                      01270003
012800       10  FILLER                  PIC X(32) VALUE                01280003
012900         '09041627214880140291213823232321'.                      01290003
013000       10  FILLER                  PIC X(32) VALUE                01300003
013100         '10010782107821071530652313131213'.                      01310003
013200       10  FILLER                  PIC X(32) VALUE                01320003
013300         '10020999809998091440833915151415'.                      01330003
013400       10  FILLER                  PIC X(32) VALUE                01340003
013500         '10031222912229111851020018171718'.                      01350003
013600       10  FILLER                  PIC X(32) VALUE                01360003
013700         '10041426414264130461189720201919'.                      01370003
013800       10  FILLER                  PIC X(32) VALUE                01380003
013900         '10051758817588160861467021252323'.                      01390003
014000       10  FILLER                  PIC X(32) VALUE                01400003
014100         '11011262107683071490663118111312'.                      01410003
014200       10  FILLER                  PIC X(32) VALUE                01420003
014300         '11021953411892110641026325181718'.                      01430003
014400       10  FILLER                  PIC X(32) VALUE                01440003
014500         '11032654316159150341394533232225'.                      01450003
014600       10  FILLER                  PIC X(32) VALUE                01460003
014700         '12010721905429051030459613101109'.                      01470003
014800       10  FILLER                  PIC X(32) VALUE                01480003
014900         '12020928406983065630591116111313'.                      01490003
015000       10  FILLER                  PIC X(32) VALUE                01500003
015100         '12031077108101076140685818151413'.                      01510003
015200       10  FILLER                  PIC X(32) VALUE                01520003
015300         '12041395010492098610888222191617'.                      01530003
015400       10  FILLER                  PIC X(32) VALUE                01540003
015500         '12051787413443126341138027212120'.                      01550003
015600       10  FILLER                  PIC X(32) VALUE                01560003
015700         '13010771906522064340556613141311'.                      01570003
015800       10  FILLER                  PIC X(32) VALUE                01580003
015900         '13020988208349082370712616141414'.                      01590003
016000       10  FILLER                  PIC X(32) VALUE                01600003
016100         '13031313211095109450946920181617'.                      01610003
016200       10  FILLER                  PIC X(32) VALUE                01620003
016300         '13041866215768155551345725252922'.                      01630003
016400       10  FILLER                  PIC X(32) VALUE                01640003
016500         '14010719006433057220515615121111'.                      01650003
016600       10  FILLER                  PIC X(32) VALUE                01660003
016700         '14020990208858078800710113151313'.                      01670003
016800       10  FILLER                  PIC X(32) VALUE                01680003
016900         '14031297511608103250930521191616'.                      01690003
017000       10  FILLER                  PIC X(32) VALUE                01700003
017100         '14041801316115143351291830242120'.                      01710003
017200       10  FILLER                  PIC X(32) VALUE                01720003
017300         '15010803207633069260661515131313'.                      01730003
017400       10  FILLER                  PIC X(32) VALUE                01740003
017500         '15021026809758088550845717171415'.                      01750003
017600       10  FILLER                  PIC X(32) VALUE                01760003
017700         '15031324212584114191090621201818'.                      01770003
017800       10  FILLER                  PIC X(32) VALUE                01780003
017900         '15042059819575177631696530283026'.                      01790003
018000       10  FILLER                  PIC X(32) VALUE                01800003
018100         '16010870708327078860660315141313'.                      01810003
018200       10  FILLER                  PIC X(32) VALUE                01820003
018300         '16021332012739120661010321202018'.                      01830003
018400       10  FILLER                  PIC X(32) VALUE                01840003
018500         '17010999609022081380720516141113'.                      01850003
018600       10  FILLER                  PIC X(32) VALUE                01860003
018700         '17021475513317120111063421212018'.                      01870003
018800       10  FILLER                  PIC X(32) VALUE                01880003
018900         '17032137019288173961540233282724'.                      01890003
019000       10  FILLER                  PIC X(32) VALUE                01900003
019100         '18010744507445068620628212121210'.                      01910003
019200       10  FILLER                  PIC X(32) VALUE                01920003
019300         '18021067410674098380900716161616'.                      01930003
019400       10  FILLER                  PIC X(32) VALUE                01940003
019500         '18031635016350150691379722252022'.                      01950003
019600       10  FILLER                  PIC X(32) VALUE                01960003
019700         '18042914029140268582458941294040'.                      01970003
019800       10  FILLER                  PIC X(32) VALUE                01980003
019900         '19011158510002097810887615151615'.                      01990003
020000       10  FILLER                  PIC X(32) VALUE                02000003
020100         '19022154218598181881650527272724'.                      02010003
020200       10  FILLER                  PIC X(32) VALUE                02020003
020300         '19033133927056264592401141353040'.                      02030003
020400       10  FILLER                  PIC X(32) VALUE                02040003
020500         '20010837107195067050602912131112'.                      02050003
020600       10  FILLER                  PIC X(32) VALUE                02060003
020700         '20021105609502088550796215151414'.                      02070003
020800       10  FILLER                  PIC X(32) VALUE                02080003
020900         '20031463912581117251054320181818'.                      02090003
021000       10  FILLER                  PIC X(32) VALUE                02100003
021100         '20041747215017139941258330222122'.                      02110003
021200       10  FILLER                  PIC X(32) VALUE                02120003
021300         '20052079917876166591497933252424'.                      02130003
021400       10  FILLER                  PIC X(32) VALUE                02140003
021500         '21011035709425083870838718181516'.                      02150003
021600       10  FILLER                  PIC X(32) VALUE                02160003
021700         '21022250820482182261822631262629'.                      02170003
021800       10  FILLER                  PIC X(32) VALUE                02180003
021900         '5001               01651      03'.                      02190003
022000       10  FILLER                  PIC X(32) VALUE                02200003
022100         '5101               04279      08'.                      02210003
022200       10  FILLER                  PIC X(32) VALUE                02220003
022300         '5102               12390      23'.                      02230003
022400       10  FILLER                  PIC X(32) VALUE                02240003
022500         '5103               05436      09'.                      02250003
022600       10  FILLER                  PIC X(32) VALUE                02260003
022700         '5104               17100      28'.                      02270003
022800     05  CMGX-TAB REDEFINES CMG-TABLE-DATA.                       02280003
022900         10  CMG-DATA              OCCURS 100 TIMES               02290003
023000                                   ASCENDING CMG-NUM              02300003
023100                                   INDEXED BY DX6.                02310003
023200             15  CMG-NUM           PIC X(04).                     02320003
023300             15  CMG-NUM-REDEF REDEFINES CMG-NUM.                 02330003
023400                 20  CMG-RIC       PIC XX.                        02340003
023500                 20  FILLER        PIC XX.                        02350003
023600             15  B-REL-WGT         PIC 9(01)V9(04).               02360003
023700             15  C-REL-WGT         PIC 9(01)V9(04).               02370003
023800             15  D-REL-WGT         PIC 9(01)V9(04).               02380003
023900             15  A-REL-WGT         PIC 9(01)V9(04).               02390003
024000             15  B-LOS-TABLE       PIC 9(02).                     02400003
024100             15  C-LOS-TABLE       PIC 9(02).                     02410003
024200             15  D-LOS-TABLE       PIC 9(02).                     02420003
024300             15  A-LOS-TABLE       PIC 9(02).                     02430003
024400                                                                  02440003
024500 01  HOLD-PPS-COMPONENTS.                                         02450003
024600     05  H-LOS                        PIC 9(05).                  02460003
024700     05  H-WK-DSH                     PIC 9(01)V9(04).            02470003
024800     05  H-LABOR-PORTION              PIC 9(07)V9(06).            02480003
024900     05  H-NONLABOR-PORTION           PIC 9(07)V9(06).            02490003
025000     05  H-OUTLIER-LABOR-PORTION      PIC 9(07)V9(06).            02500003
025100     05  H-OUTLIER-NONLABOR-PORTION   PIC 9(07)V9(06).            02510003
025200     05  H-FP-OUTLIER-THRESHOLD       PIC 9(07)V9(06).            02520003
025300     05  H-OUTLIER-THRESHOLD          PIC 9(07)V9(06).            02530003
025400     05  H-CHG-OUTLIER-THRESHOLD      PIC 9(07)V9(04).            02540003
025500     05  H-FY-BEGIN-DATE              PIC 9(08).                  02550003
025600     05  H-DISCHARGE-DATE             PIC 9(08).                  02560003
025700                                                                  02570003
025800 LINKAGE SECTION.                                                 02580003
025900**************************************************************    02590003
026000*      THIS IS THE BILL-RECORD THAT WILL BE PASSED FROM      *    02600003
026100*      THE IRCAL___ PROGRAM                                  *    02610003
026200**************************************************************    02620003
026300 01  BILL-NEW-DATA.                                               02630003
026400         10  B-NPI10.                                             02640003
026500             15  B-NPI8             PIC X(08).                    02650003
026600             15  B-NPI-FILLER       PIC X(02).                    02660003
026700         10  B-PROVIDER-NO          PIC X(06).                    02670003
026800         10  B-PATIENT-STATUS       PIC X(02).                    02680003
026900         10  B-CMG-CODE             PIC X(05).                    02690003
027000         10  B-LOS                  PIC 9(03).                    02700003
027100         10  B-COV-DAYS             PIC 9(03).                    02710003
027200         10  B-LTR-DAYS             PIC 9(02).                    02720003
027300         10  B-SPEC-PAY-IND         PIC X(01).                    02730003
027400         10  B-DISCHARGE-DATE.                                    02740003
027500             15  B-DISCHG-CC        PIC 9(02).                    02750003
027600             15  B-DISCHG-YY        PIC 9(02).                    02760003
027700             15  B-DISCHG-MM        PIC 9(02).                    02770003
027800             15  B-DISCHG-DD        PIC 9(02).                    02780003
027900         10  B-COV-CHARGES          PIC 9(07)V9(02).              02790003
028000         10  FILLER                 PIC X(11).                    02800003
028100                                                                  02810003
028200***************************************************************   02820003
028300*    THIS DATA IS CALCULATED BY THIS IRCAL SUBROUTINE         *   02830003
028400*    AND PASSED BACK TO THE CALLING PROGRAM                   *   02840003
028500*            RETURN CODE VALUES (PPS-RTC)                     *   02850003
028600*                                                             *   02860003
028700*     ****   PPS-RTC 00-49 = HOW THE BILL WAS PAID            *   02870003
028800*              00 = PAID NORMAL CMG PAYMENT WITHOUT OUTLIER   *   02880003
028900*                                                             *   02890003
029000*              01 = PAID NORMAL CMG PAYMENT WITH OUTLIER      *   02900003
029100*                                                             *   02910003
029200*              02 = TRANSFER PAID ON A PERDIEM BASIS WITHOUT  *   02920003
029300*                   OUTLIER                                   *   02930003
029400*              03 = TRANSFER PAID ON A PERDIEM BASIS WITH     *   02940003
029500*                   OUTLIER                                   *   02950003
029600*              04 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *   02960003
029700*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *   02970003
029800*                   WITHOUT OUTLIER                           *   02980003
029900*              05 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *   02990003
030000*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *   03000003
030100*                   WITH OUTLIER                              *   03010003
030200*              06 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *   03020003
030300*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *   03030003
030400*                   RATE -- WITHOUT OUTLIER                   *   03040003
030500*              07 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *   03050003
030600*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *   03060003
030700*                   RATE -- WITH OUTLIER                      *   03070003
030800*       **** NEW RT CODES FOR PAYMENT WITH PENALTIES          *   03080003
030900*              10 = PAID NORMAL CMG PAYMENT WITH PENALTY      *   03090003
031000*                   WITHOUT OUTLIER                           *   03100003
031100*              11 = PAID NORMAL CMG PAYMENT WITH PENALTY      *   03110003
031200*                   WITH OUTLIER                              *   03120003
031300*              12 = TRANSFER PAID ON A PERDIEM BASIS WITH     *   03130003
031400*                   PENALTY WITHOUT OUTLIER                   *   03140003
031500*              13 = TRANSFER PAID ON A PERDIEM BASIS WITH     *   03150003
031600*                   PENALTY WITH OUTLIER                      *   03160003
031700*              14 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *   03170003
031800*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *   03180003
031900*                   WITH PENALTY WITHOUT OUTLIER              *   03190003
032000*              15 = BLENDED CMG PAYMENT -- 2/3 FEDERAL PPS    *   03200003
032100*                   RATE + 1/3 PROVIDER SPECIFIC RATE --      *   03210003
032200*                   WITH PENALTY WITH OUTLIER                 *   03220003
032300*              16 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *   03230003
032400*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *   03240003
032500*                   RATE -- WITH PENALTY WITHOUT OUTLIER      *   03250003
032600*              17 = BLENDED TRANSFER PAYMENT -- 2/3 FEDERAL   *   03260003
032700*                   PPS TRANSFER RATE + 1/3 PROVIDER SPECIFIC *   03270003
032800*                   RATE -- WITH PENALTY WITH OUTLIER         *   03280003
032900*                                                             *   03290003
033000*      ****  PPS-RTC 50-99 = WHY THE BILL WAS NOT PAID        *   03300003
033100*              50 = PROVIDER SPECIFIC RATE NOT NUMERIC        *   03310003
033200*              51 = PROVIDER RECORD TERMINATED                *   03320003
033300*              52 = INVALID WAGE INDEX                        *   03330003
033400*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *   03340003
033500*              54 = CMG ON CLAIM NOT FOUND IN TABLE           *   03350003
033600*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *   03360003
033700*                                      OR                     *   03370003
033800*                   DISCHARGE DATE < MSA EFF START DATE       *   03380003
033900*                   FOR PPS                                   *   03390003
034000*              56 = INVALID LENGTH OF STAY                    *   03400003
034100*              57 = PROVIDER SPECIFIC RATE ZERO WHEN BLENDED  *   03410003
034200*                   PAYMENT REQUESTED                         *   03420003
034300*              58 = TOTAL COVERED CHARGES NOT NUMERIC         *   03430003
034400*              59 = PROVIDER SPECIFIC RECORD NOT FOUND        *   03440003
034500*              60 = MSA WAGE INDEX RECORD NOT FOUND           *   03450003
034600*              61 = LIFETIME RESERVE DAYS NOT NUMERIC         *   03460003
034700*                   OR BILL-LTR-DAYS > 60                     *   03470003
034800*              62 = INVALID NUMBER OF COVERED DAYS            *   03480003
034900*              65 = OPERATING COST-TO-CHARGE RATIO NOT NUMERIC*   03490003
035000*              67 = COST OUTLIER WITH LOS > COVERED DAYS      *   03500003
035100*                   OR COST OUTLIER THRESHOLD CALCULATION     *   03510003
035200*              72 = INVALID BLEND INDICATOR (NOT 3 OR 4)      *   03520003
035300*              73 = DISCHARGED BEFORE PROVIDER FY BEGIN       *   03530003
035400*              74 = PROVIDER FY BEGIN DATE NOT IN 2002        *   03540003
035500***************************************************************   03550003
035600 01  PPS-DATA-ALL.                                                03560003
035700     05  PPS-RTC                      PIC 9(02).                  03570003
035800     05  PPS-DATA.                                                03580003
035900         10  PPS-MSA                  PIC X(04).                  03590003
036000         10  PPS-WAGE-INDEX           PIC 9(02)V9(04).            03600003
036100         10  PPS-AVG-LOS              PIC 9(02).                  03610003
036200         10  PPS-RELATIVE-WGT         PIC 9(01)V9(04).            03620003
036300         10  PPS-TOTAL-PAY-AMT        PIC 9(07)V9(02).            03630003
036400         10  PPS-FED-PAY-AMT          PIC 9(07)V9(02).            03640003
036500         10  PPS-FAC-SPEC-PAY-AMT     PIC 9(07)V9(02).            03650003
036600         10  PPS-OUTLIER-PAY-AMT      PIC 9(07)V9(02).            03660003
036700         10  PPS-LIP-PAY-AMT          PIC 9(07)V9(02).            03670003
036800         10  PPS-LIP-PCT              PIC 9(01)V9(04).            03680003
036900         10  PPS-LOS                  PIC 9(03).                  03690003
037000         10  PPS-REG-DAYS-USED        PIC 9(03).                  03700003
037100         10  PPS-LTR-DAYS-USED        PIC 9(03).                  03710003
037200         10  PPS-TRANSFER-PCT         PIC 9(01)V9(04).            03720003
037300         10  PPS-FAC-SPEC-RT-PREBLEND PIC 9(05)V9(02).            03730003
037400         10  PPS-STANDARD-PAY-AMT     PIC 9(07)V9(02).            03740003
037500         10  PPS-FAC-COSTS            PIC 9(07)V9(02).            03750003
037600         10  PPS-OUTLIER-THRESHOLD    PIC 9(07)V9(02).            03760003
037700         10  PPS-CHG-OUTLIER-THRESHOLD PIC 9(07)V9(02).           03770003
037800         10  PPS-TOTAL-PENALTY-AMT    PIC 9(07)V9(02).            03780003
037900         10  PPS-FED-PENALTY-AMT      PIC 9(07)V9(02).            03790003
038000         10  PPS-LIP-PENALTY-AMT      PIC 9(07)V9(02).            03800003
038100         10  PPS-OUT-PENALTY-AMT      PIC 9(07)V9(02).            03810003
038200         10  PPS-SUBM-CMG-CODE        PIC X(05).                  03820003
038300         10  PPS-CMG-CODE-REDEF REDEFINES PPS-SUBM-CMG-CODE.      03830003
038400            15  PPS-CMG-ALPHA         PIC X(01).                  03840003
038500            15  PPS-CMG-NUMERIC.                                  03850003
038600               20  PPS-CMG-RIC        PIC X(02).                  03860003
038700               20  FILLER             PIC X(02).                  03870003
038800         10  PPS-PRICED-CMG-CODE      PIC X(05).                  03880003
038900         10  PPS-CALC-VERS-CD         PIC X(05).                  03890003
039000         10  FILLER                   PIC X(13).                  03900003
039100     05  PPS-OTHER-DATA.                                          03910003
039200         10  PPS-NAT-LABOR-PCT        PIC 9(01)V9(05).            03920003
039300         10  PPS-NAT-NONLABOR-PCT     PIC 9(01)V9(05).            03930003
039400         10  PPS-NAT-THRESHOLD-ADJ    PIC 9(05)V9(02).            03940003
039500         10  PPS-BDGT-NEUT-CONV-AMT   PIC 9(05)V9(02).            03950003
039600         10  PPS-FED-RATE-PCT         PIC 9(01)V9(04).            03960003
039700         10  PPS-FAC-RATE-PCT         PIC 9(01)V9(04).            03970003
039800         10  PPS-RURAL-ADJUSTMENT     PIC 9(01)V9(04).            03980003
039900         10  FILLER                   PIC X(20).                  03990003
040000     05  PPS-PC-DATA.                                             04000003
040100         10  PPS-COT-IND              PIC X(01).                  04010003
040200         10  FILLER                   PIC X(20).                  04020003
040300                                                                  04030003
040400******************************************************************04040003
040500*            THESE ARE THE VERSIONS OF THE IRDRV___               04050003
040600*           PROGRAMS THAT WILL BE PASSED BACK----                 04060003
040700*          ASSOCIATED WITH THE BILL BEING PROCESSED               04070003
040800******************************************************************04080003
040900 01  PRICER-OPT-VERS-SW.                                          04090003
041000     05  PRICER-OPTION-SW          PIC X(01).                     04100003
041100         88  ALL-TABLES-PASSED          VALUE 'A'.                04110003
041200         88  PROV-RECORD-PASSED         VALUE 'P'.                04120003
041300     05  PPS-VERSIONS.                                            04130003
041400         10  PPDRV-VERSION         PIC X(05).                     04140003
041500                                                                  04150003
041600**************************************************************    04160003
041700*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BY        *    04170003
041800*      THE IRCAL___ PROGRAM                                  *    04180003
041900**************************************************************    04190003
042000 01  PROV-NEW-HOLD.                                               04200003
042100     02  PROV-NEWREC-HOLD1.                                       04210003
042200         05  P-NEW-NPI10.                                         04220003
042300             10  P-NEW-NPI8             PIC X(08).                04230003
042400             10  P-NEW-NPI-FILLER       PIC X(02).                04240003
042500         05  P-NEW-PROVIDER-NO.                                   04250003
042600             10  P-NEW-STATE            PIC 9(02).                04260003
042700             10  FILLER                 PIC X(04).                04270003
042800         05  P-NEW-DATE-DATA.                                     04280003
042900             10  P-NEW-EFF-DATE.                                  04290003
043000                 15  P-NEW-EFF-DT-CC    PIC 9(02).                04300003
043100                 15  P-NEW-EFF-DT-YY    PIC 9(02).                04310003
043200                 15  P-NEW-EFF-DT-MM    PIC 9(02).                04320003
043300                 15  P-NEW-EFF-DT-DD    PIC 9(02).                04330003
043400             10  P-NEW-FY-BEGIN-DATE.                             04340003
043500                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).                04350003
043600                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).                04360003
043700                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).                04370003
043800                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).                04380003
043900             10  P-NEW-REPORT-DATE.                               04390003
044000                 15  P-NEW-REPORT-DT-CC PIC 9(02).                04400003
044100                 15  P-NEW-REPORT-DT-YY PIC 9(02).                04410003
044200                 15  P-NEW-REPORT-DT-MM PIC 9(02).                04420003
044300                 15  P-NEW-REPORT-DT-DD PIC 9(02).                04430003
044400             10  P-NEW-TERMINATION-DATE.                          04440003
044500                 15  P-NEW-TERM-DT-CC   PIC 9(02).                04450003
044600                 15  P-NEW-TERM-DT-YY   PIC 9(02).                04460003
044700                 15  P-NEW-TERM-DT-MM   PIC 9(02).                04470003
044800                 15  P-NEW-TERM-DT-DD   PIC 9(02).                04480003
044900         05  P-NEW-WAIVER-CODE          PIC X(01).                04490003
045000             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              04500003
045100         05  P-NEW-INTER-NO             PIC 9(05).                04510003
045200         05  P-NEW-PROVIDER-TYPE        PIC X(02).                04520003
045300         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).                04530003
045400         05  P-NEW-CURRENT-DIV   REDEFINES                        04540003
045500                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).         04550003
045600         05  P-NEW-MSA-DATA.                                      04560003
045700             10  P-NEW-CHG-CODE-INDEX       PIC X.                04570003
045800             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 04580003
045900             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   04590003
046000                             P-NEW-GEO-LOC-MSAX  PIC 9(04).       04600003
046100             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 04610003
046200             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 04620003
046300             10  P-NEW-STAND-AMT-LOC-MSA9                         04630003
046400                 REDEFINES P-NEW-STAND-AMT-LOC-MSA.               04640003
046500                 15  P-NEW-RURAL-1ST.                             04650003
046600                     20  P-NEW-STAND-RURAL  PIC XX.               04660003
046700                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    04670003
046800                 15  P-NEW-RURAL-2ND        PIC XX.               04680003
046900         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                    04690003
047000         05  P-NEW-LUGAR                    PIC X.                04700003
047100         05  P-NEW-TEMP-RELIEF-IND          PIC X.                04710003
047200         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                04720003
047300         05  FILLER                         PIC X(05).            04730003
047400     02  PROV-NEWREC-HOLD2.                                       04740003
047500         05  P-NEW-VARIABLES.                                     04750003
047600             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).        04760003
047700             10  P-NEW-COLA              PIC  9(01)V9(03).        04770003
047800             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).        04780003
047900             10  P-NEW-BED-SIZE          PIC  9(05).              04790003
048000             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).        04800003
048100             10  P-NEW-CMI               PIC  9(01)V9(04).        04810003
048200             10  P-NEW-SSI-RATIO         PIC  V9(04).             04820003
048300             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).             04830003
048400             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).              04840003
048500             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).        04850003
048600             10  P-NEW-DSH-PERCENT       PIC  V9(04).             04860003
048700             10  P-NEW-FYE-DATE          PIC  X(08).              04870003
048800         05  FILLER                      PIC  X(23).              04880003
048900     02  PROV-NEWREC-HOLD3.                                       04890003
049000         05  P-NEW-PASS-AMT-DATA.                                 04900003
049100             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.          04910003
049200             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.          04920003
049300             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.          04930003
049400             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          04940003
049500         05  P-NEW-CAPI-DATA.                                     04950003
049600             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 04960003
049700             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          04970003
049800             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          04980003
049900             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        04990003
050000             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             05000003
050100             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 05010003
050200             15  P-NEW-CAPI-IME            PIC 9V9999.            05020003
050300             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          05030003
050400         05  FILLER                        PIC X(22).             05040003
050500******************************************************************05050003
050600*                   THIS IS THE WAGE-INDEX                        05060003
050700*          ASSOCIATED WITH THE BILL BEING PROCESSED               05070003
050800******************************************************************05080003
050900 01  WAGE-NEW-INDEX-RECORD.                                       05090003
051000     05  W-MSA                         PIC X(4).                  05100003
051100     05  W-EFF-DATE                    PIC X(8).                  05110003
051200     05  W-WAGE-INDEX                  PIC S9(02)V9(04).          05120003
051300                                                                  05130003
051400 PROCEDURE DIVISION  USING BILL-NEW-DATA                          05140003
051500                           PPS-DATA-ALL                           05150003
051600                           PRICER-OPT-VERS-SW                     05160003
051700                           PROV-NEW-HOLD                          05170003
051800                           WAGE-NEW-INDEX-RECORD.                 05180003
051900                                                                  05190003
052000***************************************************************   05200003
052100*    PROCESSING:                                              *   05210003
052200*        A. WILL PROCESS CLAIMS BASED ON DISCHARGE DATE       *   05220003
052300*        B. INITIALIZE IRCAL HOLD VARIABLES.                  *   05230003
052400*        C. EDIT THE DATA PASSED FROM THE CLAIM BEFORE        *   05240003
052500*           ATTEMPTING TO CALCULATE PPS. IF THIS CLAIM        *   05250003
052600*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *   05260003
052700*           GOBACK.                                           *   05270003
052800*        D. ASSEMBLE PRICING COMPONENTS.                      *   05280003
052900*        E. CALCULATE THE PRICE.                              *   05290003
053000*        F. CALCULATE OUTLIERS IF APPLICABLE.                 *   05300003
053100***************************************************************   05310003
053200                                                                  05320003
053300 0000-MAINLINE-CONTROL.                                           05330003
053400                                                                  05340003
053500     PERFORM 0100-INITIAL-ROUTINE                                 05350003
053600        THRU 0100-EXIT.                                           05360003
053700     PERFORM 1000-EDIT-THE-BILL-INFO                              05370003
053800        THRU 1000-EXIT.                                           05380003
053900     IF PPS-RTC = 00                                              05390003
054000        PERFORM 1700-EDIT-CMG-CODE                                05400003
054100           THRU 1700-EXIT.                                        05410003
054200                                                                  05420003
054300     IF PPS-RTC = 00                                              05430003
054400        PERFORM 2000-ASSEMBLE-PPS-VARIABLES                       05440003
054500           THRU 2000-EXIT.                                        05450003
054600                                                                  05460003
054700     IF PPS-RTC = 00                                              05470003
054800        PERFORM 3000-CALC-PAYMENT                                 05480003
054900           THRU 3000-EXIT                                         05490003
055000        PERFORM 3500-CONTINUE-CALC                                05500003
055100           THRU 3500-EXIT                                         05510003
055200        PERFORM 4000-CALC-OUTLIER                                 05520003
055300           THRU 4000-EXIT                                         05530003
055400        PERFORM 5000-FINAL-PAYMENTS                               05540003
055500           THRU 5000-EXIT.                                        05550003
055600                                                                  05560003
055700     PERFORM 9000-MOVE-RESULTS                                    05570003
055800        THRU 9000-EXIT.                                           05580003
055900                                                                  05590003
056000     GOBACK.                                                      05600003
056100                                                                  05610003
056200 0100-INITIAL-ROUTINE.                                            05620003
056300                                                                  05630003
056400     MOVE ZEROS TO PPS-RTC.                                       05640003
056500     INITIALIZE PPS-DATA.                                         05650003
056600     INITIALIZE PPS-OTHER-DATA.                                   05660003
056700     INITIALIZE HOLD-PPS-COMPONENTS.                              05670003
056800                                                                  05680003
056900     MOVE .72359 TO PPS-NAT-LABOR-PCT.                            05690003
057000     MOVE .27641 TO PPS-NAT-NONLABOR-PCT.                         05700003
057100     MOVE 11211  TO PPS-NAT-THRESHOLD-ADJ.                        05710003
057200     MOVE 12958  TO PPS-BDGT-NEUT-CONV-AMT.                       05720003
057300                                                                  05730003
057400 0100-EXIT.                                                       05740003
057500      EXIT.                                                       05750003
057600                                                                  05760003
057700 1000-EDIT-THE-BILL-INFO.                                         05770003
057800***************************************************************   05780003
057900*    BILL DATA EDITS IF ANY FAIL SET PPS-RTC                  *   05790003
058000*    AND DO NOT ATTEMPT TO PRICE.                             *   05800003
058100***************************************************************   05810003
058200                                                                  05820003
058300     MOVE B-CMG-CODE TO PPS-SUBM-CMG-CODE.                        05830003
058400                                                                  05840003
058500     IF (B-LOS NUMERIC) AND (B-LOS > 0)                           05850003
058600        MOVE B-LOS TO H-LOS                                       05860003
058700     ELSE                                                         05870003
058800        IF B-LOS = 0                                              05880003
058900           MOVE 1 TO H-LOS                                        05890003
059000        ELSE                                                      05900003
059100           MOVE 56 TO PPS-RTC.                                    05910003
059200                                                                  05920003
059300     MOVE P-NEW-FY-BEGIN-DATE TO H-FY-BEGIN-DATE.                 05930003
059400     IF H-FY-BEGIN-DATE (5:2) < 11                                05940003
059500       COMPUTE H-FY-BEGIN-DATE = H-FY-BEGIN-DATE + 10200          05950003
059600     ELSE                                                         05960003
059700       COMPUTE H-FY-BEGIN-DATE = H-FY-BEGIN-DATE + 19000.         05970003
059800     MOVE B-DISCHARGE-DATE TO H-DISCHARGE-DATE.                   05980003
059900     IF (H-DISCHARGE-DATE > H-FY-BEGIN-DATE)                      05990003
060000        OR (P-NEW-FY-BEGIN-DATE > 20020930 AND                    06000003
060100            P-NEW-FY-BEGIN-DATE < 20030101)                       06010003
060200        MOVE '4' TO P-NEW-FED-PPS-BLEND-IND.                      06020003
060300     IF P-NEW-FY-BEGIN-DATE > 20011231                            06030003
060400        IF (P-NEW-FY-BEGIN-DATE <= B-DISCHARGE-DATE)              06040003
060500           IF P-NEW-FED-PPS-BLEND-IND = '4'                       06050003
060600              MOVE 1.0000 TO PPS-FED-RATE-PCT                     06060003
060700              MOVE 0.0000 TO PPS-FAC-RATE-PCT                     06070003
060800           ELSE                                                   06080003
060900             IF P-NEW-FED-PPS-BLEND-IND = '3'                     06090003
061000                MOVE .6667 TO PPS-FED-RATE-PCT                    06100003
061100                MOVE .3333 TO PPS-FAC-RATE-PCT                    06110003
061200             ELSE                                                 06120003
061300               MOVE 72 TO PPS-RTC                                 06130003
061400        ELSE                                                      06140003
061500           MOVE 73 TO PPS-RTC                                     06150003
061600     ELSE                                                         06160003
061700        MOVE 74 TO PPS-RTC.                                       06170003
061800                                                                  06180003
061900     IF PPS-RTC = 00                                              06190003
062000       IF P-NEW-WAIVER-STATE                                      06200003
062100          MOVE 53 TO PPS-RTC.                                     06210003
062200                                                                  06220003
062300     IF PPS-RTC = 00                                              06230003
062400         IF ((B-DISCHARGE-DATE < P-NEW-EFF-DATE) OR               06240003
062500            (B-DISCHARGE-DATE < W-EFF-DATE))                      06250003
062600            MOVE 55 TO PPS-RTC.                                   06260003
062700                                                                  06270003
062800     IF PPS-RTC = 00                                              06280003
062900         IF P-NEW-TERMINATION-DATE > 00000000                     06290003
063000            IF B-DISCHARGE-DATE >= P-NEW-TERMINATION-DATE         06300003
063100               MOVE 51 TO PPS-RTC.                                06310003
063200                                                                  06320003
063300     IF PPS-RTC = 00                                              06330003
063400         IF B-COV-CHARGES NOT NUMERIC                             06340003
063500            MOVE 58 TO PPS-RTC.                                   06350003
063600                                                                  06360003
063700     IF PPS-RTC = 00                                              06370003
063800        IF B-LTR-DAYS NOT NUMERIC OR B-LTR-DAYS > 60              06380003
063900           MOVE 61 TO PPS-RTC                                     06390003
064000        ELSE                                                      06400003
064100           MOVE B-LTR-DAYS TO PPS-LTR-DAYS-USED.                  06410003
064200                                                                  06420003
064300     IF PPS-RTC = 00                                              06430003
064400        IF B-COV-DAYS NOT NUMERIC                                 06440003
064500             MOVE 62 TO PPS-RTC                                   06450003
064600        ELSE                                                      06460003
064700          IF B-COV-DAYS = 0 AND H-LOS > 0                         06470003
064800             MOVE 62 TO PPS-RTC.                                  06480003
064900                                                                  06490003
065000     IF PPS-RTC = 00                                              06500003
065100        IF B-LTR-DAYS  > B-COV-DAYS                               06510003
065200           MOVE 62 TO PPS-RTC                                     06520003
065300        ELSE                                                      06530003
065400           COMPUTE PPS-REG-DAYS-USED = B-COV-DAYS - B-LTR-DAYS.   06540003
065500                                                                  06550003
065600     IF PPS-RTC = 00                                              06560003
065700        IF PPS-REG-DAYS-USED > 0                                  06570003
065800           IF PPS-REG-DAYS-USED > H-LOS                           06580003
065900              MOVE H-LOS TO PPS-REG-DAYS-USED                     06590003
066000           ELSE                                                   06600003
066100              NEXT SENTENCE                                       06610003
066200        ELSE                                                      06620003
066300           IF B-LTR-DAYS > H-LOS                                  06630003
066400              MOVE H-LOS TO PPS-LTR-DAYS-USED                     06640003
066500           ELSE                                                   06650003
066600              MOVE B-LTR-DAYS TO PPS-LTR-DAYS-USED.               06660003
066700                                                                  06670003
066800 1000-EXIT.                                                       06680003
066900      EXIT.                                                       06690003
067000                                                                  06700003
067100***************************************************************   06710003
067200*    FINDS THE CMG CODE IN THE TABLE                          *   06720003
067300***************************************************************   06730003
067400 1700-EDIT-CMG-CODE.                                              06740003
067500                                                                  06750003
067600     IF PPS-CMG-NUMERIC < '2103'                                  06760003
067700        NEXT SENTENCE                                             06770003
067800     ELSE                                                         06780003
067900        MOVE 54 TO PPS-RTC.                                       06790003
068000                                                                  06800003
068100     IF PPS-RTC = 00                                              06810003
068200        SEARCH ALL CMG-DATA                                       06820003
068300           AT END                                                 06830003
068400             MOVE 54 TO PPS-RTC                                   06840003
068500        WHEN CMG-NUM (DX6) = PPS-CMG-NUMERIC                      06850003
068600             PERFORM 1750-FIND-VALUE                              06860003
068700                THRU 1750-EXIT                                    06870003
068800        END-SEARCH.                                               06880003
068900                                                                  06890003
069000 1700-EXIT.                                                       06900003
069100      EXIT.                                                       06910003
069200                                                                  06920003
069300***************************************************************   06930003
069400*    FINDS THE VALUE IN THE CMG CODE IN THE TABLE             *   06940003
069500***************************************************************   06950003
069600 1750-FIND-VALUE.                                                 06960003
069700                                                                  06970003
069800      IF PPS-CMG-ALPHA = 'A'                                      06980003
069900         MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT                 06990003
070000         MOVE A-LOS-TABLE (DX6) TO PPS-AVG-LOS                    07000003
070100      ELSE                                                        07010003
070200         IF PPS-CMG-ALPHA = 'B'                                   07020003
070300            MOVE B-REL-WGT (DX6) TO PPS-RELATIVE-WGT              07030003
070400            MOVE B-LOS-TABLE (DX6) TO PPS-AVG-LOS                 07040003
070500         ELSE                                                     07050003
070600            IF PPS-CMG-ALPHA = 'C'                                07060003
070700               MOVE C-REL-WGT (DX6) TO PPS-RELATIVE-WGT           07070003
070800               MOVE C-LOS-TABLE (DX6) TO PPS-AVG-LOS              07080003
070900            ELSE                                                  07090003
071000               IF PPS-CMG-ALPHA = 'D'                             07100003
071100                  MOVE D-REL-WGT (DX6) TO PPS-RELATIVE-WGT        07110003
071200                  MOVE D-LOS-TABLE (DX6) TO PPS-AVG-LOS           07120003
071300               ELSE                                               07130003
071400                  MOVE 54 TO PPS-RTC.                             07140003
071500                                                                  07150003
071600 1750-EXIT.                                                       07160003
071700      EXIT.                                                       07170003
071800                                                                  07180003
071900***************************************************************   07190003
072000*    THE APPROPRIATE SET OF THESE PPS VARIABLES ARE SELECTED  *   07200003
072100*    DEPENDING ON THE BILL DISCHARGE DATE AND EFFECTIVE DATE  *   07210003
072200*    OF THAT VARIABLE.                                        *   07220003
072300***************************************************************   07230003
072400***  GET THE PROVIDER SPECIFIC VARIABLE AND WAGE INDEX            07240003
072500***************************************************************   07250003
072600 2000-ASSEMBLE-PPS-VARIABLES.                                     07260003
072700                                                                  07270003
072800     IF P-NEW-FAC-SPEC-RATE NUMERIC                               07280003
072900        MOVE P-NEW-FAC-SPEC-RATE TO PPS-FAC-SPEC-RT-PREBLEND      07290003
073000     ELSE                                                         07300003
073100        MOVE 50 TO PPS-RTC                                        07310003
073200        GO TO 2000-EXIT.                                          07320003
073300                                                                  07330003
073400     IF P-NEW-FED-PPS-BLEND-IND = '3'                             07340003
073500        IF PPS-FAC-SPEC-RT-PREBLEND = 0                           07350003
073600          MOVE 57 TO PPS-RTC                                      07360003
073700          GO TO 2000-EXIT.                                        07370003
073800                                                                  07380003
073900     IF W-WAGE-INDEX NUMERIC AND W-WAGE-INDEX > 0                 07390003
074000        MOVE W-WAGE-INDEX TO PPS-WAGE-INDEX                       07400003
074100     ELSE                                                         07410003
074200        MOVE 52 TO PPS-RTC                                        07420003
074300        GO TO 2000-EXIT.                                          07430003
074400                                                                  07440003
074500     IF P-NEW-OPER-CSTCHG-RATIO NOT NUMERIC                       07450003
074600        MOVE 65 TO PPS-RTC.                                       07460003
074700                                                                  07470003
074800 2000-EXIT.                                                       07480003
074900      EXIT.                                                       07490003
075000                                                                  07500003
075100***************************************************************   07510003
075200*    IF THE BILL DATA HAS PASSED ALL EDITS (RTC=00)           *   07520003
075300*        CALCULATE THE FEDERAL PORTION.                       *   07530003
075400*        CALCULATE THE HOSPITAL PORTION.                      *   07540003
075500*        CALCULATE THE COST-OUTLIER PORTION.                  *   07550003
075600*        CALCULATE THE LIP ADJUSTMENT PERCENTAGE.             *   07560003
075700***************************************************************   07570003
075800 3000-CALC-PAYMENT.                                               07580003
075900                                                                  07590003
076000***  LIP PERCENTAGE CALCULATION *******************************   07600003
076100                                                                  07610003
076200      COMPUTE H-WK-DSH = (P-NEW-SSI-RATIO                         07620003
076300                           + P-NEW-MEDICAID-RATIO).               07630003
076400                                                                  07640003
076500      COMPUTE PPS-LIP-PCT ROUNDED =                               07650003
076600            ((1 + H-WK-DSH) ** .4838) - 1.                        07660003
076700                                                                  07670003
076800***************************************************************   07680003
076900                                                                  07690003
077000     MOVE 1.0000 TO PPS-TRANSFER-PCT.                             07700003
077100                                                                  07710003
077200     IF B-PATIENT-STATUS =                                        07720003
077300         ('02' OR '03' OR '61' OR '62' OR '63' OR '64')           07730003
077400        IF H-LOS < PPS-AVG-LOS                                    07740003
077500           COMPUTE PPS-TRANSFER-PCT =                             07750003
077600               ((H-LOS + .5) / PPS-AVG-LOS)                       07760003
077700           MOVE PPS-SUBM-CMG-CODE TO PPS-PRICED-CMG-CODE          07770003
077800           GO TO 3000-EXIT.                                       07780003
077900                                                                  07790003
078000     IF H-LOS > 3                                                 07800003
078100        NEXT SENTENCE                                             07810003
078200     ELSE                                                         07820003
078300        MOVE 'A5001' TO PPS-PRICED-CMG-CODE                       07830003
078400        SET DX6 TO 96                                             07840003
078500        MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT                  07850003
078600        GO TO 3000-EXIT.                                          07860003
078700                                                                  07870003
078800     IF B-PATIENT-STATUS = '20'                                   07880003
078900        NEXT SENTENCE                                             07890003
079000     ELSE                                                         07900003
079100        MOVE PPS-SUBM-CMG-CODE TO PPS-PRICED-CMG-CODE             07910003
079200        GO TO 3000-EXIT.                                          07920003
079300                                                                  07930003
079400     IF PPS-CMG-RIC = ('07' OR '08' OR '09')                      07940003
079500        IF H-LOS < 14                                             07950003
079600           MOVE 'A5101' TO PPS-PRICED-CMG-CODE                    07960003
079700           SET DX6 TO 97                                          07970003
079800           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT               07980003
079900        ELSE                                                      07990003
080000           MOVE 'A5102' TO PPS-PRICED-CMG-CODE                    08000003
080100           SET DX6 TO 98                                          08010003
080200           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT               08020003
080300     ELSE                                                         08030003
080400        IF H-LOS < 16                                             08040003
080500           MOVE 'A5103' TO PPS-PRICED-CMG-CODE                    08050003
080600           SET DX6 TO 99                                          08060003
080700           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT               08070003
080800        ELSE                                                      08080003
080900           MOVE 'A5104' TO PPS-PRICED-CMG-CODE                    08090003
081000           SET DX6 TO 100                                         08100003
081100           MOVE A-REL-WGT (DX6) TO PPS-RELATIVE-WGT.              08110003
081200                                                                  08120003
081300 3000-EXIT.                                                       08130003
081400      EXIT.                                                       08140003
081500                                                                  08150003
081600 3500-CONTINUE-CALC.                                              08160003
081700                                                                  08170003
081800     COMPUTE PPS-STANDARD-PAY-AMT =                               08180003
081900            (PPS-TRANSFER-PCT * PPS-RELATIVE-WGT                  08190003
082000                      * PPS-BDGT-NEUT-CONV-AMT).                  08200003
082100                                                                  08210003
082200     IF W-MSA (1:2) = '  '                                        08220003
082300        MOVE 1.1914 TO PPS-RURAL-ADJUSTMENT                       08230003
082400     ELSE                                                         08240003
082500        MOVE 1.0000 TO PPS-RURAL-ADJUSTMENT.                      08250003
082600                                                                  08260003
082700     COMPUTE H-LABOR-PORTION =                                    08270003
082800        (PPS-STANDARD-PAY-AMT * PPS-NAT-LABOR-PCT)                08280003
082900          * PPS-WAGE-INDEX.                                       08290003
083000                                                                  08300003
083100     COMPUTE H-NONLABOR-PORTION =                                 08310003
083200        (PPS-STANDARD-PAY-AMT * PPS-NAT-NONLABOR-PCT).            08320003
083300                                                                  08330003
083400     COMPUTE PPS-FED-PAY-AMT ROUNDED =                            08340003
083500        ((H-LABOR-PORTION + H-NONLABOR-PORTION) *                 08350003
083600         PPS-RURAL-ADJUSTMENT).                                   08360003
083700                                                                  08370003
083800     COMPUTE PPS-LIP-PAY-AMT ROUNDED =                            08380003
083900        (PPS-FED-PAY-AMT * PPS-LIP-PCT).                          08390003
084000                                                                  08400003
084100 3500-EXIT.                                                       08410003
084200      EXIT.                                                       08420003
084300                                                                  08430003
084400 4000-CALC-OUTLIER.                                               08440003
084500                                                                  08450003
084600     COMPUTE PPS-FAC-COSTS ROUNDED =                              08460003
084700         (B-COV-CHARGES * P-NEW-OPER-CSTCHG-RATIO).               08470003
084800                                                                  08480003
084900     COMPUTE H-OUTLIER-LABOR-PORTION =                            08490003
085000        (PPS-NAT-THRESHOLD-ADJ * PPS-NAT-LABOR-PCT)               08500003
085100              * PPS-WAGE-INDEX.                                   08510003
085200                                                                  08520003
085300     COMPUTE H-OUTLIER-NONLABOR-PORTION =                         08530003
085400        (PPS-NAT-THRESHOLD-ADJ * PPS-NAT-NONLABOR-PCT).           08540003
085500                                                                  08550003
085600     COMPUTE H-FP-OUTLIER-THRESHOLD ROUNDED =                     08560003
085700        ((H-OUTLIER-LABOR-PORTION + H-OUTLIER-NONLABOR-PORTION) * 08570003
085800         PPS-RURAL-ADJUSTMENT * (PPS-LIP-PCT + 1)).               08580003
085900                                                                  08590003
086000     COMPUTE H-OUTLIER-THRESHOLD ROUNDED =                        08600003
086100        (PPS-FED-PAY-AMT + H-FP-OUTLIER-THRESHOLD +               08610003
086200         PPS-LIP-PAY-AMT).                                        08620003
086300                                                                  08630003
086400     IF PPS-FAC-COSTS > H-OUTLIER-THRESHOLD                       08640003
086500        COMPUTE PPS-OUTLIER-PAY-AMT ROUNDED =                     08650003
086600           ((PPS-FAC-COSTS - H-OUTLIER-THRESHOLD) * .8).          08660003
086700                                                                  08670003
086800     COMPUTE H-CHG-OUTLIER-THRESHOLD ROUNDED =                    08680003
086900         H-OUTLIER-THRESHOLD / P-NEW-OPER-CSTCHG-RATIO.           08690003
087000                                                                  08700003
087100                                                                  08710003
087200 4000-EXIT.                                                       08720003
087300      EXIT.                                                       08730003
087400                                                                  08740003
087500 5000-FINAL-PAYMENTS.                                             08750003
087600                                                                  08760003
087700     IF B-SPEC-PAY-IND = '1' OR '3'                               08770003
087800         MOVE ZEROES TO PPS-OUTLIER-PAY-AMT.                      08780003
087900                                                                  08790003
088000     IF PPS-FED-RATE-PCT = 1.0000                                 08800003
088100         MOVE 0                  TO PPS-FAC-SPEC-PAY-AMT          08810003
088200     ELSE                                                         08820003
088300         COMPUTE PPS-FED-PAY-AMT ROUNDED =                        08830003
088400           (PPS-FED-RATE-PCT * PPS-FED-PAY-AMT)                   08840003
088500         COMPUTE PPS-FAC-SPEC-PAY-AMT ROUNDED =                   08850003
088600           (PPS-FAC-RATE-PCT * PPS-FAC-SPEC-RT-PREBLEND)          08860003
088700         COMPUTE PPS-OUTLIER-PAY-AMT ROUNDED =                    08870003
088800           (PPS-FED-RATE-PCT * PPS-OUTLIER-PAY-AMT)               08880003
088900         COMPUTE PPS-LIP-PAY-AMT ROUNDED =                        08890003
089000           (PPS-FED-RATE-PCT * PPS-LIP-PAY-AMT).                  08900003
089100                                                                  08910003
089200     IF B-SPEC-PAY-IND = '2' OR '3'                               08920003
089300        COMPUTE PPS-FED-PENALTY-AMT ROUNDED =                     08930003
089400           (PPS-FED-PAY-AMT * .25)                                08940003
089500        COMPUTE PPS-FED-PAY-AMT =                                 08950003
089600           (PPS-FED-PAY-AMT - PPS-FED-PENALTY-AMT)                08960003
089700        COMPUTE PPS-LIP-PENALTY-AMT ROUNDED =                     08970003
089800           (PPS-LIP-PAY-AMT * .25)                                08980003
089900        COMPUTE PPS-LIP-PAY-AMT =                                 08990003
090000           (PPS-LIP-PAY-AMT - PPS-LIP-PENALTY-AMT)                09000003
090100        COMPUTE PPS-OUT-PENALTY-AMT ROUNDED =                     09010003
090200           (PPS-OUTLIER-PAY-AMT * .25)                            09020003
090300        COMPUTE PPS-OUTLIER-PAY-AMT =                             09030003
090400           (PPS-OUTLIER-PAY-AMT - PPS-OUT-PENALTY-AMT)            09040003
090500        COMPUTE PPS-TOTAL-PENALTY-AMT =                           09050003
090600           (PPS-FED-PENALTY-AMT + PPS-LIP-PENALTY-AMT             09060003
090700           + PPS-OUT-PENALTY-AMT).                                09070003
090800                                                                  09080003
090900     COMPUTE PPS-TOTAL-PAY-AMT ROUNDED =                          09090003
091000        (PPS-FED-PAY-AMT + PPS-FAC-SPEC-PAY-AMT                   09100003
091100         + PPS-OUTLIER-PAY-AMT + PPS-LIP-PAY-AMT).                09110003
091200                                                                  09120003
091300     IF PPS-FED-RATE-PCT = 1.0000                                 09130003
091400        IF PPS-TRANSFER-PCT = 1.0000                              09140003
091500           IF PPS-OUTLIER-PAY-AMT > 0.0                           09150003
091600              MOVE 01 TO PPS-RTC                                  09160003
091700           ELSE                                                   09170003
091800              MOVE 00 TO PPS-RTC                                  09180003
091900        ELSE                                                      09190003
092000           IF PPS-OUTLIER-PAY-AMT > 0.0                           09200003
092100              MOVE 03 TO PPS-RTC                                  09210003
092200           ELSE                                                   09220003
092300              MOVE 02 TO PPS-RTC                                  09230003
092400     ELSE                                                         09240003
092500        IF PPS-TRANSFER-PCT = 1.0000                              09250003
092600           IF PPS-OUTLIER-PAY-AMT > 0.0                           09260003
092700              MOVE 05 TO PPS-RTC                                  09270003
092800           ELSE                                                   09280003
092900              MOVE 04 TO PPS-RTC                                  09290003
093000        ELSE                                                      09300003
093100           IF PPS-OUTLIER-PAY-AMT > 0.0                           09310003
093200              MOVE 07 TO PPS-RTC                                  09320003
093300           ELSE                                                   09330003
093400              MOVE 06 TO PPS-RTC.                                 09340003
093500                                                                  09350003
093600     IF B-SPEC-PAY-IND = '2' OR '3'                               09360003
093700        COMPUTE PPS-RTC = PPS-RTC + 10.                           09370003
093800     IF PPS-RTC = (01 OR 03 OR 05 OR 07                           09380003
093900                OR 11 OR 13 OR 15 OR 17)                          09390003
094000        IF ((PPS-REG-DAYS-USED + PPS-LTR-DAYS-USED) < H-LOS)      09400003
094100           OR PPS-COT-IND = 'Y'                                   09410003
094200            MOVE 67 TO PPS-RTC.                                   09420003
094300                                                                  09430003
094400 5000-EXIT.                                                       09440003
094500      EXIT.                                                       09450003
094600                                                                  09460003
094700 9000-MOVE-RESULTS.                                               09470003
094800                                                                  09480003
094900     IF PPS-RTC < 50                                              09490003
095000      MOVE H-LOS                   TO  PPS-LOS                    09500003
095100      MOVE H-OUTLIER-THRESHOLD     TO  PPS-OUTLIER-THRESHOLD      09510003
095200      MOVE H-CHG-OUTLIER-THRESHOLD TO PPS-CHG-OUTLIER-THRESHOLD   09520003
095300      MOVE W-MSA                   TO  PPS-MSA                    09530003
095400      MOVE 'V05.1'                 TO  PPS-CALC-VERS-CD           09540003
095500     ELSE                                                         09550003
095600       INITIALIZE PPS-DATA                                        09560003
095700       INITIALIZE PPS-OTHER-DATA                                  09570003
095800       MOVE 'V05.1'                TO  PPS-CALC-VERS-CD.          09580003
095900                                                                  09590003
096000     IF PPS-RTC = 67                                              09600003
096100       MOVE H-CHG-OUTLIER-THRESHOLD TO PPS-CHG-OUTLIER-THRESHOLD. 09610003
096200                                                                  09620003
096300 9000-EXIT.                                                       09630003
096400      EXIT.                                                       09640003
096500                                                                  09650003
096600******        L A S T   S O U R C E   S T A T E M E N T   *****   09660003
