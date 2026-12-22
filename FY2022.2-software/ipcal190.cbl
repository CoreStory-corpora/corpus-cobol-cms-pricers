000010 IDENTIFICATION DIVISION.                                         00001002
000020 PROGRAM-ID.    IPCAL190.                                         00002002
000030*AUTHOR.        CMS.                                              00003002
000040*REMARKS.       CMS.                                              00004002
000050******************************************************************00005002
000060*  FIRST IPF STARTED 01/01/2005                                  *00006002
000070*  NEW IPF YEAR WILL START OCT 1ST                               *00007002
000080******************************************************************00008002
000090*  CHANGES IN THIS PROGRAM EFFECTIVE 10/01/2018 ARE:             *00009002
000101*  -- NO RURAL ADJUSTMENT FACTOR CHANGES                         *00010102
000102*  -- NO TEACHING ADJUSTMENT FACTOR CHANGES                      *00010202
000103*  -- NO DRG TABLE CHANGES                                       *00010302
000104*  -- NO DAY ADJUSTMENT CHANGES                                  *00010402
000105*  -- NO AGE ADJUSTMENT CHANGES                                  *00010502
000106*  -- NO COMORBIDITY ADJUSTMENT CHANGES                          *00010602
000107*  -- NO CODE FIRST TABLE UPDATE                                 *00010702
000108*  -- UPDATED COMORB19 COPYBOOK                                  *00010802
000110*  -- UPDATED RATES                                              *00011002
000120*     IF THE HOSP-QUAL-IND IS EQUAL TO '1'                       *00012002
000130*        MOVE 0782.78  TO IPF-BUDGNUT-RATE-AMT                   *00013002
000140*        MOVE 0337.00  TO IPF-ECT-RATE-AMT                       *00014002
000150*     ELSE                                                       *00015002
000160*        MOVE 0767.33  TO IPF-BUDGNUT-RATE-AMT                   *00016002
000170*        MOVE 0330.35  TO IPF-ECT-RATE-AMT                       *00017002
000180*     END-IF.                                                    *00018002
000190*     MOVE 12865.00 TO IPF-OUTL-THRES-AMT.                       *00019002
000200*     MOVE 0.74800  TO IPF-LABOR-SHARE.                          *00020002
000210*     MOVE 0.25200  TO IPF-NLABOR-SHARE.                         *00021002
000214*                                                                *00021402
058262******************************************************************05826202
058263 DATE-COMPILED.                                                   05826302
058264 ENVIRONMENT DIVISION.                                            05826402
058265 CONFIGURATION SECTION.                                           05826502
058266 SOURCE-COMPUTER.            IBM-370.                             05826602
058267 OBJECT-COMPUTER.            IBM-370.                             05826702
058268 INPUT-OUTPUT  SECTION.                                           05826802
058269 FILE-CONTROL.                                                    05826902
058270     EJECT                                                        05827002
058271 DATA DIVISION.                                                   05827102
058272 FILE SECTION.                                                    05827202
058273                                                                  05827302
058274 WORKING-STORAGE SECTION.                                         05827402
058275 01  W-STORAGE-REF                  PIC X(46)  VALUE              05827502
058276     'IPCAL190      - W O R K I N G   S T O R A G E'.             05827602
058278 01  CAL-VERSION             PIC X(05)  VALUE 'C19.0'.            05827802
058280 01  WS-IPF-GEO-RURAL-ADJ    PIC 9(01)V9(03).                     05828002
058281 01  SUB                     PIC 999   VALUE 0.                   05828102
058282 01  SUB2                    PIC 999   VALUE 0.                   05828202
058283 01  DAYS-UPTO-21            PIC 9(05) VALUE 0.                   05828302
058284 01  DAYS-OVER-21            PIC 9(05) VALUE 0.                   05828402
058285 01  DAYS-UPTO-9             PIC 9(05) VALUE 0.                   05828502
058286 01  DAYS-OVER-9             PIC 9(05) VALUE 0.                   05828602
058287 01  X1                      PIC 9(05)  COMP SYNC VALUE 0.        05828702
058288 01  X2                      PIC 9(05)  COMP SYNC VALUE 0.        05828802
058289 01  HOLDADJ                 PIC 9(02)V9(4)  COMP SYNC VALUE 0.   05828902
058290 01  WK-FED-PORTION          PIC 9(07)V9(2)  VALUE 0.             05829002
058291 01  WK-TEACH-PORTION        PIC 9(07)V9(2)  VALUE 0.             05829102
058292 01  WK-PER-DIEM-AMT         PIC 9(07)V9(2)  VALUE 0.             05829202
058293 01  WK-ADJ-PER-DIEM-STEP1   PIC 9(07)V9(2)  VALUE 0.             05829302
058294 01  WK-ADJ-PER-DIEM-STEP2   PIC 9(07)V9(2)  VALUE 0.             05829402
058295 01  WK-TOTAL-LOS            PIC 9(03) VALUE 0.                   05829502
058296 01  SW-CATS.                                                     05829602
058297     05 SW-STOP-CATS         PIC X     VALUE SPACE.               05829702
058298     05 SW-CAT1              PIC X     VALUE SPACE.               05829802
058299     05 SW-CAT2              PIC X     VALUE SPACE.               05829902
058300     05 SW-CAT3              PIC X     VALUE SPACE.               05830002
058301     05 SW-CAT4              PIC X     VALUE SPACE.               05830102
058302     05 SW-CAT5              PIC X     VALUE SPACE.               05830202
058303     05 SW-CAT6              PIC X     VALUE SPACE.               05830302
058304     05 SW-CAT6P             PIC X     VALUE SPACE.               05830402
058305     05 SW-CAT7              PIC X     VALUE SPACE.               05830502
058306     05 SW-CAT8              PIC X     VALUE SPACE.               05830602
058307     05 SW-CAT9              PIC X     VALUE SPACE.               05830702
058308     05 SW-CAT10             PIC X     VALUE SPACE.               05830802
058309     05 SW-CAT11             PIC X     VALUE SPACE.               05830902
058310     05 SW-CAT12             PIC X     VALUE SPACE.               05831002
058311     05 SW-CAT13             PIC X     VALUE SPACE.               05831102
058312     05 SW-CAT14             PIC X     VALUE SPACE.               05831202
058313     05 SW-CAT15             PIC X     VALUE SPACE.               05831302
058314     05 SW-CAT16             PIC X     VALUE SPACE.               05831402
058315     05 SW-CAT17             PIC X     VALUE SPACE.               05831502
058316                                                                  05831602
058317     EJECT                                                        05831702
058318***************************************************************   05831802
058319*    COMORBIDITY TABLES                                       *   05831902
058320***************************************************************   05832002
058321     COPY COMORB19.                                               05832102
058323     EJECT                                                        05832302
058329******************************************************************05832902
058330***    INREC IS A SKEL OF FILE TO BE USED   FOR TESTING ONLY      05833002
058331*          OR IT IS THE CODE PASSED FROM PRICER                   05833102
058332***************************************************************   05833202
058333                                                                  05833302
058334 01  WK-COMORBIDITY-DATA.                                         05833402
058335     05  DDX.                                                     05833502
058336         10  DDXX         OCCURS 25 TIMES.                        05833602
058337             20 WK-DDXX1     PIC X.                               05833702
058338             20 WK-DDXX2     PIC X.                               05833802
058339             20 WK-DDXX3     PIC X.                               05833902
058340             20 WK-DDXX4     PIC X.                               05834002
058341             20 WK-DDXX5     PIC X.                               05834102
058342             20 WK-DDXX6     PIC X.                               05834202
058343             20 WK-DDXX7     PIC X.                               05834302
058344     05  SRG.                                                     05834402
058345         10  SRGX         PIC X(07)  OCCURS 25 TIMES.             05834502
058346                                                                  05834602
058347*01  OUT-DDXX-ZERO.                                               05834702
058348*    05  OUT-Z-DDXX1          PIC X.                              05834802
058349*    05  OUT-Z-DDXX2          PIC X.                              05834902
058350*    05  OUT-Z-DDXX3          PIC X.                              05835002
058351*    05  OUT-Z-DDXX4          PIC X.                              05835102
058352*    05  OUT-Z-DDXX5          PIC X.                              05835202
058353*    05  OUT-Z-DDXX6          PIC X.                              05835302
058354*    05  OUT-Z-DDXX7          PIC X.                              05835402
058355                                                                  05835502
058356***************************************************************   05835602
058357* NO DRG TABLE CHANGES FOR V190                               *   05835702
058358***************************************************************   05835802
058359 01  DRG-FACTOR-TABLE.                                            05835902
058360     02  TB-DRG-DATA.                                             05836002
058361         10  FILLER      PIC X(07) VALUE '056 105'.               05836102
058362         10  FILLER      PIC X(07) VALUE '057 105'.               05836202
058363         10  FILLER      PIC X(07) VALUE '080 107'.               05836302
058364         10  FILLER      PIC X(07) VALUE '081 107'.               05836402
058365         10  FILLER      PIC X(07) VALUE '876 122'.               05836502
058366         10  FILLER      PIC X(07) VALUE '880 105'.               05836602
058367         10  FILLER      PIC X(07) VALUE '881 099'.               05836702
058368         10  FILLER      PIC X(07) VALUE '882 102'.               05836802
058369         10  FILLER      PIC X(07) VALUE '883 102'.               05836902
058370         10  FILLER      PIC X(07) VALUE '884 103'.               05837002
058371         10  FILLER      PIC X(07) VALUE '885 100'.               05837102
058372         10  FILLER      PIC X(07) VALUE '886 099'.               05837202
058373         10  FILLER      PIC X(07) VALUE '887 092'.               05837302
058374         10  FILLER      PIC X(07) VALUE '894 097'.               05837402
058375         10  FILLER      PIC X(07) VALUE '895 102'.               05837502
058376         10  FILLER      PIC X(07) VALUE '896 088'.               05837602
058377         10  FILLER      PIC X(07) VALUE '897 088'.               05837702
058378     02  TB-DRG-DATA2 REDEFINES TB-DRG-DATA OCCURS 17             05837802
058379             ASCENDING KEY IS TB-DRG-CODE                         05837902
058380             INDEXED BY DRGSUB.                                   05838002
058381          05  TB-DRG-CODE           PIC XXX.                      05838102
058382          05  TB-DRG-ADJUSTMENTS  OCCURS 1.                       05838202
058383              10  FILLER            PIC X.                        05838302
058384              10  TB-DRG-FACTOR     PIC 9V99.                     05838402
058385                                                                  05838502
058386***************************************************************   05838602
058387* CHANGED VALUE FOR F068 FROM 105 TO 103                      *   05838702
058388***************************************************************   05838802
058389 01  CODE-FIRST-TABLE.                                            05838902
058390     02  TB-FST-DATA.                                             05839002
058391         10  FILLER      PIC X(11) VALUE 'F0150   103'.           05839102
058392         10  FILLER      PIC X(11) VALUE 'F0151   103'.           05839202
058393         10  FILLER      PIC X(11) VALUE 'F0280   103'.           05839302
058394         10  FILLER      PIC X(11) VALUE 'F0281   103'.           05839402
058395         10  FILLER      PIC X(11) VALUE 'F04     103'.           05839502
058396         10  FILLER      PIC X(11) VALUE 'F05     105'.           05839602
058397         10  FILLER      PIC X(11) VALUE 'F060    103'.           05839702
058398         10  FILLER      PIC X(11) VALUE 'F061    103'.           05839802
058399         10  FILLER      PIC X(11) VALUE 'F062    103'.           05839902
058400         10  FILLER      PIC X(11) VALUE 'F0630   103'.           05840002
058401         10  FILLER      PIC X(11) VALUE 'F0631   103'.           05840102
058402         10  FILLER      PIC X(11) VALUE 'F0632   103'.           05840202
058403         10  FILLER      PIC X(11) VALUE 'F0633   103'.           05840302
058404         10  FILLER      PIC X(11) VALUE 'F0634   103'.           05840402
058405         10  FILLER      PIC X(11) VALUE 'F064    103'.           05840502
058406         10  FILLER      PIC X(11) VALUE 'F068    103'.           05840602
058407         10  FILLER      PIC X(11) VALUE 'F4542   102'.           05840702
058408     02  TB-FST-DATA2 REDEFINES TB-FST-DATA OCCURS 17             05840802
058409             ASCENDING KEY IS TB-FST-CODE                         05840902
058410             INDEXED BY FSTSUB.                                   05841002
058411          05  TB-FST-CODE           PIC X(07).                    05841102
058412          05  TB-FST-ADJUSTMENTS  OCCURS 1.                       05841202
058413              10  FILLER            PIC X.                        05841302
058414              10  TB-FST-FACTOR     PIC 9V99.                     05841402
058415                                                                  05841502
058416***************************************************************   05841602
058417 01  DAY-ADJUSTMENTS.                                             05841702
058418     02  DAY-VALUES.                                              05841802
058419         10  DAY1        PIC XXX  VALUE '000'.                    05841902
058420         10  DAY2        PIC XXX  VALUE '112'.                    05842002
058421         10  DAY3        PIC XXX  VALUE '108'.                    05842102
058422         10  DAY4        PIC XXX  VALUE '105'.                    05842202
058423         10  DAY5        PIC XXX  VALUE '104'.                    05842302
058424         10  DAY6        PIC XXX  VALUE '102'.                    05842402
058425         10  DAY7        PIC XXX  VALUE '101'.                    05842502
058426         10  DAY8        PIC XXX  VALUE '101'.                    05842602
058427         10  DAY9        PIC XXX  VALUE '100'.                    05842702
058428         10  DAY10       PIC XXX  VALUE '100'.                    05842802
058429         10  DAY11       PIC XXX  VALUE '099'.                    05842902
058430         10  DAY12       PIC XXX  VALUE '099'.                    05843002
058431         10  DAY13       PIC XXX  VALUE '099'.                    05843102
058432         10  DAY14       PIC XXX  VALUE '099'.                    05843202
058433         10  DAY15       PIC XXX  VALUE '098'.                    05843302
058434         10  DAY16       PIC XXX  VALUE '097'.                    05843402
058435         10  DAY17       PIC XXX  VALUE '097'.                    05843502
058436         10  DAY18       PIC XXX  VALUE '096'.                    05843602
058437         10  DAY19       PIC XXX  VALUE '095'.                    05843702
058438         10  DAY20       PIC XXX  VALUE '095'.                    05843802
058439         10  DAY21       PIC XXX  VALUE '095'.                    05843902
058440         10  DAY21-OVER  PIC XXX  VALUE '092'.                    05844002
058441     02  DAY-VALUES2 REDEFINES DAY-VALUES OCCURS 22.              05844102
058442         10 DAY-VALUE2   PIC 9V99.                                05844202
058443     EJECT                                                        05844302
058444 LINKAGE SECTION.                                                 05844402
058445                                                                  05844502
058446***************************************************************   05844602
058447*    THIS DATA IS CALCULATED BY THIS PPCAL  SUBROUTINE        *   05844702
058448*    AND PASSED BACK TO THE CALLING PROGRAM                   *   05844802
058449*            RETURN CODE VALUES (IPF-RTC)                     *   05844902
058450*                                                             *   05845002
058451*            IPF-RTC 00-49 = HOW THE BILL WAS PAID            *   05845102
058452*                                                             *   05845202
058453*              00 = PAID NORMAL IPF PAYMENT                   *   05845302
058454*              02 = PAID AS A COST-OUTLIER                    *   05845402
058455*              03 = PRIOR DAYS BILL - VARIABLE PER DIEM       *   05845502
058456*              04 = COMBO OF '02' AND '03'                    *   05845602
058457*              60 = DRG NOT FOUND, CODES FIRST TABLE LOOK UP  *   05845702
058458*                                                             *   05845802
058459*                                                             *   05845902
058460*            IPF-RTC 50-99 = WHY THE BILL WAS NOT PAID        *   05846002
058461*              51 = NO PROVIDER SPECIFIC INFO FOUND           *   05846102
058462*              52 = INVALID CBSA# IN PROVIDER FILE            *   05846202
058463*                   OR INVALID WAGE INDEX                     *   05846302
058464*              53 = WAIVER STATE - NOT CALCULATED BY PPS      *   05846402
058465*              54 = BILL-DRG INVALID                              05846502
058466*              55 = DISCHARGE DATE < PROVIDER EFF START DATE  *   05846602
058467*                                      OR                     *   05846702
058468*                   DISCHARGE DATE < CBSA EFF START DATE      *   05846802
058469*                                      OR                     *   05846902
058470*                   DISCHARGE DATE > 20060630 START CBSA AND  *   05847002
058471*                 SELECTED PROV EFF DATE < 20060701 START CBSA*   05847102
058472*                   FOR PPS                                   *   05847202
058473*              56 = INVALID LENGTH OF STAY                    *   05847302
058474*              57 = INVALID AGE                               *   05847402
058475*              58 = INVALID PPS FED BLEND INDICATOR           *   05847502
058476*              98 = CANNOT PROCESS BILL OUTSIDE THIS VERSION  *   05847602
058477***************************************************************   05847702
058478*******************************************************           05847802
058479*    PASSED FROM IPDRV                                *           05847902
058480*******************************************************           05848002
058481 01  BILL-INPUT-DATA.                                             05848102
058482     05  BILL-IN-DATA.                                            05848202
058483         10  BILL-NPI-NUMBER.                                     05848302
058484             15  BILL-NPI            PIC X(08).                   05848402
058485             15  BILL-NPI-FILLER     PIC X(02).                   05848502
058486         10  BILL-PROVIDER-NO        PIC X(06).                   05848602
058487         10  BILL-HIC-NO             PIC X(12).                   05848702
058488         10  BILL-DISCHARGE-DATE.                                 05848802
058489             15  BILL-D-CC           PIC 9(02).                   05848902
058490             15  BILL-D-YY           PIC 9(02).                   05849002
058491             15  BILL-D-MM           PIC 9(02).                   05849102
058492             15  BILL-D-DD           PIC 9(02).                   05849202
058493         10  BILL-PATIENT-STATUS     PIC X(02).                   05849302
058494         10  BILL-AGE                PIC 9(03).                   05849402
058495         10  BILL-DRG                PIC 9(03).                   05849502
058496         10  BILL-LOS                PIC 9(05).                   05849602
058497         10  BILL-OUTL-OCCUR-IND     PIC X(01).                   05849702
058498         10  BILL-SRC-OF-ADMISSION   PIC X(01).                   05849802
058499         10  BILL-ECT-NO-OF-UNITS    PIC 9(03).                   05849902
058500         10  BILL-CHARGES-CLAIMED    PIC 9(07)V9(02).             05850002
058501         10  BILL-DIAG-PROC-DATA.                                 05850102
058502             15  BILL-OTHER-DIAG-DATA   OCCURS 25 TIMES.          05850202
058503                 20  BILL-DDXX-1ST     PIC X.                     05850302
058504                 20  FILLER            PIC X(06).                 05850402
058505             15  BILL-OTHER-PROC-DATA PIC X(07)  OCCURS 25 TIMES. 05850502
058506         10  BILL-PRIOR-DAYS         PIC 9(03).                   05850602
058507*******************************************************           05850702
058508*    PASSED AND RETURNED BY IPCAL                     *           05850802
058509*******************************************************           05850902
058510 01  IPF-DATA-VARIABLES.                                          05851002
058511         10  IPF-RTC                 PIC 9(02).                   05851102
058512         10  IPF-MSA-CBSA            PIC X(05).                   05851202
058513         10  IPF-MSA-CODE REDEFINES IPF-MSA-CBSA.                 05851302
058514             15  IPF-MSA             PIC X(04).                   05851402
058515             15  FILLER              PIC X.                       05851502
058516         10  IPF-CBSA-CODE REDEFINES IPF-MSA-CBSA.                05851602
058517             15  IPF-CBSA            PIC X(05).                   05851702
058518         10  IPF-WAGE-INDEX          PIC 9(02)V9(04).             05851802
058519         10  IPF-LABOR-SHARE         PIC 9(01)V9(05).             05851902
058520         10  IPF-NLABOR-SHARE        PIC 9(01)V9(05).             05852002
058521         10  IPF-COLA                PIC 9(01)V9(03).             05852102
058522         10  IPF-STD-FACTOR          PIC 9(01)V9(05).             05852202
058523         10  IPF-COMORB-FACTOR       PIC 9(01)V9(05).             05852302
058524         10  IPF-AGE-ADJ             PIC 9(01)V9(02).             05852402
058525         10  IPF-DRG-FACTOR          PIC 9(01)V9(02).             05852502
058526         10  IPF-GEO-RURAL-ADJ       PIC 9(01)V9(02).             05852602
058527         10  IPF-EMERG-ADJ           PIC 9(01)V9(02).             05852702
058528         10  IPF-TEACH-ADJ           PIC 9(01)V9(02).             05852802
058529         10  IPF-FED-PPS-BLEND-IND   PIC X.                       05852902
058530         10  IPF-CAL-VERSION         PIC X(05).                   05853002
058531         10  IPF-CSTCHG-RATIO        PIC 9(01)V9(03).             05853102
058532         10  FILLER                  PIC X(08).                   05853202
058533                                                                  05853302
058534*******************************************************           05853402
058535*    PASSED AND RETURNED BY IPCAL                     *           05853502
058536*******************************************************           05853602
058537 01  IPF-ADDITIONAL-VARIABLES.                                    05853702
058538     02  IPF-MF-VARIABLES.                                        05853802
058539         10  IPF-100PCT-STOPLOS-AMT      PIC 9(07)V9(02).         05853902
058540         10  IPF-TOT-PAYMENT             PIC 9(07)V9(02).         05854002
058541         10  IPF-FED-PAYMENT             PIC 9(07)V9(02).         05854102
058542         10  IPF-FAC-PAYMENT             PIC 9(07)V9(02).         05854202
058543         10  IPF-ECT-PAYMENT             PIC 9(07)V9(02).         05854302
058544         10  IPF-OUTLIER-PAYMENT         PIC 9(07)V9(02).         05854402
058545         10  IPF-OUTL-COST               PIC 9(07)V9(02).         05854502
058546         10  IPF-OUTL-ADJ-COST           PIC 9(07)V9(02).         05854602
058547         10  IPF-OUTL-PER-DIEM-AMT       PIC 9(07)V9(02).         05854702
058548         10  IPF-OUTL-THRES-AMT          PIC 9(07)V9(02).         05854802
058549         10  IPF-OUTL-THRES-ADJ-AMT      PIC 9(07)V9(02).         05854902
058550         10  IPF-ADJUSTED-PER-DIEM-AMT   PIC 9(07)V9(02).         05855002
058551         10  IPF-WAGE-ADJ-AMT            PIC 9(07)V9(02).         05855102
058552         10  IPF-LABOR-BASE-AMT          PIC 9(07)V9(05).         05855202
058553         10  IPF-NLABOR-BASE-AMT         PIC 9(07)V9(05).         05855302
058554         10  IPF-OUTL-LABOR-BASE-AMT     PIC 9(07)V9(05).         05855402
058555         10  IPF-OUTL-NLABOR-BASE-AMT    PIC 9(07)V9(05).         05855502
058556         10  IPF-BUDGNUT-RATE-AMT        PIC 9(05)V9(02).         05855602
058557         10  IPF-ECT-RATE-AMT            PIC 9(05)V9(02).         05855702
058558         10  IPF-TEACH-PAYMENT           PIC 9(07)V9(02).         05855802
058559         10  FILLER                      PIC X(01).               05855902
058560      02 IPF-PC-VARIABLES.                                        05856002
058561         10  IPF-PC-DATA                 PIC X(44).               05856102
058562                                                                  05856202
058563 01  PRICER-OPT-VERS-SW.                                          05856302
058564     02  PRICER-OPTION-SW          PIC X(01).                     05856402
058565         88  VARIABLES                  VALUE 'S'.                05856502
058566         88  PROV-RECORD-PASSED         VALUE 'P'.                05856602
058567         88  ALL-TABLES-PASSED          VALUE 'B'.                05856702
058568         88  PC-PRICER                  VALUE 'C'.                05856802
058569     02  IPF-VERSIONS.                                            05856902
058570         10  IPDRV-VERSION         PIC X(05).                     05857002
058571                                                                  05857102
058572**************************************************************    05857202
058573*      THIS IS THE PROV-RECORD THAT WILL BE PASSED BACK FROM *    05857302
058574*      THE IPCAL056 PROGRAM FOR PROCESSING                   *    05857402
058575**************************************************************    05857502
058576 01  PROV-NEW-HOLD.                                               05857602
058577     02  PROV-NEWREC-HOLD1.                                       05857702
058578         05  P-NEW-NPI10.                                         05857802
058579             10  P-NEW-NPI8             PIC X(08).                05857902
058580             10  P-NEW-NPI-FILLER       PIC X(02).                05858002
058581         05  P-NEW-PROVIDER-NO.                                   05858102
058582             88  P-NEW-DSH-ADJ-PROVIDERS                          05858202
058583                             VALUE '180049' '190044' '190144'     05858302
058584                                   '190191' '330047' '340085'     05858402
058585                                   '370016' '370149' '420043'.    05858502
058586             10  P-NEW-STATE            PIC 9(02).                05858602
058587             10  FILLER                 PIC X(04).                05858702
058588         05  P-NEW-DATE-DATA.                                     05858802
058589             10  P-NEW-EFF-DATE.                                  05858902
058590                 15  P-NEW-EFF-DT-CC    PIC 9(02).                05859002
058591                 15  P-NEW-EFF-DT-YY    PIC 9(02).                05859102
058592                 15  P-NEW-EFF-DT-MM    PIC 9(02).                05859202
058593                 15  P-NEW-EFF-DT-DD    PIC 9(02).                05859302
058594             10  P-NEW-FY-BEGIN-DATE.                             05859402
058595                 15  P-NEW-FY-BEG-DT-CC PIC 9(02).                05859502
058596                 15  P-NEW-FY-BEG-DT-YY PIC 9(02).                05859602
058597                 15  P-NEW-FY-BEG-DT-MM PIC 9(02).                05859702
058598                 15  P-NEW-FY-BEG-DT-DD PIC 9(02).                05859802
058599             10  P-NEW-REPORT-DATE.                               05859902
058600                 15  P-NEW-REPORT-DT-CC PIC 9(02).                05860002
058601                 15  P-NEW-REPORT-DT-YY PIC 9(02).                05860102
058602                 15  P-NEW-REPORT-DT-MM PIC 9(02).                05860202
058603                 15  P-NEW-REPORT-DT-DD PIC 9(02).                05860302
058604             10  P-NEW-TERMINATION-DATE.                          05860402
058605                 15  P-NEW-TERM-DT-CC   PIC 9(02).                05860502
058606                 15  P-NEW-TERM-DT-YY   PIC 9(02).                05860602
058607                 15  P-NEW-TERM-DT-MM   PIC 9(02).                05860702
058608                 15  P-NEW-TERM-DT-DD   PIC 9(02).                05860802
058609         05  P-NEW-WAIVER-CODE          PIC X(01).                05860902
058610             88  P-NEW-WAIVER-STATE       VALUE 'Y'.              05861002
058611         05  P-NEW-INTER-NO             PIC 9(05).                05861102
058612         05  P-NEW-PROVIDER-TYPE        PIC X(02).                05861202
058613             88  P-N-SOLE-COMMUNITY-PROV    VALUE '01' '11'.      05861302
058614             88  P-N-REFERRAL-CENTER        VALUE '07' '11'       05861402
058615                                                  '15' '17'       05861502
058616                                                  '22'.           05861602
058617             88  P-N-INDIAN-HEALTH-SERVICE  VALUE '08'.           05861702
058618             88  P-N-REDESIGNATED-RURAL-YR1 VALUE '09'.           05861802
058619             88  P-N-REDESIGNATED-RURAL-YR2 VALUE '10'.           05861902
058620             88  P-N-SOLE-COM-REF-CENT      VALUE '11'.           05862002
058621             88  P-N-MDH-REBASED-FY90       VALUE '14' '15'.      05862102
058622             88  P-N-MDH-RRC-REBASED-FY90   VALUE '15'.           05862202
058623             88  P-N-SCH-REBASED-FY90       VALUE '16' '17'.      05862302
058624             88  P-N-SCH-RRC-REBASED-FY90   VALUE '17'.           05862402
058625             88  P-N-MEDICAL-ASSIST-FACIL   VALUE '18'.           05862502
058626             88  P-N-EACH                   VALUE '21' '22'.      05862602
058627             88  P-N-EACH-REFERRAL-CENTER   VALUE '22'.           05862702
058628             88  P-N-NHCMQ-II-SNF           VALUE '32'.           05862802
058629             88  P-N-NHCMQ-III-SNF          VALUE '33'.           05862902
058630         05  P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).                05863002
058631             88  P-N-NEW-ENGLAND            VALUE  1.             05863102
058632             88  P-N-MIDDLE-ATLANTIC        VALUE  2.             05863202
058633             88  P-N-SOUTH-ATLANTIC         VALUE  3.             05863302
058634             88  P-N-EAST-NORTH-CENTRAL     VALUE  4.             05863402
058635             88  P-N-EAST-SOUTH-CENTRAL     VALUE  5.             05863502
058636             88  P-N-WEST-NORTH-CENTRAL     VALUE  6.             05863602
058637             88  P-N-WEST-SOUTH-CENTRAL     VALUE  7.             05863702
058638             88  P-N-MOUNTAIN               VALUE  8.             05863802
058639             88  P-N-PACIFIC                VALUE  9.             05863902
058640         05  P-NEW-CURRENT-DIV   REDEFINES                        05864002
058641                    P-NEW-CURRENT-CENSUS-DIV   PIC 9(01).         05864102
058642             88  P-N-VALID-CENSUS-DIV    VALUE 1 THRU 9.          05864202
058643         05  P-NEW-MSA-DATA.                                      05864302
058644             10  P-NEW-CHG-CODE-INDEX       PIC X.                05864402
058645             10  P-NEW-GEO-LOC-MSAX         PIC X(04) JUST RIGHT. 05864502
058646             10  P-NEW-GEO-LOC-MSA9   REDEFINES                   05864602
058647                             P-NEW-GEO-LOC-MSAX  PIC 9(04).       05864702
058648             10  P-NEW-GEO REDEFINES                              05864802
058649                                 P-NEW-GEO-LOC-MSAX.              05864902
058650                 15  P-NEW-GEO-RURAL-1ST.                         05865002
058651                     20  P-NEW-GEO-RURAL  PIC XX.                 05865102
058652                         88  P-NEW-GEO-MSAX-RURAL VALUE '  '.     05865202
058653                 15  P-NEW-GEO-RURAL-2ND        PIC XX.           05865302
058654             10  P-NEW-WAGE-INDEX-LOC-MSA   PIC X(04) JUST RIGHT. 05865402
058655             10  P-NEW-STAND-AMT-LOC-MSA    PIC X(04) JUST RIGHT. 05865502
058656             10  P-NEW-STAND-AMT-LOC-MSA9                         05865602
058657       REDEFINES P-NEW-STAND-AMT-LOC-MSA.                         05865702
058658                 15  P-NEW-RURAL-1ST.                             05865802
058659                     20  P-NEW-STAND-RURAL  PIC XX.               05865902
058660                         88  P-NEW-STD-RURAL-CHECK VALUE '  '.    05866002
058661                 15  P-NEW-RURAL-2ND        PIC XX.               05866102
058662         05  P-NEW-SOL-COM-DEP-HOSP-YR PIC XX.                    05866202
058663                 88  P-NEW-SCH-YRBLANK    VALUE   '  '.           05866302
058664                 88  P-NEW-SCH-YR82       VALUE   '82'.           05866402
058665                 88  P-NEW-SCH-YR87       VALUE   '87'.           05866502
058666         05  P-NEW-LUGAR                    PIC X.                05866602
058667         05  P-NEW-TEMP-RELIEF-IND          PIC X.                05866702
058668         05  P-NEW-FED-PPS-BLEND-IND        PIC X.                05866802
058669         05  FILLER                         PIC X(05).            05866902
058670     02  PROV-NEWREC-HOLD2.                                       05867002
058671         05  P-NEW-VARIABLES.                                     05867102
058672             10  P-NEW-FAC-SPEC-RATE     PIC  9(05)V9(02).        05867202
058673             10  P-NEW-COLA              PIC  9(01)V9(03).        05867302
058674             10  P-NEW-INTERN-RATIO      PIC  9(01)V9(04).        05867402
058675             10  P-NEW-BED-SIZE          PIC  9(05).              05867502
058676             10  P-NEW-OPER-CSTCHG-RATIO PIC  9(01)V9(03).        05867602
058677             10  P-NEW-CMI               PIC  9(01)V9(04).        05867702
058678             10  P-NEW-SSI-RATIO         PIC  V9(04).             05867802
058679             10  P-NEW-MEDICAID-RATIO    PIC  V9(04).             05867902
058680             10  P-NEW-PPS-BLEND-YR-IND  PIC  9(01).              05868002
058681             10  P-NEW-PRUF-UPDTE-FACTOR PIC  9(01)V9(05).        05868102
058682             10  P-NEW-DSH-PERCENT       PIC  V9(04).             05868202
058683             10  P-NEW-FYE-DATE          PIC  X(08).              05868302
058684         05  P-NEW-CBSA-DATA.                                     05868402
058685             10  P-NEW-CBSA-SPEC-PAY-IND   PIC X.                 05868502
058686             10  P-NEW-CBSA-HOSP-QUAL-IND  PIC X.                 05868602
058687             10  P-NEW-CBSA-GEO-LOC        PIC X(05) JUST RIGHT.  05868702
058688             10  P-NEW-CBSA-GEO-LOCX REDEFINES                    05868802
058689                 P-NEW-CBSA-GEO-LOC.                              05868902
058690                 15  P-NEW-CBSA-GEO-RURAL-1ST.                    05869002
058691                     20  P-NEW-CBSA-GEO-RURAL  PIC XXX.           05869102
058692                         88  P-NEW-CBSA-GEO-RURAL-CHECK           05869202
058693                             VALUE '   '.                         05869302
058694                 15  P-NEW-CBSA-GEO-RURAL-2ND PIC XX.             05869402
058695             10  P-NEW-CBSA-RECLASS-LOC    PIC X(05) JUST RIGHT.  05869502
058696             10  P-NEW-CBSA-STAND-AMT-LOC  PIC X(05) JUST RIGHT.  05869602
058697             10  P-NEW-CBSA-SPEC-WI        PIC 9(02)V9(04).       05869702
058698             10  P-NEW-CBSA-SPEC-WI-N  REDEFINES                  05869802
058699                 P-NEW-CBSA-SPEC-WI        PIC 9(06).             05869902
058700     02  PROV-NEWREC-HOLD3.                                       05870002
058701         05  P-NEW-PASS-AMT-DATA.                                 05870102
058702             10  P-NEW-PASS-AMT-CAPITAL    PIC 9(04)V99.          05870202
058703             10  P-NEW-PASS-AMT-DIR-MED-ED PIC 9(04)V99.          05870302
058704             10  P-NEW-PASS-AMT-ORGAN-ACQ  PIC 9(04)V99.          05870402
058705             10  P-NEW-PASS-AMT-PLUS-MISC  PIC 9(04)V99.          05870502
058706         05  P-NEW-CAPI-DATA.                                     05870602
058707             15  P-NEW-CAPI-PPS-PAY-CODE   PIC X.                 05870702
058708             15  P-NEW-CAPI-HOSP-SPEC-RATE PIC 9(04)V99.          05870802
058709             15  P-NEW-CAPI-OLD-HARM-RATE  PIC 9(04)V99.          05870902
058710             15  P-NEW-CAPI-NEW-HARM-RATIO PIC 9(01)V9999.        05871002
058711             15  P-NEW-CAPI-CSTCHG-RATIO   PIC 9V999.             05871102
058712             15  P-NEW-CAPI-NEW-HOSP       PIC X.                 05871202
058713             15  P-NEW-CAPI-IME            PIC 9V9999.            05871302
058714             15  P-NEW-CAPI-EXCEPTIONS     PIC 9(04)V99.          05871402
058715             15  P-VAL-BASED-PURCH-SCORE    PIC 9V999.            05871502
058716         05  FILLER                         PIC X(18).            05871602
058717******************************************************************05871702
058718                                                                  05871802
058719 01  WAGE-INDEX-RECORD.                                           05871902
058720     05  W-CBSA              PIC 9(5).                            05872002
058721     05  W-SIZE              PIC X(01).                           05872102
058722         88  LARGE-URBAN       VALUE 'L'.                         05872202
058723         88  OTHER-URBAN       VALUE 'O'.                         05872302
058724         88  ALL-RURAL         VALUE 'R'.                         05872402
058725     05  W-CBSA-EFF-DATE     PIC 9(8).                            05872502
058726     05  FILLER              PIC X.                               05872602
058727     05  W-CBSA-WAGE-INDEX   PIC S9(02)V9(04).                    05872702
058728     05  FILLER              PIC S9(02)V9(04).                    05872802
058729     EJECT                                                        05872902
058730 PROCEDURE DIVISION  USING BILL-INPUT-DATA                        05873002
058731                           IPF-DATA-VARIABLES                     05873102
058732                           IPF-ADDITIONAL-VARIABLES               05873202
058733                           PRICER-OPT-VERS-SW                     05873302
058734                           PROV-NEW-HOLD                          05873402
058735                           WAGE-INDEX-RECORD.                     05873502
058736                                                                  05873602
058749***************************************************************   05874902
058750*    PROCESSING:                                              *   05875002
058751*        A. WILL PROCESS CASES BASED ON DISCHARGE DATE        *   05875102
058752*        B. INITIALIZE IPCAL  HOLD VARIABLES.                 *   05875202
058753*        C. EDIT THE DATA PASSED FROM THE BILL BEFORE         *   05875302
058754*           ATTEMPTING TO CALCULATE IPF. IF THIS BILL         *   05875402
058755*           CANNOT BE PROCESSED, SET A RETURN CODE AND        *   05875502
058756*           GOBACK.                                           *   05875602
058757*        D. ASSEMBLE PRICING COMPONENTS.                      *   05875702
058758*        E. CALCULATE THE PRICE.                              *   05875802
058759***************************************************************   05875902
058760                                                                  05876002
058761     PERFORM 0200-MAINLINE-CONTROL THRU 0200-EXIT.                05876102
058762                                                                  05876202
058763     MOVE CAL-VERSION  TO  IPF-CAL-VERSION.                       05876302
058764                                                                  05876402
058765     GOBACK.                                                      05876502
058766                                                                  05876602
058767 0200-MAINLINE-CONTROL.                                           05876702
058768                                                                  05876802
058769     PERFORM 1000-EDIT-THE-BILL-INFO.                             05876902
058770                                                                  05877002
058771     IF  IPF-RTC = 00                                             05877102
058772         PERFORM 2000-ASSEMBLE-PPS-VARIABLES THRU                 05877202
058773                 2000-EXIT                                        05877302
058774         PERFORM 3000-CALC-PAYMENT THRU                           05877402
058775                 3000-EXIT.                                       05877502
058776                                                                  05877602
058777 0200-EXIT.   EXIT.                                               05877702
058778                                                                  05877802
058779 1000-EDIT-THE-BILL-INFO.                                         05877902
058780***************************************************************   05878002
058781*    BILL DATA EDITS IF ANY FAIL SET IPF-RTC                  *   05878102
058782*    AND DO NOT ATTEMPT TO PRICE.                             *   05878202
058783***************************************************************   05878302
058784     MOVE SPACES TO WK-COMORBIDITY-DATA.                          05878402
058785                                                                  05878502
058786     IF  IPF-RTC = 00                                             05878602
058787         IF  P-NEW-WAIVER-STATE                                   05878702
058788             MOVE 53 TO IPF-RTC.                                  05878802
058789*-------------------------------------------------------------*   05878902
058790*    FOR FY2011, REMOVED 014 & 015 AND ADDED 009              *   05879002
058791*-------------------------------------------------------------*   05879102
058792     IF  IPF-RTC = 00                                             05879202
058793         IF  BILL-DRG < 001                                       05879302
058794                OR = 009          OR = 016 OR = 017               05879402
058795                OR = 018 OR = 019 OR = 043 OR = 044               05879502
058796                OR = 045 OR = 046 OR = 047 OR = 048               05879602
058797                OR = 049 OR = 050 OR = 051 OR = 104               05879702
058798                OR = 105 OR = 106 OR = 107 OR = 108               05879802
058799                OR = 109 OR = 110 OR = 111 OR = 112               05879902
058800                OR = 118 OR = 119 OR = 120 OR = 126               05880002
058801                OR = 127 OR = 128 OR = 140 OR = 141               05880102
058802                OR = 142 OR = 143 OR = 144 OR = 145               05880202
058803                OR = 160 OR = 161 OR = 162 OR = 169               05880302
058804                OR = 170 OR = 171 OR = 172 OR = 173               05880402
058805                OR = 174 OR = 209 OR = 210 OR = 211               05880502
058806                OR = 212 OR = 213 OR = 214 OR = 265               05880602
058807                OR = 266 OR = 267 OR = 268 OR = 269               05880702
058808                OR = 270 OR = 271 OR = 272 OR = 273               05880802
058809                OR = 274 OR = 275 OR = 276 OR = 277               05880902
058810                OR = 278 OR = 279 OR = 317 OR = 318               05881002
058811                OR = 319 OR = 320 OR = 321 OR = 322               05881102
058812                OR = 323 OR = 324 OR = 325 OR = 359               05881202
058813                OR = 360 OR = 361 OR = 362 OR = 363               05881302
058814                OR = 364 OR = 365 OR = 366 OR = 367               05881402
058815                OR = 396 OR = 397 OR = 398 OR = 399               05881502
058816                OR = 400 OR = 401 OR = 402 OR = 403               05881602
058817                OR = 404 OR = 426 OR = 427 OR = 428               05881702
058818                OR = 429 OR = 430 OR = 431 OR = 447               05881802
058819                OR = 448 OR = 449 OR = 450 OR = 451               05881902
058820                OR = 452 OR = 518 OR = 519 OR = 520               05882002
058821                OR = 521 OR = 522 OR = 523 OR = 524               05882102
058822                OR = 525 OR = 526 OR = 527 OR = 528               05882202
058823                OR = 529 OR = 530 OR = 531 OR = 532               05882302
058824                OR = 567 OR = 568 OR = 569 OR = 570               05882402
058825                OR = 571 OR = 572 OR = 586 OR = 587               05882502
058826                OR = 588 OR = 589 OR = 590 OR = 591               05882602
058827                OR = 608 OR = 609 OR = 610 OR = 611               05882702
058828                OR = 612 OR = 613 OR = 631 OR = 632               05882802
058829                OR = 633 OR = 634 OR = 635 OR = 636               05882902
058830                OR = 646 OR = 647 OR = 648 OR = 649               05883002
058831                OR = 650 OR = 651 OR = 676 OR = 677               05883102
058832                OR = 678 OR = 679 OR = 680 OR = 681               05883202
058833                OR = 701 OR = 702 OR = 703 OR = 704               05883302
058834                OR = 705 OR = 706 OR = 719 OR = 720               05883402
058835                OR = 721 OR = 731 OR = 732 OR = 733               05883502
058836                OR = 751 OR = 752 OR = 753 OR = 762               05883602
058837                OR = 763 OR = 764 OR = 771 OR = 772               05883702
058838                OR = 773 OR = 783 OR = 784 OR = 785               05883802
058839                OR = 786 OR = 787 OR = 788 OR = 796               05883902
058840                OR = 797 OR = 798 OR = 805 OR = 806               05884002
058841                OR = 807 OR = 817 OR = 818 OR = 819               05884102
058842                OR = 831 OR = 832 OR = 833 OR = 850               05884202
058843                OR = 851 OR = 852 OR = 859 OR = 860               05884302
058844                OR = 861 OR = 873 OR = 874 OR = 875               05884402
058845                OR = 877 OR = 878 OR = 879 OR = 891               05884502
058846                OR = 891 OR = 892 OR = 892 OR = 893               05884602
058847                OR = 893 OR = 898 OR = 899 OR = 900               05884702
058848                OR = 910 OR = 911 OR = 912 OR = 924               05884802
058849                OR = 925 OR = 926 OR = 930 OR = 931               05884902
058850                OR = 932 OR = 936 OR = 937 OR = 938               05885002
058851                OR = 942 OR = 943 OR = 944 OR = 952               05885102
058852                OR = 953 OR = 954 OR = 960 OR = 961               05885202
058853                OR = 962 OR = 966 OR = 967 OR = 968               05885302
058854                OR = 971 OR = 972 OR = 973 OR = 978               05885402
058855                OR = 979 OR = 980 OR = 990 OR = 991               05885502
058856                OR = 992 OR = 993 OR = 994 OR = 995               05885602
058857                OR = 996 OR = 997                                 05885702
058858             MOVE 54 TO IPF-RTC.                                  05885802
058859                                                                  05885902
058860     IF IPF-RTC = 00                                              05886002
058861        IF  ((BILL-DISCHARGE-DATE < P-NEW-EFF-DATE) OR            05886102
058862             (BILL-DISCHARGE-DATE < W-CBSA-EFF-DATE))             05886202
058870              MOVE 55 TO IPF-RTC.                                 05887002
058871                                                                  05887102
058872     IF IPF-RTC = 00                                              05887202
058873         IF  BILL-LOS NOT NUMERIC OR                              05887302
058874             BILL-LOS = ZERO                                      05887402
058875             MOVE 56 TO IPF-RTC.                                  05887502
058876                                                                  05887602
058877     IF IPF-RTC = 00                                              05887702
058878         IF  BILL-AGE NOT NUMERIC OR                              05887802
058879             BILL-AGE = ZERO                                      05887902
058880             MOVE 57 TO IPF-RTC.                                  05888002
058881                                                                  05888102
058882 2000-ASSEMBLE-PPS-VARIABLES.                                     05888202
058883***************************************************************   05888302
058884*    THE APPROPRIATE SET OF THESE IPF VARIABLES ARE SELECTED  *   05888402
058885*    DEPENDING ON THE BILL DISCHARGE DATE AND EFFECTIVE DATE  *   05888502
058886*    OF THAT VARIABLE.                                        *   05888602
058887*    3/31/2009 - THE STANDARDIZATION FACTOR WAS USED ONLY ONCE*   05888702
058888*    TO CORRECT WHERE A COMPUTER CODE INCORRECTLY ASSIGNED    *   05888802
058889*    NON-TEACHING STATUS TO MOST TEACHING FACILITIES.         *   05888902
058890*    IT HAS BEEN COMMENTED OUT AS IT IS NO LONGER NEEDED.     *   05889002
058891***************************************************************   05889102
058892     MOVE ALL '0'  TO IPF-MF-VARIABLES.                           05889202
058893                                                                  05889302
058894     IF P-NEW-CBSA-HOSP-QUAL-IND IS EQUAL TO '1'                  05889402
058895        MOVE 0782.78  TO IPF-BUDGNUT-RATE-AMT                     05889502
058896        MOVE 0337.00  TO IPF-ECT-RATE-AMT                         05889602
058897     ELSE                                                         05889702
058898        MOVE 0767.33  TO IPF-BUDGNUT-RATE-AMT                     05889802
058899        MOVE 0330.35  TO IPF-ECT-RATE-AMT                         05889902
058900     END-IF.                                                      05890002
058901                                                                  05890102
058902     MOVE 12865.00 TO IPF-OUTL-THRES-AMT.                         05890202
058903                                                                  05890302
058904     MOVE 0.74800  TO IPF-LABOR-SHARE.                            05890402
058905     MOVE 0.25200  TO IPF-NLABOR-SHARE.                           05890502
058906                                                                  05890602
058907*    MOVE 0.82540  TO IPF-STD-FACTOR.                             05890702
058908                                                                  05890802
058909     MOVE ZEROES   TO WK-FED-PORTION                              05890902
058910                      WK-TEACH-PORTION.                           05891002
058911                                                                  05891102
058912     IF P-NEW-STATE = 02 OR 12                                    05891202
058913         MOVE P-NEW-COLA TO IPF-COLA                              05891302
058914     ELSE                                                         05891402
058915         MOVE 1.000 TO IPF-COLA.                                  05891502
058916                                                                  05891602
058917***************************************************************   05891702
058918***  GET THE DRG ADJUSTMENT FACTORES OR FIRST CODES               05891802
058919***************************************************************   05891902
058920                                                                  05892002
058921     PERFORM 2600-GET-DRG-FACTORS THRU 2600-EXIT.                 05892102
058922                                                                  05892202
058923     IF IPF-RTC = '60'                                            05892302
058924         MOVE '00' TO IPF-RTC                                     05892402
058925         PERFORM 2700-GET-FIRST-CODES THRU 2700-EXIT.             05892502
058926                                                                  05892602
058927*******************************************************           05892702
058928***  GET THE COMORBIDITY FACTORS                                  05892802
058929***************************************************************   05892902
058930                                                                  05893002
058931     PERFORM 3300-GET-COMORBIDITY THRU 3300-EXIT.                 05893102
058932                                                                  05893202
058933***************************************************************   05893302
058934***  GET THE WAGE-INDEX                                           05893402
058935***************************************************************   05893502
058936                                                                  05893602
058937     MOVE W-CBSA-WAGE-INDEX TO IPF-WAGE-INDEX.                    05893702
058938                                                                  05893802
058939***************************************************************   05893902
058940***  GET THE AGE ADJUSTMENT                                       05894002
058941***************************************************************   05894102
058942                                                                  05894202
058943     IF BILL-AGE < 45                                             05894302
058944        MOVE 1.00 TO IPF-AGE-ADJ                                  05894402
058945        GO TO 2000-SKIP.                                          05894502
058946                                                                  05894602
058947     IF BILL-AGE < 50                                             05894702
058948        MOVE 1.01 TO IPF-AGE-ADJ                                  05894802
058949        GO TO 2000-SKIP.                                          05894902
058950                                                                  05895002
058951     IF BILL-AGE < 55                                             05895102
058952        MOVE 1.02 TO IPF-AGE-ADJ                                  05895202
058953        GO TO 2000-SKIP.                                          05895302
058954                                                                  05895402
058955     IF BILL-AGE < 60                                             05895502
058956        MOVE 1.04 TO IPF-AGE-ADJ                                  05895602
058957        GO TO 2000-SKIP.                                          05895702
058958                                                                  05895802
058959     IF BILL-AGE < 65                                             05895902
058960        MOVE 1.07 TO IPF-AGE-ADJ                                  05896002
058961        GO TO 2000-SKIP.                                          05896102
058962                                                                  05896202
058963     IF BILL-AGE < 70                                             05896302
058964        MOVE 1.10 TO IPF-AGE-ADJ                                  05896402
058965        GO TO 2000-SKIP.                                          05896502
058966                                                                  05896602
058967     IF BILL-AGE < 75                                             05896702
058968        MOVE 1.13 TO IPF-AGE-ADJ                                  05896802
058969        GO TO 2000-SKIP.                                          05896902
058970                                                                  05897002
058971     IF BILL-AGE < 80                                             05897102
058972        MOVE 1.15 TO IPF-AGE-ADJ                                  05897202
058973        GO TO 2000-SKIP.                                          05897302
058974                                                                  05897402
058975     MOVE 1.17 TO IPF-AGE-ADJ.                                    05897502
058976                                                                  05897602
058977 2000-SKIP.                                                       05897702
058978                                                                  05897802
058979***************************************************************   05897902
058980***  GET THE TEACHING ADJUSTMENT                                  05898002
058981***************************************************************   05898102
058982                                                                  05898202
058983     IF P-NEW-INTERN-RATIO NUMERIC                                05898302
058984        COMPUTE IPF-TEACH-ADJ ROUNDED =                           05898402
058985              ((1 + P-NEW-INTERN-RATIO) ** 0.5150)                05898502
058986     ELSE                                                         05898602
058987        MOVE 1.00 TO IPF-TEACH-ADJ.                               05898702
058988                                                                  05898802
058989***************************************************************   05898902
058990***  GET THE RURAL ADJUSTMENT                                     05899002
058991***************************************************************   05899102
058992                                                                  05899202
058993     PERFORM 2100-CHECK-RURAL-ADJ                                 05899302
058994        THRU 2100-EXIT.                                           05899402
058995                                                                  05899502
058996***************************************************************   05899602
058997***  GET THE EMERGENCY ADJUSTMENT                                 05899702
058998***************************************************************   05899802
058999                                                                  05899902
059000     IF P-NEW-TEMP-RELIEF-IND = 'Y'                               05900002
059001        MOVE 1.31 TO IPF-EMERG-ADJ                                05900102
059002                     DAY-VALUE2 (1)                               05900202
059003     ELSE                                                         05900302
059004        MOVE 1.19 TO IPF-EMERG-ADJ                                05900402
059005                     DAY-VALUE2 (1).                              05900502
059006                                                                  05900602
059007***  CHECK FOR FACILITY W/O FULL SERVICE FROM CLAIM               05900702
059008     IF BILL-SRC-OF-ADMISSION = 'D'                               05900802
059009        MOVE 1.19 TO IPF-EMERG-ADJ                                05900902
059010                     DAY-VALUE2 (1).                              05901002
059011                                                                  05901102
059012***************************************************************   05901202
059013***  GET THE ECT ADJUSTED PAYMENT                                 05901302
059014***************************************************************   05901402
059015                                                                  05901502
059016     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            05901602
059017             (((IPF-ECT-RATE-AMT * IPF-LABOR-SHARE) *             05901702
059018                    W-CBSA-WAGE-INDEX)                            05901802
059019                           +                                      05901902
059020              ((IPF-ECT-RATE-AMT * IPF-NLABOR-SHARE) *            05902002
059021                       IPF-COLA)).                                05902102
059022                                                                  05902202
059023     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            05902302
059024             IPF-ECT-PAYMENT * BILL-ECT-NO-OF-UNITS.              05902402
059025                                                                  05902502
059026 2000-EXIT.   EXIT.                                               05902602
059027                                                                  05902702
059028 2100-CHECK-RURAL-ADJ.                                            05902802
059033                                                                  05903302
059034     IF P-NEW-CBSA-GEO-RURAL-CHECK                                05903402
059035        MOVE 1.17 TO IPF-GEO-RURAL-ADJ                            05903502
059036        MOVE 1.17 TO WS-IPF-GEO-RURAL-ADJ                         05903602
059037     ELSE                                                         05903702
059038        MOVE 1.00 TO IPF-GEO-RURAL-ADJ                            05903802
059039        MOVE 1.00 TO WS-IPF-GEO-RURAL-ADJ.                        05903902
059040                                                                  05904002
059041 2100-EXIT.   EXIT.                                               05904102
059042                                                                  05904202
059043 2600-GET-DRG-FACTORS.                                            05904302
059044                                                                  05904402
059045     SET DRGSUB TO 1.                                             05904502
059046     SEARCH TB-DRG-DATA2 VARYING DRGSUB                           05904602
059047         AT END                                                   05904702
059048            MOVE '60' TO IPF-RTC                                  05904802
059049            GO TO 2600-EXIT                                       05904902
059050         WHEN TB-DRG-CODE (DRGSUB) = BILL-DRG                     05905002
059051            MOVE TB-DRG-FACTOR (DRGSUB, 1) TO IPF-DRG-FACTOR.     05905102
059052                                                                  05905202
059053 2600-EXIT.    EXIT.                                              05905302
059054                                                                  05905402
059055 2700-GET-FIRST-CODES.                                            05905502
059056                                                                  05905602
059057     SET FSTSUB TO 1.                                             05905702
059058     SEARCH TB-FST-DATA2 VARYING FSTSUB                           05905802
059059       AT END                                                     05905902
059060          MOVE 1.00 TO IPF-DRG-FACTOR                             05906002
059061          GO TO 2700-EXIT                                         05906102
059062       WHEN  TB-FST-CODE (FSTSUB) = BILL-OTHER-DIAG-DATA(1)       05906202
059063          MOVE TB-FST-FACTOR (FSTSUB, 1) TO IPF-DRG-FACTOR.       05906302
059064                                                                  05906402
059065 2700-EXIT.    EXIT.                                              05906502
059066                                                                  05906602
059067 3000-CALC-PAYMENT.                                               05906702
059068***************************************************************   05906802
059069***  CALCULATE THE WAGE ADJ RATES                                 05906902
059070***************************************************************   05907002
059071                                                                  05907102
059072     COMPUTE IPF-LABOR-BASE-AMT ROUNDED =                         05907202
059073                ((IPF-BUDGNUT-RATE-AMT * IPF-LABOR-SHARE) *       05907302
059074                     W-CBSA-WAGE-INDEX).                          05907402
059075                                                                  05907502
059076     COMPUTE IPF-NLABOR-BASE-AMT ROUNDED =                        05907602
059077                ((IPF-BUDGNUT-RATE-AMT * IPF-NLABOR-SHARE) *      05907702
059078                     IPF-COLA).                                   05907802
059079                                                                  05907902
059080     COMPUTE IPF-WAGE-ADJ-AMT ROUNDED =                           05908002
059081                (IPF-LABOR-BASE-AMT + IPF-NLABOR-BASE-AMT).       05908102
059082                                                                  05908202
059083***************************************************************   05908302
059084***  CALCULATE ADJUSTED PER DIEM AMOUNT W/O TEACH-ADJ             05908402
059085***************************************************************   05908502
059086                                                                  05908602
059087     COMPUTE WK-ADJ-PER-DIEM-STEP2 ROUNDED =                      05908702
059088          (IPF-COMORB-FACTOR *                                    05908802
059089           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         05908902
059090           WS-IPF-GEO-RURAL-ADJ)                                  05909002
059091****       IPF-GEO-RURAL-ADJ)                                     05909102
059092                         *                                        05909202
059093                IPF-WAGE-ADJ-AMT.                                 05909302
059094                                                                  05909402
059095***************************************************************   05909502
059096***  CALCULATE THE DAY LOS FOR TOTAL PAYMENT W/O  TEACH-ADJ       05909602
059097***************************************************************   05909702
059098                                                                  05909802
059099     MOVE WK-ADJ-PER-DIEM-STEP2 TO IPF-ADJUSTED-PER-DIEM-AMT      05909902
059100                                   WK-PER-DIEM-AMT.               05910002
059101                                                                  05910102
059102     MOVE ZEROES TO DAYS-UPTO-21                                  05910202
059103                    DAYS-OVER-21                                  05910302
059104                    IPF-FED-PAYMENT.                              05910402
059105     MOVE 001    TO SUB                                           05910502
059106                    SUB2.                                         05910602
059107                                                                  05910702
059108     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       05910802
059109     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           05910902
059110                                                                  05911002
059111     IF WK-TOTAL-LOS > 21                                         05911102
059112        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                05911202
059113        MOVE 21 TO DAYS-UPTO-21                                   05911302
059114     ELSE                                                         05911402
059115        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        05911502
059116                                                                  05911602
059117     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            05911702
059118             SUB FROM SUB2 BY 1 UNTIL                             05911802
059119             SUB > DAYS-UPTO-21.                                  05911902
059120                                                                  05912002
059121     IF WK-TOTAL-LOS > 21                                         05912102
059122        IF BILL-LOS > 0                                           05912202
059123           IF DAYS-OVER-21 > BILL-LOS                             05912302
059124              MOVE BILL-LOS  TO DAYS-OVER-21                      05912402
059125           END-IF                                                 05912502
059126        END-IF                                                    05912602
059127        COMPUTE IPF-FED-PAYMENT ROUNDED =                         05912702
059128                IPF-FED-PAYMENT +                                 05912802
059129       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         05912902
059130                         DAY-VALUE2 (22)))                        05913002
059131     END-IF.                                                      05913102
059140                                                                  05914002
059150     MOVE IPF-FED-PAYMENT TO WK-FED-PORTION.                      05915002
059160                                                                  05916002
059170     MOVE ZEROES TO IPF-FED-PAYMENT.                              05917002
059180                                                                  05918002
059190***************************************************************   05919002
059200     IF IPF-TEACH-ADJ = 1.00                                      05920002
059210        MOVE ZEROES TO WK-ADJ-PER-DIEM-STEP1                      05921002
059220                       WK-TEACH-PORTION                           05922002
059230        GO TO 3000-BYPASS-TEACH.                                  05923002
059240                                                                  05924002
059250***************************************************************   05925002
059260***  CALCULATE ADJUSTED PER DIEM AMOUNT WITH TEACHING-ADJ         05926002
059270***************************************************************   05927002
059280                                                                  05928002
059290     COMPUTE WK-ADJ-PER-DIEM-STEP1 ROUNDED =                      05929002
059300          (IPF-COMORB-FACTOR *                                    05930002
059310           IPF-AGE-ADJ * IPF-DRG-FACTOR *                         05931002
059320****       IPF-TEACH-ADJ * IPF-GEO-RURAL-ADJ)                     05932002
059321           IPF-TEACH-ADJ * WS-IPF-GEO-RURAL-ADJ)                  05932102
059330                         *                                        05933002
059340                IPF-WAGE-ADJ-AMT.                                 05934002
059350                                                                  05935002
059360***************************************************************   05936002
059370***  CALCULATE THE ADJUSTED PER DIEM AMOUNT                       05937002
059380***************************************************************   05938002
059390                                                                  05939002
059400     COMPUTE  WK-PER-DIEM-AMT ROUNDED =                           05940002
059410             WK-ADJ-PER-DIEM-STEP1 - WK-ADJ-PER-DIEM-STEP2.       05941002
059420                                                                  05942002
059430     MOVE WK-ADJ-PER-DIEM-STEP1 TO IPF-ADJUSTED-PER-DIEM-AMT.     05943002
059440                                                                  05944002
059450***************************************************************   05945002
059460***  CALCULATE THE DAY LOS FOR TEACH ONLY                         05946002
059470***************************************************************   05947002
059480                                                                  05948002
059490     MOVE ZEROES TO DAYS-UPTO-21                                  05949002
059500                    DAYS-OVER-21                                  05950002
059510                    IPF-FED-PAYMENT.                              05951002
059520                                                                  05952002
059530     MOVE 001    TO SUB                                           05953002
059540                    SUB2.                                         05954002
059550                                                                  05955002
059560     COMPUTE SUB2 = SUB2 + BILL-PRIOR-DAYS.                       05956002
059570     COMPUTE WK-TOTAL-LOS = BILL-LOS + BILL-PRIOR-DAYS.           05957002
059580                                                                  05958002
059590     IF WK-TOTAL-LOS > 21                                         05959002
059600        COMPUTE DAYS-OVER-21 = (WK-TOTAL-LOS - 21)                05960002
059610        MOVE 21 TO DAYS-UPTO-21                                   05961002
059620     ELSE                                                         05962002
059630        MOVE WK-TOTAL-LOS TO DAYS-UPTO-21.                        05963002
059640                                                                  05964002
059650     PERFORM 3100-GET-EACH-DAY THRU 3100-EXIT  VARYING            05965002
059660             SUB FROM SUB2 BY 1 UNTIL                             05966002
059670             SUB > DAYS-UPTO-21.                                  05967002
059680                                                                  05968002
059690     IF WK-TOTAL-LOS > 21                                         05969002
059700        IF BILL-LOS > 0                                           05970002
059710           IF DAYS-OVER-21 > BILL-LOS                             05971002
059720              MOVE BILL-LOS  TO DAYS-OVER-21                      05972002
059730           END-IF                                                 05973002
059740        END-IF                                                    05974002
059750        COMPUTE IPF-FED-PAYMENT ROUNDED =                         05975002
059760                IPF-FED-PAYMENT +                                 05976002
059770       (DAYS-OVER-21 * (WK-PER-DIEM-AMT *                         05977002
059780                         DAY-VALUE2 (22)))                        05978002
059790     END-IF.                                                      05979002
059800                                                                  05980002
059810     MOVE IPF-FED-PAYMENT TO WK-TEACH-PORTION.                    05981002
059820                                                                  05982002
059830     MOVE ZEROES TO IPF-FED-PAYMENT.                              05983002
059840                                                                  05984002
059850***************************************************************   05985002
059860***  ADD FED AND TEACHING INPUT TO OULTLIER                       05986002
059870***************************************************************   05987002
059880 3000-BYPASS-TEACH.                                               05988002
059890                                                                  05989002
059900     COMPUTE IPF-FED-PAYMENT ROUNDED =                            05990002
059910                      WK-FED-PORTION + WK-TEACH-PORTION.          05991002
059920                                                                  05992002
059930***************************************************************   05993002
059940***  CHECK FOR OUTLIER TO BE APPLIED                              05994002
059950***************************************************************   05995002
059960                                                                  05996002
059970     IF ((BILL-PATIENT-STATUS = '30' AND                          05997002
059980          BILL-OUTL-OCCUR-IND  = 'Y')                             05998002
059990                     OR                                           05999002
060000         (BILL-PATIENT-STATUS NOT = '30'))                        06000002
060010          PERFORM 3050-GET-OUTLIER THRU 3050-EXIT.                06001002
060020                                                                  06002002
060030***************************************************************   06003002
060040***  RETURN 100% PPS AMOUNT  FOR STOP LOSS PROVISION              06004002
060050***  NOT BLENDED                                                  06005002
060060***************************************************************   06006002
060070                                                                  06007002
060080      COMPUTE IPF-100PCT-STOPLOS-AMT ROUNDED =                    06008002
060090              WK-FED-PORTION + IPF-OUTLIER-PAYMENT +              06009002
060100              IPF-ECT-PAYMENT + WK-TEACH-PORTION.                 06010002
060200                                                                  06020002
060210     COMPUTE IPF-FED-PAYMENT ROUNDED =                            06021002
060220                WK-FED-PORTION * 1.00                             06022002
060230     COMPUTE IPF-ECT-PAYMENT ROUNDED =                            06023002
060240                IPF-ECT-PAYMENT * 1.00                            06024002
060250     COMPUTE IPF-TEACH-PAYMENT ROUNDED =                          06025002
060260                WK-TEACH-PORTION * 1.00                           06026002
060270     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        06027002
060280                IPF-OUTLIER-PAYMENT * 1.00                        06028002
060290      COMPUTE IPF-FAC-PAYMENT ROUNDED =                           06029002
060300                P-NEW-FAC-SPEC-RATE * .0.                         06030002
060310                                                                  06031002
060320     COMPUTE IPF-TOT-PAYMENT ROUNDED =                            06032002
060330             IPF-FED-PAYMENT + IPF-FAC-PAYMENT +                  06033002
060340             IPF-ECT-PAYMENT + IPF-TEACH-PAYMENT +                06034002
060350             IPF-OUTLIER-PAYMENT.                                 06035002
060360                                                                  06036002
060370     IF IPF-RTC = 00                                              06037002
060380        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      06038002
060390           MOVE 03 TO IPF-RTC.                                    06039002
060400     IF IPF-RTC = 02                                              06040002
060410        IF BILL-PRIOR-DAYS IS GREATER THAN 0                      06041002
060420           MOVE 04 TO IPF-RTC.                                    06042002
060430                                                                  06043002
060440 3000-EXIT.   EXIT.                                               06044002
060450                                                                  06045002
060460************************************                              06046002
060470***  CALCULATE THE OUTLIER PAYMENT                                06047002
060480************************************                              06048002
060490 3050-GET-OUTLIER.                                                06049002
060500                                                                  06050002
060510************************************                              06051002
060520** CALCULATE THE ADJUSTED FIXED                                   06052002
060530**    DOLLAR LOSS THRESHOLD                                       06053002
060540************************************                              06054002
060550                                                                  06055002
060560     COMPUTE IPF-OUTL-LABOR-BASE-AMT ROUNDED =                    06056002
060570                ((IPF-OUTL-THRES-AMT * IPF-LABOR-SHARE) *         06057002
060580                     W-CBSA-WAGE-INDEX).                          06058002
060590                                                                  06059002
060600     COMPUTE IPF-OUTL-NLABOR-BASE-AMT ROUNDED =                   06060002
060610                ((IPF-OUTL-THRES-AMT * IPF-NLABOR-SHARE) *        06061002
060620                     IPF-COLA).                                   06062002
060630                                                                  06063002
060640     COMPUTE IPF-OUTL-THRES-ADJ-AMT ROUNDED =                     06064002
060650           ((IPF-OUTL-LABOR-BASE-AMT +                            06065002
060660             IPF-OUTL-NLABOR-BASE-AMT) *                          06066002
060670****         IPF-GEO-RURAL-ADJ *                                  06067002
060671             WS-IPF-GEO-RURAL-ADJ *                               06067102
060680             IPF-TEACH-ADJ) +                                     06068002
060690             IPF-FED-PAYMENT +                                    06069002
060700             IPF-ECT-PAYMENT.                                     06070002
060710                                                                  06071002
060720**  NOTE> IPF-FED-PAYMENT CONTAINS NO ECT OR OUTL PAYMENT         06072002
060730**           AT THIS POINT IN THE PROGRAM LOGIC                   06073002
060740                                                                  06074002
060750************************************                              06075002
060760** CALCULATE ELIGIBLE OUTLIER COSTS                               06076002
060770************************************                              06077002
060780                                                                  06078002
060790     MOVE P-NEW-OPER-CSTCHG-RATIO TO IPF-CSTCHG-RATIO.            06079002
060800     COMPUTE IPF-OUTL-COST ROUNDED =                              06080002
060810             (BILL-CHARGES-CLAIMED * P-NEW-OPER-CSTCHG-RATIO).    06081002
060820                                                                  06082002
060830     MOVE '02' TO IPF-RTC.                                        06083002
060840                                                                  06084002
060850     IF IPF-OUTL-COST < IPF-OUTL-THRES-ADJ-AMT                    06085002
060860        MOVE '00' TO IPF-RTC                                      06086002
060870        MOVE ZEROES TO IPF-OUTLIER-PAYMENT                        06087002
060880        GO TO 3050-EXIT.                                          06088002
060890                                                                  06089002
060900     COMPUTE IPF-OUTL-ADJ-COST ROUNDED =                          06090002
060910             (IPF-OUTL-COST - IPF-OUTL-THRES-ADJ-AMT).            06091002
060920                                                                  06092002
060930     COMPUTE IPF-OUTL-PER-DIEM-AMT ROUNDED =                      06093002
060940            (IPF-OUTL-ADJ-COST / BILL-LOS).                       06094002
060950                                                                  06095002
060960     MOVE ZEROES TO DAYS-UPTO-9                                   06096002
060970                    DAYS-OVER-9.                                  06097002
060980                                                                  06098002
060990     IF BILL-LOS > 9                                              06099002
061000        COMPUTE DAYS-OVER-9 = (BILL-LOS - 9)                      06100002
061010        MOVE 9 TO DAYS-UPTO-9                                     06101002
061020     ELSE                                                         06102002
061030        MOVE BILL-LOS TO DAYS-UPTO-9.                             06103002
061040                                                                  06104002
061050     COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                        06105002
061060            (DAYS-UPTO-9 * (IPF-OUTL-PER-DIEM-AMT * .80)).        06106002
061070                                                                  06107002
061080     IF BILL-LOS > 9                                              06108002
061090        COMPUTE IPF-OUTLIER-PAYMENT ROUNDED =                     06109002
061100                IPF-OUTLIER-PAYMENT +                             06110002
061110       (DAYS-OVER-9 * (IPF-OUTL-PER-DIEM-AMT * .60)).             06111002
061120                                                                  06112002
061130     IF IPF-OUTLIER-PAYMENT = ZEROES                              06113002
061140        MOVE '00' TO IPF-RTC.                                     06114002
061150                                                                  06115002
061160 3050-EXIT.   EXIT.                                               06116002
061170                                                                  06117002
061180 3100-GET-EACH-DAY.                                               06118002
061190                                                                  06119002
061200     COMPUTE IPF-FED-PAYMENT ROUNDED =                            06120002
061210             IPF-FED-PAYMENT + (WK-PER-DIEM-AMT *                 06121002
061220                                  DAY-VALUE2 (SUB)).              06122002
061230                                                                  06123002
061240 3100-EXIT.   EXIT.                                               06124002
061250                                                                  06125002
061260 3300-GET-COMORBIDITY.                                            06126002
061270                                                                  06127002
061280     INITIALIZE SW-CATS.                                          06128002
061290     MOVE BILL-DIAG-PROC-DATA TO WK-COMORBIDITY-DATA.             06129002
061300     MOVE 01.0000 TO HOLDADJ.                                     06130002
061310                                                                  06131002
061320     PERFORM 4000-CAT-SEARCH THRU 4000-EXIT                       06132002
061330       VARYING X1 FROM 1 BY 1 UNTIL X1 > 25                       06133002
061340            OR SW-STOP-CATS = 'Y'.                                06134002
061350                                                                  06135002
061360     MOVE HOLDADJ TO IPF-COMORB-FACTOR.                           06136002
061370                                                                  06137002
061380 3300-EXIT.   EXIT.                                               06138002
061390     EJECT                                                        06139002
061400******************************************************************06140002
061410* EACH CATEGORY CAN ONLY BE HIT ONCE FOR EACH BILL               *06141002
061420******************************************************************06142002
061430 4000-CAT-SEARCH.                                                 06143002
061440                                                                  06144002
061450     IF DDXX (X1) = SPACES                                        06145002
061460         MOVE 'Y'    TO SW-STOP-CATS                              06146002
061470         GO TO 4000-EXIT.                                         06147002
061480                                                                  06148002
061490     PERFORM 4010-CAT1-SEARCH        THRU 4010-EXIT.              06149002
061500     PERFORM 4020-CAT2-SEARCH        THRU 4020-EXIT.              06150002
061510     PERFORM 4030-CAT3-SEARCH        THRU 4030-EXIT.              06151002
061520     PERFORM 4040-CAT4-SEARCH        THRU 4040-EXIT.              06152002
061530     PERFORM 4050-CAT5-SEARCH        THRU 4050-EXIT.              06153002
061540     PERFORM 4060-CAT6-SEARCH        THRU 4060-EXIT.              06154002
061550     PERFORM 4070-CAT7-SEARCH        THRU 4070-EXIT.              06155002
061560     PERFORM 4080-CAT8-SEARCH        THRU 4080-EXIT.              06156002
061570     PERFORM 4090-CAT9-SEARCH        THRU 4090-EXIT.              06157002
061580     PERFORM 4100-CAT10-SEARCH       THRU 4100-EXIT.              06158002
061590     PERFORM 4110-CAT11-SEARCH       THRU 4110-EXIT.              06159002
061600     PERFORM 4120-CAT12-SEARCH       THRU 4120-EXIT.              06160002
061610     PERFORM 4130-CAT13-SEARCH       THRU 4130-EXIT.              06161002
061620     PERFORM 4140-CAT14-SEARCH       THRU 4140-EXIT.              06162002
061630     PERFORM 4150-CAT15-SEARCH       THRU 4150-EXIT.              06163002
061640     PERFORM 4160-CAT16-SEARCH       THRU 4160-EXIT.              06164002
061650     PERFORM 4170-CAT17-SEARCH       THRU 4170-EXIT.              06165002
061660                                                                  06166002
061670 4000-EXIT.                                                       06167002
061680     EXIT.                                                        06168002
061690     EJECT                                                        06169002
061700***************************************************************   06170002
061710* DEVELOPMENTAL DISABILITIES                                  *   06171002
061720***************************************************************   06172002
061730 4010-CAT1-SEARCH.                                                06173002
061740                                                                  06174002
061750     IF SW-CAT1 = 'Y'                                             06175002
061760        GO TO 4010-EXIT.                                          06176002
061770                                                                  06177002
061780     SEARCH ALL CAT1-DATA                                         06178002
061790        AT END                                                    06179002
061800          GO TO 4010-EXIT                                         06180002
061810        WHEN                                                      06181002
061820          CAT1-CODE (IX-CAT1) = DDXX (X1)                         06182002
061830          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.04                06183002
061840          MOVE 'Y' TO SW-CAT1.                                    06184002
061850                                                                  06185002
061860 4010-EXIT.                                                       06186002
061870     EXIT.                                                        06187002
061880     EJECT                                                        06188002
061890***************************************************************   06189002
061900* COAGULATION FACTOR DEFICITS                                 *   06190002
061910***************************************************************   06191002
061920 4020-CAT2-SEARCH.                                                06192002
061930                                                                  06193002
061940     IF SW-CAT2 = 'Y'                                             06194002
061950        GO TO 4020-EXIT.                                          06195002
061960                                                                  06196002
061970     SEARCH ALL CAT2-DATA                                         06197002
061980        AT END                                                    06198002
061990          GO TO 4020-EXIT                                         06199002
062000        WHEN                                                      06200002
062010          CAT2-CODE (IX-CAT2) = DDXX (X1)                         06201002
062020          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                06202002
062030          MOVE 'Y' TO SW-CAT2.                                    06203002
062040                                                                  06204002
062050 4020-EXIT.                                                       06205002
062060     EXIT.                                                        06206002
062070     EJECT                                                        06207002
062080***************************************************************   06208002
062090* TRACHEOSTOMY                                                *   06209002
062100***************************************************************   06210002
062110 4030-CAT3-SEARCH.                                                06211002
062120                                                                  06212002
062130     IF SW-CAT3 = 'Y'                                             06213002
062140        GO TO 4030-EXIT.                                          06214002
062150                                                                  06215002
062160     SEARCH ALL CAT3-DATA                                         06216002
062170        AT END                                                    06217002
062180          GO TO 4030-EXIT                                         06218002
062190        WHEN                                                      06219002
062200          CAT3-CODE (IX-CAT3) = DDXX (X1)                         06220002
062210          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.06                06221002
062220          MOVE 'Y' TO SW-CAT3.                                    06222002
062230                                                                  06223002
062240 4030-EXIT.                                                       06224002
062250     EXIT.                                                        06225002
062260     EJECT                                                        06226002
062270***************************************************************   06227002
062280* RENAL FAILURE, ACUTE                                        *   06228002
062290***************************************************************   06229002
062300 4040-CAT4-SEARCH.                                                06230002
062310                                                                  06231002
062320     IF SW-CAT4 = 'Y'                                             06232002
062330        GO TO 4040-EXIT.                                          06233002
062340                                                                  06234002
062350     SEARCH ALL CAT4-DATA                                         06235002
062360        AT END                                                    06236002
062370          GO TO 4040-EXIT                                         06237002
062380        WHEN                                                      06238002
062390          CAT4-CODE (IX-CAT4) = DDXX (X1)                         06239002
062400          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06240002
062410          MOVE 'Y' TO SW-CAT4.                                    06241002
062420                                                                  06242002
062430 4040-EXIT.                                                       06243002
062440     EXIT.                                                        06244002
062450     EJECT                                                        06245002
062460***************************************************************   06246002
062470* RENAL FAILURE, CHRONIC     EFFECTIVE 10/01/2005             *   06247002
062480***************************************************************   06248002
062490 4050-CAT5-SEARCH.                                                06249002
062500                                                                  06250002
062510     IF SW-CAT5 = 'Y'                                             06251002
062520        GO TO 4050-EXIT.                                          06252002
062530                                                                  06253002
062540     SEARCH ALL CAT5-DATA                                         06254002
062550        AT END                                                    06255002
062560          GO TO 4050-EXIT                                         06256002
062570        WHEN                                                      06257002
062580          CAT5-CODE (IX-CAT5) = DDXX (X1)                         06258002
062590          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06259002
062600          MOVE 'Y' TO SW-CAT5.                                    06260002
062610                                                                  06261002
062620 4050-EXIT.                                                       06262002
062630     EXIT.                                                        06263002
062640     EJECT                                                        06264002
062650***************************************************************   06265002
062660* ONCOLOGY TREATMENT - DIAGNOSIS CODES                        *   06266002
062670***************************************************************   06267002
062680 4060-CAT6-SEARCH.                                                06268002
062690                                                                  06269002
062700     IF SW-CAT6 = 'Y'                                             06270002
062710        GO TO 4060-EXIT.                                          06271002
062720                                                                  06272002
062730     SEARCH ALL CAT6-DATA                                         06273002
062740        AT END                                                    06274002
062750          GO TO 4060-EXIT                                         06275002
062760        WHEN                                                      06276002
062770          CAT6-CODE (IX-CAT6) = DDXX (X1)                         06277002
062780          MOVE SPACE TO SW-CAT6P                                  06278002
062790          PERFORM 4065-CAT6P-SEARCH THRU 4065-EXIT                06279002
062800                  VARYING X2 FROM 1 BY 1 UNTIL X2 > 25            06280002
062810                  OR SW-CAT6P = 'Y'.                              06281002
062820                                                                  06282002
062830 4060-EXIT.                                                       06283002
062840     EXIT.                                                        06284002
062850     EJECT                                                        06285002
062860***************************************************************   06286002
062870* ONCOLOGY TREATMENT - PROCEDURE CODES                        *   06287002
062880***************************************************************   06288002
062890 4065-CAT6P-SEARCH.                                               06289002
062900                                                                  06290002
062910     SEARCH ALL CAT6P-DATA                                        06291002
062920        AT END                                                    06292002
062930          GO TO 4065-EXIT                                         06293002
062940        WHEN                                                      06294002
062950          CAT6P-CODE (IX-CAT6P) = SRGX (X2)                       06295002
062960          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                06296002
062970          MOVE 'Y' TO SW-CAT6                                     06297002
062980          MOVE 'Y' TO SW-CAT6P.                                   06298002
062990                                                                  06299002
063000 4065-EXIT.                                                       06300002
063010     EXIT.                                                        06301002
063020     EJECT                                                        06302002
063030***************************************************************   06303002
063040* UNCONTROLLED DIABETES-MELLITUS W OR WO COMPLICATIONS        *   06304002
063050***************************************************************   06305002
063060 4070-CAT7-SEARCH.                                                06306002
063070                                                                  06307002
063080     IF SW-CAT7 = 'Y'                                             06308002
063090        GO TO 4070-EXIT.                                          06309002
063100                                                                  06310002
063110     SEARCH ALL CAT7-DATA                                         06311002
063120        AT END                                                    06312002
063130          GO TO 4070-EXIT                                         06313002
063140        WHEN                                                      06314002
063150          CAT7-CODE (IX-CAT7) = DDXX (X1)                         06315002
063160          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.05                06316002
063170          MOVE 'Y' TO SW-CAT7.                                    06317002
063180                                                                  06318002
063190 4070-EXIT.                                                       06319002
063200     EXIT.                                                        06320002
063210     EJECT                                                        06321002
063220***************************************************************   06322002
063230* SEVERE PROTEIN CALORTIE MALNUTRITION                        *   06323002
063240***************************************************************   06324002
063250 4080-CAT8-SEARCH.                                                06325002
063260                                                                  06326002
063270     IF SW-CAT8 = 'Y'                                             06327002
063280        GO TO 4080-EXIT.                                          06328002
063290                                                                  06329002
063300     SEARCH ALL CAT8-DATA                                         06330002
063310        AT END                                                    06331002
063320          GO TO 4080-EXIT                                         06332002
063330        WHEN                                                      06333002
063340          CAT8-CODE (IX-CAT8) = DDXX (X1)                         06334002
063350          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.13                06335002
063360          MOVE 'Y' TO SW-CAT8.                                    06336002
063370                                                                  06337002
063380 4080-EXIT.                                                       06338002
063390     EXIT.                                                        06339002
063400     EJECT                                                        06340002
063410***************************************************************   06341002
063420* EATING AND CONDUCT DISORDERS                                *   06342002
063430***************************************************************   06343002
063440 4090-CAT9-SEARCH.                                                06344002
063450                                                                  06345002
063460     IF SW-CAT9 = 'Y'                                             06346002
063470        GO TO 4090-EXIT.                                          06347002
063480                                                                  06348002
063490     SEARCH ALL CAT9-DATA                                         06349002
063500        AT END                                                    06350002
063510          GO TO 4090-EXIT                                         06351002
063520        WHEN                                                      06352002
063530          CAT9-CODE (IX-CAT9) = DDXX (X1)                         06353002
063540          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                06354002
063550          MOVE 'Y' TO SW-CAT9.                                    06355002
063560                                                                  06356002
063570 4090-EXIT.                                                       06357002
063580     EXIT.                                                        06358002
063590     EJECT                                                        06359002
063600***************************************************************   06360002
063610* INFECTIOUS DISEASE                                          *   06361002
063620***************************************************************   06362002
063630 4100-CAT10-SEARCH.                                               06363002
063640                                                                  06364002
063650     IF SW-CAT10 = 'Y'                                            06365002
063660        GO TO 4100-EXIT.                                          06366002
063670                                                                  06367002
063680     SEARCH ALL CAT10-DATA                                        06368002
063690        AT END                                                    06369002
063700          GO TO 4100-EXIT                                         06370002
063710        WHEN                                                      06371002
063720          CAT10-CODE (IX-CAT10) = DDXX (X1)                       06372002
063730          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.07                06373002
063740          MOVE 'Y' TO SW-CAT10.                                   06374002
063750                                                                  06375002
063760 4100-EXIT.                                                       06376002
063770     EXIT.                                                        06377002
063780     EJECT                                                        06378002
063790***************************************************************   06379002
063800* DRUG AND/OR ALCOHOL INDUCED MENTAL DISORDERS                *   06380002
063810***************************************************************   06381002
063820 4110-CAT11-SEARCH.                                               06382002
063830                                                                  06383002
063840     IF SW-CAT11 = 'Y'                                            06384002
063850        GO TO 4110-EXIT.                                          06385002
063860                                                                  06386002
063870     SEARCH ALL CAT11-DATA                                        06387002
063880        AT END                                                    06388002
063890          GO TO 4110-EXIT                                         06389002
063900        WHEN                                                      06390002
063910          CAT11-CODE (IX-CAT11) = DDXX (X1)                       06391002
063920          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.03                06392002
063930          MOVE 'Y' TO SW-CAT11.                                   06393002
063940                                                                  06394002
063950 4110-EXIT.                                                       06395002
063960     EXIT.                                                        06396002
063970     EJECT                                                        06397002
063980***************************************************************   06398002
063990* CARDIAC CONDITIONS                                          *   06399002
064000***************************************************************   06400002
064010 4120-CAT12-SEARCH.                                               06401002
064020                                                                  06402002
064030     IF SW-CAT12 = 'Y'                                            06403002
064040        GO TO 4120-EXIT.                                          06404002
064050                                                                  06405002
064060     SEARCH ALL CAT12-DATA                                        06406002
064070        AT END                                                    06407002
064080          GO TO 4120-EXIT                                         06408002
064090        WHEN                                                      06409002
064100          CAT12-CODE (IX-CAT12) = DDXX (X1)                       06410002
064110          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06411002
064120          MOVE 'Y' TO SW-CAT12.                                   06412002
064130                                                                  06413002
064140 4120-EXIT.                                                       06414002
064150     EXIT.                                                        06415002
064160     EJECT                                                        06416002
064170***************************************************************   06417002
064180* GANGRENE                                                    *   06418002
064190***************************************************************   06419002
064200 4130-CAT13-SEARCH.                                               06420002
064210                                                                  06421002
064220     IF SW-CAT13 = 'Y'                                            06422002
064230        GO TO 4130-EXIT.                                          06423002
064240                                                                  06424002
064250     SEARCH ALL CAT13-DATA                                        06425002
064260        AT END                                                    06426002
064270          GO TO 4130-EXIT                                         06427002
064280        WHEN                                                      06428002
064290          CAT13-CODE (IX-CAT13) = DDXX (X1)                       06429002
064300          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.10                06430002
064310          MOVE 'Y' TO SW-CAT13.                                   06431002
064320                                                                  06432002
064330 4130-EXIT.                                                       06433002
064340     EXIT.                                                        06434002
064350     EJECT                                                        06435002
064360***************************************************************   06436002
064370* CHRONIC OBSTRUCTIVE PULMONARY DISEASE - EFFECTIVE 10/01/2005*   06437002
064380***************************************************************   06438002
064390 4140-CAT14-SEARCH.                                               06439002
064400                                                                  06440002
064410     IF SW-CAT14 = 'Y'                                            06441002
064420        GO TO 4140-EXIT.                                          06442002
064430                                                                  06443002
064440     SEARCH ALL CAT14-DATA                                        06444002
064450        AT END                                                    06445002
064460          GO TO 4140-EXIT                                         06446002
064470        WHEN                                                      06447002
064480          CAT14-CODE (IX-CAT14) = DDXX (X1)                       06448002
064490          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.12                06449002
064500          MOVE 'Y' TO SW-CAT14.                                   06450002
064510                                                                  06451002
064520 4140-EXIT.                                                       06452002
064530     EXIT.                                                        06453002
064540     EJECT                                                        06454002
064550***************************************************************   06455002
064560* ARTIFICIAL OPENINGS - DIGESTIVE AND URINARY                 *   06456002
064570***************************************************************   06457002
064580 4150-CAT15-SEARCH.                                               06458002
064590                                                                  06459002
064600     IF SW-CAT15 = 'Y'                                            06460002
064610        GO TO 4150-EXIT.                                          06461002
064620                                                                  06462002
064630     SEARCH ALL CAT15-DATA                                        06463002
064640        AT END                                                    06464002
064650          GO TO 4150-EXIT                                         06465002
064660        WHEN                                                      06466002
064670          CAT15-CODE (IX-CAT15) = DDXX (X1)                       06467002
064680          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.08                06468002
064690          MOVE 'Y' TO SW-CAT15.                                   06469002
064700                                                                  06470002
064710 4150-EXIT.                                                       06471002
064720     EXIT.                                                        06472002
064730     EJECT                                                        06473002
064740***************************************************************   06474002
064750* SEVERE MUSCLOSKELETAL AND CONNECTIVE TISSUE                 *   06475002
064760***************************************************************   06476002
064770 4160-CAT16-SEARCH.                                               06477002
064780                                                                  06478002
064790     IF SW-CAT16 = 'Y'                                            06479002
064800        GO TO 4160-EXIT.                                          06480002
064810                                                                  06481002
064820     SEARCH ALL CAT16-DATA                                        06482002
064830        AT END                                                    06483002
064840          GO TO 4160-EXIT                                         06484002
064850        WHEN                                                      06485002
064860          CAT16-CODE (IX-CAT16) = DDXX (X1)                       06486002
064870          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.09                06487002
064880          MOVE 'Y' TO SW-CAT16.                                   06488002
064890                                                                  06489002
064900 4160-EXIT.                                                       06490002
064910     EXIT.                                                        06491002
064920     EJECT                                                        06492002
064930***************************************************************   06493002
064940* POISONING                                                   *   06494002
064950***************************************************************   06495002
064960 4170-CAT17-SEARCH.                                               06496002
064970                                                                  06497002
064980     IF SW-CAT17 = 'Y'                                            06498002
064990        GO TO 4170-EXIT.                                          06499002
065000                                                                  06500002
065010     SEARCH ALL CAT17-DATA                                        06501002
065020        AT END                                                    06502002
065030          GO TO 4170-EXIT                                         06503002
065040        WHEN                                                      06504002
065050          CAT17-CODE (IX-CAT17) = DDXX (X1)                       06505002
065060          COMPUTE HOLDADJ ROUNDED = HOLDADJ * 1.11                06506002
065070          MOVE 'Y' TO SW-CAT17.                                   06507002
065080                                                                  06508002
065090 4170-EXIT.                                                       06509002
065100     EXIT.                                                        06510002
065110                                                                  06511002
065120***************************************************************   06512002
065130******       L A S T   S O U R C E   S T A T E M E N T    *****   06513002
065140***************************************************************   06514002
