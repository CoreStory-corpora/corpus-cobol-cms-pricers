      *****************************************************************
      * FQHCCAL-linkage.cpy                                            *
      *---------------------------------------------------------------*
      * EXTRACTED VERBATIM from the FQHC v2019.2 README (lines 96-175),*
      * which publishes the LINKAGE SECTION of FQHCCAL.                *
      * Not a CMS-shipped member - created locally so the interface    *
      * parses as COBOL. README.txt remains intact and authoritative.  *
      *****************************************************************
       LINKAGE SECTION.

      ***************************************************************
      ***************************************************************
      ***                                                         ***
      **         LINKAGE SECTION INPUT AND OUTPUT RECORDS          **
      ***                                                         ***
      ***************************************************************
      ***************************************************************
      *                                                             *
      *   1) INPUT RECORD FROM CONTRACTOR                           *
      *   2) OUTPUT RECORD TO CONTRACTOR                            *
      *                                                             *
      ***************************************************************


      ***************************************************************
      *  INPUT RECORD FROM THE CONTRACTOR                           *
      *-------------------------------------------------------------*
      * BELOW ARE THE VARIABLES THAT WILL BE PASSED TO PRICER FROM  *
      * THE CONTRACTOR (INCLUDES ITEMS FROM THE CLAIM AND IOCE;     *
      * CLAIM LEVEL AND LINE LEVEL VARIABLES)                       *
      ***************************************************************
       01  INPUT-RECORD.
           05  I-CLAIM-LEVEL-INPUT.
               10  I-PROVIDER-NUMBER          PIC X(06).
               10  I-CARRIER-LOCALITY.
                   15  I-CARRIER              PIC X(05).
                   15  I-LOCALITY             PIC X(02).
               10  I-MA-PLAN-AMT              PIC 9(09)V99.
               10  I-SRVC-FROM-DATE           PIC 9(08).
               10  I-SRVC-THRU-DATE           PIC 9(08).
               10  I-SRVC-LINE-CNT            PIC 9(03).
           05  I-SERVICE-LINE OCCURS 450 TIMES
                     DEPENDING ON I-SRVC-LINE-CNT.
               10  I-LINE-LEVEL-INPUT.
                   15  I-HCPCS                PIC X(05).
                   15  I-MODIFIERS.
                       20  I-MODIFIER-1       PIC X(02).
                       20  I-MODIFIER-2       PIC X(02).
                       20  I-MODIFIER-3       PIC X(02).
                       20  I-MODIFIER-4       PIC X(02).
                       20  I-MODIFIER-5       PIC X(02).
                   15  I-LINE-SRVC-DATE       PIC 9(08).
                   15  I-REVENUE-CODE         PIC X(04).
                   15  I-TOT-UNITS            PIC 9(09).
                   15  I-COV-UNITS            PIC 9(09).
                   15  I-COV-CHARGES          PIC 9(09)V99.
               10  I-IOCE-LINE-FLAGS.
                   15  I-SRVC-IND             PIC X(02).
                   15  I-PYMT-IND             PIC X(02).
                   15  I-DISCOUNT-FACT        PIC 9(01).
                   15  I-LITEM-DENY-REJ-FLAG  PIC X(01).
                   15  I-PKG-FLAG             PIC X(01).
                   15  I-PYMT-ADJ-FLAG        PIC X(02).
                   15  I-PYMT-METHOD-FLAG     PIC X(01).
                   15  I-LITEM-ACT-FLAG       PIC X(01).
                   15  I-COMP-ADJ-FLAG        PIC X(02).



      ***************************************************************
      *  OUTPUT RECORD TO THE CONTRACTOR                            *
      *-------------------------------------------------------------*
      *   BELOW ARE THE VARIABLES THAT WILL BE PASSED BACK TO THE   *
      *   CONTRACTOR ASSOCIATED WITH THE BILL BEING PROCESSED       *
      ***************************************************************
       01  OUTPUT-RECORD.
           05  O-CLAIM-LEVEL-OUTPUT.
               10  O-CALC-VERS                PIC X(07).
               10  O-TOT-CLM-PYMT             PIC 9(09)V99.
               10  O-TOT-CLM-COIN             PIC 9(09)V99.
               10  O-GEO-ADJ-FACT             PIC 9(01)V9(04).
               10  O-CLM-RETURN-CODE          PIC 9(02).
           05  O-LINE-LEVEL-OUTPUT OCCURS 450 TIMES
                   DEPENDING ON I-SRVC-LINE-CNT.
               10  O-LITEM-PYMT               PIC 9(09)V99.
               10  O-LITEM-ADD-ON-PYMT        PIC 9(09)V99.
               10  O-LITEM-COIN               PIC 9(09)V99.
               10  O-LITEM-RETURN-CODE        PIC 9(02).

      *****************************************************************
      * CALL SIGNATURE (README lines 185-186), commented:              *
      *****************************************************************
      *PROCEDURE DIVISION  USING INPUT-RECORD
      *                          OUTPUT-RECORD.
