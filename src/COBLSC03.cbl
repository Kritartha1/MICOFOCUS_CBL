       IDENTIFICATION DIVISION.
       PROGRAM-ID. COBLSC03.
	   AUTHOR. LUCAS CHAPMAN.
	   DATE-WRITTEN. 4/29/2020.
	   DATE-COMPILED.





       ENVIRONMENT DIVISION.
	   INPUT-OUTPUT SECTION.
	   FILE-CONTROL.


           SELECT SALES-MASTER
			   ASSIGN TO 
               'C:\IHCC\SPRING TERM 2020\COBOL II\COBLSC03\FURN.DAT'
			   ORGANIZATION IS LINE SEQUENTIAL.


		   SELECT FURN-MASTER
			   ASSIGN TO 
               'C:\IHCC\SPRING TERM 2020\COBOL II\COBLSC03\FURNCODE.DAT'
			   ORGANIZATION IS LINE SEQUENTIAL.

		   SELECT PRTOUT
		       ASSIGN TO 
			   'C:\IHCC\SPRING TERM 2020\COBOL II\COBLSC03\CBLSMRY.PRT '
		       ORGANIZATION IS RECORD SEQUENTIAL.

       DATA DIVISION.
	   FILE SECTION.

       FD  SALES-MASTER
		   LABEL RECORD IS STANDARD
		   DATA RECORD IS ST-REC
		   RECORD CONTAINS 42 CHARACTERS.
	   
	   01  ST-REC.
		   05  ST-SLM-NUM               PIC 99.
		   05  ST-DAY                   PIC 9.
		   05  ST-AMOUNT                PIC S9(5)V99.
		   05  ST-FUR-CODE              PIC 9.
		   05  ST-SALES-DATE            PIC 9(6).
		   05  ST-SLM-NAME              PIC X(25).

	   FD  FURN-MASTER
	   	   LABEL RECORD IS STANDARD
	   	   DATA RECORD IS FURN-TYPE
	   	   RECORD CONTAINS 1 CHARACTERS.

	   01  FURN-TYPE.
	   	   05  FT-FURN-CODE	            PIC 9.

       FD  PRTOUT
		   LABEL RECORD IS OMITTED
		   RECORD CONTAINS 132 CHARACTERS
		   DATA RECORD IS PRTLINE
		   LINAGE IS 60 WITH FOOTING AT 56.
		   
       01  PRTLINE                      PIC X(132).

	   WORKING-STORAGE SECTION.
       01  WORK-AREA.
		   05  MORE-RECS                PIC X      VALUE 'Y'.
		   05  C-PCTR                   PIC 99     VALUE 0.

		   05  PRINT-SW                 PIC X.
		   05  GT-SW                    PIC X      VALUE 'N'.

		   05  FUR-SUB                  PIC 99     VALUE 0.
		   05  SALESPERSON-SUB          PIC 99     VALUE 0.
		   05  DAY-SUB                  PIC 9      VALUE 0.


	   01  PASSED-DATA.
		   05  PD-FURN-CODE             PIC 9.
		   05  PD-FURN-DESC             PIC X(22).

	   01  CURRENT-DATE-AND-TIME.
		   05  I-DATE.
			   10  I-YYYY               PIC 9(4).
			   10  I-MM                 PIC 99.
       		   10  I-DD                 PIC 99.
		   05  I-TIME                   PIC X(11).


	   01  COMPANY-TITLE-LINE.
	   	   05  FILLER                   PIC X(6)   VALUE 'DATE: '.
		   05  O-MM                     PIC XX.
		   05  FILLER                   PIC X      VALUE '/'.
		   05  O-DD                     PIC XX.
	   	   05  FILLER					PIC X	   VALUE '/'.
		   05  O-YYYY                   PIC X(4).
		   05  FILLER                   PIC X(36)  VALUE ' '.
		   05  FILLER                   PIC X(28)  VALUE 
                                        'JUST FITS FURNITURE EMPORIUM'.
           05  FILLER				    PIC X(44)  VALUE ' '.
		   05  FILLER                   PIC X(6)   VALUE 'PAGE: '.
		   05  O-PCTR                   PIC Z9.


	   01  REPORT-TITLE-LINE.
		   05  FILLER                   PIC X(55)  VALUE ' '. 
 	       05  FILLER                   PIC X(22)  VALUE 
                                              'CHAPMAN''S SALES REPORT'.
		   05  FILLER                   PIC X(55)  VALUE ' '.


       01  COL-HDGS-LINE.
		   05  FILLER                   PIC X(11)  VALUE 'SALESPERSON'.
		   05  FILLER                   PIC X(19)  VALUE ' '.
		   05  FILLER                   PIC X(6)   VALUE 'MONDAY'.
		   05  FILLER                   PIC X(5)   VALUE ' '.
		   05  FILLER                   PIC X(7)   VALUE 'TUESDAY'.
		   05  FILLER                   PIC X(5)   VALUE ' '.
		   05  FILLER                   PIC X(9)   VALUE'WEDNESDAY'.
		   05  FILLER                   PIC X(3)   VALUE ' '.
		   05  FILLER                   PIC X(8)   VALUE'THURSDAY'.
		   05  FILLER                   PIC X(4)   VALUE ' '.
		   05  FILLER                   PIC X(6)   VALUE 'FRIDAY'.
		   05  FILLER                   PIC X(6)   VALUE ' '.
		   05  FILLER                   PIC X(12)  VALUE 'SATURDAY    '.
		   05  FILLER                   PIC X(6)   VALUE 'SUNDAY'.
		   05  FILLER                   PIC X(9)   VALUE ' '.
		   05  FILLER                   PIC X(12)  VALUE 'WEEKLY TOTAL'.

	   01  BLANK-LINE.
		   05  FILLER                   PIC X(132) VALUE ' '.
		   

	   01  T-GT-FURNITURE-DATA.
		   05  T-GT-FURNITURE           OCCURS 9.
		       10  T-GT-FUR-NAME        PIC X(22). 
			   10  T-GT-FUR-TOTAL       PIC S9(9)V99.
       

	   01  T-SALES-DATA.
		   05  T-SALES-INFO             OCCURS 15.
		       10  T-SALESPERSON        PIC X(25).
			   10  T-DAILY-SALES-INFO   OCCURS 7.
				   15  T-DAILY-SALES    PIC S9(7)V99.


	   01  T-ACC-WEEKLY-TOTALS-DATA.
		   05  T-ACC-WEEKLY-TOTALS-INFO OCCURS 15.
			   10  T-ACC-WEEKLY-TOTALS  PIC S9(9)V99.


	   01  DETAIL-LINE                  OCCURS 15.
		   05  O-SALESPERSON-DATA.
		       10  O-SALESPERSON        PIC X(25).
		       10  FILLER               PIC X      VALUE ' '.
		   05  T-DAILY-SALES-DATA       OCCURS 7.
		       10  O-DAILY-SALES        PIC -ZZZZZZZ.99.
			   10  FILLER               PIC X      VALUE ' '.
		   05  FILLER                   PIC X      VALUE ' '.
		   05  O-ACC-WEEKLY-TOTALS      PIC -$$$$,$$$,$$$.99.


       01  T-GT-DAILY-SALES-TOTALS-DATA.
		   05  T-GT-DAILY-TOTALS-INFO   OCCURS 7.
		       10  T-GT-DAILY-TOTALS    PIC S9(9)V99.


       01  GRAND-TOTAL-LINE.
		   05  FILLER                   PIC X(26)  VALUE 'DAILY TOTALS'.
		   05  T-DAILY-TOTALS-DATA      OCCURS 7.
		       10  O-GT-DAILY-TOTALS    PIC -ZZZZZZZ.99.
			   10  FILLER               PIC X      VALUE ' '.
		   05  FILLER                   PIC X(22)  VALUE ' '.


       01  GRAND-TOTALS-REPORT-TITLE.
		   05  FILLER                   PIC X(54)  VALUE ' '.
		   05  FILLER                   PIC X(24)  VALUE 
                                            'CHAPMAN''S SUMMARY REPORT'.
		   05  FILLER                   PIC X(54)  VALUE ' '.


	   01  GRAND-TOTALS-COL-HDGS-LINE.
		   05  FILLER                   PIC X(45)  VALUE ' '.
		   05  FILLER                   PIC X(14)  VALUE 
                                                   'FURNITURE NAME'.
	       05  FILLER                   PIC X(16)  VALUE ' '.
		   05  FILLER                   PIC X(12)  VALUE 'WEEKLY SALES'.
		   05  FILLER                   PIC X(45)  VALUE ' '.


	   01  GRAND-TOTALS-LINE.
		   05  FILLER                   PIC X(45)  VALUE ' '.
           05  O-GT-FUR-NAME            PIC X(25).
		   05  FILLER                   PIC X      VALUE ' '.
		   05  O-GT-FUR-TOTAL           PIC -$$$$,$$$,$$$.99.
		   05  FILLER                   PIC X(45)  VALUE ' '.

       PROCEDURE DIVISION.
       L1-MAIN.
		   PERFORM L2-INIT.
		   PERFORM L2-MAINLINE
			   UNTIL MORE-RECS = 'N'.
		   PERFORM L2-CLOSING.
	       STOP RUN.

       L2-INIT.
		   OPEN INPUT SALES-MASTER.
		   OPEN INPUT FURN-MASTER.
		   OPEN OUTPUT PRTOUT.

		   MOVE FUNCTION CURRENT-DATE TO CURRENT-DATE-AND-TIME.
		   MOVE I-YYYY TO O-YYYY.
		   MOVE I-MM TO O-MM.
		   MOVE I-DD TO O-DD.


		   PERFORM L3-CALL-SUBROUTINE
               VARYING FUR-SUB FROM 1 BY 1
				   UNTIL FUR-SUB > 9.

		   CLOSE FURN-MASTER.
		   
		   PERFORM L9-READ.
		   PERFORM L9-HDGS.


		   INITIALIZE T-SALES-DATA.
		   INITIALIZE T-ACC-WEEKLY-TOTALS-DATA.
		   INITIALIZE T-GT-DAILY-SALES-TOTALS-DATA.

	   L2-MAINLINE.
		   PERFORM L3-CALCS.
		   PERFORM L9-READ.

	   L2-CLOSING.
		   PERFORM L4-SALESPERSONS
               VARYING SALESPERSON-SUB FROM 1 BY 1
				   UNTIL SALESPERSON-SUB > 15.

		   WRITE PRTLINE FROM GRAND-TOTAL-LINE
			   AFTER ADVANCING 2 LINES.


		   MOVE 'Y' TO GT-SW.
		   PERFORM L9-HDGS.

		   PERFORM L4-FURNITURE-TOTALS
			   VARYING FUR-SUB FROM 1 BY 1
				   UNTIL FUR-SUB > 9.

		   CLOSE SALES-MASTER.
		   CLOSE PRTOUT.


	   L3-CALL-SUBROUTINE.

		   READ FURN-MASTER.


		   MOVE FT-FURN-CODE TO PD-FURN-CODE.
		   MOVE ' ' TO PD-FURN-DESC.


		   CALL 'CBLLOAD' USING PASSED-DATA.

		   MOVE PD-FURN-DESC TO T-GT-FUR-NAME(FUR-SUB).

		   MOVE 0 TO T-GT-FUR-TOTAL(FUR-SUB).

	   L3-CALCS.

		   MOVE ST-SLM-NAME TO T-SALESPERSON(ST-SLM-NUM).
		   ADD ST-AMOUNT TO T-DAILY-SALES(ST-SLM-NUM, ST-DAY).
		   ADD ST-AMOUNT TO T-GT-FUR-TOTAL(ST-FUR-CODE).


		   ADD ST-AMOUNT TO T-ACC-WEEKLY-TOTALS(ST-SLM-NUM).


		   ADD ST-AMOUNT TO T-GT-DAILY-TOTALS(ST-DAY).


	   L4-SALESPERSONS.

		   MOVE T-SALESPERSON(SALESPERSON-SUB) TO O-SALESPERSON(
			   SALESPERSON-SUB)
		   MOVE T-ACC-WEEKLY-TOTALS(SALESPERSON-SUB) TO 
               O-ACC-WEEKLY-TOTALS(SALESPERSON-SUB)
		   PERFORM L5-SALES 
	           VARYING DAY-SUB FROM 1 BY 1
			       UNTIL DAY-SUB > 7



		   IF PRINT-SW = 'Y'
               WRITE PRTLINE FROM DETAIL-LINE(SALESPERSON-SUB)
                   AFTER ADVANCING 1 LINE.


	   L4-FURNITURE-TOTALS.
		   MOVE T-GT-FUR-NAME(FUR-SUB) TO O-GT-FUR-NAME.
		   MOVE T-GT-FUR-TOTAL(FUR-SUB) TO O-GT-FUR-TOTAL.
		   WRITE PRTLINE FROM GRAND-TOTALS-LINE
			   AFTER ADVANCING 1 LINE.


	   L5-SALES.
		   MOVE T-DAILY-SALES(SALESPERSON-SUB, DAY-SUB) TO 
			   O-DAILY-SALES(SALESPERSON-SUB, DAY-SUB).


		   IF T-ACC-WEEKLY-TOTALS(SALESPERSON-SUB) = 0
			   MOVE 'N' TO PRINT-SW
		   ELSE
			   MOVE 'Y' TO PRINT-SW
		   END-IF
		   MOVE T-ACC-WEEKLY-TOTALS(SALESPERSON-SUB) TO 
               O-ACC-WEEKLY-TOTALS(SALESPERSON-SUB).

	   L9-READ.
		   READ SALES-MASTER
			   AT END
				   MOVE 'N' TO MORE-RECS.


	   L9-HDGS.
		   ADD 1 TO C-PCTR.

		   IF GT-SW = 'N'

			   MOVE C-PCTR TO O-PCTR
			   WRITE PRTLINE FROM COMPANY-TITLE-LINE
				   AFTER ADVANCING PAGE
			   WRITE PRTLINE FROM REPORT-TITLE-LINE
				   AFTER ADVANCING 1 LINE
			   WRITE PRTLINE FROM COL-HDGS-LINE
				   AFTER ADVANCING 2 LINES
			   WRITE PRTLINE FROM BLANK-LINE
				   AFTER ADVANCING 1 LINE
		   ELSE

			   MOVE C-PCTR TO O-PCTR
			   WRITE PRTLINE FROM COMPANY-TITLE-LINE
				   AFTER ADVANCING PAGE
			   WRITE PRTLINE FROM GRAND-TOTALS-REPORT-TITLE
				   AFTER ADVANCING 1 LINE
			   WRITE PRTLINE FROM GRAND-TOTALS-COL-HDGS-LINE
				   AFTER ADVANCING 2 LINES
               WRITE PRTLINE FROM BLANK-LINE
				   AFTER ADVANCING 1 LINE.