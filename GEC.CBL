       IDENTIFICATION DIVISION.
       PROGRAM-ID.    CURSER.
       AUTHOR.        H.TURAN.
       DATE-WRITTEN.  4/10/1999.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. CELERON-366.
       OBJECT-COMPUTER. CELERON-366.            
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       COPY "MENU1.CBL".
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-MENU.CBL".
       WORKING-STORAGE SECTION.

       1 COMMAND-LIN-STRING.
          2                   PIC X(3) VALUE "CD ".
          2 KLASOR            PIC X(8).

       1 RESULT PIC X COMP-X.
       1 FUNC   PIC X COMP-X VALUE 35.
       1 COMMAND-LIN.
         3 COMMAND-LIN-LENGTH     PIC X COMP-X VALUE ZERO.
       77 CEV  PIC X .
       77 HA  PIC XX .

       PROCEDURE DIVISION.
       A.
	   MOVE 1 TO MENU-NO.
	   OPEN INPUT MENU.
           IF HA = "9("           DISPLAY " " LINE 23 ERASE EOS
            "   MENU òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI. "
               LINE 23 POSITION 13 
            "C:\MEMUR3\KLASôR-ADI>BAKIM MENU.DAT yaz ve <ENTER>'a Dokun"
               LINE 24 POSITION 11 
           "Komut Satçrçna Äçkmak iáin Ctrl+Break Tuülarçna Beraber Doku
      -"nunuz" LINE 25 POSITION 10 
             ACCEPT CEV LINE 25 POSITION 78             CLOSE MENU.
	   IF HA = "35"  DISPLAY
		" MenÅ Dosya yok.  Programcçnçza Baüvurunuz. "
		LINE 25 POSITION 10 WITH REVERSE-VIDEO BLINK
		ACCEPT CEV LINE 25 POSITION 55
			CLOSE MENU OPEN OUTPUT MENU 
			CLOSE MENU OPEN I-O    MENU  close MENU  GO M1.
           READ MENU RECORD KEY MENU-NO 
              INVALID KEY  CLOSE MENU      GO son.
       M1.
           CLOSE MENU.
           MOVE K-SEC TO KLASOR. 
           DISPLAY COMMAND-LIN-STRING UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.
       SON.
	   EXIT PROGRAM.
