       IDENTIFICATION DIVISION.
       PROGRAM-ID.  DISK-YEDEK.
       AUTHOR.        HASAN TURAN.
       DATE-WRITTEN.   20/12/1994.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. PLEXUS-P75.
       OBJECT-COMPUTER. PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
      * COPY "BASLIK1.CBL".
       DATA DIVISION.
       FILE SECTION.
      * COPY "FD-BASLI.CBL".
       WORKING-STORAGE SECTION.
       77 YO         PIC 99.
       77 SW         PIC 99.
       77 CEV        PIC X.

       1 COMMAND-LIN-STRING    PIC X(80) VALUE "COPY *.DAT A:".
       1 COMMAND-LIN-STRING1   PIC X(80) VALUE "COPY CBIL.LBR A".
       1 COMMAND-LIN-STRING2   PIC X(80) VALUE "COPY *.IDX A:".
       1 COMMAND-LIN-STRING3   PIC X(80) VALUE "COPY *.SCL A:".
       1 RESULT                PIC X COMP-X.
       1 FUNC                  PIC X COMP-X VALUE 35.
       1 COMMAND-LIN.
         3 COMMAND-LIN-LENGTH  PIC X COMP-X VALUE ZERO.

       1  FUNC2 PIC 99.
          88 F1 VALUE  02.
          88 F2 VALUE  03.
          88 F3 VALUE  04.
          88 F4 VALUE  05.
          88 F5 VALUE  06.
          88 F6 VALUE  07.
          88 F7 VALUE  08.
          88 F8 VALUE  09.
          88 F9 VALUE  10.
          88 ESC VALUE  28.
       PROCEDURE DIVISION.
      *DECLARATIVES.
      *YO1 SECTION 49. 
      *    USE AFTER STANDARD ERROR PROCEDURE ON BASLIK.
      *YO2.
      *    EXIT.
      *END DECLARATIVES.
      *MAIN SECTION 00.
       KKK.
      *     ACCEPT DATE-1 FROM DATE.
      *     MOVE 19 TO TX-YIL1.       MOVE T1-YIL TO TX-YIL2.
      *     MOVE 1 TO GUN1 AY1 K3     MOVE 31 TO GUN2.
      *     MOVE T-YIL TO YIL1.       MOVE T-AY  TO AY2.
       P41.
      *     OPEN INPUT BASLIK.
      *     MOVE DATE-1 TO G-TARIH.
      *     READ BASLIK NEXT AT END GO K1A.
      * K1A. 
      *     CLOSE BASLIK.
      *     MOVE BASLIK1 TO Z-BASLIK.
      *    SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
      *    MOVE "WHITE" TO BACKGROUND-COLOR.
       KK1.
      *    MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       K2. 
       H1. MOVE 0 TO SW YO.
           DISPLAY
           " Cari - Stok - Fatura                    " LINE 1 POSITION 1
                WITH BACKGROUND-COLOR 7 FOREGROUND-COLOR 1
             ERASE
           "                     DòSKETE YEDEKLEME " LINE 1 POSITION 42.
             
       BAS.
           IF SW = 27 OR YO = 14 GO SON.
           IF SW = 1 GO YEDEK.
           DISPLAY " " LINE 10 ERASE EOS
           "Bu bîlÅmde Data Dosyalarçnçn Diskete kopyalama iülemi yapçlç
      -"r." LINE 10 POSITION 1
            "Yedeklenen Bilgileri kullanmak iáin "  LINE 14 POSITION 1
            "C:\CARI>COPY a:*.* <ENTER> iülemi yapçlabilir." 
              LINE 15 POSITION 1
           "<Enter> Yedeklemeye Baüla, <Esc> Äçkçü " 
              LINE 25 POSITION 1 .

            ACCEPT CEV LINE 24 POSITION 75
                WITH BACKGROUND-COLOR 4 FOREGROUND-COLOR 3.
      *     DISPLAY    "GELDòM 3 "    LINE 18 POSITION 15.
       PAL.
            ACCEPT FUNC2 FROM ESCAPE KEY.
      *     ACCEPT FUNC2 LINE 22 POSITION 35 WITH UPDATE.
            IF ESC GO SON.
            IF F1 GO SON.

       YEDEK.
           DISPLAY " " LINE 24 ERASE EOS
             "≤±  Diskete Bilgiler Yedeklenmeye Baüladç Bekleyiniz. ±≤"
             LINE 24 POSITION 10.
           DISPLAY COMMAND-LIN-STRING UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

           DISPLAY COMMAND-LIN-STRING1 UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.
           DISPLAY COMMAND-LIN-STRING2 UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.
      *     DISPLAY COMMAND-LIN-STRING3 UPON COMMAND-LINE.
      *     CALL X"91" USING RESULT, FUNC, COMMAND-LIN.
       CIKIS.
           DISPLAY " " LINE 24 ERASE EOS
             "≤      Yedekleme BòTTò .   ENTER a Dokunun.         ≤"
             LINE 24 POSITION 14
             "≤      Yedekleme BòTTò .   ENTER a Dokunun.         ≤"
             LINE 25 POSITION 14
            ACCEPT CEV LINE 24 POSITION 75.
       SON.
           EXIT PROGRAM.