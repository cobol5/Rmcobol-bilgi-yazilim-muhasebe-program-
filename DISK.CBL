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
      *COPY "BASLIK1.CBL".
       DATA DIVISION.
       FILE SECTION.
      *COPY "FD-BASLI.CBL".
       WORKING-STORAGE SECTION.
       77 SW          PIC 99.
       77 CEV         PIC X.
       1 CIZ          PIC X(80)  VALUE ALL "ƒ".
       1 COMMAND-LIN-STRING    PIC X(80) VALUE "COPY *.DAT YEDEK".
       1 COMMAND-LIN-STRING1   PIC X(80) VALUE "COPY CBIL.LBR YEDEK".
       1 COMMAND-LIN-STRING2   PIC X(80) VALUE "COPY *.IDX YEDEK".
       1 COMMAND-LIN-STRING3   PIC X(80) VALUE "COPY . YED".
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
       H1.
           MOVE 0 TO SW.
           DISPLAY
           "                                         " LINE 1 POSITION 1
                WITH BACKGROUND-COLOR 7 FOREGROUND-COLOR 1 REVERSE-VIDEO
              ERASE
           "                  Hard Diske Yedekleme " LINE 1 POSITION 42
             WITH REVERSE-VIDEO 
             CIZ LINE 23 POSITION 1 .
       BAS.
           IF SW = 27 OR SW = 14 GO SON.
           IF SW = 1 GO YEDEK.
      *     MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 10 ERASE EOS
           "Bu bîlÅmde Data Dosyalarçnçn Diske kopyalama iülemi yapçlçr"
              LINE 10 POSITION 1
            "Yedeklenen Bilgileri kullanmak iáin " LINE 14 POSITION 1
            "C:\KUAFERA>COPY YEDEK\. <enter> iülemi yapçlçr." 
              LINE 15 POSITION 1
           "<Enter> Yedeklemeye Baüla, <Esc> Äçkçü " LINE 25 POSITION 1.
            ACCEPT CEV LINE 24 POSITION 75
                WITH BACKGROUND-COLOR 4 FOREGROUND-COLOR 3.
       PAL.
            ACCEPT FUNC2 FROM ESCAPE KEY.
      *     IF FUNC2 = 01 GO SON.
            IF ESC GO SON.
            IF F1 GO SON.
       YEDEK.
      *     MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 24 ERASE EOS
            "≤±  Diske Bilgiler Yedeklenmeye Baüladç Bekleyiniz. ±≤"
            LINE 24 POSITION 10.

           DISPLAY COMMAND-LIN-STRING UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

           DISPLAY COMMAND-LIN-STRING1 UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

           DISPLAY COMMAND-LIN-STRING2 UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.
           DISPLAY COMMAND-LIN-STRING3 UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.
       CIKIS.
           DISPLAY " " LINE 24 ERASE EOS
            "≤      Yedekleme BòTTò .   ENTER a Dokunun.         ≤"
                LINE 24 POSITION 14
            "≤      Yedekleme BòTTò .   ENTER a Dokunun.         ≤"
                LINE 25 POSITION 14

            ACCEPT CEV LINE 24 POSITION 75.
       SON.
           EXIT PROGRAM.
