       IDENTIFICATION DIVISION.
       PROGRAM-ID.    CURSER.
       DATE-WRITTEN.  4/10/1990.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   PLEXUS-P75.
       OBJECT-COMPUTER.   PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       COPY "MENU1.CBL".
       COPY "BASLIK1.CBL".
       COPY "END1.CBL".
       COPY "KURUM1.CBL".
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-END.CBL".
       COPY "FD-MENU.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-KURUM.CBL".
       WORKING-STORAGE SECTION.
       1 SX.
         2 SEC  PIC X(20)  OCCURS 13 TIMES.
       1 SZ.
         2 SECZ PIC X(7)   OCCURS 10 TIMES.
       1 ADI.
         2 AAA  PIC X      OCCURS 25 TIMES.

       1 ADI-K.
         2 KARSILAS       PIC X OCCURS 15 TIMES.
       1 SZ.
         2 SECA PIC X(11) OCCURS 8 TIMES.

       1 SZ.
         2 SECN PIC X(13) OCCURS 8 TIMES.

       1 SZ.
         2 SECB PIC X(14) OCCURS 9 TIMES.

       77 CEVAP        PIC A.
       77 CEV          PIC A.

       1 COMMAND-LIN-STRING-MEM3.
         2             PIC X(10) VALUE "CD..".

       1 COMMAND-LIN-STRING-MD.
         2             PIC X(11) VALUE "MD\FMUHASE\".
         2 KLASOR      PIC X(8).

       1 COMMAND-LIN-STRING-KLASOR.
         2             PIC X(11) VALUE "CD\FMUHASE\".
         2 KLASOR2     PIC X(8).

       1 COMMAND-LIN-STRING2.
         2             PIC X(10) VALUE "MD DERS".

       1 COMMAND-LIN-STRING3.
         2             PIC X(8)  VALUE "MD YEDEK".

       1 COMMAND-LIN-STRING4.
         2             PIC X(11) VALUE "CD..".

       1 COMMAND-LIN-STRING.
          2                   PIC X(3) VALUE "CD ".
          2 KLASOR3           PIC X(8).

       1 RESULT PIC X COMP-X.
       1 FUNC   PIC X COMP-X VALUE 35.
       1 COMMAND-LIN.
          3 COMMAND-LIN-LENGTH     PIC X COMP-X VALUE ZERO.

       1 ASAYI.
         2 SAYI1       PIC X(8)      OCCURS 100 TIMES.
         2 DEG11       PIC Z(8)      OCCURS 100 TIMES.

       1 SZ.
         2 SECY        PIC X(16)     OCCURS 8   TIMES.

       1 DIZ-AD-SOY.
         2 DIZ-AD      PIC X(14)     OCCURS 100 TIMES.

       77 KOL1            PIC 9999.
       77 K1              PIC 9999.
       77 N1              PIC 9999.
       77 N2              PIC 9999.
       77 J               PIC 9999.
       77 T               PIC 9999.
       77 KURUM-KOD1      PIC 9(5).
       77 Z-SIRA-NO       PIC Z(5).
       77 S-SON           PIC 9999.
       77 NEY             PIC 99.
       77 J2              PIC 9999.
       77 JJJ             PIC 9999.
      *77 AL              PIC X.
       77 Z-S             PIC ZZZ.
       77 Z-MAAS-SIRA   PIC ZZZ.
       77 SAYFA3          PIC 999.
       77 Z-SAYFA3        PIC ZZZ.

       77 Z-BASLIK1    PIC X(40) JUST RIGHT.
       77 SAT          PIC 99.
       77 S            PIC 999.
       77 SSS          PIC 999.
       77 SAT5         PIC 999.
       77 KK           PIC 99.
       77 SW           PIC 999.
        1 YOL          PIC 9(6).

       77 HA           PIC XX.
       77 SIF          PIC XX.
       77 SAY          PIC 99.
       77 SON-SATIR    PIC 99.
       77 K            PIC 999.
       77 N            PIC 999.
       77 KZ           PIC 999.
       77 K1Z          PIC 999.
       77 SON1         PIC 99.
       77 SON5         PIC 99.
       77 SON-1        PIC 99.
       77 DON          PIC 99.
       77 DON-1        PIC 99.
       77 SONZ         PIC 99.
       77 SONZ-1       PIC 99.
       77 DONZ         PIC 99.
       77 DONZ-1       PIC 99.

       1  AL PIC 99.
          88 F1      VALUE  02.
          88 F2      VALUE  03.
          88 F3      VALUE  04.
          88 F4      VALUE  05.
          88 F5      VALUE  06.
          88 F6      VALUE  07.
          88 F7      VALUE  08.
          88 F8      VALUE  09.
          88 F9      VALUE  10.
          88 F10     VALUE  11.
          88 YUKARIX VALUE  53.
          88 ASAGIX  VALUE  54.
          88 ENTER1  VALUE  00.
          88 ESC     VALUE  28.

       77 CIZ         PIC X(8)   VALUE ALL "Õ".
       77 CIZ1        PIC X(16)  VALUE ALL "Õ".
       77 CIZ3        PIC X(13)  VALUE ALL "Õ".
      *77 CIZ2        PIC X(11)  VALUE ALL "Õ".
       77 CIZ4        PIC X(14)  VALUE ALL "Õ".
       77 AKCIZ4      PIC X(7)  VALUE ALL "Õ".
       77 AKCIZ42     PIC X(7)  VALUE ALL "Õ".
       77 AKCIZ4A     PIC X(30) VALUE ALL "Õ".
       77 GRF5A       PIC X     VALUE "∫".
       77 SOLUST      PIC X     VALUE "…".
       77 SAGUST      PIC X     VALUE "ª".
       77 SOLALT      PIC X     VALUE "»".
       77 GRF4        PIC X     VALUE "Ã".
       77 SAGALT      PIC X     VALUE "º".
       77 GRF9        PIC X     VALUE "π".
       1  CONTROL-VALUE.
          2                          PIC X(4).
              88  INTENSITY-HIGH     VALUE "HIGH".
              88  INTENSITY-LOW      VALUE "LOW".
              88  INTENSITY-OFF      VALUE "OFF".
          2                          PIC X(12).
              88  NO-REVERSE-VIDEO   VALUE " NO REVERSE".
      *COPY "RENK.CBL".
      *SCREEN SECTION.
      *COPY "RENK.CBL".

       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON KURUM  BASLIK  ENDLESS
               MENU.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           MOVE 4 TO KOL1.
      *     DISPLAY COMMAND-LIN-STRING-MEM3 UPON COMMAND-LINE.
      *     CALL X"91" USING RESULT, FUNC,    COMMAND-LIN.

	   OPEN INPUT MENU.
	   MOVE 1 TO MENU-NO.
	   IF HA = "35" DISPLAY
	     "  MENU.DAT Dosyasç YOK ... " LINE 25 POSITION 1
                  WITH REVERSE-VIDEO
	     ACCEPT CEV LINE 25 POSITION 78
	     close MENU GO M7.
	   IF HA = "9(" DISPLAY
	    "MENU.DAT òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
	     LINE 23 POSITION 1  WITH REVERSE-VIDEO BLINK
	    "KOMUT SATIRINA Äçkçp 'BAKIM MENU.DAT' yaz <ENTER>'a Dokun" 
	     LINE 24 POSITION 1  WITH REVERSE-VIDEO
	     ACCEPT CEV LINE 25 POSITION 78  CLOSE MENU.
      *   GO SON.
       M6.
	   READ MENU RECORD KEY MENU-NO.
	   CLOSE MENU.
       M7.
           MOVE K-SEC TO KLASOR2.

      *     DISPLAY COMMAND-LIN-STRING-KLASOR UPON COMMAND-LINE.
      *     CALL X"91" USING RESULT, FUNC, COMMAND-LIN.
      *     DISPLAY COMMAND-LIN-STRING-MEM3 UPON COMMAND-LINE.
      * *    CALL X"91" USING RESULT, FUNC,    COMMAND-LIN.

           OPEN INPUT KURUM.
           IF HA = "9("       DISPLAY " "  LINE 23 ERASE EOS
             "   KURUM òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI  " 
              LINE 23 POSITION 13 
           "C:\FMUHASE>BAKIM KURUM.DAT' yaz ve <ENTER>'a Dokunun."
               LINE 24 POSITION 11 
           "Komut Satçrçna Äçkmak iáin Ctrl+Break Tuülarçna Beraber Doku
      -"nunuz" LINE 25 POSITION 10 
             ACCEPT CEVAP LINE 25 POSITION 78   CLOSE KURUM.

           IF HA = "35" DISPLAY SPACES LINE 25 ERASE EOS
            "KURUM òSòMLò DATA DOSYASI HENöZ YOK ! BòLGò GòRòûò YAPINIZ"
                   LINE 25 POSITION 20 
            CLOSE KURUM  OPEN OUTPUT KURUM  CLOSE KURUM  OPEN I-O KURUM.
          CLOSE KURUM.

       MAVI-ZEMIN.
      *     SET NO-REVERSE-VIDEO TO TRUE.
       A2.
           DISPLAY " " LINE 1 POSITION 1 WITH BLANK SCREEN
             BACKGROUND-COLOR IS 7     FOREGROUND-COLOR IS 8
           BASLIK3 LINE 2 POSITION 1 WITH LOWLIGHT FOREGROUND-COLOR IS 4
           "                                                 
      - "         Kurum Aáma "  LINE 1 POSITION 1
             WITH reverse-video HIGHLIGHT FOREGROUND-COLOR IS 4
             "Kurum Kod  :" LINE 6 POSITION KOL1 WITH LOWLIGHT
             "Kurum Adç  :" LINE 7 POSITION KOL1 WITH LOWLIGHT
            "DîkÅm Baülçk 1:" LINE 8 POSITION 1 WITH LOWLIGHT
            "DîkÅm Baülçk 2:" LINE 9 POSITION 1 WITH LOWLIGHT
            "Ekran Baülçk  :" LINE 10 POSITION 1 WITH LOWLIGHT
            " " LINE 25 ERASE EOS
            "Kurum Kod iáin    Ä ¶ ö ò û ô   Harflerini Kullanmayçnçz.
      -"       " LINE 17 POSITION 9  
            "<F1> Kayçt, <F10> Kurum Liste
      -"       " LINE 25 POSITION 1 WITH REVERSE-VIDEO.
       A3.
           ACCEPT KLASOR LINE 6 POSITION 17 WITH LOWLIGHT UPDATE
                  CONTROL CONTROL-VALUE PROMPT.
           MOVE KLASOR TO KURUM-KOD1 KURUM-KOD KLASOR2 . 
           ACCEPT AL FROM ESCAPE KEY.
            
      *    DISPLAY AL LINE 5 POSITION 1.
           IF ESC GO SON.
           IF F10 GO SIRA-NO.
           IF F1  PERFORM KAYIT.

       KURUM-OKU.
           MOVE KLASOR TO KURUM-KOD1 KURUM-KOD KLASOR2 . 
           OPEN INPUT KURUM.
           READ KURUM RECORD KEY KURUM-KOD
             INVALID KEY   MOVE SPACES TO KURUM-ADI KURUM-ADI1
              KURUM-ADI2   KURUM-ADI3   
              CLOSE KURUM  GO GEL.

          IF KLASOR = SPACES
              DISPLAY COMMAND-LIN-STRING-MEM3 UPON COMMAND-LINE
              CALL X"91" USING RESULT, FUNC, COMMAND-LIN
                   ELSE
              DISPLAY COMMAND-LIN-STRING-KLASOR UPON COMMAND-LINE
              CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

           CLOSE KURUM.

           OPEN INPUT BASLIK.
           READ BASLIK NEXT AT END GO AL1.
       AL1.
           CLOSE BASLIK.

      *     MOVE 1 TO BAS-KEY.
      *     READ BASLIK RECORD KEY BAS-KEY.
      *     CLOSE BASLIK.

           DISPLAY KURUM-KOD LINE 6  POSITION 17 WITH LOWLIGHT
                   KURUM-ADI LINE 7  POSITION 17 WITH LOWLIGHT
                     BASLIK1 LINE 8  POSITION 17 WITH LOWLIGHT 
                     BASLIK2 LINE 9  POSITION 17 WITH LOWLIGHT
                     BASLIK3 LINE 10 POSITION 17 WITH LOWLIGHT.

       GEL.  
           DISPLAY COMMAND-LIN-STRING-MEM3 UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC,    COMMAND-LIN.

       S6.
           DISPLAY " " LINE 25 ERASE EOS
            "<F10> Alfabetik Kurum Liste"
                  LINE 25 POSITION 1 WITH REVERSE-VIDEO.
           ACCEPT KURUM-ADI LINE 7 POSITION 17 WITH LOWLIGHT
                  PROMPT UPDATE.
           ACCEPT  AL  FROM  ESCAPE  KEY.
           IF ASAGIX   MOVE 0 TO SW  GO O-4.
           IF F1  PERFORM KAYIT.
           IF YUKARIX GO A3.
           IF F10  MOVE 5 TO NEY  GO SIRA-NO.
           IF ESC GO A2.
       O-4.
           DISPLAY " " LINE 25 ERASE EOS
            "<F1> Kayçt, <F10> Liste
      -"       " LINE 25 POSITION 1 WITH REVERSE-VIDEO.
           ACCEPT BASLIK1 LINE 8 POSITION 17 WITH UPDATE LOWLIGHT.
           ACCEPT  AL  FROM  ESCAPE  KEY.
           IF ASAGIX   MOVE 0 TO SW  GO O-5.
           IF F1  PERFORM KAYIT.
           IF YUKARIX GO S6.
           IF F10  MOVE 5 TO NEY  GO SIRA-NO.
           IF ESC GO A2.
       O-5.
           DISPLAY " " LINE 25 ERASE EOS
            "<F1> Kayçt, <F10> Liste
      -"       " LINE 25 POSITION 1 WITH REVERSE-VIDEO.
           ACCEPT BASLIK2 LINE 9 POSITION 17 WITH LOWLIGHT UPDATE. 
           ACCEPT  AL  FROM  ESCAPE  KEY.
           IF ASAGIX   MOVE 0 TO SW  GO O-6.
           IF F1  PERFORM KAYIT.
           IF YUKARIX GO  O-4.
           IF F10  MOVE 5 TO NEY  GO SIRA-NO.
           IF ESC GO A2.
       O-6.
           DISPLAY " " LINE 25 ERASE EOS
            "<F1> Kayçt, <F10> Liste
      -"       " LINE 25 POSITION 1 WITH REVERSE-VIDEO.
           ACCEPT BASLIK3 LINE 10 POSITION 17 WITH LOWLIGHT UPDATE. 
           ACCEPT  AL  FROM  ESCAPE  KEY.
           IF ASAGIX   MOVE 0 TO SW  GO KAYIT.
           IF F1  PERFORM KAYIT.
           IF YUKARIX GO O-5.
           IF F10  MOVE 5 TO NEY  GO SIRA-NO.
           IF ESC GO A2.

      *S7.
      *    DISPLAY " " LINE 25 ERASE EOS
      *     "<F1> Kayçt, <F10> Liste
      *"       " LINE 25 POSITION 1 WITH REVERSE-VIDEO.
      *    ACCEPT KURUM-ADI3 LINE 8 POSITION 17 WITH LOWLIGHT
      *           PROMPT UPDATE
      *    ACCEPT AL FROM ESCAPE KEY.
      *    IF F1 PERFORM KAYIT.
      *    IF ASAGIX GO KAYIT.
      *    IF YUKARIX GO S6.
      *    IF F6 MOVE 5 TO NEY GO SIRA-NO.
      *    IF F7 MOVE 5 TO NEY GO SL1.
      *    IF ESC GO A2.

       KAYIT.
           DISPLAY " " LINE 25 ERASE EOS
             "     Bilgi Kayçt Ediliyor ........  "
               LINE 25 POSITION 15 WITH REVERSE-VIDEO BLINK.
      *     ACCEPT CEVAP   LINE 25 POSITION 77.
           OPEN I-O KURUM.
      *    MOVE KURUM-KOD1 TO P-SIRA-NO.
           WRITE KURUM-KAYIT INVALID KEY REWRITE KURUM-KAYIT.
           CLOSE KURUM.

      *     DISPLAY COMMAND-LIN-STRING-MEM3 UPON COMMAND-LINE.
      *     CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

           DISPLAY COMMAND-LIN-STRING-MD UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

      *     IF RESULT = 0    DISPLAY " Bu No ile Kurum Aáçlmçü. "
      *           LINE 15 POSITION 31 WITH highlight REVERSE-VIDEO
      *       ACCEPT CEVAP LINE 25 POSITION 70 WITH UPDATE.

           DISPLAY COMMAND-LIN-STRING-KLASOR UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

           OPEN I-O BASLIK.
           WRITE BASLIK-KAY INVALID KEY REWRITE BASLIK-KAY.
           CLOSE BASLIK.

      *     DISPLAY COMMAND-LIN-STRING2 UPON COMMAND-LINE.
      *     CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

           DISPLAY COMMAND-LIN-STRING3 UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

           DISPLAY COMMAND-LIN-STRING-MEM3 UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.
       A.
	   MOVE 1 TO MENU-NO.
	   OPEN INPUT MENU.
           IF HA = "9("
           DISPLAY " " LINE 23 ERASE EOS
            "   MENU òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI. "
               LINE 23 POSITION 13 
           "C:\FMUHASE\KLASôR-ADI>BAKIM MENU.DAT yaz ve <ENTER>'a Dokun"
               LINE 24 POSITION 11 
           "Komut Satçrçna Äçkmak iáin Ctrl+Break Tuülarçna Beraber Doku
      -"nunuz" LINE 25 POSITION 10 
             ACCEPT CEV LINE 25 POSITION 78      CLOSE MENU.
	   IF HA = "35"  DISPLAY
		" MenÅ Dosya yok.  Programcçnçza Baüvurunuz. "
		LINE 25 POSITION 10 WITH REVERSE-VIDEO BLINK
		ACCEPT CEV LINE 25 POSITION 55
 	    CLOSE MENU OPEN OUTPUT MENU CLOSE MENU OPEN I-O MENU 
            close MENU  GO M1.
           READ MENU RECORD KEY MENU-NO.
      *       INVALID KEY  CLOSE MENU      GO M1.
       M1.
           CLOSE MENU.
           MOVE K-SEC TO KLASOR3.
           DISPLAY COMMAND-LIN-STRING UPON COMMAND-LINE.
           CALL X"91" USING RESULT, FUNC, COMMAND-LIN.
       KAYI.
           GO A2.
      *
      *                 SIRA NO SIRALAMA
      *
       SIRA-NO.
      *    IF NEY = 4 AND KURUM-ADI  = SPACES MOVE "A" TO KURUM-ADI.
      *    IF NEY = 5 AND S-SOY = SPACES MOVE "A" TO S-SOY.
      *    MOVE SPACES TO KURUM-ADI S-SOY.
           INITIALIZE ASAYI. 

           DISPLAY " " LINE 25 ERASE EOS.
           MOVE 2 TO SAT5.        MOVE 0  TO S  
           DISPLAY " KurumKod  Kurum Adç                     "
             LINE 2 POSITION 40 WITH REVERSE-VIDEO CONTROL CONTROL-VALUE
               BACKGROUND-COLOR IS 7    FOREGROUND-COLOR IS 1.
           OPEN INPUT KURUM.
           IF NEY = 4     MOVE 1 TO K N      MOVE KURUM-ADI TO ADI
             DISPLAY ADI LINE 3 POSITION 17 WITH LOWLIGHT
             MOVE ADI TO KURUM-ADI        MOVE 2 TO SAT MOVE 0 TO S
      *      MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
             START KURUM KEY NOT LESS THAN KURUM-ADI INVALID KEY
                   GO HATA.
           IF SW = 9              MOVE 1 TO N K
              START KURUM KEY NOT LESS THAN KURUM-ADI INVALID KEY
                GO HATA.
      *    IF SW = 9
      *       MOVE 1 TO N K   
      *       START KURUM KEY NOT LESS THAN S-SOY INVALID KEY GO HATA.
           IF SW = 10
      *       MOVE "00001" TO P-SIRA-NO
              START KURUM KEY NOT LESS THAN KURUM-KOD INVALID KEY
              GO HATA.
       SS-OKU.
           READ KURUM NEXT AT END MOVE 0 TO S CLOSE KURUM GO SONN.
           IF NEY = 4 MOVE KURUM-ADI TO ADI-K
              IF AAA(1) NOT = KARSILAS(1) MOVE 0 TO S CLOSE KURUM
              GO SONN.
      *    IF NEY = 5 MOVE S-SOY TO ADI-K
      *       IF AAA(1) NOT = KARSILAS(1) MOVE 0 TO S CLOSE KURUM
      *       GO SONN.
      *    IF SW = 9   MOVE KURUM-ADI TO ADI-K
      *       IF AAA(1)  NOT  =  KARSILAS(1) MOVE 0 TO S CLOSE KURUM
      *       GO SON.
           IF S > 490 GO SONN.
           ADD 1 TO S.
      *    ACCEPT KURUM-ADI LINE 25 POSITION 42 WITH LOWLIGHT UPDATE.
           MOVE KURUM-KOD TO SAYI1(S)    MOVE KURUM-ADI TO DIZ-AD(S).
           GO SS-OKU.
       SONN.
           ADD 1 TO SAT5 S.
           IF SAYI1(S) = SPACES
              DISPLAY "                                         "
                LINE SAT5 POSITION 40.

           MOVE SAYI1(S) TO DEG11(S)
           DISPLAY "≤      " LINE SAT5 POSITION 40 WITH  LOWLIGHT
               SAYI1(S) LINE SAT5 POSITION 42 WITH LOWLIGHT
               FOREGROUND-COLOR IS 1
                    " " LINE SAT5 POSITION 50 WITH LOWLIGHT
            "                " LINE SAT5 POSITION 65 WITH LOWLIGHT
              DIZ-AD(S) LINE SAT5 POSITION 51 WITH LOWLIGHT
               FOREGROUND-COLOR IS 1.
        SIRA.
           IF SAT5 > 23
              DISPLAY "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
                LINE 25 POSITION 40 WITH REVERSE-VIDEO 
              BACKGROUND-COLOR IS 7       FOREGROUND-COLOR IS 1
                CONTROL CONTROL-VALUE  MOVE 3 TO SAT5    GO AKTAR.
           IF DIZ-AD(S) = SPACES           ADD 1 TO SAT5
             DISPLAY "≤                                        "
               LINE SAT5 POSITION 40 WITH LOWLIGHT   ADD 1 TO SAT5
                DISPLAY "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
                    LINE SAT5 POSITION 40 WITH REVERSE-VIDEO
                    LOWLIGHT CONTROL CONTROL-VALUE
              BACKGROUND-COLOR IS 7       FOREGROUND-COLOR IS 1
                    MOVE 3 TO SAT5          GO AKTAR.
           GO SONN.
        AKTAR.
           MOVE S TO S-SON. ADD 1 TO S-SON.
           SUBTRACT 1 FROM S GIVING SSS SAYFA3 .
           MOVE 1 TO N S.                MOVE 22 TO SON5 SONZ.
           COMPUTE SON-1  = SON5 - 1.           
           COMPUTE SONZ-1 = SONZ - 1.    MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1.    MOVE 0  TO N1.
       ZZ3.
      *    MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE N1 = N + 2.
           COMPUTE SAYFA3 = ( S - 1 ) / 22 + 1.
           MOVE SAYFA3 TO Z-SAYFA3
           MOVE S      TO Z-S.
           DISPLAY Z-SAYFA3 LINE 2 POSITION 71 WITH REVERSE-VIDEO
                    LOWLIGHT
               Z-S LINE 2 POSITION 77 WITH REVERSE-VIDEO LOWLIGHT.
       DUR.
           MOVE 0 TO SW.
           DISPLAY DIZ-AD(S) LINE N1 POSITION 51 WITH REVERSE-VIDEO
              HIGHLIGHT  FOREGROUND-COLOR IS 1.
           ACCEPT SAYI1(S) LINE N1 POSITION 42 WITH UPDATE REVERSE-VIDEO
             HIGHLIGHT FOREGROUND-COLOR IS 1.
           MOVE SAYI1(S) TO DEG11(S)
           DISPLAY SAYI1(S) LINE N1 POSITION 42 WITH LOWLIGHT
                  FOREGROUND-COLOR IS 1
                   DIZ-AD(S) LINE N1 POSITION 51 WITH LOWLIGHT
                  FOREGROUND-COLOR IS 1.
           ACCEPT AL FROM ESCAPE KEY.
       AAAX.
      *    IF SW = 13 AND SAYI1(S) = 0  PERFORM SAG-TARAF 
      *       MOVE 0 TO SW GO S4.
           IF ESC     GO A2.
           IF ENTER1 MOVE 0 TO SW
      *       MOVE P-SIRA-NO TO KURUM-KOD1 Z-SIRA-NO
      *        PERFORM KURUM-OKU1 THRU S-OKU
      *       PERFORM D1
              MOVE SAYI1(S)   TO KURUM-KOD KLASOR
              DISPLAY DIZ-AD(S) LINE 7 POSITION 17 WITH LOWLIGHT
              PERFORM SIL        GO A3.
      *    IF SW = 67 GO YUK-PEC.
      *    IF SW = 68 PERFORM YUKARI.
      *    IF SW = 68 GO AS-PEC.
           IF ASAGIX  AND N1 = 24  MOVE 2 TO SAT5
              SUBTRACT 21 FROM S PERFORM SONN 22 TIMES      GO ZZ3.
           IF ASAGIX  AND DIZ-AD(S) = SPACES GO ZZ3.
           IF YUKARIX AND N1 = 3 AND S NOT = 1  MOVE 2 TO SAT5
              SUBTRACT 1 FROM S GIVING T        MOVE T TO S
              PERFORM YUK 22 TIMES
      *       DISPLAY DIZ-AD(1) LINE SAT5 POSITION 4 LOWLIGHT
              MOVE T TO S                 GO ZZ3.
           IF YUKARIX GO YUKARI.
           IF ASAGIX  GO ASAGI.
       YUK-PEC.
           IF S < 23   
              MOVE 2 TO SAT5 N     MOVE 1 TO T S
              PERFORM YUK 22 TIMES MOVE T TO S  MOVE 1 TO N  GO ZZ3.
      *     SUBTRACT 1 FROM SAYFA3. 
           MOVE 2 TO SAT5 N
           SUBTRACT 22 FROM S GIVING T       MOVE T TO S
           PERFORM YUK 22 TIMES 
           MOVE T TO S  MOVE 1 TO N
           GO ZZ3.

       AS-PEC.
           MOVE 2 TO SAT5.       MOVE S TO T      MOVE S-SON TO S 
           PERFORM YUK 22 TIMES
           ADD 22 TO T
           MOVE 0 TO SW. MOVE T TO S
           GO ZZ3.
       ASAGI.
           IF N > SON-1 MOVE SON5 TO N  ELSE    ADD 1 TO N S.
           GO ZZ3.
       YUKARI.
           IF N < 2     MOVE 1 TO N    ELSE    SUBTRACT 1 FROM N S.
           GO ZZ3.

       YUK.
           ADD 1 TO SAT5 .
           IF SAYI1(S) = SPACES
               DISPLAY "                                 "
                LINE SAT5 POSITION 40.
           MOVE SAYI1(S) TO DEG11(S)
           DISPLAY
              "≤      " LINE SAT5 POSITION 40 WITH CONTROL CONTROL-VALUE
               SAYI1(S) LINE SAT5 POSITION 42 WITH LOWLIGHT
                FOREGROUND-COLOR IS 1
                    " " LINE SAT5 POSITION 50 WITH LOWLIGHT
            "                " LINE SAT5 POSITION 65 WITH LOWLIGHT
              DIZ-AD(S) LINE SAT5 POSITION 51 WITH LOWLIGHT
               FOREGROUND-COLOR IS 1.

           ADD 1 TO S.        MOVE S TO S-SON.

       SIL.
            MOVE 2 TO N2.
            PERFORM SIL2 23 TIMES.
       SIL2.
           DISPLAY "                                         "
              LINE N2  POSITION  40  WITH  BACKGROUND-COLOR IS 7.
           ADD 1 TO N2.

       HATA.
           DISPLAY " " LINE 25 ERASE EOL.
           IF HA = "9(" DISPLAY "YAPISAL BOZUKLUK VAR"
                  LINE 24 POSITION 10 WITH REVERSE-VIDEO.
           IF HA = "9+" DISPLAY "DAT dosyasç Uyumsuz ve IDX Yok. "
                  LINE 24 POSITION 3 WITH REVERSE-VIDEO.
           IF HA = "23" DISPLAY "  KAYIT BULUNAMADI  " 
                  LINE 25 POSITION 10 WITH REVERSE-VIDEO.
           IF HA = "22" DISPLAY " BU KAYIT DAHA ôNCE GiRiLDi "
                  LINE 25 POSITION 8.
           IF HA = "24" DISPLAY "     DiSK FULL .... "
                  LINE 25 POSITION 10.
           DISPLAY "<ENTER>'a DOKUNUN ...! " LINE 25 POSITION 43
                    WITH REVERSE-VIDEO.
           ACCEPT CEVAP LINE 25 POSITION 66.
       D1.
      *    MOVE P-SIRA-NO        TO Z-SIRA-NO.
           DISPLAY Z-SIRA-NO LINE 2 POSITION 17 WITH LOWLIGHT.
      *          Z-MAAS-SIRA LINE 5 POSITION 17 WITH LOWLIGHT.

       HATA-B.
           IF HA = "9(" DISPLAY "BASLIK DOSYA BOZUK. BAKIM YAPINIZ.. "
              LINE 23 POSITION 10
            DISPLAY "<ENTER>' e BASINIZ ..." LINE 23 POSITION 43.
           IF HA = "24" DISPLAY "KAYIT BULUNUP DE¶iûTiRiLEMEDi"
              LINE 23 POSITION 10
            DISPLAY "<ENTER>' e BASINIZ ..." LINE 23 POSITION 43.
           IF HA = "23" DISPLAY "KAYIT BULUNUP DE¶iûTiRiLEMEDi"
              LINE 23 POSITION 10 
            DISPLAY "<ENTER>' e BASINIZ ." LINE 23 POSITION 50.
           ACCEPT CEV LINE 23 POSITION 70.
       BUYUK.
           IF AAA(K) = "a" MOVE "A" TO AAA(K).
           IF AAA(K) = "î" MOVE "ô" TO AAA(K).
           IF AAA(K) = "ü" MOVE "û" TO AAA(K).
           IF AAA(K) = "á" MOVE "Ä" TO AAA(K).
           IF AAA(K) = "ç" MOVE "I" TO AAA(K).
           IF AAA(K) = "Å" MOVE "ö" TO AAA(K).
           IF AAA(K) = "ß" MOVE "¶" TO AAA(K).
           IF AAA(K) = "b" MOVE "B" TO AAA(K).
           IF AAA(K) = "c" MOVE "C" TO AAA(K).
           IF AAA(K) = "d" MOVE "D" TO AAA(K).
           IF AAA(K) = "e" MOVE "E" TO AAA(K).
           IF AAA(K) = "f" MOVE "F" TO AAA(K).
           IF AAA(K) = "g" MOVE "G" TO AAA(K).
           IF AAA(K) = "h" MOVE "H" TO AAA(K).
           IF AAA(K) = "i" MOVE "I" TO AAA(K).
           IF AAA(K) = "j" MOVE "J" TO AAA(K).
           IF AAA(K) = "k" MOVE "K" TO AAA(K).
           IF AAA(K) = "l" MOVE "L" TO AAA(K).
           IF AAA(K) = "m" MOVE "M" TO AAA(K).
           IF AAA(K) = "n" MOVE "N" TO AAA(K).
           IF AAA(K) = "o" MOVE "O" TO AAA(K).
           IF AAA(K) = "p" MOVE "P" TO AAA(K).
           IF AAA(K) = "r" MOVE "R" TO AAA(K).
           IF AAA(K) = "s" MOVE "S" TO AAA(K).
           IF AAA(K) = "t" MOVE "T" TO AAA(K).
           IF AAA(K) = "u" MOVE "U" TO AAA(K).
           IF AAA(K) = "v" MOVE "V" TO AAA(K).
           IF AAA(K) = "y" MOVE "Y" TO AAA(K).
           IF AAA(K) = "z" MOVE "Z" TO AAA(K).
           ADD 1 TO K.
       SON.
           EXIT-PROGRAM.
