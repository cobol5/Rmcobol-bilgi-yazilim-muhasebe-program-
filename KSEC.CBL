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
       COPY "FD-BASLI.CBL".
       COPY "FD-KURUM.CBL".
       COPY "FD-MENU.CBL".
       WORKING-STORAGE SECTION.
       1 SX.
         2 SEC  PIC X(20) OCCURS 13 TIMES.
       1 SZ.
         2 SECZ PIC X(7) OCCURS 10 TIMES.
       1 ADI.
         2 AAA            PIC X OCCURS 25 TIMES.
       1 ADI-K.
         2 KARSILAS       PIC X OCCURS 15 TIMES.
       1 SZ.
         2 SECA PIC X(11) OCCURS 8 TIMES.
       1 SZ.
         2 SECN PIC X(13) OCCURS 8 TIMES.
       1 SZ.
         2 SECB PIC X(14) OCCURS 9 TIMES.
       77 CEVAP           PIC A.

       1 COMMAND-LIN-STRING.
          2                   PIC X(3) VALUE "MD ".
          2 KLASOR            PIC X(8).

       1 COMMAND-LIN-STRING2.
          2                   PIC X(11) VALUE "CD\FMUHASE\".
          2 KLASOR2           PIC X(8).

       1 COMMAND-LIN-STRING3.
          2                   PIC X(10) VALUE "CD\FMUHASE".

       1 RESULT PIC X COMP-X.
       1 FUNC   PIC X COMP-X    VALUE 35.
       1 COMMAND-LIN.
          3 COMMAND-LIN-LENGTH  PIC X COMP-X VALUE ZERO.

       1 ASAYI.
         2 SAYI1       PIC X(8)      OCCURS 305 TIMES.
       1 SZ.
         2 SECY        PIC X(16)     OCCURS 8   TIMES.
       1 DIZ-AD-SOY.
         2 DIZ-AD      PIC X(14)     OCCURS 305 TIMES.
         2 DIZ-SOY     PIC X(14)     OCCURS 305 TIMES.
       77 KOL1            PIC 9999.
       77 K1              PIC 9999.
       77 N1              PIC 9999.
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
       77 M            PIC 999.
       77 S            PIC 999.
       77 SSS          PIC 999.
       77 SAT5         PIC 999.
       77 CEV          PIC XX.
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
          88 F10      VALUE  11.
          88 YUKARIX VALUE  53.
          88 ASAGIX  VALUE  54.
          88 ENTER1  VALUE  00.
          88 ESC     VALUE  28.
       77 CIZ         PIC X(8)   VALUE ALL "Õ".
       77 CIZ1        PIC X(16)  VALUE ALL "Õ".
       77 CIZ3        PIC X(13)  VALUE ALL "Õ".
      *77 CIZ2        PIC X(11)  VALUE ALL "Õ".
       77 CIZ4        PIC X(14)  VALUE ALL "Õ".
       77 AKCIZ4      PIC X(7)   VALUE ALL "Õ".
       77 AKCIZ42     PIC X(7)   VALUE ALL "Õ".
       77 AKCIZ4A     PIC X(30)  VALUE ALL "Õ".
       77 GRF5A       PIC X      VALUE "∫".
       77 SOLUST      PIC X      VALUE "…".
       77 SAGUST      PIC X      VALUE "ª".
       77 SOLALT      PIC X      VALUE "»".
       77 GRF4        PIC X      VALUE "Ã".
       77 SAGALT      PIC X      VALUE "º".
       77 GRF9        PIC X      VALUE "π".
       1 CONTROL-VALUE.
           2                          PIC X(4).
               88  INTENSITY-HIGH      VALUE "HIGH".
               88  INTENSITY-LOW       VALUE "LOW".
               88  INTENSITY-OFF       VALUE "OFF".
           2                          PIC X(12).
      *        88  REVERSE-VIDEO       VALUE "REVERSE".
      *        88  REVERSE-VIDEO       VALUE "REVERSE" FALSE SPACES.
               88  NO-REVERSE-VIDEO    VALUE " NO REVERSE".
      *COPY "RENK.CBL".
      *SCREEN SECTION.
      *COPY "RENK.CBL".
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON KURUM BASLIK ENDLESS
                      MENU.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           MOVE 4 TO KOL1.

           OPEN INPUT BASLIK.           MOVE 1 TO BAS-KEY
           READ BASLIK RECORD KEY BAS-KEY INVALID KEY GO RENK-1.
       AA.
           MOVE BASLIK1 TO Z-BASLIK1.
       RENK-1.
           CLOSE BASLIK.

	   MOVE 1 TO MENU-NO.
	   OPEN INPUT MENU.
           IF HA = "9("          DISPLAY " "  LINE 23 ERASE EOS
            "   MENU òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI  " 
              LINE 23 POSITION 13
           "C:\FMUHASE\KLASôR-ADI>BAKIM MENU.DAT yaz ve <ENTER>'a Dokun"
               LINE 24 POSITION 11
           "Komut Satçrçna Äçkmak iáin Ctrl+Break Tuülarçna Beraber Doku
      -"nunuz" LINE 25 POSITION 10 
             ACCEPT CEVAP LINE 25 POSITION 78           CLOSE MENU.
	   IF HA = "35"  DISPLAY
		" MenÅ Dosya yok.  Programcçnçza Baüvurunuz. "
		LINE 25 POSITION 10 WITH REVERSE-VIDEO BLINK
		ACCEPT CEV LINE 25 POSITION 55
	    CLOSE MENU OPEN  OUTPUT MENU  CLOSE MENU  OPEN I-O MENU
            close MENU GO M1.
           READ MENU RECORD KEY MENU-NO.
       M1.
           CLOSE MENU.
           MOVE K-SEC TO KLASOR KURUM-KOD1 KURUM-KOD.

       MAVI-ZEMIN.
           PERFORM A2.
           GO SIRA-NO.

       A2.
           DISPLAY " " LINE 1 POSITION 1 WITH BLANK SCREEN
              BACKGROUND-COLOR IS 7     FOREGROUND-COLOR IS 4.
           DISPLAY BASLIK3 LINE 2 POSITION 1  WITH LOWLIGHT
           " Memur Bordro                                               
      - "        Kurum Seáme "  LINE 1 POSITION 1
              WITH reverse-video HIGHLIGHT FOREGROUND-COLOR IS 4
             "Kurum Kod  :" LINE 6  POSITION KOL1 WITH LOWLIGHT
                    FOREGROUND-COLOR IS 8
             "Kurum Adç  :" LINE 7  POSITION KOL1 WITH LOWLIGHT
                    FOREGROUND-COLOR IS 8
      *       "Kurum Adç1 :" LINE 8  POSITION KOL1 WITH LOWLIGHT
      *              FOREGROUND-COLOR IS 8
      *       "Kurum Adç2 :" LINE 9  POSITION KOL1 WITH LOWLIGHT
      *              FOREGROUND-COLOR IS 8
      *       "Kurum Adç3 :" LINE 10 POSITION KOL1 WITH LOWLIGHT
      *              FOREGROUND-COLOR IS 8
           DISPLAY "Äalçüçlan Kurumu Listeden seáin veya Kod yazçn."
               LINE 16 POSITION 25 WITH highlight 
               " " LINE 25 ERASE EOS
               "<F1> Kayçt, <F10> Liste
      -"       " LINE 25 POSITION 1 WITH REVERSE-VIDEO.
       A3.
           DISPLAY
            "<F1> Kayçt, <F10> Liste
      -"       " LINE 25 POSITION 1 WITH REVERSE-VIDEO.
           ACCEPT KLASOR LINE 6 POSITION 17 WITH LOWLIGHT UPDATE PROMPT.
           MOVE KLASOR TO KURUM-KOD1 KURUM-KOD K-SEC KLASOR2
           ACCEPT AL FROM ESCAPE KEY.
           IF ESC GO SON.
           IF F10 GO SIRA-NO.
           IF F1  PERFORM KAYIT.

       KURUM-OKU.
           MOVE KLASOR TO KURUM-KOD1 KURUM-KOD K-SEC KLASOR2
           OPEN INPUT KURUM.
           READ KURUM RECORD KEY KURUM-KOD INVALID KEY CLOSE KURUM
                GO A3.
           CLOSE KURUM.
           DISPLAY KURUM-KOD  LINE 6  POSITION 17 WITH LOWLIGHT
                   KURUM-ADI  LINE 7  POSITION 17 WITH LOWLIGHT.
      *            KURUM-ADI1 LINE 8  POSITION 17 WITH LOWLIGHT 
      *            KURUM-ADI2 LINE 9  POSITION 17 WITH LOWLIGHT 
      *            KURUM-ADI3 LINE 10 POSITION 17 WITH LOWLIGHT.
       S6.

       KAYIT.
           DISPLAY " " LINE 23 ERASE EOS
               "  Bilgi Kayçt Edildi   ........  "
               LINE 23 POSITION 15 WITH REVERSE-VIDEO BLINK.
      *     ACCEPT CEVAP   LINE 25 POSITION 77.
	   MOVE 1 TO MENU-NO.

	   OPEN I-O MENU.
	   WRITE MENU-KAYIT INVALID KEY REWRITE MENU-KAYIT.
	   CLOSE MENU.
           DISPLAY " " LINE 23 ERASE EOS WITH LOWLIGHT 
           IF KLASOR = SPACES 
              DISPLAY COMMAND-LIN-STRING3 UPON COMMAND-LINE
              CALL X"91" USING RESULT, FUNC, COMMAND-LIN
                  ELSE
              DISPLAY COMMAND-LIN-STRING2 UPON COMMAND-LINE
              CALL X"91" USING RESULT, FUNC, COMMAND-LIN.

       KAYI.
           GO A3.

      *
      *                 SIRA NO SIRALAMA
      *

       SIRA-NO.
      *    IF NEY = 4 AND KURUM-ADI  = SPACES MOVE "A" TO KURUM-ADI.
      *    IF NEY = 5 AND S-SOY = SPACES MOVE "A" TO S-SOY.
      *    MOVE SPACES TO KURUM-ADI S-SOY.
           INITIALIZE ASAYI KURUM-KOD. 

           DISPLAY " " LINE 25 ERASE EOS.
           MOVE 2 TO SAT5.        MOVE 0 TO S
           DISPLAY 
             " KurumKod  Kurum Adç                     "
             LINE 2 POSITION 40 WITH REVERSE-VIDEO CONTROL CONTROL-VALUE
               BACKGROUND-COLOR IS 7    FOREGROUND-COLOR IS 1.
           OPEN INPUT KURUM.
      *    PERFORM HATA.
       STAR.
      *     IF NEY = 4
      *       MOVE 1 TO K N
      *       MOVE KURUM-ADI TO ADI
      *       DISPLAY ADI LINE 3 POSITION 17 WITH LOWLIGHT
      *       MOVE ADI TO KURUM-ADI
      *       MOVE 2 TO SAT MOVE 0 TO S
      *      MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
      *       START KURUM KEY NOT LESS THAN KURUM-ADI INVALID KEY
      *             GO HATA.
      *     IF SW = 9
      *        MOVE 1 TO N K
      *        START KURUM KEY NOT LESS THAN KURUM-ADI INVALID KEY
      *          GO HATA.
      *    IF SW = 9
      *       MOVE 1 TO N K   
      *       START KURUM KEY NOT LESS THAN S-SOY INVALID KEY GO HATA.
      *     IF SW = 10
      *       MOVE "00001" TO P-SIRA-NO
            START KURUM KEY NOT LESS THAN KURUM-KOD INVALID KEY GO HATA.
       SS-OKU.
           READ KURUM NEXT AT END  MOVE S TO M  MOVE 0 TO S
                CLOSE KURUM  GO SONN.
      *    IF NEY = 4 MOVE KURUM-ADI TO ADI-K
      *       IF AAA(1) NOT = KARSILAS(1)     MOVE 0 TO S   CLOSE KURUM
      *       GO SONN.
      *    IF NEY = 5 MOVE S-SOY TO ADI-K
      *       IF AAA(1) NOT = KARSILAS(1)     MOVE 0 TO S   CLOSE KURUM
      *       GO SONN.
      *    IF SW = 9   MOVE KURUM-ADI TO ADI-K
      *       IF AAA(1)  NOT  =  KARSILAS(1) MOVE 0 TO S    CLOSE KURUM
      *       GO SON.
           ADD 1 TO S.
           IF S > 300   CLOSE KURUM   GO SONN.
           MOVE KURUM-KOD TO SAYI1(S).   MOVE KURUM-ADI TO DIZ-AD(S).
      *    ACCEPT KURUM-ADI LINE 25 POSITION 1 WITH LOWLIGHT UPDATE
      *        BACKGROUND-COLOR IS 4    FOREGROUND-COLOR IS 1.
           GO SS-OKU.
       SONN.
           ADD 1 TO SAT5 S.
      *     IF S > T and SAYI1(S) = SPACES
           IF S > M
              DISPLAY "                                         "
                 LINE SAT5 POSITION 40.
      *    MOVE SAYI1(S) TO DEG11(S)
           DISPLAY "≤ " LINE SAT5 POSITION 40 WITH LOWLIGHT
                    SAYI1(S) LINE SAT5 POSITION 42 WITH LOWLIGHT
               FOREGROUND-COLOR IS 1
                 " " LINE SAT5 POSITION 50 WITH LOWLIGHT
            "      " LINE SAT5 POSITION 75 WITH LOWLIGHT
            DIZ-AD(S) LINE SAT5 POSITION 51 WITH LOWLIGHT
             FOREGROUND-COLOR IS 1.
        SIRA.
           IF SAT5 > 23
              DISPLAY "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
                LINE 25 POSITION 40 WITH REVERSE-VIDEO 
              BACKGROUND-COLOR IS 7       FOREGROUND-COLOR IS 1
                CONTROL CONTROL-VALUE  MOVE 3 TO SAT5
                GO AKTAR.
           IF S > M     ADD 1 TO SAT5
             DISPLAY "≤                                        "
                  LINE SAT5 POSITION 40 WITH LOWLIGHT
              ADD 1 TO SAT5
                DISPLAY "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
                    LINE SAT5 POSITION 40 WITH REVERSE-VIDEO
                      LOWLIGHT CONTROL CONTROL-VALUE
              BACKGROUND-COLOR IS 7    FOREGROUND-COLOR IS 1
                   MOVE 3 TO SAT5
              GO AKTAR.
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
      
       DUR.
           MOVE 0 TO SW.
           DISPLAY DIZ-AD(S) LINE N1 POSITION 51 WITH REVERSE-VIDEO
              HIGHLIGHT FOREGROUND-COLOR IS 1.
           ACCEPT SAYI1(S) LINE N1 POSITION 42 WITH UPDATE REVERSE-VIDEO
              HIGHLIGHT FOREGROUND-COLOR IS 1.
           DISPLAY SAYI1(S) LINE N1 POSITION 42 WITH LOWLIGHT
                        FOREGROUND-COLOR IS 1
            DIZ-AD(S) LINE N1 POSITION 51 WITH LOWLIGHT
                        FOREGROUND-COLOR IS 1.
           ACCEPT AL FROM ESCAPE KEY.
       AAAX.

      *    IF SW = 13 AND SAYI1(S) = 0  PERFORM SAG-TARAF 
      *       MOVE 0 TO SW GO S4.
           IF ESC  MOVE 2 TO KK  PERFORM TEMIZ 22 TIMES   GO A3.

           IF ENTER1     MOVE 0 TO SW
      *       MOVE P-SIRA-NO TO KURUM-KOD1 Z-SIRA-NO
      *        PERFORM KURUM-OKU1 THRU S-OKU
              MOVE 2 TO KK
              PERFORM TEMIZ 22 TIMES
              MOVE SAYI1(S)  TO  KURUM-KOD KLASOR KLASOR2
              GO KURUM-OKU.
      *    IF SW = 67 GO YUK-PEC.
      *    IF SW = 68 PERFORM YUKARI.
      *    IF SW = 68 GO AS-PEC.
           IF ASAGIX  AND N1 = 24       MOVE 2 TO SAT5
              SUBTRACT 21 FROM S PERFORM SONN 22 TIMES
              GO ZZ3.
           IF ASAGIX  AND DIZ-AD(S) = SPACES   GO ZZ3.
           IF YUKARIX AND N1 = 3 AND S NOT = 1 MOVE 2 TO SAT5
              SUBTRACT 1 FROM S GIVING T       MOVE T TO S
              PERFORM YUK 22 TIMES
      *       DISPLAY DIZ-AD(1) LINE SAT5 POSITION 4 LOWLIGHT
              MOVE T TO S     
              GO ZZ3.
           IF YUKARIX GO YUKARI.
           IF ASAGIX  GO ASAGI.
       YUK-PEC.
           IF S < 23   
              MOVE 2 TO SAT5 N   MOVE 1 TO T S
              PERFORM YUK 22 TIMES 
              MOVE T TO S        MOVE 1 TO N
              GO ZZ3.
      *    SUBTRACT 1 FROM SAYFA3.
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
           IF DIZ-AD(S) = SPACES
               DISPLAY "                                 "
                LINE SAT5 POSITION 40.
      *    MOVE SAYI1(S) TO DEG11(S)
           DISPLAY
              "≤      " LINE SAT5 POSITION 40 WITH CONTROL CONTROL-VALUE
               SAYI1(S) LINE SAT5 POSITION 42 WITH LOWLIGHT
                FOREGROUND-COLOR IS 1
                    " " LINE SAT5 POSITION 50 WITH LOWLIGHT
                "     " LINE SAT5 POSITION 75 WITH LOWLIGHT
              DIZ-AD(S) LINE SAT5 POSITION 51 WITH LOWLIGHT
               FOREGROUND-COLOR IS 1.
           ADD 1 TO S.        MOVE S TO S-SON.

       SIL.
           DISPLAY "        " LINE 6 POSITION 17
              "                  "  LINE 7  POSITION 17
              "                  "  LINE 8  POSITION 25
              "                  "  LINE 9  POSITION 25
              "                  "  LINE 10 POSITION 25.
       TEMIZ.
           DISPLAY
            "                                         "
            LINE KK POSITION 40  WITH LOWLIGHT 
           ADD 1 TO KK.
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
           IF HA = "39" DISPLAY "  Dosya Uyumsuz  .... "
                  LINE 25 POSITION 10.
           DISPLAY "<ENTER>'a DOKUNUN ...! " LINE 25 POSITION 43
                    WITH REVERSE-VIDEO.
           ACCEPT ha LINE 25 POSITION 2 WITH update.
           ACCEPT AL FROM ESCAPE KEY.
           IF ESC GO STAR.
           IF ENTER1 GO SON.
       D1.
      *    MOVE P-SIRA-NO        TO Z-SIRA-NO.
           DISPLAY Z-SIRA-NO LINE 2 POSITION 17 WITH LOWLIGHT.
      *       Z-MAAS-SIRA           LINE 5 POSITION 17 WITH LOWLIGHT.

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
