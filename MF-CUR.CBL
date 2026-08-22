       IDENTIFICATION DIVISION.
       PROGRAM-ID.    CURSER.
       DATE-WRITTEN.  4/10/1990.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   PLEXUS-P75.
       OBJECT-COMPUTER.   PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       COPY "BASLIK1.CBL".
       COPY "END1.CBL".
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-END.CBL".
       COPY "FD-BASLI.CBL".
       WORKING-STORAGE SECTION.
       01 Function-Key-Table.
	03 Key-Table-Return-Byte       PIC 9(2) COMP.
	03 F1-Key-Sequence	       PIC X(3) VALUE X"02003B".
	03 F2-Key-Sequence	       PIC X(3) VALUE X"02003C".
	03 F3-Key-Sequence	       PIC X(3) VALUE X"02003D".
	03 F4-Key-Sequence	       PIC X(3) VALUE X"02003E".
	03 F5-Key-Sequence	       PIC X(3) VALUE X"02003F".
	03 F6-Key-Sequence	       PIC X(3) VALUE X"020040".
	03 Cursor-Left-Sequence        PIC X(3) VALUE X"02004B".
	03 Cursor-Right-Sequence       PIC X(3) VALUE X"02004D".
	03 Cursor-Up-Sequence	       PIC X(3) VALUE X"020048".
	03 Cursor-Down-Sequence        PIC X(3) VALUE X"020050".
        03 Ctrl-Left-Sequence          PIC X(2) VALUE X"0173".
        03 Ctrl-Right-Sequence         PIC X(2) VALUE X"0174".
        03 Ctrl-Up-Sequence            PIC X(2) VALUE X"018D".
        03 Ctrl-Down-Sequence          PIC X(2) VALUE X"0191".
	03 Esc-Key-Sequence	       PIC X(2) VALUE X"011B".
	03 Key-Table-Terminator        PIC X VALUE X"00".
       1 S.
         2 SEC  PIC X(20) OCCURS 13 TIMES.
       1 SZ.
         2 SECZ PIC X(7) OCCURS 5 TIMES.
       1 SZ.
         2 SECA PIC X(11) OCCURS 8 TIMES.
       1 SZ.
         2 SECN PIC X(13) OCCURS 6 TIMES.
       1 SZ.
         2 SECB PIC X(14) OCCURS 6 TIMES.
       1 SZ.
         2 SECY       PIC X(16) OCCURS 4 TIMES.
       77 Z-BASLIK1   PIC X(40) JUST RIGHT.
       77 SAT         PIC 99.
       77 CEV         PIC XX.
       77 K           PIC 99.
       77 KK          PIC 99.
       77 K1          PIC 99.
       77 K2          PIC 99.
       77 SW          PIC 99.
       01 YOL         PIC 9(6).
       77 HA          PIC XX.
       77 SIF         PIC XX.
       77 SAY         PIC 99.
       77 SON-SATIR   PIC 99.
       77 SON1        PIC 99.
       77 SON-1       PIC 99.
       77 KZ          PIC 99.
       77 K1Z         PIC 99.
       77 SONZ        PIC 99.
       77 SONZ-1      PIC 99.
       77 CIZ         PIC X(8)   VALUE ALL "Í".
       77 CIZ1        PIC X(16)  VALUE ALL "Í".
       77 CIZ3        PIC X(13)  VALUE ALL "Í".
      *77 CIZ2        PIC X(11)  VALUE ALL "Í".
       77 CIZ4        PIC X(14)  VALUE ALL "Í".
       77 AKCIZ4      PIC X(7)  VALUE ALL "Í".
       77 AKCIZ42     PIC X(7)  VALUE ALL "Í".
       77 AKCIZ4A     PIC X(30) VALUE ALL "Í".
       77 GRF5A       PIC X     VALUE "º".
       77 SOLUST      PIC X     VALUE "É".
       77 SAGUST      PIC X     VALUE "»".
       77 SOLALT      PIC X     VALUE "È".
       77 GRF4        PIC X     VALUE "Ì".
       77 SAGALT      PIC X     VALUE "¼".
       77 GRF9        PIC X     VALUE "¹".
       77 gmud-no     pic 9(10).
       78 Cursor-Up		       VALUE 9.
       78 Cursor-Down		       VALUE 10.
       78 Esc-Key		       VALUE 15.
       78 Return-Key		       VALUE 0.
       1 AL           PIC 99.
      *COPY "RENK.CBL".
       screen section.
       01 sicil-oku01.
	  02 line 05 column 25 pic zzzzzzzzz9 using gmud-no
               foreground-color 3 highlight.
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON BASLIK ENDLESS.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           OPEN INPUT BASLIK.           MOVE 1 TO BAS-KEY
           READ BASLIK RECORD KEY BAS-KEY INVALID KEY GO RENK-1.
       AA.
           MOVE BASLIK1 TO Z-BASLIK1.
       RENK-1.
           CLOSE BASLIK.
           OPEN INPUT ENDLESS.
           IF HA = "35"  DISPLAY
                " Dosya uyumu yok.  Programcnza BaŸvurunuz. "
                LINE 25 POSITION 10  WITH REVERSE-VIDEO BLINK
                ACCEPT CEV LINE 25 POSITION 55
                close ENDLESS
                GO SON.
           MOVE 1 TO KEY1
           READ ENDLESS NEXT AT END GO AA2.
       AA2.
           IF SHX NOT = "SAFAR" CLOSE ENDLESS GO SON.
       RENK-2.
           CLOSE ENDLESS.
      *    SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
       MAVI-ZEMIN.
      *    MOVE COLOR-NAME (4) TO BORDER-COLOR.
      *    SET INTENSITY-HIGH TO TRUE
           DISPLAY " " LINE 1 POSITION 1 WITH BLANK SCREEN
            BACKGROUND-COLOR IS 7
            FOREGROUND-COLOR IS 5.
                 

      *     SET NO-REVERSE-VIDEO TO TRUE.
       A2.
           DISPLAY BASLIK3 LINE 2 POSITION 1
              "                   B˜LGEHAN                  "  
              LINE 2 POSITION 40 WITH LOWLIGHT
            FOREGROUND-COLOR IS 1.
           MOVE 0 TO SAY.
      *      4) TO FOREGROUND-COLOR.
      *      6) TO BACKGROUND-COLOR.
      *    DISPLAY 
      *     "  Deneme Program.  "
      *      LINE 15 POSITION 30 REVERSE CONTROL CONTROL-VALUE

           DISPLAY 
            "  S™KE                           "
             LINE 24 POSITION 1  WITH REVERSE-VIDEO
            BACKGROUND-COLOR IS 7
            FOREGROUND-COLOR IS 5
             "                                                      "
             LINE 24 POSITION 27 WITH REVERSE-VIDEO 
            BACKGROUND-COLOR IS 5
           DISPLAY 
             "±" LINE 9  POSITION 51 WITH
              FOREGROUND-COLOR IS 8
             "±" LINE 10 POSITION 51 WITH
            FOREGROUND-COLOR IS 8
             "±" LINE 11 POSITION 51 WITH
            FOREGROUND-COLOR IS 8
             "±" LINE 12 POSITION 51 WITH
            FOREGROUND-COLOR IS 8
             "±±±±±±±±±±±±±±±±±±±±±±±" LINE 13 POSITION 29 WITH
            FOREGROUND-COLOR IS 8.
           MOVE 0 TO SAY.
       A1.
           DISPLAY
            "                       " LINE 8 POSITION 28
             WITH REVERSE-VIDEO
             LOWLIGHT BACKGROUND-COLOR IS 7
             FOREGROUND-COLOR IS 5

            "                       " LINE 9  POSITION 28
                WITH REVERSE-VIDEO
            "  C A R ˜   H E S A P  " LINE 10 POSITION 28
              WITH HIGHLIGHT REVERSE-VIDEO

            "                       " LINE 11 POSITION 28
                  WITH REVERSE-VIDEO
            "                       " LINE 12 POSITION 28
                WITH REVERSE-VIDEO.
           DISPLAY
            "Üß"  LINE 1 POSITION 1  WITH REVERSE-VIDEO
             LOWLIGHT BACKGROUND-COLOR IS 5
            FOREGROUND-COLOR IS 7.

       ACIK.
           OPEN INPUT BASLIK.
           IF HA = "35" CLOSE BASLIK OPEN OUTPUT BASLIK 
                        CLOSE BASLIK OPEN I-O    BASLIK GO SYAZ.
           GO SYAZ2.
       SYAZ.
           MOVE " " TO SHX MOVE 1 TO BAS-KEY
           MOVE SPACES TO BASLIK1 BASLIK2 BASLIK3.
           WRITE BASLIK-KAY INVALID KEY CLOSE BASLIK GO SON.
           CLOSE BASLIK OPEN INPUT BASLIK GO SIFRE1.
       SYAZ2.
           READ BASLIK NEXT AT END GO SIFRE1.
           CLOSE BASLIK.
       SIFRE1.
           DISPLAY " žifre : " LINE 25 POSITION 41 WITH
            BACKGROUND-COLOR IS 5
            FOREGROUND-COLOR IS 7.
           ACCEPT SIF LINE 25 POSITION 50 WITH SECURE reverse-VIDEO
             AUTO-SKIP.
           MOVE 1 TO K.
           IF SIF EQUAL "PE" GO AL1.
           ADD 1 TO SAY GO IM2.
       IM2.
******************
           GO IM3 IM4 IM5 IM5A DEPENDING SAY.
           GO SIFRE1.
       IM3. 
           DISPLAY SPACE LINE 25 POSITION 25 WITH BLANK LINE.
           DISPLAY "HATALI ž˜FRE TEKRAR DENE" LINE 25 POSITION 15 
             WITH BLINK LOWLIGHT.
           GO SIFRE1.
       IM4. 
           DISPLAY SPACE LINE 25 POSITION 25 WITH BLANK LINE.
           DISPLAY "HATALI ž˜FRE TEKRAR DENE" LINE 25 POSITION 15
             WITH BLINK LOWLIGHT.
           GO SIFRE1.
       IM5.
           DISPLAY SPACE LINE 25 POSITION 25 WITH BLANK LINE.
           DISPLAY "Ltfen žifreyi ™§reniniz" LINE 25 POSITION 15 
                WITH BLINK LOWLIGHT.
      *    DISPLAY SPACE LINE 21 ERASE EOS.
       IM5A.
           CLOSE BASLIK.
           GO SON.
       AL1.
      *     EXEC "WIN".
      *----------------------------------------------------------------
           DISPLAY BASLIK3 LINE 2 POSITION 1 WITH BLANK SCREEN
                  REVERSE-VIDEO 
            BACKGROUND-COLOR IS 7
            FOREGROUND-COLOR IS 5
            "                             CAR˜ HESAP "
             LINE 2 POSITION 41  WITH REVERSE-VIDEO .
      *     " M  E  N  š " LINE 8 POSITION 34  WITH REVERSE-VIDEO LOWLIGHT
      *       CONTROL CONTROL-VALUE.
      *     "   SE€iMiNiZ   :" LINE 24 POSITION 30 LOWLIGHT.
      *----------------------------------------------------------------
       EKRAN-1.
           MOVE 23 TO SON-SATIR.
      *      8) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE 9 POSITION 24 LOWLIGHT CONTROL CONTROL-VALUE
      *     AKCIZ4A LINE 9 POSITION 25 LOWLIGHT
      *     SAGUST  LINE 9 POSITION 55 LOWLIGHT
      *     SAGALT  LINE SON-SATIR POSITION 55 LOWLIGHT
      *     SOLALT  LINE SON-SATIR POSITION 24 LOWLIGHT
      *     AKCIZ4A LINE SON-SATIR POSITION 25 LOWLIGHT.
      *    PERFORM CIZ VARYING SAT FROM 10 BY 1 UNTIL SAT = SON-SATIR.
      *    GO CIZ2.
      *CIZ.
      *    DISPLAY GRF5A LINE SAT POSITION 24 LOWLIGHT
      *            GRF5A LINE SAT POSITION 55 LOWLIGHT.
       CIZ2.
           DISPLAY
            " Cari Hesap Hareket " LINE 11 POSITION 28
             WITH BACKGROUND-COLOR IS 3  FOREGROUND-COLOR IS 6
            " Cari Hesap Kart    " LINE 12 POSITION 28 
            " Cari Rapor         " LINE 13 POSITION 28 
            " Stok Hareket       " LINE 14 POSITION 28
            " Stok Kart          " LINE 15 POSITION 28 
            " Stok Rapor         " LINE 16 POSITION 28 
            " €kŸ              " LINE 17 POSITION 28.

           DISPLAY
             "                  " LINE 19 POSITION 2 WITH REVERSE-VIDEO
             BACKGROUND-COLOR IS 7
             FOREGROUND-COLOR IS 1
             "                  " LINE 20 POSITION 2 WITH REVERSE-VIDEO
             "                  " LINE 21 POSITION 2 WITH REVERSE-VIDEO.
       CU.
           PERFORM EKRAN.
       PAR-K.
           MOVE 4 TO SON1 SONZ       COMPUTE SON-1  = SON1 - 1.
           COMPUTE SONZ-1 = SONZ - 1.
           PERFORM EKRAN.            PERFORM E.
       Z.
      *    IF SW = 30 MOVE 0 TO SW GO D.
       Z1.
           DISPLAY " " LINE 25 POSITION 1 WITH BLANK LINE.
           IF K = 1 DISPLAY
             " Cari Hareket ˜Ÿleme            " LINE 25 
                POSITION 1 WITH LOWLIGHT FOREGROUND-COLOR IS 6.

           IF K = 2 DISPLAY
              " Cari Kart Bilgileri. " LINE 25 POSITION 1 WITH LOWLIGHT.

           IF K = 4 DISPLAY
             "                                                     "
              LINE 25 POSITION 1 WITH LOWLIGHT.

           IF K = 5 DISPLAY 
              "                                                       "
              LINE 25 POSITION 1 WITH LOWLIGHT.

           IF K = 6 DISPLAY 
           " 
      -"  ."     LINE 25 POSITION 1 WITH LOWLIGHT.

           IF K = 7 DISPLAY "                                     "
               LINE 25 POSITION 1 WITH LOWLIGHT.
           IF K = 8 DISPLAY "                                     "
               LINE 25 POSITION 1 WITH LOWLIGHT.
           IF K = 9 DISPLAY "  ." LINE 25 POSITION 1 WITH LOWLIGHT.

           IF  K = 3 DISPLAY " Tarih Snrlar ile ™deme Takibi "
               LINE 25 POSITION 1 WITH LOWLIGHT.

      *    IF K = 11 DISPLAY " . "
      *              LINE 25 POSITION 1 WITH LOWLIGHT.*
      *    IF K = 12 DISPLAY "            "
      *              LINE 25 POSITION 1 WITH LOWLIGHT.

           IF K = 13 DISPLAY " Programdan €kŸ ."
              LINE 25 POSITION 1 WITH LOWLIGHT.

           COMPUTE K1 = K + 10.
       Z2.
      *      ACCEPT AL LINE 25 POSITION 45 ON EXCEPTION SW
      *     ACCEPT AL AT 15, 24

      *     ACCEPT SW LINE 25 POSITION 45 WITH AUTO-SKIP UPDATE.
      *            END-ACCEPT.
      *     accept sicil-oku01.
      *    ACCEPT AL AT 2545.
      *  EVALUATE Key-Table-Return-Byte
      *      WHEN Cursor-Down go c
      *      WHEN Cursor-Up  go d 
      *     WHEN Esc-Key go SON
      *   END-EVALUATE.
      *     GO TO Z2.
           ACCEPT SW AT 2445 ESCAPE KEY FROM CRT.

      *    ACCEPT SW AT 2545  UPDATE.
      *     ACCEPT SW AT 2545 ON EXCEPTION UPDATE.
           IF SW = 53 MOVE 0 TO SW GO C.
           IF SW = 52 MOVE 0 TO SW GO D.
           IF SW = 10 MOVE 0 TO SW GO C.
           IF SW = 9  MOVE 0 TO SW GO D.
           IF SW = 27 MOVE 0 TO SW GO SON.
       BBBBBBBB.
       AAA3.
      *       14 AžA¦I      05  YUKARI

      *    IF SW = 53 GO C.
      *    IF SW = 52 GO D.
      *    IF SW = 13 GO B.
      *    IF K  = 22 GO SON.

       C.
           DISPLAY SEC(K) LINE K1 POSITION 28 WITH
             BACKGROUND-COLOR IS 3
             FOREGROUND-COLOR IS 6.
           IF K > SON-1 MOVE 1 TO K        PERFORM E
              ELSE       ADD 1 TO K        PERFORM E.
           GO Z1.
       D.
           DISPLAY SEC(K) LINE K1 POSITION 28 WITH
             BACKGROUND-COLOR IS 3
             FOREGROUND-COLOR IS 6.
           IF K < 2  MOVE SON1 TO K         PERFORM E
              ELSE   SUBTRACT 1 FROM K     PERFORM E.
           GO Z1.
       B.
           IF K = 2 GO BIM1.
           IF K = 1 GO CARI.
           IF K = 3 GO ODEME.
           IF K = 4 GO S-HAREKET.

           IF K = 7 GO SON.
       E.
           COMPUTE K1 = K + 10.
           DISPLAY SEC(K) LINE K1 POSITION 28  WITH REVERSE-VIDEO 
             BACKGROUND-COLOR IS 7
             FOREGROUND-COLOR IS 5.
       EKRAN.
           Move " Cari Hesap Hareket " to SEC(1).
           Move " Cari Hesap Kart    " to SEC(2).
           Move " Cari Rapor         " to SEC(3).
           Move " Stok Hareket       " to SEC(4).
           Move " Stok Kart          " to SEC(5).
           Move " Stok Rapor         " to SEC(6).
           Move " €kŸ              " to SEC(7).

       BIM1.
           CALL "PERS".          CANCEL "PERS".
           MOVE 2 TO K.
           GO AL1.
       BIM2.
           CALL "ISME".          CANCEL "ISME".
           MOVE 2 TO K.
           GO AL1.
       CARI.
           CALL "CARI".          CANCEL "CARI".
           MOVE 1 TO K.
           GO AL1.
       S-HAREKET.
           CALL "STOK".       CANCEL "SOZLES".
           MOVE 4 TO K.
           GO AL1.
       LIST.
           CALL "LIST.COB".         CANCEL "LIST.COB".
           MOVE 5 TO K.
           GO AL1.
       SOZ-BIT.
           CALL "SOZ-BIT.COB".      CANCEL "SOZ-BIT.COB".
           MOVE 6 TO K.
           GO AL1.
       ISLE.
           CALL "ISLE.COB".         CANCEL "ISLE.cob".
           MOVE 7 TO K.
           GO AL1.
       BORCU.
           CALL "BORCU.COB".        CANCEL "BORCU.cob".
           MOVE 8 TO K.
           GO AL1.
       K-BORC.
           CALL "K-BORC.COB".       CANCEL "K-BORC.cob".
           MOVE 9 TO K.
           GO AL1.
       ODEME.
           CALL "ODEME".        CANCEL "ODEME".
           MOVE 3 TO K.
           GO AL1.
       S-PAY.
           CALL "SAY.COB".        CANCEL "SAY.cob".
           MOVE 11 TO K.
           GO AL1.
       BIM11.
           CALL "BILGI.COB".        CANCEL "BILGI.cob".
           MOVE 12 TO K.
           GO AL1.

******************
       SIL.   
           PERFORM SIL1 VARYING SAT FROM 10 BY 1 UNTIL SAT = 23.
           GO PAR-K.
       SIL1.
           DISPLAY "                   " LINE SAT POSITION 61 .
       SIL-G.   
           PERFORM SIL11 VARYING SAT FROM 15 BY 1 UNTIL SAT = 26.
           GO PAR-K.
       SIL11.
           DISPLAY "                   " LINE SAT POSITION 61 WITH 
             BACKGROUND-COLOR IS 1.
       SON.
           DISPLAY "     Programdan €kld  " LINE 17
            POSITION 23 WITH BLANK SCREEN
             "    " LINE 15 POSITION 39.
           STOP RUN.
