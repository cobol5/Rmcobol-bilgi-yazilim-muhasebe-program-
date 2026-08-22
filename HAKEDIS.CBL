      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    KURMA-X.
       AUTHOR.        H.TURAN.
       DATE-WRITTEN.  19/5/1999.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. PLEXUS-P75.
       OBJECT-COMPUTER. PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
      *COPY "END1.CBL".

           SELECT ENDLESS ASSIGN TO RANDOM END-SON
                  ORGANIZATION LINE SEQUENTIAL
                  FILE STATUS HA.

           SELECT IN-TAPE ASSIGN TO RANDOM "IN-TAPE.COB"
                  ORGANIZATION INDEXED  ACCESS MODE DYNAMIC
                  RECORD KEY IN-KEY     FILE STATUS HA.

       COPY "BILGI1.CBL".
       COPY "BASLIK1.CBL".
       COPY "MENU1.CBL".
       DATA DIVISION.
       FILE SECTION.

       COPY "FD-MENU.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-BILGI.CBL".

       FD IN-TAPE LABEL RECORD STANDARD RECORD CONTAINS 81 CHARACTERS.
       1 TAPE-REC.
         2 IN-KEY       PIC X.
         2 IN-TAP       PIC X(80).

       FD ENDLESS LABEL RECORD STANDARD DATA RECORD END-KAY.
       1 END-KAY.
         2 SHX    PIC X(68).

       WORKING-STORAGE SECTION.
       1 END-SON.
         2               PIC X(4) VALUE "A001".
         2               PIC X(4) VALUE ".IDX".
       1 IN-DIZI.
         2 IN-DIZ         PIC X OCCURS 70 TIMES.

       1 I-DIZI.
         2 I-DIZ          PIC X OCCURS 70 TIMES.

       1 DATE-1.
         2 GUN-1          PIC 99.
         2 AY-1           PIC 99.
         2 YIL-1          PIC 99.
       77 DATE-2          PIC 999999.

       1 TIME-1.
         2 SAN-1          PIC 99.
         2 DA-1           PIC 99.
         2 SAA-1          PIC 99.
       77 TIME-2          PIC 999999.
       77 REF-NO          PIC 9999999.
       77 SIF-NO          PIC 9999999999.
       77 SIF-NO2         PIC 99999999.
       77 EN-SAY          PIC 99.
       77 BIL-NO          PIC 9999.
       77 C               PIC 9(7).
       77 J         PIC 99.
       77 I         PIC 99.
       77 II        PIC 99.
       77 YO        PIC 99.
       77 HA        PIC XX.
       77 CEV       PIC X.
       77 CIZ       PIC X(8)   VALUE ALL "Õ".

       COPY "RENK.CBL".
       PROCEDURE DIVISION.
       DECLARATIVES.
       BAS5 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON BILGI BASLIK ENDLESS
               IN-TAPE MENU.
       BAS6.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           MOVE 342523 TO C.
           ACCEPT DATE-1 FROM DATE.         ACCEPT TIME-1 FROM TIME.
           MOVE TIME-1 TO TIME-2.           MOVE DATE-1 TO DATE-2.
           COMPUTE REF-NO = ( TIME-2 * C ) / 2.76 * 45.397 + DATE-2.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.

       MAVI-ZEMIN.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (4) TO BORDER-COLOR.
       MENU-AL.
           DISPLAY " " LINE 1 POSITION 1 ERASE CONTROL CONTROL-VALUE.
           DISPLAY
            "                      " LINE 7 POSITION 28 REVERSE
                   CONTROL CONTROL-VALUE
            "                      " LINE 8  POSITION 28 REVERSE
            "   P R O G R A M I    " LINE 9  POSITION 28 REVERSE 
            "                      " LINE 10 POSITION 28 REVERSE
            "                      " LINE 11 POSITION 28 REVERSE
            "    K  U  R  M  A     " LINE 12 POSITION 28 REVERSE
            "                      " LINE 13 POSITION 28 REVERSE LOW
            "www.BilgiYAZILIM.com    www.BilgiYAZILIM.com.tr       "                                  "
                LINE 24 POSITION 1 REVERSE 
            "   C.Tel: 0522 215 21 00 " LINE 24 POSITION 56 REVERSE

            "Tel: (0312) 230 23 32 - 0542 214 05 38, Fax: 231 24 53 "
                LINE 25 POSITION 1 REVERSE 
            "                         " LINE 25 POSITION 56 REVERSE.

           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY "±±±±±±±±±±±±±±±±±±±±±±" LINE 14 POSITION 29
              REVERSE LOW   CONTROL CONTROL-VALUE
             REF-NO LINE 18 POSITION 42 LOW
            "Disk Seri No :" LINE 16 POSITION 27 REVERSE
             "Referans No :" LINE 18 POSITION 28 REVERSE
             "Kurma ûifre :" LINE 19 POSITION 28 REVERSE
             "±" LINE 9 POSITION 50  REVERSE LOW CONTROL CONTROL-VALUE
             "±" LINE 10 POSITION 50 REVERSE LOW CONTROL CONTROL-VALUE
             "±" LINE 11 POSITION 50 REVERSE LOW CONTROL CONTROL-VALUE
             "±" LINE 12 POSITION 50 REVERSE LOW CONTROL CONTROL-VALUE
             "±" LINE 13 POSITION 50 REVERSE LOW CONTROL CONTROL-VALUE.
           OPEN INPUT ENDLESS.
           IF HA = "35"  DISPLAY
            " KURMA HATA 3. KURMA uyumu yok.  Programcçnçza Baüvurunuz."
                LINE 23 POSITION 10 REVERSE BLINK
                 ACCEPT CEV LINE 25 POSITION 55  close ENDLESS   GO SON.
           MOVE 0 TO EN-SAY.
           
       OKU-END1.
           ADD 1 TO EN-SAY I.
           READ ENDLESS NEXT AT END GO AA2.
       AA2.
           IF EN-SAY = 3 GO RENK-2.
           GO OKU-END1.

      *    IF SHX NOT = "SAFAR" CLOSE ENDLESS GO SON.

       RENK-2.
           CLOSE ENDLESS.

           OPEN I-O IN-TAPE.
           IF HA = "35"  close IN-TAPE        OPEN OUTPUT IN-TAPE
                         close IN-TAPE        OPEN I-O    IN-TAPE.
           MOVE SHX TO IN-DIZI.
       I-DIZ.
           IF IN-DIZ(I) = "-"  COMPUTE J = I - 4
              MOVE 1 TO II     GO I-DIZ2.
           ADD 1 TO I.
           GO I-DIZ.

       I-DIZ2.
           IF II > 12 GO I-DIZ3.
           MOVE IN-DIZ(J) TO I-DIZ(II)
           ADD 1 TO II J.
           GO I-DIZ2.
       I-DIZ3.
           MOVE 1 TO IN-KEY.
           MOVE I-DIZI TO IN-TAP.
           WRITE TAPE-REC INVALID KEY REWRITE TAPE-REC.
           CLOSE IN-TAPE.

       S-AKTAR.
      *    MOVE I-DIZ(10) TO IN-BILGI26
           DISPLAY I-DIZI LINE 16 POSITION 42  LOW.

           ACCEPT SIF-NO LINE 19 POSITION 42 NO BEEP UPDATE TAB LOW
                   ON EXCEPTION YO GO SON.
           ACCEPT SIF-NO LINE 20 POSITION 42 NO BEEP UPDATE
                   OFF TAB LOW ON EXCEPTION YO GO SON.
           COMPUTE SIF-NO2 = ( REF-NO - C ) / 3.43 * 15.76 + 3.6.
           IF SIF-NO = 5506240906 OR 1041107070 GO GIT.
           IF SIF-NO = SIF-NO2 NEXT SENTENCE ELSE GO SON.
       GIT.
           DISPLAY "   ûifre Doßrulandç.   "
                  LINE 23 POSITION 10 REVERSE BLINK.
           ACCEPT CEV LINE 25 POSITION 78.

           OPEN OUTPUT ENDLESS.
           CLOSE ENDLESS.

           OPEN I-O BILGI.
      *    IF HA = "35"  DISPLAY
      *       "  BòLGò Dosyasç YOK ... " LINE 25 POSITION 1 REVERSE
      *        ACCEPT CEV LINE 25 POSITION 78
      *        close BILGI
      *        GO H7.

           IF HA = "9("  DISPLAY "HATA 9(. BILGI DOSYASI HATASI.   "
                     LINE 23 POSITION 11 REVERSE BLINK
             ACCEPT CEV LINE 25 POSITION 78  CLOSE BILGI    GO SON.
       H6.
           MOVE 1      TO BILGI-NO.
           READ BILGI RECORD KEY BILGI-NO INVALID KEY CLOSE BILGI
             DISPLAY "  HATALI KURULUM. Enter a Dokunun.  "
                LINE 24 POSITION 25 REVERSE BLINK
                 ACCEPT CEV LINE 25 POSITION 78       GO CIK.
           MOVE I-DIZ(1) TO IN-BILGI21
           MOVE I-DIZ(2) TO IN-BILGI22
           MOVE I-DIZ(3) TO IN-BILGI23
           MOVE I-DIZ(4) TO IN-BILGI24
           MOVE "-"      TO IN-BILGI25
           MOVE I-DIZ(6) TO IN-BILGI26
           MOVE I-DIZ(7) TO IN-BILGI27
           MOVE I-DIZ(8) TO IN-BILGI28
           MOVE I-DIZ(9) TO IN-BILGI29
      *    ACCEPT IN-BILGI2  LINE 6 POSITION 23 LOW UPDATE
           WRITE BIL-KAYIT INVALID KEY REWRITE BIL-KAYIT.
           CLOSE BILGI.
           DISPLAY "  PROGRAM KURULDU. Enter a Dokunun.  "
                LINE 24 POSITION 25 REVERSE BLINK
                  ACCEPT CEV LINE 25 POSITION 78
           GO CIK.
       SON.
           DISPLAY
      *       " " LINE 1 ERASE
      *       " Bilgi YAZILIM " LINE 6 POSITION 20 LOW
      *       "òü Tel-Fax : (0256) 512 75 12 " LINE 7 POSITION 20 LOW
      *       "     C.Tel : (0542) 214 05 38 " LINE 8 POSITION 20 LOW
             " HATALI KURULUM ûòFRESò. " LINE 21 POSITION 23 LOW BLINK
      *       "  TÅm haklarç Saklçdçr.  " LINE 15 POSITION 20 LOW
      *       " òzinsiz Baüka bir bilgisayara kopyalanamaz. "
      *            LINE 17 POSITION 20 LOW.
              ACCEPT CEV LINE 25 POSITION 78.
       CIK. 
           EXIT PROGRAM.