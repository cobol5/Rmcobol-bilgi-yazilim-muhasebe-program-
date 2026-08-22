      $set nomf rm
       IDENTIFICATION  DIVISION.
       PROGRAM-ID.     CURSER.
       AUTHOR.         H.TURAN.
       DATE-WRITTEN.  20/9/2000.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. PLEXUS-P75.
       OBJECT-COMPUTER. PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BASLIK ASSIGN TO RANDOM "BBAS.DAT"
                  ORGANIZATION INDEXED     ACCESS MODE DYNAMIC
                  RECORD KEY BAS-KEY       FILE STATUS HA.
	   SELECT ENDLESS ASSIGN TO RANDOM END-SON
		  ORGANIZATION LINE SEQUENTIAL
		  FILE STATUS HA.
	   SELECT IN-TAPE ASSIGN TO RANDOM "TAPE2.DAT"
		  ORGANIZATION INDEXED  ACCESS MODE DYNAMIC
		  RECORD KEY IN-KEY     FILE STATUS HA.
           SELECT MACBASI ASSIGN TO RANDOM MACBASI-DAT
                  ORGANIZATION INDEXED       ACCESS MODE DYNAMIC
                  RECORD KEY MACBASI-KEY
      *           ALTERNATE RECORD KEY MACBASI-TARIH WITH DUPLICATES
                  ALTERNATE RECORD KEY MACBASI-KEY2  WITH DUPLICATES
                  ALTERNATE RECORD KEY MMAC-ADI      WITH DUPLICATES
                  FILE STATUS HA.
       COPY "MENU1.CBL".
       COPY "BILGI1.CBL".
       COPY "SABIT1.CBL".
      *COPY "END1.CBL".
       DATA DIVISION.
       FILE SECTION.
      * COPY "FD-END.CBL".
       COPY "FD-SABIT.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-MENU.CBL".
       FD MACBASI LABEL RECORD STANDARD DATA RECORD MACBASI-KAYIT.
       1 MACBASI-KAYIT.
         2 MACBASI-KEY.
           3 MAC-NO           PIC 9999.
           3 MACBASI-NO       PIC 999999.
      *    3 MACBASI-YED      PIC 99.
         2 NE.
           3 MACBASI-TUTAR    PIC 9(16).
           3 MACBASI-ELEGECEN PIC 9(16).
           3 MACBASI-ORAN     PIC 9(3)V9.
           3 MAC-AVANS        PIC 9(14).
           3 MAC-CEZA         PIC 9(14).
           3 MAC-BRUT         PIC 9(16).
         2 PRI-YEDEK       PIC X(26).
         2 CEZA-CESIT      PIC 99.
         2 FDURUM          PIC 99.
         2 MMAC-ADI        PIC X(20).
         2 MAC-SONUC       PIC XXXXX.
         2 MACBASI-KEY2.
           3 MACBASI-NO2       PIC 999999.
           3 MACBASI-TARIH.
             4 MACBASI-YIL    PIC 9999.
             4 MACBASI-AY     PIC 99.
             4 MACBASI-GUN    PIC 99.
         2 ODEME-TARIHH.
           3 ODEME-YIL    PIC 9999.
           3 ODEME-AY     PIC 99.
           3 ODEME-GUN    PIC 99.
         2 PRI-YEDEK2     PIC X(30).
       FD IN-TAPE LABEL RECORD STANDARD RECORD CONTAINS 81 CHARACTERS.
	1 TAPE-REC.
	  2 IN-KEY      PIC X.
	  2 IN-TAP      PIC X(80).
       FD ENDLESS LABEL RECORD STANDARD DATA RECORD END-KAY.
       1 END-KAY.
	 2 SHX          PIC X(68).
       WORKING-STORAGE SECTION.
       1 S.
         2 SEC    PIC X(25)  OCCURS 22 TIMES.
         2 SECZ   PIC X(21)  OCCURS 15 TIMES.
         2 SEC3   PIC X(18)  OCCURS 15 TIMES.
         2 SECA   PIC X(13)  OCCURS 15 TIMES.
         2 SECY   PIC X(22)  OCCURS 15 TIMES.
         2 SECN   PIC X(21)  OCCURS 15 TIMES.
         2 SECB   PIC X(9)  OCCURS 15 TIMES.
         2 SECB2  PIC X(14)  OCCURS 15 TIMES.
         2 SECO   PIC X(19)  OCCURS 15 TIMES.
         2 SECD   PIC X(6)   OCCURS 15 TIMES.
         2 SECG22 PIC X(17)  OCCURS 9 TIMES.

       1 SN.
         2 SECG PIC X(17)    OCCURS 6 TIMES.

       1 END-SON.
         2            PIC X(3) VALUE "M11".
         2            PIC X(4) VALUE ".IDX".
       1 IN-DIZI.
	 2 IN-DIZ     PIC X OCCURS 80 TIMES.
       1 I-DIZI.
	 2 I-DIZ      PIC X OCCURS 80 TIMES.
       1 BB-DIZI.
	 2 B-DIZ      PIC X OCCURS 80 TIMES.

       1 MACBASI-DAT.
          2 PIC X(2)     VALUE "MS".
          2 T-YIL2       PIC 9(4).
          2 T-YIL21      PIC 99.
          2 PIC X(4)     VALUE ".DAT".
       77 AA          PIC 99.
       77 ALT         PIC 99.
       77 BAS         PIC 99.
       77 SAT         PIC 99.
       77 K           PIC 99.
       77 J           PIC 999.
       77 II          PIC 999.
       77 I           PIC 999.
       77 EN-SAY      PIC 99.
       77 KK          PIC 99.
       77 CEV         PIC 99.
       77 K1          PIC 99.
       77 YO          PIC 99.
       77 HA          PIC XX.
       77 SIF         PIC XXXX.
       77 SAY         PIC 99.
       77 SON         PIC 99.
       77 SON-1       PIC 99.
       77 KZ          PIC 99.
       77 K1Z         PIC 99.
       77 SONZ        PIC 99.
       77 SONZ-1      PIC 99.
       77 M-GUN       PIC 99.
       77 M-GUN2      PIC 99.
       77 M-GUN3      PIC 99.
       77 M-AY        PIC 99.
       77 M-AY2       PIC 99.
       77 M-AY3       PIC 99.
       77 AL          PIC X.
       77 CINS        PIC 99.
       77 CIZ         PIC X(15)  VALUE ALL "Õ".
       77 CIZ14       PIC X(14)  VALUE ALL "Õ".
       77 CIZ1        PIC X(16)  VALUE ALL "Õ".
       77 CIZ2        PIC X(11)  VALUE ALL "Õ".
       77 CIZ21       PIC X(20)  VALUE ALL "Õ".
       77 CIZ3        PIC X(20)  VALUE ALL "Õ".
       77 CIZG15      PIC X(15)  VALUE ALL "Õ".
       77 CIZ20       PIC X(20)  VALUE ALL "Õ".
       77 CIZZ22      PIC X(22)  VALUE ALL "Õ".
       77 AKCIZ4      PIC X(6)   VALUE ALL "Õ".
       77 AKCIZ42     PIC X(6)   VALUE ALL "Õ".
       77 AKCIZ4A     PIC X(28)  VALUE ALL "Õ".
       77 GRF5A       PIC X      VALUE "∫".
       77 SOLUST      PIC X      VALUE "…".
       77 SAGUST      PIC X      VALUE "ª".
       77 SOLALT      PIC X      VALUE "»".
       77 CIZG        PIC X(21)  VALUE ALL "Õ".
       77 GRF4        PIC X      VALUE "Ã".
       77 SAGALT      PIC X      VALUE "º".
       77 GRF9        PIC X      VALUE "π".
       COPY "RENK.CBL".
       77 K2            PIC 99.
       77 CIN           PIC 9.
      *LINKAGE SECTION.
       77 FF-CINS       PIC 99.
       77 DEMO          PIC 99.
      *PROCEDURE DIVISION USING FF-CINS DEMO.
       PROCEDURE DIVISION.
       DECLARATIVES.
       BAS5 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON BASLIK ENDLESS MENU
                      IN-TAPE BILGI MACBASI AMIR.
       BAS6.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           OPEN INPUT BASLIK.
	   IF HA = "9("   DISPLAY
	     "KLAVYE.COB DOSYASI BOZUK BAKIM YAPILMALI."
		     LINE 23 POSITION 11 REVERSE BLINK
	     "C:\MUHASE3>BAKIM KLAVYE.COB yaz ve enter"
		     LINE 24 POSITION 11 REVERSE BLINK
	      ACCEPT CEV LINE 25 POSITION 78 CLOSE BILGI  GO SON.
           MOVE 1 TO BAS-KEY
           READ BASLIK RECORD KEY BAS-KEY INVALID KEY GO RENK-1.
       AA.
      *     MOVE BASLIK1 TO Z-BASLIK1.      MOVE BASLIK2 TO Z-BASLIK2.  
      *     MOVE BASLIK5 TO Z-BASLIK5.
       RENK-1.
           CLOSE BASLIK.
           MOVE 1 TO DEMO.
           IF KL = 1  OPEN INPUT IN-TAPE       MOVE 1 TO IN-KEY
              READ IN-TAPE RECORD KEY IN-KEY
              MOVE IN-TAP TO I-DIZI   CLOSE IN-TAPE   GO RENK-2.
**************************
	   INITIALIZE IN-DIZI I-DIZI BB-DIZI.
	   DISPLAY " BAûLADI 1.  "  LINE 25 POSITION 10.

	   OPEN INPUT ENDLESS.
           IF HA = "35"  DISPLAY
              " END.DAT uyumu yok.  Programcçnçza Baüvurunuz. "
                 LINE 25 POSITION 10 REVERSE BLINK
                  ACCEPT CEV LINE 25 POSITION 55
                close ENDLESS     MOVE 1 TO DEMO      GO RR3.
	   MOVE 0 TO EN-SAY.
       OKU-END1.
	   ADD 1 TO EN-SAY.
	   READ ENDLESS NEXT AT END GO AA2.
       AA2.
	   IF EN-SAY = 3  GO RR3.
	   GO OKU-END1.
       RR3.
      *    ACCEPT SHX  LINE 4 POSITION 1 LOW UPDATE.
           MOVE SHX TO IN-DIZI.
       KL.
	   MOVE 1 TO IN-KEY I.
	   OPEN OUTPUT IN-TAPE.
	   IF HA = "9("   DISPLAY
	     "IN-TAPE.COB DOSYASI BOZUK BAKIM YAPILMALI."
                 LINE 23 POSITION 11 REVERSE BLINK
	     "C:\SBORDRO>BAKIM IN-TAPE.COB yaz ve enter"
                 LINE 24 POSITION 11 REVERSE BLINK
	      ACCEPT CEV LINE 25 POSITION 78    CLOSE BILGI    GO SON.
	   IF HA = "35"
		 close IN-TAPE        OPEN OUTPUT IN-TAPE
		 close IN-TAPE        OPEN I-O    IN-TAPE.
           DISPLAY " BAûLADI 2..  " LINE 25 POSITION 10 .
       I-DIZ.
           IF IN-DIZ(I) = "-" OR I > 79   COMPUTE J = I - 4
      *    IF IN-DIZ(I) = "-"  COMPUTE J = I - 4
	      MOVE 1 TO II              GO I-DIZ2.
	   ADD 1 TO I.
	   GO I-DIZ.

       I-DIZ2.
           DISPLAY " BAûLADI 2A ..  " LINE 25 POSITION 10.
	   IF II > 12     GO I-DIZ3.
	   MOVE IN-DIZ(J) TO I-DIZ(II)
           ADD 1 TO II J.
	   GO I-DIZ2.
       I-DIZ3.
      *    MOVE "3" TO I-DIZ(5)
	   MOVE 1 TO IN-KEY.          MOVE I-DIZI TO IN-TAP.
	   WRITE TAPE-REC INVALID KEY REWRITE TAPE-REC.
	   CLOSE IN-TAPE.

       S-AKTAR.
      *    MOVE I-DIZ(10) TO IN-BILGI26
      *    IF SHX NOT = "SAFAR" CLOSE ENDLESS  GO SON.
	   CLOSE ENDLESS.
	   INITIALIZE BB-DIZI.

       RENK-2.
      *    ACCEPT IN-TAP LINE 24 POSITION 1 LOW UPDATE.
	   DISPLAY " BAûLADI 3 .. " LINE 25 POSITION 10.
	   OPEN INPUT BILGI.
	   IF HA = "35"  DISPLAY
              "  BòLGò Dosyasç YOK ... " LINE 25 POSITION 1 REVERSE
      	         ACCEPT CEV LINE 25 POSITION 78   close BILGI.
	   IF HA = "9("   DISPLAY
	     "BILGI.DAT òSòMLò DOSYA BOZUK BAKIM YAPILMALI."
		     LINE 23 POSITION 11 REVERSE BLINK
	     "C:\MUHASE3>BAKIM BILGI.DAT yaz ve enter"
		     LINE 24 POSITION 11 REVERSE BLINK
	      ACCEPT CEV LINE 25 POSITION 78   CLOSE BILGI  GO SON.
       H6.
      *    ACCEPT IN-BILGI21 LINE 6 POSITION 23 LOW UPDATE
      *    WRITE BIL-KAYIT INVALID KEY REWRITE BIL-KAYIT.
      *    MOVE 1 TO BIL-NO
           MOVE 1 TO BILGI-NO.
      *    MOVE SPACES TO B-KURUM-NO.
	   READ BILGI RECORD KEY BILGI-NO INVALID KEY  CLOSE BILGI
                MOVE 1 TO DEMO        GO RENK-21.
	   MOVE IN-BILGI21 TO B-DIZ(1)
	   MOVE IN-BILGI22 TO B-DIZ(2)
	   MOVE IN-BILGI23 TO B-DIZ(3)
	   MOVE IN-BILGI24 TO B-DIZ(4)
	   MOVE "-"        TO B-DIZ(5)
	   MOVE IN-BILGI26 TO B-DIZ(6)
	   MOVE IN-BILGI27 TO B-DIZ(7)
	   MOVE IN-BILGI28 TO B-DIZ(8)
	   MOVE IN-BILGI29 TO B-DIZ(9)
      *    DISPLAY IN-BILGI21   LINE 1  POSITION 1 LOW.
      *    DISPLAY IN-BILGI22   LINE 2  POSITION 1 LOW.
      *    DISPLAY IN-BILGI23   LINE 3  POSITION 1 LOW.
      *    DISPLAY IN-BILGI24   LINE 4  POSITION 1 LOW.
      *    DISPLAY IN-BILGI25   LINE 5  POSITION 1 LOW.
      *    DISPLAY IN-BILGI26   LINE 6  POSITION 1 LOW.
      *    DISPLAY IN-BILGI27   LINE 7  POSITION 1 LOW.
      *    DISPLAY IN-BILGI28   LINE 8  POSITION 1 LOW.
      *    DISPLAY IN-BILGI29   LINE 9  POSITION 1 LOW.
      *    DISPLAY B-DIZ(1)     LINE 1  POSITION 11 LOW.
      *    DISPLAY B-DIZ(2)     LINE 2  POSITION 11 LOW.
      *    DISPLAY B-DIZ(3)     LINE 3  POSITION 11 LOW.
      *    DISPLAY B-DIZ(4)     LINE 4  POSITION 11 LOW.
      *    DISPLAY B-DIZ(5)     LINE 5  POSITION 11 LOW. 
      **   DISPLAY B-DIZ(6)     LINE 6  POSITION 11 LOW.
      *    DISPLAY B-DIZ(7)     LINE 7  POSITION 11 LOW.
      *    DISPLAY B-DIZ(8)     LINE 8  POSITION 11 LOW.
      *    DISPLAY B-DIZ(9)     LINE 9  POSITION 11 LOW.
      *    DISPLAY I-DIZI  LINE 16 POSITION 10 LOW REVERSE.
      *    ACCEPT  BB-DIZI LINE 17 POSITION 10 LOW UPDATE.
	   CLOSE BILGI.
	   DISPLAY " BAûLADI 4 .. " LINE 25 POSITION 10.
       Son3.
           IF BB-DIZI = I-DIZI               MOVE 0 TO DEMO
                  NEXT SENTENCE     ELSE     move 1 TO DEMO.
           MOVE 0 TO YO.

           OPEN I-O BASLIK.
           MOVE 1 TO BAS-KEY
           READ BASLIK RECORD KEY BAS-KEY
           MOVE 1 TO KL.
           WRITE BASLIK-KAY INVALID KEY REWRITE BASLIK-KAY.
       BB2.
           CLOSE BASLIK.

           OPEN OUTPUT ENDLESS.      CLOSE ENDLESS.

       RENK-21.
           OPEN INPUT BILGI.
           IF HA = "35"  GO B1.
           IF HA NOT = "00"
              DISPLAY HA LINE 24 POSITION 10 REVERSE BLINK
               "Hatasç.      BILGI.DAT Dosyasçnda Hata. "
                    LINE 24 POSITION 13 REVERSE BLINK
                 ACCEPT CEV LINE 25 POSITION 55          GO B1.
       B-OKU.
           READ BILGI NEXT AT END GO B1.
           GO B-OKU.
       B1.
           CLOSE BILGI.
           MOVE S-YIL2  TO T-YIL2
           MOVE S-YIL21 TO T-YIL21 .

      *    IF DEMO = 1  NEXT SENTENCE ELSE  GO H7.
      *    OPEN INPUT MACBASI.
           MOVE 1 TO MACBASI-NO AA MAC-NO.
      *    INITIALIZE MACBASI-NO
      *    START MACBASI KEY NOT LESS THAN MACBASI-KEY INVALID KEY
      *      ACCEPT MACBASI-KEY LINE 25 POSITION 1 UPDATE REVERSE
      *      GO MM1.
      *MM.
      *    READ MACBASI NEXT AT END  GO MM1.
      *    IF AA = 1  MOVE MACBASI-GUN TO M-GUN 
      *               MOVE MACBASI-AY  TO M-AY  
      *      DISPLAY M-AY  LINE 2 POSITION 1  REVERSE 
      *      ACCEPT M-GUN  LINE 3 POSITION 1 UPDATE REVERSE 
      *              MOVE 2 TO AA. 
      *    IF MAC-NO > 1  MOVE MACBASI-GUN TO M-GUN2
      *                   MOVE MACBASI-AY  TO M-AY2.
      *    GO MM.
      *MM1.
      *    CLOSE MACBASI.
      *    COMPUTE M-AY3  = M-AY2  - M-AY.
      *    COMPUTE M-GUN3 = M-GUN2 - M-GUN.
      *    DISPLAY M-AY2 LINE 4 POSITION 1  REVERSE 
      *           M-GUN2 LINE 5 POSITION 1  REVERSE 
      *    DISPLAY M-AY3 LINE 6 POSITION 1  REVERSE 
      *    ACCEPT M-GUN3 LINE 7 POSITION 1 UPDATE REVERSE.
      *    IF M-GUN3 > 1   AND  M-AY3 > 1  GO SON3.

       H7.
           OPEN INPUT MENU.
           IF HA NOT = "00" DISPLAY HA LINE 24 POSITION 10 REVERSE BLINK
               "Hatasç.      MENU.DAT Dosyasçnda Hata. "
               LINE 24 POSITION 13 REVERSE BLINK
                       ACCEPT CEV LINE 25 POSITION 55.
           IF HA = "35"   DISPLAY
             "  MENU.DAT Dosyasç YOK ... " LINE 25 POSITION 1 REVERSE
             ACCEPT CEV LINE 25 POSITION 78       close MENU   GO M7.

           IF HA = "9("          DISPLAY
               "MENU.DAT òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI"
                 LINE 23 POSITION 1 REVERSE BLINK
            "KOMUT SATIRINA Äçkçp 'BAKIM MENU.DAT' yaz <ENTER>'a Dokun"
               LINE 24 POSITION 1 REVERSE
             ACCEPT CEV LINE 25 POSITION 78   CLOSE MENU     GO SON.
       M6.
           READ MENU NEXT AT END CLOSE MENU GO M7.
           GO M6.
       M7.
           CLOSE MENU.
       MAVI-ZEMIN.
           MOVE SPACES TO CONTROL-VALUE.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY " " LINE 1 POSITION 1 CONTROL CONTROL-VALUE ERASE.

       A1.
           DISPLAY
            "                     " LINE 8  POSITION 30 REVERSE 
            "                     " LINE 9  POSITION 30 REVERSE
            "      Fut Hesap      " LINE 10 POSITION 30 REVERSE 
                 CONTROL CONtROL-VALUE
            "                     " LINE 11 POSITION 30 REVERSE
            "         3.0         " LINE 12 POSITION 30 REVERSE
                 CONTROL CONTROL-VALUE
            "                     " LINE 13 POSITION 30 REVERSE
            "                     " LINE 14 POSITION 30 REVERSE
                 CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      **   SET INTENSITY-HIGH TO TRUE
           DISPLAY "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤" LINE 15 POSITION 31 
                  REVERSE LOW  CONTROL CONTROL-VALUE
            "≤" LINE 9  POSITION 51 REVERSE LOW CONTROL CONTROL-VALUE
            "≤" LINE 10 POSITION 51 REVERSE LOW CONTROL CONTROL-VALUE
            "≤" LINE 11 POSITION 51 REVERSE LOW CONTROL CONTROL-VALUE
            "≤" LINE 12 POSITION 51 REVERSE LOW CONTROL CONTROL-VALUE
            "≤" LINE 13 POSITION 51 REVERSE LOW CONTROL CONTROL-VALUE
            "≤" LINE 14 POSITION 51 REVERSE LOW CONTROL CONTROL-VALUE 
            " www.BilgiYAZILIM.com.tr " LINE 20 POSITION 3 low
               CONTROL CONTROL-VALUE
            " www.BilgiYAZILIM.com "    LINE 20 POSITION 57 low
               CONTROL CONTROL-VALUE
            "                       "   LINE 16 POSITION 30 LOW
               CONTROL CONTROL-VALUE.

       A2.
           DISPLAY 
            "                                                
      -"                     " LINE 1 POSITION 1 REVERSE
             BASLIK3 LINE 2 POSITION 2 REVERSE
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR
           DISPLAY " " LINE 2 POSITION 1 REVERSE
            "BilgiYAZILIM 1999-2003
      -"           " LINE 23 POSITION 1  REVERSE CONTROL CONTROL-VALUE
            "                   Tel: 0312-230 23 32, Fax: 231 24 53 "
                     LINE 23 POSITION 26 REVERSE CONTROL CONTROL-VALUE
            "                          C.Tel: 0522 215-21 00, 0533 764-5
      -"0 77, 0542 214-05 38 "
            LINE 24 POSITION 1 REVERSE CONTROL CONTROL-VALUE

           MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
           DISPLAY  
           "€€€€€€€≤≤≤≤≤≤≤≤±±±±±±±∞∞∞∞∞∞                        ∞∞∞∞∞∞∞±
      -"±±±±±±≤≤≤≤≤≤≤€€€€€€€" LINE 3 POSITION 1 CONTROL CONTROL-VALUE.
           DISPLAY
            "Futbol KulÅp Muhasebesi "    LINE 17 POSITION 30 low
               CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME(2) TO BACKGROUND-COLOR
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR
           DISPLAY "                                   Fut Hesap 3.0 "
                LINE 2 POSITION 32 REVERSE   CONTROL CONTROL-VALUE
           MOVE 0 TO SAY.
******************
       ACIK.
           OPEN INPUT BASLIK.
           IF HA = "35" CLOSE BASLIK OPEN OUTPUT BASLIK 
                        CLOSE BASLIK OPEN I-O    BASLIK   GO SYAZ.
           GO SYAZ2.
       SYAZ.
           MOVE " " TO SHX          MOVE 1 TO BAS-KEY
           WRITE BASLIK-KAY INVALID KEY  CLOSE BASLIK  GO SON.
           CLOSE BASLIK.

           GO SIFRE1.
       SYAZ2.
           READ BASLIK NEXT AT END CLOSE BASLIK GO SIFRE1.
           CLOSE BASLIK.

       IM5A.
           MOVE 1 TO K.
      *     IF OZ-KOD = "E" OR "e"  NEXT SENTENCE  ELSE  GO AL1.
      *     PERFORM AL1 THRU CIZ2.
       SIFRE1.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR
           DISPLAY "ûifre :" LINE  25 POSITION 68  CONTROL
              CONTROL-VALUE
           ACCEPT SIF LINE  25 POSITION 76
             OFF NO BEEP REVERSE ON EXCEPTION YO  GO SIFRE1.
           IF SIF = "MR" OR "mr"   MOVE 1 TO K   GO AL1.
           ADD 1 TO SAY  GO IM2.
       IM2.
******************
           GO IM3 IM4 IM5 IM5A DEPENDING SAY.
           GO SIFRE1.
       IM3.
           DISPLAY SPACE SIZE 25 LINE 25 POSITION 25
            "HATALI ûòFRE TEKRAR DENE 1" LINE 25 POSITION 25 BLINK LOW.
           GO SIFRE1.
       IM4.
           DISPLAY SPACE SIZE 25 LINE 25 POSITION 25
            "HATALI ûòFRE TEKRAR DENE 2" LINE 25 POSITION 25 BLINK LOW.
           GO SIFRE1.
       IM5.
           DISPLAY SPACE SIZE 25 LINE 25 POSITION 25
             " LÅtfen ûifreyi ôßreniniz. DEMO Program áalçüacak.  "
            LINE 25 POSITION 15 BLINK LOW ACCEPT CEV LINE 25 POSITION 78
           go son.
     
       AL1.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
      *----------------------------------------------------------------
           DISPLAY " " LINE 2 POSITION 1 ERASE   CONTROL CONTROL-VALUE
              "                                       Fut Hesap "
                       LINE 2 POSITION 32 REVERSE CONTROL CONTROL-VALUE
            "                                                
      -"                      "
                      LINE 1 POSITION 1 REVERSE CONTROL CONTROL-VALUE
              BASLIK1 LINE 2 POSITION 2 REVERSE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
       CIZ2.
           MOVE SPACES TO CONTROL-VALUE.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(8) TO BACKGROUND-COLOR.
           DISPLAY
            " Muhasebe Fiüleri        " LINE 7 POSITION 28
               CONTROL CONTROL-VALUE
            " Muhasebe Defterleri     " LINE 8  POSITION 28
               CONTROL CONTROL-VALUE
            " Hesap Planç             " LINE 9  POSITION 28
               CONTROL CONTROL-VALUE
            " Mizan - Bilanáo         " LINE 10 POSITION 28
               CONTROL CONTROL-VALUE
            " Dernek Defter ve Bilanáo" LINE 11 POSITION 28
               CONTROL CONTROL-VALUE
            " Genel Bilgiler          " LINE 12 POSITION 28
               CONTROL CONTROL-VALUE
            " Puantaj-Sicil           " LINE 13 POSITION 28
               CONTROL CONTROL-VALUE
            " Maaü DîkÅm              " LINE 14 POSITION 28
               CONTROL CONTROL-VALUE
            " SSK òülemleri           " LINE 15 POSITION 28
                CONTROL CONTROL-VALUE
            " Listeler                " LINE 16 POSITION 28
                CONTROL CONTROL-VALUE
            " Banka Disketi           " LINE 17 POSITION 28
               CONTROL CONTROL-VALUE
            " Vergi òade              " LINE 18 POSITION 28
               CONTROL CONTROL-VALUE
            " Gider Pusulasç          " LINE 19 POSITION 28
               CONTROL CONTROL-VALUE
            " Matrah-Kesinti DÅzeltme " LINE 20 POSITION 28
               CONTROL CONTROL-VALUE
            " öye Aidat Takip         " LINE 21 POSITION 28
                CONTROL CONTROL-VALUE
            " Avans Takip             " LINE 22 POSITION 28
                CONTROL CONTROL-VALUE
            " Yedekleme               " LINE 23 POSITION 28
               CONTROL CONTROL-VALUE
            " Äçkçü                   " LINE 24 POSITION 28
               CONTROL CONTROL-VALUE.
           IF DEMO = 1 DISPLAY "  DEMO PROGRAM  "
                         LINE 4 POSITION 32 REVERSE.
       CU.
       K.
           MOVE 18 TO SON SONZ.
           COMPUTE SON-1 = SON  - 1. COMPUTE SONZ-1 = SONZ - 1.
           PERFORM EKRAN.            PERFORM E.
       Z.
           IF YO = 53  MOVE 0 TO YO  GO C.
           IF YO = 52  MOVE 0 TO YO  GO D.
           IF YO = 27  MOVE 0 TO YO  GO SON.
      *    IF YO = 30  MOVE 0 TO YO  GO D.
       Z1.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF K = 1 DISPLAY 
            " Tediye-Tahsil-Mahsup-Aáçlçü-Kapançü Fiüleri. Hazçrlama, DÅ
      -"zeltme             " LINE 25 POSITION 1 LOW.
           IF K = 2 DISPLAY 
            " BÅyÅk(Kebir), Muavin(Yardçmcç), Kasa, Yevmiye Defter DîkÅm
      -"leri.              " LINE 25 POSITION 1 LOW.
           IF K = 3 DISPLAY
           "Hesap Planç Giriü-DÅzeltme.
      -"                    " LINE 25 POSITION 1 LOW.
           IF K = 4 DISPLAY
           "Mizan, Bilanáo 
      -"                    " LINE 25 POSITION 1 LOW.
           IF K = 5 DISPLAY
            " Fiü Giriüleri, Gelir-Gider(òületme), Vezne defter ve Bilan
      -"áo dîkÅmÅ           "   LINE 25 POSITION 1 LOW.
           IF K = 6 DISPLAY
            " Genel Bilgiler
      -"                    "     LINE 25 POSITION 1 LOW.
           IF K = 7 DISPLAY
            " Bilgileri Disket ve Diske Yedekleme.
      -"                    " LINE 25 POSITION 1 LOW.
           IF K = 8 DISPLAY
            " Programdan Äçkçü.
      -"                    " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = K + 6.
       Z2.
           ACCEPT AL LINE 24 POSITION 79 TAB OFF NO BEEP
                  ON EXCEPTION YO  GO AAA.
           MOVE 1 TO KK.
       AAA.
           IF YO = 53  GO C.
           IF YO = 52  GO D.
           IF YO = 13  GO B.
	   IF YO = 24  MOVE 0 TO YO  GO BASLIK-1.
	   IF YO = 15  MOVE 55 TO K  MOVE 0 TO YO  GO KUR-1.
           IF YO = 27  MOVE 0 TO YO  GO SON.
      *    IF YO = 27
      *       MOVE COLOR-NAME(6) TO FOREGROUND-COLOR
      *       MOVE COLOR-NAME(8) TO BACKGROUND-COLOR
      *       DISPLAY SEC(K) LINE K1 POSITION 28  CONTROL CONTROL-VALUE
      *       MOVE 7 TO K           COMPUTE K1 = K + 7
      *       MOVE COLOR-NAME(4) TO FOREGROUND-COLOR
      *       MOVE COLOR-NAME(7) TO BACKGROUND-COLOR
      *       DISPLAY SEC(K) LINE K1 POSITION 28 REVERSE 
      *             CONTROL CONTROL-VALUE  GO Z1.
           IF K  = 20 GO SON.
       C.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(8) TO BACKGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 28  CONTROL CONTROL-VALUE.
           IF K > SON-1   MOVE 1 TO K     PERFORM E       ELSE
                          ADD  1 TO K     PERFORM E.
           GO Z1.
       D.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(8) TO BACKGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 28 CONTROL CONTROL-VALUE.
           IF K < 2  MOVE SON TO K                PERFORM E
              ELSE   SUBTRACT 1 FROM K            PERFORM E.
           GO Z1.
       B.
           IF K = 1   GO FIS.
           IF K = 2   GO DEFTER.
           IF K = 3   GO HESPLAN.
           IF K = 4   GO MIZAN.
           IF K = 5   GO ISLETME.
           IF K = 6   GO GENEL.
           IF K = 7   GO PERS.
           IF K = 8   GO DOKUM.
           IF K = 9   GO SSK.
           IF K = 10  GO LISTELER.
           IF K = 11  GO B-DISKET.

           IF K = 12  GO VER-IADE.
           IF K = 13  GO PUSULA.
           IF K = 14  GO HATA.
           IF K = 15  GO AIDAT.
           IF K = 16  GO AVANS.
           IF K = 17  GO YEDEK.

           IF K = 18  GO SON.
	   IF K = 55  GO KUR-1.
       E.
           COMPUTE K1 = K + 6.
      *    MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 28 REVERSE
                    CONTROL CONTROL-VALUE
            " www.BilgiYAZILIM.com " LINE 18 POSITION 2 REVERSE
            "   0312 230 23 32     " LINE 19 POSITION 2 REVERSE
            "   0312 231 24 53 Fax " LINE 20 POSITION 2 REVERSE
            "   0522 215 21 00     " LINE 21 POSITION 2 REVERSE
            "   0533 764 50 77     " LINE 22 POSITION 2 REVERSE
            "   0542 214 05 38     " LINE 23 POSITION 2 REVERSE.

       EKRAN.
           MOVE " Muhasebe Fiüleri        " TO SEC(1).
           MOVE " Muhasebe Defterleri     " TO SEC(2).
           MOVE " Hesap Planç             " TO SEC(3).
           MOVE " Mizan - Bilanáo         " TO SEC(4).
           MOVE " Dernek Defter ve Bilanáo" TO SEC(5).
           MOVE " Genel Bilgiler          " TO SEC(6).
           MOVE " Puantaj-Sicil           " TO SEC(7).
           MOVE " Maaü DîkÅm              " TO SEC(8).
           MOVE " SSK òülemleri           " TO SEC(9).
           MOVE " Listeler                " TO SEC(10).
           MOVE " Banka Disketi           " TO SEC(11).

           MOVE " Vergi òade              " TO SEC(12).
           MOVE " Gider Pusulasç          " TO SEC(13).
           MOVE " Matrah-Kesinti DÅzeltme " TO SEC(14).
           MOVE " öye Aidat Takip         " TO SEC(15).
           MOVE " Avans Takip             " TO SEC(16).
           MOVE " Yedekleme               " TO SEC(17).
           MOVE " Äçkçü                   " TO SEC(18).
       HESPLAN.
           CALL "HESPLAN".    CANCEL "HESPLAN".           GO AL1.

       PERS.
           CALL "PERS"  USING  DEMO CIN.  CANCEL "PERS".  MOVE 1 TO K.
           GO AL1.
       VER-IADE.
           CALL "IADE"    CANCEL "IADE".           GO AL1.
       AVANS.
           CALL "AVANS".  CANCEL "AVANS".     GO AL1.


      *          Fòû GòRòû              
 
       FIS.
      *     DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE  9 POSITION 51 LOW 
      *               CIZ LINE  9 POSITION 52 LOW
      *            SAGUST LINE  9 POSITION 67 LOW 
      *            SAGALT LINE 15 POSITION 67 LOW 
      *            SOLALT LINE 15 POSITION 51 LOW 
      *               CIZ LINE 15 POSITION 52 LOW.
      *    PERFORM CIZM VARYING SAT FROM 10 BY 1 UNTIL SAT = 15.
      *    GO MAAS.
       CIZM.
      *    DISPLAY GRF5A LINE SAT POSITION 51 LOW
      *            GRF5A LINE SAT POSITION 67 LOW.
       MAAS.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY " Mahsup  " LINE  7 POSITION 53  CONTROL
              CONTROL-VALUE
                   " Tediye  " LINE 8  POSITION 53  CONTROL
              CONTROL-VALUE
                   " Tahsil  " LINE 9  POSITION 53  CONTROL
              CONTROL-VALUE
                   " Aáçlçü  " LINE 10 POSITION 53  CONTROL
              CONTROL-VALUE
                   " Kapançü " LINE 11 POSITION 53  CONTROL
              CONTROL-VALUE.
       CUM.
       KM.
           PERFORM EKRANM.           PERFORM EM.
       ZM.
           IF YO = 53 MOVE 0 TO YO GO CM.
           IF YO = 52 MOVE 0 TO YO GO DM.
      *    IF YO = 30 MOVE 0 TO YO GO D.
       Z1M.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY "Mahsup fiüi hazçrlama, Yazdçrma, DÅzeltme 
      -"                "    LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY "Tediye fiüi hazçrlama, Yazdçrma, DÅzeltme"
               LINE 25 POSITION 1 LOW.
           IF KK = 3 DISPLAY "Tahsil fiüi hazçrlama, Yazdçrma, DÅzeltme"
               LINE 25 POSITION 1 LOW.
           IF KK = 4 DISPLAY "Aáçlçü fiüi hazçrlama, Yazdçrma, DÅzeltme"
               LINE 25 POSITION 1 LOW.
           IF KK = 5 DISPLAY
             "Kapançü fiüi hazçrlama, Yazdçrma, DÅzeltme 
      -"                "    LINE 25 POSITION 1 LOW.
           IF KK = 6 DISPLAY
             "  
      -"                "    LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 6.
       Z2M.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO AM.
       AM.
           IF YO = 53  GO CM.
           IF YO = 52  GO DM.
           IF YO = 13  GO BM.
           IF YO = 27  MOVE 0 TO YO      GO SIL.
           IF K  = 20  GO SON.
       CM.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECB(KK) LINE K1 POSITION 53  CONTROL 
               CONTROL-VALUE
           IF KK > 4  MOVE 1 TO KK                  PERFORM EM
                          ELSE
                      ADD 1  TO KK                  PERFORM EM.
           GO Z1M.
       DM.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECB(KK) LINE K1 POSITION 53  CONTROL 
               CONTROL-VALUE
           IF KK < 2 MOVE 5 TO KK                  PERFORM EM
                      ELSE
                    SUBTRACT 1 FROM KK             PERFORM EM.
           GO Z1M.
       BM.
           IF KK = 1 GO MAHSUP.
           IF KK = 2 GO TEDIYE.
           IF KK = 3 GO TAHSIL.
           IF KK = 4 GO ACIL.
           IF KK = 5 GO KAPA.
           IF KK = 6 GO MAA.
       EM.
           COMPUTE K1 = KK + 6.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECB(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
       EKRANM.
           MOVE " Mahsup  " TO SECB(1).
           MOVE " Tediye  " TO SECB(2).
           MOVE " Tahsil  " TO SECB(3).
           MOVE " Aáçlçü  " TO SECB(4).
           MOVE " Kapançü " TO SECB(5).
       MAHSUP.
           MOVE 2 TO FF-CINS.
           CALL "FIS" USING FF-CINS DEMO.     CANCEL "FIS".
           PERFORM AL1 THRU K.           GO FIS.
       TEDIYE.
           MOVE 3 TO FF-CINS.
           CALL "FIS"  USING FF-CINS DEMO.    CANCEL "FIS".
           PERFORM AL1 THRU K.           GO FIS.
       TAHSIL.
           MOVE 4 TO FF-CINS.
           CALL "FIS"  USING FF-CINS DEMO.    CANCEL "FIS".
           PERFORM AL1 THRU K.           GO FIS.
       ACIL.
           MOVE 1 TO FF-CINS.
           CALL "FIS"  USING FF-CINS DEMO.      CANCEL "FIS".
           PERFORM AL1 THRU K.           GO FIS.
       KAPA.
           MOVE 5 TO FF-CINS.
           CALL "FIS" USING FF-CINS DEMO.      CANCEL "FIS".
           PERFORM AL1 THRU K.           GO FIS.
       MAA.
      *     IF DEMO = 1    MOVE 2 TO K
      *        PERFORM AL1 THRU K      MOVE 1 TO KK        GO FIS.
           CALL "MAA" .      CANCEL "MAA".
           PERFORM AL1 THRU K.
           GO FIS.
      *
      *           LòSTELER - D ô K ö M L E R
      * 
       DEFTER.
           MOVE 13 TO SON SONZ.
           COMPUTE SON-1  = SON + 1. COMPUTE SONZ-1 = SONZ - 1.
      *    DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
      *    MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE 9     POSITION 53 LOW
      *              CIZ3 LINE 9     POSITION 54 LOW
      *            SAGUST LINE 9     POSITION 74 LOW 
      *              CIZ3 LINE SON-1 POSITION 54 LOW 
      *            SAGALT LINE SON-1 POSITION 74 LOW 
      *            SOLALT LINE SON-1 POSITION 53 LOW.
      *    PERFORM CIZA VARYING SAT FROM 10 BY 1 UNTIL SAT = SON-1.
      **   GO AYLIK.
      *CIZA.
      *    DISPLAY GRF5A LINE SAT POSITION 53 LOW
      *            GRF5A LINE SAT POSITION 74 LOW.
       AYLIK4.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY
            " Kasa                " LINE 8  POSITION 53
               CONTROL CONTROL-VALUE
            " Yevmiye             " LINE 9  POSITION 53
               CONTROL CONTROL-VALUE
            " Yardçmcç(Muavin)    " LINE 10 POSITION 53
               CONTROL CONTROL-VALUE
            " BÅyÅk Defter(Kebir) " LINE 11 POSITION 53
               CONTROL CONTROL-VALUE.
       CUMA4.
      *     MOVE 1 TO KK.
       KMA4.
           PERFORM EKRANMA4.          PERFORM EMA4.
       Z1MA4.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY " Kasa Defteri DîkÅmÅ.                   
      -"          "  LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY " Yevmiye Defteri DîkÅmÅ.                   
      -"          "  LINE 25 POSITION 1 LOW.
           IF KK = 3    DISPLAY
              " Yardçmcç(Muavin) Defter DîkÅmÅ.                     
      -"           " LINE 25 POSITION 1 LOW.
           IF KK = 4    DISPLAY
               " BÅyÅk(Kebir) Defteri DîkÅmÅ.                     
      -"           " LINE 25 POSITION 1 LOW.
           IF KK = 5    DISPLAY
            "
      -"           " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 7.
       Z2MA4.
           ACCEPT AL LINE 24 POSITION 80 OFF NO BEEP ON EXCEPTION YO
             GO AMA4.
       AMA4.
           IF YO = 53 GO CMA4.
           IF YO = 52 GO DMA4.
           IF YO = 13 GO BMA4.
           IF YO = 27  MOVE 0 TO YO  GO SIL.
           IF KK = 22 GO SON.
       CMA4.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK > 3   MOVE 1 TO KK     PERFORM EMA4
                 ELSE  ADD 1 TO KK      PERFORM EMA4.
           GO Z1MA4.
       DMA4.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK < 2   MOVE 4 TO KK          PERFORM EMA4
                 ELSE  SUBTRACT 1 FROM KK    PERFORM EMA4.
           GO Z1MA4.
       BMA4.
           IF KK = 1  GO KASA.
           IF KK = 2  GO YEVMIYE.
           IF KK = 3  GO YARDIMCI.
           IF KK = 4  GO ESAS.
       EMA4.
           COMPUTE K1 = KK + 7.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 53 REVERSE CONTROL
                   CONTROL-VALUE.
       EKRANMA4.
           move " Kasa                " TO SECZ(1).
           move " Yevmiye             " TO SECZ(2).
           move " Yardçmcç(Muavin)    " TO SECZ(3).
           move " BÅyÅk Defter(Kebir) " TO SECZ(4).
       KASA.
           CALL   "KASA".         CANCEL "KASA".
           PERFORM AL1 THRU K.    GO DEFTER.
       YEVMIYE.
           CALL   "YEVMIYE".      CANCEL "YEVMIYE".
           PERFORM AL1 THRU K.    GO DEFTER.
       YARDIMCI.
           CALL   "YARDIMCI".     CANCEL "YARDIMCI".
           PERFORM AL1 THRU K.    GO DEFTER.
       ESAS.
           CALL   "KEBIR".        CANCEL "KEBIR".
           PERFORM AL1 THRU K.    GO DEFTER.
      *
      *          òûLETME DòSKETò              
      *
       ISLETME.
      *    DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           move 10 TO BAS  MOVE 24 TO ALT.
       DEFGOST.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
	   DISPLAY
	    " Gelir Fiüi          " LINE 11 POSITION 53 CONTROL
               CONTROL-VALUE
	    " Gider Fiüi          " LINE 12 POSITION 53 CONTROL
               CONTROL-VALUE
	    " Gelir-Gider Defteri " LINE 13 POSITION 53 CONTROL
               CONTROL-VALUE
	    " Vezne Defteri       " LINE 14 POSITION 53 CONTROL
               CONTROL-VALUE
	    " Bilanáo             " LINE 15 POSITION 53 CONTROL
               CONTROL-VALUE
	    " òülem Kod Tançm     " LINE 16 POSITION 53 CONTROL
               CONTROL-VALUE.

       DEFG-KMA.
	   PERFORM DEFG-EKRAN.    PERFORM DEFG-EMA.
       DEFG-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
 	   IF KK = 1 DISPLAY
	    "  Gelir Fiüi Hazçrlama .                                  
      -"             "   LINE 25 POSITION 1 LOW.
 	   IF KK = 2 DISPLAY
	    "  Gider Fiüi Hazçrlama .                                  "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY
            "  Gelir-Gider(òületme) Defteri DîkÅm .                    "
               LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY
            "  Vezne Defteri DîkÅm .
      -"             "   LINE 25 POSITION 1 LOW.
	   IF KK = 5 DISPLAY
            " Bilanáo DîkÅm .                                         "
               LINE 25 POSITION 1 LOW.
	   IF KK = 6 DISPLAY
            " òülem(Hesap) Kod Tançmlama .                                   
      -"             "   LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       DEFG-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO DEFG-AMA.
       DEFG-AMA.
           IF YO = 53 GO DEFG-CMA.
           IF YO = 52 GO DEFG-DMA.
	   IF YO = 10 GO DEFG-CMA.
	   IF YO = 14 GO DEFG-DMA.
	   IF YO = 13 GO DEFG-BMA.
	   IF YO = 27 MOVE 0 TO YO  GO SIL-G.
	   IF KK = 22 GO SON.
       DEFG-CMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECN(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK > 5  MOVE 1 TO KK           PERFORM DEFG-EMA
              ELSE    ADD 1 TO KK            PERFORM DEFG-EMA.
           GO DEFG-Z1MA.
       DEFG-DMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECN(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 6 TO KK            PERFORM DEFG-EMA
	      ELSE   SUBTRACT 1 FROM KK      PERFORM DEFG-EMA.
	   GO DEFG-Z1MA.
       DEFG-BMA.
	   IF KK = 1 GO DEFB-DISK.
	   IF KK = 2 GO DEFESKI-IS.
	   IF KK = 3 GO DEFEK-B-DISK.
	   IF KK = 4 GO VEZNE.
	   IF KK = 5 GO IBILANCO.
	   IF KK = 6 GO DEFVAKIF-DISK.
       DEFG-EMA.
	   COMPUTE K1 = KK + BAS.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
	   DISPLAY SECN(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.

      *    COMPUTE K1 = KK + 20.
      *    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
      *    DISPLAY SECA(KK) LINE K1 POSITION 63 REVERSE 
      *           CONTROL CONTROL-VALUE.

       DEFG-EKRAN.
	   move " Gelir Fiüi          "  TO SECN(1).
	   move " Gider Fiüi          "  TO SECN(2).
	   move " Gelir-Gider Defteri "  TO SECN(3).
	   move " Vezne Defteri       "  TO SECN(4).
	   move " Bilanáo             "  TO SECN(5).
	   move " òülem Kod Tançm     "  TO SECN(6).
       DEFB-DISK.
	   MOVE 1 TO FF-CINS.
	   CALL "GELIR" USING FF-CINS DEMO      CANCEL "GELIR".
	   PERFORM AL1 THRU K.                  GO ISLETME.
       DEFESKI-IS.
	   MOVE 2 TO FF-CINS.
	   CALL "GELIR" USING FF-CINS DEMO      CANCEL "GELIR".
	   PERFORM AL1 THRU K.                  GO ISLETME.

       DEFEK-B-DISK.
	   CALL "DEF-ISL".         CANCEL "DEF-ISL".
	   PERFORM AL1 THRU K.	   GO ISLETME.
       VEZNE.
	   CALL "VEZNE".         CANCEL "VEZNE".
	   PERFORM AL1 THRU K.   GO ISLETME.
       IBILANCO.
	   CALL "IBILANCO".         CANCEL "IBILANCO".
	   PERFORM AL1 THRU K.      GO ISLETME.
       DEFVAKIF-DISK.
	   CALL "HES-NO".          CANCEL "HES-NO".
	   PERFORM AL1 THRU K.     GO ISLETME.


      *          M A A û    D ô K ö M ö
 
       DOKUM.
      *     DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE  7 POSITION 51  CONTROL CONTROL-VALUE
      *             CIZ21 LINE  7 POSITION 52  CONTROL CONTROL-VALUE
      *            SAGUST LINE  7 POSITION 73  CONTROL CONTROL-VALUE
      *            SAGALT LINE 15 POSITION 73  CONTROL CONTROL-VALUE
      *            SOLALT LINE 15 POSITION 51  CONTROL CONTROL-VALUE
      *            CIZ21  LINE 15 POSITION 52  CONTROL CONTROL-VALUE.
      *    PERFORM CIZM5 VARYING SAT FROM 8 BY 1 UNTIL SAT = 15.
      *    GO MAAS5.
      *CIZM5.
      *    DISPLAY GRF5A LINE SAT POSITION 51  CONTROL CONTROL-VALUE
      *            GRF5A LINE SAT POSITION 73  CONTROL CONTROL-VALUE.
       MAAS5.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
      *    MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY
             " Ekran               " LINE 14 POSITION 53 CONTROL
                CONTROL-VALUE
             " Yazçcç Dar Kaßçt-A4 " LINE 15 POSITION 53 CONTROL
                CONTROL-VALUE
             " Yazçcç Geniü Kaßçt  " LINE 16 POSITION 53 CONTROL
                CONTROL-VALUE
             " Yazçcç HizmetErbabç " LINE 17 POSITION 53 CONTROL
                CONTROL-VALUE
             " Bordro Neti         " LINE 18 POSITION 53 CONTROL
                CONTROL-VALUE
             " Hizmet Bordro       " LINE 19 POSITION 53 CONTROL
                CONTROL-VALUE
             " ôzel Bordro         " LINE 20 POSITION 53 CONTROL
                CONTROL-VALUE.
       KM5.
           PERFORM EKRANM5.           PERFORM EM5.
       ZM5.
           IF YO = 53  MOVE 0 TO YO  GO CM5.
           IF YO = 52  MOVE 0 TO YO  GO DM5.
       Z1M5.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY " Maaü Ekran DîkÅmÅ.                      "
               LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY " Dar Kaßçda(A4) Maaü DîkÅmÅ.             "
               LINE 25 POSITION 1 LOW.
           IF KK = 3 DISPLAY " Geniü Kaßçda(11x13 inch) Maaü DîkÅmÅ.   "
               LINE 25 POSITION 1 LOW.
           IF KK = 5 DISPLAY " Dar Kaßçda(A4) Net Maaü DîkÅmÅ.         "
               LINE 25 POSITION 1 LOW.
           IF KK = 4 DISPLAY
             " Hizmet Erbabç Formunda Maaü DîkÅmÅ.              "
               LINE 25 POSITION 1 LOW.
           IF KK = 6 DISPLAY
             " Hizmet Karüçlçßç, Gider Pusulasç ile yapçlan ôdemeler Bor
      -"drosu(Ek ôdeme) " LINE 25 POSITION 1 LOW.
           IF KK = 7 DISPLAY
             " ôzel Bordro Hazçrlama. 
      -"                " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 13.
       Z2M5.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO AM5.
       AM5.
           IF YO = 53  GO CM5.
           IF YO = 52  GO DM5.
           IF YO = 13  GO BM5.
           IF YO = 27  MOVE 0 TO YO   GO SIL.
           IF K  = 20  GO SON.
       CM5.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 53  CONTROL 
               CONTROL-VALUE
           IF KK > 6   MOVE 1 TO KK     PERFORM EM5
               ELSE    ADD  1 TO KK     PERFORM EM5.
           GO Z1M5.
       DM5.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 53  CONTROL 
               CONTROL-VALUE
           IF KK < 2 MOVE 7 TO KK        PERFORM EM5
               ELSE  SUBTRACT 1 FROM KK  PERFORM EM5.
           GO Z1M5.
       BM5.
           IF KK = 1 GO BIM3.
           IF KK = 2 GO YAZI.
           IF KK = 3 GO YAZI3.
           IF KK = 4 GO ERBAB.
           IF KK = 5 GO YAZI2.
           IF KK = 6 GO EK-ODE.
           IF KK = 7 GO MAA5.
       EM5.
           COMPUTE K1 = KK + 13.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
       EKRANM5.
           MOVE " Ekran              " TO SECZ(1).
           MOVE " Yazçcç Dar Kaßçt-A4" TO SECZ(2).
           MOVE " Yazçcç Geniü Kaßçt " TO SECZ(3).
           MOVE " Yazçcç HizmetErbabç" TO SECZ(4).
           MOVE " Bordro Neti        " TO SECZ(5).
           MOVE " Hizmet Bordro      " TO SECZ(6).
           MOVE " ôzel Bordro        " TO SECZ(7).
       BIM3.
           MOVE 1 TO CINS.
           CALL "MAAS" USING CINS DEMO.        CANCEL "MAAS".
           PERFORM AL1 THRU K.                 GO DOKUM.
       YAZI.
           MOVE 2 TO CINS.
           CALL "MAAS"  USING CINS  DEMO.      CANCEL "MAAS".
           PERFORM AL1 THRU K.                 GO DOKUM.
       ERBAB.
           MOVE 5 TO CINS.
           CALL "MAAS"  USING CINS  DEMO.      CANCEL "MAAS".
           PERFORM AL1 THRU K.                 GO DOKUM.
       YAZI3.
           MOVE 4 TO CINS.
           CALL "MAAS"  USING CINS  DEMO.      CANCEL "MAAS".
           PERFORM AL1 THRU K.                 GO DOKUM.
       YAZI2.
           MOVE 3 TO CINS.
           CALL "NET"  USING CINS .      CANCEL "NET".
           PERFORM AL1 THRU K.           GO DOKUM.
       EK-ODE.
      *     IF DEMO = 1    MOVE 2 TO K
      *        PERFORM AL1 THRU K        MOVE 1 TO KK     GO DOKUM.
           MOVE 4 TO CINS.
           CALL "HBORDRO" USING CINS DEMO.      CANCEL "HBORDRO".
           PERFORM AL1 THRU K.                  GO DOKUM.
       MAA5.
      *     IF DEMO = 1    MOVE 2 TO K
      *        PERFORM AL1 THRU K      MOVE 1 TO KK        GO DOKUM.
           CALL "OZ-BORD" .             CANCEL "OZ-BORD".
           PERFORM AL1 THRU K.          GO DOKUM.
       KUR-1.
           CALL "MU-KES"   CANCEL "MU-KES".
           MOVE 0 TO YO    GO AL1.
       BASLIK-1.
           CALL "SIF"      CANCEL "SIF".
           MOVE 0 TO YO    MOVE 1 TO K.    GO AL1.
      *
      *        GENEL BòLGòLER
      *
       GENEL.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " Genel Bilgiler         " LINE K1 POSITION 28
               REVERSE CONTROL CONTROL-VALUE.
      *    DISPLAY SEC(K) LINE K1 POSITION 28 REVERSE
      *        CONTROL CONTROL-VALUE
      *    MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE 8 POSITION 52 LOW 
      *      CIZG LINE 8  POSITION 53 LOW
      *    SAGUST LINE 8  POSITION 74 LOW
      *    SAGALT LINE 13 POSITION 74 LOW
      *    SOLALT LINE 13 POSITION 52 LOW
      *      CIZG LINE 13 POSITION 53 LOW.
      *    PERFORM GCIZ VARYING SAT FROM 9  BY 1 UNTIL SAT = 13.
      *    GO GGOST.
      *GCIZ.
      *    DISPLAY GRF5A LINE SAT POSITION 52 LOW
      *            GRF5A LINE SAT POSITION 74 LOW.
       GGOST.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY
            " Genel Deßiükenler" LINE 12 POSITION 53
                   CONTROL CONTROL-VALUE
            " Sabit Bilgiler   " LINE 13 POSITION 53
                   CONTROL CONTROL-VALUE
            " Gîrev Kodlarç    " LINE 14 POSITION 53  
                   CONTROL CONTROL-VALUE
            " Banka Bilgileri  " LINE 15 POSITION 53
                CONTROL CONTROL-VALUE.
       GKMA.
           PERFORM GEKRAN.           PERFORM GEMA.
       GZ1MA.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 2 DISPLAY 
           " Kurum Yîneticileri. Dißer Sabit Deßiükenler.
      -"               "      LINE 25 POSITION 1 LOW.
           IF KK = 1 DISPLAY 
           " Vergi, SSK Oran vs. Bilgileri, Äalçüçlan yçl, Sezon.
      -"               "  LINE 25 POSITION 1 LOW.
           IF KK = 3 DISPLAY 
           " Personel Gîrev Kodlarçnç tançmlama .
      -"                   "    LINE 25 POSITION 1 LOW.
           IF KK = 4 DISPLAY 
           " Banka Disketi iáin Kurum Bilgileri.                       "
             LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 11.
       GZ2MA.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO GAMA.
       GAMA.
           IF YO = 53 GO GCMA.
           IF YO = 52 GO GDMA.
      *    IF YO = 10 GO GCMA.
      *    IF YO = 14 GO GDMA.
           IF YO = 13 GO GBMA.
           IF YO = 27 MOVE 0 TO YO  GO SIL2.
           IF KK = 22 GO SON.
       GCMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SEC3(KK) LINE K1 POSITION 53  CONTROL CONTROL-VALUE.
           IF KK > 3 MOVE 1 TO KK           PERFORM GEMA
               ELSE  ADD  1 TO KK           PERFORM GEMA.
           GO GZ1MA.
       GDMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SEC3(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 4 TO KK                 PERFORM GEMA
              ELSE   SUBTRACT 1 FROM KK           PERFORM GEMA.
           GO GZ1MA.

       GBMA.
           IF KK = 1 GO GNAK1.
           IF KK = 2 GO GNAK2.
           IF KK = 3 GO P-GOREV.
           IF KK = 4 GO BANK-BIL.
       GEMA.
           COMPUTE K1 = KK + 11.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SEC3(KK) LINE K1 POSITION 53 REVERSE
                   CONTROL CONTROL-VALUE.
       GEKRAN.
           MOVE " Genel Deßiükenler" TO SEC3(1).
           MOVE " Sabit Bilgiler   " TO SEC3(2).
           MOVE " Gîrev Kodlarç    " TO SEC3(3).
           MOVE " Banka Bilgileri  " TO SEC3(4).

       GNAK1.
           CALL "BILGI".           CANCEL "BILGI".
           PERFORM AL1 THRU K.     GO GENEL.

       GNAK2.
           CALL "SABIT" .           CANCEL "SABIT".    
           PERFORM AL1 THRU K.      GO GENEL.
       P-GOREV.
           CALL "P-GOREV".         CANCEL "P-GOREV".
           PERFORM AL1 THRU K.     GO GENEL.

       BANK-BIL.
           CALL "IBANK".         CANCEL "IBANK".
           PERFORM AL1 THRU K.   GO GENEL.
******************

      *
      *          H A T A  D ö Z E L T M E
      *
       HATA.
      *    DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      *     DISPLAY SOLUST LINE 17 POSITION 52 LOW 
      *     CIZ1  LINE 17 POSITION 53 LOW SAGUST LINE 17 POSITION 69 LOW 
      *    SAGALT LINE 24 POSITION 69 LOW SOLALT LINE 24 POSITION 52 LOW 
      *      CIZ1 LINE 24 POSITION 53 LOW.
      *    PERFORM CIZA3 VARYING SAT FROM 18 BY 1 UNTIL SAT = 24.
      *    GO H-OZEL.
      *CIZA3.
      *    DISPLAY GRF5A LINE SAT POSITION 52 LOW
      *            GRF5A LINE SAT POSITION 69 LOW.
       H-OZEL.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY
           " Vergi Matrah " LINE 20 POSITION 53 CONTROL CONTROL-VALUE
           " SSK Kesinti  " LINE 21 POSITION 53 CONTROL CONTROL-VALUE
           " SSK Matrah   " LINE 22 POSITION 53 CONTROL CONTROL-VALUE.
       H-CUMA.
           PERFORM H-EKRAN.          PERFORM H-EMA.
       H-Z1MA.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY " Gelir Vergisi Matrahç dÅzeltme.  "
               LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY " SSK Kiüi ve Kurum Kesinti dÅzeltme.  "
               LINE 25 POSITION 1 LOW.
           IF KK = 3 DISPLAY " SSK Kiüi ve Kurum Matrah dÅzeltme.  "
               LINE 25 POSITION 1 LOW.
           IF KK = 4 DISPLAY "                                     "
               LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 19.
       H-Z2MA.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO H-AMA.
       H-AMA.
           IF YO = 53 GO H-CMA.
           IF YO = 52 GO H-DMA.
           IF YO = 13 GO H-BMA.
           IF YO = 27 MOVE 0 TO YO GO SIL-G.
           IF KK = 22 GO SON.
       H-CMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECB2(KK) LINE K1 POSITION 53 
                  CONTROL CONTROL-VALUE.
           IF KK > 2 MOVE 1 TO KK      PERFORM H-EMA
              ELSE   ADD 1 TO KK       PERFORM H-EMA.
           GO H-Z1MA.
       H-DMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECB2(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 3 TO KK                   PERFORM H-EMA
              ELSE   SUBTRACT 1 FROM KK             PERFORM H-EMA.
           GO H-Z1MA.
       H-BMA.
           IF KK = 1 GO H-TAS.
           IF KK = 2 GO H-EMEK.
           IF KK = 3 GO H-SSKMAT.
           IF KK = 4 GO PRIM.
           IF KK = 5 GO MAC.
           IF KK = 6 GO TRANS.
      *    IF KK = 4 GO ILKSAN.
       H-EMA.
           COMPUTE K1 = KK + 19.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECB2(KK) LINE K1 POSITION 53 REVERSE
                  CONTROL CONTROL-VALUE.
       H-EKRAN.
           MOVE " Vergi Matrah  " TO SECB2(1).
           MOVE " SSK Kesinti   " TO SECB2(2).
           MOVE " SSK Matrah    " TO SECB2(3).
      *    MOVE " Prim Bordro    " TO SECG(4).
      *    MOVE "MaáBaüç Bordro  " TO SECN(5).
      *    MOVE "AylçkTransferBrd" TO SECN(6).
      *    MOVE "        " TO SECN(4).
       H-TAS.
           CALL "DUZVERG".          CANCEL "DUZVERG".
           PERFORM AL1 THRU K.           GO HATA.
       H-EMEK.
           CALL "DUZSSK".          CANCEL "DUZSSK".
           PERFORM AL1 THRU K.           GO HATA.
       H-SSKMAT.
           CALL "H-SSKMAT".        CANCEL "H-SSKMAT".
           PERFORM AL1 THRU K.           GO HATA.
       MAC.
           IF DEMO = 1     MOVE 4 TO K     GO AL1.
           CALL "MAC".     CANCEL "MAC".   
           PERFORM AL1 THRU K.           GO HATA.

       PRIM.
           IF DEMO = 1    MOVE 4 TO K     GO AL1.
           CALL "PRIM".           CANCEL "PRIM".
           PERFORM AL1 THRU K.
           GO HATA.
       TRANS.
      *     IF DEMO = 1    MOVE 4 TO K     GO AL1.
           CALL "TRANS" USING K2.           CANCEL "TRANS".
           PERFORM AL1 THRU K.
           GO HATA.
      *
      *          MòZAN  -  BòLANÄO 
      *
       MIZAN.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY
            " Mizan   " LINE 10 POSITION 53 CONTROL CONTROL-VALUE
            " Bilanáo " LINE 11 POSITION 53 CONTROL CONTROL-VALUE.
       Y-KMA.
           PERFORM Y-EKRAN.          PERFORM Y-EMA.
       Y-Z1MA.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY
               " Mizan Ekran ve Yazçcç.                          "
                  LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY
               " Bilanáo Ekran ve Yazçcç.                        "
                  LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 9.
       Y-Z2MA.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO Y-AMA.
       Y-AMA.
           IF YO = 53 GO Y-CMA.
           IF YO = 52 GO Y-DMA.
           IF YO = 13 GO Y-BMA.
           IF YO = 27  MOVE 0 TO YO  GO SIL-G.
           IF KK = 22 GO SON.
       Y-CMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECB(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK > 1 MOVE 1 TO KK             PERFORM Y-EMA
              ELSE   ADD  1 TO KK             PERFORM Y-EMA.
           GO Y-Z1MA.
       Y-DMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECB(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK < 2  MOVE 2 TO KK            PERFORM Y-EMA
              ELSE    SUBTRACT 1 FROM KK      PERFORM Y-EMA.
           GO Y-Z1MA.
       Y-BMA.
           IF KK = 1  GO MIZAN1.
           IF KK = 2  GO BILANCO.
       Y-EMA.
           COMPUTE K1 = KK + 9.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECB(KK) LINE K1 POSITION 53 REVERSE
                  CONTROL CONTROL-VALUE.
       Y-EKRAN.
           move " Mizan   " TO SECB(1).
           move " Bilanáo " TO SECB(2).

       MIZAN1.
           MOVE K TO K2.
           CALL "MIZAN".           CANCEL "MIZAN".
           PERFORM AL1 THRU K.
           GO MIZAN.

       BILANCO.
           MOVE K TO K2.
           CALL "BILANCO".          CANCEL "BILANCO".
           PERFORM AL1 THRU K.
           GO MIZAN.


      *          KONTROL LòSTELERò

       SIL.   
           PERFORM SIL1 VARYING SAT FROM 7 BY 1 UNTIL SAT = 25.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           GO CIZ2.
       SIL1.
           DISPLAY "                            "
               LINE SAT POSITION 53 LOW.
       SIL-G.   
           PERFORM SIL11 VARYING SAT FROM 10 BY 1 UNTIL SAT = 25.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           GO CIZ2.
      *     GO K.
       SIL11.
           DISPLAY "                             " 
               LINE SAT POSITION 53 LOW.

       MENU-AL.
           DISPLAY
            "MenÅ1:"      LINE 14 POSITION 28 REVERSE 
            "MenÅ2:"      LINE 15 POSITION 28 REVERSE.
           MOVE 1 TO MENU-NO.
           OPEN INPUT MENU.
           IF HA = "35"  DISPLAY
                " MenÅ Dosya yok.  Programcçnçza Baüvurunuz. "
                LINE 25 POSITION 10 REVERSE BLINK
                ACCEPT CEV LINE 25 POSITION 55
                        CLOSE MENU OPEN OUTPUT MENU 
                        CLOSE MENU OPEN I-O    MENU
                close MENU GO M1.
           READ MENU RECORD KEY MENU-NO INVALID KEY
                CLOSE MENU      GO M1.
           CLOSE MENU.
       M1.
           ACCEPT MENU1 LINE 14 POSITION 35 NO BEEP UPDATE
             ON EXCEPTION YO GO K.
       M2.
           ACCEPT MENU2 LINE 15 POSITION 35 NO BEEP UPDATE
               ON EXCEPTION YO  GO M1.
           MOVE 1 TO MENU-NO.

           OPEN I-O MENU.
           WRITE MENU-KAYIT INVALID KEY REWRITE MENU-KAYIT.
           CLOSE MENU.
           GO AL1.
       SIL2.   
           PERFORM SIL3 VARYING SAT FROM 8 BY 1 UNTIL SAT = 19.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos
              CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           GO AL1.
       SIL3.
           DISPLAY "                             " 
                  LINE SAT POSITION 52 LOW.

      *          NöFUS VE ôZEL BòLGòLER
 
       NUFUS.
      *    DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY SOLUST LINE 14 POSITION 52 LOW CONTROL CONTROL-VALUE
               CIZ20 LINE 14 POSITION 53 LOW CONTROL CONTROL-VALUE
              SAGUST LINE 14 POSITION 73 LOW CONTROL CONTROL-VALUE
              SAGALT LINE 17 POSITION 73 LOW CONTROL CONTROL-VALUE
              SOLALT LINE 17 POSITION 52 LOW CONTROL CONTROL-VALUE
               CIZ20 LINE 17 POSITION 53 LOW CONTROL CONTROL-VALUE.
           PERFORM CIZN VARYING SAT FROM 15 BY 1 UNTIL SAT = 17.
           GO NMAAS.
       CIZN.
           DISPLAY GRF5A LINE SAT POSITION 52 LOW
                   GRF5A LINE SAT POSITION 73 LOW.
       NMAAS.
           DISPLAY
            "NÅfus-Kimlik Bilgi " LINE 15 POSITION 54 LOW CONTROL
              CONTROL-VALUE
            "ôzel Bilgi         " LINE 16 POSITION 54 LOW CONTROL 
              CONTROL-VALUE.
       NUF.
       NF.
           PERFORM EKRANN.           PERFORM EN.
       ZN.
           IF YO = 53 MOVE 0 TO YO GO FN.
           IF YO = 52 MOVE 0 TO YO GO DN.
      *    IF YO = 30 MOVE 0 TO YO GO D.
       Z1N.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY " NÅfus-Kimlik Bilgi.    "
                       LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY " ôzel Bilgi.            "
                       LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 14.
       Z2N.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO 
                  GO AN.
       AN.
           IF YO = 53 GO FN.
           IF YO = 52 GO DN.
           IF YO = 13 GO BN.
           IF YO = 27 MOVE 0 TO YO    GO SIL.
           IF K  = 20 GO SON.
       FN.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY SECO(KK) LINE K1 POSITION 54 LOW
                       CONTROL CONTROL-VALUE.
           IF KK > 1 MOVE 1 TO KK                   PERFORM EN
              ELSE
                     ADD 1 TO KK                    PERFORM EN.
           GO Z1N.
       DN.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY SECO(KK) LINE K1 POSITION 54 LOW
                           CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 2 TO KK                   PERFORM EN
              ELSE
                    SUBTRACT 1 FROM KK             PERFORM EN.
           GO Z1N.
       BN.
           IF KK = 1 GO N-EKRAN.
           IF KK = 2 GO N-YAZ.
       EN.
           COMPUTE K1 = KK + 14.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY SECO(KK) LINE K1 POSITION 54 REVERSE
                  CONTROL CONTROL-VALUE.
       EKRANN.
           MOVE "NÅfus-Kimlik Bilgi " TO SECO(1).
           MOVE "ôzel  Bilgi        " TO SECO(2).
       N-EKRAN.
      *     IF DEMO = 1    MOVE 4 TO K     GO AL1.
           CALL "NUFUS".        CANCEL "NUFUS".
           PERFORM AL1 THRU K.
           GO NUFUS.

       N-YAZ.
      *     IF DEMO = 1    MOVE 4 TO K     GO AL1.
      *    MOVE K TO K2.
           CALL "OZEL".       CANCEL "OZEL".
           PERFORM AL1 THRU K.
           GO NUFUS.
      *
      *             BANKA DòSKETò              
      *

       B-DISKET.
      *    DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           move 16 TO BAS  MOVE 22 TO ALT
	   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
      *              CIZ2 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
      *            SAGUST LINE BAS POSITION 64 CONTROL CONTROL-VALUE
      *            SAGALT LINE ALT POSITION 64 CONTROL CONTROL-VALUE
      *            SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
      *              CIZ2 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
      *   PERFORM CIZA12 VARYING SAT FROM 18 BY 1 UNTIL SAT = ALT.
	   GO GOST.
       CIZA12.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 64 CONTROL CONTROL-VALUE.
       GOST.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
	   DISPLAY
	    " òü Bankasç  " LINE 17 POSITION 53  CONTROL CONTROL-VALUE
	    " òü Bankasç2 " LINE 18 POSITION 53  CONTROL CONTROL-VALUE
	    " PamukBank   " LINE 19 POSITION 53  CONTROL CONTROL-VALUE
	    " VakçfBank   " LINE 20 POSITION 53  CONTROL CONTROL-VALUE.

       G-KMA.
	   PERFORM G-EKRAN.    PERFORM G-EMA.
       G-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
 	   IF KK = 1 DISPLAY
	    "  òü Bankasç iáin Banka Disketi   .                       "
	       LINE 25 POSITION 1 LOW.
 	   IF KK = 2 DISPLAY
	    "  Eski òü Bankasç iáin Banka Disketi   .                  "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY
            "  Emlak Bankasç iáin Disket   .                           "
               LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY
            "  Vakçflar Bankasç iáin Disket   .                        "
               LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       G-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO G-AMA.
       G-AMA.
           IF YO = 53 GO G-CMA.
           IF YO = 52 GO G-DMA.
	   IF YO = 10 GO G-CMA.
	   IF YO = 14 GO G-DMA.
	   IF YO = 13 GO G-BMA.
	   IF YO = 27  MOVE 0 TO YO  GO SIL-G.
	   IF KK = 22 GO SON.
       G-CMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
	   IF KK > 3 MOVE 1 TO KK           PERFORM G-EMA
	       ELSE  ADD 1 TO KK            PERFORM G-EMA.
	   GO G-Z1MA.
       G-DMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 4 TO KK	     PERFORM G-EMA
	      ELSE   SUBTRACT 1 FROM KK      PERFORM G-EMA.
	   GO G-Z1MA.
       G-BMA.
	   IF KK = 1 GO B-DISK.
	   IF KK = 2 GO ESKI-IS.
	   IF KK = 3 GO EK-B-DISK.
	   IF KK = 4 GO VAKIF-DISK.
      *    IF KK = 3 GO BANKA.
      *    IF KK = 4 GO ILKSAN.
       G-EMA.
	   COMPUTE K1 = KK + BAS.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
      *    COMPUTE K1 = KK + 20.
      *    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
      *    DISPLAY SECA(KK) LINE K1 POSITION 63 REVERSE 
      *           CONTROL CONTROL-VALUE.
       G-EKRAN.
	   move " òü Bankasç "  TO SECA(1).
	   move " òü Bankasç2"  TO SECA(2).
	   move " PamukBank  "  TO SECA(3).
	   move " VakçfBank  "  TO SECA(4).
       B-DISK.
	   CALL "DISKE-IS"         CANCEL "DISKE-IS".
	   PERFORM AL1 THRU K.  
	   GO B-DISKET.
       ESKI-IS.
	   CALL "ESKI-IS"          CANCEL "ESKI-IS".
	   PERFORM AL1 THRU K.  
	   GO B-DISKET.
       EK-B-DISK.
	   CALL "DISK-PAM".        CANCEL "DISK-PAM".
           PERFORM AL1 THRU K.
	   GO B-DISKET.
       VAKIF-DISK.
	   CALL "VAKIFB".          CANCEL "VAKIFB".
	   PERFORM AL1 THRU K.
	   GO B-DISKET.

      *
      *          Aidat Takip
      *
       AIDAT.
           MOVE 12 TO BAS.
      *    DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
      *   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
      *               CIZ LINE BAS POSITION 53 CONTROL CONTROL-VALUE
      *            SAGUST LINE BAS POSITION 68 CONTROL CONTROL-VALUE
      *            SAGALT LINE 16  POSITION 68 CONTROL CONTROL-VALUE
      *            SOLALT LINE 16  POSITION 52 CONTROL CONTROL-VALUE
      *               CIZ LINE 16  POSITION 53 CONTROL CONTROL-VALUE.
      *    PERFORM G-CIZM VARYING SAT FROM 13 BY 1 UNTIL SAT = 16.
      *    GO G-MAAS.
      *G-CIZM.
      *    DISPLAY GRF5A LINE SAT POSITION 52 LOW CONTROL CONTROL-VALUE
      *            GRF5A LINE SAT POSITION 68 LOW CONTROL CONTROL-VALUE.
       G-MAAS.
           DISPLAY
	    " öye Aidat Takip      " LINE 21 POSITION 53 CONTROL
               CONTROL-VALUE
	    " öye Aidat Takip Rapor" LINE 22 POSITION 53 CONTROL
               CONTROL-VALUE
	    " öye Kayçt Bilgileri  " LINE 23 POSITION 53 CONTROL
               CONTROL-VALUE.

       G-CUM.
      *    MOVE 1 TO K.
       G-KM.
           PERFORM G-EKRANM.           PERFORM G-EM.
       G-ZM.
           IF YO = 53 MOVE 0 TO YO GO G-CM.
           IF YO = 52 MOVE 0 TO YO GO G-DM.
      *    IF YO = 30 MOVE 0 TO YO GO G-D.
       G-Z1M.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY
           "Dernek öye Aidat Takip Kartç
      -"                  "  LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY
           "Dernek öye Aidat Takip RAPORU.
      -"                  "  LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY
           "Dernek öye Kayçt Bilgileri.
      -"                  "  LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 20.
       G-Z2M.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO G-AM.
       G-AM.
           IF YO = 53 GO G-CM.
           IF YO = 52 GO G-DM.
           IF YO = 13 GO G-BM. 
           IF YO = 27  MOVE 0 TO YO  GO SIL-G.
           IF K  = 22 GO SON.
       G-CM.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           DISPLAY SECY(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK > 2 MOVE 1 TO KK                 PERFORM G-EM
              ELSE   ADD 1 TO KK                  PERFORM G-EM.
           GO G-Z1M.
       G-DM.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           DISPLAY SECY(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 3 TO KK                  PERFORM G-EM
              ELSE   SUBTRACT 1 FROM KK            PERFORM G-EM.
           GO G-Z1M.
       G-BM.
           IF KK = 1 GO G-BIM3.
           IF KK = 2 GO G-YAZI.
           IF KK = 3 GO RAPOR.
       G-EM.
           COMPUTE K1 = KK + 20.
           MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
           DISPLAY SECY(KK) LINE K1 POSITION 53 REVERSE
                  CONTROL CONTROL-VALUE.
       G-EKRANM.
	   move " öye Aidat Takip      "  TO SECY(1).
	   move " öye Aidat Takip Rapor"  TO SECY(2).
	   move " öye Kayçt Bilgileri  "  TO SECY(3).
       G-BIM3.
	   CALL "AIDAT".             CANCEL "AIDAT".
                PERFORM AL1 THRU K.       GO AIDAT.
       G-YAZI.
	   CALL "UYERAPOR".          CANCEL "UYERAPOR".
               PERFORM AL1 THRU K.       GO AIDAT.
       RAPOR.
      *     IF DEMO = 1    MOVE 4 TO K     GO AL1.
	   CALL "UYE".               CANCEL "UYE".
                PERFORM AL1 THRU K.       GO AIDAT.


       PUSULA.
      *    DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           move 18 TO BAS  MOVE 21 TO ALT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
      *   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
      *              CIZ1 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
      *            SAGUST LINE BAS POSITION 69 CONTROL CONTROL-VALUE
      *            SAGALT LINE ALT POSITION 69 CONTROL CONTROL-VALUE
      *            SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
      *              CIZ1 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
      *   PERFORM CIZPUS VARYING SAT FROM 19 BY 1 UNTIL SAT = ALT.
      *   GO PUSGOST.
      * CIZPUS.
      *   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
      *             GRF5A LINE SAT POSITION 69 CONTROL CONTROL-VALUE.
       PUSGOST.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
	   DISPLAY
           " Gider Pusulasç  " LINE 19 POSITION 53 CONTROL CONTROL-VALUE
	   " Pusula òcmal    " LINE 20 POSITION 53 CONTROL CONTROL-VALUE
              .
       PUSG-KMA.
	   PERFORM PUSG-EKRAN.    PERFORM PUSG-EMA.
       PUSG-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
 	   IF KK = 1  DISPLAY
	    "  Gider Pusula Hazçrlama .                               "
	       LINE 25 POSITION 1 LOW.
 	   IF KK = 2 DISPLAY
	    "  Gider Pusula òcmal Hazçrlama .                         "
	       LINE 25 POSITION 1 LOW.
      *  IF KK = 3 DISPLAY
      *     "  òületme Defteri DîkÅm .                               "
      *        LINE 25 POSITION 1 LOW.
      *   IF KK = 4 DISPLAY
      *      "  Hesap Kod Tançmlama .                                 "
      *         LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       PUSG-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO PUSG-AMA.
       PUSG-AMA.
           IF YO = 53  GO PUSG-CMA.
           IF YO = 52  GO PUSG-DMA.
           IF YO = 10  GO PUSG-CMA.
           IF YO = 14  GO PUSG-DMA.
           IF YO = 13  GO PUSG-BMA.
           IF YO = 27  MOVE 0 TO YO  GO SIL-G.
           IF KK = 22  GO SON.
       PUSG-CMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECG(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK > 1 MOVE 1 TO KK         PERFORM PUSG-EMA
               ELSE  ADD 1 TO KK          PERFORM PUSG-EMA.
           GO PUSG-Z1MA.
       PUSG-DMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
	   DISPLAY SECG(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 2 TO KK         PERFORM PUSG-EMA
               ELSE  SUBTRACT 1 FROM KK   PERFORM PUSG-EMA.
           GO PUSG-Z1MA.
       PUSG-BMA.
           IF KK = 1 GO PUS1.
           IF KK = 2 GO PUS2.
       PUSG-EMA.
           COMPUTE K1 = KK + BAS.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECG(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
      *    COMPUTE K1 = KK + 20.
      *    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
      *    DISPLAY SECA(KK) LINE K1 POSITION 63 REVERSE 
      *           CONTROL CONTROL-VALUE.
       PUSG-EKRAN.
           move " Gider Pusulasç  " TO SECG(1).
           move " Pusula òcmal    " TO SECG(2).
       PUS1.
	   CALL "PUSULA"          CANCEL "PUSULA".
           PERFORM AL1 THRU K.    GO PUSULA.
       PUS2.
	   CALL "PUSICMAL"        CANCEL "PUSICMAL".
	   PERFORM AL1 THRU K.    GO PUSULA.
      *
      *        Y e d e k l e m e
      *     
       YEDEK.
           CALL "DISK".           CANCEL "DISK".         GO AL1.

      *    DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
      *    MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE 20 POSITION 52 LOW 
      *     CONTROL CONTROL-VALUE
      *     CIZ2  LINE 20 POSITION 53 LOW SAGUST LINE 20 POSITION 64 LOW 
      *    SAGALT LINE 23 POSITION 64 LOW SOLALT LINE 23 POSITION 52 LOW 
      *      CIZ2 LINE 23 POSITION 53 LOW.
      *    PERFORM DCIZA12 VARYING SAT FROM 21 BY 1 UNTIL SAT = 23.
      *    GO DGOST.
      *DCIZA12.
      *    DISPLAY GRF5A LINE SAT POSITION 52 LOW
      *            GRF5A LINE SAT POSITION 64 LOW.
       DGOST.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY " Hard Diske " LINE 14 POSITION 53 
                  CONTROL CONTROL-VALUE 
            " Diskete    " LINE 15 POSITION 53 CONTROL CONTROL-VALUE.
       D-KMA.
           PERFORM D-EKRAN.          PERFORM D-EMA.
       D-Z1MA.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY 
           " Hard Diske Bilgilerinizi Yedekler. (Ayda 3-4 kez yapçnçz.)"
               LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY 
            " Diskete Bilgilerinizi Yedekler. (Ayda 3-4 kez yapçnçz.)  "
               LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 13.
       D-Z2MA.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO D-AMA.
       D-AMA.
      *    IF YO = 53 GO G-CMA.
      *    IF YO = 52 GO G-DMA.
           IF YO = 10 GO D-CMA.
           IF YO = 14 GO D-DMA.
           IF YO = 13 GO D-BMA.
           IF YO = 27  MOVE 0 TO YO   GO SIL-G.
           IF KK = 22 GO SON.
       D-CMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECA(KK) LINE K1 POSITION 53 
                  CONTROL CONTROL-VALUE.
           IF KK > 1 MOVE 1 TO KK           PERFORM D-EMA
               ELSE
                     ADD 1 TO KK            PERFORM D-EMA.
           GO D-Z1MA.
       D-DMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECA(KK) LINE K1 POSITION 53 
                  CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 2 TO KK                 PERFORM D-EMA
              ELSE
                     SUBTRACT 1 FROM KK           PERFORM D-EMA.
           GO D-Z1MA.
       D-BMA.
           IF KK = 1 GO DISK.
           IF KK = 2 GO DISKET.
      *    IF KK = 3 GO BANKA.
      *    IF KK = 4 GO ILKSAN.
       D-EMA.
           COMPUTE K1 = KK + 13.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECA(KK) LINE K1 POSITION 53 REVERSE
                  CONTROL CONTROL-VALUE.
      *    COMPUTE K1 = KK + 20.
      *    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
      *    DISPLAY SECA(KK) LINE K1 POSITION 63 REVERSE
      *           CONTROL CONTROL-VALUE.
       D-EKRAN.
           move " Hard Diske "  TO SECA(1).
           move " Diskete    "  TO SECA(2).
       DISK.
           CALL "DISK".           CANCEL "DISK".
           PERFORM AL1 THRU K.
           GO YEDEK.
       DISKET.
           CALL "DISKET".         CANCEL "DISKET".
           PERFORM AL1 THRU K.
           GO YEDEK.
      *
      *           LòSTELER - D ô K ö M L E R
      * 

       LISTELER.
           MOVE 22 TO SON SONZ. 
           COMPUTE SON-1  = SON + 1. COMPUTE SONZ-1 = SONZ - 1.
      *    DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE 9     POSITION 53 LOW
      *              CIZ3 LINE 9     POSITION 54 LOW
      *            SAGUST LINE 9     POSITION 74 LOW 
      *              CIZ3 LINE SON-1 POSITION 54 LOW 
      *            SAGALT LINE SON-1 POSITION 74 LOW 
      *            SOLALT LINE SON-1 POSITION 53 LOW.
      *    PERFORM CIZA VARYING SAT FROM 10 BY 1 UNTIL SAT = SON-1.
      *    GO AYLIK.
      *CIZA.
      *    DISPLAY GRF5A LINE SAT POSITION 53 LOW
      *            GRF5A LINE SAT POSITION 74 LOW.
       AYLIK.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY
            " Banka Maaü Listesi  " LINE 12 POSITION 53 
               CONTROL CONTROL-VALUE
            " Genel Kontrol       " LINE 13 POSITION 53 
               CONTROL CONTROL-VALUE
            " Transfer Tutarlarç  " LINE 14 POSITION 53 
               CONTROL CONTROL-VALUE
            " MaáBaüç-Prim-Maaü   " LINE 15 POSITION 53 
               CONTROL CONTROL-VALUE

            " Avans Listesi       " LINE 16 POSITION 53 
               CONTROL CONTROL-VALUE
            " Aylçk Vergi Matrah  " LINE 17 POSITION 53 
               CONTROL CONTROL-VALUE
            " ûahçs Vergi Matrah  " LINE 18 POSITION 53  
               CONTROL CONTROL-VALUE
            " Dißer Kesinti Liste " LINE 19 POSITION 53 
               CONTROL CONTROL-VALUE
            " Ek ôdeme Liste      " LINE 20 POSITION 53  
               CONTROL CONTROL-VALUE
            "                     " LINE 21 POSITION 53  
               CONTROL CONTROL-VALUE
            "                     " LINE 22 POSITION 53  
               CONTROL CONTROL-VALUE

              OZEL-KESINTI LINE 21 POSITION 54 CONTROL CONTROL-VALUE
             OZEL-KESINTI2 LINE 22 POSITION 54 CONTROL CONTROL-VALUE
            " Hizmet Borálanma    " LINE 23 POSITION 53 
               CONTROL CONTROL-VALUE
            " Hayat Sigorta       " LINE 24 POSITION 53 
               CONTROL CONTROL-VALUE.
       KMA.
           PERFORM EKRANMA.          PERFORM EMA.
       Z1MA.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY " Banka iáin Maaü ôdeme Listesi.          "
                LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY " Personel Bilgileri Toplu DîkÅmÅ.
      -"          "  LINE 25 POSITION 1 LOW.
           IF KK = 3    DISPLAY
             " Sporcularçn Transfer Tutar, Aylçk ôdeme, Maábaüç ôdeme mi 
      -"ktarlarç.  " LINE 25 POSITION 1 LOW.
           IF KK = 4    DISPLAY
             " Personele Yapçlan ôdemeler Listesi.          
      -"           " LINE 25 POSITION 1 LOW.
           IF KK = 5    DISPLAY
            "Personelden,Puantaj-Sicil Alançnda Kesilecek Avans Listesi.
      -"           " LINE 25 POSITION 1 LOW.
           IF KK = 6    DISPLAY
            "Bordrolar ile oluüan Vergi Matrahlarçnç Aylçk-Toplu izleme. 
      -"           " LINE 25 POSITION 1 LOW.
           IF KK = 7    DISPLAY
           "Bordrolar ile oluüan Vergi Matrahlarçnç ûahçs Bazçnda izleme 
      -"           " LINE 25 POSITION 1 LOW.
           IF KK = 8 DISPLAY
            " Dißer Kesintiler (Yemek, Yakçt, Telefon, òlaá Bedeli vs. )
      -" Listesi. "  LINE 25 POSITION 1 LOW.
           IF KK = 9 DISPLAY
            " Ek ôdeme Listesi.
      -"           " LINE 25 POSITION 1 LOW.
           IF KK = 10 DISPLAY
             " ôzel kesinti 1 iáin Liste.                   
      -"           " LINE 25 POSITION 1 LOW.
           IF KK = 11 DISPLAY
            " Deßiüken isimli ôzel Kesinti Listesi 2.
      -"                     "  LINE 25 POSITION 1 LOW.
           IF KK = 12 DISPLAY
            "Puantaj-Sicil Alançnda Kesilecek Hizmet Borálanma(AskerlikB
      -"orálanma) Listesi"  LINE 25 POSITION 1 LOW.
           IF KK = 13 DISPLAY
            "Puantaj-Sicil Alançnda Hayat Sigorta Listesi.
      -"                 "  LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 11.
       Z2MA.
           ACCEPT AL LINE 24 POSITION 80 OFF NO BEEP ON EXCEPTION YO
             GO AMA.
       AMA.
           IF YO = 53 GO CMA.
           IF YO = 52 GO DMA.
           IF YO = 13 GO BMA.
           IF YO = 27 MOVE 0 TO YO GO SIL.
           IF KK = 22 GO SON.
       CMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK > 12 MOVE 1 TO KK       PERFORM EMA
              ELSE    ADD 1 TO KK        PERFORM EMA.
           GO Z1MA.
       DMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 13 TO KK               PERFORM EMA
              ELSE   SUBTRACT 1 FROM KK          PERFORM EMA.
           GO Z1MA.
       BMA.
           IF KK = 1 GO BANKA.
           IF KK = 2 GO GENEL-KONT.
           IF KK = 3 GO TRANSF.
           IF KK = 4 GO TOPLU.
           IF KK = 5 GO AV-L.
           IF KK = 6 GO VER-MAT.
           IF KK = 7 GO SAH-MAT.
      *     IF KK = 3 GO MENU2.
           IF KK = 8 GO DIGER.

           IF KK = 9 GO EK-ODE2.
           IF KK = 10 GO OZ-KES.
           IF KK = 11 GO OZ-KES2.
           IF KK = 12 GO BORC.
           IF KK = 13 GO HAYAT.
       EMA.
           COMPUTE K1 = KK + 11.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 53 REVERSE
                  CONTROL CONTROL-VALUE.
       EKRANMA.
           move " Banka Maaü Listesi " TO SECZ(1).
           move " Genel Kontrol      " TO SECZ(2).
           move " Transfer Tutarlarç " TO SECZ(3).
           move " MaáBaüç-Prim-Maaü  " TO SECZ(4).
           move " Avans Listesi      " TO SECZ(5).
           move " Aylçk Vergi Matrah " TO SECZ(6).
           move " ûahçs Vergi Matrah " TO SECZ(7).
      *    move MENU2                 TO SECZ(8).
           move " Dißer Kesinti Liste" TO SECZ(8).
           move " Ek ôdeme Liste     " TO SECZ(9).
           move OZEL-KESINTI          TO SECZ(10).
           move OZEL-KESINTI2         TO SECZ(11).
           move " Hizmet Borálanma   " TO SECZ(12).
           move " Hayat Sigorta      " TO SECZ(13).
       GENEL-KONT.
           CALL   "KONTROL".         CANCEL "KONTROL".
           PERFORM AL1 THRU K.       GO LISTELER.
       TRANSF.
           CALL   "TR-LIST".         CANCEL "TR-LIST".
           PERFORM AL1 THRU K.       GO LISTELER.
       BORC.
           CALL   "IBORC".           CANCEL "IBORC".
           PERFORM AL1 THRU K.       GO LISTELER.
       HAYAT.
           CALL   "IHAYAT".          CANCEL "IHAYAT".
           PERFORM AL1 THRU K.       GO LISTELER.
       TOPLU.
           CALL "TOPLIST" USING K2.  CANCEL "TOPLIST".
           PERFORM AL1 THRU K.       GO LISTELER.
       VER-MAT.
           CALL "VER-MAT".           CANCEL "VER-MAT".
           PERFORM AL1 THRU K.       GO LISTELER.
       SAH-MAT.
           CALL "SAHISMAT".          CANCEL "SAHISMAT".
           PERFORM AL1 THRU K.       GO LISTELER.
       BANKA.
           CALL "BANKA".             CANCEL "BANKA".
           PERFORM AL1 THRU K.       GO LISTELER.
       ICRA.
           CALL "ICRA".              CANCEL "ICRA".
           PERFORM AL1 THRU K.       GO LISTELER.
       AV-L.
           CALL "AV-LIST".           CANCEL "AV-LIST".
           PERFORM AL1 THRU K.       GO LISTELER.
       MENU2.
           CALL "ISPOR".             CANCEL "ISPOR".
           PERFORM AL1 THRU K.       GO LISTELER.
       DIGER.
           CALL "DIGER".             CANCEL "DIGER".
           PERFORM AL1 THRU K.       GO LISTELER.
       OZ-KES.
           CALL "OZ-KES".            CANCEL "OZ-KES".
           PERFORM AL1 THRU K.       GO LISTELER.
       OZ-KES2.
           CALL "OZ-KES2".           CANCEL "OZ-KES2".
           PERFORM AL1 THRU K.       GO LISTELER.
       EK-ODE2.
           CALL "EK-ODE".            CANCEL "EK-ODE".
           PERFORM AL1 THRU K.       GO LISTELER.
       SANDIK.
           CALL "ISANDIK".           CANCEL "ISANDIK".
           PERFORM AL1 THRU K.       GO LISTELER.
       KON-OZET.
           CALL "SENDI".             CANCEL "SENDI".
           PERFORM AL1 THRU K.       GO LISTELER.
       SAHIS-KONUT.
           CALL "ISAHISKON".         CANCEL "ISAHISKON".
           PERFORM AL1 THRU K.           GO LISTELER.
      *
      *          S S K   ò û L E M L E R ò 
      *
       SSK.
      *    DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      **   DISPLAY SOLUST LINE 15 POSITION 53 LOW 
      **           CIZZ22 LINE 15 POSITION 54 LOW
      *            SAGUST LINE 15 POSITION 75 LOW
      *            SOLALT LINE 23 POSITION 53 LOW 
      *            CIZZ22 LINE 23 POSITION 54 LOW 
      *            SAGALT LINE 23 POSITION 75 LOW
      *    PERFORM SIZA2 VARYING SAT FROM 16 BY 1 UNTIL SAT = 23.
      *    GO S-OZEL.
      *SIZA2.
      *    DISPLAY GRF5A LINE SAT POSITION 53 LOW
      *            GRF5A LINE SAT POSITION 75 LOW.
       S-OZEL.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY
            " 4 Aylçk SSK Bildirge " LINE 15 POSITION 53
                 CONTROL CONTROL-VALUE
            " Aylçk SSK Liste      " LINE 16 POSITION 53
                  CONTROL CONTROL-VALUE
            " Aylçk òüsizlik Liste " LINE 17 POSITION 53
                  CONTROL CONTROL-VALUE
            " Aylçk SSK Bildirge   " LINE 18 POSITION 53
                  CONTROL CONTROL-VALUE
            " Giriü Bildirimi EK-1 " LINE 19 POSITION 53
                  CONTROL CONTROL-VALUE
            " Äçkçü Bildirimi EK-2 " LINE 20 POSITION 53
                  CONTROL CONTROL-VALUE
            " Vizite Sevk Kaßçdç   " LINE 21 POSITION 53
                  CONTROL CONTROL-VALUE.
       S-CUMA.
       S-KMA.
           PERFORM S-EKRAN.          PERFORM S-EMA.
       S-Z1MA.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY
               "  4 er Aylçk SSK Kesintileri Bordrosu.           "
                  LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY
               " Aylçk SSK Kesintileri Listesi.                  "
                  LINE 25 POSITION 1 LOW.
           IF KK = 3 DISPLAY " Aylçk òüsizlik Kesinti Listesi.     "
              LINE 25 POSITION 1 LOW.
           IF KK = 4 DISPLAY
             "Aylçk SSK Bildirge.                                  "
               LINE 25 POSITION 1 LOW.
           IF KK = 5 DISPLAY
             "Personel Giriü Bildirim Listesi. EK-1                "
               LINE 25 POSITION 1 LOW.
           IF KK = 6 DISPLAY
             "Personel Äçkçü Bildirim Listesi. EK-2                "
               LINE 25 POSITION 1 LOW.
           IF KK = 7 DISPLAY
             "Hasta Sevk Kaßçdç Hazçrlama.                         "
               LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 14.
       S-Z2MA.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO S-AMA.
       S-AMA.
           IF YO = 53 GO S-CMA.
           IF YO = 52 GO S-DMA.
           IF YO = 13 GO S-BMA.
           IF YO = 27 MOVE 0 TO YO  GO SIL-G.
           IF KK = 22 GO SON.
       S-CMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECY(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK > 6 MOVE 1 TO KK             PERFORM S-EMA
              ELSE   ADD 1 TO KK              PERFORM S-EMA.
           GO S-Z1MA.
       S-DMA.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECY(KK) LINE K1 POSITION 53 CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 7 TO KK              PERFORM S-EMA
              ELSE   SUBTRACT 1 FROM KK        PERFORM S-EMA.
           GO S-Z1MA.
       S-BMA.
           IF KK = 1  GO PRIM4.
           IF KK = 2  GO AY-SSK.
           IF KK = 3  GO IS-ISZ.
           IF KK = 4  GO AY-BIL.
           IF KK = 5  GO GIRIS.
           IF KK = 6  GO CIKIS.
           IF KK = 7  GO VIZITE.
       S-EMA.
           COMPUTE K1 = KK + 14.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECY(KK) LINE K1 POSITION 53 REVERSE
                  CONTROL CONTROL-VALUE.
       S-EKRAN.
           move " 4 Aylçk SSK Bildirge " TO SECY(1).
           move " Aylçk SSK Liste      " TO SECY(2).
           move " Aylçk òüsizlik Liste " TO SECY(3).
           move " Aylçk SSK Bildirge   " TO SECY(4).
           move " Giriü Bildirimi EK-1 " TO SECY(5).
           move " Äçkçü Bildirimi EK-2 " TO SECY(6).
           move " Vizite Sevk Kaßçdç   " TO SECY(7).
       PRIM4.
           MOVE K TO K2.
           CALL "SSK4AY".           CANCEL "SSK4AY".
           PERFORM AL1 THRU K.      GO SSK.
       AY-SSK.
           MOVE K TO K2.
           CALL "SSK-AY".          CANCEL "SSK-AY".
           PERFORM AL1 THRU K.     GO SSK.
       IS-ISZ.
           MOVE K TO K2.
           CALL "ISZ-AY".          CANCEL "ISZ-AY".
           PERFORM AL1 THRU K.     GO SSK.
       AY-BIL.
           MOVE K TO K2.           CALL "B".     CANCEL "B".
           PERFORM AL1 THRU K.     GO SSK.
       GIRIS.
      *    IF DEMO = 1    MOVE 4 TO K     GO AL1.
           CALL "BILDIR".           CANCEL "BILDIR".
           PERFORM AL1 THRU K.      GO SSK.
       CIKIS.
      *    IF DEMO = 1    MOVE 4 TO K     GO AL1.
           CALL "CIKIS".           CANCEL "CIKIS".
           PERFORM AL1 THRU K.     GO SSK.
       VIZITE.
      *    IF DEMO = 1    MOVE 4 TO K     GO AL1.
           CALL "VIZITE".           CANCEL "VIZITE".
           PERFORM AL1 THRU K.      GO SSK.
       TASAR.
           CALL "IDOKTAS3".        CANCEL "IDOKTAS3".   GO AL1.
       SAH-TAS.
           CALL "ISAH-TAS".        CANCEL "ISAH-TAS".   GO AL1.
       AY-TAS.
           CALL "ITAS-AY".         CANCEL "ITAS-AY".    GO AL1.
       NEMA.
           CALL "NEMA".           CANCEL "NEMA".        GO AL1.


       SON3.
           MOVE COLOR-NAME (8) TO BACKGROUND-COLOR.
      	   MOVE COLOR-NAME (6) TO FOREGROUND-COLOR
	   DISPLAY " " LINE 1 ERASE  CONTROL CONTROL-VALUE
            "Bilgi YAZILIM Bilgisayar Program Yazçlçm Hizmetleri ≥
      -"www.BilgiYAZILIM.com " LINE 3 POSITION 1
            "Ançttepe M. Onur S. 62/12     06570  Maltepe/ANKARA ≥
      -"                    " LINE 4 POSITION 1
            "Tel : (0312) 230 23 32, Fax: 231 24 53, C.Tel : (0542) 214 
      -"05 38 " LINE 5 POSITION 1 
            "MobilCep: 0522 215 21 00     " LINE 6 POSITION 1
	    "e-mail : hasanturan1@yahoo.com, sokebil@isnet.net.tr "
               LINE 7 POSITION 1 
      *       "TÅm haklarç Saklçdçr.   " LINE 12 POSITION 10
             " Detaylç òsteklerinizi Fax veya e-mail ile Bildirebilirsin
      -"iz.        " LINE 9  POSITION 2
            "Bize telefonla ulaüamçyorsançz Fax veya e-mail gînderin, bi
      -"z sizi arçyalçm. " LINE 10 POSITION 2
              "      òyi GÅnler  òyi Äalçümalar .      "
                LINE 17 POSITION 10 
             " Demo Programç Kullanma SÅresi Sona Erdi."
               LINE 19 POSITION 15  BLINK
             " Demo Programç Kullanma SÅresi Sona Erdi."
               LINE 20 POSITION 15  BLINK
           MOVE COLOR-NAME (4) TO BACKGROUND-COLOR.

	   DISPLAY 
            "Bilgi YAZILIM " LINE 3 POSITION 1 CONTROL CONTROL-VALUE
	   DISPLAY " " LINE 24 POSITION 1 CONTROL CONTROL-VALUE.
	   ACCEPT AL LINE 24 POSITION 79 OFF.

       FFF3.
           EXIT PROGRAM.
      *     STOP RUN.
       SON1.
           MOVE COLOR-NAME (8) TO BACKGROUND-COLOR.
      	   MOVE COLOR-NAME (6) TO FOREGROUND-COLOR
	   DISPLAY " " LINE 1 ERASE  CONTROL CONTROL-VALUE
            "Bilgi YAZILIM Bilgisayar Program Yazçlçm Hizmetleri ≥
      -"www.BilgiYAZILIM.com " LINE 3 POSITION 1
            "Ançttepe M. Onur S. 62/12     06570  Maltepe/ANKARA ≥
      -"                    " LINE 4 POSITION 1
            "Tel : (0312) 230 23 32, Fax: 231 24 53, C.Tel : (0542) 214 
      -"05 38 " LINE 5 POSITION 1 
            "MobilCep: 0522 215 21 00     " LINE 6 POSITION 1
	    "e-mail : hasanturan1@yahoo.com, sokebil@isnet.net.tr "
               LINE 7 POSITION 1 
      *       "TÅm haklarç Saklçdçr.   " LINE 12 POSITION 10
             " Detaylç òsteklerinizi Fax veya e-mail ile Bildirebilirsin
      -"iz.        " LINE 9  POSITION 2
            "Bize telefonla ulaüamçyorsançz Fax veya e-mail gînderin, bi
      -"z sizi arçyalçm. " LINE 10 POSITION 2
              "      òyi GÅnler  òyi Äalçümalar .      "
                LINE 17 POSITION 10 
             "*   Yedekleme Yapmayç Unutmayçnçz  *"
               LINE 19 POSITION 15  BLINK
           MOVE COLOR-NAME (4) TO BACKGROUND-COLOR.

	   DISPLAY 
            "Bilgi YAZILIM " LINE 3 POSITION 1 CONTROL CONTROL-VALUE
            "Genel bakçm iáin BAKIM1 Yazçp enter' a Dokunun.  "
               LINE 21 POSITION 7   
            "Haftada en az 1-2 kez Yedekleme Yapçnçz."
               LINE 22 POSITION 7   
            "Yedekleme iáin Komut satçrçna YEDEK yazçp ENTER'a Dokunun."
               LINE 23 POSITION 7   
            "Yedekleme Disketlerini fazla kullanmayçn. 3-4 kez kullançp
      -"arüive alçn. " LINE 24 POSITION 7
	   DISPLAY " " LINE 24 POSITION 1 CONTROL CONTROL-VALUE.

       SON.
           EXIT PROGRAM.
      *     STOP RUN.