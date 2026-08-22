      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    CARI-C.
       DATE-WRITTEN.  4/10/2003.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   ACER506DX.
       OBJECT-COMPUTER.   ACER506DX.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       COPY "BASLIK1.CBL".       
       COPY "MENU1.CBL".
       COPY "SICIL1.CBL".
       COPY "KURUM1.CBL".
           COPY "AJANDA1.CBL".
	   SELECT IN-TAPE ASSIGN TO RANDOM "IN-TAPE.COB"
		  ORGANIZATION INDEXED  ACCESS MODE DYNAMIC
		  RECORD KEY IN-KEY     FILE STATUS HA.
	   SELECT ENDLESS ASSIGN TO RANDOM END-SON
		  ORGANIZATION LINE SEQUENTIAL FILE STATUS HA.
       COPY "BILGI1.CBL".
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-MENU.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-SICIL.CBL".
       COPY "FD-AJND.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-KURUM.CBL".
       FD IN-TAPE LABEL RECORD STANDARD RECORD CONTAINS 81 CHARACTERS.
	1 TAPE-REC.
	  2 IN-KEY       PIC X.
	  2 IN-TAP       PIC X(80).
       FD ENDLESS LABEL RECORD STANDARD DATA RECORD END-KAY.
       1  END-KAY.
	  2 SHX    PIC X(68).
       WORKING-STORAGE SECTION.
       1 AJANDA-DAT.
          2              PIC XXXX VALUE "AJND".
          2 T-YIL3       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".
       1 S.
         2 SEC PIC X(22) OCCURS 22 TIMES.
       1 SZ.
         2 SECZ PIC X(7) OCCURS 15 TIMES.
       1 SZ.
         2 SECA PIC X(11) OCCURS 18 TIMES.
       1 SZ.
         2 SECN PIC X(13) OCCURS 16 TIMES.
       1 SZ.
         2 SECB PIC X(18) OCCURS 16 TIMES.
       1 SZ.
         2 SECY PIC X(20) OCCURS 14 TIMES.
       1 END-SON.
	  2         PIC X(4) VALUE "A001".
	  2         PIC X(4) VALUE ".IDX".
       1 IN-DIZI.
	 2 IN-DIZ   PIC X OCCURS 80 TIMES.
       1 I-DIZI.
	 2 I-DIZ          PIC X OCCURS 80 TIMES.
       1 BB-DIZI.
	 2 B-DIZ          PIC X OCCURS 80 TIMES.
       77 Z-BASLIK1       PIC X(40) JUST RIGHT.
       77 SAT             PIC 99.
       77 BAS             PIC 99.
       77 BAS1            PIC 99.
       77 ALT             PIC 99.
       77 CEV         PIC XX.
       77 YO          PIC 99.
       77 K           PIC 99.
       77 KK          PIC 99.
       77 KK2         PIC 99.
       77 K1          PIC 99.
       77 J           PIC 999.
       77 II          PIC 999.
       77 I           PIC 999.
       77 K2          PIC 99.
       77 DEMO        PIC 9.
       77 EN-SAY      PIC 99.
       77 BIL-NO      PIC 999.

       77 HA          PIC XX.
       77 SIF         PIC XX.
       77 SAY         PIC 99.
       77 SON-SATIR   PIC 99.
       77 SON         PIC 99.
       77 SON-1       PIC 99.
       77 KZ          PIC 99.
       77 K1Z         PIC 99.
       77 SONZ        PIC 99.
       77 SONZ-1      PIC 99.
       77 AL          PIC X.
       77 CIZ         PIC X(8)  VALUE ALL "Õ".
       77 CIZ1        PIC X(18) VALUE ALL "Õ".
       77 CIZ3        PIC X(13) VALUE ALL "Õ".
       77 CIZ2        PIC X(11) VALUE ALL "Õ".
       77 CIZ22       PIC X(22) VALUE ALL "Õ".
       77 CIZ4        PIC X(20) VALUE ALL "Õ".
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
       77 FF-CINS       PIC 99.

       1 E-SATIR.
         2 Z-GUN1           PIC ZZ.
         2 PIC X            VALUE ".".
         2 Z-AY1            PIC ZZ.
         2 PIC X            VALUE ".".
         2 Z-YIL3           PIC ZZZZ.
         2 E-ADI            PIC BX(20).
         2 E-ACIKLA         PIC BX(25).

       77 DATE-1          PIC X(6).
       1 TARIH1 REDEFINES DATE-1.
          2 T1-YIL        PIC 9(2).
          2 T-AY          PIC 9(2).
          2 T-GUN         PIC 9(2).
       1 T-YIL2.
          2 TX-YIL1      PIC 9(2).
          2 TX-YIL2      PIC 9(2).
       1 BUGUN.
            3 T-AY1      PIC 99.
            3 T-GUN1     PIC 99.
       1 BUGUN2.
            3 T-YIL1     PIC 9999.

        77 ZY-GUN      PIC ZZ.
        77 ZY-AY       PIC ZZ.
        77 ZY-YIL      PIC ZZZZ.
       COPY "RENK.CBL".
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
	   USE AFTER STANDARD ERROR PROCEDURE ON BILGI BASLIK ENDLESS
	       IN-TAPE SICIL KURUM AJANDA.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           ACCEPT DATE-1 FROM DATE.
           MOVE 20 TO TX-YIL1.     MOVE T1-YIL TO TX-YIL2.
           MOVE T-YIL2 TO T-YIL1 T-YIL3
           MOVE T-GUN  TO T-GUN1   MOVE T-AY   TO T-AY1
           move 1 TO DEMO KK.

	   INITIALIZE IN-DIZI I-DIZI BB-DIZI.
	   DISPLAY " BAûLADI 1.  "  LINE 25 POSITION 10 .

	   OPEN INPUT ENDLESS.
           IF HA = "35"  DISPLAY
            " END.DAT uyumu yok.  Programcçnçza Baüvurunuz. "
              LINE 25 POSITION 10 REVERSE BLINK
                  ACCEPT CEV LINE 25 POSITION 55
               close ENDLESS     MOVE 1 TO DEMO    GO RR3.
	   MOVE 0 TO EN-SAY.
       OKU-END1.
	   ADD 1 TO EN-SAY.
	   READ ENDLESS NEXT AT END  GO AA2.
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
	     "C:\MUHASE3>BAKIM IN-TAPE.COB yaz ve enter"
                 LINE 24 POSITION 11 REVERSE BLINK
	      ACCEPT CEV LINE 25 POSITION 78 CLOSE BILGI  GO SON.
	   IF HA = "35" close IN-TAPE        OPEN OUTPUT IN-TAPE
                        close IN-TAPE        OPEN I-O    IN-TAPE.
           DISPLAY " BAûLADI 2..  " LINE 25 POSITION 10 .
       I-DIZ.
           IF IN-DIZ(I) = "-"  OR  I > 79    COMPUTE J = I - 4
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
      *        ACCEPT KL   LINE 5 POSITION 1 LOW UPDATE 
	   MOVE 1 TO IN-KEY.          MOVE I-DIZI TO IN-TAP.
	   WRITE TAPE-REC INVALID KEY REWRITE TAPE-REC.
	   CLOSE IN-TAPE.

       S-AKTAR.
	   CLOSE ENDLESS.
	   INITIALIZE BB-DIZI.
       RENK-2.
	   DISPLAY " BAûLADI 3 .. " LINE 25 POSITION 10.
	   OPEN INPUT BILGI.
	   IF HA = "35"  DISPLAY
              "  BòLGò Dosyasç YOK ... " LINE 25 POSITION 1 REVERSE
             ACCEPT CEV LINE 25 POSITION 78  close BILGI  GO E-OKU.
	   IF HA = "9("   DISPLAY
	     "BILGI òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI."
		     LINE 23 POSITION 11 REVERSE BLINK
	     "C:\MUHASE4>BAKIM BILGI.DAT yaz ve enter."
		     LINE 24 POSITION 11 REVERSE BLINK
	      ACCEPT CEV LINE 25 POSITION 78   CLOSE BILGI   GO SON.
       H6.
      *    ACCEPT IN-BILGI21 LINE 6 POSITION 23 LOW UPDATE
      *    WRITE BIL-KAYIT INVALID KEY REWRITE BIL-KAYIT.
           MOVE 1 TO BILGI-NO.
	   READ BILGI RECORD KEY BILGI-NO INVALID KEY CLOSE BILGI
                MOVE 1 TO DEMO        GO H7.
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
	   CLOSE BILGI.
	   DISPLAY " BAûLADI 4 .. " LINE 25 POSITION 10.
       Son3.
      *    DISPLAY I-DIZI  LINE 16 POSITION 10 LOW REVERSE.
      *    ACCEPT  BB-DIZI LINE 17 POSITION 10 LOW UPDATE.
           IF BB-DIZI = I-DIZI               MOVE 0 TO DEMO
                  NEXT SENTENCE     ELSE     move 1 TO DEMO.
           MOVE 0 TO YO.

****************
       E-OKU.
	   OPEN OUTPUT IN-TAPE ENDLESS.
	   CLOSE IN-TAPE ENDLESS.
	   OPEN INPUT BILGI.
	   IF HA = "35" DISPLAY
             " BòLGò Dosyasç YOK ... " LINE 25 POSITION 1 REVERSE
	       ACCEPT CEV LINE 25 POSITION 78 close BILGI GO H7.
	   IF HA = "9(" DISPLAY
 	     "BILGI  òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
	             LINE 23 POSITION 1 REVERSE BLINK
 	     "KOMUT SATIRINA Äçkçp 'BAKIM BILGI' yaz <ENTER>'a Dokun" 
          	     LINE 24 POSITION 1 REVERSE
 	     "veya Genel Bakçm iáin C:\MEMUR>BAKIM1<ENTER> "
	          LINE 25 POSITION 1 REVERSE
	     ACCEPT CEV LINE 25 POSITION 78 CLOSE BILGI  GO SON.
       H61.
	   READ BILGI NEXT AT END CLOSE BILGI GO H7.
	   GO H61.
       H7.
           MOVE SPACES TO CONTROL-VALUE.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
       GEC.
           CALL "GEC"  CANCEL "GEC".

           OPEN INPUT BASLIK.          MOVE 1 TO BAS-KEY
           IF HA = "35"  CLOSE BASLIK  OPEN OUTPUT BASLIK
                         CLOSE BASLIK  OPEN I-O    BASLIK.
           READ BASLIK RECORD KEY BAS-KEY  INVALID KEY  GO RENK-1.
       AA.
           MOVE BASLIK1 TO Z-BASLIK1.
       RENK-1.
           CLOSE BASLIK.
           go MAVI-ZEMIN.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY
            " Ajanda            
      -"               " LINE 1 POSITION 1 reverse.
       ACIN.
           OPEN INPUT AJANDA.
           IF HA = "35"   CLOSE AJANDA   GO BG.
           INITIALIZE  AJANDA-KEY
           MOVE T-AY1 TO RAN-AY          MOVE 2 TO SAT 
           START AJANDA KEY NOT LESS THAN AJANDA-KEY INVALID KEY
                      CLOSE AJANDA   GO BG.
       ACIL.
           READ AJANDA NEXT AT END  GO BG.
      *    DISPLAY F-CINS LINE 24 REVERSE
      *    ACCEPT YAPRAK  LINE 25 UPDATE REVERSE
           IF RAN-AY = T-AY1 AND GUN-B = T-GUN  NEXT SENTENCE
              ELSE  GO ACIL.
      *    MOVE SAAT     TO HZ-SAAT    MOVE DAKIKA TO HZ-DAKIKA
           MOVE AY-B     TO Z-AY1      MOVE GUN-B  TO Z-GUN1
           MOVE YIL-B    TO Z-YIL3     MOVE ACIKLA TO E-ACIKLA
           MOVE MUS-ADI  TO E-ADI
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY E-SATIR LINE SAT LOW CONTROL CONTROL-VALUE.
           ADD 1 TO SAT.
       ACIL1.
           GO ACIL.

       bg.
           CLOSE AJANDA.
           IF SAT = 2  GO MAVI-ZEMIN.
           DISPLAY "BòTTò.  <ENTER>_ Devam " LINE 25 low
           ACCEPT CEV LINE 25 POSITION 60
              PROMPT ON EXCEPTION YO  CLOSE SICIL  GO SON1.
           go MAVI-ZEMIN.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY
            " BugÅn Doßanlar    
      -"               " LINE 1 POSITION 1 reverse.
       SOZ-OKU.
           OPEN INPUT SICIL.  MOVE 2 TO SAT.
           IF HA = "35"   CLOSE SICIL   GO MAVI-ZEMIN.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\KUAFOR>BAKIM SICIL.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           START SICIL KEY NOT LESS THAN S-AD INVALID KEY
                       CLOSE SICIL   GO BASLA.
       BASLA.
           READ SICIL NEXT AT END GO BITTI2.
           IF DOGUM-TAR = BUGUN NEXT SENTENCE ELSE  GO BASLA.
           MOVE DOGUM-GUN TO ZY-GUN
           MOVE DOGUM-AY  TO ZY-AY 
           MOVE DOGUM-YIL TO ZY-YIL
      *    ACCEPT S-ADSOY LINE 25 UPDATE.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           DISPLAY S-AD LINE SAT POSITION 1  LOW CONTROL CONTROL-VALUE
                  S-SOY LINE SAT POSITION 12 LOW CONTROL CONTROL-VALUE
                 ZY-GUN LINE SAT POSITION 23 LOW CONTROL CONTROL-VALUE
                    "." LINE SAT POSITION 25 LOW CONTROL CONTROL-VALUE
                  ZY-AY LINE SAT POSITION 26 LOW CONTROL CONTROL-VALUE
                    "." LINE SAT POSITION 28 LOW CONTROL CONTROL-VALUE
                 ZY-YIL LINE SAT POSITION 29 LOW CONTROL CONTROL-VALUE
           IF SAT > 22   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
             DISPLAY " <ENTER>_ DîkÅme Devam, <Esc>_ Äçk " LINE 25 
             POSITION 24 REVERSE CONTROL CONTROL-VALUE  ELSE  GO BASLA.
       E14.  
           ACCEPT CEV   LINE 25 POSITION 60 PROMPT ON EXCEPTION YO 
              CLOSE SICIL GO SON1.
           GO BASLA.
       BITTI2.
           CLOSE SICIL.
           DISPLAY "BòTTò.  <ENTER>_ Devam " LINE 25  low
           ACCEPT CEV   LINE 25 POSITION 60 
              PROMPT ON EXCEPTION YO CLOSE SICIL GO SON1.


       MAVI-ZEMIN.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (4) TO BORDER-COLOR.
      *    SET INTENSITY-HIGH TO TRUE
           DISPLAY " " LINE 1 POSITION 1 CONTROL CONTROL-VALUE ERASE.
      *     SET NO-REVERSE-VIDEO TO TRUE.
       A2.
           MOVE COLOR-NAME (3) TO FOREGROUND-COLOR
           MOVE COLOR-NAME (4) TO BACKGROUND-COLOR
           DISPLAY "                                        "
             LINE 1 POSITION 1 CONTROL CONTROL-VALUE
                "                                        "
             LINE 1 POSITION 41 CONTROL CONTROL-VALUE.
           DISPLAY 
      *BASLIK3 LINE 2 POSITION 1 CONTROL CONTROL-VALUE 
               "                                         "  
               LINE 2 POSITION 1    CONTROL CONTROL-VALUE 
               "                                         "  
               LINE 2 POSITION 40    CONTROL CONTROL-VALUE.
           MOVE 0 TO SAY.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(5) TO BACKGROUND-COLOR.
           DISPLAY 
            "BilgiYAZILIM 1997-2007
      -"           " LINE 23 POSITION 1  CONTROL CONTROL-VALUE

            "                   Tel: 0312-230 23 32, Fax: 231 24 53 "
              LINE 23 POSITION 26 CONTROL CONTROL-VALUE
            "                          C.Tel: 0522 215-21 00, 0533 764-5
      -"0 77, 0542 214-05 38 "
              LINE 24 POSITION 1 CONTROL CONTROL-VALUE.
       A3.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY 
      *       "info@BilgiYAZILIM.com " LINE 20 POSITION 1 low 
      *        CONTROL CONTROL-VALUE
             "hasanturan1@yahoo.com " LINE 20 POSITION 56 low 
              CONTROL CONTROL-VALUE
             " www.BilgiYAZILIM.com " LINE 21 POSITION 1 low 
              CONTROL CONTROL-VALUE
             " www.BilgiYAZILIM.com.tr " LINE 21 POSITION 55 low 
              CONTROL CONTROL-VALUE
      *      "±" LINE 9  POSITION 50 CONTROL CONTROL-VALUE
             "±" LINE 10 POSITION 50 CONTROL CONTROL-VALUE
             "±" LINE 11 POSITION 50 CONTROL CONTROL-VALUE
             "±" LINE 12 POSITION 50 CONTROL CONTROL-VALUE
             "±" LINE 13 POSITION 50 CONTROL CONTROL-VALUE
             "±±±±±±±±±±±±±±±±±±±±±±" LINE 14 POSITION 29
              CONTROL CONTROL-VALUE
      *      " Kuafera  1.0 " line 17 position 32 LOW 
      *       CONTROL CONTROL-VALUE
           MOVE 0 TO SAY.
       A1.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY
            "                      " LINE 9  POSITION 28 REVERSE
                  CONTROL CONTROL-VALUE
            "                      " LINE 10 POSITION 28 REVERSE
            "                      " LINE 11 POSITION 28 REVERSE
            P-BASLIK                 LINE 11 POSITION 32 REVERSE
                  CONTROL CONTROL-VALUE
            "                      " LINE 12 POSITION 28 REVERSE
            "                      " LINE 13 POSITION 28 REVERSE
      *     "                      " LINE 13 POSITION 28 REVERSE.

           IF DEMO = 1 
            DISPLAY " Kçsçtlç DEMO Program " LINE 6 POSITION 28 reverse.
      *       DISPLAY " Kçsçtlç Program " LINE 18 POSITION 10 low.
           MOVE COLOR-NAME(4) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           DISPLAY "‹ﬂ" LINE 1 POSITION 79 CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       ACIK.
       SIFRE1.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           DISPLAY " ûifre : " LINE 25 POSITION 41
                 CONTROL CONTROL-VALUE.
           ACCEPT SIF LINE 25 POSITION 50 OFF NO BEEP reverse.
           MOVE 1 TO K.
           IF SIF EQUAL "KR" OR "kr"  GO KR. 
           ADD 1 TO SAY GO IM2.
       IM2.
******************
           GO IM3 IM4 IM5 IM5A DEPENDING SAY.
           GO SIFRE1.
       IM3. 
           DISPLAY SPACE SIZE 25 LINE 25 POSITION 25.
           DISPLAY "HATALI ûòFRE TEKRAR DENE" LINE 25 POSITION 15
              BLINK LOW.
           GO SIFRE1.
       IM4. 
           DISPLAY SPACE SIZE 25 LINE 25 POSITION 25.
           DISPLAY "HATALI ûòFRE TEKRAR DENE" LINE 25 POSITION 15
              BLINK LOW.
           GO SIFRE1.
       IM5.
           DISPLAY SPACE SIZE 25 LINE 25 POSITION 25.
           DISPLAY "LÅtfen ûifreyi ôßreniniz" LINE 25 POSITION 15
              BLINK LOW.
      *    DISPLAY SPACE LINE 21 ERASE EOS.
       IM5A.
           CLOSE BASLIK.
           GO SON.
       KR.
	   OPEN INPUT MENU.
	   MOVE 1 TO MENU-NO.
	   IF HA = "35" DISPLAY
	     "  MENU.DAT Dosyasç YOK ... " LINE 25 POSITION 1
                   REVERSE
	     ACCEPT CEV LINE 25 POSITION 78   close MENU GO M7.
	   IF HA = "9(" DISPLAY
	    "MENU.DAT òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
	     LINE 23 POSITION 1   REVERSE
	    "KOMUT SATIRINA Äçkçp 'BAKIM MENU.DAT' yaz <ENTER>'a Dokun" 
	     LINE 24 POSITION 1   REVERSE
	     ACCEPT CEV LINE 25 POSITION 78  CLOSE MENU.
      *   GO SON.
       M6.
	   READ MENU RECORD KEY MENU-NO.
	   CLOSE MENU.
       M7.
      *     MOVE K-SEC TO KLASOR2.

           MOVE K-SEC TO KURUM-KOD.
           OPEN INPUT KURUM.
           READ KURUM RECORD KEY KURUM-KOD.
      *    READ KURUM NEXT AT END CLOSE KURUM.
           CLOSE KURUM.
      *    DISPLAY KURUM-ADI LINE 19  REVERSE
      *    ACCEPT K-SEC LINE 20 UPDATE REVERSE.

       AL1.
           INITIALIZE CONTROL-VALUE .
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
      *    SET INTENSITY-HIGH TO TRUE.
      *----------------------------------------------------------------
           DISPLAY "                                        "
             LINE 1 POSITION 1 ERASE REVERSE CONTROL CONTROL-VALUE
                   "                                        "
             LINE 1 POSITION 41 REVERSE CONTROL CONTROL-VALUE.

           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.
      *    DISPLAY BASLIK3 LINE 2 POSITION 1 REVERSE
      *            CONTROL CONTROL-VALUE
           DISPLAY "                                         "  
               LINE 2 POSITION 1  REVERSE   CONTROL CONTROL-VALUE 
            KURUM-ADI LINE 1 POSITION 1 REVERSE
                   CONTROL CONTROL-VALUE
                 "                                        "
              LINE 2 POSITION 41 REVERSE CONTROL CONTROL-VALUE 
            P-BASLIK LINE 2  POSITION 68 REVERSE.
      *----------------------------------------------------------------
       EKRAN-1.
           MOVE 23 TO SON-SATIR.
      *    MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE 9 POSITION 24 LOW CONTROL CONTROL-VALUE
      *     AKCIZ4A LINE 9 POSITION 25 LOW
      *     SAGUST  LINE 9 POSITION 55 LOW
      *     SAGALT  LINE SON-SATIR POSITION 55 LOW
      *     SOLALT  LINE SON-SATIR POSITION 24 LOW
      *     AKCIZ4A LINE SON-SATIR POSITION 25 LOW.
      *    PERFORM CIZ VARYING SAT FROM 10 BY 1 UNTIL SAT = SON-SATIR.
      *    GO CIZ2.
      *CIZ.
      *    DISPLAY GRF5A LINE SAT POSITION 24 LOW
      *            GRF5A LINE SAT POSITION 55 LOW.
       CIZ2.
           MOVE SPACES TO CONTROL-VALUE.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.

           DISPLAY
            " Fatura               " LINE 8  POSITION 28
                CONTROL CONTROL-VALUE
            " Cari Hesap Hareket   " LINE 9  POSITION 28
                CONTROL CONTROL-VALUE
            " Cari Hesap Tançtçm   " LINE 10 POSITION 28
                CONTROL CONTROL-VALUE
            " Raporlar             "LINE 11 POSITION 28
                CONTROL CONTROL-VALUE
      *     " MÅüteri iülemleri    "LINE 12 POSITION 28
      *         CONTROL CONTROL-VALUE
            " Personel òülemleri   " LINE 12 POSITION 28
                CONTROL CONTROL-VALUE
            " Banka    òülemleri   " LINE 13 POSITION 28
                CONTROL CONTROL-VALUE
            " örÅn-òülem Tançtçm   " LINE 14 POSITION 28
                CONTROL CONTROL-VALUE
            " örÅn-òülem Hareket   " LINE 15 POSITION 28
                CONTROL CONTROL-VALUE
            " Genel Bilgiler       " LINE 16 POSITION 28 
                CONTROL CONTROL-VALUE
            " Devir                " LINE 17 POSITION 28 
                CONTROL CONTROL-VALUE
            " Yedekleme            " LINE 18 POSITION 28 
                CONTROL CONTROL-VALUE
            " Äçkçü                " LINE 19 POSITION 28
                CONTROL CONTROL-VALUE

           IF DEMO = 1 
            DISPLAY " Kçsçtlç DEMO Program " LINE 6 POSITION 28 reverse.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY
             "hasanturan1@Yahoo.com   " LINE 15 POSITION 1 REVERSE
                 CONTROL CONTROL-VALUE
             "www.BilgiYAZILIM.com   " LINE 16 POSITION 2 REVERSE
                 CONTROL CONTROL-VALUE
             "www.BilgiYAZILIM.com.tr" LINE 17 POSITION 2 REVERSE
                 CONTROL CONTROL-VALUE
             "  0312 230 23 32    " LINE 18 POSITION 2 REVERSE
                 CONTROL CONTROL-VALUE
             "  0312 231 24 53 Fax" LINE 19 POSITION 2 REVERSE
                 CONTROL CONTROL-VALUE
             "  0522 215 21 00    " LINE 20 POSITION 2 REVERSE
                 CONTROL CONTROL-VALUE
             "  0533 764 50 77    " LINE 21 POSITION 2 REVERSE
                 CONTROL CONTROL-VALUE
             "  0542 214 05 38    " LINE 22 POSITION 2 REVERSE
                 CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           DISPLAY " F10_ Kurum Seá " LINE 24 POSITION 64 
               CONTROL CONTROL-VALUE.

       CU.
           PERFORM EKRAN.
       K.
           MOVE 12 TO SON SONZ         COMPUTE SON-1  = SON - 1.
           COMPUTE SONZ-1 = SONZ - 1   PERFORM EKRAN.      PERFORM E.
       Z.
           IF YO = 53  MOVE 0 TO YO  GO C.
           IF YO = 52  MOVE 0 TO YO  GO D.
           IF YO = 27  MOVE 0 TO YO  GO SON.
      *    IF YO = 30  MOVE 0 TO YO  GO D.
       Z1.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF K = 1 DISPLAY "Fatura hazçrlama.                    
      -"            "    LINE 25 POSITION 1 LOW.
           IF K = 2 DISPLAY
             " Cari Hesap Kartç Hazçrlama.    " LINE 25 POSITION 1 LOW.
           IF K = 3 DISPLAY
             " Cari Hareket Kartç Hazçrlama.   " LINE 25 POSITION 1 LOW.
           IF K = 4 DISPLAY
             " Raporlar.              
      -"          " LINE 25 POSITION 1 LOW.
      *    IF K = 5 DISPLAY
      *      " MÅüteri Boya òülemleri, Randevu, Haber Servisi        "
      *       LINE 25 POSITION 1 LOW.
           IF K = 5 DISPLAY
           " Personel Avans, Geliü-Gidiü, Personel Tançtma
      -"  ."     LINE 25 POSITION 1 LOW.
           IF K = 6 DISPLAY 
           " Banka òülemleri .
      -"  ."     LINE 25 POSITION 1 LOW.
           IF K = 7 DISPLAY
           " örÅn òülem Tançtçm òülemleri.
      -"  ."     LINE 25 POSITION 1 LOW.
           IF K = 8 DISPLAY
           " örÅn òülem Hareketleri Ekleme-DÅzeltme.
      -"  .    "     LINE 25 POSITION 1 LOW.
           IF K = 9  DISPLAY 
           " Genel Bilgiler
      -"  .    "     LINE 25 POSITION 1 LOW.
           IF K = 10 DISPLAY 
           " Sabit Bilgiler
      -"  .   "     LINE 25 POSITION 1 LOW.
           IF K = 11 DISPLAY 
           " Data Bilgileri Diske ve Diskete Yedekleme.
      -"  .   "     LINE 25 POSITION 1 LOW.
           IF K = 12 DISPLAY " Programdan Äçkçü .                  
      -"          "   LINE 25 POSITION 1 LOW.
           COMPUTE K1 = K + 7.
       Z2.
      *    DISPLAY K LINE 22 REVERSE
           ACCEPT AL LINE 25 POSITION 78 TAB OFF NO BEEP 
                  ON EXCEPTION YO GO AAA.
       AAA.
           IF YO = 53  GO C.
           IF YO = 52  GO D.
           IF YO = 13  GO B.
	   IF YO = 15  GO KUR-1.
	   IF YO = 17  GO SIF.
	   IF YO = 10  GO KSEC.
	   IF YO = 8   GO BILGI.
           IF K  = 22  GO SON.
       C.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 28 CONTROL CONTROL-VALUE.
           IF K > SON-1 MOVE 1 TO K        PERFORM E
              ELSE       ADD 1 TO K        PERFORM E.
           GO Z1.
       D.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 28 CONTROL CONTROL-VALUE.
           IF K < 2  MOVE SON TO K         PERFORM E
              ELSE   SUBTRACT 1 FROM K     PERFORM E.
           GO Z1.
       B.
      *     ACCEPT DEMO LINE 23 UPDATE REVERSE
           IF K = 1 GO FATI.
           IF K = 2 GO CARI.
           IF K = 3 GO MUSTERI.
           IF K = 4 GO RAPOR.
      *    IF K = 5 GO BOYA.
           IF K = 5 GO GARSON.
           IF K = 6 GO BANKAX.
           IF K = 7  GO HES-NO.
           IF K = 8  GO STOK.
           IF K = 9  GO GENEL.
           IF K = 10 GO DEVIR.
           IF K = 11 GO YEDEKLE.
           IF K = 12 GO son.
       E.
           COMPUTE K1 = K + 7.
           MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 28 REVERSE
                   CONTROL CONTROL-VALUE.
       EKRAN.
           Move " Fatura              " to SEC(1).
           Move " Cari Hesap Hareket  " to SEC(2).
           Move " Cari Hesap Tançtçm  " to SEC(3).
           Move " Raporlar            " to SEC(4).
           Move " Personel òülemleri  " to SEC(5).
           Move " Banka    òülemleri  " to SEC(6).
           Move " örÅn-òülem Tançtçm  " to SEC(7).
           Move " örÅn-òülem Hareket  " to SEC(8).
           Move " Genel Bilgiler      " to SEC(9).
           Move " Devir               " to SEC(10).
           Move " Yedekleme           " to SEC(11).
           Move " Äçkçü               " to SEC(12).
       FATI.
           GO FIS.
       HES-NO.
           CALL "HES-NO" USING DEMO. CANCEL "HES-NO". GO AL1.
       GARSON.
           go garson1.
       BANKAX.
           GO BANKA1.

       CARI.
           CALL "CARI" USING DEMO.   CANCEL "CARI".   GO AL1.
       MUSTERI.
           CALL "MUSTERI" USING DEMO.  CANCEL "MUSTERI".  GO AL1.
       STOK.
           CALL "STOK" USING DEMO.       CANCEL "STOK". GO AL1.
       DEVIR.
           CALL "DEVIR" USING DEMO.       CANCEL "DEVIR". GO AL1.
       KUR-1.
           CALL "ME-KES"     CANCEL "ME-KES". GO AL1.
       SIF.
           CALL "SIF"        CANCEL "SIF".    GO AL1.
       SIL.   
           MOVE 1 TO KK
           PERFORM SIL1 VARYING SAT FROM 7 BY 1 UNTIL SAT = 23.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           GO K.
       SIL1.
           DISPLAY "                         " LINE SAT POSITION 50 LOW.
       SIL-G.   
           PERFORM SIL11 VARYING SAT FROM 11 BY 1 UNTIL SAT = 26.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           GO K.
       SIL11.
           DISPLAY "                        " LINE SAT POSITION 51 LOW.
       BIM2.
           CALL "ISME".          CANCEL "ISME".        GO AL1.


      *          GENEL BòLGò
 
       GENEL.
      *    DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE  9 POSITION 51 LOW 
      *               CIZ LINE  9 POSITION 52 LOW
      *            SAGUST LINE  9 POSITION 67 LOW 
      *            SAGALT LINE 15 POSITION 67 LOW 
      *            SOLALT LINE 15 POSITION 51 LOW 
      *               CIZ LINE 15 POSITION 52 LOW.
      *    PERFORM CIZM VARYING SAT FROM 10 BY 1 UNTIL SAT = 15.
      *    GO MAAS.
      *    DISPLAY GRF5A LINE SAT POSITION 51 LOW
      *            GRF5A LINE SAT POSITION 67 LOW.
      * MAAS.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY 
            " Genel Bilgiler   " LINE 17 POSITION 50 
                CONTROL CONTROL-VALUE
            " Sabit Bilgi      " LINE 18 POSITION 50 
                CONTROL CONTROL-VALUE
            " Kurum Aá         " LINE 19 POSITION 50 
                CONTROL CONTROL-VALUE
            " Fatura Kaßçt Ayar" LINE 20 POSITION 50 
                CONTROL CONTROL-VALUE.

           PERFORM GEKRANM.           PERFORM GEM.
       GZM.
           IF YO = 53  MOVE 0 TO YO  GO GCM.
           IF YO = 52  MOVE 0 TO YO  GO GDM.
       GZ1M.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY "
      -"                "    LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY "
      -"                "    LINE 25 POSITION 1 LOW.
           IF KK = 3 DISPLAY
             "  
      -"                "    LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 16.
       Z2M.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
               GO GAM.
       GAM.
           IF YO = 53  GO GCM.
           IF YO = 52  GO GDM.
           IF YO = 13  GO GBM.
           IF YO = 27  MOVE 0 TO YO   GO SIL.
           IF K  = 20  GO SON.
       GCM.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECB(KK) LINE K1 POSITION 50 CONTROL 
               CONTROL-VALUE
           IF KK > 3   MOVE 1 TO KK  PERFORM GEM  ELSE  ADD 1 TO KK
               PERFORM GEM.
           GO GZ1M.
       GDM.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECB(KK) LINE K1 POSITION 50 CONTROL 
               CONTROL-VALUE
           IF KK < 2 MOVE 4 TO KK  PERFORM GEM  ELSE  SUBTRACT 1 FROM KK
              PERFORM GEM.
           GO GZ1M.
       GBM.
           IF KK = 1 GO BILGI.
           IF KK = 2 GO SABIT.
           IF KK = 3 GO KAC.
           IF KK = 4 GO YAZ-AYAR.
       GEM.
           COMPUTE K1 = KK + 16.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECB(KK) LINE K1 POSITION 50 REVERSE 
                   CONTROL CONTROL-VALUE.
       GEKRANM.
           MOVE " Genel Bilgiler   " TO SECB(1).
           MOVE " Sabit Bilgi      " TO SECB(2).
           MOVE " Kurum Aá         " TO SECB(3).
           MOVE " Fatura Kaßçt Ayar" TO SECB(4).
       BILGI.
           MOVE 1 TO FF-CINS.   CALL "BILGI".    CANCEL "BILGI".
           PERFORM AL1 THRU K.           GO GENEL.
       SABIT.
           MOVE 2 TO FF-CINS.  CALL "SABIT".        CANCEL "SABIT".
           PERFORM AL1 THRU K.           GO GENEL.
       YAZ-AYAR.
           MOVE 3 TO FF-CINS.  CALL "YAZ-AYAR".   CANCEL "YAZ-AYAR".
           PERFORM AL1 THRU K.           GO GENEL.
       KAC.
           MOVE 4 TO FF-CINS.  CALL "KAC".         CANCEL "KAC".
	   PERFORM AL1 THRU K.     GO GENEL.

       FIS.
      *    DISPLAY SEC(K) LINE K1 POSITION 28 LOW.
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
      *    DISPLAY GRF5A LINE SAT POSITION 51 LOW GRF5A LINE SAT POSITION 67 LOW.
       MAAS.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY " Satçü " LINE 8  POSITION 50  CONTROL
              CONTROL-VALUE
                   " Alçü  " LINE 9  POSITION 50  CONTROL
              CONTROL-VALUE .
      *            " Satçü Rapor     " LINE 10 POSITION 50  CONTROL
      *       CONTROL-VALUE
      *            " Alçü  Rapor     " LINE 11 POSITION 50  CONTROL
      *       CONTROL-VALUE.
      *            "         " LINE 11 POSITION 53  CONTROL
      *       CONTROL-VALUE.
       CUM.
       KM.
           PERFORM EKRANM.           PERFORM EM.
       ZM.
           IF YO = 53 MOVE 0 TO YO GO CM.
           IF YO = 52 MOVE 0 TO YO GO DM.
      *    IF YO = 30 MOVE 0 TO YO GO D.
       Z1M.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY "Satçü Fatura hazçrlama.                    
      -"                "    LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY "Alçü Fatura hazçrlama .                   
      -"                "    LINE 25 POSITION 1 LOW.
           IF KK = 3 DISPLAY
             "  
      -"                " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 7.
       Z2M.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO AM.
       AM.
           IF YO = 53  GO CM.
           IF YO = 52  GO DM.
           IF YO = 13  GO BM.
           IF YO = 27  MOVE 0 TO YO   GO SIL.
           IF K  = 20  GO SON.
       CM.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 50 CONTROL
               CONTROL-VALUE
           IF KK > 1 MOVE 1 TO KK PERFORM EM ELSE ADD 1 TO KK
               PERFORM EM.
           GO Z1M.
       DM.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 50  CONTROL 
               CONTROL-VALUE
           IF KK < 2  MOVE 2 TO KK  PERFORM EM  ELSE  SUBTRACT 1 FROM KK
              PERFORM EM.
           GO Z1M.
       BM.
           IF KK = 1 GO MAHSUP.
           IF KK = 2 GO TEDIYE.
       EM.
           COMPUTE K1 = KK + 7.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY SECZ(KK) LINE K1 POSITION 50 REVERSE 
                   CONTROL CONTROL-VALUE.
       EKRANM.
           MOVE " Satçü       " TO SECZ(1).
           MOVE " Alçü        " TO SECZ(2).
       MAHSUP.
           MOVE 1 TO FF-CINS.
           CALL "FATI" USING FF-CINS DEMO.  CANCEL "FATI".
           PERFORM AL1 THRU K.           GO FIS.
       TEDIYE.
           MOVE 2 TO FF-CINS.
           CALL "FATI"  USING FF-CINS DEMO.    CANCEL "FATI".
           PERFORM AL1 THRU K.           GO FIS.
       S-RAPOR.
           MOVE 3 TO FF-CINS.
           CALL "FATI"  USING FF-CINS DEMO.    CANCEL "FATI".
           PERFORM AL1 THRU K.           GO FIS.
       A-RAPOR.
           MOVE 4 TO FF-CINS.
           CALL "FATI"  USING FF-CINS DEMO.    CANCEL "FATI".
           PERFORM AL1 THRU K.           GO FIS.

       RAPOR.
      *     ACCEPT AL LINE 1 UPDATE
	   DISPLAY SEC(K) LINE K1 POSITION 28 REVERSE
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           move 11 TO BAS   MOVE 21 TO ALT
           COMPUTE BAS1 = BAS + 1. MOVE BAS TO SAT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 51 CONTROL CONTROL-VALUE
               CIZ1 LINE BAS POSITION 52 CONTROL CONTROL-VALUE
             SAGUST LINE BAS POSITION 70 CONTROL CONTROL-VALUE
             SAGALT LINE ALT POSITION 70 CONTROL CONTROL-VALUE
             SOLALT LINE ALT POSITION 51 CONTROL CONTROL-VALUE
               CIZ1 LINE ALT POSITION 52 CONTROL CONTROL-VALUE.
	   PERFORM R-CIZA12 VARYING SAT FROM BAS1 BY 1 UNTIL SAT = ALT.
	   GO R-GOST.
       R-CIZA12.
	   DISPLAY GRF5A LINE SAT POSITION 51 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 70 CONTROL CONTROL-VALUE.
       R-GOST.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY
            " Envanter         " LINE 12 POSITION 52 LOW CONTROL
              CONTROL-VALUE
            " Envanter 2       " LINE 13 POSITION 52 LOW CONTROL
              CONTROL-VALUE
            " GÅnlÅk Kasa Rapor" LINE 14 POSITION 52 LOW CONTROL
              CONTROL-VALUE
            " MÅüteri òülem    " LINE 15 POSITION 52 LOW CONTROL
              CONTROL-VALUE
            " Personel òülem   " LINE 16 POSITION 52 LOW CONTROL
              CONTROL-VALUE
            " GÅnlÅk Satçü-Alçü" LINE 17 POSITION 52 LOW
              CONTROL CONTROL-VALUE
            " örÅn-òülem       " LINE 18 POSITION 52 LOW
              CONTROL CONTROL-VALUE
            " Cari ôzet        " LINE 19 POSITION 52 LOW
              CONTROL CONTROL-VALUE
            " örÅn-òülem ôzet  " LINE 20 POSITION 52 LOW
              CONTROL CONTROL-VALUE.
       R-KMA.
	   PERFORM R-EKRAN.             PERFORM R-EMA.
       R-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1   DISPLAY 
	    " Yçllçk Envanter örÅn(Stok) Hareket kayçtlarçna gîre.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 2   DISPLAY 
	    " Yçllçk Envanter Faturaya gîre.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 3   DISPLAY 
	    " GÅnlÅk Kasa Rapor       
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 4   DISPLAY 
	    " MÅüteri òülem Raporu.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 5   DISPLAY
	    " Personel òülem Raporu.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 6   DISPLAY
	    " GÅnlÅk Satçü-Alçü Raporu.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 7   DISPLAY
	    " örÅn-òülem Raporu.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 8   DISPLAY
	    " Cari Raporu.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 9   DISPLAY
	    " örÅn-òülem ôzet Raporu.
      -"            " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       R-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO R-AMA.
       R-AMA.
	   IF YO = 10 or 53  GO R-CMA.
	   IF YO = 14 OR 52  GO R-DMA.
	   IF YO = 13 GO R-BMA.
	   IF YO = 27 MOVE 0 TO YO  GO SIL.
	   IF KK = 22 GO SON.
       R-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECB(KK) LINE K1 POSITION 52 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK > 8 MOVE 1 TO KK           PERFORM R-EMA
	       ELSE  ADD 1 TO KK            PERFORM R-EMA.
	   GO R-Z1MA.
       R-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECB(KK) LINE K1 POSITION 52 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 9 TO KK                 PERFORM R-EMA
	      ELSE   SUBTRACT 1 FROM KK           PERFORM R-EMA.
	   GO R-Z1MA.
       R-BMA.
	   IF KK = 1  GO ENVA.
	   IF KK = 2  GO EN.
	   IF KK = 3  GO RAPORG.
	   IF KK = 4  GO RAPORA.
	   IF KK = 5  GO RAPOR2.
	   IF KK = 6  GO RAPOR3.
	   IF KK = 7  GO RAPOR4.
	   IF KK = 8  GO C-RAPOR.
	   IF KK = 9  GO ST-RAPOR.
       R-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECB(KK) LINE K1 POSITION 52 REVERSE
                    CONTROL CONTROL-VALUE.
       R-EKRAN.
           Move " Envanter         " to SECB(1).
           Move " Envanter 2       " to SECB(2).
           Move " GÅnlÅk Kasa Rapor" to SECB(3).
           Move " MÅüteri òülem    " to SECB(4).
           Move " Personel òülem   " to SECB(5).
           Move " GÅnlÅk Satçü-Alçü" to SECB(6).
           Move " örÅn-òülem       " to SECB(7).
           Move " Cari ôzet        " to SECB(8).
           Move " ÅrÅn-òülem ôzet  " to SECB(9).
       EN.
           CALL "EN" .   CANCEL "EN".
           PERFORM AL1 THRU K.         GO RAPOR.
       ENVA.
           CALL "ENVA" .   CANCEL "ENVA".
           PERFORM AL1 THRU K.         GO RAPOR.
       RAPORg.
           CALL "G-RAPOR" .   CANCEL "G-RAPOR".
           PERFORM AL1 THRU K.         GO RAPOR.
       RAPORA.
           CALL "RAPOR3" .   CANCEL "RAPOR3".
           PERFORM AL1 THRU K.         GO RAPOR.
       RAPOR2.
           CALL "RAPOR4".   CANCEL "RAPOR4".
           PERFORM AL1 THRU K.         GO RAPOR.
       RAPOR3.
           CALL "RAPOR".   CANCEL "RAPOR".
           PERFORM AL1 THRU K.         GO RAPOR.
       RAPOR4.
           CALL "RAPOR2".   CANCEL "RAPOR2".
           PERFORM AL1 THRU K.         GO RAPOR.
       C-RAPOR.
           CALL "C-RAPOR".             CANCEL "C-RAPOR". 
           PERFORM AL1 THRU K.         GO RAPOR.
       ST-RAPOR.
           CALL "ST-RAPOR".          CANCEL "ST-RAPOR".  
           PERFORM AL1 THRU K.         GO RAPOR.


       GARSON1.
	   DISPLAY SEC(K) LINE K1 POSITION 28 REVERSE
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           move 13 TO BAS   MOVE 17 TO ALT
           COMPUTE BAS1 = BAS + 1. MOVE BAS TO SAT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 51 CONTROL CONTROL-VALUE
               CIZ22 LINE BAS POSITION 52 CONTROL CONTROL-VALUE
              SAGUST LINE BAS POSITION 74 CONTROL CONTROL-VALUE
              SAGALT LINE ALT POSITION 74 CONTROL CONTROL-VALUE
              SOLALT LINE ALT POSITION 51 CONTROL CONTROL-VALUE
               CIZ22 LINE ALT POSITION 52 CONTROL CONTROL-VALUE.
	   PERFORM G-CIZA12 VARYING SAT FROM BAS1 BY 1 UNTIL SAT = ALT.
	   GO G-GOST.
       G-CIZA12.
	   DISPLAY GRF5A LINE SAT POSITION 51 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 74 CONTROL CONTROL-VALUE.
       G-GOST.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY
           " Personel Geliü-Gidiü" LINE 14 POSITION 52 LOW CONTROL 
              CONTROL-VALUE
           " Personel Avans      " LINE 15 POSITION 52 LOW CONTROL
               CONTROL-VALUE
           " Personel Bilgileri  " LINE 16 POSITION 52 LOW
              CONTROL CONTROL-VALUE.
       G-KMA.
	   PERFORM G-EKRAN.             PERFORM G-EMA.
       G-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1   DISPLAY 
           " Personel Geliü-Gidiü Saatleri
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 2   DISPLAY
           " Personel Avans Giriü     
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 3   DISPLAY
           " Personel Bilgileri òlave-DÅzeltme
      -"            " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       G-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO G-AMA.
       G-AMA.
	   IF YO = 10 or 53  GO G-CMA.
	   IF YO = 14 OR 52  GO G-DMA.
	   IF YO = 13 GO G-BMA.
	   IF YO = 27 MOVE 0 TO YO  GO SIL.
	   IF KK = 22 GO SON.
       G-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SEC(KK) LINE K1 POSITION 52 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK > 2 MOVE 1 TO KK           PERFORM G-EMA
	       ELSE  ADD 1 TO KK            PERFORM G-EMA.
	   GO G-Z1MA.
       G-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SEC(KK) LINE K1 POSITION 52 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 3 TO KK                 PERFORM G-EMA
	      ELSE   SUBTRACT 1 FROM KK           PERFORM G-EMA.
	   GO G-Z1MA.
       G-BMA.
	   IF KK = 1  GO GEL-GID.
	   IF KK = 2  GO AVANS.
	   IF KK = 3  GO GARSON2.
       G-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SEC(KK) LINE K1 POSITION 52 REVERSE
                   CONTROL CONTROL-VALUE.
       G-EKRAN.
           Move " Personel Geliü-Gidiü " to SEC(1).
           Move " Personel Avans       " to SEC(2).
           Move " Personel Bilgileri   " to SEC(3).
       GEL-GID.
           CALL "ZAMAN" USING DEMO. CANCEL "ZAMAN".
           PERFORM AL1 THRU K.         GO GARSON1.
       AVANS.
           CALL "AVANS" USING DEMO. CANCEL "AVANS".
           PERFORM AL1 THRU K.         GO GARSON1.
       GARSON2.
           CALL "GARSON" USING DEMO. CANCEL "GARSON".
           PERFORM AL1 THRU K.         GO GARSON1.

       BANKA1.
	   DISPLAY SEC(K) LINE K1 POSITION 28 REVERSE
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           move 14 TO BAS   MOVE 17 TO ALT
           COMPUTE BAS1 = BAS + 1. MOVE BAS TO SAT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 51 CONTROL CONTROL-VALUE
                     CIZ4 LINE BAS POSITION 52 CONTROL CONTROL-VALUE
                   SAGUST LINE BAS POSITION 72 CONTROL CONTROL-VALUE
                   SAGALT LINE ALT POSITION 72 CONTROL CONTROL-VALUE
                   SOLALT LINE ALT POSITION 51 CONTROL CONTROL-VALUE
                     CIZ4 LINE ALT POSITION 52 CONTROL CONTROL-VALUE.
	   PERFORM BN-CIZA12 VARYING SAT FROM BAS1 BY 1 UNTIL SAT = ALT.
	   GO BN-GOST.
       BN-CIZA12.
	   DISPLAY GRF5A LINE SAT POSITION 51 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 72 CONTROL CONTROL-VALUE.
       BN-GOST.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY
           " Banka Hareket Kartç" LINE 15 POSITION 52 LOW CONTROL 
              CONTROL-VALUE
           " Banka Tançtçm      " LINE 16 POSITION 52 LOW CONTROL
               CONTROL-VALUE.
      *    " Personel Bilgileri  " LINE 17 POSITION 52 LOW
      *       CONTROL CONTROL-VALUE.
       BN-KMA.
	   PERFORM BN-EKRAN.             PERFORM BN-EMA.
       BN-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1   DISPLAY 
	    " Banka òülemlerini iüleme.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 2   DISPLAY
	    " Banka Tançmlama.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 3   DISPLAY
	    "
      -"            " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       BN-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO BN-AMA.
       BN-AMA.
      *    IF YO = 53 GO BN-CMA.
      *    IF YO = 52 GO BN-DMA.
	   IF YO = 10 or 53  GO BN-CMA.
	   IF YO = 14 OR 52  GO BN-DMA.
	   IF YO = 13 GO BN-BMA.
	   IF YO = 27 MOVE 0 TO YO  GO SIL.
	   IF KK = 22 GO SON.
       BN-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECY(KK) LINE K1 POSITION 52 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK > 1 MOVE 1 TO KK           PERFORM BN-EMA
	       ELSE  ADD 1 TO KK            PERFORM BN-EMA.
	   GO BN-Z1MA.
       BN-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECY(KK) LINE K1 POSITION 52 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 2 TO KK                 PERFORM BN-EMA
	      ELSE   SUBTRACT 1 FROM KK           PERFORM BN-EMA.
	   GO BN-Z1MA.
       BN-BMA.
	   IF KK = 1  GO KREDI.
	   IF KK = 2  GO BANKA.
       BN-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECY(KK) LINE K1 POSITION 52 REVERSE
                   CONTROL CONTROL-VALUE.
       BN-EKRAN.
           Move " Banka Hareket Kartç" to SECY(1).
           Move " Banka Tançtçm      " to SECY(2).
       KREDI.
           CALL "BANKA" . CANCEL "BANKA".
           PERFORM AL1 THRU K.         GO BANKA1.
       BANKA.
           CALL "B-TANIM" . CANCEL "B-TANIM".
           PERFORM AL1 THRU K.         GO BANKA1.


       BOYA.
	   DISPLAY SEC(K) LINE K1 POSITION 28 REVERSE
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           move 12 TO BAS   MOVE 19 TO ALT
           COMPUTE BAS1 = BAS + 1. MOVE BAS TO SAT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 51 CONTROL CONTROL-VALUE
               CIZ4 LINE BAS POSITION 52 CONTROL CONTROL-VALUE
             SAGUST LINE BAS POSITION 72 CONTROL CONTROL-VALUE
             SAGALT LINE ALT POSITION 72 CONTROL CONTROL-VALUE
             SOLALT LINE ALT POSITION 51 CONTROL CONTROL-VALUE
               CIZ4 LINE ALT POSITION 52 CONTROL CONTROL-VALUE.
	   PERFORM B-CIZA12 VARYING SAT FROM BAS1 BY 1 UNTIL SAT = ALT.
	   GO B-GOST.
       B-CIZA12.
	   DISPLAY GRF5A LINE SAT POSITION 51 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 72 CONTROL CONTROL-VALUE.
       B-GOST.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY
           " Boya òülem        " LINE 13 POSITION 52 LOW CONTROL 
              CONTROL-VALUE
           " Boya Tançmlama    " LINE 14 POSITION 52 LOW CONTROL
               CONTROL-VALUE
           " Boya Hareket Kartç" LINE 15 POSITION 52 LOW
              CONTROL CONTROL-VALUE 
           " Haber Servisi     " LINE 16 POSITION 52 LOW CONTROL
               CONTROL-VALUE
           " Ajanda            " LINE 17 POSITION 52 LOW CONTROL
               CONTROL-VALUE 
           " Randevu           " LINE 18 POSITION 52 LOW CONTROL
               CONTROL-VALUE.

       B-KMA.
	   PERFORM B-EKRAN.             PERFORM B-EMA.
       B-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1   DISPLAY 
	    " Boya òülemlerini iüleme.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 2   DISPLAY
	    " Boya Tançmlama.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 3   DISPLAY
	    " Boya òülemleri Takip ve òüleme.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 4   DISPLAY
           " ônceden Uyarma, Haber Servisi.     
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 5   DISPLAY
	    " Ajanda iülemi.
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 6   DISPLAY
	    " MÅüteri Randevu iülemi.
      -"            " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       B-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO B-AMA.
       B-AMA.
      *    IF YO = 53 GO BN-CMA.
      *    IF YO = 52 GO BN-DMA.
	   IF YO = 10 or 53  GO B-CMA.
	   IF YO = 14 OR 52  GO B-DMA.
	   IF YO = 13 GO B-BMA.
	   IF YO = 27 MOVE 0 TO YO  GO SIL.
	   IF KK = 22 GO SON.
       B-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECY(KK) LINE K1 POSITION 52 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK > 5 MOVE 1 TO KK           PERFORM B-EMA
	       ELSE  ADD 1 TO KK            PERFORM B-EMA.
	   GO B-Z1MA.
       B-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECY(KK) LINE K1 POSITION 52 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 6 TO KK                 PERFORM B-EMA
	      ELSE   SUBTRACT 1 FROM KK           PERFORM B-EMA.
	   GO B-Z1MA.
       B-BMA.
	   IF KK = 1  GO BOYA1.
	   IF KK = 2  GO BOYA2.
	   IF KK = 3  GO BOYA3.
           IF KK = 4  GO HABER.
           IF KK = 5  GO AJANDA.
           IF KK = 6  GO RANDEVU.
       B-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECY(KK) LINE K1 POSITION 52 REVERSE
                   CONTROL CONTROL-VALUE.
       B-EKRAN.
           Move " Boya òülem        " to SECY(1).
           Move " Boya Tançmlama    " to SECY(2).
           Move " Boya Hareket Kartç" to SECY(3).
           Move " Haber Servisi     " to SECY(4).
           Move " Ajanda            " to SECY(5).
           Move " Randevu           " to SECY(6).
       BOYA1.
           CALL "BOYA" .   CANCEL "BOYA".
           PERFORM AL1 THRU K.         GO BOYA.
       BOYA2.
           CALL "BOYATANI".   CANCEL "BOYATANI".
           PERFORM AL1 THRU K.         GO BOYA.
       BOYA3.
           CALL "B-HARE".   CANCEL "B-HARE".
           PERFORM AL1 THRU K.         GO BOYA.
       AJANDA.
           CALL "AJANDA". CANCEL "AJANDA".
           PERFORM AL1 THRU K.         GO BOYA.
       RANDEVU.
           CALL "RANDEVU". CANCEL "RANDEVU".
           PERFORM AL1 THRU K.         GO BOYA.
       HABER.
           CALL "HABER" . CANCEL "HABER". 
           PERFORM AL1 THRU K.         GO BOYA.


       YEDEKLE.
	   DISPLAY SEC(K) LINE K1 POSITION 28 REVERSE
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           move 18 TO BAS   MOVE 21 TO ALT
           COMPUTE BAS1 = BAS + 1.
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
               CIZ2 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
             SAGUST LINE BAS POSITION 64 CONTROL CONTROL-VALUE
             SAGALT LINE ALT POSITION 64 CONTROL CONTROL-VALUE
             SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
               CIZ2 LINE ALT POSITION 53 CONTROL CONTROL-VALUE.
	   PERFORM D-CIZA12 VARYING SAT FROM BAS1 BY 1 UNTIL SAT = ALT.
	   GO D-GOST.
       D-CIZA12.
	   DISPLAY GRF5A LINE SAT POSITION 52 
		 CONTROL CONTROL-VALUE
             GRF5A LINE SAT POSITION 64 CONTROL CONTROL-VALUE.
       D-GOST.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY
            "Hard Diske " LINE 19 POSITION 53 LOW
		 CONTROL CONTROL-VALUE
            "Diskete    " LINE 20 POSITION 53 LOW
		 CONTROL CONTROL-VALUE.
       D-CUMA.
	   move "Hard Diske "  TO SECA(1).
	   move "Diskete    "  TO SECA(2).
	   MOVE 1 TO KK.
       D-KMA.
	   PERFORM D-EKRAN.             PERFORM D-EMA.
       D-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY 
	    " Hard Diske Bilgileri Yedekleme.         
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY 
	    " Diskete Bilgileri Yedekleme. 
      -"            " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       D-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO D-AMA.
       D-AMA.
	   IF YO = 10 GO D-CMA.
	   IF YO = 14 GO D-DMA.
	   IF YO = 13 GO D-BMA.
	   IF YO = 27 MOVE 0 TO YO  GO SIL-G.
	   IF KK = 22 GO SON.
       D-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK > 1 MOVE 1 TO KK           PERFORM D-EMA
	       ELSE  ADD 1 TO KK            PERFORM D-EMA.
	   GO D-Z1MA.
       D-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 2 TO KK                 PERFORM D-EMA
	      ELSE  SUBTRACT 1 FROM KK           PERFORM D-EMA.
	   GO D-Z1MA.
       D-BMA.
	   IF KK = 1 GO DISK.
	   IF KK = 2 GO DISKET.
       D-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
       D-EKRAN.
	   move "Hard Diske "  TO SECA(1).
	   move "Diskete    "  TO SECA(2).
       DISK.
	   CALL "DISK".            CANCEL "DISK".
	   MOVE 8 TO K.           PERFORM AL1 THRU K.
	   MOVE 1 TO KK.	   GO YEDEKLE.
       DISKET.
	   CALL "DISKET".          CANCEL "DISKET".
	   MOVE 8 TO K.	   PERFORM AL1 THRU K.
	   MOVE 1 TO KK.	   GO YEDEKLE.
       KSEC.
	   CALL "KSEC".           CANCEL "KSEC".
	   MOVE 3 TO K.
      *     PERFORM H7 THRU M7.
      *    PERFORM AL1 THRU K.
	   OPEN INPUT BASLIK.     MOVE 1 TO BAS-KEY I.
	   READ BASLIK.
	   CLOSE BASLIK.          GO KR.

       SON.
	   DISPLAY " " LINE 1 ERASE
	     " www.BilgiYAZILIM.com "  LINE 6 POSITION 2 reverse
            " Tel : (0312) 230 23 32, Fax: 231 24 53                "
               LINE 8 POSITION 2 LOW
            " C.Tel: 0522-215 21 00, 0533-764 50 77, 0542-214 05 38 "
               LINE 9 POSITION 2 LOW
            " TÅm haklarç Saklçdçr. " LINE 15 POSITION 10 LOW
            " òzinsiz Baüka bir bilgisayara kopyalanamaz. "
                 LINE 17 POSITION 10 LOW
            " Sorunlarçnçzç Acilen Bildiriniz.            "
                 LINE 18 POSITION 10 LOW
            "    Yedekleme Yapmayç Unutmayçnçz.           "
                 LINE 20 POSITION 10 LOW BLINK
	   STOP RUN.
       SON1.
	   DISPLAY " " LINE 1 ERASE
	     " www.BilgiYAZILIM.com.tr "  LINE 6 POSITION 20 reverse
            "Tel : (0312) 230 23 32, Fax: 231 24 53, C.Tel : 0542- 214 0
      -"5 38 " LINE 8 POSITION 1
            "C.Tel: 0533-764 50 77, 0522-215 21 00 " LINE 9 POSITION 1
             " TÅm haklarç Saklçdçr. " LINE 15 POSITION 20 LOW
             " òzinsiz Baüka bir bilgisayara kopyalanamaz. "
               LINE 17 POSITION 20 LOW
             "*** Yetkisiz Kullançm. ûifre òsteyiniz.  ***"
	       LINE 20 POSITION 2 LOW BLINK.
	   STOP RUN.
