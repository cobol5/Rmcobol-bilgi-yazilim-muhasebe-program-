       IDENTIFICATION DIVISION.
       PROGRAM-ID.               KURUM.
       AUTHOR.             HASAN TURAN.
       INSTALLATION.        XX/XX/19XX.
       DATE-WRITTEN.        23/11/1992.
       SECURITY.          HIZMETE OZEL.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.     UNISYS.
       OBJECT-COMPUTER.     UNISYS.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
                SELECT BILGI ASSIGN TO RANDOM "BILGI.DAT"
                ORGANIZATION INDEXED               ACCESS MODE DYNAMIC
                RECORD KEY BILGI-NO                FILE STATUS HA.
       COPY "BASLIK1.CBL".
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-BASLIK.CBL".
       COPY "FD-BILGI.CBL".
       WORKING-STORAGE SECTION.   
       77 Z-KUR-SIRA           PIC ZZZ. 
       77 Z-DEG-GUN            PIC ZZ.
       77 Z-DEG-AY             PIC ZZ.
       77 Z-DEG-YIL            PIC ZZZZ.
       77 Z-KDV1               PIC ZZ.ZZ.
       77 O-KOD                PIC XXXXXXXX.
       77 Z-YAN-ODE-KAT        PIC ZZZZ.
       77 Z-TAB-AYLIK-KAT      PIC Z(5).
       77 Z-EM-SAN-SAHIS       PIC ZZ.
       77 Z-EM-SAN-KURUM       PIC ZZ.
       77 Z-AFET-BOL-TAZ       PIC Z(9).
       77 Z-TAS-KISI-PAYI      PIC ZZ.
       77 Z-TAS-KURUM-PAYI     PIC ZZ.
       77 Z-DAMGA                 PIC ZZ.ZZ.
       77 Z-SAV-SAN-BILET         PIC ZZZZ.ZZ.
       77 Z-DAMGA-SINIR1           PIC ZZZ,ZZZ,ZZZ,ZZZ.
       77 Z-DAMGA-SINIR2           PIC ZZZ,ZZZ,ZZZ,ZZZ.
       77 Z-DAMGA-SINIR3           PIC ZZZ,ZZZ,ZZZ,ZZZ.
       77 Z-VER-IADE-ORAN1        PIC ZZ.
       77 Z-VER-IADE-MIK2         PIC Z(8).
       77 Z-VER-IADE-ORAN2        PIC ZZ.
       77 Z-VER-IADE-MIK3         PIC Z(8).
       77 Z-VER-IADE-ORAN3        PIC ZZ.
       77 Z-VER-IADE-MIK4         PIC Z(8).
       77 Z-KIDEM-TUT-CARPAN      PIC ZZ.
       77 Z-DAMGA-VER-ORA1        PIC ZZ.ZZ.
       77 Z-DAMGA-VER-ORA2        PIC ZZ.ZZ.
       77 Z-DAMGA-VER-ORA3        PIC ZZ.ZZ.

       77 Z-KDV4                  PIC ZZ.Z.
       77 BIL-NO                  PIC 999. 
       77 CIZ                     PIC X(80) VALUE ALL "ƒ".
       77 HA                      PIC XX.
       77 SW                      PIC 99. 
       77 SW1                     PIC 999 VALUE 0. 
       77 SECIM                   PIC 9.
       77 SECIM1                  PIC 99.
       77 CEVAP                   PIC A.
       77 CEVAP1                  PIC 9(3) VALUE 0.
       77 ISIM1                   PIC A(8).
       77 SAY10                   PIC 9    VALUE 0. 
       77 Z-O-KOD                 PIC ZZZZ.
       77 Z-BASLIK1               PIC X(30).
       77 Z-BASLIK3               PIC X(30).
       77 ALAN                    PIC 99.
       77 NAME1                   PIC X(5).
       77 DATE-1                  PIC XX/XX/XX.
       77 DAY-1                   PIC 99/999.
       77 TIME-1                  PIC XXBXXBXX.
       77 N                       PIC 99.
       COPY "RENK.CBL".
       PROCEDURE DIVISION.
       DECLARATIVES.
       BAS1 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON BILGI BASLIK.
       BAS2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       GIRIS.
           ACCEPT DATE-1 FROM DATE.
       A.
           MOVE 1 TO ALAN.
           OPEN INPUT BASLIK.         MOVE 1 TO BAS-KEY
           READ BASLIK RECORD KEY BAS-KEY INVALID KEY GO RENK-1.
       RENK-1.
           MOVE BASLIK1 TO Z-BASLIK1. MOVE BASLIK3 TO Z-BASLIK3.
           CLOSE BASLIK.
       B1.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY "  " LINE 1 ERASE CONTROL CONTROL-VALUE.
       B2.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY  
            "           Äalçüçlan Ay / Yçl :   /     " LINE 4 POSITION 4
               LOW  CONTROL CONTROL-VALUE
            "                   Yazçcç Kod :  " LINE 5 POSITION 4 LOW
                    CONTROL CONTROL-VALUE
            "                     ôzel Kod :  " LINE 6 POSITION 4 LOW 
                     CONTROL CONTROL-VALUE
            "                    Genel KDV :  " LINE 7 POSITION 4 LOW
                    CONTROL CONTROL-VALUE
           MOVE 6 TO N.
           MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
           DISPLAY 
            " MUHASEBE                                              "
              LINE 1 POSITION 1 REVERSE CONTROL CONTROL-VALUE
            "           GENEL BòLGòLER "
              LINE 1 POSITION 55 REVERSE CONTROL CONTROL-VALUE.           
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           OPEN INPUT BILGI.
           IF HA = "35" CLOSE BILGI OPEN OUTPUT BILGI 
                        CLOSE BILGI OPEN I-O    BILGI
                        CLOSE BILGI GO 1.
           IF HA = "98" DISPLAY " " LINE 23 ERASE EOS
             " * BILGI òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI * " 
             LINE 23 POSITION 13 REVERSE
           "KOMUT SATIRINA Äçkçp 'BAKIM BILGI' yaz ve <ENTER>'a Dokununu
      -"z" LINE 24 POSITION 11 REVERSE
           "Komut Satçrçna Äçkmak iáin Ctrl+Break Tuülarçna Beraber Doku
      -"nunuz" LINE 25 POSITION 10 REVERSE
             ACCEPT CEVAP LINE 25 POSITION 78
             CLOSE BILGI
             GO CIK.
       BIL-OKU.
           READ BILGI NEXT AT END CLOSE BILGI PERFORM D1 GO 1.  
           GO BIL-OKU.
       1.
           DISPLAY " " LINE 24 ERASE EOS.
           PERFORM KAYIT.
           MOVE 1 TO ALAN.
           IF SW = 52 OR SW = 27 MOVE 0 TO SW GO CIK.
           IF SW = 53 MOVE 0 TO SW GO 2.
           IF SW = 7 MOVE 0 TO SW GO A1.
           ACCEPT CAL-AY LINE 4 POSITION 36 LOW PROMPT
                  UPDATE NO BEEP ON EXCEPTION SW GO 1.
       2.
           DISPLAY " " LINE 24 ERASE EOS
           PERFORM KAYIT.
           MOVE 2 TO ALAN.
           IF SW = 27 MOVE 0 TO SW GO 1.
           IF SW = 52 MOVE 0 TO SW GO 1.
           IF SW = 53 MOVE 0 TO SW GO 3.
           ACCEPT CAL-YIL LINE 4 POSITION 39 LOW PROMPT
                  UPDATE NO BEEP ON EXCEPTION SW GO 2 .
       3.
           DISPLAY " " LINE 24 ERASE EOS.
           PERFORM KAYIT.
           MOVE 3 TO ALAN.
           IF SW = 27  MOVE 0 TO SW GO 1.
           IF SW = 52  MOVE 0 TO SW GO 2.
           IF SW = 53  MOVE 0 TO SW GO 4.
           ACCEPT YAZ-KOD LINE 5 POSITION 36 LOW PROMPT
                  UPDATE NO BEEP ON EXCEPTION SW GO 3. 
           DISPLAY yaz-kod LINE 5 POSITION 36 LOW.
       4.
           DISPLAY " " LINE 24 ERASE EOS.
           PERFORM KAYIT.
           MOVE 4 TO ALAN.
           IF SW = 27  MOVE 0 TO SW GO 1.
           IF SW = 52  MOVE 0 TO SW GO 3.
           IF SW = 53  MOVE 0 TO SW GO 5.
           ACCEPT O-KOD   LINE 6 POSITION 36 LOW PROMPT
                  UPDATE NO BEEP ON EXCEPTION SW  GO 4. 
           MOVE O-KOD TO Z-O-KOD.
           DISPLAY O-KOD LINE 6 POSITION 36 LOW.
 
       5.
           DISPLAY " " LINE 24 ERASE EOS.
           PERFORM KAYIT.
           MOVE 5 TO ALAN.
           IF SW = 27  MOVE 0 TO SW GO 1.
           IF SW = 52  MOVE 0 TO SW GO 4.
           IF SW = 53  MOVE 0 TO SW GO 6.
           ACCEPT KDV1 LINE 7 POSITION 36 LOW PROMPT
                  UPDATE NO BEEP ON EXCEPTION SW GO 5.
           MOVE KDV1  TO Z-KDV1.
           DISPLAY Z-KDV1 LINE 7 POSITION 36 LOW.
       6.
      *     PERFORM KAYIT.
      *     DISPLAY " " LINE 24 ERASE EOS
      *        "   <ENTER>_ Kayçt ,<H/h>_ òptal     < >  "
      *        LINE 24 POSITION 21 REVERSE .
      *     ACCEPT CEVAP LINE 24 POSITION 58 PROMPT NO BEEP
      *            ON EXCEPTION SW GO 13. 
       KAY.
           MOVE 1 TO BILGI-NO.
           OPEN I-O BILGI.
       B41.
           REWRITE BIL-KAYIT INVALID KEY WRITE BIL-KAYIT.
           PERFORM HATA.
           CLOSE BILGI.
       B41A.
           IF CEVAP = "H" OR CEVAP = "h" PERFORM SIL GO 1.
       B42.    
           GO B1.
       SIL.
           DISPLAY SPACES SIZE 79 LINE 24
            "          " LINE 12 POSITION 36 
            "          " LINE 13 POSITION 36
            "          " LINE 14 POSITION 36
            "          " LINE 15 POSITION 36.
         D1.
           MOVE DAMGA-SINIR1   TO Z-DAMGA-SINIR1
           MOVE O-KOD TO Z-O-KOD.
           MOVE KDV1  TO Z-KDV1.
           DISPLAY
                     CAL-AY LINE 4 POSITION 36 LOW
                           CONTROL CONTROL-VALUE
                    CAL-YIL LINE 4 POSITION 39 LOW 
                    YAZ-KOD LINE 5 POSITION 36 LOW
                    Z-O-KOD LINE 6 POSITION 36 LOW 
                     Z-KDV1 LINE 7 POSITION 36 LOW.
       DD1.
           CLOSE BILGI.
       SILME.
           DISPLAY SPACES  LINE 24 ERASE EOS
              " *** Silinecek Bilgi No 'yu Giriniz  *** "
              LINE 24 POSITION 17 REVERSE LOW
             " <Esc>_ VAZGEÄME " LINE 25 POSITION 1 REVERSE LOW.
           DISPLAY "  S ò L M E  " LINE 25 POSITION 34 BLINK LOW.
       SL.
           ACCEPT BIL-NO LINE 12 POSITION 36 LOW PROMPT 
              NO BEEP ON EXCEPTION SW
             DISPLAY SPACES LINE 24 ERASE EOS MOVE 0 TO SW GO 1.
           IF BIL-NO = 0 GO SL.
           MOVE BIL-NO TO BILGI-NO.
           OPEN I-O BILGI.
           READ BILGI RECORD KEY BILGI-NO INVALID KEY
                DISPLAY SPACES  LINE 24 ERASE EOS
                "        Bu Sçrada Bilgi Yok ...!            "
                LINE 24 POSITION 24 LOW
             ACCEPT CEVAP LINE 24 POSITION 65 CLOSE BILGI GO SILME.
           PERFORM D1.
       SL4.
           DISPLAY SPACES LINE 24 ERASE EOS.
           DISPLAY "  KAYDI SiLMEK iSTiYORSANIZ <E>'ye BASINIZ !.. "
             LINE 24 POSITION 15 LOW BLINK.
           ACCEPT CEVAP LINE 24 POSITION 60
              PROMPT NO BEEP TAB ON EXCEPTION SW CLOSE BILGI 
              DISPLAY " " LINE 24 ERASE EOS GO 1.
           DISPLAY " " LINE 24 ERASE EOS.
           IF CEVAP = "E" OR CEVAP = "e"
                      DELETE BILGI 
                      DISPLAY " KAYIT SiLiNDi ENTER'a BASINIZ !..."
                      LINE 25 POSITION 15 LOW BLINK
                      ELSE
                      DISPLAY " KAYIT SiLiNMEDi ENTER'a BASINIZ !..."
                      LINE 25 POSITION 15 LOW BLINK.
           CLOSE BILGI.
           ACCEPT CEVAP LINE 25 POSITION 60.
           DISPLAY " " LINE 24 ERASE EOS.
           PERFORM SIL GO SILME.

       A1.
           DISPLAY " " LINE 24 ERASE EOS.
           PERFORM KAYIT.
           ACCEPT SINIR-AY LINE 8 POSITION 56 LOW PROMPT
                CONTROL CONTROL-VALUE
                  UPDATE NO BEEP ON EXCEPTION SW GO 1.
       A2.
           DISPLAY " " LINE 24 ERASE EOS
           PERFORM KAYIT.
           ACCEPT SINIR-YIL LINE 8 POSITION 59 LOW PROMPT
                  UPDATE NO BEEP ON EXCEPTION SW GO A2 .
           GO 4.


       HATA.
           DISPLAY SPACES SIZE 79 LINE 24.
           IF HA = "23" DISPLAY "  KAYIT BULUNAMADI  " 
              LINE 24 POSITION 10 REVERSE.
           IF HA = "91" DISPLAY "YAPISAL BOZUKLUK VAR"
              LINE 24 POSITION 10 REVERSE.
           IF HA = "22" DISPLAY "Bu Bilgi Daha ônce Girildi"
              LINE 24 POSITION 10 REVERSE. 
           IF HA = "24" DISPLAY "     DiSK FULL      "
              LINE 24 POSITION 10 REVERSE.
       GIT.
           IF ALAN = 0 GO CIK.
           IF ALAN = 20 GO 1.
           GO 1 2 3 DEPENDING ALAN.
       KAYIT.
           DISPLAY " " LINE 25 ERASE EOS
            "<F1>_ Kayçt " LINE 25 POSITION 1 LOW REVERSE.
           IF SW = 27 AND ALAN = 1 GO CIK.
           IF SW = 1 MOVE 0 TO SW GO KAY.        
           IF SW = 2 PERFORM SIL MOVE 0 TO SW  GO 1.
           IF SW = 22 ADD 1 TO ALAN MOVE 0 TO SW GO GIT.
           IF SW = 14 SUBTRACT 1 FROM ALAN MOVE 0 TO SW GO GIT.
       CIK.
           EXIT PROGRAM.
