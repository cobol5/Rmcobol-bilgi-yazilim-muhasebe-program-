       IDENTIFICATION DIVISION.
       PROGRAM-ID.           CARI-KART.
       AUTHOR.             HASAN TURAN.
       INSTALLATION.        15/11/1992.
       DATE-WRITTEN.        16/11/1992.
       SECURITY.          HIZMETE OZEL.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.     UNISYS.
       OBJECT-COMPUTER.     UNISYS.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       COPY "SICIL1.CBL".
       COPY "BILGI1.CBL".
       COPY "BASLIK1.CBL".
           SELECT CARI ASSIGN TO RANDOM "CARI2.DAT"
                  ORGANIZATION INDEXED      ACCESS MODE DYNAMIC
                  RECORD KEY CARI-NO
                  ALTERNATE RECORD KEY ODEME-TARIH WITH DUPLICATES
                  FILE STATUS HA.
           COPY "SOZLES1.CBL".
           SELECT GOSTERGE ASSIGN TO RANDOM "GOSTERGE"
                  ORGANIZATION INDEXED    ACCESS MODE DYNAMIC
                  RECORD KEY GOS-NO       FILE STATUS HA.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-SOZLE.CBL".
       COPY "FD-CARI2.CBL".
       FD GOSTERGE LABEL RECORD STANDARD DATA RECORD GOS-KAYIT.
       1 GOS-KAYIT.
         2 GOS-NO.
           3 DEREC        PIC 99.
           3 KADEM        PIC 99.
         2 GOST        PIC 9(4).
       COPY "FD-BASLIK.CBL".
       WORKING-STORAGE SECTION.
       1 S.
         2 SEC PIC X OCCURS 9 TIMES.
       1 ADI-K.
         2 KARSILAS PIC X OCCURS 15 TIMES.
       1 ZSEC.
         2 DEG1 PIC ZZZZ OCCURS 900 TIMES.
       1 ASAYI.
         2 SAYI1 PIC 9(4) OCCURS 900 TIMES.
       1 DIZ-AD-SOY.
         2 DIZ-TEL PIC X(10) OCCURS 900 TIMES.
         2 DIZ-AD  PIC X(23) OCCURS 900 TIMES.
       77 CEV    PIC XX.
       77 K      PIC 9999.
       77 GEL    PIC 9999.
       77 K1     PIC 9999.
       77 J      PIC 9999.
       77 J2      PIC 9999.
       77 JJJ     PIC 9999.
       77 AL      PIC X.
       77 SON         PIC 99.
       77 SON-1       PIC 99.
       77 DON         PIC 99.
       77 DON-1       PIC 99.
       77 SONZ        PIC 99.
       77 SONZ-1      PIC 99.
       77 DONZ        PIC 99.
       77 DONZ-1      PIC 99.
       77 Z-SINIF     PIC Z.
       77 SAT    PIC 999.
       77 NEY    PIC 99.
       77 Y-MEDENI             PIC X(7).

       1 ADI.
         2 AAA           PIC X OCCURS 23 TIMES.

       1 SAY.
         2 P               PIC 9 OCCURS 6 TIMES.

       77 S-SIRA-NO1         PIC 9(4).
       77 Z-SIRA-NO          PIC Z(4).
       77 YO                 PIC 99.
       77 HA                 PIC XX.
       77 SW                 PIC 99. 
       77 SECIM              PIC 9.
       77 SECIM1             PIC 9(2).
       77 Z-BORCU            PIC ZZZ,ZZZ,ZZZ,ZZZ.
       77 Z-TEMINAT-MIK      PIC ZZZ,ZZZ,ZZZ,ZZZ.
       77 CEVAP              PIC A.
       77 CIZ                PIC X(80) VALUE ALL "ƒ".
       77 DAY-1              PIC 99/999.
       77 TIME-1             PIC XXBXXBXX.
       77 KOL1               PIC 99.
       77 KOL2               PIC 99.
       77 KOL3               PIC 99.
       77 A                  PIC 99.
       77 EK-GOSTERGE        PIC 9(5).

       77 DATE-1             PIC X(6).
       01 TARIH REDEFINES DATE-1.
          02 T1-YIL                 PIC 9(2).
          02 T-AY                  PIC 9(2).
          02 T-GUN                 PIC 9(2).
       01 T-YIL.
          02 TX-YIL1                PIC 9(2).
          02 TX-YIL2                PIC 9(2).

       77 K-YIL         PIC 9999.
       77 K-AY          PIC 9999.
       77 K-GUN         PIC 9999.
       77 KT-YIL        PIC 9999.
       77 KT-AY         PIC 9999.
       77 KT-GUN        PIC 9999.
       77 MAAS-GUN      PIC 99.
       77 Z-MAAS-SIRA   PIC ZZZ.
       77 KID-AY        PIC 99.
       77 KID-GUN       PIC 99.
       77 F-YIL         PIC ZZZZ.
       77 F-AY          PIC ZZ.
       77 F-GUN         PIC ZZ.
       77 FT-GUN        PIC 99.
       77 FT-AY         PIC 99.
       77 TT-GUN        PIC 99.
       77 TT-YIL        PIC 9999.

       77 Z-YENI-GUN         PIC ZZ.
       77 Z-YENI-AY          PIC ZZ.
       77 Z-YENI-YIL         PIC ZZZZ.
       77 Z-DOGUM-GUN        PIC ZZ.
       77 Z-DOGUM-AY         PIC ZZ.
       77 Z-DOGUM-YIL        PIC ZZZZ.
       77 Z-VAKIF-UYE-NO     PIC X(11).

       77 TT-AY            PIC 99.
       77 TOP-AY           PIC 9999.
       77 DERE             PIC 99.
       77 KADE             PIC 9.
       77 ZT-YIL           PIC ZZZZ.
       77 ZT-AY            PIC ZZ.
       77 Z-SANDIK-ODEME   PIC ZZZZ,ZZZ,ZZZ.
       77 Z-ICRA-ODEME     PIC ZZZZ,ZZZ,ZZZ.
       77 Z-IKRAZ-ODEME    PIC ZZ,ZZZ,ZZZ.
       77 Z-BORC-ODEME     PIC ZZZZZ,ZZZ,ZZZ.
       77 Z-BANKA-NO       PIC X(14).
       COPY "RENK.CBL".
       PROCEDURE DIVISION.
       DECLARATIVES.
       BAS1 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON SICIL CARI BILGI
               BASLIK.
       BAS2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       BASLA.
           ACCEPT DATE-1 FROM DATE.
           MOVE T-AY   TO ZT-AY.           MOVE 19     TO TX-YIL1.
           MOVE T1-YIL TO TX-YIL2.         MOVE T-YIL  TO ZT-YIL.
           MOVE 1      TO KOL1 VERGI-IND-KOD.  
           MOVE 40     TO KOL2.            MOVE 20     TO KOL3.
           MOVE 0      TO S-SIRA-NO1

           OPEN INPUT SICIL.
           IF HA = "35" DISPLAY SPACES LINE 24 ERASE EOS
            "SICIL òSòMLò DATA DOSYASI HENöZ YOK ! BòLGò GòRòûò YAPINIZ" 
                LINE 24 POSITION 20 WITH REVERSE
              CLOSE SICIL OPEN OUTPUT SICIL 
              CLOSE SICIL OPEN I-O    SICIL.
           CLOSE SICIL.
   
       S.
           OPEN INPUT BILGI.
       OKU.
           READ BILGI NEXT AT END GO S1.
           GO OKU.
       S1.
           CLOSE BILGI.

       BASLIK.
           OPEN INPUT BASLIK.
           READ BASLIK NEXT AT END GO REN.
           CLOSE BASLIK.
       REN.
           DISPLAY 
             "  Cari Hesap Kod :                "
                LINE 5 POSITION KOL1 WITH ERASE
             BACKGROUND-COLOR IS 7
             FOREGROUND-COLOR IS 8

             "         Cari Ad :             " LINE 6 POSITION KOL1 
             "   Ticaret önvan :             " LINE 7 POSITION KOL1 
             "        Baba Adç :             " LINE 8 POSITION KOL1 
             "      Doßum Yeri :             " LINE  9 POSITION KOL1
             "    Doßum Tarihi :   /  /      " LINE 10 POSITION KOL1
             "         Adres 1 :             " LINE 11 POSITION KOL1
             "         Adres 2 :             " LINE 12 POSITION KOL1
             "      Telefonlar :             " LINE 13 POSITION KOL1
             "  Teminat Miktar :             " LINE 14 POSITION KOL1
             "  Banka Hesap No :             " LINE 15 POSITION KOL1
             "Vergi Dai./H. No :                             "
               LINE 16 POSITION KOL1 
             " Borálar Toplamç :             " LINE 17 POSITION KOL1 
           DISPLAY 
           "                                                            
      -" òûLETòCò BòLGòLERò "
             LINE 1 POSITION 1 WITH REVERSE
            FOREGROUND-COLOR IS 1
             BASLIK3 LINE 1 POSITION 2 WITH REVERSE.
           MOVE 0 TO NEY.
       S3.
           PERFORM SAYFA.
           IF SW = 27 GO CIKIS2.
           IF SW = 5 MOVE 4 TO NEY GO SIRA-NO.
      *    IF SW = 5 MOVE S-SIRA-NO1 TO S-SIRA-NO MOVE 3 TO NEY
      *       GO SIRA-NO.
           IF SW = 7  GO SILME.
           IF SW = 53 MOVE 0 TO SW GO SICIL-OKU.
           IF SW = 52 MOVE 0 TO SW GO CIKIS2.
           IF SW = 27 MOVE 0 TO SW GO S4.
       S4.
           DISPLAY " " LINE 24 ERASE EOS
            "<Esc> Äçkçü , <F7> Silme , <F10> Cari Liste , <F9> Alfabeti
      -"k Cari Liste "
              LINE 24 POSITION 1 WITH REVERSE 
            FOREGROUND-COLOR IS 4
             "<Page Down> Sonraki Kayçt, <Page Up> ônceki Kayçt "
              LINE 25 POSITION 1 LOW.
           IF SW = 10 MOVE 0 TO NEY GO SIRA-NO.
           IF SW = 9 MOVE 4 TO NEY GO SIRA-NO.
           MOVE 0 TO SW.
           MOVE SPACES TO SICIL-KAYIT.
      *    IF SW = 27 GO CIKIS2.
           ACCEPT S-SIRA-NO1 LINE 5 POSITION KOL3 LOW UPDATE
                  PROMPT NO BEEP TAB ON EXCEPTION SW GO S3.
       SICIL-OKU.
           IF S-SIRA-NO1 = 0 GO S6.
           MOVE S-SIRA-NO1 TO S-SIRA-NO SAY.        MOVE 0 TO K J.
           PERFORM DENE 4 TIMES.
           IF K = 1 GO S4.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY
                PERFORM SIL
                CLOSE SICIL MOVE 0 TO SW GO S6.
           CLOSE SICIL.
           MOVE S-SIRA-NO TO Z-SIRA-NO
           DISPLAY Z-SIRA-NO LINE 5 POSITION KOL3 WITH
            FOREGROUND-COLOR IS 4

                        S-AD LINE 6 POSITION KOL3 
      *                S-SOY LINE 6 POSITION 32   LOW.
           PERFORM D1.
       S6.
           IF SW = 53 MOVE 0 TO SW GO S7.
           IF SW = 52 MOVE 0 TO SW GO s4.
           IF SW = 27 MOVE 0 TO SW GO S4.
      *    IF SW = 5 MOVE 4 TO NEY GO SIRA-NO.
           PERFORM SAYFA.
           IF SW = 9 MOVE 4 TO NEY GO SIRA-NO.
           DISPLAY " " LINE 24 ERASE EOS
               " <F9> Alfabetik òületici Liste "
               LINE 25 POSITION 1 WITH REVERSE
            FOREGROUND-COLOR IS 4.
           ACCEPT S-AD LINE 6 POSITION KOL3 LOW PROMPT UPDATE NO BEEP
                  ON EXCEPTION SW GO S6.
           MOVE 1 TO K.           MOVE S-AD TO ADI.
           PERFORM BUYUK 10 TIMES.
           DISPLAY ADI LINE 6 POSITION KOL3 LOW.
           MOVE ADI TO S-AD.
       S7.
      *    IF SW = 1 MOVE 0 TO SW GO KAYIT.
      *    IF SW = 53 MOVE 0 TO SW GO YET.
      *    IF SW = 52 MOVE 0 TO SW GO S6.
      *    IF SW = 27 MOVE 0 TO SW GO S4.
      *    PERFORM SAYFA.
      *    DISPLAY " " LINE 24 ERASE EOS
      *     " <F5> Alfabetik òületici Liste " LINE 25 POSITION 1 WITH REVERSE
      *    ACCEPT S-SOY LINE 6 POSITION 32 LOW PROMPT UPDATE NO BEEP
      *           ON EXCEPTION SW
      *           DISPLAY SPACES SIZE 79 LINE 24 GO S7.
       YET.
      *    MOVE 1 TO K.           MOVE S-SOY TO ADI.
      *    PERFORM BUYUK 12 TIMES.
      *    DISPLAY ADI LINE 6 POSITION 32 LOW.
      *    MOVE ADI TO S-SOY.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO OK.
           IF SW = 52 MOVE 0 TO SW GO S6.
           IF SW = 27 MOVE 0 TO SW GO S4.
           PERFORM SAYFA.
           DISPLAY " " LINE 24 ERASE EOS
            " <F5> Alfabetik òületici Liste " LINE 25 POSITION 1
              WITH REVERSE.
           ACCEPT TIC-UNVAN LINE 7 POSITION KOL3 LOW PROMPT UPDATE
                  NO BEEP
                  ON EXCEPTION SW
                  DISPLAY SPACES SIZE 79 LINE 24 GO YET.
       OK.
      *    IF S-SOY = "           " GO S6.
           IF S-SIRA-NO1 NOT = 0 GO 1.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-ADSOY INVALID KEY CLOSE SICIL GO S6.
           MOVE S-SIRA-NO TO S-SIRA-NO1.
           DISPLAY S-SIRA-NO LINE 5 POSITION KOL3 LOW.
           PERFORM D1.       CLOSE SICIL.
       1.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 2.
           IF SW = 52 MOVE 0 TO SW GO S7.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY  " " LINE 24 ERASE EOS
            " KulÅpler iáin yazçlmaz !!!...  " LINE 24 POSITION 18 low
             " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           ACCEPT BABA-ADI LINE 8 POSITION KOL3 LOW PROMPT UPDATE NO
                  BEEP ON EXCEPTION SW DISPLAY SPACES SIZE 79 LINE 24
                  GO 1.
      *    MOVE 1 TO K.
      *    MOVE MAAS-SEKLI TO ADI.
      *    PERFORM BUYUK.
      *    DISPLAY ADI LINE 2 POSITION 56 LOW.
      *    MOVE ADI TO MAAS-SEKLI.
      *    IF SW = 2 PERFORM SIL MOVE 0 TO SW GO S3.
       2.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 3.
           IF SW = 52 MOVE 0 TO SW GO 1.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY  " " LINE 24 ERASE EOS
             " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           ACCEPT DOGUM-YER LINE 9 POSITION KOL3 LOW PROMPT UPDATE NO
              BEEP ON EXCEPTION SW DISPLAY SPACES SIZE 79 LINE 24 GO 2.
       3.
           MOVE 1 TO K.
           MOVE DOGUM-YER TO ADI.
           PERFORM BUYUK.
           DISPLAY ADI LINE 9 POSITION KOL3 LOW.
           MOVE ADI TO DOGUM-YER.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 4.
           IF SW = 52 MOVE 0 TO SW GO 2.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY  " " LINE 24 ERASE EOS
              " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           ACCEPT DOGUM-GUN LINE 10 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 3.
       4.
           DISPLAY " " LINE 24 ERASE EOS.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 5.
           IF SW = 52 MOVE 0 TO SW GO 3.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " " LINE 24 ERASE EOS
              " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           ACCEPT DOGUM-AY LINE 10 POSITION 23 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 4.
********
       5.
           DISPLAY " " LINE 24 ERASE EOS.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 6.
           IF SW = 52 MOVE 0 TO SW GO 4.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY  " " LINE 24 ERASE EOS
            " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           ACCEPT DOGUM-YIL LINE 10 POSITION 26 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 5.
       6
           DISPLAY " " LINE 24 ERASE EOS
            "  Adres 1 Yazçnçz !.. "  LINE 24 POSITION 22 WITH REVERSE.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 7.
           IF SW = 52 MOVE 0 TO SW GO 5.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY  " " LINE 24 ERASE EOS
            " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           ACCEPT ADRES1 LINE 11 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 6.
       7.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 8.
           IF SW = 52 MOVE 0 TO SW GO 6.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY  " " LINE 24 ERASE EOS
             " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
             "     Adres 2   Giriniz !.. " LINE 24 POSITION 20
              WITH REVERSE.
           ACCEPT ADRES2 LINE 12 POSITION KOL3
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 7.
       8.
           DISPLAY  " " LINE 24 ERASE EOS
            " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 9.
           IF SW = 52 MOVE 0 TO SW GO 7.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT TEL LINE 13 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 8.
       9.
           DISPLAY  " " LINE 24 ERASE EOS
            " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 10.
           IF SW = 52 MOVE 0 TO SW GO 8.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT TEMINAT-MIK LINE 14 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP CONVERT ON EXCEPTION SW GO 9.
       10.
           DISPLAY  " " LINE 24 ERASE EOS
            " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 11.
           IF SW = 52 MOVE 0 TO SW GO 9.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT BANKA-HES-NO LINE 15 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 10.
       11.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 12.
           IF SW = 52 MOVE 0 TO SW GO 10.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY  " " LINE 24 ERASE EOS
            " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           ACCEPT DIGER LINE 16 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 11.
       12.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 13.
           IF SW = 52 MOVE 0 TO SW GO 11.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY  " " LINE 24 ERASE EOS
            " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           ACCEPT BORCU LINE 17 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 11.
       12.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 13.
           IF SW = 52 MOVE 0 TO SW GO 11.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY  " " LINE 24 ERASE EOS
            " <F1> Kayçt  " LINE 25 POSITION 1 WITH REVERSE
           ACCEPT BORCU LINE 17 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 11.
       13.
           DISPLAY " " LINE 24 ERASE EOS
              " <ENTER>_ Bilgi Kayçt , <H/h>_ Vazgeáme < > "
                    LINE 25 POSITION 15 WITH REVERSE. 
           ACCEPT CEVAP LINE 25 POSITION 56 LOW
                  PROMPT UPDATE ON EXCEPTION SW GO 11.
           DISPLAY " " LINE 24 ERASE EOS.
           IF CEVAP = "H" OR CEVAP = "h" PERFORM SIL MOVE 0 TO SW GO S4.
           IF SW NOT = 13  MOVE 0 TO SW GO 12.
       KAYIT.

           OPEN I-O SICIL.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           WRITE SICIL-KAYIT INVALID KEY REWRITE SICIL-KAYIT.
           CLOSE SICIL.

      *    OPEN I-O SOZLES.
      *    REWRITE SOZLES-KAYIT INVALID WRITE SOZLES-KAYIT.
      *HB22.
      *    CLOSE SOZLES.

       SIL.
           DISPLAY SPACES SIZE 12 LINE 3 POSITION KOL3
            FOREGROUND-COLOR IS 8
                "                  " LINE 6 POSITION KOL3
                "                  " LINE 2 POSITION KOL3
                "                  " LINE 3 POSITION KOL3
                "                  " LINE 4 POSITION KOL3
                "                           " LINE 7 POSITION KOL3
                "                           " LINE 8 POSITION KOL3
                "                           " LINE 9 POSITION KOL3
             "    Doßum Tarihi :   /  /      " LINE 10 POSITION KOL1 LOW
      *         "                           " LINE 10 POSITION KOL3
                "                           " LINE 11 POSITION KOL3
                "                             " LINE 12 POSITION KOL3
                "                             " LINE 13 POSITION KOL3 
                "                             " LINE 14 POSITION KOL3 
                "                             " LINE 15 POSITION KOL3 
                "                             " LINE 16 POSITION KOL3 
                "                             " LINE 17 POSITION KOL3 
                "                             " LINE 18 POSITION KOL3.
       GIT.
           GO S3.
       D1.
           MOVE TEMINAT-MIK TO Z-TEMINAT-MIK 
           MOVE BORCU       TO Z-BORCU.
           MOVE S-SIRA-NO   TO Z-SIRA-NO.    
           DISPLAY Z-SIRA-NO LINE 5 POSITION KOL3 LOW
                        CONTROL CONTROL-VALUE
                S-AD         LINE 6 POSITION KOL3  LOW
      *         S-SOY        LINE 6 POSITION 32  LOW
                TIC-UNVAN    LINE 7 POSITION KOL3 LOW 
                BABA-ADI     LINE 8  POSITION KOL3 LOW
                DOGUM-YER    LINE 9  POSITION KOL3 LOW
                DOGUM-GUN    LINE 10 POSITION KOL3 LOW
                DOGUM-AY     LINE 10 POSITION 23   LOW
                DOGUM-YIL    LINE 10 POSITION 26   LOW
                ADRES1       LINE 11 POSITION KOL3 LOW
                ADRES2       LINE 12 POSITION KOL3 low
                TEL          LINE 13 POSITION KOL3 LOW
               Z-TEMINAT-MIK LINE 14 POSITION KOL3 LOW
                BANKA-HES-NO LINE 15 POSITION KOL3 LOW
                DIGER        LINE 16 POSITION KOL3 LOW
                Z-BORCU      LINE 17 POSITION KOL3 LOW.
       SILME.
       
       SL1.
           DISPLAY SPACES  LINE 23 ERASE EOS
            " ** SiLiNECEK òûLETòCòNiN BiLGiSAYAR NO `SUNU GiRiNiZ  ** "
             LINE 24 POSITION 17 BLINK WITH REVERSE 
      *    " <F5>_ Alfabetik Sçralç òületici Listesi , <Esc>_ Vazgeáme "
      *     LINE 25 POSITION 1 WITH REVERSE LOW.
           ACCEPT S-SIRA-NO1 LINE 5 POSITION KOL3 LOW PROMPT UPDATE
                  NO BEEP ON EXCEPTION SW GO S4.
           IF S-SIRA-NO1 = 0 GO SL2.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.

           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY
             DISPLAY SPACES  LINE 24 ERASE EOS
               "        Bu Sçrada Bilgi Yok ...!            "
             LINE 25 POSITION 24 BLINK LOW CLOSE SICIL 
             ACCEPT CEVAP LINE 25 POSITION 65 GO SILME.
           DISPLAY S-AD LINE 6 POSITION KOL3 LOW
      *           S-SOY LINE 6 POSITION 32 LOW.
           PERFORM D1 GO SL4.
       SL2.
           DISPLAY SPACES  LINE 24 ERASE EOS
              " **   SiLiNECEK òûLETòCòNiN ADINI GiRiNiZ   ** "
              LINE 24 POSITION 17 WITH REVERSE LOW.

           ACCEPT S-AD LINE 6 POSITION KOL3 PROMPT NO BEEP ON
                  EXCEPTION SW DISPLAY SPACES SIZE 80 LINE 24 GO SL1.

       SL3.
      *    DISPLAY SPACES  LINE 24 ERASE EOS
      *       " *** SiLiNECEK òûLETòCòNiN SOYADINI GiRiNiZ  *** "
      *       LINE 24 POSITION 17 WITH REVERSE LOW.
      *    ACCEPT S-SOY LINE 6 POSITION 32 NO BEEP ON EXCEPTION SW
      *            GO SL2.
      *    IF S-SOY = "           " GO SL2.

           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-ADSOY INVALID KEY
            DISPLAY "                            " LINE 2 POSITION 27
            GO S3.
           DISPLAY S-SIRA-NO LINE 5 POSITION KOL3 LOW.
           PERFORM D1.
       SL4.
           close sicil.
           DISPLAY SPACES LINE 23 ERASE EOS
             "  CARò KART VE CARò HAREKET BòLGòLERò SòLòNECEK !.. "
             LINE 23 POSITION 15 WITH REVERSE BLINK

             "  KAYDI SiLMEK iSTiYORSANIZ <E>'ye DOKUNUN !.. "
             LINE 25 POSITION 17 WITH REVERSE BLINK.

           ACCEPT CEVAP LINE 25 POSITION 60
            PROMPT NO BEEP ON EXCEPTION SW MOVE 0 TO SW GO SIL.
           DISPLAY SPACES LINE 24 ERASE EOS.
           IF CEVAP = "E" OR CEVAP = "e"
                   GO DELET

      *            DISPLAY " KAYIT SiLiNDi ENTER'a DOKUNUN !..."
      *              LINE 25 POSITION 15 BLINK LOW

                      ELSE
                   DISPLAY " KAYITLAR SiLiNMEDi ENTER'a DOKUNUN !..."
                     LINE 25 POSITION 15 BLINK LOW.
           CLOSE SICIL.
           ACCEPT CEVAP LINE 25 POSITION 60 NO BEEP.
           PERFORM SIL MOVE 0 TO SW GO SILME.

      *
      *  SIRA NO SIRALAMA
      *

       SIRA-NO.
      *    IF NEY = 4 AND S-AD = SPACES MOVE "A" TO S-AD.
      *    IF NEY = 5 AND S-SOY = SPACES MOVE "A" TO S-SOY.
           DISPLAY " " LINE 24 ERASE EOS.
           MOVE 2 TO SAT. MOVE 0 TO J GEL ASAYI.
           MOVE ZEROES TO ASAYI.      MOVE SPACES TO DIZ-AD-SOY.
           DISPLAY 
              "  KOD  Cari Ad                  Telefon  "
              LINE 2 POSITION 40 WITH REVERSE 
              FOREGROUND-COLOR IS 1
           OPEN INPUT SICIL.
           IF NEY = 4
              MOVE 1 TO K      MOVE S-AD TO ADI
              PERFORM BUYUK 10 TIMES
              DISPLAY ADI LINE 3 POSITION 17 LOW
              MOVE ADI TO S-AD
              MOVE SPACES TO S-AD
              MOVE 2 TO SAT MOVE 0 TO J
              START SICIL KEY NOT LESS THAN S-AD INVALID KEY
              GO HATA.
           IF NEY = 3
              START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY
              GO HATA.
       S-OKU2.
           READ SICIL NEXT AT END MOVE 1 TO J CLOSE SICIL GO SON2.
      *    IF NEY = 4 MOVE S-AD TO ADI-K
      *    IF AAA(1) NOT = KARSILAS(1) MOVE 1 TO J CLOSE SICIL GO SON2.
           ADD 1 TO J.
           MOVE S-SIRA-NO TO SAYI1(J).
           MOVE TEL   TO DIZ-TEL(J).
           MOVE S-AD  TO DIZ-AD(J).
           GO S-OKU2.
       SON2.
           ADD 1 TO SAT.
           IF SAYI1(J) = 0 DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           MOVE SAYI1(J) TO DEG1(J)
           DISPLAY "≤      " LINE SAT POSITION 40 LOW 
            FOREGROUND-COLOR IS 1
            DEG1(J) LINE SAT POSITION 42 LOW
            DIZ-TEL(J) LINE SAT POSITION 71 LOW
            DIZ-AD(J)  LINE SAT POSITION 47 LOW.
           ADD 1 TO J.
        SIRA1.
           IF SAT > 23
             DISPLAY "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
             LINE 25 POSITION 40 WITH REVERSE  MOVE 3 TO SAT
             GO AK.
           IF SAYI1(J) = 0 
             ADD 1 TO SAT
             DISPLAY "≤                                        "
                 LINE SAT POSITION 40 LOW
             ADD 1 TO SAT
             DISPLAY
               "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
               LINE SAT POSITION 40 WITH REVERSE MOVE 3 TO SAT
              GO AK.
           GO SON2.
        AK.
           SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J.             MOVE 22 TO SON SONZ.
           COMPUTE SON-1 = SON - 1.           
           COMPUTE SONZ-1 = SONZ - 1. MOVE 70 TO DON DONZ
           COMPUTE DON-1 = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1.        MOVE 0 TO K1.
       Z3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE K1 = K + 2.
      *    DISPLAY JJJ LINE 25 POSITION 2 LOW.
       122.
           MOVE 0 TO SW.
           ACCEPT SAYI1(J) LINE K1 POSITION 42 WITH UPDATE REVERSE
                ON EXCEPTION 
               MOVE SAYI1(J) TO DEG1(J) S-SIRA-NO
               DISPLAY DEG1(J) LINE K1 POSITION 42 LOW GO AAA2.
           MOVE SAYI1(J) TO DEG1(J) S-SIRA-NO.
           PERFORM SAG-TARAF.
           MOVE S-SIRA-NO TO S-SIRA-NO1 Z-SIRA-NO
           GO SICIL-OKU.
       AAA2.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27 PERFORM SAG-TARAF MOVE 0 TO SW GO S4.
           IF SW = 53 AND SAYI1(J) = 0 GO Z3.
           IF SW = 13 AND SAYI1(J) = 0 PERFORM SAG-TARAF
              MOVE 0 TO SW GO S4.
           IF SW = 67 GO YUK-PEC2.
      *    IF SW = 68 PERFORM YUKARI.
           IF SW = 68 GO AS-PEC2.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 GO ASAGI2.
           IF SW = 13 PERFORM SAG-TARAF
                      MOVE S-SIRA-NO TO S-SIRA-NO1 Z-SIRA-NO
                      GO SICIL-OKU.
       YUK-PEC2.
           IF JJJ < 23 GO Z3.
           IF JJJ > 22 AND JJJ < 45
              MOVE 1 TO J MOVE 2 TO SAT MOVE 1 TO K
              PERFORM SON2 22 TIMES
      *       PERFORM SON2 UNTIL J = 23 OR SAYI1(J) = 0
              MOVE 1 TO J MOVE 22 TO JJJ MOVE 1 TO K MOVE 0 TO K1 
              GO Z3.
           IF JJJ > 43 AND JJJ < 67
              MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM SON2 22 TIMES  
      *       PERFORM SON2 UNTIL J = 45 OR SAYI1(J) = 0
              MOVE 23 TO J MOVE 1 TO K MOVE 44 TO JJJ MOVE 0 TO K1 
              GO Z3.
           IF JJJ > 64 AND JJJ < 89  
              MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10 
              PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J = 67 OR SAYI1(J) = 0
             MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 GO Z3.
           IF JJJ > 85 AND JJJ < 111 
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *     DISPLAY " PAGE UP 2"  LINE 25 POSITION 10 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J = 89 OR SAYI1(J) = 0
            MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 GO Z3.
           IF JJJ > 106 AND JJJ < 133
             MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      DISPLAY " PAGE UP 2"  LINE 25 POSITION 10 
      *      PERFORM SON2 UNTIL J = 111 OR SAYI1(J) = 0
             PERFORM SON2 22 TIMES
             MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1 
             GO Z3.
           IF JJJ > 127 AND JJJ < 155 
              MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *       DISPLAY " PAGE UP 2"  LINE 25 POSITION 10 
      *       PERFORM SON2 UNTIL J = 132 OR SAYI1(J) = 0
              PERFORM SON2 22 TIMES  
              MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ MOVE 0 TO K1
              GO Z3.
           IF JJJ > 148 AND JJJ < 177 
             MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      DISPLAY " PAGE UP 2" LINE 25 POSITION 10 
             PERFORM SON2 22 TIMES  
      *      PERFORM SON2 UNTIL J = 154 OR SAYI1(J) = 0
             MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ MOVE 0 TO K1
             GO Z3.
           IF JJJ > 169 AND JJJ < 199
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J = 176 OR SAYI1(J) = 0
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ MOVE 0 TO K1
             GO Z3.
           IF JJJ > 190 AND JJJ < 221
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J = 198 OR SAYI1(J) = 0
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ MOVE 0 TO K1
             GO Z3.
           IF JJJ > 211 AND JJJ < 243
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J = 210 OR SAYI1(J) = 0
            MOVE 199 TO J MOVE 1 TO K MOVE 210 TO JJJ MOVE 0 TO K1
             GO Z3.
           GO Z3.
       AS-PEC2.
           IF JJJ < 22 GO Z3.
           IF JJJ > 21 AND JJJ < 44 
            MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J > 44 OR SAYI1(J) = 0
            MOVE 23 TO J MOVE 44 TO JJJ MOVE 1 TO K MOVE 0 TO K1 
            GO Z3.
           IF JJJ > 43 AND JJJ < 66  
            MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      PERFORM SON2 UNTIL J > 66 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
             MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 
             GO Z3.
           IF JJJ > 65 AND JJJ < 88  
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      PERFORM SON2 UNTIL J > 88 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
             MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 GO Z3.
           IF JJJ > 87 AND JJJ < 110 
            MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      DISPLAY " pAGE dOWN 89"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J > 110 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1 GO Z3.
           IF JJJ > 109 AND JJJ < 132 
            MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *      DISPLAY " pAGE dOWN 132"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J > 132 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ GO Z3.
           IF JJJ > 131 AND JJJ < 154 
            MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *     DISPLAY " pAGE dOWN 2"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J > 154 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ GO Z3.
           IF JJJ > 153 AND JJJ < 176 
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *     DISPLAY " pAGE dOWN 2"  LINE 25 POSITION 10 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J > 176 OR SAYI1(J) = 0
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ GO Z3.
           IF JJJ > 175 AND JJJ < 198 
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *     DISPLAY " pAGE dOWN 2"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J > 198 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ GO Z3.
           IF JJJ > 197 AND JJJ < 220 
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *     DISPLAY " pAGE dOWN 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J > 220 OR SAYI1(J) = 0
            MOVE 199 TO J MOVE 1 TO K MOVE 220 TO JJJ GO Z3.
           GO Z3.
       ASAGI2.
           IF K > SON-1 MOVE SON TO K  ELSE        ADD 1 TO K J.
           GO Z3.
       YUKARI2.
           IF K < 2 MOVE 1 TO K        ELSE        SUBTRACT 1 FROM K J.
           GO Z3.
       YUKARI.
           MOVE J TO J2.
           ADD 22 TO J2
           IF SAYI1(J2) = 0 GO 122.
      *
      *     AòLE YARDIMI 
      *
       AILE.
           ADD 1 TO SAT.   MOVE 1 TO K.     MOVE 7 TO SON.
           COMPUTE SON-1  = SON - 1.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           DISPLAY 
            "⁄ƒƒƒƒƒƒƒƒø" LINE 8 POSITION 30 CONTROL CONTROL-VALUE
            "≥1 Eü    ≥" LINE 9  POSITION 30
            "≥2 Eü+ 1Ä≥" LINE 10 POSITION 30
            "≥3 Eü+ 2Ä≥" LINE 11 POSITION 30
            "≥4 1Äocuk≥" LINE 12 POSITION 30
            "≥5 2Äocuk≥" LINE 13 POSITION 30
            "≥6 Bekar ≥" LINE 14 POSITION 30
            "≥7 òndir.≥" LINE 15 POSITION 30
            "¿ƒƒƒƒƒƒƒƒŸ" LINE 16 POSITION 30. 
       A-CU.
           MOVE "1" TO SEC(1).          MOVE "2" to sec(2).
           MOVE "3" to sec(3).          MOVE "4" TO SEC(4).
           MOVE "5" to sec(5).          
           MOVE "6" to sec(6).
           MOVE "7" to sec(7).
       A-K.
           PERFORM A-EKRAN.           PERFORM A-E.
       A-Z.
           IF YO = 53 MOVE 0 TO YO GO A-C.
           IF YO = 52 MOVE 0 TO YO GO A-D.
           IF YO = 27 MOVE 0 TO YO GO 12.
      *    IF YO = 30 MOVE 0 TO YO GO S-D.
       A-Z1.
           COMPUTE K1 = K + 8.
       A-Z2.
      *    DISPLAY K1 LINE 1 POSITION 1 LOW.
           DISPLAY " " LINE 24 ERASE EOS
           "<1> Eü Yardçm, <2> Eü + 1 Äocuk, <3> Eü + 2 Äocuk, <4> 1 Äoc
      -"uk, <5> 2 Äocuk " LINE 24 POSITION 1 WITH REVERSE
            "<6>_ Bekar ,<7> òndirimli" LINE 25 POSITION 54
              WITH REVERSE.
           ACCEPT AILE-YAR-PUAN LINE 14 POSITION 25 
             ON EXCEPTION YO GO A-AAA.
      *    PERFORM S-BB MOVE 0 TO SW YO GO S12.
       A-AAA.
           IF YO = 13 GO A-BB.
           IF YO = 53 GO A-C.
           IF YO = 52 GO A-D.
           IF YO = 27 PERFORM A-BB MOVE 0 TO SW YO GO 12.
      *    IF K  = 22 GO SON.
       A-C.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 31 LOW CONTROL CONTROL-VALUE.
           IF K > SON-1 MOVE 1 TO K        PERFORM A-E
                  ELSE   ADD 1 TO K        PERFORM A-E.
           GO A-Z1.
       A-D.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 31 LOW CONTROL CONTROL-VALUE.
           IF K < 2 MOVE SON TO K          PERFORM A-E
              ELSE  SUBTRACT 1 FROM K      PERFORM A-E.
           GO A-Z1.
       A-BB.
           DISPLAY
             "          " LINE 8 POSITION 30
             "          " LINE 9 POSITION 30
             "          " LINE 10 POSITION 30 
             "          " LINE 11 POSITION 30 
             "          " LINE 12 POSITION 30 
             "          " LINE 13 POSITION 30 
             "          " LINE 14 POSITION 30 
             "          " LINE 15 POSITION 30 
             "          " LINE 16 POSITION 30. 
      *     PERFORM GOREV-ARA.
       A-B.
      *    IF K = 1 MOVE 1 TO AILE-YAR-PUAN GO T18A.
      *    IF K = 2 MOVE 2 TO AILE-YAR-PUAN GO T18A.
      *    IF K = 3 MOVE 3 TO AILE-YAR-PUAN GO T18A.
      *    IF K = 4 MOVE 4 TO AILE-YAR-PUAN GO T18A.
      *    IF K = 5 MOVE 5 TO AILE-YAR-PUAN GO T18A.
      *    IF K = 6 MOVE 6 TO AILE-YAR-PUAN GO T18A.
      *    IF K = 7 MOVE 7 TO AILE-YAR-PUAN GO T18A.
        A-E.
           COMPUTE K1 = K + 8.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 31 WITH REVERSE.
       A-EKRAN.
           MOVE "1" TO SEC(1).
           MOVE "2" to sec(2).
           MOVE "3" to sec(3).
           MOVE "4" TO SEC(4).
           MOVE "5" to sec(5).
           MOVE "6" to sec(6).
           MOVE "7" to sec(7).
      *
      *     HòZMET SINIFI
      *
       SINIF.
           ADD 1 TO SAT.   MOVE 1 TO K.
           MOVE 9 TO SON.  
           COMPUTE SON-1  = SON - 1.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           DISPLAY 
            "⁄ƒƒƒƒƒƒƒƒø" LINE 8 POSITION 30 CONTROL CONTROL-VALUE
            "≥1 Gen.ò.≥" LINE 9  POSITION 30
            "≥2 Saßlçk≥" LINE 10 POSITION 30
            "≥3 Yar.H.≥" LINE 11 POSITION 30
            "≥4 MÅh.  ≥" LINE 12 POSITION 30
            "≥5 Teknik≥" LINE 13 POSITION 30
            "≥6 Teknis≥" LINE 14 POSITION 30
            "≥7 Gen.Li≥" LINE 15 POSITION 30
            "≥8 Eßitim≥" LINE 16 POSITION 30
            "≥9 Dißer ≥" LINE 17 POSITION 30
            "¿ƒƒƒƒƒƒƒƒŸ" LINE 18 POSITION 30. 
       S-CU.
           MOVE "1" TO SEC(1).           MOVE "2" to sec(2).
           MOVE "3" to sec(3).           MOVE "4" TO SEC(4).
           MOVE "5" to sec(5).          MOVE "6" to sec(6).
           MOVE "7" to sec(7). 
                     MOVE "8" to sec(8).
                     MOVE "9" to sec(9).
       S-K.
           PERFORM S-EKRAN.           PERFORM S-E.
       S-Z.
           IF YO = 53 MOVE 0 TO YO GO S-C.
           IF YO = 52 MOVE 0 TO YO GO S-D.
      *    IF YO = 27 MOVE 0 TO YO GO S10.
      *    IF YO = 30 MOVE 0 TO YO GO S-D.
       S-Z1.

           COMPUTE K1 = K + 8.
       S-Z2.
      *    DISPLAY K1 LINE 1 POSITION 1 LOW.
      *    ACCEPT SINIFI LINE 9 POSITION 25 TAB NO BEEP
      *      ON EXCEPTION YO GO S-AAA.
      *    PERFORM S-BB MOVE 0 TO SW YO GO S12.
       S-AAA.
           IF YO = 13 GO S-BB.
           IF YO = 53 GO S-C.
           IF YO = 52 GO S-D.
      *     IF YO = 27 PERFORM S-BB MOVE 0 TO SW YO GO S10A.
      *    IF K  = 22 GO SON.
       S-C.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 31 LOW CONTROL CONTROL-VALUE.
           IF K > SON-1 MOVE 1 TO K        PERFORM S-E
                  ELSE   ADD 1 TO K        PERFORM S-E.
           GO S-Z1.
       S-D.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 31 LOW CONTROL CONTROL-VALUE.
           IF K < 2 MOVE SON TO K          PERFORM S-E
              ELSE  SUBTRACT 1 FROM K      PERFORM S-E.
           GO S-Z1.
       S-BB.
           DISPLAY
             "          " LINE 8 POSITION 30
             "          " LINE 9 POSITION 30
             "          " LINE 10 POSITION 30 
             "          " LINE 11 POSITION 30 
             "          " LINE 12 POSITION 30 
             "          " LINE 13 POSITION 30 
             "          " LINE 14 POSITION 30 
             "          " LINE 15 POSITION 30 
             "          " LINE 16 POSITION 30 
             "          " LINE 17 POSITION 30 
             "          " LINE 18 POSITION 30 .
      *    PERFORM GOREV-ARA.
       S-B.
      *    IF K = 1 MOVE 1 TO SINIFI GO S12.
      *    IF K = 2 MOVE 2 TO SINIFI GO S12.
       S-E.
           COMPUTE K1 = K + 8.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 31 WITH REVERSE.
       S-EKRAN.
           MOVE "1" TO SEC(1).
           MOVE "2" to sec(2).
           MOVE "3" to sec(3).
           MOVE "4" TO SEC(4).
           MOVE "5" to sec(5).
           MOVE "6" to sec(6).
           MOVE "7" to sec(7).
           MOVE "8" to sec(8).
           MOVE "9" to sec(9).

      *
      *     MAAS-SEKLI   GòRòûò
      *
       M-SEKLI.
           ADD 1 TO SAT.           MOVE 1 TO K.
           MOVE 3 TO SON.  COMPUTE SON-1  = SON - 1.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           DISPLAY 
            "⁄ƒƒƒƒƒƒƒƒø" LINE 5 POSITION 30 CONTROL CONTROL-VALUE
            "≥N Normal≥" LINE 6 POSITION 30
            "≥ò òlk G.≥" LINE 7 POSITION 30
            "≥Y Yok   ≥" LINE 8 POSITION 30
            "¿ƒƒƒƒƒƒƒƒŸ" LINE 9 POSITION 30. 
       CU.
           MOVE "N" TO SEC(1).
           MOVE "ò" to sec(2).
           MOVE "Y" to sec(3).
       K.
           PERFORM EKRAN.           PERFORM E.
       Z.
           IF YO = 53 MOVE 0 TO YO GO C.
           IF YO = 52 MOVE 0 TO YO GO D.
           IF YO = 27 MOVE 0 TO YO GO S7.
      *    IF YO = 30 MOVE 0 TO YO GO D.
       Z1.
           COMPUTE K1 = K + 5.
       Z2.
      *    DISPLAY K1 LINE 1 POSITION 1 LOW.
           ACCEPT AL LINE 6 POSITION 25 TAB OFF NO BEEP 
             ON EXCEPTION YO GO AAA.
       AAA.
           IF YO = 53 GO C.
           IF YO = 52 GO D.
           IF YO = 13 GO BB.
           IF YO = 27 PERFORM BB MOVE 0 TO SW YO GO S4.
      *    IF K  = 22 GO SON.
       C.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 31 LOW CONTROL CONTROL-VALUE.
           IF K > SON-1 MOVE 1 TO K        PERFORM E
                  ELSE   ADD 1 TO K        PERFORM E.
           GO Z1.
       D.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 31 LOW CONTROL CONTROL-VALUE.
           IF K < 2 MOVE SON TO K          PERFORM E
              ELSE  SUBTRACT 1 FROM K      PERFORM E.
           GO Z1.
       BB.
           DISPLAY "          " LINE 5 POSITION 30
           DISPLAY "          " LINE 6 POSITION 30 
           DISPLAY "          " LINE 7 POSITION 30 
           DISPLAY "          " LINE 8 POSITION 30 
           DISPLAY "          " LINE 9 POSITION 30. 
       B.
      *    IF K = 1 MOVE "N" TO MAAS-SEKLI GO S8.
      *    IF K = 2 MOVE "ò" TO MAAS-SEKLI GO S8.
      *    IF K = 3 MOVE "Y" TO MAAS-SEKLI GO S8.
       E.
           COMPUTE K1 = K + 5.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 31 WITH REVERSE.
       EKRAN.
           MOVE "N" TO SEC(1).
           MOVE "ò" to sec(2).
           MOVE "Y" to sec(3).
      *
      *     ô¶RENòM DURUMU
      *
       OGRENIM.
           ADD 1 TO SAT.   MOVE 1 TO K.
           MOVE 4 TO SON.  COMPUTE SON-1  = SON - 1.
           MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           DISPLAY 
            "⁄ƒƒƒƒƒƒƒƒø" LINE 8  POSITION 29 CONTROL CONTROL-VALUE
            "≥1 òlk   ≥" LINE 9  POSITION 29
            "≥2 Orta  ≥" LINE 10 POSITION 29
            "≥3 Lise  ≥" LINE 11 POSITION 29
            "≥4 YÅksek≥" LINE 12 POSITION 29
            "¿ƒƒƒƒƒƒƒƒŸ" LINE 13 POSITION 29. 
       G-CU.
           MOVE "1" TO SEC(1).
           MOVE "2" to sec(2).
           MOVE "3" to sec(3).
           MOVE "4" TO SEC(4).
       G-K.
           PERFORM G-EKRAN.           PERFORM G-E.
       G-Z.
           IF YO = 53 MOVE 0 TO YO GO G-C.
           IF YO = 52 MOVE 0 TO YO GO G-D.
      *    IF YO = 27 MOVE 0 TO YO GO S8.
      *    IF YO = 30 MOVE 0 TO YO GO G-D.
       G-Z1.
           COMPUTE K1 = K + 8.
       G-Z2.
      *    DISPLAY K1 LINE 1 POSITION 1 LOW.
           ACCEPT AL LINE 8 POSITION 25 TAB OFF NO BEEP 
               ON EXCEPTION YO GO G-AAA.
       G-AAA.
           IF YO = 53 GO G-C.
           IF YO = 52 GO G-D.
           IF YO = 13 GO G-BB.
      *    IF YO = 27 PERFORM G-BB MOVE 0 TO SW YO GO S8.
      *    IF K  = 22 GO SON.
       G-C.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 30 LOW CONTROL CONTROL-VALUE.
           IF K > SON-1 MOVE 1 TO K        PERFORM G-E
                  ELSE   ADD 1 TO K        PERFORM G-E.
           GO G-Z1.
       G-D.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 30 LOW CONTROL CONTROL-VALUE.
           IF K < 2 MOVE SON TO K          PERFORM G-E
              ELSE  SUBTRACT 1 FROM K      PERFORM G-E.
           GO G-Z1.
       G-BB.
           DISPLAY
              "          " LINE 8 POSITION 29
              "          " LINE 9  POSITION 29
              "          " LINE 10 POSITION 29
              "          " LINE 11 POSITION 29
              "          " LINE 12 POSITION 29
              "          " LINE 13 POSITION 29.
      *    PERFORM GOREV-ARA.
       G-B.
      *    IF K = 1 MOVE 1 TO OGRENIMI GO S11.
      *    IF K = 2 MOVE 2 TO OGRENIMI GO S11.
      *    IF K = 3 MOVE 3 TO OGRENIMI GO S11.
      *    IF K = 4 MOVE 4 TO OGRENIMI GO S11.
       G-E.
           COMPUTE K1 = K + 8.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY SEC(K) LINE K1 POSITION 30 WITH REVERSE.
       G-EKRAN.
           MOVE "1" TO SEC(1).
           MOVE "2" to sec(2).
           MOVE "3" to sec(3).
           MOVE "4" TO SEC(4).

       SAG-TARAF.
           MOVE 2 TO SAT.
           PERFORM SAG-TARAF1 22 TIMES.
       SAG-TARAF1.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY 
            "                                         "
                LINE SAT POSITION KOL2 .
           ADD 1 TO SAT. 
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
       DENE.
           ADD 1 TO J.
           IF P ( J ) = 0 OR P ( J ) = 1 OR P ( J ) = 2 OR
              P ( J ) = 3 OR P ( J ) = 4 OR P ( J ) = 5 OR
              P ( J ) = 6 OR P ( J ) = 7 OR P ( J ) = 8 OR P ( J ) = 9
            NEXT SENTENCE ELSE MOVE 1 TO K.
       DELET.                   
           OPEN I-O SICIL.
           MOVE S-SIRA-NO1 TO S-SIRA-NO Y-CARI-NO.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY 
             DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
             "  KAYIT BULUNUP, SiLiNEMEDi.  ENTER a Dokunun.  "       
                LINE 21 POSITION 15 LOW BLINK CLOSE SICIL GO CARI-SIL.
           DELETE SICIL.
           CLOSE SICIL.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
             "      CARò KART , SiLiNDi.     "       
                LINE 22 POSITION 15 BLINK LOW. 
    * *      "    CARò HAREKETLER òÄòN ENTER A DOKUNUN .    "       
    * *         LINE 23 POSITION 15 BLINK LOW. 
    * *    ACCEPT CEV LINE 25 POSITION 4 WITH REVERSE.
      *        ON EXCEPTION YO GO BASLA.
       CARI-SIL.
           MOVE 0 TO I-SAYAC.
           OPEN I-O CARI.
           
      *     ACCEPT Y-CARI-NO LINE 12 POSITION 4 WITH UPDATE REVERSE.
           START CARI KEY NOT LESS THAN CARI-NO INVALID KEY GO HS25.
           IF I-SAYAC = 0 MOVE 1 TO I-SAYAC GO HS8.
       HS8.
           READ CARI NEXT AT END GO HS9.
           IF S-SIRA-NO1 NOT = Y-CARI-NO GO HS9.
      *    ACCEPT Y-CARI-NO LINE 12 POSITION 4 WITH  UPDATE REVERSE.
           DELETE CARI INVALID KEY
              DISPLAY SPACE SIZE 74 LINE 23 POSITION 4
                "  KAYIT BULUNUP, SiLiNEMEDi.  ENTER a Dokunun.  "
                LINE 23 POSITION 15
                ACCEPT CEV LINE 22 POSITION 75
                GO DDD.
           ADD 1 TO I-SAYAC.
           GO HS8.
       HS9.
           IF I-SAYAC = 0 PERFORM HATA-A GO HS25.

      *    PERFORM HD91.
      *HS24.
      *    DISPLAY
      *      ": Bilgiyi                   :" LINE 22 POSITION 51
      *      ": Silecekmisiniz (E/H) ?  E :" LINE 23 POSITION 51
      *      ":...........................:" LINE 24 POSITION 51.
      *    ACCEPT CEV LINE 23 POSITION 77 ON EXCEPTION YO
      *           PERFORM HS GO H1.
      *    IF CEV = "h" OR CEV = "H" CLOSE CARI
      *      DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
      *       "* *  KAYIT SiLiNMEDi  * *  BAûKA KAYIT VARSA (E) GiR * *"
      *       LINE 22 POSITION 15 GO HS25.
      *    IF SW = 13 OR CEV = "E" OR CEV = "e" GO HS241.
      *    GO HS24.
       HS241.
       DDD.
           CLOSE CARI.
           DISPLAY SPACE SIZE 74 LINE 24 POSITION 4
             "* *  CARò HAREKET KAYITLARI SiLiNDi  * *  "
             LINE 24 POSITION 15.
       HS25.
           ACCEPT CEV LINE 24 POSITION 70 NO BEEP.
           DISPLAY SPACE LINE 25 ERASE EOS
             "* *  ENTER A DOKUNUN   * *  "
             LINE 25 POSITION 15 WITH REVERSE.
           GO BASLA.



       KAYIT-A.
           DISPLAY " " LINE 25 ERASE EOS.
           IF SW = 1 GO 12.
           IF SW = 2 PERFORM SIL MOVE 0 TO SW GO S3.
      *    IF SW = 3
      *       CALL "D-PERS.COB" USING S-SIRA-NO1
      *       CANCEL "D-PERS.COB"
      *       MOVE 0 TO SW
      *       PERFORM REN
      **     GO SICIL-OKU.
           IF SW = 10 GO CIKIS2.             
       SAYFA1.
           IF SW = 68  ADD 1 TO S-SIRA-NO1 
             MOVE S-SIRA-NO1 TO S-SIRA-NO 
              PERFORM SICIL-OKU1 THRU S-OKU.
           IF SW = 67  SUBTRACT 1 FROM S-SIRA-NO1 
              IF S-SIRA-NO1 = 0 MOVE 1 TO S-SIRA-NO1 END-IF
              MOVE S-SIRA-NO1 TO S-SIRA-NO 
              PERFORM SICIL-OKU1 THRU S-OKU.
       KAYIT2.
           IF SW = 1 GO 12.
           IF SW = 2 PERFORM SIL MOVE 0 TO SW GO S3.
           IF SW = 10 GO CIKIS2.             
           IF SW = 68  ADD 1 TO S-SIRA-NO1 
             MOVE S-SIRA-NO1 TO S-SIRA-NO 
              PERFORM SICIL-OKU1 THRU S-OKU.
           IF SW = 67  SUBTRACT 1 FROM S-SIRA-NO1 
              IF S-SIRA-NO1 = 0 MOVE 1 TO S-SIRA-NO1 END-IF
              MOVE S-SIRA-NO1 TO S-SIRA-NO 
              PERFORM SICIL-OKU1 THRU S-OKU.
       KAYIT1.
           DISPLAY " " LINE 25 ERASE EOS
            "<F1>_ KAYIT, <F2>_ Vazgeáme " LINE 25 POSITION 1 LOW.
      *     IF SW = 1 GO 13.
           IF SW = 2 PERFORM SIL  MOVE 0 TO SW
               GO S3.
      *    IF SW = 10 PERFORM D51A GO CIKIS2.              
       SAYFA.
           IF SW = 68  ADD 1 TO S-SIRA-NO1 
             MOVE S-SIRA-NO1 TO S-SIRA-NO 
              PERFORM SICIL-OKU1 THRU S-OKU.
           IF SW = 67  SUBTRACT 1 FROM S-SIRA-NO1 
              IF S-SIRA-NO1 = 0 MOVE 1 TO S-SIRA-NO1 END-IF
              MOVE S-SIRA-NO1 TO S-SIRA-NO 
              PERFORM SICIL-OKU1 THRU S-OKU.
       SICIL-OKU1.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY CLOSE SICIL
               CLOSE SICIL MOVE 0 TO SW
               PERFORM SIL
               GO S-OKU.
           CLOSE SICIL.
           MOVE S-SIRA-NO  TO Z-SIRA-NO 
      *    DISPLAY Z-SIRA-NO LINE 2 POSITION 17 LOW
      *                 S-AD LINE 3 POSITION 17 LOW
      *                S-SOY LINE 4 POSITION 17 LOW.
           PERFORM D1.
       S-OKU.

       HATA-A.
           PERFORM HATA.
           IF HA = "23" 
              DISPLAY " CARò HAREKET KAYDI BULUNAMADI... "
               LINE 22 POSITION 10 LOW.
           DISPLAY " ENTER' A DOKUNUN.. " LINE 22 POSITION 55 LOW.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE CARI.

       HATA.
           DISPLAY " " LINE 24 ERASE EOS.
           IF HA = "23" DISPLAY "  KAYIT BULUNAMADI  " 
              LINE 24 POSITION 10 WITH REVERSE.
           IF HA = "91" DISPLAY "YAPISAL BOZUKLUK VAR"
              LINE 24 POSITION 10.
           IF HA = "22" DISPLAY "BU KAYIT DAHA ôNCE GiRiLDi"
              LINE 24 POSITION 10. 
           IF HA = "24" DISPLAY "     DiSK FULL      "
              LINE 24 POSITION 10.
           DISPLAY "<ENTER>'a DOKUNUN...!" LINE 24 POSITION 43
              WITH REVERSE.
           ACCEPT CEVAP LINE 24 POSITION 66.
       CIKIS1.
           CLOSE SICIL.
       CIKIS2.
           EXIT PROGRAM.
