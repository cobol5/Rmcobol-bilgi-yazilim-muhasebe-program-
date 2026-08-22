      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.            GARSON-K.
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
       COPY "GARSON1.CBL".
       COPY "BILGI1.CBL".
       COPY "BASLIK1.CBL".
           SELECT CARI ASSIGN TO RANDOM "CARI.DAT"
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
       COPY "FD-GARSON.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-SOZLE.CBL".
       COPY "FD-CARI.CBL".
       FD GOSTERGE LABEL RECORD STANDARD DATA RECORD GOS-KAYIT.
       1 GOS-KAYIT.
         2 GOS-NO.
            3 DEREC           PIC 99.
            3 KADEM           PIC 99.
         2 GOST           PIC 9(4).
       COPY "FD-BASLIK.CBL".
       WORKING-STORAGE SECTION.
       1 S7.
         2 SEC      PIC X     OCCURS 9   TIMES.
       1 ADI-K.
         2 KARSILAS PIC X     OCCURS 15  TIMES.
       1 ZSEC.
         2 DEG1     PIC ZZZZ  OCCURS 900 TIMES.
       1 ASAYI.
         2 SAYI1    PIC X(13) OCCURS 1500 TIMES.
       1 DIZ-AD-SOY.
         2 DIZ-TEL  PIC X(10) OCCURS 1500 TIMES.
         2 DIZ-AD   PIC X(23) OCCURS 1500 TIMES.
         2 D-CINS   PIC 9     OCCURS 1500 TIMES.

       77 CEV      PIC XX.
       77 K        PIC 9999.
       77 GEL      PIC 9999.
       77 K1       PIC 9999.
       77 J        PIC 9999.
       77 S        PIC 9999.
       77 J2       PIC 9999.
       77 JJJ      PIC 9999.
       77 AL       PIC X.
       77 SON         PIC 99.
       77 SON-1       PIC 99.
       77 DON         PIC 99.
       77 DON-1       PIC 99.
       77 SONZ        PIC 99.
       77 SONZ-1      PIC 99.
       77 DONZ        PIC 99.
       77 DONZ-1      PIC 99.
       77 Z-SINIF     PIC Z.
       77 Z-PRIMI     PIC ZZ.Z.
       77 SAT         PIC 999.
       77 NEY         PIC 99.
       77 Y-MEDENI    PIC X(7).

       1 ADI.
         2 AAA               PIC X OCCURS 23 TIMES.
       1 SAY.
         2 P                 PIC X OCCURS 13 TIMES.
       77 G-SIRA-NO1         PIC X(13).
       77 Z-SIRA-NO          PIC X(13).
       77 YO                 PIC 99.
       77 HA                 PIC XX.
       77 SW                 PIC 99. 
       77 SECIM              PIC 9.
       77 SECIM1             PIC 9(2).
       77 Z-BORCU            PIC ZZZ,ZZZ,ZZZ,ZZZ.
       77 Z-TEMINAT-MIK      PIC ZZZ,ZZZ,ZZZ,ZZZ.
       77 CEVAP              PIC X.
       77 CIZ                PIC X(80) VALUE ALL "ƒ".
       77 DAY-1              PIC 99/999.
       77 TIME-1             PIC XXBXXBXX.
       77 KOL1               PIC 99.
       77 KOL2               PIC 99.
       77 KOL3               PIC 99.
       77 A                  PIC 99.
       77 EK-GOSTERGE        PIC 9(5).

       COPY "RENK.CBL".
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

       PROCEDURE DIVISION.
       DECLARATIVES.
       BAS1 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON GARSON CARI BILGI
               BASLIK.
       BAS2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.

       BASLA.
           ACCEPT DATE-1 FROM DATE.
           MOVE T-AY   TO ZT-AY.           MOVE 20     TO TX-YIL1.
           MOVE T1-YIL TO TX-YIL2.         MOVE T-YIL  TO ZT-YIL.
           MOVE 1      TO KOL1
           MOVE 0 TO SW J.
           MOVE 30     TO KOL2.            MOVE 20     TO KOL3.
           MOVE SPACES TO G-SIRA-NO1

           OPEN INPUT GARSON.
           IF HA = "35" DISPLAY SPACES LINE 24 ERASE EOS
            "GARSON òSòMLò DOSYA HENöZ YOK ! BòLGò GòRòûò YAPINIZ"
                LINE 24 POSITION 20 REVERSE
                CLOSE GARSON OPEN OUTPUT GARSON
                CLOSE GARSON OPEN I-O    GARSON     GO SET-ET.
           PERFORM SIRA-NO2 THRU SON2.
       SET-ET.
           CLOSE GARSON.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE "WHITE" TO BACKGROUND-COLOR.
       S.
           OPEN INPUT BILGI.
           IF HA = "35" GO S1.
       OKU.
           READ BILGI NEXT AT END GO S1.
           GO OKU.
       S1.
           CLOSE BILGI.
       BASLIK.
           OPEN INPUT BASLIK.
           IF HA = "35" GO REN.
           READ BASLIK NEXT AT END GO REN.
           CLOSE BASLIK.

       REN.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
      *    SET INTENSITY-LOW TO TRUE
           DISPLAY 
             "    Personel Kod :                "
                LINE 5 POSITION KOL1 LOW ERASE CONTROL CONTROL-VALUE
             "    Personel Adç :             " LINE 6 POSITION KOL1 LOW
             "      Uzman Kodu :             " LINE 7 POSITION KOL1 LOW
             "    Prim YÅzdesi :             " LINE 8 POSITION KOL1 LOW
             "       Doßum Yer :             " LINE 9  POSITION KOL1 LOW
             "      Doßum Yçlç :             " LINE 10 POSITION KOL1 LOW
             "         Adres 1 :             " LINE 11 POSITION KOL1 LOW
             "         Adres 2 :             " LINE 12 POSITION KOL1 LOW
             "      Telefonlar :             " LINE 13 POSITION KOL1 LOW
             "  Banka Hesap No :             " LINE 14 POSITION KOL1 LOW
             "           Dißer :             " LINE 15 POSITION KOL1 LOW
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY 
             "                                                            
      -"   PERSONEL BòLGòLERò "
                    LINE 1 POSITION 1 REVERSE CONTROL CONTROL-VALUE
            BASLIK3 LINE 1 POSITION 2 REVERSE CONTROL CONTROL-VALUE.
           MOVE 0 TO NEY.
       S3.
      *    PERFORM SAYFA.
           IF SW = 27 GO CIKIS2.
           IF SW = 5 MOVE 4 TO NEY GO SIRA-NO.
      *    IF SW = 5 MOVE G-SIRA-NO1 TO G-SIRA-NO MOVE 3 TO NEY
      *       GO SIRA-NO.
           IF SW = 7  GO SILME.
           IF SW = 53 MOVE 0 TO SW GO GARSON-OKU.
           IF SW = 52 MOVE 0 TO SW GO CIKIS2.
           IF SW = 27 MOVE 0 TO SW GO S4.
       S4.
           MOVE "RED" TO FOREGROUND-COLOR.
           DISPLAY
            "<F7> Silme, <F10>PersonelListe, <F9> AlfabetikPersonelListe  
      -"                       "
               LINE 24 POSITION 1 low CONTROL CONTROL-VALUE
            "<Page Down> Sonraki Kayçt, <Page Up> ônceki Kayçt         
      -"                       "
                LINE 25 POSITION 1 LOW CONTROL CONTROL-VALUE.
           IF SW = 68  ADD 1 TO S         PERFORM SAYFA.
           IF SW = 67  SUBTRACT 1 FROM S  PERFORM SAYFA.
           IF SW = 10  MOVE 0 TO NEY      GO SIRA-NO.
           IF SW = 9   MOVE 4 TO NEY      GO SIRA-NO.
           MOVE 0 TO SW.
           MOVE SPACES TO GARSON-KAYIT.
      *    IF SW = 27 GO CIKIS2.
           ACCEPT G-SIRA-NO1 LINE 5 POSITION KOL3 LOW UPDATE
                  PROMPT NO BEEP TAB ON EXCEPTION SW GO S3.
       GARSON-OKU.
           IF G-SIRA-NO1 = SPACES GO S6.
           MOVE G-SIRA-NO1 TO G-SIRA-NO.        MOVE 0 TO K J.
      *    PERFORM DENE 4 TIMES.
           IF K = 1 GO S4.
           OPEN INPUT GARSON.
           READ GARSON RECORD KEY G-SIRA-NO INVALID KEY
                PERFORM SIL  CLOSE GARSON MOVE 0 TO SW GO S6.
           CLOSE GARSON.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE G-SIRA-NO TO Z-SIRA-NO
           DISPLAY Z-SIRA-NO LINE 5 POSITION KOL3 LOW
                                    CONTROL CONTROL-VALUE
            G-AD LINE 6 POSITION KOL3 LOW CONTROL CONTROL-VALUE
      *                S-SOY LINE 6 POSITION 32   LOW.
           PERFORM D1.
       S6.
           IF SW = 53 MOVE 0 TO SW GO S7.
           IF SW = 52 MOVE 0 TO SW GO s4.
           IF SW = 27 MOVE 0 TO SW GO S4.
      *    IF SW = 5 MOVE 4 TO NEY GO SIRA-NO.
      *     PERFORM SAYFA.
           IF SW = 9 MOVE 4 TO NEY GO SIRA-NO.
      *     MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY
            "                                                           
      -"                      "
                LINE 24 POSITION 1  CONTROL CONTROL-VALUE
           DISPLAY
             " <F9> Alfabetik òsim Liste                        
      -"                      " LINE 25 POSITION 1 CONTROL CONTROL-VALUE

           ACCEPT G-AD LINE 6 POSITION KOL3 LOW PROMPT UPDATE
                       NO BEEP ON EXCEPTION SW GO S6.
           MOVE 1 TO K.           MOVE G-AD TO ADI.
           PERFORM BUYUK 10 TIMES.
           DISPLAY ADI LINE 6 POSITION KOL3 LOW.
           MOVE ADI TO G-AD.
       S7.
      *    IF SW = 1 MOVE 0 TO SW GO KAYIT.
      *    IF SW = 53 MOVE 0 TO SW GO YET.
      *    IF SW = 52 MOVE 0 TO SW GO S6.
      *    IF SW = 27 MOVE 0 TO SW GO S4.
      *    PERFORM SAYFA.
      *    DISPLAY " " LINE 24 ERASE EOS
      *     " <F5> Alfabetik òületici Liste " LINE 25 POSITION 1 REVERSE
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
      *    PERFORM SAYFA.
           DISPLAY 
            "                                                           
      -"             "
                LINE 24 POSITION 1  CONTROL CONTROL-VALUE
             "                                                  "
                LINE 25 POSITION 1 LOW.
      *    ACCEPT TIC-UNVAN LINE 7 POSITION KOL3 LOW PROMPT UPDATE
      *           NO BEEP ON EXCEPTION SW
      *           DISPLAY SPACES SIZE 79 LINE 24 GO YET.
       OK.
      *    IF S-SOY = "           " GO S6.
           IF G-SIRA-NO1 NOT = SPACES GO 1.
           OPEN INPUT GARSON.
           READ GARSON RECORD KEY G-ADSOY INVALID KEY CLOSE GARSON GO S6.
           MOVE G-SIRA-NO TO G-SIRA-NO1.
           DISPLAY G-SIRA-NO LINE 5 POSITION KOL3 LOW.
           PERFORM D1.       CLOSE GARSON.
       1.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 2.
           IF SW = 52 MOVE 0 TO SW GO S7.
           IF SW = 27 MOVE 0 TO SW GO S4.
      *     DISPLAY 
      *     " KulÅpler iáin yazçlmaz !!!...  " LINE 24 POSITION 18 low
      *      " <F1> Kayçt  " LINE 25 POSITION 1 REVERSE
      *    ACCEPT G-BABA-ADI LINE 8 POSITION KOL3 LOW PROMPT UPDATE NO
      *           BEEP ON EXCEPTION SW DISPLAY SPACES SIZE 79 LINE 24
      *       " <1> MÅüteri, <2> Satçcç, <3> Dißer                 "
      *       LINE 25 POSITION 1 LOW.
           ACCEPT UZ-KOD LINE 7 POSITION KOL3 LOW PROMPT UPDATE NO
                  BEEP ON EXCEPTION SW   GO 1.
      *    IF C-CINSI = SPACES MOVE 1 TO C-CINSI.
      *    MOVE MAAS-SEKLI TO ADI.
      *    PERFORM BUYUK.
      *    MOVE ADI TO MAAS-SEKLI.
      *    IF SW = 2 PERFORM SIL MOVE 0 TO SW GO S3.
       2.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 2A.
           IF SW = 52 MOVE 0 TO SW GO 1.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt                                       "
                LINE 25 POSITION 1
           ACCEPT PRIMI LINE 8 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 2.

       2A.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 3.
           IF SW = 52 MOVE 0 TO SW GO 2.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT GDOGUM-YER LINE 9 POSITION KOL3 LOW PROMPT UPDATE NO
              BEEP ON EXCEPTION SW DISPLAY SPACES SIZE 79 LINE 24 GO 2A.
       3.
           MOVE 1 TO K.
           MOVE GDOGUM-YER TO ADI.
           PERFORM BUYUK.
           DISPLAY ADI LINE 9 POSITION KOL3 LOW.
           MOVE ADI TO GDOGUM-YER.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 4.
           IF SW = 52 MOVE 0 TO SW GO 2A.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
      **   ACCEPT DOGUM-GUN LINE 10 POSITION KOL3 LOW
      *           PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 3.
       4.
      *    DISPLAY " " LINE 24 ERASE EOS.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 5.
           IF SW = 52 MOVE 0 TO SW GO 3.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
      *    ACCEPT DOGUM-AY LINE 10 POSITION 23 LOW
      *           PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 4.
********
       5.
      *     DISPLAY " " LINE 24 ERASE EOS.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 6.
           IF SW = 52 MOVE 0 TO SW GO 4.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 .
            ACCEPT GDOGUM-YIL LINE 10 POSITION KOL3 LOW
                   PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 5.
       6.
      *    DISPLAY " " LINE 24 ERASE EOS
      *       "  Adres 1 Yazçnçz !.. "  LINE 24 POSITION 22 REVERSE.
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 7.
           IF SW = 52 MOVE 0 TO SW GO 1.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 
           ACCEPT GADRES1 LINE 11 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 6.
       7.
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 8.
           IF SW = 52 MOVE 0 TO SW GO 6.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 
           ACCEPT GADRES2 LINE 12 POSITION KOL3
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 7.
       8.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 LOW
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 9.
           IF SW = 52 MOVE 0 TO SW GO 7.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT GTEL LINE 13 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 8.
       9.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 10.
           IF SW = 52 MOVE 0 TO SW GO 8.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT GBANKA-HES-NO LINE 14 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP CONVERT ON EXCEPTION SW GO 9.
       10.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 11.
           IF SW = 52 MOVE 0 TO SW GO 9.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT GDIGER LINE 15 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 10.
       11.
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 13.
           IF SW = 52 MOVE 0 TO SW GO 10.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
      *    ACCEPT GBANKA-HES-NO LINE 16 POSITION KOL3 LOW
      *    ACCEPT DIGER LINE 16 POSITION KOL3 LOW
      *           PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 11.
       12.
           IF SW = 1 MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 13.
           IF SW = 52 MOVE 0 TO SW GO 11.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt                                       "
                LINE 25 POSITION 1.
      *    ACCEPT GBORCU LINE 16 POSITION KOL3 LOW
      *           PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 11.
       13.
           DISPLAY
             "                                " LINE 25 POSITION 1 
             "     Kayçt YAPILIYOR ...                            "
                 LINE 25 POSITION 15 BLINK. 
      *    ACCEPT CEVAP LINE 25 POSITION 56 LOW
      *            PROMPT UPDATE ON EXCEPTION SW GO 11.
      *    DISPLAY " " LINE 24 ERASE EOS.
           IF CEVAP = "H" OR CEVAP = "h" PERFORM SIL MOVE 0 TO SW GO S4.
      *    IF SW NOT = 13  MOVE 0 TO SW GO 12.
       KAYIT.

           OPEN I-O GARSON.
           MOVE G-SIRA-NO1 TO G-SIRA-NO.
           WRITE GARSON-KAYIT INVALID KEY REWRITE GARSON-KAYIT.
           CLOSE GARSON.

      *    OPEN I-O SOZLES.
      *    REWRITE SOZLES-KAYIT INVALID WRITE SOZLES-KAYIT.
      *HB22.
      *    CLOSE SOZLES.

       SIL.
           MOVE "BLACK" TO FOREGROUND-COLOR
           DISPLAY SPACES SIZE 12 LINE 3 POSITION KOL3
                "                  " LINE 6 POSITION KOL3
                    CONTROL CONTROL-VALUE
                "                  " LINE 2 POSITION KOL3
                "                  " LINE 3 POSITION KOL3
                "                  " LINE 4 POSITION KOL3
                "                           " LINE 7 POSITION KOL3
                "                           " LINE 8 POSITION KOL3
                "                           " LINE 9 POSITION KOL3
      *      "    Doßum Tarihi :   /  /      " LINE 10 POSITION KOL1 LOW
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
           MOVE GTEMINAT-MIK TO Z-TEMINAT-MIK 
           MOVE GBORCU       TO Z-BORCU.
           MOVE G-SIRA-NO   TO Z-SIRA-NO.    
           MOVE PRIMI       TO Z-PRIMI.    
           DISPLAY Z-SIRA-NO LINE 5 POSITION KOL3 LOW
                        CONTROL CONTROL-VALUE
                G-AD          LINE 6 POSITION KOL3 LOW
      *         S-SOY         LINE 6 POSITION 32  LOW
      *         GTIC-UNVAN    LINE 7 POSITION KOL3 LOW 
      *         C-CINSI       LINE 8  POSITION KOL3 LOW
                Z-PRIMI       LINE 8 POSITION KOL3 LOW
                GDIGER        LINE 15 POSITION KOL3 LOW
                GDOGUM-YER    LINE 9  POSITION KOL3 LOW
                GDOGUM-YIL    LINE 10 POSITION KOL3 LOW
      *         GDOGUM-AY     LINE 10 POSITION 23   LOW
      *         GDOGUM-YIL    LINE 10 POSITION 26   LOW
                gADRES1       LINE 11 POSITION KOL3 LOW
                gADRES2       LINE 12 POSITION KOL3 low
                gTEL          LINE 13 POSITION KOL3 LOW
                GBANKA-HES-NO LINE 14 POSITION KOL3 LOW
                Z-BORCU      LINE 16 POSITION KOL3 LOW.
       SILME.
       
       SL1.
           DISPLAY
            "
      -"                       "
                LINE 24 POSITION 1 CONTROL CONTROL-VALUE
            "                          
      -"                       "
                LINE 25 POSITION 1 LOW CONTROL CONTROL-VALUE.
           DISPLAY 
             "    SiLiNECEK CARò KART BiLGiSAYAR NO YAZINIZ.    "
                    LINE 24 POSITION 14 BLINK LOW 
      *    " <F5>_ Alfabetik Liste , <Esc>_ Vazgeáme "
      *     LINE 25 POSITION 1 REVERSE LOW.
           ACCEPT G-SIRA-NO1 LINE 5 POSITION KOL3 LOW PROMPT UPDATE
                  NO BEEP ON EXCEPTION SW GO S4.
           DISPLAY 
             "                                                  "
                    LINE 24 POSITION 17.
           IF G-SIRA-NO1 = SPACES GO SL2.
           MOVE G-SIRA-NO1 TO G-SIRA-NO.

           OPEN INPUT GARSON.
           READ GARSON RECORD KEY G-SIRA-NO INVALID KEY
             DISPLAY
               "        Bu Sçrada Bilgi Yok ...!            "
                 LINE 25 POSITION 17 BLINK LOW CLOSE GARSON 
             ACCEPT CEVAP LINE 25 POSITION 65 GO SILME.
           DISPLAY G-AD LINE 6 POSITION KOL3 LOW.
      *           S-SOY LINE 6 POSITION 32 LOW.
           PERFORM D1 GO SL4.
       SL2.
      *    DISPLAY SPACES  LINE 24 ERASE EOS
      *        " **   SiLiNECEK CARò AD GiRiNiZ   ** "
      *       LINE 24 POSITION 17 REVERSE LOW.
           ACCEPT G-AD LINE 6 POSITION KOL3 PROMPT NO BEEP ON
                  EXCEPTION SW DISPLAY SPACES SIZE 80 LINE 24 GO SL1.
       SL3.

           OPEN INPUT GARSON.
           READ GARSON RECORD KEY G-ADSOY INVALID KEY
            DISPLAY "                            " LINE 2 POSITION 27
              GO S3.
           DISPLAY G-SIRA-NO LINE 5 POSITION KOL3 LOW.
           PERFORM D1.
       SL4.
           close GARSON.
           DISPLAY
            "
      -"                       "
                LINE 24 POSITION 1 CONTROL CONTROL-VALUE
            "                          
      -"                       "
                LINE 25 POSITION 1 LOW CONTROL CONTROL-VALUE.
           DISPLAY
             "  CARò KART VE CARò HAREKET BòLGòLERò SòLòNECEK !.. "
                 LINE 24 POSITION 15  BLINK
            " KAYDI SiLMEK iSTiYORSANIZ <E> ve ENTER'a DOKUNUN   < > "
                 LINE 25 POSITION 14  BLINK.
           ACCEPT CEVAP  LINE 25 POSITION 67
                  PROMPT NO BEEP ON EXCEPTION SW MOVE 0 TO SW GO SIL.
      *    DISPLAY SPACES LINE 24 ERASE EOS.
           IF CEVAP = "E" OR CEVAP = "e"
                   GO DELET
                      ELSE
                   DISPLAY " KAYITLAR SiLiNMEDi ENTER'a DOKUNUN !..."
                     LINE 25 POSITION 15 BLINK LOW.
           CLOSE GARSON.
           ACCEPT CEVAP LINE 25 POSITION 60 NO BEEP.
           PERFORM SIL MOVE 0 TO SW GO SILME.

      *
      *  SIRA NO SIRALAMA
      *

       SIRA-NO.
      *    IF NEY = 4 AND G-AD = SPACES MOVE "A" TO G-AD.
      *    IF NEY = 5 AND S-SOY = SPACES MOVE "A" TO S-SOY.
      *    DISPLAY " " LINE 24 ERASE EOS.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY 
             "  PersonelKod   Personel Ad                Telefon "
                 LINE 2 POSITION 30 REVERSE CONTROL CONTROL-VALUE.   
       SIRA-NO2.
           MOVE 2 TO SAT. MOVE 0 TO J GEL ASAYI S.
           INITIALIZE ASAYI DIZ-AD-SOY.
           OPEN INPUT GARSON.
           IF NEY = 4
      *       MOVE 1 TO K      MOVE G-AD TO ADI
      *       PERFORM BUYUK 10 TIMES
      *       DISPLAY ADI LINE 3 POSITION 17 LOW
      *       MOVE ADI TO G-AD
      *       MOVE SPACES TO G-AD
              MOVE 2 TO SAT MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START GARSON KEY NOT LESS THAN G-AD INVALID KEY
              GO HATA.
           IF NEY = 3
              START GARSON KEY NOT LESS THAN G-SIRA-NO INVALID KEY
              GO HATA.
       S-OKU2.
           READ GARSON NEXT AT END MOVE 1 TO J CLOSE GARSON GO SON2.
      *     IF NEY = 4 MOVE G-AD TO ADI-K
      *    IF AAA(1) NOT = KARSILAS(1) MOVE 1 TO J CLOSE GARSON GO SON2.
           ADD 1 TO J.
           MOVE G-SIRA-NO TO SAYI1(J).
           MOVE gTEL       TO DIZ-TEL(J).
           MOVE G-AD      TO DIZ-AD(J).
           GO S-OKU2.
       SON2.
           ADD 1 TO SAT.
           IF SAYI1(J) = 0 DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
      *     MOVE SAYI1(J) TO DEG1(J)
           DISPLAY "≤ " LINE SAT POSITION 30 LOW 
                SAYI1(J) LINE SAT POSITION 32 LOW
              DIZ-TEL(J) LINE SAT POSITION 71 LOW
               DIZ-AD(J) LINE SAT POSITION 46 LOW.
           ADD 1 TO J.
        SIRA1.
           IF SAT > 23
             DISPLAY 
              " Yîn ve Page Tuülarçnç Kullançn. , <Enter> Seáme   "
             LINE 25 POSITION 30 REVERSE MOVE 3 TO SAT
             GO AK.
           IF SAYI1(J) = 0              ADD 1 TO SAT
             DISPLAY
              "≤                                                  "
                 LINE SAT POSITION 30 LOW
             ADD 1 TO SAT             DISPLAY
              " Yîn ve Page Tuülarçnç Kullançn. , <Enter> Seáme   "
               LINE SAT POSITION 30 REVERSE LOW  MOVE 3 TO SAT   GO AK.
           GO SON2.
        AK.
           SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J.             MOVE 22 TO SON SONZ.
           COMPUTE SON-1 = SON - 1.           
           COMPUTE SONZ-1 = SONZ - 1. MOVE 70 TO DON DONZ
           COMPUTE DON-1 = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1.        MOVE 0 TO K1.
       Z3.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           COMPUTE K1 = K + 2.
      *    DISPLAY JJJ LINE 25 POSITION 2 LOW.
       122.
           MOVE 0 TO SW.
           ACCEPT SAYI1(J) LINE K1 POSITION 32 UPDATE  REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
               MOVE SAYI1(J) TO G-SIRA-NO
               DISPLAY SAYI1(J) LINE K1 POSITION 32 LOW
                   CONTROL CONTROL-VALUE        GO AAA2.
           MOVE SAYI1(J) TO G-SIRA-NO.
           PERFORM SAG-TARAF.
           MOVE G-SIRA-NO TO G-SIRA-NO1 Z-SIRA-NO
           GO GARSON-OKU.
       AAA2.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27 PERFORM SAG-TARAF MOVE 0 TO SW GO S4.
           IF SW = 53 AND SAYI1(J) = spaces GO Z3.
           IF SW = 13 AND SAYI1(J) = SPACES PERFORM SAG-TARAF
              MOVE 0 TO SW GO S4.
           IF SW = 67 GO YUK-PEC2.
      *    IF SW = 68 PERFORM YUKARI.
           IF SW = 68 GO AS-PEC2.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 GO ASAGI2.
           IF SW = 13 PERFORM SAG-TARAF
              MOVE G-SIRA-NO TO G-SIRA-NO1 Z-SIRA-NO   GO GARSON-OKU.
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
            PERFORM SON2 UNTIL J = 176 OR SAYI1(J) = SPACES
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ MOVE 0 TO K1
             GO Z3.
           IF JJJ > 190 AND JJJ < 221
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J = 198 OR SAYI1(J) = SPACES
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ MOVE 0 TO K1
             GO Z3.
           IF JJJ > 211 AND JJJ < 243
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J = 210 OR SAYI1(J) = SPACES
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
           IF SAYI1(J2) = SPACES GO 122.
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
           DISPLAY SEC(K) LINE K1 POSITION 31 REVERSE LOW
                    CONTROL CONTROL-VALUE.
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


       SAG-TARAF.
           MOVE 2 TO SAT.
           PERFORM SAG-TARAF1 22 TIMES.
       SAG-TARAF1.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY 
              "                                                   "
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
      *    ADD 1 TO J.
      *    IF P ( J ) = 0 OR P ( J ) = 1 OR P ( J ) = 2 OR
      *       P ( J ) = 3 OR P ( J ) = 4 OR P ( J ) = 5 OR
      *       P ( J ) = 6 OR P ( J ) = 7 OR P ( J ) = 8 OR P ( J ) = 9
      *     NEXT SENTENCE ELSE MOVE 1 TO K.

       DELET.                   
           OPEN I-O GARSON.
           MOVE G-SIRA-NO1 TO G-SIRA-NO Y-CARI-NO.
           READ GARSON RECORD KEY G-SIRA-NO INVALID KEY 
             DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
               "  KAYIT BULUNUP, SiLiNEMEDi.  ENTER a Dokunun.  "       
                LINE 21 POSITION 15 LOW BLINK CLOSE GARSON GO CARI-SIL.
           DELETE GARSON.
           CLOSE GARSON.
           DISPLAY
            "
      -"                       "
                LINE 24 POSITION 1 CONTROL CONTROL-VALUE
            "                          
      -"                       "
                LINE 25 POSITION 1 LOW CONTROL CONTROL-VALUE.

           DISPLAY 
              "      CARò KART , SiLiNDi.     "       
                            LINE 24 POSITION 15 BLINK LOW
             "  CARò HAREKETLERò SòLMEK òÄòN ENTER A DOKUNUN .        " 
                            LINE 25 POSITION 15 BLINK LOW. 
           ACCEPT CEV LINE 25 POSITION 4 REVERSE
               ON EXCEPTION YO GO BASLA.



       CARI-SIL.
      *    MOVE 0 TO I-SAYAC.
           OPEN I-O CARI.
           MOVE G-SIRA-NO1 TO Y-CARI-NO.
           START CARI KEY NOT LESS THAN CARI-NO INVALID KEY
                      CLOSE CARI GO HS25.
      *    ACCEPT Y-CARI-NO LINE 2 POSITION 1 UPDATE REVERSE.
      *    IF I-SAYAC = 0  CLOSE CARI GO HS25.
      *    IF I-SAYAC = 0 MOVE 1 TO I-SAYAC GO HS8.
       HS8.
           READ CARI NEXT AT END GO HS9.
           IF G-SIRA-NO1 NOT = Y-CARI-NO GO HS9.
      *    ACCEPT Y-CARI-NO LINE 3 POSITION 1 UPDATE REVERSE.
      *    DELETE CARI.
           DELETE CARI INVALID KEY
              DISPLAY SPACE SIZE 74 LINE 23 POSITION 4
                "  KAYIT BULUNUP, SiLiNEMEDi.  ENTER a Dokunun.  "
                       LINE 23 POSITION 15
                 ACCEPT CEV LINE 22 POSITION 75
                 GO HS25.
      *     DISPLAY "  CARò KAYITLAR SiLiNòYOR.  ENTER a Dokunun.  "
      *    ACCEPT Y-CARI-NO LINE 24 POSITION 1 UPDATE REVERSE.
      *    ADD 1 TO I-SAYAC.
           GO HS8.
       HS9.
      *    IF I-SAYAC = 0 GO HS25.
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
           DISPLAY
            "
      -"                       "
                LINE 24 POSITION 1  CONTROL CONTROL-VALUE
            "                          
      -"                       "
                LINE 25 POSITION 1 LOW CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY 
               "     CARò HAREKET KAYITLARI SiLiNDi ..    "
                        LINE 24 POSITION 15 BLINK.
       HS25.
           CLOSE CARI.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY
            "                          
      -"                       "
                LINE 25 POSITION 1  CONTROL CONTROL-VALUE
      *    DISPLAY
               "    òûLEM TAMAM   ENTER A DOKUNUN ...    "
              LINE 25 POSITION 15 LOW  CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 24 POSITION 70 NO BEEP.
           GO BASLA.



       KAYIT-A.
      *    DISPLAY " " LINE 25 ERASE EOS.
           IF SW = 1 GO 12.
           IF SW = 2 PERFORM SIL MOVE 0 TO SW GO S3.
      *    IF SW = 3
      *       CALL "D-PERS.COB" USING G-SIRA-NO1
      *       CANCEL "D-PERS.COB"
      *       MOVE 0 TO SW
      *       PERFORM REN
      **     GO GARSON-OKU.
           IF SW = 10 GO CIKIS2.             
       SAYFA1.
      *    IF SW = 68  ADD 1 TO G-SIRA-NO1 
      *      MOVE G-SIRA-NO1 TO G-SIRA-NO 
      *       PERFORM GARSON-OKU1 THRU S-OKU.
      *    IF SW = 67  SUBTRACT 1 FROM G-SIRA-NO1 
      *       IF G-SIRA-NO1 = 0 MOVE 1 TO G-SIRA-NO1 END-IF
      *       MOVE G-SIRA-NO1 TO G-SIRA-NO 
      *       PERFORM GARSON-OKU1 THRU S-OKU.
       KAYIT2.
           IF SW = 1 GO 12.
           IF SW = 2 PERFORM SIL MOVE 0 TO SW GO S3.
           IF SW = 10 GO CIKIS2.             
      *    IF SW = 68  ADD 1 TO G-SIRA-NO1 
      *      MOVE G-SIRA-NO1 TO G-SIRA-NO 
      *       PERFORM GARSON-OKU1 THRU S-OKU.
      *    IF SW = 67  SUBTRACT 1 FROM G-SIRA-NO1 
      *       IF G-SIRA-NO1 = 0 MOVE 1 TO G-SIRA-NO1 END-IF
      *       MOVE G-SIRA-NO1 TO G-SIRA-NO 
      *       PERFORM GARSON-OKU1 THRU S-OKU.
       KAYIT1.
           DISPLAY " " LINE 25 ERASE EOS
            "<F1>_ KAYIT, <F2>_ Vazgeáme " LINE 25 POSITION 1 LOW.
      *     IF SW = 1 GO 13.
           IF SW = 2 PERFORM SIL  MOVE 0 TO SW
               GO S3.
      *    IF SW = 10 PERFORM D51A GO CIKIS2.              
       SAYFA.
           IF S = 0 MOVE 1 TO S.
           IF SAYI1(S) = SPACES MOVE 1 TO S.
           DISPLAY
               SAYI1(S) LINE 5 POSITION KOL3
              D-CINS(S) LINE 8 POSITION KOL3 
              DIZ-AD(S) LINE 6 POSITION KOL3
           MOVE SAYI1(S) TO G-SIRA-NO1 G-SIRA-NO Y-CARI-NO.

       GARSON-OKU1.
           OPEN INPUT GARSON.
           READ GARSON RECORD KEY G-SIRA-NO INVALID KEY CLOSE GARSON
               CLOSE GARSON MOVE 0 TO SW
               PERFORM SIL
               GO S-OKU.
           CLOSE GARSON.
           MOVE G-SIRA-NO  TO Z-SIRA-NO 
      *    DISPLAY Z-SIRA-NO LINE 2 POSITION 17 LOW
      *                 G-AD LINE 3 POSITION 17 LOW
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
      *    DISPLAY " " LINE 24 ERASE EOS.
           IF HA = "23" DISPLAY "  KAYIT BULUNAMADI  " 
              LINE 24 POSITION 10 REVERSE.
           IF HA = "91" DISPLAY "YAPISAL BOZUKLUK VAR"
              LINE 24 POSITION 10.
           IF HA = "22" DISPLAY "BU KAYIT DAHA ôNCE GiRiLDi"
              LINE 24 POSITION 10. 
           IF HA = "24" DISPLAY "     DiSK FULL      "
              LINE 24 POSITION 10.
           DISPLAY "<ENTER>'a DOKUNUN...!" LINE 24 POSITION 43 REVERSE.
           ACCEPT CEVAP LINE 24 POSITION 66.
       CIKIS1.
           CLOSE GARSON.
       CIKIS2.
           EXIT PROGRAM.
