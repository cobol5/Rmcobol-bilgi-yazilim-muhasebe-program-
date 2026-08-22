       IDENTIFICATION DIVISION.
       PROGRAM-ID.        CARIXX.

      *
      *                  Bu Program òZòN Kartç
      *              Bilgilerini òüler ve iüleme alçr.
      *

       AUTHOR. HASAN TURAN.
       DATE-WRITTEN.  18/2/1993.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. PLEXUS-P75.
       OBJECT-COMPUTER. PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           COPY "SICIL1.CBL".
      *    COPY "NUFUS1.CBL".
           COPY "ISME1.CBL".
           SELECT CARI ASSIGN TO RANDOM "CARI2.DAT"
                  ORGANIZATION INDEXED      ACCESS MODE DYNAMIC
                  RECORD KEY CARI-NO
                  ALTERNATE RECORD KEY ODEME-TARIH WITH DUPLICATES
                  FILE STATUS HA.
           COPY "BASLIK1.CBL".
           COPY "SOZLES1.CBL".
           SELECT PRIN ASSIGN TO PRINT "PRINTER" FILE STATUS HATA-PRINT.
      *    SELECT PRIN ASSIGN TO PRINT "Y".
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
      *COPY "FD-NUFUS.CBL".
       COPY "FD-CARI2.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-ISME.CBL".
       COPY "FD-SOZLE.CBL".

       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       01 DOKUM PIC X(96).
       WORKING-STORAGE SECTION.
       77 AD-SOY2       PIC X(22).
       77 AD-SOY        PIC X(22).
       77 BAS-SATIR     PIC 999.

       77 T-MIKTAR         PIC 9(16).
       77 ZT-MIKTAR        PIC ZZ,ZZZ,ZZZZZZ.
       77 TT-MIKTAR        PIC 9(16).
       77 ZTT-MIKTAR       PIC ZZ,ZZZ,ZZZZZZ.

       77 T-BORC           PIC 9(16).
       77 ZT-BORC          PIC ZZ,ZZZ,ZZZZZZ.
       77 TT-BORC          PIC 9(16).
       77 ZTT-BORC         PIC ZZ,ZZZ,ZZZZZZ.

       77 Z-KALAN          PIC -ZZZZZ,ZZZZZZ.
       77 KALAN            PIC S9(10).
       77 ZTT-KALAN        PIC -ZZZZ,ZZZ,ZZ9.
       77 TT-KALAN         PIC S9(10).

       77 TT-KIRA-BEDEL    PIC 9(16).
       77 ZTT-KIRA-BEDEL   PIC ZZZ,ZZZ,ZZZ.
       77 Z                PIC 9999.
       77 K1               PIC 9999.
       77 DATE-1           PIC X(6).

       1 TARIH REDEFINES DATE-1.
         2 T1-YIL                 PIC 9(2).
         2 T-AY                   PIC 9(2).
         2 T-GUN                  PIC 9(2).

       1 T-YIL.
         2 TX-YIL1                PIC 9(2).
         2 TX-YIL2                PIC 9(2).

       77 SICIL-NO2     PIC 9(4).

       1 ADI-K.
         2 KARSILAS   PIC X OCCURS 15 TIMES.
       1 ADI.
         2 AAA        PIC X OCCURS 25 TIMES.
       1 ZSEC.
         2 DEG1       PIC ZZZZ OCCURS 1500 TIMES.
       1 ASAYI.
         2 SAYI1      PIC 9(4) OCCURS 1500 TIMES.
         2 SOZ-NO     PIC 9(3) OCCURS 1500 TIMES.
       1 DIZ-AD-SOY.
         2 DIZ-SOY    PIC X(11)B OCCURS 1500 TIMES.

       1 DIZ-AD-SOY1.
         2 DIZ-AD     PIC X(11)B OCCURS 1500 TIMES.
         2 ISL-AD     PIC X(12)  OCCURS 1500 TIMES.

       1 DIZI.
         2 D-C-SOZLES-NO  PIC 9999   OCCURS 250 TIMES.
         2 D-DUSUNCE      PIC X(10)  OCCURS 250 TIMES.
         2 D-DONEM-NO     PIC 999    OCCURS 250 TIMES.
         2 D-O-GUN        PIC 99     OCCURS 250 TIMES.
         2 D-O-YIL        PIC 9999   OCCURS 250 TIMES.
         2 D-O-AY         PIC 99     OCCURS 250 TIMES.
         2 D-O-NO         PIC XXXXX  OCCURS 250 TIMES.
         2 D-C-ACIKLAMA   PIC X(25)  OCCURS 250 TIMES .
         2 D-MIKTAR       PIC 9(15)  OCCURS 250 TIMES.

       1 DD-CARI.
         2 D-CARI-TOPLAM  PIC 99      OCCURS 250 TIMES.

       1 DIZI2.
         2 Z-C-SOZLES-NO  PIC ZZZZ          OCCURS 250 TIMES.
         2 Z-DONEM-NO     PIC ZZZ           OCCURS 250 TIMES.
         2 Z-O-GUN        PIC ZZ            OCCURS 250 TIMES.
         2 Z-O-AY         PIC ZZ            OCCURS 250 TIMES.
         2 Z-O-YIL        PIC ZZZZ          OCCURS 250 TIMES.
         2 Z-O-NO         PIC XXXXX         OCCURS 250 TIMES.
         2 Z-C-ACIKLAMA   PIC X(25)         OCCURS 250 TIMES.
         2 Z-MIKTAR       PIC ZZZ,ZZZZZZ    OCCURS 250 TIMES.
         2 Z-CARI-TOPLAM  PIC ZZ            OCCURS 250 TIMES.

       77 HATA-PRINT     PIC XX.
       77 K              PIC 9999.
       77 KK             PIC 9999.
       77 T              PIC 9999.
       77 I              PIC 9999.
       77 J              PIC 9999.
       77 J-1            PIC 9999.
       77 S              PIC 9999.
       77 Z-S            PIC ZZZZ.
       77 S-SON          PIC 9999.
       1 SOZ-TAR.
         3 BAS-SOZ-YIL1      PIC 9999.
         3 BAS-SOZ-AY1       PIC 99.
         3 BAS-SOZ-GUN1      PIC 99.
         3 BIT-SOZ-YIL1      PIC 9999.
         3 BIT-SOZ-AY1       PIC 99.
         3 BIT-SOZ-GUN1      PIC 99.
       1 Y-TARIH.
         2 Y-YIL      PIC 9999.
         2 Y-AY       PIC 99.
         2 Y-GUN      PIC 99.
       1 ZY-TARIH.
         2 ZY-YIL      PIC ZZZZ.
         2 PIC X       VALUE "/".
         2 ZY-AY       PIC ZZ.
         2 PIC X       VALUE "/".
         2 ZY-GUN      PIC ZZ.
       77 ISLETME-NO1    PIC 9(4).
       77 ISME-NO1       PIC 9(4).
       77 CARI-TOPLAM    PIC 9(4).
       77 Z-KIRA-BEDEL   PIC ZZZ,ZZZ,ZZZ.
       77 L              PIC 9999.
       77 J2             PIC 9999.
       77 S2             PIC 9999.
       77 J3             PIC 9999.
       77 JJJ            PIC 9999.
       77 C-SOZLES-NO1   PIC 999.
       77 C-SOZLES-NO2   PIC 999.
       77 SOZLES-NO2     PIC 999.
       77 YIL3           PIC 9999.
      *77 CARI-HAK       PIC 9999.
       77 SSS            PIC 9999.
       77 SS             PIC 9999.
       77 AL             PIC X.
       77 SAYFA1         PIC 999.
       77 Z-SAYFA1       PIC ZZZ.
       77 SAYFA3         PIC 999.
       77 T-SAT          PIC 999.
       77 Z-SAYFA3       PIC ZZZ.
       77 SON-SAYAC      PIC 999.
       77 SON            PIC 99.
       77 SON-1          PIC 99.
       77 DON            PIC 99.
       77 DON-1          PIC 99.
       77 SONZ           PIC 99.
       77 SONZ-1         PIC 99.
       77 DONZ           PIC 99.
       77 DONZ-1         PIC 99.
       77 SAT            PIC 999.
       77 SAT33          PIC 999.
       77 HA             PIC XX.
       77 SW             PIC 99.
       77 N              PIC 99.
       77 N1             PIC 99.
       77 NEY            PIC 99.
       77 YO             PIC 99.
       77 CEV            PIC X.
       77 CEVAP          PIC X.
       77 SICIL-NO1      PIC 9999.
       77 Y-SIRA-NO      PIC 9999.
       77 Z-SIRA-NO      PIC ZZZZ.
       77 O-GUN2         PIC 99.
       77 O-YIL2         PIC 9.
       77 KID-GOSTERGE2  PIC 9(4).
       77 UCRET2         PIC 9(10).
       77 S-SIRA-NO1     PIC 9(4).
       01 BOS            PIC X VALUE " ".
       77 KULLAN-CARI    PIC 99.
       77 KALAN-CARI     PIC 99.
       77 S-CARI-SAYAC2  PIC 99.
       77 AKCIZ2         PIC X(234) VALUE ALL "H:".
       77 KIMLIK-NO1     PIC 9(4).
       1 SAT1.
          2 PIC X(37)  VALUE "          ".
          2 Z-BASLIK1   PIC X(30).
          2 PIC X(36)   VALUE ALL SPACES.
          2 PIC X(8)    VALUE "Sayfa : ".
          2 Z-SAYFA     PIC Z(3).
       1 SAT2.
          2 PIC X(37)  VALUE "          ".
          2 Z-BASLIK2  PIC X(30).
          2 PIC X(11)  VALUE SPACES.
       01 SAT3.
          2 PIC X(14) VALUE "òületme Adç :".
          2 Z-ISME    PIC X(15).
          2 PIC X(20) VALUE "     òületici Adç :".
          2 Z-SOY     PIC X(12).
          2 Z-ADI     PIC X(12).

       1 SAT5.
         2 PIC X(55) VALUE
          "⁄ƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒ".
         2 PIC X(61) VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒø".

       1 SAT6.
         2 PIC X(55) VALUE
          "≥Dînem ≥            ≥                            ≥    ".
         2 PIC X(61) VALUE  "   ôdeme    ≥".

       1 SAT7.
         2 PIC X(55) VALUE
          "≥  No  ≥    Tarihi  ≥ Aáçklama                   ≥    ".
         2 PIC X(61) VALUE  "  Miktarç   ≥".

       1 SAT9.
         2 PIC X(55) VALUE
          "≥      ≥            ≥                            ≥    ".
         2 PIC X(61) VALUE  "            ≥".

       1 SATIR-A.
          2 Z-BIT-YIL     PIC ZZ.
          2         PIC X(4) VALUE "|   ".
          2 Z-KALAN-CARI  PIC ZZ.
          2         PIC X(5) VALUE "  |  ".
          2 Z-DUSUNCELER  PIC X(15).
          2         PIC X(5) VALUE "    |".
       77 AL PIC X(13).
       77 AAAA PIC 99.
       77 C-CINS         PIC X.
       77 C-CIN          PIC 9.
       1 SATIR12.
         2 PIC X(54) VALUE
         "√ƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒ".
         2 PIC X(61) VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒ¥".

       1 SATIR13.
          2               PIC X(2) VALUE "≥ ".
          2 Z-DONEM       PIC Z(4).
          2               PIC X(3) VALUE " ≥ ".
          2 Z-O-GUN1      PIC ZZ.
          2               PIC X    VALUE  "/".
          2 Z-O-AY1       PIC ZZ.
          2               PIC X    VALUE  "/".
          2 Z-O-YIL1      PIC ZZZZ.
          2               PIC X(3) VALUE  " - ".
          2 Z-C-ACIKLAMA1 PIC X(25).
          2               PIC X(4) VALUE  "  ≥ ".
          2 Z-MIKTAR1     PIC ZZZ,ZZZ,ZZZ,ZZZ.
          2               PIC X(3) VALUE " ≥ ".
       1 SATIR14.
         2 PIC X(54) VALUE
          "≥                         ≥     ≥      ≥      ≥      ≥".
         2 PIC X(61) VALUE
          "            ≥            ≥             ≥".
       1 SATIR15.
         2 PIC X(54) VALUE
          "¿ƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒ".
         2 PIC X(61) VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒŸ".
       1 TARIH.
         2 YIL      PIC 99.
         2 SILES1   PIC X.
         2 AY       PIC 99.
         2 SILES2   PIC X.
         2 GUN      PIC 99.
       77 AKCIZ2         PIC X(79) VALUE ALL "-".
       77 AL             PIC X(12).
       COPY "RENK.CBL".
       COMMUNICATION SECTION.
      *77 AL4            PIC X(12).
     
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON CARI SICIL PRIN SOZLES 
               ISME.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           ACCEPT DATE-1 FROM DATE.
           MOVE "M"     TO C-CINS.     MOVE 1     TO C-CINSI.
           MOVE 19      TO TX-YIL1.
           MOVE T1-YIL  TO TX-YIL2.
      *    IF T-AY = 12 ADD 1 TO TX-YIL2 MOVE 0 TO T-AY.
           MOVE T-AY    TO BIT-SOZ-AY1 BAS-SOZ-AY1
           MOVE T-GUN   TO BIT-SOZ-GUN1.
           MOVE 1       TO BAS-SOZ-GUN1.
           MOVE T-YIL   TO D-O-YIL(1)  BIT-SOZ-YIL1 BAS-SOZ-YIL1
           MOVE 6 TO BAS-SATIR.

      *    COMPUTE T-AY3 = T-AY + 1.
      *    MOVE T-AY   TO ZT-AY MAAS-AY.
       H2.
           OPEN INPUT BASLIK.
           READ BASLIK NEXT AT END GO AL.
       AL.
           CLOSE BASLIK.
           MOVE BASLIK1 TO Z-BASLIK1.      MOVE BASLIK2 TO Z-BASLIK2.
           MOVE 1 TO S-SIRA-NO1.
           MOVE ZEROES TO ADI.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
       HH2.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           MOVE "WHITE" TO BACKGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.
       HH. 
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY 
             "               Cari No : ____ "
             LINE 10 POSITION 3 LOW CONTROL CONTROL-VALUE

             "            Cari Cinsi : _ (M/S/H)"
             LINE 11 POSITION 3 LOW CONTROL CONTROL-VALUE
             "        Baülama Tarih : __/__/____ (GÅn/Ay/Yçl)"
             LINE 12 POSITION 3 LOW CONTROL CONTROL-VALUE
             "          Bitiü Tarih : __/__/____ (GÅn/Ay/Yçl)"
             LINE 13 POSITION 3 LOW.

      *      "F1Ekran, F2Yazçcç "    LINE 24 POSITION 1  LOW
      *    LINE 2 POSITION 31 REVERSE LOW CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " CARò HESAP                                        
      - "      BORÄLANMA-ôDEME TAKòP "
             LINE 1 POSITION 1 REVERSE CONTROL CONTROL-VALUE.
******************
           MOVE 0 TO SW.
       H1.
           MOVE 0 TO NEY AAAA SW YO S-SIRA-NO.
       KARAR.
           IF SW = 10 OR SW = 27 GO MENU.
           MOVE 0 TO ISME3 ISCI-KOD2.
           PERFORM SAYFA.
           IF SW = 5 MOVE 0 TO S-SIRA-NO    MOVE 3 TO NEY GO SIRA-NO.
           IF SW = 7 MOVE SPACES TO S-ADSOY MOVE 7 TO NEY GO SIRA-NO.
           IF SW = 1  OR SW = 3 GO EKRAN.
      *    IF SW = 3 GO HS.
      *    IF SW = 53 MOVE 0 TO SW GO HB3.
       SIRA-GIR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 23 ERASE EOS 
           "F1Ekran, F2      , F3 òsim Sçralç,   F5          , F6       
      -"       " LINE 24 POSITION 1  LOW CONTROL CONTROL-VALUE
      *    "F7Alfabetik Liste,   Pg DownBir sonraki Kayçt, Pg UpBir înce
      *"ki Kayçt" LINE 25 POSITION 1 LOW
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE 0 TO AAAA .
           DISPLAY "F1" LINE 24 POSITION 1  LOW CONTROL CONTROL-VALUE
                   "F2" LINE 24 POSITION 10 LOW
                   "F3" LINE 24 POSITION 20 LOW
      *            "F4" LINE 24 POSITION 27 LOW
                   "F5" LINE 24 POSITION 38 LOW
                   "F6" LINE 24 POSITION 52 LOW
                   "F7" LINE 25 POSITION 1  LOW
              "Pg Down" LINE 25 POSITION 22 LOW
                "Pg Up" LINE 25 POSITION 48 LOW.
           IF SW = 5 MOVE 0 TO S-SIRA-NO MOVE 4 TO NEY GO SIRA-NO.
       BA-1.
           DISPLAY 
      *     " " LINE 23 ERASE EOS
                  C-CINS       LINE 11 POSITION 27 LOW
                  BAS-SOZ-GUN1  LINE 12 POSITION 27 LOW
                  BAS-SOZ-AY1  LINE 12 POSITION 30 LOW
                  BAS-SOZ-YIL1 LINE 12 POSITION 33 LOW
                  BIT-SOZ-GUN1 LINE 13 POSITION 27 LOW
                  BIT-SOZ-AY1  LINE 13 POSITION 30 LOW
                  BIT-SOZ-YIL1 LINE 13 POSITION 33 LOW
           IF SW = 52 MOVE 0 TO SW GO HS6.
           IF SW = 53 MOVE 0 TO SW GO BA-2.
           IF SW = 27 OR SW = 0 MOVE 0 TO SW GO MENU.
           IF SW = 1  OR SW = 3 GO EKRAN.
           ACCEPT S-SIRA-NO1 LINE 10 POSITION 27 NO BEEP PROMPT UPDATE
                  LOW ON EXCEPTION SW
                  MOVE 0 TO AAAA GO BA-1.
      *     IF  BAS-SOZ-AY1 > 12 GO BS51.
       BA-2.
           DISPLAY 
                  C-CINS       LINE 11 POSITION 27 LOW
                  BAS-SOZ-GUN1 LINE 12 POSITION 27 LOW
                  BAS-SOZ-AY1  LINE 12 POSITION 30 LOW
                  BAS-SOZ-YIL1 LINE 12 POSITION 33 LOW
                  BIT-SOZ-GUN1 LINE 13 POSITION 27 LOW
                  BIT-SOZ-AY1  LINE 13 POSITION 30 LOW
                  BIT-SOZ-YIL1 LINE 13 POSITION 33 LOW
           IF SW = 52 MOVE 0 TO SW GO BA-1.
           IF SW = 53 MOVE 0 TO SW GO B5.
           IF SW = 27 MOVE 0 TO SW GO MENU.
           IF SW = 1  OR SW = 3 GO EKRAN.
           ACCEPT C-CINS LINE 11 POSITION 27 NO BEEP PROMPT UPDATE
                  LOW ON EXCEPTION SW
                  MOVE 0 TO AAAA GO BA-2.
      *     IF  BAS-SOZ-AY1 > 12 GO BS51.
       B5.
           MOVE 0 TO AAAA 
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           IF SW = 52 MOVE 0 TO SW GO BA-2.
           IF SW = 53 MOVE 0 TO SW GO BS51.
           ACCEPT BAS-SOZ-GUN1 LINE 12 POSITION 27 NO BEEP PROMPT UPDATE
                  LOW ON EXCEPTION SW GO B5.
           IF BAS-SOZ-GUN1 > 31 GO B5.
       BS51.
           IF SW = 52 MOVE 0 TO SW GO B5.
           IF SW = 53 MOVE 0 TO SW GO BS6.
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           ACCEPT BAS-SOZ-AY1 LINE 12 POSITION 30 NO BEEP PROMPT UPDATE
                  LOW ON EXCEPTION SW
                  MOVE 0 TO AAAA GO BS51.
           IF  BAS-SOZ-AY1 > 12 GO BS51.
       BS6.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           IF SW = 52 MOVE 0 TO SW GO BS51.
           IF SW = 53 MOVE 0 TO SW GO h5.
           IF SW = 1  OR SW = 3 GO EKRAN.
      *     DISPLAY " " LINE 23 ERASE EOS
      *          "    Sîzleüme tarihi.    " LINE 23 POSITION 20 REVERSE
           ACCEPT BAS-SOZ-YIL1 LINE 12 POSITION 33 NO BEEP LOW
                  PROMPT UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO BS6.
           IF  BAS-SOZ-YIL1 < 0 GO BS6.

       H5.
           MOVE 0 TO AAAA 
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 27 MOVE 0 TO SW GO MENU.
           IF SW = 52 MOVE 0 TO SW GO BS6.
           IF SW = 53 MOVE 0 TO SW GO HS51.
           ACCEPT BIT-SOZ-GUN1 LINE 13 POSITION 27 NO BEEP PROMPT
                  UPDATE LOW ON EXCEPTION SW GO H5.
           IF  BIT-SOZ-GUN1 > 31 GO H5.
       HS51.
           IF SW = 52 MOVE 0 TO SW GO H5.
           IF SW = 53 MOVE 0 TO SW GO HS6.
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           ACCEPT BIT-SOZ-AY1 LINE 13 POSITION 30 NO BEEP PROMPT 
                  UPDATE LOW ON EXCEPTION SW
                  MOVE 0 TO AAAA GO HS51.
           IF  BIT-SOZ-AY1 > 12 GO HS51.
       HS6.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           IF SW = 52 MOVE 0 TO SW GO HS51.
           IF SW = 53 MOVE 0 TO SW GO EKRAN.
           IF SW = 1  OR SW = 3 GO EKRAN.
      *    DISPLAY " " LINE 23 ERASE EOS
      *          "    Sîzleüme tarihi.    " LINE 23 POSITION 20 REVERSE
           ACCEPT BIT-SOZ-YIL1 LINE 13 POSITION 33 NO BEEP LOW
                  PROMPT UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO HS6.
           IF BIT-SOZ-YIL1 < 0 GO HS6.
       EKRAN.
           MOVE 0 TO TT-MIKTAR TT-KALAN TT-BORC TT-KIRA-BEDEL.
           IF C-CINS = "H" OR  C-CINS = "h" MOVE 0 TO C-CIN.
           IF C-CINS = "M" OR  C-CINS = "m" MOVE 1 TO C-CIN.
           IF C-CINS = "S" OR  C-CINS = "s" MOVE 2 TO C-CIN.
       BASLIK.
           MOVE 2 TO SAT.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (5) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY
           "                            ≥Son ôdeme ≥Borálanma / ≥MÅüteri
      -" ôdeme/≥            " LINE 1 POSITION 1 CONTROL CONTROL-VALUE
           "    Cari Adç                ≥  Tarihi  ≥Satçcçya ôde≥Satçcçy
      -"a Borá ≥    Bakiye  " LINE 2 POSITION 1.

           MOVE 1 TO SAYFA1 Z-SAYFA1.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY BIT-SOZ-GUN1 LINE 1 POSITION 1 CONTROL CONTROL-VALUE
                   BIT-SOZ-AY1  LINE 1 POSITION 4 
                   BIT-SOZ-YIL1 LINE 1 POSITION 7.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.

       ISLETME.

       SOZ-OKU.
           MOVE 1 TO Y-CARI-NO.
       H4A.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE S-SIRA-NO1 TO S-SIRA-NO Y-CARI-NO.
      *    MOVE 1 TO S-SIRA-NO.
           OPEN INPUT SICIL.
           IF SW = 3
              MOVE SPACES TO S-ADSOY
      *       MOVE BAS-SOZ-YIL1 TO O-YIL
              START SICIL KEY NOT LESS THAN S-ADSOY INVALID KEY
              CLOSE SICIL GO BASLA.
       BASLA.
           READ SICIL NEXT AT END GO BITTI2.
      *     ACCEPT S-ADSOY LINE 25 UPDATE.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           IF C-CIN = 0 GO ACIL.
           IF C-CIN NOT = C-CINSI GO BASLA.
       ACIL.
           MOVE S-SIRA-NO TO Y-CARI-NO.
           MOVE 1 TO I-SAYAC J SON-SAYAC.
           MOVE 0 TO T-SAT CARI-TOPLAM.
           OPEN INPUT CARI.
           IF HA = "35" CLOSE CARI 
             DISPLAY " KAYIT YOK.. " LINE 25 POSITION 1 REVERSE GO B5.

      *    IF SW = 1
           START CARI KEY NOT LESS THAN CARI-NO INVALID KEY
              CLOSE CARI GO BASLA.

      *    IF SW = 3
      *       MOVE 0 TO O-GUN O-AY
      *       MOVE BAS-SOZ-YIL1 TO O-YIL
      *       START CARI KEY NOT LESS THAN ODEME-TARIH INVALID KEY
      *       CLOSE CARI GO BASLA.

           MOVE 1 TO I-SAYAC J SON-SAYAC I.
           MOVE 0 TO T-MIKTAR T-BORC O-GUN ZY-GUN O-AY ZY-AY
                  O-YIL ZY-YIL.

       S-OKU2.
           READ CARI NEXT AT END GO DEVAM.
           IF BAS-SOZ-YIL1 > O-YIL GO S-OKU2.
           IF BIT-SOZ-YIL1 < O-YIL GO S-OKU2.
           IF Y-CARI-NO = S-SIRA-NO   NEXT SENTENCE  ELSE   GO DEVAM.

      *    IF Y-CARI-NO = 43
      *       DISPLAY ODEME-TARIH LINE 23
      *       DISPLAY S-AD LINE 24
      *       ACCEPT BORCLANMA LINE 25 UPDATE.

           IF ( O-AY GREATER THAN BIT-SOZ-AY1 ) AND
                BIT-SOZ-YIL1 = O-YIL GO S-OKU2.

           IF ( O-AY LESS THAN BAS-SOZ-AY1 ) AND
                BAS-SOZ-YIL1 = O-YIL GO S-OKU2.

       I-OKU.
      *    MOVE C-ACIKLAMA   TO Z-C-ACIKLAMA(I) D-C-ACIKLAMA(I)
           MOVE I            TO SON-SAYAC.
           ADD  ODEME-MIKTAR TO T-MIKTAR.
           ADD  BORCLANMA    TO T-BORC.
           MOVE O-GUN        TO Y-GUN ZY-GUN
           MOVE O-AY         TO Y-AY  ZY-AY
           MOVE O-YIL        TO Y-YIL ZY-YIL
           ADD 1 TO I.
           GO S-OKU2.
       DEVAM.
           CLOSE CARI.

           COMPUTE KALAN = ( T-BORC - T-MIKTAR ).
      *    COMPUTE KALAN = ( KIRA-BEDEL - T-MIKTAR ).
           MOVE KALAN TO Z-KALAN

      *    COMPUTE T-MIKTAR = T-MIKTAR.
      *    COMPUTE KIRA-BEDEL = KIRA-BEDEL.

           MOVE T-MIKTAR   TO ZT-MIKTAR.
           ADD  T-MIKTAR   TO TT-MIKTAR.
           MOVE T-BORC     TO ZT-BORC.     ADD T-BORC   TO TT-BORC.
           ADD  KALAN      TO TT-KALAN.
           ADD  KIRA-BEDEL TO TT-KIRA-BEDEL.
      *    DISPLAY S-AD LINE 24 POSITION 50
           IF T-MIKTAR = 0 AND T-BORC = 0 GO BASLA.
       SON2.
           ADD 1 TO SAT J I.
           IF T-MIKTAR = 0 AND T-BORC = 0 GO S-OKU2.
           IF BIT-SOZ-AY1 = Y-AY AND BIT-SOZ-GUN1 NOT LESS THAN Y-GUN
              AND ( T-MIKTAR > 0 OR T-BORC > 0 )
              MOVE COLOR-NAME (1) TO FOREGROUND-COLOR
                  ELSE
              MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
              DISPLAY " ôDEME YOK ! " LINE SAT POSITION 70 BLINK LOW
                  CONTROL CONTROL-VALUE.

      *    IF KALAN = 0 OR KALAN < 0
      *       DISPLAY "ôdeme Bitti." LINE SAT POSITION 70 LOW
      *                CONTROL CONTROL-VALUE.

           MOVE KIRA-BEDEL TO Z-KIRA-BEDEL.
      *    PERFORM ISME4 THRU ISME5.

           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR
           DISPLAY S-AD LINE SAT POSITION 1  LOW CONTROL CONTROL-VALUE
              TIC-UNVAN LINE SAT POSITION 23 LOW
                 ZY-GUN LINE SAT POSITION 30 LOW
                    "." LINE SAT POSITION 32 LOW
                  ZY-AY LINE SAT POSITION 33 LOW
                    "." LINE SAT POSITION 35 LOW
                 ZY-YIL LINE SAT POSITION 36 LOW
                ZT-BORC LINE SAT POSITION 41 LOW
              ZT-MIKTAR LINE SAT POSITION 54 LOW
                Z-KALAN LINE SAT POSITION 68 LOW.

           IF SAT > 22 
              MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
              DISPLAY "'<ENTER>_ DîkÅme Devam , M_ MenÅ   < >'"
              LINE 25 POSITION 24 REVERSE CONTROL CONTROL-VALUE
              MOVE TT-BORC       TO ZTT-BORC  
              MOVE TT-MIKTAR     TO ZTT-MIKTAR
              MOVE TT-KALAN      TO ZTT-KALAN
              MOVE TT-KIRA-BEDEL TO ZTT-KIRA-BEDEL
              DISPLAY ZTT-MIKTAR LINE 24 POSITION 54 REVERSE
                      ZTT-BORC   LINE 24 POSITION 40 REVERSE
                      ZTT-KALAN  LINE 24 POSITION 68 REVERSE
                  ELSE
             GO BASLA.
       E14.  
           ACCEPT CEVAP LINE 25 POSITION 60 
              PROMPT ON EXCEPTION YO CLOSE SOZLES GO MENU.
           PERFORM BASLIK.
           IF CEVAP = "M" OR CEVAP = "m" CLOSE SOZLES GO MENU.
           GO BASLA.
       BITTI2.

           DISPLAY " " LINE 24 ERASE EOS
              "  * * *  DOKUM BiTTi ENTER 'E DOKUNUN  * * *  "
              LINE 25 POSITION 16 .
           CLOSE SICIL.

           MOVE TT-BORC       TO ZTT-BORC  
           MOVE TT-MIKTAR     TO ZTT-MIKTAR
           MOVE TT-KALAN      TO ZTT-KALAN
           MOVE TT-KIRA-BEDEL TO ZTT-KIRA-BEDEL
           DISPLAY ZTT-MIKTAR LINE 24 POSITION 54 REVERSE
                     ZTT-BORC LINE 24 POSITION 40 REVERSE
                    ZTT-KALAN LINE 24 POSITION 68 REVERSE
           ACCEPT CEV LINE 25 POSITION 72 PROMPT
                  ON EXCEPTION YO CLOSE SOZLES GO MENU.
           GO HH2.

       YAZICI.
           DISPLAY SPACES LINE 24 ERASE EOS
              "  80'lik Kaßçt Kullançnçz.. " LINE 24 POSITION 2
              reverse

              " PRiNTER HAZIRSA <ENTER> 'A DOKUNUN , <Esc>_ Vazgeáme "
              LINE 25 POSITION 15 BLINK.
           ACCEPT CEVAP LINE 25 POSITION 76 PROMPT ON EXCEPTION
                  SW GO H1.
      *     MOVE S-SIRA-NO1 TO S-SIRA-NO Y-CARI-NO.
       HB1.
      *    OPEN INPUT SICIL.
      *HB2.
      *    READ SICIL RECORD KEY S-SIRA-NO INVALID KEY GO HATA-S.
      *    MOVE S-SIRA-NO    TO Z-KIMLIK
           MOVE S-AD         TO Z-ADI
      *     MOVE S-SOY        TO Z-SOY
      *    CLOSE SICIL.
           MOVE 0 TO SAYFA1
           OPEN OUTPUT PRIN.
       BASS.
           MOVE 7 TO SAT.              MOVE 0 TO SAYFA1.
      *    MOVE KURUM-SICIL-NO TO Z-SICIL
           PERFORM GOREV.
       T-OKU1.
           ADD 1 TO SAYFA1.            MOVE SAYFA1 TO Z-SAYFA.
           WRITE DOKUM FROM SAT1.      WRITE DOKUM FROM SAT2.
           WRITE DOKUM FROM BOS. 
           WRITE DOKUM FROM SAT3.      WRITE DOKUM FROM SAT5.
           WRITE DOKUM FROM SAT6.      WRITE DOKUM FROM SAT7       
           WRITE DOKUM FROM SATIR12    ADD 7 TO SAT.
       ZXC.
           MOVE 1 TO I-SAYAC.
      *    MOVE C-SOZLES-NO1 TO C-SOZLES-NO.
           MOVE ISME33 TO Y-CARI-NO.
           OPEN INPUT CARI.
       STAR1.
           START CARI KEY NOT LESS THAN CARI-NO INVALID KEY GO HATA-H.
       OKU1.
           READ CARI NEXT AT END GO BITTI.
           IF Y-CARI-NO = S-SIRA-NO
                          NEXT SENTENCE ELSE
              GO OKU1.
       EK1.
      *     IF C-SOZLES-NO = SPACES GO OKU1.
           PERFORM ISME THRU ISME1.
       
           MOVE DONEM-NO     TO Z-DONEM.
           MOVE O-GUN        TO Z-O-GUN1.
           MOVE O-AY         TO Z-O-AY1.
           MOVE O-YIL        TO Z-O-YIL1.
           MOVE ODEME-MIKTAR TO Z-MIKTAR(I) Z-MIKTAR1.
           MOVE C-ACIKLAMA   TO Z-C-ACIKLAMA1
           WRITE DOKUM FROM SATIR13.           WRITE DOKUM FROM SAT9.
           ADD 2 TO SAT.
           IF SAT > 60
              MOVE 0 TO SAT
              WRITE DOKUM FROM SATIR15         WRITE DOKUM FROM BOS         
              WRITE DOKUM FROM BOS             WRITE DOKUM FROM BOS 
              PERFORM T-OKU1.
           GO OKU1.
       BITTI.
           WRITE DOKUM FROM SATIR15
           DISPLAY " " LINE 24 ERASE EOS
              "* * *  DOKUM BiTTi ENTER 'E DOKUNUN  * * *"
              LINE 24 POSITION 16 BLINK.
           CLOSE CARI PRIN.
           ACCEPT CEV LINE 24 POSITION 62 PROMPT.
      *
      *  SIRA NO SIRALAMA
      *
       SIRA-NO2.
      *    IF NEY = 4 AND S-AD  = SPACES MOVE "A" TO S-AD.
      *    IF NEY = 5 AND S-SOY = SPACES MOVE "A" TO S-SOY.
           DISPLAY " " LINE 24 ERASE EOS.
           MOVE 2 TO SAT.        MOVE 0 TO S ASAYI.
           MOVE ZEROES TO ASAYI. MOVE SPACES TO DIZ-AD-SOY.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           DISPLAY "   Kod     òületme      òületici        "
              LINE 2 POSITION 38 REVERSE CONTROL CONTROL-VALUE.
           OPEN INPUT SOZLES.
           IF SW = 9
              START SOZLES KEY NOT LESS THAN M-AD INVALID KEY GO HATA.
           IF SW = 10
              MOVE 0 TO ISME33
              MOVE 0 TO SOZLES-NO
              START SOZLES KEY NOT LESS THAN SOZLES-KEY INVALID KEY
              GO HATA.
       S-OKU.
           READ SOZLES NEXT AT END MOVE 0 TO S CLOSE SOZLES GO SON.
      *    IF NEY = 4 MOVE S-AD TO ADI-K
      *       IF AAA(1) NOT = KARSILAS(1) MOVE 0 TO S CLOSE SOZLES 
      *       GO SON.
      *    IF NEY = 5 MOVE S-SOY TO ADI-K
      *       IF AAA(1) NOT = KARSILAS(1) MOVE 0 TO S CLOSE SOZLES 
      *       GO SON.
           ADD 1 TO S.
      *    ACCEPT S-AD LINE 24 POSITION 42 LOW UPDATE.
           MOVE ISME33 TO SAYI1(S).     MOVE M-SOY TO DIZ-SOY(S).
           MOVE M-AD   TO DIZ-AD(S).       
           PERFORM ISME4 THRU ISME5.
           MOVE ISME-AD TO ISL-AD(S).
           MOVE SOZLES-NO TO SOZ-NO(S).    
           GO S-OKU.
       SON.
           ADD 1 TO SAT S.
           IF SAYI1(S) = 0 DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           MOVE SAYI1(S) TO DEG1(S)
           DISPLAY 
             "≤      " LINE SAT POSITION 38 LOW
               DEG1(S) LINE SAT POSITION 39 LOW
                  "-"  LINE SAT POSITION 43 LOW
             SOZ-NO(S) LINE SAT POSITION 44 LOW
             ISL-AD(S) LINE SAT POSITION 49 LOW
             DIZ-AD(S) LINE SAT POSITION 60 LOW
            DIZ-SOY(S) LINE SAT POSITION 69 LOW.
        SIRA.
           IF SAT > 23
              DISPLAY " Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme "
              LINE 25 POSITION 38 REVERSE LOW MOVE 3 TO SAT
              GO AKTAR.
      *        ELSE
           IF SAYI1(S) = 0
             ADD 1 TO SAT
             DISPLAY "≤                                        "
                 LINE SAT POSITION 38 LOW
             ADD 1 TO SAT
                 DISPLAY " Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme "
                    LINE SAT POSITION 38 REVERSE LOW 
                    MOVE 3 TO SAT
              GO AKTAR.
           GO SON.

        AKTAR.
           MOVE S TO S-SON. ADD 1 TO S-SON.
           SUBTRACT 1 FROM S GIVING SSS SAYFA3 .
           MOVE 1 TO N S.             MOVE 22 TO SON SONZ.
           COMPUTE SON-1 = SON - 1.           
           COMPUTE SONZ-1 = SONZ - 1. MOVE 70 TO DON DONZ
           COMPUTE DON-1 = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1.        MOVE 0 TO N1.
       ZZ3.
      *    MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE N1 = N + 2.
        
           COMPUTE SAYFA3 = ( S - 1 ) / 22 + 1.
           MOVE SAYFA3 TO Z-SAYFA3      MOVE S TO Z-S.
           DISPLAY Z-SAYFA3 LINE 2 POSITION 73 REVERSE LOW.
           DISPLAY Z-S LINE 2 POSITION 77 REVERSE LOW.
      
       DUR.
           MOVE 0 TO SW.
           ACCEPT SAYI1(S) LINE N1 POSITION 39 UPDATE CONVERT REVERSE
                  LOW NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE SAYI1(S) TO DEG1(S) S-SIRA-NO
                  DISPLAY DEG1(S) LINE N1 POSITION 39 LOW 
                  GO AAA2.
           MOVE SAYI1(S) TO DEG1(S) ISME33  Y-CARI-NO. 
           MOVE SOZ-NO(S) TO C-SOZLES-NO1.
           PERFORM SAG-TARAF.
       AAA2.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27 PERFORM SAG-TARAF MOVE 0 TO SW GO BASLA.
           IF SW = 13 AND SAYI1(S) = 0  MOVE 0 TO SW GO BASLA.
           IF SW = 67 GO YUK-PEC.
      *     IF SW = 68 PERFORM YUKARI.
           IF SW = 68 GO AS-PEC.
           IF SW = 53 AND N1 = 24  MOVE 2 TO SAT
              SUBTRACT 21 FROM S PERFORM SON 22 TIMES
              GO ZZ3.
           IF SW = 53 AND SAYI1(S) = 0 GO ZZ3.
           IF SW = 52 AND N1 = 3 AND S NOT = 1 MOVE 2 TO SAT
              SUBTRACT 1 FROM S GIVING T       MOVE T TO S
              PERFORM YUK 22 TIMES
      *        DISPLAY DIZ-AD(1) LINE SAT POSITION 4 LOW
              MOVE T TO S
      *       MOVE S TO N
              GO ZZ3.
           IF SW = 52 GO YUKARI.
           IF SW = 53 GO ASAGI.
           IF SW = 13 MOVE 0 TO SW
              MOVE SAYI1(S) TO DEG1(S) ISME33 Y-CARI-NO
              MOVE SOZ-NO(S) TO C-SOZLES-NO1  SOZLES-NO SOZLES-NO2
              DISPLAY ISME33 LINE 1 POSITION 17
                  SOZLES-NO2 LINE 1 POSITION 22
              PERFORM ISME THRU ISME1
              GO SOZ-OKU.
       YUK-PEC.
           IF S < 23   
              MOVE 2 TO SAT N   MOVE 1 TO T S
              PERFORM YUK 21 TIMES 
              MOVE T TO S  MOVE 1 TO N
              GO ZZ3.
      *     SUBTRACT 1 FROM SAYFA3. 
           MOVE 2 TO SAT N
           SUBTRACT 22 FROM S GIVING T       MOVE T TO S
           PERFORM YUK 22 TIMES 
           MOVE T TO S  MOVE 1 TO N
           GO ZZ3.

       AS-PEC.
           MOVE 2 TO SAT.       MOVE S TO T      MOVE S-SON TO S
           PERFORM YUK 21 TIMES
           ADD 22 TO T
           MOVE 0 TO SW. MOVE T TO S
           GO ZZ3.
       ASAGI.
           IF N > SON-1 MOVE SON TO N  ELSE    ADD 1 TO N S.
           GO ZZ3.
       YUKARI.
           IF N < 2     MOVE 1 TO N    ELSE    SUBTRACT 1 FROM N S.
           GO ZZ3.
       YUK.
           ADD 1 TO SAT .
           IF SAYI1(S) = 0 DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           MOVE SAYI1(S) TO DEG1(S)
           DISPLAY 
             "≤      " LINE SAT POSITION 38 LOW
               DEG1(S) LINE SAT POSITION 41 LOW
            DIZ-SOY(S) LINE SAT POSITION 60 LOW
             DIZ-AD(S) LINE SAT POSITION 47 LOW.
           ADD 1 TO S.
           MOVE S TO S-SON.
      *YUKARI.
      *    MOVE S TO S2.
      *    ADD 22 TO S2
      *    IF SAYI1(S2) = 0 GO DUR.

       SIRA-NO.
      *    IF NEY = 4 AND ISME-NO = SPACES MOVE "A" TO ISME-NO.
      *    IF NEY = 5 AND S-SOY = SPACES MOVE "A" TO S-SOY.
           DISPLAY " " LINE 24 ERASE EOS.
           MOVE 2 TO SAT. MOVE 0 TO J ASAYI.
           MOVE ZEROES TO ASAYI.      MOVE SPACES TO DIZ-AD-SOY.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY 
             "  B.No Adç          Soyadç               "
             LINE 2 POSITION 40 REVERSE CONTROL CONTROL-VALUE    
           OPEN INPUT ISME.
           IF NEY = 4
            MOVE 1 TO K
            MOVE ISME-AD TO ADI
            PERFORM BUYUK 10 TIMES
            DISPLAY ADI LINE 3 POSITION 17 LOW
            MOVE ADI TO ISME-AD
            MOVE SPACES TO ISME-AD
            MOVE 2 TO SAT MOVE 0 TO J
            MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
            START ISME KEY NOT LESS THAN ISME-AD INVALID KEY GO HATA.
           IF NEY = 3
              START ISME KEY NOT LESS THAN ISME-NO INVALID KEY
              GO HATA.
       S-OKU2-1.
           READ ISME NEXT AT END MOVE 1 TO J CLOSE ISME GO SON2-1.
      *    IF NEY = 4 MOVE ISME-NO TO ADI-K
      *     IF AAA(1) NOT = KARSILAS(1) MOVE 1 TO J CLOSE ISME GO SON2-1.
           ADD 1 TO J.
           MOVE ISME-NO TO SAYI1(J).
           MOVE ISME-AD  TO DIZ-AD(J).
           GO S-OKU2-1.
       SON2-1.
           ADD 1 TO SAT.
           IF SAYI1(J) = 0 DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           MOVE SAYI1(J) TO DEG1(J)
           DISPLAY "≤      " LINE SAT POSITION 40 LOW 
            DEG1(J) LINE SAT POSITION 42 LOW
            DIZ-AD(J)  LINE SAT POSITION 47 LOW.
           ADD 1 TO J.
        SIRA1-1.
           IF SAT > 23
             DISPLAY "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
             LINE 25 POSITION 40 REVERSE LOW MOVE 3 TO SAT
             GO AK-1.
      *        ELSE
           IF SAYI1(J) = 0 
             ADD 1 TO SAT
             DISPLAY "≤                                        "
             LINE SAT POSITION 40 LOW 
             ADD 1 TO SAT
             DISPLAY
             "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
             LINE SAT POSITION 40 REVERSE LOW MOVE 3 TO SAT
             GO AK-1.
           GO SON2-1.
        AK-1.
           SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J.             MOVE 22 TO SON SONZ.
           COMPUTE SON-1 = SON - 1.           
           COMPUTE SONZ-1 = SONZ - 1. MOVE 70 TO DON DONZ
           COMPUTE DON-1 = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1.        
           MOVE 0 TO K1.
       Z3-1.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE K1 = K + 2.
      *    DISPLAY JJJ LINE 25 POSITION 2 LOW.
       12-1.
           MOVE 0 TO SW.
           ACCEPT SAYI1(J) LINE K1 POSITION 42 UPDATE CONVERT REVERSE
            LOW NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
            MOVE SAYI1(J) TO DEG1(J) ISME-NO
            DISPLAY DEG1(J) LINE K1 POSITION 42 LOW GO AAA2-1.
           MOVE SAYI1(J) TO DEG1(J) ISME-NO.
           PERFORM SAG-TARAF.
           MOVE ISME-NO TO ISME-NO1 Z-SIRA-NO
           GO ATA.
       AAA2-1.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27 PERFORM SAG-TARAF MOVE 0 TO SW GO ATA.
           IF SW = 53 AND SAYI1(J) = 0 GO Z3-1.
           IF SW = 13 AND SAYI1(J) = 0 PERFORM SAG-TARAF
              MOVE 0 TO SW GO ATA.
           IF SW = 67 GO YUK-PEC2-1.
      *     IF SW = 68 PERFORM YUKARI.
           IF SW = 68 GO AS-PEC2.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 GO ASAGI2.
           IF SW = 13 PERFORM SAG-TARAF
              MOVE ISME-NO TO ISME-NO1 Z-SIRA-NO
              GO ATA.
       YUK-PEC2-1.
           IF JJJ < 23 GO ATA.
           IF JJJ > 22 AND JJJ < 45
            MOVE 1 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM SON2 22 TIMES
      *     PERFORM SON2 UNTIL J = 23 OR SAYI1(J) = 0
            MOVE 1 TO J MOVE 22 TO JJJ MOVE 1 TO K MOVE 0 TO K1 
            GO ATA.
           IF JJJ > 43 AND JJJ < 67
            MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J = 45 OR SAYI1(J) = 0
            MOVE 23 TO J MOVE 1 TO K MOVE 44 TO JJJ MOVE 0 TO K1 
            GO ATA.
           IF JJJ > 64 AND JJJ < 89  
            MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J = 67 OR SAYI1(J) = 0
            MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 
                 GO ATA.
           IF JJJ > 85 AND JJJ < 111 
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *     DISPLAY " PAGE UP 2"  LINE 25 POSITION 10 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J = 89 OR SAYI1(J) = 0
            MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 
               GO ATA.
           IF JJJ > 106 AND JJJ < 133
             MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *     DISPLAY " PAGE UP 2"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J = 111 OR SAYI1(J) = 0
             PERFORM SON2 22 TIMES
            MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1
              GO ATA.
           IF JJJ > 127 AND JJJ < 155 
            MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *     DISPLAY " PAGE UP 2"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J = 132 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ MOVE 0 TO K1
             GO ATA.
           IF JJJ > 148 AND JJJ < 177 
            MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J = 154 OR SAYI1(J) = 0
            MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ MOVE 0 TO K1
             GO ATA.
           IF JJJ > 169 AND JJJ < 199
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J = 176 OR SAYI1(J) = 0
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ MOVE 0 TO K1
             GO ATA.
           IF JJJ > 190 AND JJJ < 221
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J = 198 OR SAYI1(J) = 0
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ MOVE 0 TO K1
             GO ATA.
           IF JJJ > 211 AND JJJ < 243
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J = 210 OR SAYI1(J) = 0
            MOVE 199 TO J MOVE 1 TO K MOVE 210 TO JJJ MOVE 0 TO K1
             GO ATA.
           GO ATA.
       AS-PEC2.
           IF JJJ < 22 GO ATA.
           IF JJJ > 21 AND JJJ < 44 
            MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J > 44 OR SAYI1(J) = 0
            MOVE 23 TO J MOVE 44 TO JJJ MOVE 1 TO K MOVE 0 TO K1 
            GO ATA.
           IF JJJ > 43 AND JJJ < 66  
            MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      PERFORM SON2 UNTIL J > 66 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
             MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 
             GO ATA.
           IF JJJ > 65 AND JJJ < 88  
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      PERFORM SON2 UNTIL J > 88 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
             MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 
            GO ATA.
           IF JJJ > 87 AND JJJ < 110 
            MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      DISPLAY " pAGE dOWN 89"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J > 110 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1 
            GO ATA.
           IF JJJ > 109 AND JJJ < 132 
            MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *      DISPLAY " pAGE dOWN 132"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J > 132 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ GO ATA.
           IF JJJ > 131 AND JJJ < 154 
            MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *     DISPLAY " pAGE dOWN 2"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J > 154 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ GO ATA.
           IF JJJ > 153 AND JJJ < 176 
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *     DISPLAY " pAGE dOWN 2"  LINE 25 POSITION 10 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J > 176 OR SAYI1(J) = 0
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ GO ATA.
           IF JJJ > 175 AND JJJ < 198 
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *     DISPLAY " pAGE dOWN 2"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J > 198 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ GO ATA.
           IF JJJ > 197 AND JJJ < 220 
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *     DISPLAY " pAGE dOWN 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J > 220 OR SAYI1(J) = 0
            MOVE 199 TO J MOVE 1 TO K MOVE 220 TO JJJ GO ATA.
           GO ATA.
       ASAGI2.
           IF K > SON-1 MOVE SON TO K  ELSE        ADD 1 TO K J.
           GO ATA.
       YUKARI2.
           IF K < 2 MOVE 1 TO K        ELSE        SUBTRACT 1 FROM K J.
           GO ATA.
      *YUKARI.
      *    MOVE J TO J2.
      *    ADD 22 TO J2
      *    IF SAYI1(J2) = 0 GO 12.

       SAYFA.
           IF SW = 68  ADD 1 TO S-SIRA-NO1 
             MOVE S-SIRA-NO1 TO S-SIRA-NO  MOVE 0 TO SW.
      *       PERFORM SICIL-OKU.
           IF SW = 67  SUBTRACT 1 FROM S-SIRA-NO1
              IF S-SIRA-NO1 = 0 MOVE 1 TO S-SIRA-NO END-IF
              MOVE S-SIRA-NO TO S-SIRA-NO MOVE 0 TO SW.
      *        PERFORM SICIL-OKU.
       SAG-TARAF.
           DISPLAY "                                           "
             LINE 2 POSITION 38 
           DISPLAY "                                           "
             LINE 3 POSITION 38 
           DISPLAY "                                           "
             LINE 4 POSITION 38 .
           PERFORM BASLIK.
           MOVE 1 TO SAYFA1 Z-SAYFA1.
           MOVE BAS-SATIR TO SAT33.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           PERFORM TEMIZ 19 TIMES.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
       TEMIZ.
           ADD 1 TO SAT33
           DISPLAY "                                         "
             LINE SAT33 POSITION 40 CONTROL CONTROL-VALUE.
       H5.
       HB521.
       HATA-H.
           PERFORM HATA.
           IF HA = "23" DISPLAY "CARI KUTUGUNDE KAYIT BULUNAMADI"
             LINE 23 POSITION 2 REVERSE.
           DISPLAY " ENTER 'E DOKUNUN " LINE 23 POSITION 50.
           CLOSE CARI.
           ACCEPT CEV LINE 23 POSITION 79 PROMPT ON
              EXCEPTION YO GO MENU.
       
      *    PERFORM H51.          PERFORM H5.
       AS.
           IF SSS > 22 AND SSS < 45
              MOVE 1 TO S MOVE 2 TO SAT MOVE 1 TO N
              PERFORM SON 22 TIMES
              MOVE 1 TO S MOVE 22 TO SSS MOVE 1 TO N MOVE 0 TO N1 
              GO ZZ3.
           IF SSS > 43 AND SSS < 67
              MOVE 23 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES  
              MOVE 23 TO S MOVE 1 TO N MOVE 44 TO SSS MOVE 0 TO N1 
              GO ZZ3.
           IF SSS > 64 AND SSS < 89  
              MOVE 45 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES  
              MOVE 45 TO S MOVE 1 TO N MOVE 66 TO SSS MOVE 0 TO N1 
              GO ZZ3.
           IF SSS > 85 AND SSS < 111 
              MOVE 67 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES  
              MOVE 67 TO S MOVE 1 TO N MOVE 88 TO SSS MOVE 0 TO N1
              GO ZZ3.
           IF SSS > 106 AND SSS < 133
              MOVE 89 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES
              MOVE 89 TO S MOVE 1 TO N MOVE 110 TO SSS MOVE 0 TO N1
              GO ZZ3.
           IF SSS > 127 AND SSS < 155 
              MOVE 111 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES  
              MOVE 111 TO S MOVE 1 TO N MOVE 132 TO SSS MOVE 0 TO N1
              GO ZZ3.
           IF SSS > 148 AND SSS < 177 
              MOVE 133 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES  
              MOVE 133 TO S MOVE 1 TO N MOVE 154 TO SSS MOVE 0 TO N1
              GO ZZ3.
           IF SSS > 169 AND SSS < 199
              MOVE 155 TO S MOVE 2 TO SAT MOVE 1 TO N
              PERFORM SON UNTIL S = 176 OR SAYI1(S) = 0
              MOVE 155 TO S MOVE 1 TO N MOVE 176 TO SSS MOVE 0 TO N1
              GO ZZ3.
           IF SSS > 190 AND SSS < 221
              MOVE 177 TO S MOVE 2 TO SAT MOVE 1 TO N
              PERFORM SON UNTIL S = 198 OR SAYI1(S) = 0
              MOVE 177 TO S MOVE 1 TO N MOVE 198 TO SSS MOVE 0 TO N1
              GO ZZ3.
           IF SSS > 211 AND SSS < 243
              MOVE 199 TO S MOVE 2 TO SAT MOVE 1 TO N
              PERFORM SON UNTIL S = 210 OR SAYI1(S) = 0
              MOVE 199 TO S MOVE 1 TO N MOVE 210 TO SSS MOVE 0 TO N1
              GO ZZ3.
           GO ZZ3.
       YU.
           IF SSS > 21 AND SSS < 44
              MOVE 23 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES  
              MOVE 23 TO S MOVE 44 TO SSS 
              MOVE 1 TO N MOVE 0 TO N1 
              GO ZZ3.
           IF SSS > 43 AND SSS < 66  
              MOVE 45 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES  
              MOVE 45 TO S MOVE 1 TO N 
              MOVE 66 TO SSS MOVE 0 TO N1 
              GO ZZ3.
           IF SSS > 65 AND SSS < 88  
              MOVE 67 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES  
              MOVE 67 TO S MOVE 1 TO N 
              MOVE 88 TO SSS MOVE 0 TO N1 
              GO ZZ3.
           IF SSS > 87 AND SSS < 110 
              MOVE 89 TO S MOVE 2 TO SAT MOVE 1 TO N 
              PERFORM SON 22 TIMES   MOVE 89 TO S 
              MOVE 1 TO N MOVE 110 TO SSS MOVE 0 TO N1 GO ZZ3.
           IF SSS > 109 AND SSS < 132 
              MOVE 111 TO S MOVE 2 TO SAT MOVE 1 TO N MOVE 0 TO N1 
              PERFORM SON 22 TIMES  
              MOVE 111 TO S MOVE 1 TO N MOVE 132 TO SSS GO ZZ3.
           IF SSS > 131 AND SSS < 154 
              MOVE 133 TO S MOVE 2 TO SAT MOVE 1 TO N MOVE 0 TO N1 
              PERFORM SON 22 TIMES  
              MOVE 133 TO S MOVE 1 TO N MOVE 154 TO SSS GO ZZ3.
           IF SSS > 153 AND SSS < 176 
              MOVE 155 TO S MOVE 2 TO SAT MOVE 1 TO N MOVE 0 TO N1 
              PERFORM SON 22 TIMES  
              MOVE 155 TO S MOVE 1 TO N MOVE 176 TO SSS GO ZZ3.
           IF SSS > 175 AND SSS < 198 
              MOVE 177 TO S MOVE 2 TO SAT MOVE 1 TO N MOVE 0 TO N1 
              PERFORM SON 22 TIMES  
              MOVE 177 TO S MOVE 1 TO N MOVE 198 TO SSS GO ZZ3.
           IF SSS > 197 AND SSS < 220 
              MOVE 199 TO S MOVE 2 TO SAT MOVE 1 TO N MOVE 0 TO N1 
              PERFORM SON UNTIL S > 220 OR SAYI1(S) = 0
              MOVE 199 TO S MOVE 1 TO N MOVE 220 TO SSS GO ZZ3.
             GO ZZ3.
      *
      *           SON KAYDI    S i L M E
      *
       HS.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            " SiLME DURUMUNDASINIZ    ... SON KAYIT SiLiNiR ..! "       
           LINE 22 POSITION 15.
       HSA.
           ACCEPT S-SIRA-NO1 LINE 5 POSITION 28 ON EXCEPTION SW 
             GO H1.
       HS1.
           IF S-SIRA-NO1 = 0 GO HS3.
           DISPLAY S-SIRA-NO1 LINE 5 POSITION 28.
           MOVE S-SIRA-NO1 TO S-SIRA-NO Y-CARI-NO.
           OPEN INPUT SICIL.
       HS2.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY PERFORM HATA-S
                GO HS.
           DISPLAY S-AD LINE 1 POSITION 23.
      *     DISPLAY S-SOY LINE 1 POSITION 35.
           GO HS5.
       HS3.
           ACCEPT AD-SOY2 LINE 7 POSITION 21 ON EXCEPTION SW GO HS.
           IF AD-SOY2 = "                      " GO HS.
      *    MOVE AD-SOY2 TO AD-SOY.
           OPEN INPUT SICIL.
           START SICIL KEY EQUAL S-AD INVALID KEY
            DISPLAY "KAYIT BULUNAMADI       RETURN BASINIZ ...."
           LINE 22 POSITION 20 CLOSE SICIL
            ACCEPT CEV LINE 22 POSITION 60 GO HS.
       HS4.
           READ SICIL NEXT AT END PERFORM HATA-S1 GO HS.
      *    IF AD-SOY2 NOT = AD-SOY GO HS4.
           DISPLAY S-SIRA-NO LINE 5 POSITION 27.
       HS5.
           CLOSE SICIL.
           MOVE 0 TO I-SAYAC.
           OPEN I-O CARI.
           IF I-SAYAC = 0 MOVE 1 TO I-SAYAC GO HS8.
       HS8.
           READ CARI RECORD KEY CARI-NO INVALID KEY
            SUBTRACT 1 FROM I-SAYAC GO HS9.
           ADD 1 TO I-SAYAC.
           GO HS8.
       HS9.
           IF I-SAYAC = 0 PERFORM HATA-A GO HS.
      *    PERFORM HD91.
       HS24.
           DISPLAY
            ": Bilgiyi                   :" LINE 22 POSITION 51
            ": Silecekmisiniz (E/H) ?  E :" LINE 23 POSITION 51
            ":...........................:" LINE 24 POSITION 51.
           ACCEPT CEV LINE 23 POSITION 77 ON EXCEPTION YO
             PERFORM HS GO H1.
           IF CEV = "h" OR CEV = "H" CLOSE CARI
            DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            "* *  KAYIT SiLiNMEDi  * *  BAûKA KAYIT VARSA (E) GiR * *"
            LINE 22 POSITION 15 GO HS25.
           IF SW = 13 OR CEV = "E" OR CEV = "e" GO HS241.
           GO HS24.
       HS241.
           DELETE CARI INVALID KEY PERFORM HATA-A
            DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            " KAYIT BULUNUP SiLiNEMEDi  **  BAûKA KAYIT VARSA (E/e) GiR"       
            LINE 22 POSITION 15 GO HS25.
       DDD.
           CLOSE CARI.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            "* *  KAYIT SiLiNDi  * *  BASKA KAYIT VARSA (E/e) GiR * *"
            LINE 22 POSITION 15.
       HS25.
           ACCEPT CEV LINE 22 POSITION 70 NO BEEP.
           IF CEV = "E" OR CEV = "e"  GO HS.
            GO H1.
       ISME.
           MOVE ISME33 TO ISME-NO
           OPEN INPUT ISME.
           READ ISME RECORD KEY ISME-NO INVALID KEY
                CLOSE ISME MOVE 0 TO SW GO ISME1.
           CLOSE ISME.
      *     MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY ISME-AD LINE 1 POSITION 29 CONTROL CONTROL-VALUE.
           MOVE ISME-AD TO Z-ISME.
       ISME1.

       ISME4.
           MOVE ISME33 TO ISME-NO.
           IF ISME33 = 0 MOVE SPACES TO ISME-AD GO ISME5.
           OPEN INPUT ISME.
           READ ISME RECORD KEY ISME-NO INVALID KEY
                MOVE SPACES TO ISME-AD CLOSE ISME GO ISME5.
           CLOSE ISME.
       ISME5.



       HATA.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           IF HA = "91" DISPLAY "YAPISAL BOZUKLUK VAR"
            LINE 22 POSITION 10.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
            LINE 22 POSITION 10.
           IF HA = "24" DISPLAY "DISK FULL"
            LINE 22 POSITION 18 REVERSE.
       HATA-A.
           PERFORM HATA.
           IF HA = "23" DISPLAY "òZòN DOSYASINDA KAYIT BULUNAMADI" 
            LINE 22 POSITION 10.
           DISPLAY "RETURN' E BASINIZ" LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE CARI.
       HATA-S.
           PERFORM HATA.
           IF HA = "23" DISPLAY "SICIL DOSYASINDA KAYIT BULUNAMADI"
            LINE 22 POSITION 10.
           DISPLAY "ENTER' A DOKUNUN " LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE SICIL.
       HATA-S1.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            "SICIL DOSYASINDA KAYIT BULUNAMADI" LINE 22 POSITION 10
            "RETURN' E BASINIZ"  LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE SICIL.
       BUYUK.
           IF AAA(K) = "a" MOVE "A" TO AAA(K).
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
       GOREV.
      *     IF GOREV-KODZ = 27 MOVE "              " TO GOREVI.
       HESAP.
           ADD 1 TO Z.
           ADD D-MIKTAR(Z) TO T-MIKTAR.

       SAYFA.
       SIL.
           MOVE 0 TO DIZI DIZI2.
       ATA.    
       H1.
       MENU.
           EXIT PROGRAM.
