       IDENTIFICATION DIVISION.
       PROGRAM-ID.       CARIX.
      *
      *           Bu Program  Cari Hareket Kartç
      *          Bilgilerini òüler ve iüleme alçr.
      *
       DATE-WRITTEN.       18/2/1993.
       ENVIRONMENT   DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   PLEXUS-P75.
       OBJECT-COMPUTER.   PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           COPY "SICIL1.CBL".
           COPY "ISME1.CBL".
      *    COPY "CARI1.CBL".
           SELECT CARI ASSIGN TO RANDOM "CARI.DAT"
                  ORGANIZATION INDEXED      ACCESS MODE DYNAMIC
                  RECORD KEY CARI-NO
                  ALTERNATE RECORD KEY ODEME-TARIH WITH DUPLICATES
                  FILE STATUS HA.

           SELECT ZCARI ASSIGN TO RANDOM "CARI2.DAT"
                  ORGANIZATION INDEXED      ACCESS MODE DYNAMIC
                  RECORD KEY ZCARI-NO
                  ALTERNATE RECORD KEY ZODEME-TARIH WITH DUPLICATES
                  FILE STATUS HA.

           COPY "END1.CBL".
           COPY "BASLIK1.CBL".
           COPY "SOZLES1.CBL".
           SELECT PRIN ASSIGN TO PRINT "PRINTER" FILE STATUS HATA-PRINT.
      *    SELECT PRIN ASSIGN TO PRINT "Y".
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-CARI2.CBL".
       COPY "FD-CARI.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-ISME.CBL".
       COPY "FD-END.CBL".
       COPY "FD-SOZLE.CBL".

       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       01 DOKUM PIC X(96).

       WORKING-STORAGE SECTION.
       77 AD-SOY2       PIC X(22).
       77 AD-SOY        PIC X(22).
       77 BAS-SATIR     PIC 999.
       77 T-MIKTAR      PIC 9(16).
       77 T-BORC        PIC 9(16).
       77 TT-BORC       PIC 9(16).
       77 ZT-MIKTAR      PIC ZZZZZZZ,ZZZ,ZZZZZZ.
       77 ZT-BORC        PIC ZZZZZ,ZZZ,ZZZZZZ.
       77 ZTT-BORC       PIC ZZZZZ,ZZZ,ZZZZZZ.
       77 J4             PIC 999.
       77 Z-KALAN       PIC ZZZZZ,ZZZ,ZZZ,ZZ9.
       77 KALAN         PIC S9(17).
       77 Z             PIC 9999.
       77 DUZELT        PIC 9.
       77 K1            PIC 9999.
       77 SICIL-NO2     PIC 9(4).
       77 DATE-1        PIC X(6).

       1 TARIH REDEFINES DATE-1.
         2 T1-YIL                PIC 9(2).
         2 T-AY                  PIC 9(2).
         2 T-GUN                 PIC 9(2).

       1 T-YIL.
         2 TX-YIL1                PIC 9(2).
         2 TX-YIL2                PIC 9(2).

       1 ADI-K.
         2 KARSILAS    PIC X OCCURS 15 TIMES.
       1 ADI.
         2 AAA         PIC X OCCURS 24 TIMES.
       1 ZSEC.
         2 DEG11       PIC ZZZZ OCCURS 2500 TIMES.
       1 ASAYI.
         2 SAYI1       PIC X(13) OCCURS 2500 TIMES.

       1 DIZ-AD-SOY.
         2 DIZ-SOY     PIC X(11) OCCURS 2500 TIMES.

       1 DIZ-AD-SOY1.
         2 DIZ-AD      PIC X(23) OCCURS 2500 TIMES.
      *  2 ISL-AD      PIC X(12) OCCURS 1500 TIMES.

       1 DIZI.
         2 D-O-GUN        PIC 99       OCCURS 300 TIMES.
         2 D-O-YIL        PIC 9999     OCCURS 300 TIMES.
         2 D-O-AY         PIC 99       OCCURS 300 TIMES.
         2 D-C-ACIKLAMA   PIC X(19)    OCCURS 300 TIMES.
         2 D-ADET         PIC 9(6)     OCCURS 300 TIMES.
         2 D-FIYAT        PIC 9(13)    OCCURS 300 TIMES.
         2 D-MIKTAR       PIC 9(13)V9  OCCURS 300 TIMES.
         2 D-BORCLANMA    PIC 9(13)V9  OCCURS 300 TIMES.

       1 DIZI2.
         2 Z-O-GUN        PIC ZZ                OCCURS 300 TIMES.
         2 Z-O-AY         PIC ZZ                OCCURS 300 TIMES.
         2 Z-O-YIL        PIC ZZZZ              OCCURS 300 TIMES.
         2 Z-C-ACIKLAMA   PIC X(19)             OCCURS 300 TIMES.
         2 Z-MIKTAR       PIC ZZZ,ZZZ,ZZZZZZ.Z  OCCURS 300 TIMES.
         2 Z-ADET         PIC ZZ,ZZZ            OCCURS 300 TIMES.
         2 Z-BORCLANMA    pIC ZZZ,ZZZ,ZZZZZZ.Z  OCCURS 300 TIMES.
         2 Z-FIYAT        pIC ZZ,ZZZ,ZZZZZZ     OCCURS 300 TIMES.

       77 HATA-PRINT     PIC XX.
       77 K              PIC 9999.
       77 KK             PIC 9999.
       77 T              PIC 9999.
       77 I              PIC 9999.
       77 J              PIC 9999.
       77 JJ             PIC 9999.
       77 J-1            PIC 9999.
       77 S              PIC 9999.
       77 Z-S            PIC ZZZZ.
       77 S-SON          PIC 9999.
       77 ISLETME-NO1    PIC 9(4).
       77 ISME-NO1       PIC 9(4).
       77 CARI-TOPLAM    PIC 9(4).
       77 Z-DEVIR-BORC   PIC ZZZZ,ZZZ,ZZZZZZ.

       77 L              PIC 9999.
       77 J2             PIC 9999.
       77 S2             PIC 9999.
       77 J3             PIC 9999.
       77 JJJ            PIC 9999.
       77 C-SOZLES-NO1   PIC 999.
       77 C-SOZLES-NO2   PIC 999.
       77 SOZLES-NO2     PIC 999.
       77 YIL3           PIC 9999.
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
       77 SAT11          PIC 999.
       77 SAT4           PIC 999.
       77 SAT51          PIC 999.
       77 SAT33          PIC 999.
       77 HA             PIC XX.
       77 SW             PIC 999.
       77 N              PIC 99.
       77 N1             PIC 99.
       77 NEY            PIC 99.
       77 YO             PIC 99.
       77 CEV            PIC X.
       77 CEVAP          PIC X.
       77 SICIL-NO1      PIC 9999.
       77 Y-SIRA-NO      PIC 9999.
       77 Z-SIRA-NO      PIC X(13).
       77 O-GUN2         PIC 99.
       77 O-YIL2         PIC 9.
       77 KID-GOSTERGE2  PIC 9(4).
       77 UCRET2         PIC 9(10).
       77 S-SIRA-NO1     PIC X(13).
       01 BOS            PIC X VALUE " ".
       77 KULLAN-CARI    PIC 99.
       77 KALAN-CARI     PIC 99.
       77 S-CARI-SAYAC2  PIC 99.
       77 AKCIZ2         PIC X(234) VALUE ALL "H:".
       77 KIMLIK-NO1     PIC 9(4).

       1 SAT1.
         2 PIC X(37)   VALUE "          ".
         2 Z-BASLIK1   PIC X(30).
         2 PIC X(36)   VALUE ALL SPACES.
         2 PIC X(8)    VALUE "Sayfa : ".
         2 Z-SAYFA     PIC Z(3).

       1 SAT2.
         2 PIC X(37)  VALUE "          ".
         2 Z-BASLIK2  PIC X(30).
         2 PIC X(11)  VALUE SPACES.
       1 SAT3.
         2 PIC X(14)  VALUE "òületme Adç :".
         2 Z-ISME     PIC X(15).
         2 PIC X(20)  VALUE "  Cari Hesap Adç :".
         2 Z-SOY      PIC X(12).
         2 Z-ADI      PIC X(12).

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
         2         PIC X(5) VALUE "    |".

       77 AL PIC X(13).
       77 AAAA PIC 99.
       77 AA   PIC 99.
       77 SATIR-SAYISI   PIC 99999.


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
         2 Z-C-ACIKLAMA1 PIC X(19).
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
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON ZCARI CARI SICIL PRIN
              SOZLES ISME ENDLESS.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           OPEN INPUT ENDLESS.
           IF HA = "35" DISPLAY
                " Dosya uyumu yok.  Programcçnçza Baüvurunuz. "
                  LINE 25 POSITION 10 REVERSE BLINK
                  ACCEPT CEV LINE 25 POSITION 55
                  close ENDLESS
                  GO MENU.
           MOVE 1 TO KEY1
           READ ENDLESS NEXT AT END GO AA2.
       AA2.
           IF SHX NOT = "SAFAR" CLOSE ENDLESS GO MENU.
       RENK-2.
           CLOSE ENDLESS.
           ACCEPT DATE-1 FROM DATE.
           MOVE T-AY    TO SOZLES-AY   BIT-SOZ-AY
           MOVE T-GUN   TO SOZLES-GUN  BIT-SOZ-GUN
           MOVE 19      TO TX-YIL1.    MOVE T1-YIL  TO TX-YIL2.
      *    IF T-AY = 12 ADD 1 TO TX-YIL2 MOVE 0 TO T-AY.
           MOVE T-YIL   TO D-O-YIL(1) SOZLES-YIL   BIT-SOZ-YIL
           MOVE 7 TO BAS-SATIR.
           COMPUTE BIT-SOZ-YIL = SOZLES-YIL + 1.
           MOVE 17 TO SATIR-SAYISI.
           MOVE 1 TO C-CINSI.

       H2.
           OPEN INPUT BASLIK.
           READ BASLIK NEXT AT END GO AL.
       AL.
           CLOSE BASLIK.

           MOVE BASLIK1 TO Z-BASLIK1.      MOVE BASLIK2 TO Z-BASLIK2.
           MOVE SPACES TO S-SIRA-NO1.      MOVE SPACES TO ADI.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
       AL2.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.

       AL1.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY 
             "  Cari Kod :                                  "
                   LINE 1 POSITION 1 CONTROL CONTROL-VALUE
             "   Cari Ad :            " LINE 2 POSITION 1
             "     CARò HAREKET  AKTARMA  " LINE 4 POSITION 21.
           IF SW = 27 OR SW = 0  MOVE 0 TO SW  GO MENU.
       H1.
           INITIALIZE DIZI.       INITIALIZE DIZI2.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
      *     IF SW = 9 MOVE 4 TO NEY MOVE 0 TO SW MOVE 1 TO S GO SIRA-NO.
           DISPLAY " " LINE 25 ERASE EOS CONTROL CONTROL-VALUE
                 SPACE SIZE 79 LINE  25  POSITION 1
             "<F9> Ad Sçralç Liste, <F10> Liste " LINE 25 POSITION 1.
           ACCEPT S-SIRA-NO1 LINE 1 POSITION 14 PROMPT UPDATE
                  CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION SW
                  GO AL1.
       SICIL-OKU.
           DISPLAY "  " LINE 8 ERASE EOS
           MOVE 0 TO TT-BORC T-BORC KALAN TT-BORC T-MIKTAR.
           OPEN INPUT ZCARI.
           OPEN I-O CARI.
           IF HA = "35" CLOSE CARI OPEN OUTPUT CARI
                        CLOSE CARI OPEN I-O    CARI.
           OPEN INPUT SICIL.
      *    ACCEPT CARI-NO LINE 25 UPDATE.
           MOVE 1 TO I-SAYAC Y-CARI-NO.

           START ZCARI KEY NOT LESS THAN ZCARI-NO INVALID KEY
              CLOSE ZCARI
             GO DEVAM.

       S-OKU2.
           READ ZCARI NEXT AT END     GO DEVAM.
      *    ACCEPT CARI-KAYIT LINE 23 UPDATE UPDATE.
      *    DISPLAY I LINE 12 POSITION 1 LOW.
           MOVE  ZY-CARI-NO TO S-SIRA-NO 
      *    MOVE 1 TO C-SOZLES-NO
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY CLOSE SICIL
                MOVE SPACES TO S-AD TEL TIC-UNVAN DIGER
                MOVE 0 TO C-CINSI.
           DISPLAY S-AD LINE 2 POSITION 14 CONTROL CONTROL-VALUE.
       I-OKU.
           MOVE ZY-CARI-NO    TO Y-CARI-NO.
           MOVE ZI-SAYAC      TO I-SAYAC.
           MOVE ZDONEM-NO     TO DONEM-NO
           MOVE ZO-GUN        TO O-GUN
           MOVE ZO-AY         TO O-AY
           MOVE ZO-YIL        TO O-YIL
           MOVE ZC-ACIKLAMA   TO C-ACIKLAMA
           MOVE ZODEME-MIKTAR TO ODEME-MIKTAR
           MOVE ZBORCLANMA    TO BORCLANMA
           MOVE ZFIYAT        TO FIYAT
           MOVE ZADET         TO ADET
           MOVE ZCAR-CIN      TO CAR-CIN.
       HD321.
           WRITE CARI-KAYIT INVALID KEY REWRITE CARI-KAYIT.
           GO S-OKU2.
       HD33.
      *    ACCEPT I-SAYAC LINE 24 UPDATE.
       DEVAM.
           CLOSE CARI ZCARI SICIL.
           GO AL1.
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
           IF HA = "23" DISPLAY "   DOSYADA KAYIT BULUNAMADI" 
             LINE 22 POSITION 10.
           DISPLAY "RETURN' E BASINIZ" LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE CARI.

           MOVE 0 TO DIZI DIZI2.
       MENU.
           EXIT PROGRAM.
