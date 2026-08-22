      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.        STOKXX.
       AUTHOR. HASAN TURAN.
       DATE-WRITTEN.  18/2/1993.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. P4.
       OBJECT-COMPUTER. P4.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           COPY "S-KART1.CBL".
      *    COPY "NUFUS1.CBL".
           COPY "STOK1.CBL".
           COPY "BILGI1.CBL".
           COPY "SABIT1.CBL".
           COPY "BASLIK1.CBL".
           COPY "HES-NO1.CBL".
           COPY "SOZLES1.CBL".
           COPY "FIS1.CBL".
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SKART.CBL".
      *COPY "FD-NUFUS.CBL".
       COPY "FD-STOK.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-SOZLE.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-SABIT.CBL".
       COPY "FD-HES2.CBL".
       COPY "FD-FIS.CBL".
       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM PIC X(196).
       WORKING-STORAGE SECTION.
       77 AD-SOY2          PIC X(22).
       77 AD-SOY           PIC X(22).
       77 BAS-SATIR        PIC 999.
       77 SAT51            PIC 999.
       77 IS-TUR1          PIC XX.
       77 T-CIKAN         PIC 9(12)V99.
       77 ZT-CIKAN        PIC ZZZZZ,ZZZ.ZZ.
       77 TT-CIKAN        PIC 9(12)V99.
       77 TT-FARK         PIC S9(12)V99.
       77 ZTT-CIKAN       PIC ZZZ,ZZZ,ZZZ.ZZ.
       77   CIK-TUT         PIC 9(12)V99.
       77 T-CIK-TUT         PIC 9(12)V99.

       77   GEL-TUT         PIC 9(12)V99.
       77 T-GEL-TUT         PIC 9(12)V99.
       77 TT-GEL-TUT         PIC 9(12)V99.
       77 TT-CIK-TUT         PIC 9(12)V99.

       77 ZT-CIK-TUT     PIC ZZZ,ZZZ,ZZZ.ZZ.
       77 ZT-GEL-TUT     PIC ZZZ,ZZZ,ZZZ.ZZ.

       77 T-GIREN          PIC 9(12)V99.
       77 ZT-GIREN         PIC ZZZZZ,ZZZ.ZZ.
       77 TT-GIREN         PIC 9(12)V99.
       77 ZTT-GIREN        PIC ZZZZZ,ZZZ.ZZ.
       77 Z-KALAN          PIC ------Z.ZZ.
       77 KALAN            PIC S9(12)V99.
       77 ZTT-KALAN        PIC --,---,--Z.ZZ.
       77 TT-KALAN         PIC S9(12)V99.
       77 TT-KIRA-BEDEL    PIC 9(12)V99.
       77 ZTT-KIRA-BEDEL   PIC ZZZ,ZZZ,ZZZ.ZZ.
       77 HATA-PRINT       PIC XX.
       77 Z                PIC 9999.
       77 K1               PIC 9999.
       77 DATE-1           PIC X(6).
       1 TARIH REDEFINES DATE-1.
         2 T1-YIL        PIC 9(2).
         2 T-AY          PIC 9(2).
         2 T-GUN         PIC 9(2).
       1 T-YIL.
         2 TX-YIL1       PIC 9(2).
         2 TX-YIL2       PIC 9(2).
       77 S-KART-NO2     PIC 9(4).
       1 STOK-DAT.
          2              PIC XXXX VALUE "STOK".
          2 T-YIL5       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".
       1 ADI-K.
         2 KARSILAS   PIC X OCCURS 15 TIMES.
       1 ADI.
         2 AAA        PIC X OCCURS 25 TIMES.
       1 ASAYI.
         2 SAYI1      PIC X(13) OCCURS 2000 TIMES.
      *  2 D-CINS     PIC X     OCCURS 1500 TIMES.
       1 DIZ-AD-SOY.
         2 DIZ-SOY    PIC ZZZ,ZZZ.ZZ OCCURS 2000 TIMES.
       1 DIZ-AD-SOY1.
         2 DIZ-AD     PIC X(22)  OCCURS 2000 TIMES.

       1 DIZI.
         2 D-CIKAN   PIC 9(12)V99  OCCURS 250 TIMES.


      *1 DIZI2.
      *  2 Z-C-SOZLES-NO  PIC ZZZZ          OCCURS 250 TIMES.
      *  2 Z-DONEM-NO     PIC ZZZ           OCCURS 250 TIMES.
      *  2 Z-O-GUN        PIC ZZ            OCCURS 250 TIMES.
      *  2 Z-O-AY         PIC ZZ            OCCURS 250 TIMES.
      *  2 Z-O-YIL        PIC ZZZZ          OCCURS 250 TIMES.
      *  2 Z-O-NO         PIC XXXXX         OCCURS 250 TIMES.
      *  2 Z-C-ACIKLAMA   PIC X(25)         OCCURS 250 TIMES.
      *  2 Z-CIKAN       PIC ZZZ,ZZZZZZ    OCCURS 250 TIMES.
      *  2 Z-STOK-TOPLAM  PIC ZZ            OCCURS 250 TIMES.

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
         2 ZY-YIL          PIC ZZZZ.
         2 PIC X           VALUE "/".
         2 ZY-AY           PIC ZZ.
         2 PIC X           VALUE "/".
         2 ZY-GUN          PIC ZZ.
       77 ISLETME-NO1    PIC 9(4).
       77 ISME-NO1       PIC 9(4).
       77 STOK-TOPLAM    PIC 9(4).
       77 Z-KIRA-BEDEL   PIC ZZZZ,ZZZ.ZZ.
       77 L              PIC 9999.
       77 J2             PIC 9999.
       77 S2             PIC 9999.
       77 J3             PIC 9999.
       77 JJJ            PIC 9999.
       77 C-SOZLES-NO1   PIC 999.
       77 C-SOZLES-NO2   PIC 999.
       77 SOZLES-NO2     PIC 999.
       77 YIL3           PIC 9999.
      *77 STOK-HAK       PIC 9999.
       77 SSS            PIC 9999.
       77 SS             PIC 9999.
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
       77 SW             PIC 999.
       77 SWW            PIC 999.
       77 N              PIC 99.
       77 N1             PIC 99.
       77 NEY            PIC 99.
       77 YO             PIC 99.
       77 CEV            PIC X.
       77 CEVAP          PIC X.
       77 S-KART-NO1     PIC X(13).
       01 BOS            PIC X VALUE " ".
       77 KULLAN-STOK    PIC 9(9).
       77 KALAN-STOK     PIC S9(9).
       1 SAT1.
          2 PIC X(7)  VALUE "     ".
          2 Z-BASLIK1 PIC X(40).
       1 SAT2.
          2 PIC X(7)  VALUE "     ".
          2 PIC X(17) VALUE "  ENVANTER ".
          2 Z-BASLIK2 PIC X(40).
       01 SAT3.
          2 PIC X(8)  VALUE "Sayfa : ".
          2 Z-SAYFA   PIC Z(3).
          2 PIC X(89) VALUE "                   ".
          2 zZ-YIL     PIC ZZZZ.

       1 SAT5.
        2 PIC X(59) VALUE
        "⁄ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒ".
        2 PIC X(59) VALUE
        "ƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒ".
        2 PIC X(59) VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒø".

       1 SAT6.
         2 PIC X(60) VALUE
        "≥                          ≥     ≥    Ortalama ≥            ".
         2 PIC X(60) VALUE
        "≥              ≥              ≥          ≥              ≥   ".
         2 PIC X(60) VALUE  "           ≥".
       1 SAT7.
         2 PIC X(60) VALUE
        "≥ örÅn - òülem             ≥     ≥     Fiyat   ≥     Gelen  ".
         2 PIC X(60) VALUE
        "≥  Gelen Tutar ≥    Äçkan     ≥ÄçkanTutar≥      Kalan   ≥ Ka".
         2 PIC X(60) VALUE      "lan Tutar  ≥".

       1 SATIR15.
         2 PIC X(59) VALUE
        "√ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒ".
         2 PIC X(59) VALUE
        "ƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒ".
         2 PIC X(60) VALUE    "ƒƒƒƒƒƒƒƒƒƒƒƒƒ¥".

       1 SATIR12.
         2 PIC X(60) VALUE
        "√ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒ".
         2 PIC X(61) VALUE   "ƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¥".

       1 SAT9.
         2 PIC X(55) VALUE
          "≥      ≥            ≥                            ≥    ".
         2 PIC X(61) VALUE  "            ≥".
       1 SATIR-A.
          2 Z-BIT-YIL    PIC ZZZZ.
          2              PIC X(4) VALUE "|   ".
          2 Z-KALAN-STOK PIC -----Z.
          2              PIC X(5) VALUE "  |  ".
          2 Z-DUSUNCELER PIC X(15).
          2              PIC X(5) VALUE "    |".
       77 AAAA      PIC 99.
       77 EKSI           PIC X.
       77 C-CINS         PIC X.
       77 C-CIN          PIC 9.
       77 T-FARK         PIC S9(11)V99.
       77 ORT-FIYAT      PIC 9(11)V99.
       77 Z-O-YIL1       PIC ZZZZ.
       77 Z-ORT-FIYAT1   PIC ZZZZ.ZZ.

       1 SATIR1.
          2               PIC X(2) VALUE "≥ ".
          2 Z-HESAP-ADI   PIC X(25).
          2               PIC X   VALUE "≥".
          2 Z-O-GUN1      PIC ZZ.
          2               PIC X    VALUE ".".
          2 Z-O-AY1       PIC ZZ.
          2               PIC X VALUE  "≥".
          2 Z-ORT-FIYAT   PIC ZZZZZZ,ZZZ.ZZ.
          2 Z-GIREN1      PIC ZZZZZ,ZZZ.ZZ.
          2 ZT-GEL-TUT1   PIC ZZZZZ,ZZZ,ZZZ.ZZ.
          2 Z-CIKAN1      PIC ZZZZZ,ZZZ.ZZ.
          2 ZT-CIK-TUT1   PIC ZZZ,ZZZ,ZZZ.ZZ.
          2 Z-KALAN1      PIC ---------,--Z.ZZ.
          2 Z-FARK1       PIC -------,--Z.ZZ.
          2               PIC X   VALUE "≥".
      *    2 Z-SAT2        PIC ZZZZ.

       1 T-SATIR1.
          2               PIC X(2)  VALUE "≥ ".
          2               PIC X(44) VALUE " ".
          2 ZTT-GIREN1    PIC ZZZZZZ,ZZZ.ZZ.
          2 ZTT-GEL-TUT1  PIC ZZZZZ,ZZZ,ZZZ.ZZ.
          2 ZTT-CIKAN1    PIC ZZZZZ,ZZZ.ZZ.
          2 ZTT-CIK-TUT1  PIC ZZZ,ZZZ,ZZZ.ZZ.
          2 ZTT-KALAN1    PIC ---------,--Z.ZZ.
          2 ZTT-FARK1     PIC -------,--Z.ZZ.
          2               PIC X   VALUE "≥".
          2 Z-SAT       PIC ZZZZ.
       1 SATIR14.
         2 PIC X(54) VALUE
          "≥                         ≥     ≥      ≥      ≥      ≥".
         2 PIC X(51) VALUE
          "            ≥            ≥             ≥".
       1 TARIH.
         2 YIL      PIC 99.
         2 SILES1   PIC X.
         2 AY       PIC 99.
         2 SILES2   PIC X.
         2 GUN      PIC 99.
       COPY "RENK.CBL".
       COMMUNICATION SECTION.
      *77 AL4            PIC X(12).
     
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON STOK S-KART PRIN
               BASLIK HES-NO       AMIR.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           ACCEPT DATE-1 FROM DATE.
      *    MOVE "M"     TO C-CINS.   MOVE 1     TO C-CINSI.
           MOVE 20      TO TX-YIL1.  MOVE T1-YIL  TO TX-YIL2.
      *    IF T-AY = 12 ADD 1 TO TX-YIL2  MOVE 0 TO T-AY.
      *    MOVE T-AY    TO BIT-SOZ-AY1
           MOVE T-GUN   TO BIT-SOZ-GUN1.
           MOVE 1       TO BAS-SOZ-GUN1  BAS-SOZ-AY1.
           MOVE T-YIL   TO BIT-SOZ-YIL1  BAS-SOZ-YIL1 T-YIL5
           MOVE 6 TO BAS-SATIR.

       AMIR-YAZ.
           OPEN INPUT AMIR.
           IF HA = "35" GO ABIL2.
           MOVE 1 TO AMIR-KEY.
           READ AMIR RECORD KEY AMIR-KEY.
       ABIL2.
           CLOSE AMIR.

      *    COMPUTE T-AY3 = T-AY + 1.
      *    MOVE T-AY   TO ZT-AY MAAS-AY.
       H2.
           OPEN INPUT BASLIK.
           READ BASLIK NEXT AT END GO AL.
       AL.
           CLOSE BASLIK.
           MOVE BASLIK1 TO Z-BASLIK1.      MOVE BASLIK2 TO Z-BASLIK2.

       BIL.
           OPEN INPUT BILGI.
           IF HA = "35"  GO BIL2.
       BIL-OKU.
           READ BILGI NEXT AT END GO BIL2.
           GO BIL-OKU.
       BIL2.
           CLOSE BILGI.
           MOVE CAL-AY TO T-AY  SOZLES-AY   
           MOVE 12 TO BIT-SOZ-AY BIT-SOZ-AY1
           IF CAL-YIL = 0   MOVE T-YIL TO CAL-YIL.
           MOVE CAL-YIL TO T-YIL SOZLES-YIL  BIT-SOZ-YIL1
                BAS-SOZ-YIL1 T-YIL5
           INITIALIZE S-KART-NO1 ADI.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
       HH2.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.
       HH. 
      *    MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY
               "    örÅn Kod veya Adç : _____________ (Baülama Harfi de 
      -"olabilir)" LINE 11 POSITION 3 LOW CONTROL CONTROL-VALUE
               "        Baülama Tarih : __/__/____ (GÅn/Ay/Yçl)"
               LINE 12 POSITION 3 LOW CONTROL CONTROL-VALUE
               "          Bitiü Tarih : __/__/____ (GÅn/Ay/Yçl)"
               LINE 13 POSITION 3 LOW
               " Eksi Bakiye Gîsterme : _ (E/H) "
               LINE 14 POSITION 3 LOW.

      *      "F1Ekran, F2Yazçcç "    LINE 24 POSITION 1  LOW
      *    LINE 2 POSITION 31 REVERSE LOW CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " öRöN-òûLEM ENVANTERò                              
      - "      STOK Kayçtlarçna Gîre " LINE 1 POSITION 1 
               REVERSE CONTROL CONTROL-VALUE.
******************
       H1.
           MOVE 0 TO NEY AAAA YO S-KART-NO.
           MOVE 100 TO SW.
       KARAR.
           IF SW = 10 OR SW = 27 GO MENU.
           MOVE 0 TO ISME3 ISCI-KOD2.
           PERFORM SAYFA.
           IF SW = 10 MOVE 0 TO S-KART-NO   MOVE 3 TO NEY   GO SIRA-NO.
           IF SW = 9 MOVE SPACES TO STOK-AD MOVE 7 TO NEY   GO SIRA-NO.
           IF SW = 1 OR SW = 3 GO EKRAN.
           IF SW = 2 MOVE 0 TO SW  GO YAZICI.
      *    IF SW = 53 MOVE 0 TO SW GO HB3.
       SIRA-GIR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY
           "F1Ekran, F2Yazçcç, F3 Kod Sçralç,   F5          , F6       
      -"       " LINE 24 POSITION 1 LOW CONTROL CONTROL-VALUE
           "F10Alfabetik Liste  "  LINE 25 POSITION 1 LOW
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE 0 TO AAAA .
           DISPLAY "F1" LINE 24 POSITION 1  LOW CONTROL CONTROL-VALUE
                   "F2" LINE 24 POSITION 10 LOW
                   "F3" LINE 24 POSITION 20 LOW CONTROL CONTROL-VALUE
      *            "F4" LINE 24 POSITION 27 LOW
                   "F5" LINE 24 POSITION 38 LOW
                   "F6" LINE 24 POSITION 52 LOW
                   "F10" LINE 25 POSITION 1 LOW CONTROL CONTROL-VALUE
           IF SW = 5   MOVE 0 TO S-KART-NO   MOVE 4 TO NEY   GO SIRA-NO.
       BA-1.
           DISPLAY "                                            "
                    LINE 23 POSITION 1
      **            C-CINS LINE 11 POSITION 27 LOW CONTROL CONTROL-VALUE
              BAS-SOZ-GUN1 LINE 12 POSITION 27 LOW CONTROL CONTROL-VALUE
               BAS-SOZ-AY1 LINE 12 POSITION 30 LOW CONTROL CONTROL-VALUE
              BAS-SOZ-YIL1 LINE 12 POSITION 33 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-GUN1 LINE 13 POSITION 27 LOW CONTROL CONTROL-VALUE
               BIT-SOZ-AY1 LINE 13 POSITION 30 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-YIL1 LINE 13 POSITION 33 LOW CONTROL CONTROL-VALUE
              EKSI         LINE 14 POSITION 27 LOW CONTROL CONTROL-VALUE
           IF SW = 10  MOVE 0 TO S-KART-NO     MOVE 0 TO NEY GO SIRA-NO.
           IF SW = 9   MOVE SPACES TO STOK-AD  MOVE 7 TO NEY GO SIRA-NO.
           IF SW = 52  MOVE 0 TO SW   GO HS6.
           IF SW = 53  MOVE 0 TO SW   GO BA-2.
           IF SW = 27  MOVE 0 TO SW    GO MENU.
           IF SW = 1   OR SW = 3   GO EKRAN.
           IF SW = 2 MOVE 0 TO SW  GO YAZICI.
           ACCEPT S-KART-NO1 LINE 11 POSITION 27 NO BEEP PROMPT UPDATE
             CONTROL CONTROL-VALUE LOW ON EXCEPTION SW    MOVE 0 TO AAAA
              GO BA-1.
       BA-2.
           DISPLAY 
              BAS-SOZ-GUN1 LINE 12 POSITION 27 LOW CONTROL CONTROL-VALUE
               BAS-SOZ-AY1 LINE 12 POSITION 30 LOW CONTROL CONTROL-VALUE
              BAS-SOZ-YIL1 LINE 12 POSITION 33 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-GUN1 LINE 13 POSITION 27 LOW CONTROL CONTROL-VALUE
               BIT-SOZ-AY1 LINE 13 POSITION 30 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-YIL1 LINE 13 POSITION 33 LOW CONTROL CONTROL-VALUE
              EKSI         LINE 14 POSITION 27 LOW CONTROL CONTROL-VALUE
           IF SW = 52 MOVE 0 TO SW GO BA-1.
           IF SW = 53 MOVE 0 TO SW GO B5.
           IF SW = 27 MOVE 0 TO SW GO MENU.
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 2 MOVE 0 TO SW  GO YAZICI.
      *    ACCEPT C-CINS LINE 11 POSITION 27 NO BEEP PROMPT UPDATE
      *           LOW CONTROL CONTROL-VALUE
      *          ON EXCEPTION SW  MOVE 0 TO AAAA GO BA-2.
      *    IF BAS-SOZ-AY1 > 12 GO BS51.
       B5.
           MOVE 0 TO AAAA 
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 2 MOVE 0 TO SW  GO YAZICI.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           IF SW = 52 MOVE 0 TO SW GO BA-2.
           IF SW = 53 MOVE 0 TO SW GO BS51.
           ACCEPT BAS-SOZ-GUN1 LINE 12 POSITION 27 NO BEEP PROMPT UPDATE
                  LOW  CONTROL CONTROL-VALUE ON EXCEPTION SW GO B5.
           IF BAS-SOZ-GUN1 > 31 GO B5.
       BS51.
           IF SW = 52 MOVE 0 TO SW GO B5.
           IF SW = 53 MOVE 0 TO SW GO BS6.
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 2 MOVE 0 TO SW  GO YAZICI.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           ACCEPT BAS-SOZ-AY1 LINE 12 POSITION 30 NO BEEP PROMPT UPDATE
                  LOW CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE 0 TO AAAA GO BS51.
           IF  BAS-SOZ-AY1 > 12 GO BS51.
       BS6.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           IF SW = 52 MOVE 0 TO SW GO BS51.
           IF SW = 53 MOVE 0 TO SW GO h5.
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 2 MOVE 0 TO SW  GO YAZICI.
      *     DISPLAY " " LINE 23 ERASE EOS
      *          "    Sîzleüme tarihi.    " LINE 23 POSITION 20 REVERSE
           ACCEPT BAS-SOZ-YIL1 LINE 12 POSITION 33 NO BEEP LOW
                  PROMPT UPDATE  CONTROL CONTROL-VALUE 
                ON EXCEPTION SW MOVE 1 TO AAAA GO BS6.
           IF  BAS-SOZ-YIL1 < 0 GO BS6.
       H5.
           MOVE 0 TO AAAA 
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 27 MOVE 0 TO SW GO MENU.
           IF SW = 52 MOVE 0 TO SW GO BS6.
           IF SW = 53 MOVE 0 TO SW GO HS51.
           IF SW = 2 MOVE 0 TO SW  GO YAZICI.
           ACCEPT BIT-SOZ-GUN1 LINE 13 POSITION 27 NO BEEP PROMPT
                  UPDATE LOW  CONTROL CONTROL-VALUE 
                ON EXCEPTION SW GO H5.
           IF  BIT-SOZ-GUN1 > 31 GO H5.
       HS51.
           IF SW = 52 MOVE 0 TO SW  GO H5.
           IF SW = 53 MOVE 0 TO SW  GO HS6.
           IF SW = 1 OR 3  GO EKRAN.
           IF SW = 2 MOVE 0 TO SW  GO YAZICI.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           ACCEPT BIT-SOZ-AY1 LINE 13 POSITION 30 NO BEEP PROMPT 
                  UPDATE LOW  CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE 0 TO AAAA GO HS51.
           IF  BIT-SOZ-AY1 > 12 GO HS51.
       HS6.
           IF SW = 27 MOVE 0 TO SW GO SIRA-GIR.
           IF SW = 52 MOVE 0 TO SW GO HS51.
           IF SW = 53 MOVE 0 TO SW GO H6.
           IF SW = 1  OR SW = 3 GO EKRAN.
           IF SW = 2 MOVE 0 TO SW  GO YAZICI.
           DISPLAY "                                            " 
              LINE 23 POSITION 1 
      *    DISPLAY " " LINE 23 ERASE EOS
      *          "    Sîzleüme tarihi.    " LINE 23 POSITION 20 REVERSE
           ACCEPT BIT-SOZ-YIL1 LINE 13 POSITION 33 NO BEEP LOW
                  CONTROL CONTROL-VALUE
                 PROMPT UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO HS6.
           IF BIT-SOZ-YIL1 < 0 GO HS6.

       H6.
           DISPLAY " Eksi Kalan ve Kalan Tutar olan satçrç gîsterme.  " 
                  LINE 23 POSITION 1
      *       BAS-SOZ-GUN1 LINE 12 POSITION 27 LOW CONTROL CONTROL-VALUE
      *        BAS-SOZ-AY1 LINE 12 POSITION 30 LOW CONTROL CONTROL-VALUE
      *       BAS-SOZ-YIL1 LINE 12 POSITION 33 LOW CONTROL CONTROL-VALUE
      *       BIT-SOZ-GUN1 LINE 13 POSITION 27 LOW CONTROL CONTROL-VALUE
      *        BIT-SOZ-AY1 LINE 13 POSITION 30 LOW CONTROL CONTROL-VALUE
      *       BIT-SOZ-YIL1 LINE 13 POSITION 33 LOW CONTROL CONTROL-VALUE
              EKSI         LINE 14 POSITION 27 low CONTROL CONTROL-VALUE
           IF SW = 52 MOVE 0 TO SW GO HS6.
           IF SW = 53 MOVE 0 TO SW GO SIRA-GIR.
           IF SW = 27 MOVE 0 TO SW GO MENU.
           IF SW = 1  OR 3 GO EKRAN.
           IF SW = 2  MOVE 0 TO SW  GO YAZICI.
           ACCEPT EKSI LINE 14 POSITION 27 NO BEEP PROMPT UPDATE
                  LOW CONTROL CONTROL-VALUE ON EXCEPTION SW GO H6.
           GO SIRA-GIR.

       EKRAN.    MOVE 0 TO TT-CIKAN TT-KALAN TT-GIREN TT-KIRA-BEDEL
             T-GEL-TUT  T-CIK-TUT  TT-FARK .
      *    IF C-CINS = "H" OR  C-CINS = "h" MOVE 0 TO C-CIN.
      *    IF C-CINS = "M" OR  C-CINS = "m" MOVE 1 TO C-CIN.
      *    IF C-CINS = "S" OR  C-CINS = "s" MOVE 2 TO C-CIN.
       BASLIK.           MOVE 2 TO SAT.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (5) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY
           "                         ≥Ortlm≥            ≥            ≥
      -"        ≥ K A L A N " LINE 1 POSITION 1 CONTROL CONTROL-VALUE
           " örÅn-òülem Adç          ≥Fiyat≥ G E L E N  ≥  Ä I K A N ≥K 
      -"A L A N ≥ T U T A R " LINE 2 POSITION 1 CONTROL CONTROL-VALUE.
           MOVE 1 TO SAYFA1 Z-SAYFA1.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY BIT-SOZ-GUN1 LINE 1 POSITION 1 CONTROL CONTROL-VALUE
                   BIT-SOZ-AY1  LINE 1 POSITION 4 CONTROL CONTROL-VALUE
                   BIT-SOZ-YIL1 LINE 1 POSITION 7 CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       ISLETME.
       SOZ-OKU.   INITIALIZE Y-STOK-NO.
       H4A.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           OPEN INPUT HES-NO.
           IF SW = 1  MOVE S-KART-NO1 TO HESAP-ADI
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
              CLOSE HES-NO  GO BASLA.
           IF SW = 3  MOVE S-KART-NO1 TO HESAP-NO
              START HES-NO KEY NOT LESS THAN HESAP-no  INVALID KEY
              CLOSE HES-NO  GO BASLA.
       BASLA.
           READ HES-NO  NEXT AT END  GO BITTI2.
      *    DISPLAY HESAP-NO LINE 24 REVERSE
      *    ACCEPT HESAP-ADI LINE 25 UPDATE.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
      *    IF C-CIN NOT = C-CINSI GO BASLA.
       ACIL.
      *    MOVE S-KART-NO TO  HESAP-NO.
           MOVE 1 TO S-SAYAC J SON-SAYAC.   MOVE 0 TO T-SAT STOK-TOPLAM.
           OPEN INPUT STOK.
           IF HA = "35"   CLOSE STOK
              DISPLAY " KAYIT YOK.. " LINE 25 POSITION 1 REVERSE  GO B5.
           MOVE HESAP-NO TO Y-STOK-NO      MOVE " " TO ST-CINS.
           START STOK KEY NOT LESS THAN STOK-NO INVALID KEY  CLOSE STOK
              GO BASLA.
      *    IF SW = 3  MOVE 0 TO S-GUN S-AY  MOVE BAS-SOZ-YIL1 TO S-YIL
      *       START STOK KEY NOT LESS THAN ODEME-TARIH INVALID KEY
      *       CLOSE STOK   GO BASLA.
           MOVE 1 TO S-SAYAC J SON-SAYAC I.
           MOVE 0 TO T-CIKAN T-GIREN S-GUN ZY-GUN S-AY ZY-AY S-YIL
                  ZY-YIL.
       S-OKU2.
           READ STOK NEXT AT END GO DEVAM.
           IF STOK-IPTAL = "ò" OR "i"   GO S-OKU2.
      *    DISPLAY HESAP-NO LINE 13  LOW.
      *    DISPLAY SODEME-TARIH LINE 14 LOW.
      *    ACCEPT STOK-NO LINE 15 PROMPT UPDATE REVERSE NO BEEP LOW.
      *    IF BAS-SOZ-YIL1 > S-YIL GO S-OKU2.
      *    IF BIT-SOZ-YIL1 < S-YIL GO S-OKU2.
           IF Y-STOK-NO = HESAP-NO   NEXT SENTENCE   ELSE   GO DEVAM.
      *    IF IS-TUR NOT = IS-TUR1 GO S-OKU2.
       SOR-YIL. 
           IF ( S-AY GREATER THAN BIT-SOZ-AY1 ) AND
                BIT-SOZ-YIL1 = S-YIL   GO S-OKU2.
           IF ( S-AY LESS THAN BAS-SOZ-AY1 ) AND
                BAS-SOZ-YIL1 = S-YIL   GO S-OKU2.
      *    ACCEPT I LINE 23 PROMPT UPDATE NO BEEP LOW.

       I-OKU.
      *    MOVE C-ACIKLAMA   TO Z-C-ACIKLAMA(I) D-C-ACIKLAMA(I)
           MOVE I TO SON-SAYAC.          ADD CIKAN TO T-CIKAN.
           ADD  GIREN TO T-GIREN.        MOVE S-GUN TO Y-GUN ZY-GUN
      *    DISPLAY STOK-NO LINE 14  REVERSE .
      *    ACCEPT SFIYAT LINE 15 PROMPT UPDATE REVERSE NO BEEP LOW.
           IF S-YIL = "2005" AND S-AY = "01" AND S-GUN = "01"
              COMPUTE SFIYAT ROUNDED = SFIYAT / 1000000.
           COMPUTE GEL-TUT = GIREN * SFIYAT
           COMPUTE CIK-TUT = CIKAN * SFIYAT
      *     IF ST-CINS = 1 OR 2 COMPUTE SFIYAT ROUNDED = SFIYAT / 1000000.
      *  * .18 +  SFIYAT / 1000000.

           ADD GEL-TUT TO T-GEL-TUT    ADD CIK-TUT TO T-CIK-TUT
           MOVE S-AY  TO Y-AY  ZY-AY   MOVE S-YIL TO Y-YIL ZY-YIL
           ADD 1 TO I.
           GO S-OKU2.
       DEVAM.
           CLOSE STOK.
           COMPUTE KALAN = T-GIREN - T-CIKAN   MOVE KALAN TO Z-KALAN
           IF (EKSI = "E" OR "e") AND KALAN < 0    GO BASLA.
           MOVE T-CIKAN    TO ZT-CIKAN    ADD T-CIKAN TO TT-CIKAN.
           MOVE T-GIREN    TO ZT-GIREN    ADD T-GIREN TO TT-GIREN.
           MOVE T-GEL-TUT TO ZT-GEL-TUT   MOVE T-CIK-TUT TO ZT-CIK-TUT
      *    COMPUTE T-FARK = T-GEL-TUT - T-CIK-TUT
           COMPUTE ORT-FIYAT = T-GEL-TUT / T-GIREN
           MOVE ORT-FIYAT TO Z-ORT-FIYAT1
           COMPUTE T-FARK =  ORT-FIYAT * KALAN
           MOVE T-FARK TO Z-FARK1        MOVE 0 TO T-GEL-TUT  T-CIK-TUT.
      *    ADD  KALAN  TO TT-KALAN   
      *    DISPLAY STOK-AD LINE 24 POSITION 50
           IF T-CIKAN = 0 AND T-GIREN = 0 GO BASLA.
       SON2.
           ADD 1 TO SAT J I.
           IF T-CIKAN = 0 AND T-GIREN = 0 GO S-OKU2.
           IF BIT-SOZ-AY1 = Y-AY AND BIT-SOZ-GUN1 NOT LESS THAN Y-GUN
              AND (T-CIKAN > 0 OR T-GIREN > 0)
              MOVE COLOR-NAME (1) TO FOREGROUND-COLOR        ELSE
              MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
              DISPLAY "           " LINE SAT POSITION 70 LOW
                   CONTROL CONTROL-VALUE.
      *    IF KALAN = 0 OR KALAN < 0 DISPLAY "ôdeme Bitti." LINE SAT POSITION 70 LOW
      *                CONTROL CONTROL-VALUE.
           MOVE KIRA-BEDEL TO Z-KIRA-BEDEL.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR
           DISPLAY HESAP-ADI LINE SAT LOW CONTROL CONTROL-VALUE
      *          TIC-UNVAN LINE SAT POSITION 23 LOW
      *               ZY-GUN LINE SAT POSITION 30 LOW
      *                  "." LINE SAT POSITION 32 LOW
      *                ZY-AY LINE SAT POSITION 33 LOW
      *                  "." LINE SAT POSITION 35 LOW
      *               ZY-YIL LINE SAT POSITION 36 LOW
                Z-ORT-FIYAT1 LINE SAT POSITION 25 LOW
                    ZT-GIREN LINE SAT POSITION 33 LOW
                    ZT-CIKAN LINE SAT POSITION 45 LOW
                     Z-KALAN LINE SAT POSITION 57 LOW
                     Z-FARK1 LINE SAT POSITION 67 LOW.
           IF SAT > 22    MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
              DISPLAY " <ENTER>_ DîkÅme Devam , M_ MenÅ   < > "
                 LINE 25 POSITION 24 REVERSE CONTROL CONTROL-VALUE
              MOVE TT-GIREN TO ZTT-GIREN    MOVE TT-CIKAN TO ZTT-CIKAN
              COMPUTE TT-KALAN =  TT-GIREN -  TT-CIKAN
              MOVE TT-KALAN TO ZTT-KALAN
              MOVE TT-KIRA-BEDEL TO ZTT-KIRA-BEDEL
           DISPLAY ZTT-CIKAN LINE 24 POSITION 44 REVERSE
                   ZTT-GIREN LINE 24 POSITION 32 REVERSE
                   ZTT-KALAN LINE 24 POSITION 58 REVERSE

      *       DISPLAY ZTT-CIKAN LINE 24 POSITION 54 REVERSE
      *               ZTT-GIREN LINE 24 POSITION 40 REVERSE
      *       ZTT-KALAN LINE 24 POSITION 68 REVERSE 
               ELSE   GO BASLA.
       E14.
           ACCEPT CEVAP LINE 25 POSITION 60 
              PROMPT ON EXCEPTION YO  CLOSE SOZLES  GO HH2.
           PERFORM BASLIK.
           IF CEVAP = "M" OR "m"  CLOSE SOZLES   GO MENU.
           GO BASLA.
       BITTI2.
           DISPLAY "  *      DôKöM BiTTi ENTER 'E DOKUNUN.     *  "
                     LINE 25 POSITION 16 REVERSE.
           CLOSE  HES-NO.
           MOVE TT-GIREN TO ZTT-GIREN  MOVE TT-CIKAN TO ZTT-CIKAN
           MOVE TT-KALAN TO ZTT-KALAN
           MOVE TT-KIRA-BEDEL TO ZTT-KIRA-BEDEL
      *             ZT-GIREN LINE SAT POSITION 33 LOW
      *             ZT-CIKAN LINE SAT POSITION 45 LOW
      *              Z-KALAN LINE SAT POSITION 57 LOW
      *              Z-FARK1 LINE SAT POSITION 67 LOW.

           DISPLAY ZTT-CIKAN LINE 24 POSITION 44 REVERSE
                   ZTT-GIREN LINE 24 POSITION 32 REVERSE
                   ZTT-KALAN LINE 24 POSITION 58 REVERSE
           ACCEPT CEV LINE 25 POSITION 72 PROMPT
                  ON EXCEPTION YO  CLOSE SOZLES  GO  HH2.
           GO HH2.
      *
      *
      *
      *
       YAZICI.
           DISPLAY SPACES LINE 24 ERASE EOS
            " Dar(A4) Kaßçt Kullançnçz.. " LINE 24 POSITION 2
              REVERSE
            " PRiNTER HAZIRSA <ENTER> 'A DOKUNUN , <Esc>_ Vazgeáme "
              LINE 25 POSITION 15 BLINK.
           ACCEPT CEVAP LINE 25 POSITION 76 PROMPT ON EXCEPTION
                  SW GO HH2.
       HB1.
      *    OPEN INPUT S-KART.
      *HB2.
      *    READ S-KART RECORD KEY S-KART-NO INVALID KEY GO HATA-S.
      *    MOVE S-KART-NO    TO Z-KIMLIK
      *     MOVE STOK-AD  TO Z-ADI
           MOVE 0 TO SAYFA1  OPEN OUTPUT PRIN.
           IF SW = 1 OR 0    MOVE 1 TO SWW.
           IF SW = 2   MOVE 2 TO SWW.
       BASS.
           MOVE 0 TO SAT.  MOVE 0 TO SAYFA1.    PERFORM GOREV.
           MOVE BIT-SOZ-YIL1  TO ZZ-YIL .
       T-OKU1.
           ADD 1 TO SAYFA1.            MOVE SAYFA1 TO Z-SAYFA.
           WRITE DOKUM FROM SAT1.      WRITE DOKUM FROM SAT2.
           WRITE DOKUM FROM BOS.       WRITE DOKUM FROM SAT3.
           WRITE DOKUM FROM SAT5.      WRITE DOKUM FROM SAT6.
           WRITE DOKUM FROM SAT7       WRITE DOKUM FROM SATIR15
           ADD 8 TO SAT.
       ZXC.
           INITIALIZE Y-STOK-NO T-GEL-TUT T-CIK-TUT
             TT-GEL-TUT TT-CIK-TUT TT-CIKAN TT-GIREN TT-FARK.
           OPEN INPUT HES-NO.
       STAR1.
           START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
                 GO HATA-H.
           IF SWW = 2  MOVE S-KART-NO1 TO HESAP-ADI
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
              CLOSE HES-NO  GO STAR1.
           IF SWW = 4  MOVE S-KART-NO1 TO HESAP-NO
              START HES-NO KEY NOT LESS THAN HESAP-no  INVALID KEY
              CLOSE HES-NO  GO STAR1.
       OKU1.
           READ HES-NO NEXT AT END GO BITTI.
      *    IF Y-STOK-NO = HESAP-NO  NEXT SENTENCE  ELSE   GO OKU1.
       EK1.
*****************
           OPEN INPUT STOK.
           MOVE 1 TO J SON-SAYAC.   MOVE 0 TO T-SAT STOK-TOPLAM.
           MOVE 0 TO S-SAYAC 
           MOVE HESAP-NO TO Y-STOK-NO  MOVE " " TO ST-CINS
           START STOK KEY NOT LESS THAN STOK-NO INVALID KEY  CLOSE STOK
      *       DISPLAY GIREN LINE 13 POSITION 1 REVERSE
      *       ACCEPT STOK-NO LINE 14 PROMPT UPDATE NO BEEP LOW
             GO OKU1.
      *    IF SW = 3   MOVE 0 TO S-GUN S-AY  MOVE BAS-SOZ-YIL1 TO S-YIL
      *       START STOK KEY NOT LESS THAN ODEME-TARIH  INVALID KEY
      *       CLOSE STOK  GO BASLA.
           MOVE 1 TO S-SAYAC J SON-SAYAC I.
           MOVE 0 TO T-CIKAN T-GIREN S-GUN ZY-GUN S-AY ZY-AY S-YIL
                  ZY-YIL.
       Y-OKU2.
           READ STOK NEXT AT END  GO YDEVAM.
           IF STOK-IPTAL = "ò" OR "i" GO Y-OKU2.
      *    DISPLAY GIREN LINE 13 POSITION 1 REVERSE
      *    ACCEPT STOK-NO LINE 14 PROMPT UPDATE NO BEEP LOW.
      *    IF BAS-SOZ-YIL1 > S-YIL GO S-OKU2.
      *    IF BIT-SOZ-YIL1 < S-YIL GO S-OKU2.
           IF Y-STOK-NO = HESAP-NO   NEXT SENTENCE   ELSE   GO YDEVAM.
      *    IF IS-TUR NOT = IS-TUR1 GO S-OKU2.
       SOR-YIL.
           IF ( S-AY GREATER THAN BIT-SOZ-AY1 ) AND
                BIT-SOZ-YIL1 = S-YIL  GO Y-OKU2.
           IF ( S-AY LESS THAN BAS-SOZ-AY1 ) AND
                BAS-SOZ-YIL1 = S-YIL  GO Y-OKU2.
      *    ACCEPT I LINE 23 PROMPT UPDATE NO BEEP LOW.
       Y-OKU.
      *    MOVE C-ACIKLAMA   TO Z-C-ACIKLAMA(I) D-C-ACIKLAMA(I)
           MOVE I TO SON-SAYAC.   ADD CIKAN  TO T-CIKAN.
           ADD GIREN TO T-GIREN   MOVE S-GUN TO Y-GUN ZY-GUN
      *    DISPLAY STOK-NO LINE 14  REVERSE .
      *    ACCEPT SFIYAT LINE 15 PROMPT UPDATE REVERSE NO BEEP LOW.
           IF S-YIL = "2005" AND S-AY = "01" AND S-GUN = "01"
              COMPUTE SFIYAT ROUNDED = SFIYAT / 1000000.
      *    IF ST-CINS = 1 OR 2 COMPUTE SFIYAT ROUNDED = SFIYAT /
      *           1000000 * .18 + SFIYAT / 1000000.
           COMPUTE GEL-TUT = GIREN * SFIYAT
           COMPUTE CIK-TUT = CIKAN * SFIYAT
           ADD GEL-TUT TO T-GEL-TUT TT-GEL-TUT
           ADD CIK-TUT TO T-CIK-TUT TT-CIK-TUT
      *    IF SODEME-TARIH NOT LESS THEN Y-TARIH
      *    MOVE S-GUN TO Z-O-GUN1 MOVE S-AY TO Z-O-AY1 MOVE S-YIL TO Z-O-YIL1.
           MOVE S-AY TO Y-AY ZY-AY MOVE S-YIL TO Y-YIL ZY-YIL ADD 1 TO I
           GO Y-OKU2.
       YDEVAM.
           CLOSE STOK.
           COMPUTE KALAN = T-GIREN - T-CIKAN  MOVE KALAN TO Z-KALAN
           IF (EKSI = "E" OR "e") AND KALAN < 0 GO OKU1.
           MOVE T-CIKAN    TO ZT-CIKAN.    ADD T-CIKAN TO TT-CIKAN.
           MOVE T-GIREN    TO ZT-GIREN.    ADD T-GIREN TO TT-GIREN.
           MOVE T-GEL-TUT TO ZT-GEL-TUT1   MOVE T-CIK-TUT TO ZT-CIK-TUT1
           COMPUTE T-FARK = T-GEL-TUT - T-CIK-TUT
           ADD KIRA-BEDEL TO TT-KIRA-BEDEL.
           DISPLAY HESAP-ADI LINE 18 POSITION 20 REVERSE.
           IF T-CIKAN = 0 AND T-GIREN = 0  GO OKU1.
       YSON2.
           ADD 1 TO J I.
           IF T-CIKAN = 0 AND T-GIREN = 0  GO Y-OKU2.
      *    IF BIT-SOZ-AY1 = Y-AY AND BIT-SOZ-GUN1 NOT LESS THAN Y-GUN
      *       AND ( T-CIKAN > 0 OR T-GIREN > 0 )
      *       MOVE COLOR-NAME (1) TO FOREGROUND-COLOR        ELSE
      *       MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      *    DISPLAY " ôDEME YOK ! " LINE SAT POSITION 70 LOW CONTROL CONTROL-VALUE.
           MOVE KIRA-BEDEL TO Z-KIRA-BEDEL.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR
           MOVE HESAP-ADI TO Z-HESAP-ADI
           MOVE T-GEL-TUT TO ZT-GEL-TUT1   MOVE T-CIK-TUT TO ZT-CIK-TUT1
           COMPUTE ORT-FIYAT = T-GEL-TUT / T-GIREN
           MOVE ORT-FIYAT TO Z-ORT-FIYAT
           COMPUTE T-FARK =  ORT-FIYAT * KALAN
           MOVE T-FARK TO Z-FARK1

           MOVE 0 TO  T-GEL-TUT  T-CIK-TUT  MOVE T-FARK TO Z-FARK1
           MOVE T-CIKAN TO Z-CIKAN1    MOVE T-GIREN TO Z-GIREN1.
           ADD 1 TO SAT.
      * MOVE SAT TO Z-SAT2
           MOVE KALAN   TO Z-KALAN1.   WRITE DOKUM FROM SATIR1.
           DISPLAY SATIR1 LINE 19 POSITION 1 REVERSE
           IF SAT > 59        MOVE TT-GIREN   TO ZTT-GIREN1
              MOVE TT-GEL-TUT TO ZTT-GEL-TUT1
              MOVE TT-CIKAN   TO  ZTT-CIKAN1
              MOVE TT-CIK-TUT TO ZTT-CIK-TUT1
              COMPUTE  TT-KALAN = TT-GIREN - TT-CIKAN
              MOVE TT-KALAN TO ZTT-KALAN1
              COMPUTE TT-FARK = TT-GEL-TUT - TT-CIK-TUT
              MOVE TT-FARK TO ZTT-FARK1
              MOVE SAT TO Z-SAT
              WRITE DOKUM FROM SATIR15  WRITE DOKUM FROM T-SATIR1
              WRITE DOKUM FROM BOS WRITE DOKUM FROM BOS
              WRITE DOKUM FROM BOS WRITE DOKUM FROM BOS
              MOVE 0 TO SAT              PERFORM T-OKU1.
           GO OKU1.
       BITTI.
           WRITE DOKUM FROM SATIR15
           DISPLAY " " LINE 24 ERASE EOS
              "* * * YAZICI DôKöMö BiTTi ENTER 'E BASIN.  * * *"
               LINE 24 POSITION 16 REVERSE
             MOVE TT-GIREN TO ZTT-GIREN1
             MOVE TT-GEL-TUT TO ZTT-GEL-TUT1
             MOVE TT-CIKAN TO  ZTT-CIKAN1
             MOVE TT-CIK-TUT TO ZTT-CIK-TUT1
             COMPUTE  TT-KALAN =  TT-GIREN -  TT-CIKAN
             MOVE TT-KALAN TO ZTT-KALAN1
             COMPUTE TT-FARK = TT-GEL-TUT -  TT-CIK-TUT
             MOVE TT-FARK TO ZTT-FARK1
             WRITE DOKUM FROM T-SATIR1
           CLOSE HES-NO PRIN.
           ACCEPT CEV LINE 24 POSITION 62 PROMPT.
           GO HH2.
************************

       SIRA-NO.
      *    IF NEY = 4 AND STOK-AD = SPACES MOVE "A" TO STOK-AD.
      *    IF NEY = 5 AND S-SOY   = SPACES MOVE "A" TO S-SOY.
      *    MOVE SPACES TO STOK-AD S-SOY.
           MOVE 2 TO SAT51.
           INITIALIZE ASAYI DIZ-AD-SOY DIZ-AD-SOY1 S HESAP-NO
      *    MOVE 1 TO S    MOVE ZEROES TO ASAYI.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           DISPLAY " örÅn Kod        örÅn Ad                  Fiyat    "
               LINE 2 POSITION 30 CONTROL CONTROL-VALUE.
           OPEN INPUT HES-NO.
           IF NEY = 4     MOVE 1 TO K N         MOVE STOK-AD TO ADI
              DISPLAY ADI LINE 1 POSITION 14 LOW  MOVE ADI TO STOK-AD
              MOVE 2 TO SAT      MOVE 0 TO S
              MOVE COLOR-NAME(7) TO FOREGROUND-COLOR
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
              GO HATA.
           IF SW = 9           MOVE 1 TO N K
             START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
             GO HATA.
           START HES-NO KEY NOT LESS THAN HESAP-NO INVALID KEY GO HATA.
       SS-OKU.
           READ HES-NO NEXT AT END MOVE 0 TO S CLOSE HES-NO GO SON.
      *    IF NEY = 4  MOVE STOK-AD TO ADI-K
      *      IF AAA(1) NOT = KARSILAS(1) MOVE 0 TO S CLOSE S-KART GO SON.
           MOVE COLOR-NAME(8) TO  FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO  BACKGROUND-COLOR.
           ADD 1 TO S.     MOVE HESAP-NO TO SAYI1(S).
           MOVE H-FIYAT  TO DIZ-SOY(S)   MOVE HESAP-ADI TO DIZ-AD(S).
           GO SS-OKU.
       SON.
           ADD 1 TO SAT51 S.
           IF SAYI1(S) = SPACES DISPLAY SPACES SIZE 38
                                LINE SAT51 POSITION 40.
           DISPLAY
             "≤      " LINE SAT51 POSITION 30 LOW CONTROL CONTROL-VALUE
              SAYI1(S) LINE SAT51 POSITION 32 LOW CONTROL CONTROL-VALUE
            DIZ-SOY(S) LINE SAT51 POSITION 70 LOW CONTROL CONTROL-VALUE
                  "  " LINE SAT51 POSITION 45 LOW CONTROL CONTROL-VALUE
             DIZ-AD(S) LINE SAT51 POSITION 47 LOW CONTROL CONTROL-VALUE.
        SIRA.
           IF SAT51 > 23            DISPLAY
              "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
             LINE 25 POSITION 30 REVERSE    MOVE 3 TO SAT51  GO AKTAR.
           IF SAYI1(S) = SPACES           ADD 1 TO SAT51      DISPLAY
            "≤                                                  "
             LINE SAT51 POSITION 30   ADD 1 TO SAT51    DISPLAY 
            "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
             LINE SAT51 POSITION 30 REVERSE   MOVE 3 TO SAT51  GO AKTAR.
           GO SON.
        AKTAR.
           MOVE S TO S-SON.   ADD 1 TO S-SON.
           SUBTRACT 1 FROM S GIVING SSS SAYFA3 .
           MOVE 1 TO N S.               MOVE 22 TO SON SONZ.
           COMPUTE SON-1 = SON - 1.           
           COMPUTE SONZ-1 = SONZ - 1    MOVE 70 TO DON DONZ
           COMPUTE DON-1 = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1    MOVE 0 TO N1.
       ZZ3.
      *    MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE N1 = N + 2.   COMPUTE SAYFA3 = ( S - 1 ) / 22 + 1.
           MOVE SAYFA3 TO Z-SAYFA3      MOVE S TO Z-S.
      *    DISPLAY Z-SAYFA3 LINE 2 POSITION 71 REVERSE.
      *    DISPLAY Z-S LINE 2 POSITION 77 REVERSE.
      *    DISPLAY SW LINE 24 POSITION 27 REVERSE.
       DUR.
      *    MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE 0 TO SW.
           ACCEPT SAYI1(S) LINE N1 POSITION 32 UPDATE REVERSE
                  LOW NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
      *           MOVE SAYI1(S) TO S-KART-NO1 
                  DISPLAY SAYI1(S) LINE N1 POSITION 32 GO AAA.
           MOVE SAYI1(S) TO S-KART-NO1 
           PERFORM SAG-TARAF.
           MOVE "RED" TO FOREGROUND-COLOR.
           DISPLAY DIZ-AD(S) LINE 10 POSITION 40 CONTROL CONTROL-VALUE
                  S-KART-NO1 LINE 10 POSITION 27 LOW.
           MOVE 0 TO SW.
           GO SIRA-GIR.
       AAA.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
           IF SW = 27 PERFORM SAG-TARAF MOVE 0 TO SW GO SIRA-GIR.
           IF SW = 27 OR SW = 0 PERFORM SAG-TARAF MOVE 100 TO SW
              GO BASLA.
           IF SW = 13 AND SAYI1(S) = SPACES PERFORM SAG-TARAF
              MOVE 0 TO SW GO BASLA.
           IF SW = 13 MOVE 0 TO SW MOVE S-KART-NO TO HESAP-NO  
              GO SIRA-GIR.
           IF SW = 67 GO YUK-PEC.
           IF SW = 68 GO AS-PEC.
           IF SW = 53 AND N1 = 24  MOVE 2 TO SAT51
              SUBTRACT 21 FROM S PERFORM SON 22 TIMES   GO ZZ3.
           IF SW = 53 AND SAYI1(S) = SPACES GO ZZ3.
           IF SW = 52 AND N1 = 3 AND S NOT = 1 MOVE 2 TO SAT51
              SUBTRACT 1 FROM S GIVING T       MOVE T TO S
              PERFORM YUK 22 TIMES     MOVE T TO S       GO ZZ3.
           IF SW = 52 GO YUKARI.
           IF SW = 53 GO ASAGI.
       YUK-PEC.
           IF S < 23 MOVE 2 TO SAT51 N   MOVE 1 TO T S
              PERFORM YUK 22 TIMES   MOVE T TO S  MOVE 1 TO N  GO ZZ3.
           MOVE 2 TO SAT51 N SUBTRACT 22 FROM S GIVING T   MOVE T TO S
           PERFORM YUK 22 TIMES   MOVE T TO S  MOVE 1 TO N
           GO ZZ3.

       AS-PEC.
           MOVE 2 TO SAT51.       MOVE S TO T      MOVE S-SON TO S 
           PERFORM YUK 22 TIMES ADD 22 TO T MOVE 0 TO SW MOVE T TO S
           GO ZZ3.
       ASAGI.
           IF N > SON-1 MOVE SON TO N  ELSE    ADD 1 TO N S.
           GO ZZ3.
       YUKARI.
           IF N < 2     MOVE 1 TO N    ELSE    SUBTRACT 1 FROM N S.
           GO ZZ3.
      *YUK.
      *    ADD 1 TO SAT51 .
      *    IF SAYI1(S) = 0 DISPLAY SPACES SIZE 38 LINE SAT51 POSITION 40.
      *    DISPLAY
      **     "≤      " LINE SAT51 POSITION 40 LOW
      *     DIZ-SOY(S) LINE SAT51 POSITION 60 LOW
      *      DIZ-AD(S) LINE SAT51 POSITION 47 LOW.
      *    ADD 1 TO S.    MOVE S TO S-SON.

       YUK.
           ADD 1 TO SAT51 .
           IF SAYI1(S) = SPACES 
               DISPLAY SPACES SIZE 38 LINE SAT51 POSITION 40.
           DISPLAY
             "≤      " LINE SAT51 POSITION 30 
              SAYI1(S) LINE SAT51 POSITION 32 
            DIZ-SOY(S) LINE SAT51 POSITION 70 
             DIZ-AD(S) LINE SAT51 POSITION 47.
           ADD 1 TO S.      MOVE S TO S-SON.

************************

       SAYFA.
      *    IF SW = 68  ADD 1 TO S-KART-NO1 
      *      MOVE S-KART-NO1 TO S-KART-NO  MOVE 0 TO SW.
      *       PERFORM S-KART-OKU.
      *    IF SW = 67  SUBTRACT 1 FROM S-KART-NO1
      *       IF S-KART-NO1 = 0 MOVE 1 TO S-KART-NO END-IF
      *       MOVE S-KART-NO TO S-KART-NO MOVE 0 TO SW.
      *        PERFORM S-KART-OKU.
       SAG-TARAF.
           DISPLAY "                                                   "
             LINE 2 POSITION 30 
           DISPLAY "                                                   "
             LINE 3 POSITION 30 
           DISPLAY "                                                   "
             LINE 4 POSITION 30.
      *    PERFORM BASLIK.
           MOVE 1 TO SAYFA1 Z-SAYFA1.          MOVE 4 TO SAT33.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           PERFORM TEMIZ 21 TIMES.
           DISPLAY 
               "            örÅn Kod : _____________"
               LINE 11 POSITION 3 LOW CONTROL CONTROL-VALUE
               "        Baülama Tarih : __/__/____ (GÅn/Ay/Yçl)"
               LINE 12 POSITION 3 LOW CONTROL CONTROL-VALUE
               "          Bitiü Tarih : __/__/____ (GÅn/Ay/Yçl)"
               LINE 13 POSITION 3 LOW
     *         "           òülem TÅrÅ : _ (N/S/C/F) "
     *         LINE 14 POSITION 3 LOW.

       TEMIZ.
           ADD 1 TO SAT33
           DISPLAY
             "                                                   "
                 LINE SAT33 POSITION 30 CONTROL CONTROL-VALUE.
       HB521.
       HATA-H.
           PERFORM HATA.
           IF HA = "23" DISPLAY "STOK KUTUGUNDE KAYIT BULUNAMADI"
             LINE 23 POSITION 2 REVERSE.
           DISPLAY " ENTER 'E DOKUNUN " LINE 23 POSITION 50.
           CLOSE STOK.
           ACCEPT CEV LINE 23 POSITION 79 PROMPT ON
              EXCEPTION YO GO MENU.
       
      *    PERFORM H51.          PERFORM H5.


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
           CLOSE STOK.
       HATA-S.
           PERFORM HATA.
           IF HA = "23" DISPLAY "S-KART DOSYASINDA KAYIT BULUNAMADI"
            LINE 22 POSITION 10.
           DISPLAY "ENTER' A DOKUNUN " LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE S-KART.
       HATA-S1.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            "HESAP DOSYASINDA KAYIT BULUNAMADI" LINE 22 POSITION 10
            "RETURN' E BASINIZ"  LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE HES-NO.
       GOREV.
      *     IF GOREV-KODZ = 27 MOVE "              " TO GOREVI.
       HESAP.
           ADD 1 TO Z.
           ADD D-CIKAN(Z) TO T-CIKAN.

       SIL.
           MOVE 0 TO DIZI .
       ATA.    
       MENU.
           EXIT PROGRAM.
