      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.       STOKX.

      *
      *           Bu Program  Stok Hareket Kartç
      *          Bilgilerini òüler ve iüleme alçr.
      *

       DATE-WRITTEN.       18/2/1993.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   PLEXUS-P75.
       OBJECT-COMPUTER.   PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           COPY "SICIL1.CBL".
           COPY "BILGI1.CBL".
           COPY "ISME1.CBL".
           COPY "S-KART1.CBL".
           $SET IDXFORMAT"4".
           COPY "STOK2.CBL".
           COPY "END1.CBL".
           COPY "BASLIK1.CBL".
           COPY "HES-NO2.CBL".
      *    COPY "SOZLES1.CBL".
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.

       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-STOK2.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-ISME.CBL".
       COPY "FD-END.CBL".
       COPY "FD-SKART.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-HESNO.CBL".
       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM PIC X(196).

       WORKING-STORAGE SECTION.
       1 STOK-DAT.
         2              PIC XXXX VALUE "BOHA".
         2 T-YIL5       PIC 9(4).
         2 PIC X(4)     VALUE ".DAT".
       77 AD-SOY2         PIC X(22).
       77 AD-SOY          PIC X(22).
       77 BAS-SATIR       PIC 999.
       77 BAS-SATIR1      PIC 999.
       77 T-CIKAN         PIC 9(16)V99.
       77 T-GIRIS         PIC 9(16)V99.
       77 TT-GIRIS        PIC 9(16)V99.
       77 ZT-CIKAN        PIC ZZZZZZZ,ZZZ,ZZZZZZ.ZZ.
       77 ZT-GIRIS        PIC ZZZZZ,ZZZ,ZZZZZZ.ZZ.
       77 ZTT-GIRIS       PIC ZZZZZ,ZZZ,ZZZZZZ.ZZ.
       77 J4             PIC 999.
       77 Z-KALAN        PIC -------,--9.99.
       77 KALAN          PIC S9(16)V99.
       77 DEVIR-GIRIS    PIC S9(16)V99.
       77 Z              PIC 9999.
       77 DUZELT         PIC 9.
       77 K1             PIC 9999.
       77 Z-FIYAT1       PIC ZZZZZ,ZZZ,ZZZ.
       77 S-KART-NO1     PIC X(13).
       77 S-KART-NO2     PIC 9(4).
       77 K4             PIC 9(5).
       77 DATE-1         PIC X(6).

       1 TARIH REDEFINES DATE-1.
         2 T1-YIL                PIC 9(2).
         2 T-AY                  PIC 9(2).
         2 T-GUN                 PIC 9(2).

       1 T-YIL.
         2 TX-YIL1               PIC 9(2).
         2 TX-YIL2               PIC 9(2).

       1 ADI-K.
         2 KARSILAS    PIC X       OCCURS 15   TIMES.

       1 ADI.
         2 AAA         PIC X       OCCURS 24   TIMES.

       1 ASAYI.
         2 SAYI1       PIC X(13)   OCCURS 1500 TIMES.

       1 DIZ-AD-SOY.
         2 FIYAT       PIC ZZZ,ZZZ,ZZZ  OCCURS 1500 TIMES.
      *  2 D-CINS      PIC 9            OCCURS 1500 TIMES.

       1 DIZ-AD-SOY1.
         2 DIZ-AD         PIC X(23)     OCCURS 1500 TIMES.

       1 DIZI.
         2 I-TUR          PIC X         OCCURS 300 TIMES.
         2 D-O-GUN        PIC 99        OCCURS 300 TIMES.
         2 D-O-YIL        PIC 9999      OCCURS 300 TIMES.
         2 D-S-AY         PIC 99        OCCURS 300 TIMES.
         2 D-ACIKLAMA     PIC X(35)     OCCURS 300 TIMES.
         2 D-ADET         PIC 9(6)      OCCURS 300 TIMES.
         2 D-FIYAT        PIC 9(13)     OCCURS 300 TIMES.
         2 D-CIKAN        PIC 9(13)V99  OCCURS 300 TIMES.
         2 D-GIREN        PIC 9(13)V99  OCCURS 300 TIMES.
         2 SAYAC1         PIC 9(5)     OCCURS 300 TIMES.

       1 DIZI2.
         2 Z-O-GUN        PIC ZZ                OCCURS 300 TIMES.
         2 Z-S-AY         PIC ZZ                OCCURS 300 TIMES.
         2 Z-O-YIL        PIC ZZZZ              OCCURS 300 TIMES.
         2 Z-C-ACIKLAMA   PIC X(35)             OCCURS 300 TIMES.
         2 Z-CIKAN        PIC ZZ,ZZZ,ZZZZZZ.ZZ  OCCURS 300 TIMES.
         2 Z-ADET         PIC ZZ,ZZZ            OCCURS 300 TIMES.
         2 Z-GIREN        pIC ZZ,ZZZ,ZZZZZZ.ZZ  OCCURS 300 TIMES.
         2 Z-FIYAT        pIC ZZ,ZZZ,ZZZZZZ     OCCURS 300 TIMES.

       77 HATA-PRINT     PIC XX.
       77 K              PIC 9999.
       77 KK             PIC 9999.
       77 T              PIC 9999.
       77 I              PIC 9999.
       77 J              PIC 99999.
       77 JJ             PIC 99999.
       77 J-1            PIC 99999.
       77 S              PIC 9999.
       77 Z-S            PIC ZZZZ.
       77 S-SON          PIC 9999.
       77 ISLETME-NO1    PIC 9(4).
       77 ISME-NO1       PIC 9(4).
       77 STOK-TOPLAM    PIC 9(4).
       77 Z-DEVIR-GIRIS  PIC ZZZZ,ZZZ,ZZZZZZ.ZZ.
       77 L              PIC 9999.
       77 J2             PIC 9999.
       77 S2             PIC 9999.
       77 J3             PIC 9999.
       77 JJJ            PIC 9999.
       77 BIT-SOZ-AY     PIC 99.
       77 BIT-SOZ-YIL    PIC 9999.
       77 C-SOZLES-NO1   PIC 999.
       77 C-SOZLES-NO2   PIC 999.
       77 SOZLES-NO2     PIC 999.
       77 YIL3           PIC 9999.
      *77 STOK-HAK       PIC 9999.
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
       77 Y-SIRA-NO      PIC 9999.
       77 Z-SIRA-NO      PIC X(13).
      *77 S-GUN2         PIC 99.
      *77 S-YIL2         PIC 9.
       77 KID-GOSTERGE2  PIC 9(4).
       77 UCRET2         PIC 9(10).
       1 BOS            PIC X VALUE " ".
       77 KULLAN-STOK    PIC 99.
       77 KALAN-STOK     PIC 99.
       77 S-STOK-SAYAC2  PIC 99.
       77 KIMLIK-NO1     PIC 9(4).

       1 SAT1.
         2 PIC X(37)   VALUE "          ".
         2 Z-BASLIK1   PIC X(30).
         2 PIC X(36)   VALUE ALL SPACES.
         2 PIC X(8)    VALUE "Sayfa : ".
         2 Z-SAYFA     PIC Z(3).

       1 END-SON.
         2    PIC X(4) VALUE "A001".
         2    PIC X(4) VALUE ".IDX".

       1 SAT2.
         2 PIC X(37)  VALUE "          ".
         2 Z-BASLIK2  PIC X(30).
         2 PIC X(11)  VALUE SPACES.

       1 SAT3.
         2 PIC X(14)  VALUE "        adç :".
         2 Z-ISME     PIC X(15).
         2 PIC X(20)  VALUE "       Hesap Adç :".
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
         2   Z-BIT-YIL     PIC ZZ.
         2   PIC X(4)      VALUE "|   ".
         2   Z-KALAN-STOK  PIC ZZ.
         2   PIC X(5)      VALUE "  |  ".
         2   PIC X(5)      VALUE "    |".

       77 AL             PIC X(13).
       77 AAAA           PIC 99.
       77 AA             PIC 99.
       77 SATIR-SAYISI   PIC 99999.
       77 SATIR-SAY1     PIC 99999.
       77 SATIR-SAY-1    PIC 99999.

       1 SATIR12.
         2 PIC X(54)  VALUE
          "√ƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒ".
         2 PIC X(61)  VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒ¥".

       1 SATIR13.
         2               PIC X(2) VALUE "≥ ".
         2 Z-DONEM       PIC Z(4).
         2               PIC X(3) VALUE " ≥ ".
         2 Z-O-GUN1      PIC ZZ.
         2               PIC X    VALUE  "/".
         2 Z-S-AY1       PIC ZZ.
         2               PIC X    VALUE  "/".
         2 Z-O-YIL1      PIC ZZZZ.
         2               PIC X(3) VALUE  " - ".
         2 Z-C-ACIKLAMA1 PIC X(19).
         2               PIC X(4) VALUE  "  ≥ ".
         2 Z-CIKAN1     PIC ZZZ,ZZZ,ZZZ,ZZZ.ZZ.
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
      *LINKAGE SECTION.
       77 DEMO  PIC 99.
       PROCEDURE DIVISION .

       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON STOK S-KART PRIN
               ENDLESS BILGI BASLIK.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           OPEN INPUT ENDLESS.
           IF HA = "35" DISPLAY  " END-DAT Dosya uyumu .   "
                  LINE 25 POSITION 10 REVERSE BLINK
                  ACCEPT CEV LINE 25 POSITION 55
                  close ENDLESS            GO RENK-2.
           MOVE 1 TO KEY1
           READ ENDLESS NEXT AT END GO AA2.
       AA2.
      *     IF SHX NOT = "SAFAR" CLOSE ENDLESS GO SON.
       RENK-2.
           CLOSE ENDLESS.
           ACCEPT DATE-1 FROM DATE.
           MOVE T-AY    TO S-AY         MOVE T-GUN   TO S-GUN 
           MOVE 20      TO TX-YIL1.    MOVE T1-YIL  TO TX-YIL2.
      *    IF T-AY = 12 ADD 1 TO TX-YIL2 MOVE 0 TO T-AY.
           MOVE T-YIL   TO   T-YIL5
           MOVE 3 TO BAS-SATIR.
           COMPUTE   BAS-SATIR1 = BAS-SATIR + 1
           MOVE 0 TO NEY S.
      *    COMPUTE BIT-SOZ-YIL = S-YIL + 1.
           MOVE 21 TO SATIR-SAYISI SON.
           COMPUTE SATIR-SAY1  = SATIR-SAYISI + 1
           COMPUTE SATIR-SAY-1 = SATIR-SAYISI - 1.

       H2.
           OPEN INPUT BASLIK.
           IF HA = "35" GO AL.
           READ BASLIK NEXT AT END GO AL.
       AL.
           CLOSE BASLIK.

       BIL.
           OPEN INPUT BILGI.
           IF HA = "35"  GO BIL2.
           READ BILGI NEXT AT END GO BIL2.
       BIL2.
           CLOSE BILGI.

           MOVE CAL-AY  TO T-AY  BIT-SOZ-AY
           MOVE CAL-YIL TO T-YIL BIT-SOZ-YIL T-YIL5

           OPEN INPUT STOK.
           MOVE 1 TO S-SAYAC.
           IF HA = "35" CLOSE STOK OPEN OUTPUT STOK
                        CLOSE STOK OPEN I-O    STOK    GO ALL1.
           PERFORM SIRA-NO THRU SON.
       ALL1.
           CLOSE STOK.
           MOVE BASLIK1 TO Z-BASLIK1.      MOVE BASLIK2 TO Z-BASLIK2.
           MOVE SPACES TO S-KART-NO1.      MOVE SPACES TO ADI.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
       AL2.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
              "     BOYA HAREKET KARTI " LINE 1 POSITION 21.
       AL1.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY 
             "  Boya Kod :                                  "
                   LINE 1 POSITION 1 CONTROL CONTROL-VALUE
             "   Boya Ad :            " LINE 2 POSITION 1
               CONTROL CONTROL-VALUE
      *      "     Birim :            " LINE 3 POSITION 1
      *      "     Fiyat :            " LINE 4 POSITION 1
      *      "Vergi D.-No:            " LINE 5 POSITION 1
      *      " Cari Äeüit :               " LINE 1 POSITION 50
      *      "Toplam Borá :               " LINE 2 POSITION 50
      *      "Kalan Alacak :               " LINE 3 POSITION 46
             "Kalan :               " LINE 2 POSITION 56
                  CONTROL CONTROL-VALUE.
       AL3.  
           MOVE 0 TO S.
           MOVE COLOR-NAME (5) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY
           "  Tarih   ≥   Aáçklama                         ≥   Giren Mik 
      -"tar ≥ Äçkan Miktar  " LINE 3 POSITION 1  CONTROL CONTROL-VALUE.
           MOVE 1 TO SAYFA1 Z-SAYFA1 SW.

       BASLA.
           IF SW = 68  ADD 1 TO S         PERFORM SAYFA.
           IF SW = 67  SUBTRACT 1 FROM S  PERFORM SAYFA.
      *        END-IF.
      *    IF SW = 8  MOVE SPACES TO S-KART-NO MOVE 0 TO SW
      *               PERFORM SON-KOD THRU SON-KOD2.
           IF SW = 9  MOVE S-KART-NO1 TO STOK-AD      GO SIRA-NO.
           IF SW = 10 MOVE S-KART-NO1 TO S-KART-NO GO SIRA-NO.
           IF SW = 27 OR 0 OR 52  MOVE 0 TO SW  GO MENU.
           IF SW = 53   MOVE 0 TO SW GO S-KART-OKU.
       H1.
           INITIALIZE DIZI.       INITIALIZE DIZI2.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           IF SW = 9 MOVE 4 TO NEY MOVE 0 TO SW MOVE 1 TO S GO SIRA-NO.
           DISPLAY " " LINE 25 ERASE EOS CONTROL CONTROL-VALUE
                 SPACE SIZE 79 LINE  25  POSITION 1
             "<F9> Ad Sçralç Liste, <F10> Liste " LINE 25 POSITION 42 
             "<PageDown> SonrakiKayçt, <PageUp> ônceki " LINE 25
              POSITION 1
           ACCEPT S-KART-NO1 LINE 1 POSITION 14 PROMPT UPDATE
             CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION SW   GO BASLA.
       S-KART-OKU.
           IF DEMO = 0 GO S-KART-OKU2.
           IF DEMO = 1 AND (S-KART-NO1 = 1 OR 2 OR 3) NEXT SENTENCE
                    ELSE   GO H1.
       S-KART-OKU2.
           DISPLAY " " LINE 4 ERASE EOS
           IF S-KART-NO1 = SPACES  GO S6.
           MOVE S-KART-NO1 TO S-KART-NO Y-STOK-NO HESAP-NO.
      *    MOVE 1 TO C-SOZLES-NO
           OPEN INPUT HES-NO.
           IF HA = "35" CLOSE HES-NO  OPEN OUTPUT HES-NO
                        CLOSE HES-NO  OPEN I-O    HES-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY   CLOSE HES-NO
             INITIALIZE HESAP-ADI HESAP-ADI-A KDV-ORAN KDV-DAHIL  GO S6.
           CLOSE HES-NO.

           MOVE S-KART-NO TO Z-SIRA-NO
      *    IF C-CINSI = 1 or C-CINSI = 0
      *       DISPLAY "MÅüteri" LINE 1 POSITION 66 LOW.
      *    IF C-CINSI = 2 
      *       DISPLAY "Satçcç " LINE 1 POSITION 66 LOW.
           MOVE H-FIYAT TO Z-FIYAT1.
           DISPLAY Z-SIRA-NO LINE 1 POSITION 14 CONTROL CONTROL-VALUE
                   HESAP-ADI LINE 2 POSITION 14 
      *                BIRIM LINE 3 POSITION 14
                    Z-FIYAT1 LINE 2 POSITION 34.
      *     "                   " LINE 3 POSITION 60 
      *     "                   " LINE 4 POSITION 60.
       S-OKU.
       S5.
           IF SW = 3   MOVE 1 TO DUZELT  GO S6.
           GO BAS.
       S6.
           IF SW = 9   MOVE 5 TO NEY   MOVE 0 TO SW   GO SIRA-NO.
           DISPLAY " " LINE 25 ERASE EOS
               "      Adç Yazçnçz .... " LINE 25 POSITION 20
               "<F9> òsim Sçralç Liste(òlk Harfi Belirt)."
                 LINE 25 POSITION 1 REVERSE LOW.
           ACCEPT HESAP-ADI LINE 2 POSITION 14 PROMPT UPDATE NO BEEP
                  ON EXCEPTION SW  GO H1.
           MOVE 1 TO K.           MOVE STOK-AD TO ADI.
           PERFORM BUYUK 12 TIMES.
           DISPLAY ADI LINE 2 POSITION 14.
           MOVE ADI TO STOK-AD.
       S7.
      *    PERFORM SAYFA.
      *    DISPLAY " " LINE 24 ERASE EOS
      *    ACCEPT S-SOY LINE 2 POSITION 25 PROMPT UPDATE NO BEEP
      *           ON EXCEPTION SW
      *           DISPLAY SPACES SIZE 79 LINE 24 GO S6.
      *    IF S-SOY = "           " GO S6.
      *    MOVE 1 TO K.           MOVE S-SOY TO ADI.
      *    PERFORM BUYUK 12 TIMES.
      *    MOVE ADI TO S-SOY
      *    DISPLAY S-SOY LINE 2 POSITION 25 .
      *    MOVE ADI TO S-SOY.
           IF S-KART-NO1 NOT = SPACES GO H8.

      *     ACCEPT S-KART-NO LINE 15 UPDATE.
           OPEN INPUT S-KART.
           READ S-KART  RECORD KEY STOK-AD INVALID KEY   CLOSE S-KART
                GO BASLA.
           MOVE S-KART-NO TO S-KART-NO1.
           IF S-KART-NO1 = SPACES  GO BASLA.
           DISPLAY S-KART-NO LINE 1 POSITION 14.
           CLOSE S-KART.
           MOVE FIYAT1 TO Z-FIYAT1.
           DISPLAY Z-SIRA-NO LINE 1 POSITION 14 CONTROL CONTROL-VALUE
                     STOK-AD LINE 2 POSITION 14.
      *                BIRIM LINE 3 POSITION 14
      *             Z-FIYAT1 LINE 4 POSITION 14.
************
       H8.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           IF SW = 27 MOVE 0 TO SW GO S6.
           IF SW = 53 MOVE 0 TO SW GO H88.
           IF SW = 52 MOVE 0 TO SW GO S6.
           DISPLAY " " LINE 23 ERASE EOS
           ACCEPT BIRIM LINE 3 POSITION 14 NO BEEP PROMPT
                     CONTROL CONTROL-VALUE
                  UPDATE ON EXCEPTION SW  MOVE 1 TO AAAA  GO H8.
       H88.
           IF SW = 27  MOVE 0 TO SW  GO S6.
           IF SW = 53  MOVE 0 TO SW  GO H9.
           IF SW = 52  MOVE 0 TO SW  GO H8.
           DISPLAY " " LINE 23 ERASE EOS
           ACCEPT FIYAT1 LINE 4 POSITION 14 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO H88.
           MOVE FIYAT1 TO Z-FIYAT1
           DISPLAY Z-FIYAT1 LINE 4 POSITION 14 LOW.
       H9.
      *    IF SW = 27 MOVE 0 TO SW GO BASLA.
      *    IF SW = 53 MOVE 0 TO SW GO H81.
      *    IF SW = 52 MOVE 0 TO SW GO H88.
      *    DISPLAY " " LINE 23 ERASE EOS
      *    ACCEPT DIGER   LINE 5 POSITION 14 NO BEEP PROMPT
      *           UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO H9.
       ATA1.
           MOVE 1 TO S-SAYAC J SON-SAYAC.
           MOVE 0 TO T-SAT STOK-TOPLAM.
           MOVE BAS-SATIR TO SAT.
       S-O.
      *    READ STOK NEXT AT END CLOSE STOK GO ACIL.
      *    MOVE C-SOZLES-NO TO C-SOZLES-NO1.
      *    CLOSE STOK.
*******
       H81.
           IF SW = 27 MOVE 0 TO SW GO BASLA.
           IF SW = 53 MOVE 0 TO SW GO H11.
           IF SW = 52 MOVE 0 TO SW GO H8.
           DISPLAY " " LINE 23 ERASE EOS

           MOVE S-KART-NO1 TO S-KART-NO S-KART-NO Z-SIRA-NO.
      *    DISPLAY "1 MÅüteri" LINE 2 POSITION 70 reverse low.
      *    DISPLAY "2 Satçcç " LINE 3 POSITION 70 reverse low.
      *    DISPLAY SOZLES-NO LINE 25 POSITION 2 LOW.
      *    ACCEPT C-CINSI LINE 1 POSITION 64 NO BEEP
      *           UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO H81.
      *    IF C-CINSI = 0 MOVE 1 TO C-CINSI.
      *    DISPLAY C-CINSI LINE 1 POSITION 64 LOW.
       H11.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           DISPLAY "         " LINE 2 POSITION 70
                       CONTROL CONTROL-VALUE.
      *    DISPLAY "         " LINE 3 POSITION 70.
      *    IF C-CINSI = 1 or C-CINSI = 0 
      *         DISPLAY "MÅüteri" LINE 1 POSITION 66 LOW.
      *    IF C-CINSI = 2 DISPLAY "Satçcç " LINE 1 POSITION 66 LOW.
      *     MOVE DEVIR-GIRIS TO Z-DEVIR-GIRIS.
      *     DISPLAY Z-DEVIR-GIRIS LINE 1 POSITION 64 LOW.
           DISPLAY SPACE LINE 23 ERASE EOS
                "  KAYIT YAPILIYOR  !!..." LINE 23 POSITION 21 REVERSE
             beep.
      *     ACCEPT CEV LINE 24 POSITION 61 PROMPT.
      *     IF CEV = "h" OR CEV = "H"  GO HB23.
       AC2.
      *    MOVE STOK-AD TO M-AD.         MOVE S-SOY TO M-SOY.
      *    IF ISME33 = 0 GO ISLETME.

           MOVE S-KART-NO1 TO S-KART-NO  Y-STOK-NO.
           OPEN I-O S-KART.
           REWRITE S-KART-KAYIT INVALID WRITE S-KART-KAYIT.
       HB22.
      *    accept C-CINSI LINE 25 UPDATE.
           CLOSE S-KART.

           DISPLAY 
            "    KAYIT YAPILDI   !!... " LINE 23 POSITION 21 REVERSE
              BEEP.
********************************************
       BAS.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
      *    DISPLAY " " LINE 8  ERASE EOS CONTROL CONTROL-VALUE.
           DISPLAY " " LINE 23 ERASE EOS.
      *    MOVE DEVIR-GIRIS TO Z-DEVIR-GIRIS.
      *    MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
      *    MOVE COLOR-NAME (4) TO BACKGROUND-COLOR.
       ACIL.
           DISPLAY "  " LINE 8 ERASE EOS
           MOVE 0 TO TT-GIRIS T-GIRIS KALAN TT-GIRIS T-CIKAN.
      *    ACCEPT CEV LINE 25 UPDATE.

           OPEN INPUT STOK.
           INITIALIZE STOK-NO SODEME-TARIH 
           MOVE 1 TO I.
           MOVE S-KART-NO1 TO Y-STOK-NO
           IF HA = "35"    CLOSE STOK  OPEN OUTPUT STOK  
                           CLOSE STOK  OPEN I-O STOK
               DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
                "<F1> Kayçt " LINE 25 POSITION 1 REVERSE low  GO AK.
           START STOK KEY NOT LESS THAN SODEME-TARIH INVALID KEY
             MOVE S-GUN TO D-O-GUN(1)    MOVE S-AY  TO D-S-AY(1)
             MOVE S-YIL TO D-O-YIL(1)
             DISPLAY " YENò KAYIT " LINE 25 POSITION 30 REVERSE
            INITIALIZE AA DIZI DIZI2 TT-GIRIS T-GIRIS KALAN TT-GIRIS
                    T-CIKAN        CLOSE STOK           GO AK.
           MOVE 1 TO S-SAYAC J SON-SAYAC I AA  MOVE 0 TO T-CIKAN T-GIRIS
           MOVE BAS-SATIR TO SAT.              COMPUTE SAT4 = SAT + 1.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
       S-OKU2.
           READ STOK NEXT AT END  MOVE T-GUN TO D-O-GUN(I)
                MOVE T-AY TO D-S-AY(I)   GO DEVAM.
      *    ACCEPT STOK-KAYIT LINE 23 UPDATE UPDATE.
      *    DISPLAY I LINE 12 POSITION 1 LOW.
           IF I > 300  GO DD2.
           IF Y-STOK-NO = S-KART-NO1   NEXT   SENTENCE  ELSE  GO S-OKU2.
       I-OKU.
      *    MOVE SDONEM-NO    TO Z-SDONEM-NO(S-SAYAC) D-SDONEM-NO(S-SAYAC)
           MOVE S-SAYAC      TO SAYAC1(I).
           MOVE S-GUN        TO Z-O-GUN(I)       D-O-GUN(I)
           MOVE S-AY         TO Z-S-AY(I)        D-S-AY(I)
           MOVE S-YIL        TO D-O-YIL(I)       Z-O-YIL(I)
           MOVE S-ACIKLAMA   TO Z-C-ACIKLAMA(I)  D-ACIKLAMA(I)
           MOVE I            TO SON-SAYAC.
           MOVE CIKAN        TO Z-CIKAN(I)   D-CIKAN(I)
           MOVE GIREN        TO D-GIREN(I)   Z-GIREN(I)
      *    MOVE SFIYAT       TO D-FIYAT(S-SAYAC) Z-FIYAT(S-SAYAC).
      *    MOVE SADET        TO D-ADET(S-SAYAC)  Z-ADET(S-SAYAC).
      *    MOVE IS-TUR       TO I-TUR(S-SAYAC).
           ADD  D-CIKAN(I)   TO T-CIKAN.
           ADD  D-GIREN(I)   TO T-GIRIS.      ADD 1 TO I.
           GO S-OKU2.
       DEVAM.
       DD2.
           CLOSE STOK.

       SON2.
           ADD 1 TO SAT.
           IF I < J OR J > 300
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40   GO AK.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
      *               CONTROL CONTROL-VALUE
                          "/" LINE SAT POSITION 3 LOW
                    Z-S-AY(J) LINE SAT POSITION 4  
                          "/" LINE SAT POSITION 6 LOW
                   Z-O-YIL(J) LINE SAT POSITION 7
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12 
      *              I-TUR(J) LINE SAT POSITION 28
                            J LINE 25  POSITION 21
      *               S-SAYAC LINE SAT POSITION 25
      *             Z-ADET(J) LINE SAT POSITION 30 
      *            Z-FIYAT(J) LINE SAT POSITION 36 
                    SAYAC1(J) LINE SAT POSITION 43 LOW
                   Z-GIREN(J) LINE SAT POSITION 49
                   Z-CIKAN(J) LINE SAT POSITION 65.
      *    IF STOK-HAK < D-STOK-TOPLAM(J) 
      *    DISPLAY J LINE 10 POSITION 42 LOW.
           ADD 1 TO J.   MOVE J TO S-SON.
           
       SIRA1.
      *    DISPLAY ZT-CIKAN LINE 24 POSITION 49 REVERSE LOW.
           IF SAT > 23 MOVE 4 TO SAT   GO AK.
      *    IF D-O-YIL(J) = 0   ADD 1 TO SAT   MOVE 4 TO SAT   GO AK.
           GO SON2.

        AK.
           MOVE J TO S-SON.              SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J L.

           MOVE SATIR-SAYISI TO SON SONZ.
           COMPUTE SON-1  = SON  - 1.    COMPUTE SONZ-1 = SONZ - 1.
        
           MOVE 70 TO DON DONZ           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.    MOVE 0 TO SAT.

      *SONUC.
           COMPUTE TT-GIRIS = DEVIR-GIRIS + T-GIRIS
           COMPUTE KALAN   = TT-GIRIS    - T-CIKAN
           MOVE KALAN   TO Z-KALAN    MOVE T-CIKAN TO ZT-CIKAN
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           PERFORM P-KALAN
      **   DISPLAY "                 " LINE 4 POSITION 63
      **   DISPLAY "                 " LINE 3 POSITION 63
      **   IF KALAN > 0
      **      DISPLAY Z-KALAN LINE 4 POSITION 63 CONTROL
      **      CONTROL-VALUE LOW
      **         ELSE
      **      DISPLAY Z-KALAN LINE 3 POSITION 63 CONTROL
      **      CONTROL-VALUE LOW
           MOVE TT-GIRIS TO ZTT-GIRIS
      *       DISPLAY ZTT-GIRIS  LINE 2 POSITION 63 LOW.
      *       DISPLAY ZT-CIKAN LINE 3 POSITION 63 LOW.
      *    IF KALAN < 0
      *       DISPLAY " FAZLA ôDEME veya Satçcçya Borá Devam Ediyor.. "
      *                 LINE 24 POSITION 1 LOW BLINK ELSE
      *       DISPLAY "              " LINE 24 POSITION 30.
      *    IF KALAN = 0 AND T-CIKAN > 0
      *       DISPLAY " BORÄ BòTTò !. " LINE 24 POSITION 30 LOW BLINK.
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
       Z3.
           DISPLAY " " LINE 25 ERASE EOS
           DISPLAY ZT-CIKAN LINE 25 POSITION 60 REVERSE LOW
                   CONTROL CONTROL-VALUE.
           MOVE T-GIRIS TO ZT-GIRIS
           DISPLAY ZT-GIRIS LINE 25 POSITION 45 REVERSE LOW.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
      *    DISPLAY " " LINE 8 ERASE EOS CONTROL CONTROL-VALUE
      *    SET INTENSITY-LOW TO TRUE
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           IF L > 9  MOVE J TO J-1  MOVE 1 TO L  ADD 1 TO K J.
           COMPUTE SAT = K + BAS-SATIR.
           MOVE SAYFA1 TO Z-SAYFA1.
           DISPLAY J LINE 25 POSITION 69 REVERSE
                     CONTROL CONTROL-VALUE
      *    DISPLAY SAT      LINE 24 POSITION 10 REVERSE LOW.
      *    DISPLAY SW       LINE 24 POSITION 35 REVERSE LOW.
      *    DISPLAY K        LINE 25 POSITION 73 .
      *    DISPLAY Z-SAYFA1 LINE 25 POSITION 78 LOW.
           GO 1 2 3 4 5 6 7 8 9 DEPENDING L.
****************
       X1.
       1.
           MOVE 0 TO SW.               MOVE 1 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             " <F1> Kayçt, <F6> Tekrarla  " LINE 25 POSITION 1 REVERSE
               low.
           IF  D-O-GUN(J) = 0  MOVE T-GUN TO D-O-GUN(J).
           ACCEPT D-O-GUN(J) LINE SAT POSITION 1 UPDATE NO BEEP 
                   REVERSE LOW ON EXCEPTION SW
                  MOVE D-O-GUN(J) TO Z-O-GUN(J)
                  DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  GO YON.
           MOVE D-O-GUN(J) TO Z-O-GUN(J)
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1.
           IF DEMO = 0 GO 2.
           IF DEMO = 1 AND ( S-KART-NO1 = 1 OR 2 OR 3) NEXT SENTENCE
                       ELSE  GO H1.
       2.
           MOVE 0 TO SW.                 MOVE 2 TO L.
      *    IF J > 1 AND J > J-1   ADD 1 TO D-S-AY(J-1)
           
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             " <F1> Kayçt, <F6> Tekrarla  " 
                LINE 25 POSITION 1 REVERSE low.
           IF  D-S-AY(J) = 0  MOVE T-AY TO D-S-AY(J).
           ACCEPT D-S-AY(J) LINE SAT POSITION 4 UPDATE NO BEEP
                  REVERSE LOW ON EXCEPTION SW
             MOVE D-S-AY(J) TO Z-S-AY(J)
             DISPLAY Z-S-AY(J) LINE SAT POSITION 4  GO YON.
           MOVE D-S-AY(J) TO Z-S-AY(J) 
           DISPLAY Z-S-AY(J) LINE SAT POSITION 4.
       3.
      *    IF AA = 0 MOVE T-YIL TO D-O-YIL(J)
           MOVE 0 TO SW.          MOVE 3 TO L.
           IF D-O-YIL(J) = 0 MOVE T-YIL TO D-O-YIL(J).
           ACCEPT D-O-YIL(J) LINE SAT POSITION 7 UPDATE NO BEEP 
            REVERSE LOW ON EXCEPTION SW   MOVE D-O-YIL(J) TO Z-O-YIL(J)
               DISPLAY Z-O-YIL(J) LINE SAT POSITION 7     GO YON.
           MOVE D-O-YIL(J) TO Z-O-YIL(J).
           DISPLAY Z-O-YIL(J) LINE SAT POSITION 7 .
       4.
           MOVE 0 TO SW.           MOVE 4 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
                " <F1> Kayçt, <F6> Tekrarla  " 
                LINE 25 POSITION 1 REVERSE low.
           ACCEPT D-ACIKLAMA(J) LINE SAT POSITION 12 UPDATE NO BEEP
            REVERSE LOW ON EXCEPTION SW
             MOVE D-ACIKLAMA(J) TO Z-C-ACIKLAMA(J)
             DISPLAY Z-C-ACIKLAMA(J) LINE SAT POSITION 12  GO YON.
           MOVE D-ACIKLAMA(J) TO Z-C-ACIKLAMA(J).
           DISPLAY Z-C-ACIKLAMA(J) LINE SAT POSITION 12 . 
      *    IF J = 1 
      *       MOVE D-ACIKLAMA(J) TO D-STOK-TOPLAM(J) Z-STOK-TOPLAM(J)
      *       DISPLAY Z-STOK-TOPLAM(J) LINE SAT POSITION 42 REVERSE LOW
      *         GO YON
      *          ELSE
      *       MOVE 0 TO I DD-STOK
      *       PERFORM IZ-TOP J TIMES. 
      *    MOVE D-STOK-TOPLAM(J) TO Z-STOK-TOPLAM(J).
      *    DISPLAY Z-STOK-TOPLAM(J) LINE SAT POSITION 42 REVERSE LOW.
      *    IF STOK-HAK < D-STOK-TOPLAM(J) 
      *      DISPLAY Z-STOK-TOPLAM(J) LINE SAT POSITION 42 REVERSE
      *      LOW BLINK.
       5.
           MOVE 0 TO SW.           MOVE 5 TO L.
           IF D-FIYAT(J) NOT = 0 AND D-ADET(J) NOT = 0 AND
              (D-GIREN(J) = 0 AND D-CIKAN(J) = 0)
              MOVE D-FIYAT(J) TO Z-FIYAT(J)
              DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 LOW
              COMPUTE D-GIREN(J) = D-FIYAT(J) * D-ADET(J).
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             " <F1> Kayçt, <F6> Tekrarla, <F7> Yer Deßiü "
                LINE 25 POSITION 1 REVERSE low.
           ACCEPT D-GIREN(J) LINE SAT POSITION 49 UPDATE NO BEEP
              REVERSE LOW ON EXCEPTION SW
              MOVE D-GIREN(J) TO Z-GIREN(J)
              DISPLAY Z-GIREN(J) LINE SAT POSITION 49
              MOVE 0 TO T-GIRIS T-CIKAN Z
              PERFORM HESAP J TIMES
      *       COMPUTE TT-GIRIS = DEVIR-GIRIS + T-GIRIS
      *       COMPUTE KALAN = TT-GIRIS - T-CIKAN
      *       MOVE KALAN TO Z-KALAN
      *       MOVE COLOR-NAME(4) TO FOREGROUND-COLOR
      *       PERFORM P-KALAN
              MOVE T-GIRIS TO ZT-GIRIS
              DISPLAY ZT-GIRIS LINE 25 POSITION 45 REVERSE LOW  GO YON.
              MOVE D-GIREN(J) TO Z-GIREN(J).
              DISPLAY Z-GIREN(J) LINE SAT POSITION 49 
              MOVE 0 TO T-GIRIS T-CIKAN Z
              PERFORM HESAP J TIMES
      *       COMPUTE TT-GIRIS = DEVIR-GIRIS + T-GIRIS
      *       COMPUTE KALAN = TT-GIRIS - T-CIKAN
      *       MOVE KALAN TO Z-KALAN
      *       MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
      *       PERFORM P-KALAN
              MOVE T-GIRIS TO ZT-GIRIS
              DISPLAY ZT-GIRIS LINE 25 POSITION 45 REVERSE LOW.
       6.
           MOVE 0 TO SW.           MOVE 6 TO L.                  
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             " <F1> Kayçt, <F6> Tekrarla, <F7> Yer Deßiü "
                LINE 25 POSITION 1 REVERSE low.
           ACCEPT D-CIKAN(J) LINE SAT POSITION 65 UPDATE NO BEEP
              REVERSE LOW ON EXCEPTION SW
              MOVE D-CIKAN(J) TO Z-CIKAN(J)
              DISPLAY Z-CIKAN(J) LINE SAT POSITION 65
              MOVE 0 TO T-GIRIS T-CIKAN Z
              PERFORM HESAP J TIMES
      *       COMPUTE TT-GIRIS = DEVIR-GIRIS + T-GIRIS
      *       COMPUTE KALAN = TT-GIRIS - T-CIKAN
      *       MOVE KALAN TO Z-KALAN
      *       MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
      *       PERFORM P-KALAN
              MOVE T-CIKAN TO ZT-CIKAN
              DISPLAY ZT-CIKAN LINE 25 POSITION 60 REVERSE     GO YON.
              MOVE D-CIKAN(J) TO Z-CIKAN(J)
              DISPLAY Z-CIKAN(J) LINE SAT POSITION 65 .
              MOVE 0 TO T-GIRIS T-CIKAN Z
              MOVE J TO JJ.   
              PERFORM HESAP J TIMES
              COMPUTE TT-GIRIS = DEVIR-GIRIS + T-GIRIS
              COMPUTE KALAN = TT-GIRIS - T-CIKAN
              MOVE KALAN TO Z-KALAN
              MOVE T-CIKAN TO ZT-CIKAN
              MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
              PERFORM P-KALAN
              DISPLAY ZT-CIKAN LINE 25 POSITION 60 REVERSE LOW.
              MOVE 0 TO SW     MOVE 1 TO L.            GO 1.
**********************
       9.
      *    MOVE COLOR-NAME (5) TO BACKGROUND-COLOR.
      *    MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
      *    DISPLAY 
      *     "  òülem        " LINE 6 POSITION 66
      *         blink CONTROL CONTROL-VALUE
      *     "   TÅr         " LINE 7 POSITION 66
      *         blink CONTROL CONTROL-VALUE.
      *    MOVE 1 TO SAYFA1 Z-SAYFA1 SW.
      *    MOVE 0 TO SW.    MOVE 5 TO L.
      *    DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
      *     " <N> Nakit, <C> Äek, <S> Senet, <F> Fatura " 
      **     LINE 25 POSITION 1   REVERSE low.
      *    ACCEPT I-TUR(J) LINE SAT POSITION 28 UPDATE NO BEEP
      *          REVERSE LOW ON EXCEPTION SW
      *        IF I-TUR(J) = SPACES MOVE "N" TO I-TUR(J) IS-TUR END-IF
      *        DISPLAY I-TUR(J) LINE SAT POSITION 28
      *        MOVE I-TUR(J) TO IS-TUR
      *        GO YON.
      *    IF   I-TUR(J) = SPACES   MOVE "N" TO I-TUR(J) IS-TUR.
      *    MOVE I-TUR(J) TO IS-TUR.
      *    DISPLAY I-TUR(J) LINE SAT POSITION 28.
       7.
      *    MOVE 0 TO SW.           MOVE 7 TO L.
      *    DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
      *      " <F1> Kayçt, <F6> Tekrarla  " 
      *         LINE 25 POSITION 1 REVERSE low.
      *    ACCEPT D-FIYAT(J) LINE SAT POSITION 36 UPDATE NO BEEP
      *        REVERSE LOW ON EXCEPTION SW
      *        MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *        DISPLAY Z-FIYAT(J) LINE SAT POSITION 36
      *        GO YON.
      *    MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *    DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 .
       8.
       YON.
      *    DISPLAY SW LINE 15 POSITION 1 REVERSE.
      *    ACCEPT  SW LINE 15 POSITION 8 UPDATE REVERSE.
           IF DEMO = 0 GO YON2.
           IF DEMO = 1 AND ( S-KART-NO1 = 1 OR 2 OR 3) NEXT SENTENCE
                       ELSE     GO H1.
       YON2.
           COMPUTE SAT11  = SAT + 1
      *     MOVE KALAN TO Z-KALAN
      *     DISPLAY Z-KALAN LINE 4 POSITION 63.
      *     MOVE T-CIKAN TO ZT-CIKAN
           IF J NOT = 1 AND SW = 6  COMPUTE J4 = J - 1
                PERFORM TEKRAR   GO Z3.
           IF SW = 7 AND D-GIREN(J) NOT = 0
              MOVE D-GIREN(J) TO D-CIKAN(J) MOVE 0 TO D-GIREN(J)
              MOVE D-CIKAN(J) TO Z-CIKAN(J)
              DISPLAY Z-CIKAN(J) LINE SAT POSITION 65 
              MOVE D-GIREN(J) TO Z-GIREN(J)
              DISPLAY Z-GIREN(J) LINE SAT POSITION 49       GO Z3.
           IF SW = 7 AND D-CIKAN(J) NOT = 0
              MOVE D-CIKAN(J) TO D-GIREN(J) 
              MOVE 0 TO D-CIKAN(J)  MOVE D-CIKAN(J) TO Z-CIKAN(J)
              DISPLAY Z-CIKAN(J) LINE SAT POSITION 65 
              MOVE D-GIREN(J) TO Z-GIREN(J)
              DISPLAY Z-GIREN(J) LINE SAT POSITION 49      GO Z3.
      *    IF D-FIYAT(J) NOT = 0 AND D-ADET(J) NOT = 0 
      *      MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *      DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 LOW
      *      COMPUTE D-GIREN(J) = D-FIYAT(J) * D-ADET(J).
           IF D-FIYAT(J) NOT = 0 AND D-ADET(J) NOT = 0 AND
              ( D-GIREN(J) = 0 AND D-CIKAN(J) = 0 )
              MOVE D-FIYAT(J) TO Z-FIYAT(J)
              DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 low
              COMPUTE D-GIREN(J) = D-FIYAT(J) * D-ADET(J).
      *    IF KALAN < 0
      *       DISPLAY " FAZLA ôDEME veya Satçcçya Borá Devam Ediyor.."
      *          LINE 25 POSITION 25 BLINK
      *         ELSE   DISPLAY "           " LINE 25 POSITION 70.
      *    IF KALAN = 0 AND T-CIKAN > 0
      *       DISPLAY "BòTTò" LINE SAT11 POSITION 76 BLINK.
      *    DISPLAY SW LINE 25 POSITION 78 REVERSE.
      *     52(14) Yukarç,   53(22) Aüaßç
           IF SW = 1  MOVE 1 TO JJ  GO KAYIT.
           IF SW = 2  GO YAZICI.
      *    IF SW = 3  GO S-KART-OKU.
      *    IF SW = 4  GO SOZ-YAZ.
           IF SW = 27 OR 0  MOVE 0 TO SW  GO H1.
           IF SW = 67 GO YUK-PEC3.
           IF SW = 68 GO AS-PEC3.
           IF SW = 52 AND SAT = BAS-SATIR1   AND   J NOT = 1
            MOVE BAS-SATIR TO SAT SUBTRACT 1 FROM J GIVING T MOVE T TO J
             PERFORM SON22 SATIR-SAYISI TIMES    MOVE T TO J   GO Z3.
           IF SW = 8  GO SILME.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 AND SAT > 23   MOVE BAS-SATIR TO SAT
            SUBTRACT SATIR-SAY-1 FROM J PERFORM SON-2 SATIR-SAYISI TIMES
            GO Z3.
           IF SW = 13 AND SAT = 23 AND L = 8
              MOVE BAS-SATIR TO SAT    SUBTRACT 15 FROM J
              PERFORM SON-2 16 TIMES   MOVE 1 TO L        GO Z3.
           IF SW = 53  GO ASAGI2.
           IF SW = 13  COMPUTE J3 = J + 1   ADD 1 TO L    GO Z3.
           IF SW = 56 OR 19 OR 4  ADD 1 TO L   GO Z3.
           IF SW = 65  AND L = 1  MOVE 5 TO L  GO Z3.
           IF SW = 17 OR 57 OR 3  SUBTRACT 1 FROM L  GO Z3.
           GO 1.
       ASAGI2.
           IF K > SON-1   MOVE SON TO K     ELSE     ADD 1 TO K J.
           GO Z3.
       YUKARI2.
           IF K < 2       MOVE 1 TO K     ELSE   SUBTRACT 1 FROM K J.
           GO Z3.
       YUK-PEC3.
           IF J < 23       MOVE BAS-SATIR TO SAT N   MOVE 1 TO T J
            PERFORM SON2 SATIR-SAYISI TIMES  MOVE T TO J  MOVE 1 TO N K
            GO Z3.
           MOVE BAS-SATIR TO SAT N
           SUBTRACT SATIR-SAYISI FROM J GIVING T     MOVE T TO J
           PERFORM SON2 SATIR-SAYISI TIMES 
           MOVE T TO J  MOVE 1 TO N K          GO Z3.

       AS-PEC3.
           IF J > 260    MOVE 0 TO SW  GO Z3.
           MOVE BAS-SATIR TO SAT  MOVE J TO T     MOVE S-SON TO J
           DISPLAY " " LINE BAS-SATIR1 ERASE EOS
           PERFORM SON22 SATIR-SAYISI TIMES        ADD SATIR-SAYISI TO T
           MOVE 0 TO SW.
           MOVE T TO J
      *    DISPLAY T LINE 2 POSITION 1 LOW
      *    ACCEPT  J LINE 3 POSITION 1 LOW UPDATE
           GO Z3.
       TEKRAR.
           IF L = 1 MOVE D-O-GUN(J4)     TO D-O-GUN(J) Z-O-GUN(J).
           IF L = 2 MOVE D-S-AY(J4)      TO D-S-AY(J)  Z-S-AY(J).
           IF L = 4 MOVE D-ACIKLAMA(J4)  TO D-ACIKLAMA(J)
                                          Z-C-ACIKLAMA(J).
           IF L = 8 MOVE D-GIREN(J4) TO D-GIREN(J) Z-GIREN(J).
           IF L = 7 MOVE D-FIYAT(J4) TO D-FIYAT(J) Z-FIYAT(J).
           IF L = 6 MOVE D-ADET(J4)  TO D-ADET(J)  Z-ADET(J).
           IF L = 9 MOVE D-CIKAN(J4) TO D-CIKAN(J) Z-CIKAN(J).
           IF L NOT = 8   ADD 1 TO L.
           PERFORM GORUN.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  
                          "/" LINE SAT POSITION 3  LOW
                    Z-S-AY(J) LINE SAT POSITION 4  
                          "/" LINE SAT POSITION 6  LOW
                   D-O-YIL(J) LINE SAT POSITION 7  
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12 
                   Z-GIREN(J) LINE SAT POSITION 49 
                   Z-CIKAN(J) LINE SAT POSITION 65.
       HD.
      *    move KDV-ORAN   TO Z-KDV-ORAN.
      *    move KDV-DAHIL  TO Z-KDV-DAHIL.
           move H-FIYAT    TO Z-FIYAT1.
      *    move H-ACIKLAMA TO Z-ACIKLAMA.
           DISPLAY SPACE LINE 23 ERASE EOS
               HESAP-ADI LINE 12 POSITION 28 LOW
             HESAP-ADI-A LINE 13 POSITION 28 LOW
               Z-FIYAT1  LINE 14 POSITION 28 LOW.
      *       Z-KDV-ORAN LINE 15 POSITION 28 LOW.
       KONTROL.
           PERFORM HD32 THRU HD33.
      *    MOVE C-SOZLES-NO2 TO C-SOZLES-NO1 C-SOZLES-NO 
      *         D-C-SOZLES-NO(1) Z-C-SOZLES-NO(1).
           PERFORM ACIL THRU HD33.
      *    GO SON2.
      *    MOVE 1 TO K J L.    MOVE 4 TO SAT. 
       KONT.
           ADD 1 TO I.
      *     IF D-C-SOZLES-NO(I) NOT = YIL3
      *       COMPUTE SS = I - 1
      *       MOVE STOK-TOPLAM TO D-STOK-TOPLAM(SS) Z-STOK-TOPLAM(SS)
      *       DISPLAY Z-STOK-TOPLAM(SS) LINE SAT POSITION 42 REVERSE low
      *        MOVE D-C-SOZLES-NO(I) TO YIL3  
      *       MOVE 0 TO STOK-TOPLAM.
      *    MOVE C-SOZLES-NO1 TO C-SOZLES-NO
      *    ADD D-STOK-TOPLAM(I) TO STOK-TOPLAM.
       KAYIT.
      *     DISPLAY SPACE LINE 24  ERASE EOS
      *        ".................................." LINE 24 POSITION 45
      *        ": Kayçt Edecekmisiniz (E/H) ?  E :" LINE 25 POSITION 45.
      *    ACCEPT CEV LINE 25 POSITION 76 NO BEEP ON EXCEPTION SW GO H1.
      *    IF CEV = "h" OR CEV = "H" GO HD33.
      *    IF SW = 13 OR CEV = "E" OR CEV = "e" GO HD32.
      *    GO KAYIT.
       HD32.
           DISPLAY SPACE LINE 25 ERASE EOS
              "  KAYIT YAPILIYOR..  " LINE 25 POSITION 25 BLINK.
           OPEN I-O STOK.
           MOVE S-KART-NO1 TO Y-STOK-NO.
           MOVE 1 TO J.
       HD321.
           IF D-O-YIL(J) = 0  GO HD33.
       HDD.
           MOVE D-O-GUN(J)         TO S-GUN
      * S-GUN2
           MOVE D-S-AY(J)          TO S-AY 
      * S-AY2
           MOVE D-O-YIL(J)         TO S-YIL
      * S-YIL2
      *    MOVE D-O-NO(J)          TO O-NO
           MOVE D-ACIKLAMA(J)      TO S-ACIKLAMA
           MOVE D-CIKAN(J)         TO CIKAN.
           MOVE D-GIREN(J)         TO GIREN.
           MOVE D-FIYAT(J)         TO SFIYAT.
           MOVE D-ADET(J)          TO SADET.
           IF SAYAC1(J) = 0    MOVE J TO S-SAYAC            ELSE
                               MOVE SAYAC1(J) TO S-SAYAC.
      *     MOVE SAYAC1(J)          TO S-SAYAC.
      *    ACCEPT STOK-KAYIT LINE 23 UPDATE.
           WRITE STOK-KAYIT INVALID KEY REWRITE STOK-KAYIT.
           ADD 1 TO J
      *    IF SON-SAYAC > S-SAYAC ADD 1 TO S-SAYAC GO HDD.
           GO HD321.
       HD33.
      *    ACCEPT S-SAYAC LINE 24 UPDATE.
           CLOSE STOK.
       HD34.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             "<F1> Kayçt , <F2> Yazçcç " LINE 25 POSITION 1 REVERSE low.
           IF K > SON-1   MOVE SON TO K    ELSE   ADD 1 TO K J.
           GO Z3.
       IZ-TOP.
           ADD 1 TO I.
       SON-2.
           ADD 1 TO SAT J.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  
                          "/" LINE SAT POSITION 3  LOW
                    Z-S-AY(J) LINE SAT POSITION 4  
                          "/" LINE SAT POSITION 6  LOW
                   Z-O-YIL(J) LINE SAT POSITION 7  
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12 
                   Z-GIREN(J) LINE SAT POSITION 49 
                   Z-CIKAN(J) LINE SAT POSITION 65.
       GORUN.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
                          "/" LINE SAT POSITION 3  LOW
                    Z-S-AY(J) LINE SAT POSITION 4
                          "/" LINE SAT POSITION 6  LOW
                   Z-O-YIL(J) LINE SAT POSITION 7
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12
                   Z-GIREN(J) LINE SAT POSITION 49
                   Z-CIKAN(J) LINE SAT POSITION 65.
       SOZ-YAZ.
      *    CALL "SOZLE.COB" USING ISME33 SOZLES-NO ISME-CINS.
      *    CANCEL "SOZLE.COB".
      *    PERFORM AL2 THRU AL3.
      *    GO SOZ-OKU.
       YAZICI.
           DISPLAY SPACES LINE 25 ERASE EOS
             "  Dar(A4) Kaßçt Kullançnçz.. " LINE 25 POSITION 1 
              reverse
            " PRiNTER HAZIRSA <ENTER> 'A DOKUN, <Esc> Vazgeá"
             LINE 25 POSITION 30 BLINK.
           ACCEPT CEVAP LINE 25 POSITION 76 PROMPT ON EXCEPTION SW
                  GO H1.
      *     MOVE S-KART-NO1 TO S-KART-NO Y-STOK-NO.
       HB1.
      *    OPEN INPUT S-KART.
      *HB2.
      *    READ S-KART RECORD KEY S-KART-NO INVALID KEY GO HATA-S.
      *    MOVE S-KART-NO    TO Z-KIMLIK
           MOVE STOK-AD   TO Z-ADI  
      *     MOVE S-SOY   TO Z-SOY
      *    CLOSE S-KART.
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
           MOVE 1 TO S-SAYAC.
      *    MOVE C-SOZLES-NO1 TO C-SOZLES-NO.
           MOVE S-KART-NO1 TO Y-STOK-NO.
           OPEN INPUT STOK.
       STAR1.
           START STOK KEY NOT LESS THAN STOK-NO INVALID KEY GO HATA-H.
       OKU1.
           READ STOK NEXT AT END GO BITTI.
           IF Y-STOK-NO = S-KART-NO1 NEXT SENTENCE ELSE
               GO OKU1.
       EK1.
      *    IF C-SOZLES-NO = SPACES GO OKU1.
      *    PERFORM ISME THRU ISME1.
      *    MOVE Y-STOK-NO       TO Z-KIMLIK
      *    MOVE KURUM-SICIL-NO  TO Z-SICIL
      *    MOVE C-SOZLES-NO          TO Z-AIT-YIL
      *    IF SDONEM-NO = "Y" MOVE "Yçl."  TO Z-CESIT.
      *    IF SDONEM-NO = "M" MOVE "Mzr."  TO Z-CESIT.
      *    IF SDONEM-NO = " " MOVE "    "  TO Z-CESIT.
       
      *    MOVE SDONEM-NO        TO Z-DONEM.
           MOVE S-GUN           TO Z-O-GUN1.
           MOVE S-AY            TO Z-S-AY1.
           MOVE S-YIL           TO Z-O-YIL1.
      *    MOVE O-NO            TO Z-O-NO1.
           MOVE CIKAN TO Z-CIKAN(I).        

           MOVE CIKAN    TO Z-CIKAN1.
           MOVE S-ACIKLAMA      TO Z-C-ACIKLAMA1

           WRITE DOKUM FROM SATIR13.        WRITE DOKUM FROM SAT9.
           ADD 2 TO SAT.
           IF SAT > 60           MOVE 0 TO SAT
              WRITE DOKUM FROM SATIR15         WRITE DOKUM FROM BOS         
              WRITE DOKUM FROM BOS             WRITE DOKUM FROM BOS 
              PERFORM T-OKU1.
           GO OKU1.
       BITTI.
           WRITE DOKUM FROM SATIR15
           DISPLAY " " LINE 25 ERASE EOS
             "* * *  DOKUM BiTTi ENTER 'E DOKUNUN  * * *"
             LINE 25 POSITION 16 BLINK.
           CLOSE STOK PRIN.
           ACCEPT CEV LINE 25 POSITION 62 PROMPT.
           GO Z3.

      *
      *                 SIRA NO SIRALAMA
      *

       SIRA-NO.
      *    IF NEY = 4 AND STOK-AD  = SPACES MOVE "A" TO STOK-AD.
      *    MOVE SPACES TO STOK-AD .
           MOVE S-KART-NO1 TO HESAP-NO
           DISPLAY " " LINE 25 ERASE EOS.
           MOVE 2 TO SAT51.
           INITIALIZE ASAYI DIZ-AD-SOY DIZ-AD-SOY1 S  DIZ-AD-SOY.
           MOVE COLOR-NAME(7) TO  FOREGROUND-COLOR.
           DISPLAY 
             "   B.Kod         Boya Ad                           "
               LINE 2 POSITION 30 REVERSE LOW CONTROL CONTROL-VALUE.
           OPEN INPUT HES-NO.
           IF NEY = 4   MOVE 1 TO K N         MOVE STOK-AD TO ADI
             PERFORM BUYUK 12 TIMES  DISPLAY ADI LINE 1 POSITION 14 LOW
             MOVE ADI TO STOK-AD     MOVE 2 TO SAT      MOVE 0 TO S
             MOVE COLOR-NAME(7) TO FOREGROUND-COLOR
             START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
             GO HATA.

           IF SW = 9  MOVE 1 TO N K
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
                GO HATA.
           START HES-NO KEY NOT LESS THAN HESAP-NO INVALID KEY  GO HATA.
       SS-OKU.
           READ  HES-NO NEXT AT END  MOVE 0 TO S  CLOSE HES-NO  GO SON.
           IF NEY = 4 MOVE HESAP-ADI TO ADI-K
            IF AAA(1) NOT = KARSILAS(1) MOVE 0 TO S CLOSE HES-NO GO SON.
           ADD 1 TO S.
           IF S > 1500  CLOSE HES-NO  GO SON.
      *    DISPLAY STOK-AD LINE 22 POSITION 1 REVERSE
      *    DISPLAY NEY     LINE 23 POSITION 1 REVERSE
      *    ACCEPT S LINE 24 UPDATE.
           MOVE HESAP-NO  TO SAYI1(S).
           MOVE H-FIYAT   TO FIYAT(S).
           MOVE HESAP-ADI TO DIZ-AD(S).
      *    MOVE C-CINSI    TO D-CINS(S).
           GO SS-OKU.
       SON.
           ADD 1 TO SAT51 S.
           IF SAYI1(S) = SPACES DISPLAY SPACES SIZE 38
                             LINE SAT51 POSITION 40.
           DISPLAY "≤      " LINE SAT51 POSITION 30 
                    SAYI1(S) LINE SAT51 POSITION 32
                    FIYAT(S) LINE SAT51 POSITION 70 
                        "  " LINE SAT51 POSITION 45
                   DIZ-AD(S) LINE SAT51 POSITION 47.
        SIRA.
           IF SAT51 > 23
            DISPLAY "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá       "
             LINE 25 POSITION 30 REVERSE low  MOVE 3 TO SAT51  GO AKTAR.
           IF SAYI1(S) = SPACES   ADD 1 TO SAT51
            DISPLAY
              "≤                                                  "
                 LINE SAT51 POSITION 30    ADD 1 TO SAT51
            DISPLAY 
               "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
             LINE SAT51 POSITION 30 REVERSE   low  MOVE 3 TO SAT51
              GO AKTAR.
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
           COMPUTE N1 = N + 2.
      
           COMPUTE SAYFA3 = ( S - 1 ) / 22 + 1.
           MOVE SAYFA3 TO Z-SAYFA3      MOVE S TO Z-S.
      *    DISPLAY Z-SAYFA3 LINE 2 POSITION 71 REVERSE .
      *    DISPLAY Z-S LINE 2 POSITION 77 REVERSE .
           DISPLAY SW LINE 25 POSITION 27 REVERSE .
      
       DUR.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE 0 TO SW.
           ACCEPT SAYI1(S) LINE N1 POSITION 32 UPDATE CONVERT REVERSE
                  LOW NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE SAYI1(S) TO S-KART-NO
                  DISPLAY SAYI1(S) LINE N1 POSITION 32        GO AAA.
           MOVE SAYI1(S) TO S-KART-NO S-KART-NO1.
           PERFORM SAG-TARAF.
           MOVE "RED" TO FOREGROUND-COLOR.
      *     DISPLAY DIZ-AD(S) LINE 2 POSITION 14 CONTROL CONTROL-VALUE.
           GO S-KART-OKU.
       AAA.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
      *    IF SW = 27 PERFORM SAG-TARAF MOVE 0 TO SW GO H1.
           IF SW = 27 OR SW = 0 PERFORM SAG-TARAF MOVE 100 TO SW
              GO BASLA.
           IF SW = 13 AND SAYI1(S) = SPACES   PERFORM SAG-TARAF
              MOVE 0 TO SW  GO BASLA.
           IF SW = 13  MOVE 0 TO SW
              MOVE S-KART-NO TO S-KART-NO1 Z-SIRA-NO   GO S-KART-OKU.
           IF SW = 67  GO YUK-PEC.
           IF SW = 68  GO AS-PEC.
           IF SW = 53 AND N1 = 24  MOVE 2 TO SAT51
              SUBTRACT 21 FROM S   PERFORM SON 22 TIMES       GO ZZ3.
           IF SW = 53 AND SAYI1(S) = SPACES   GO ZZ3.
           IF SW = 52 AND N1 = 3 AND S NOT = 1  MOVE 2 TO SAT51
              SUBTRACT 1 FROM S GIVING T        MOVE T TO S
              PERFORM YUK 22 TIMES     MOVE T TO S          GO ZZ3.
           IF SW = 52  GO YUKARI.
           IF SW = 53  GO ASAGI.
       YUK-PEC.
           IF S < 23        MOVE 2 TO SAT51 N    MOVE 1 TO T S
              PERFORM YUK 22 TIMES  MOVE T TO S  MOVE 1 TO N    GO ZZ3.
           MOVE 2 TO SAT51 N
           SUBTRACT 22 FROM S GIVING T       MOVE T TO S
           PERFORM YUK 22 TIMES 
           MOVE T TO S  MOVE 1 TO N          GO ZZ3.
       AS-PEC.
           MOVE 2 TO SAT51.       MOVE S TO T      MOVE S-SON TO S 
           PERFORM YUK 22 TIMES   ADD 22 TO T
           MOVE 0 TO SW. MOVE T TO S          GO ZZ3.
       ASAGI.
           IF N > SON-1   MOVE SON TO N    ELSE    ADD 1 TO N S.
           GO ZZ3.
       YUKARI.
           IF N < 2       MOVE 1 TO N    ELSE    SUBTRACT 1 FROM N S.
           GO ZZ3.
      *YUK.
      *    ADD 1 TO SAT51 .
      *    IF SAYI1(S) = 0 DISPLAY SPACES SIZE 38 LINE SAT51 POSITION 40.
      *    DISPLAY
      **     "≤      " LINE SAT51 POSITION 40 LOW
      *     FIYAT(S) LINE SAT51 POSITION 60 LOW
      *      DIZ-AD(S) LINE SAT51 POSITION 47 LOW.
      *    ADD 1 TO S.
      *    MOVE S TO S-SON.

      *YUKARI.
      *    MOVE J TO J2.
      *    ADD 22 TO J2
      *    IF SAYI1(J2) = 0 GO 12.
       YUK.
           ADD 1 TO SAT51 .
           IF SAYI1(S) = SPACES 
               DISPLAY SPACES SIZE 38 LINE SAT51 POSITION 40.
           DISPLAY
             "≤      " LINE SAT51 POSITION 30 
              SAYI1(S) LINE SAT51 POSITION 32 
              FIYAT(S) LINE SAT51 POSITION 70 
             DIZ-AD(S) LINE SAT51 POSITION 47.
           ADD 1 TO S.
           MOVE S TO S-SON.
*****************
       SAG-TARAF.
           DISPLAY
            "                                                    "
                   LINE 2 POSITION 30
      *     DISPLAY
      *     "                                                     "
      *            LINE 3 POSITION 30
      *    DISPLAY
      *       "                                                   "
      *            LINE 4 POSITION 30
           DISPLAY
              "                                                   "
                   LINE 5 POSITION 30.
           PERFORM AL1 THRU AL3.
           MOVE 1 TO SAYFA1 Z-SAYFA1.
           MOVE BAS-SATIR TO SAT33.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           PERFORM TEMIZ SATIR-SAYISI TIMES.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
       TEMIZ.
           ADD 1 TO SAT33.
           DISPLAY
             "                                                   "
                 LINE SAT33 POSITION 30 CONTROL CONTROL-VALUE.
       SAG-TEMIZ.
           PERFORM S-TEMIZ 16 TIMES.

       S-TEMIZ.    
           ADD 1 TO SAT33.
           DISPLAY "               " LINE SAT33 POSITION 66.

       SON-KOD.
           OPEN INPUT S-KART.
           MOVE SPACES TO S-KART-NO
           START S-KART KEY NOT LESS THAN S-KART-NO INVALID KEY
              GO SON-KOD2.
       SON-OKU.
           READ S-KART NEXT AT END GO SON-KOD2.
           GO SON-OKU.
       SON-KOD2.
           MOVE S-KART-NO TO S-KART-NO1
      *     ADD 1 TO  S-KART-NO1
           CLOSE S-KART.           

       H5.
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
      *
      *           SON KAYDI    S i L M E
      *
      *
      *       K A Y I T    S i L M E
      *
       SILME.
           MOVE 0 TO YO SW.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
            "        <S> Satçr Silme,   <ENTER> Vazgeáme     < >   "
               LINE 25 POSITION 26 BLINK LOW CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 75 PROMPT ON EXCEPTION YO GO AAA.
           IF CEV = "S" OR "s"  NEXT SENTENCE  ELSE  GO Z3.

           OPEN I-O STOK.             MOVE J TO JJ
           MOVE S-KART-NO1 TO Y-STOK-NO    MOVE SAYAC1(J) TO S-SAYAC.
           READ STOK RECORD KEY STOK-NO INVALID KEY  CLOSE STOK
                GO S-KAY2.
       SILX.
      *     ACCEPT S-SAYAC LINE 23 UPDATE REVERSE
           DELETE STOK INVALID KEY  GO KAY6.
      *    ADD 1 TO JJ         MOVE SAYAC1(JJ) TO S-SAYAC.
      *    GO SILX.
       KAY6.
           CLOSE STOK.
      *    PERFORM AC THRU ACIL2.     GO SONLAMA.
           INITIALIZE DIZI2 DIZI KK SODEME-TARIH  STOK-NO

           OPEN I-O STOK.
           START STOK KEY NOT LESS THAN SODEME-TARIH INVALID KEY
                 GO S-KAY2.
       S-KAY.
           READ STOK NEXT AT END  CLOSE STOK GO  S-KAY2.
           IF Y-STOK-NO = S-KART-NO1   NEXT SENTENCE  ELSE GO S-KAY.
      *    ACCEPT S-SAYAC LINE 24 UPDATE REVERSE
           DELETE STOK INVALID KEY  GO S-KAY.
           IF S-SAYAC < 10000     ADD 1 TO KK    MOVE KK TO S-SAYAC.
           WRITE STOK-KAYIT.
      *          INVALID KEY REWRITE CARI-KAYIT.
           GO S-KAY.

       S-KAY2.
           CLOSE STOK.
      *    DISPLAY SON-SAYAC LINE 14 POSITION 1 REVERSE 
      *    ACCEPT  SAYAC LINE 15 POSITION 1 REVERSE UPDATE NO BEEP
           GO ACIL.

       HS.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            " SiLME DURUMUNDASINIZ    ... SON KAYIT SiLiNiR ..! "       
           LINE 22 POSITION 15.
       HSA.
           ACCEPT S-KART-NO1 LINE 1 POSITION 14 ON EXCEPTION SW
               GO H1.
       HS1.
           IF S-KART-NO1 = SPACES GO HS3.
           DISPLAY S-KART-NO1 LINE 5 POSITION 28.
           MOVE S-KART-NO1 TO S-KART-NO Y-STOK-NO.
           OPEN INPUT S-KART.
       HS2.
           READ S-KART RECORD KEY S-KART-NO INVALID KEY PERFORM HATA-S
                GO HS.
           DISPLAY STOK-AD LINE 2 POSITION 24.
           DISPLAY TIC-UNVAN LINE 2 POSITION 34.
           GO HS5.
       HS3.
           ACCEPT AD-SOY2 LINE 2 POSITION 14 ON EXCEPTION SW  GO HS.
           IF AD-SOY2 = "                      " GO HS.
      *    MOVE AD-SOY2 TO AD-SOY.
           OPEN INPUT S-KART.
           START S-KART KEY EQUAL STOK-AD INVALID KEY
             DISPLAY "KAYIT BULUNAMADI       RETURN BASINIZ ...."
           LINE 22 POSITION 20 CLOSE S-KART
            ACCEPT CEV LINE 22 POSITION 60 GO HS.
       HS4.
           READ S-KART NEXT AT END PERFORM HATA-S1 GO HS.
      *    IF AD-SOY2 NOT = AD-SOY GO HS4.
           DISPLAY S-KART-NO LINE 5 POSITION 27.
       HS5.
           CLOSE S-KART.
           MOVE 0 TO S-SAYAC.
           OPEN I-O STOK.
           IF S-SAYAC = 0 MOVE 1 TO S-SAYAC GO HS8.
       HS8.
           READ STOK RECORD KEY STOK-NO INVALID KEY
            SUBTRACT 1 FROM S-SAYAC GO HS9.
           ADD 1 TO S-SAYAC.
           GO HS8.
       HS9.
           IF S-SAYAC = 0 PERFORM HATA-A GO HS.
      *    PERFORM HD91.
       HS24.
           DISPLAY
            ": Bilgiyi                   :" LINE 22 POSITION 51
            ": Silecekmisiniz (E/H) ?  E :" LINE 23 POSITION 51
            ":...........................:" LINE 24 POSITION 51.
           ACCEPT CEV LINE 23 POSITION 77 ON EXCEPTION YO
             PERFORM HS GO H1.
           IF CEV = "h" OR CEV = "H" CLOSE STOK
            DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            "* *  KAYIT SiLiNMEDi  * *  BAûKA KAYIT VARSA (E) GiR * *"
            LINE 22 POSITION 15 GO HS25.
           IF SW = 13 OR CEV = "E" OR CEV = "e" GO HS241.
           GO HS24.
       HS241.
           DELETE STOK INVALID KEY PERFORM HATA-A
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            " KAYIT BULUNUP SiLiNEMEDi  **  BAûKA KAYIT VARSA (E/e) GiR"       
            LINE 22 POSITION 15 GO HS25.
       DDD.
           CLOSE STOK.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            "* *  KAYIT SiLiNDi  * *  BASKA KAYIT VARSA (E/e) GiR * *"
            LINE 22 POSITION 15.
       HS25.
           ACCEPT CEV LINE 22 POSITION 70 NO BEEP.
           IF CEV = "E" OR CEV = "e"  GO HS.
            GO H1.

       KAYIT-S.
           DISPLAY " " LINE 25 ERASE EOS
              " <ENTER>_ Bilgi Kayçt , <Esc>_ Vazgeáme < > "
                    LINE 25 POSITION 15 REVERSE low. 
           ACCEPT CEVAP LINE 25 POSITION 56 LOW
                  PROMPT UPDATE ON EXCEPTION SW GO H1.
           DISPLAY " " LINE 25 ERASE EOS.
           OPEN I-O S-KART.
           MOVE S-KART-NO1 TO S-KART-NO.
           WRITE S-KART-KAYIT INVALID KEY REWRITE S-KART-KAYIT.
           CLOSE S-KART.
           GO ATA1.
       HATA.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           IF HA = "9(" DISPLAY "YAPISAL BOZUKLUK VAR"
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
           CLOSE STOK.
       HATA-S.
           PERFORM HATA.
           IF HA = "23" DISPLAY "SICIL DOSYASINDA KAYIT BULUNAMADI"
            LINE 22 POSITION 10.
           DISPLAY "ENTER' A DOKUNUN " LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE S-KART.
       HATA-S1.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            "SICIL DOSYASINDA KAYIT BULUNAMADI" LINE 22 POSITION 10
            "RETURN' E BASINIZ"  LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE S-KART.
       BUYUK.
           IF AAA(K) = "a" MOVE "A" TO AAA(K).
           IF AAA(K) = "b" MOVE "B" TO AAA(K).
           IF AAA(K) = "c" MOVE "C" TO AAA(K).
           IF AAA(K) = "á" MOVE "Ä" TO AAA(K).
           IF AAA(K) = "d" MOVE "D" TO AAA(K).
           IF AAA(K) = "e" MOVE "E" TO AAA(K).
           IF AAA(K) = "f" MOVE "F" TO AAA(K).
           IF AAA(K) = "g" MOVE "G" TO AAA(K).
           IF AAA(K) = "ß" MOVE "¶" TO AAA(K).
           IF AAA(K) = "h" MOVE "H" TO AAA(K).
           IF AAA(K) = "i" MOVE "ò" TO AAA(K).
           IF AAA(K) = "ç" MOVE "I" TO AAA(K).
           IF AAA(K) = "j" MOVE "J" TO AAA(K).
           IF AAA(K) = "k" MOVE "K" TO AAA(K).
           IF AAA(K) = "l" MOVE "L" TO AAA(K).
           IF AAA(K) = "m" MOVE "M" TO AAA(K).
           IF AAA(K) = "n" MOVE "N" TO AAA(K).
           IF AAA(K) = "o" MOVE "O" TO AAA(K).
           IF AAA(K) = "î" MOVE "ô" TO AAA(K).
           IF AAA(K) = "p" MOVE "P" TO AAA(K).
           IF AAA(K) = "r" MOVE "R" TO AAA(K).
           IF AAA(K) = "s" MOVE "S" TO AAA(K).
           IF AAA(K) = "ü" MOVE "û" TO AAA(K).
           IF AAA(K) = "t" MOVE "T" TO AAA(K).
           IF AAA(K) = "u" MOVE "U" TO AAA(K).
           IF AAA(K) = "Å" MOVE "ö" TO AAA(K).
           IF AAA(K) = "v" MOVE "V" TO AAA(K).
           IF AAA(K) = "y" MOVE "Y" TO AAA(K).
           IF AAA(K) = "z" MOVE "Z" TO AAA(K).
           IF AAA(K) = "x" MOVE "X" TO AAA(K).
           ADD 1 TO K.
       GOREV.
      *     IF GOREV-KODZ = 27 MOVE "              " TO GOREVI.
       HESAP.
           ADD 1 TO Z.
           ADD D-CIKAN(Z)  TO T-CIKAN.    ADD D-GIREN(Z) TO T-GIRIS.
       HESAP2.
           ADD 1 TO Z.     ADD D-GIREN(Z) TO T-GIRIS.
       SON22.
           ADD 1 TO SAT.
      *    IF D-O-YIL(J) = 0 OR J > 200
      *       DISPLAY SPACES SIZE 38 LINE SAT POSITION 40 GO AK.
      *    MOVE SAYI1(J) TO DEG1(J)
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  
      *              CONTROL CONTROL-VALUE
                          "/" LINE SAT POSITION 3  LOW
                    Z-S-AY(J) LINE SAT POSITION 4  
                          "/" LINE SAT POSITION 6  LOW
                   Z-O-YIL(J) LINE SAT POSITION 7  
                D-ACIKLAMA(J) LINE SAT POSITION 12 
                    SAYAC1(J) LINE SAT POSITION 43 LOW
                   Z-GIREN(J) LINE SAT POSITION 49 
                   Z-CIKAN(J) LINE SAT POSITION 65.
           ADD 1 TO J.   MOVE J TO S-SON.
       A-TEMIZ.
           DISPLAY
            "               " LINE 8  POSITION 66
            "               " LINE 9  POSITION 66
            "               " LINE 10 POSITION 66
            "               " LINE 11 POSITION 66
            "               " LINE 12 POSITION 66
            "               " LINE 13 POSITION 66
            "               " LINE 14 POSITION 66
            "               " LINE 15 POSITION 66
            "               " LINE 16 POSITION 66
            "               " LINE 17 POSITION 66
            "               " LINE 18 POSITION 66
            "               " LINE 19 POSITION 66
            "               " LINE 20 POSITION 66
            "               " LINE 21 POSITION 66
            "               " LINE 22 POSITION 66.
       SAYFA.
           IF S = 0   MOVE 1 TO S.
           IF SAYI1(S) = SPACES MOVE 1 TO S.
           DISPLAY " " LINE 4 ERASE EOS
           DISPLAY SAYI1(S) LINE 1 POSITION 14
      *           D-CINS(S) LINE 1 POSITION 64 
                  DIZ-AD(S) LINE 2 POSITION 14
           MOVE SAYI1(S) TO S-KART-NO1 S-KART-NO Y-STOK-NO.
      *    PERFORM S-KART-OKU1 THRU S-OKU4
           PERFORM ACIL THRU AK.
       S-KART-OKU1.
           OPEN INPUT S-KART.
           READ S-KART RECORD KEY S-KART-NO INVALID KEY CLOSE S-KART
                MOVE SPACES TO HESAP-ADI
           DISPLAY "                        "
                 LINE 2 POSITION 14 CONTROL CONTROL-VALUE
      *            "                        " LINE 3 POSITION 14
      *            "                        " LINE 4 POSITION 14
      *            "                        " LINE 5 POSITION 14
                   "          " LINE 1 POSITION 64    GO S-OKU4.
           CLOSE S-KART.
           MOVE S-KART-NO TO Z-SIRA-NO
      *    IF C-CINSI = 1 or C-CINSI = 0
      *                  DISPLAY "MÅüteri" LINE 1 POSITION 66 low.
      *    IF C-CINSI = 2 DISPLAY "Satçcç " LINE 1 POSITION 66 low.
           DISPLAY Z-SIRA-NO LINE 1 POSITION 14 CONTROL CONTROL-VALUE
                   HESAP-ADI LINE 2 POSITION 14.
      *                BIRIM LINE 3 POSITION 14.
      *            TIC-UNVAN LINE 4 POSITION 14
      *                DIGER LINE 5 POSITION 14
      *              C-CINSI LINE 1 POSITION 64.
       S-OKU4.
       P-KALAN.
      *       DISPLAY "                    " LINE 3 POSITION 60
      *    IF KALAN > 0
            DISPLAY Z-KALAN LINE 2 POSITION 63 CONTROL
                CONTROL-VALUE LOW.
      *         ELSE DISPLAY Z-KALAN LINE 3 POSITION 60 CONTROL
      *                 CONTROL-VALUE LOW .
       SIL.
           MOVE 0 TO DIZI DIZI2.

       MENU.
           EXIT PROGRAM.
