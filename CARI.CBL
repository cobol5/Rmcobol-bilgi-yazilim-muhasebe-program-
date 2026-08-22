      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.       CARIX.
      *
      *           Bu Program  Cari Hareket Kartç
      *          Bilgilerini òüler ve iüleme alçr.
      *
       DATE-WRITTEN.       18/2/1993.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   PLEXUS-P75.
       OBJECT-COMPUTER.   PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
      *    $SET IDXFORMAT "4".
           COPY "SICIL1.CBL".
           COPY "ISME1.CBL".
           COPY "BILGI1.CBL".
           $SET IDXFORMAT "4".
           COPY "CARI1.CBL".
      *    COPY "END1.CBL".
           COPY "BASLIK1.CBL".
           COPY "SOZLES1.CBL".
       COPY "SABIT1.CBL".
           SELECT H-AKTAR ASSIGN TO RANDOM "CARI.txt"
              ORGANIZATION LINE SEQUENTIAL  FILE STATUS HA.
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-CARI.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-ISME.CBL".
       COPY "FD-SOZLE.CBL".
       COPY "FD-SABIT.CBL".
       FD H-AKTAR LABEL RECORD STANDARD DATA RECORD END-KAY.
       1 END-KAY.
         2 ANA1        PIC X(17).
         2 HES-AD      PIC X(54).
         2 BIRIM       PIC X(22).
         2 BORC-B       PIC 9(14).
         2 ALACAK-B     PIC 9(16).
         2 ASINIF       PIC X(23).
       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM PIC X(196).
       WORKING-STORAGE SECTION.
       1 CARI-DAT.
          2              PIC XXXX VALUE "CARI".
          2 T-YIL4       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".
       77 AD-SOY2       PIC X(22).
       77 AD-SOY        PIC X(22).
       77 S-AD2         PIC X(18).
       77 S-SOY2        PIC X(22).
       77 O-SIRA2       PIC X(13).
       77 O-SIRA3       PIC X(13).
       77 BAS-SATIR     PIC 999.
       77 BAS-SATIR1    PIC 999.
       77 T-MIKTAR      PIC 9(12)V99.
       77 T-BORC        PIC 9(12)V99.
       77 TT-BORC       PIC 9(12)V99.
       77 ZT-MIKTAR     PIC ZZZZZZZ,ZZZ,ZZZ.ZZ.
       77 ZT-BORC       PIC ZZZZZ,ZZZ,ZZZ.ZZ.
      *77 ZTT-BORC      PIC ZZZZZ,ZZZ,ZZZ.ZZ.
       77 J4            PIC 999.
       77 K4            PIC 99999.
       77 Z-KALAN       PIC ZZZZZZ,ZZZ,ZZZ.ZZ.
       77 KALAN         PIC S9(13)V99.
       77 Z             PIC 9999.
       77 DUZELT        PIC 9.
       77 K1            PIC 9999.
      *77 I-SAYAC       PIC 9999.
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
         2 KARSILAS    PIC X     OCCURS 15  TIMES.
       1 ADI.
         2 AAA         PIC X     OCCURS 54  TIMES.
       1 ASAYI.
         2 SAYI1       PIC X(13) OCCURS  800 TIMES.
         2 SAYI2       PIC 9(7) OCCURS   800 TIMES.
       1 DIZ-AD-SOY.
         2 DIZ-SOY     PIC X(14) OCCURS   800 TIMES.
         2 D-CINS      PIC 9     OCCURS   800 TIMES.

       1 END-SON.
         2         PIC X(4) VALUE "A001".
         2         PIC X(4) VALUE ".IDX".
       1 DIZ-AD-SOY1.
         2 DIZ-AD      PIC X(35) OCCURS   800 TIMES.
       1 DIZI.
         2 I-TUR          PIC X         OCCURS 250 TIMES.
         2 D-O-GUN        PIC 99        OCCURS 250 TIMES.
         2 D-O-YIL        PIC 9999      OCCURS 250 TIMES.
         2 D-O-AY         PIC 99        OCCURS 250 TIMES.
         2 D-ACIKLAMA     PIC X(40)     OCCURS 250 TIMES.
         2 SAYAC1         PIC 9(5)      OCCURS 250 TIMES.
         2 D-MIKTAR       PIC 9(10)V99  OCCURS 250 TIMES.
         2 CA-CINS1       PIC 9         OCCURS 250 TIMES.
         2 D-BORCLANMA    PIC 9(10)V99  OCCURS 250 TIMES.

       1 DIZI2.
         2 Z-O-GUN        PIC ZZ                  OCCURS 250 TIMES.
         2 Z-O-AY         PIC ZZ                  OCCURS 250 TIMES.
         2 Z-O-YIL        PIC ZZZZ                OCCURS 250 TIMES.
         2 Z-MIKTAR       PIC ZZZZ,ZZZ,ZZZ.ZZ     OCCURS 250 TIMES.
      *  2 Z-ADET         PIC ZZ,ZZZ              OCCURS 100 TIMES.
         2 Z-BORCLANMA    pIC ZZZZZZZ,ZZZ.ZZ      OCCURS 250 TIMES.
         2 Z-FIYAT        pIC ZZZZ,ZZZ,ZZZ.ZZ     OCCURS 250 TIMES.

       77 HATA-PRINT     PIC XX.
       77 K              PIC 9999.
       77 KK             PIC 99999.
       77 T              PIC 9999.
       77 I              PIC 9999.
       77 J              PIC 99999.
       77 JJ             PIC 99999.
       77 J-1            PIC 9999.
       77 S              PIC 9999.
       77 Z-S            PIC ZZZZ.
       77 S-SON          PIC 9999.
       77 ISLETME-NO1    PIC 9(4).
       77 ISME-NO1       PIC 9(4).
       77 CARI-TOPLAM    PIC 9(4).
       77 Z-DEVIR-BORC   PIC ZZZZ,ZZZ,ZZZ.ZZ.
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
       77 SON-SAYAC      PIC 9999.
       77 SON            PIC 9999.
       77 SON-1          PIC 9999.
       77 DON            PIC 9999.
       77 DON-1          PIC 9999.
       77 SONZ           PIC 9999.
       77 SONZ-1         PIC 9999.
       77 DONZ           PIC 9999.
       77 DONZ-1         PIC 9999.
       77 SAT            PIC 999.
       77 SAT11          PIC 999.
       77 SAT4           PIC 999.
       77 SAT51          PIC 999.
       77 SAT33          PIC 999.
       77 HA             PIC XX.
       77 SW             PIC 999.
       77 N              PIC 9999.
       77 N1             PIC 9999.
       77 NEY            PIC 9999.
       77 YO             PIC 99.
       77 CEV            PIC X.
       77 CEVAP          PIC X.
       77 SICIL-NO1      PIC 9999.
       77 Y-SIRA-NO      PIC 9999.
       77 Z-SIRA-NO      PIC X(13).
       77 KID-GOSTERGE2  PIC 9(4).
       77 UCRET2         PIC 9(10)V99.
       77 S-SIRA-NO1     PIC X(13).
       77 KULLAN-CARI    PIC 99.
       77 KALAN-CARI     PIC 99.
       77 S-CARI-SAYAC2  PIC 99.
      *77 AKCIZ2         PIC X(234) VALUE ALL "H:".
       77 KIMLIK-NO1     PIC 9(4).
       1  BOS            PIC X VALUE " ".
       1 Z-ISME     PIC X(15).
       1 Z-SOY      PIC X(12).

       1 SAT1.
         2 PIC X(7)   VALUE " ".
         2 Z-BASLIK1   PIC X(30).
         2 PIC X(16)   VALUE ALL SPACES.
         2 PIC X(8)    VALUE "Sayfa : ".
         2 Z-SAYFA     PIC Z(3).

       1 SAT2.
         2 PIC X(37)  VALUE "          ".
         2 Z-BASLIK2  PIC X(30).
         2 PIC X(11)  VALUE SPACES.

       1 SAT3.
         2 PIC X(18)  VALUE "Cari Hesap Adç :".
         2 Z-ADI      PIC X(50).

       1 SAT5.
         2 PIC X(48) VALUE
          "⁄ƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒ".
         2 PIC X(61) VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒø".

       1 SAT6.
         2 PIC X(48) VALUE
          "≥            ≥                            ≥     ".
         2 PIC X(61) VALUE  "                ≥                    ≥".

       1 SAT7.
         2 PIC X(48) VALUE
          "≥    Tarihi  ≥ Aáçklama                   ≥     ".
         2 PIC X(61) VALUE  "       BORÄ     ≥         ALACAK     ≥".
       1 SAT9.
         2 PIC X(48) VALUE
          "≥            ≥                            ≥     ".
         2 PIC X(61) VALUE  "            ≥                 ≥".
       1 SATIR-A.
         2         Z-BIT-YIL     PIC ZZ.
         2         PIC X(4)      VALUE "|   ".
         2         PIC X(5)      VALUE "  |  ".
         2         PIC X(5)      VALUE "    |".
         2 Z-DONEM       PIC Z(4).
         2               PIC X(3) VALUE " ≥ ".

       77 AL             PIC X(13).
       77 AAAA           PIC 99.
       77 AA             PIC 99.
       77 SATIR-SAYISI   PIC 99999.
       77 SATIR-SAY1     PIC 99999.
       77 SATIR-SAY-1    PIC 99999.
       77 BAKIYE         PIC 9(14)V99.
       77 T-ALACAK       PIC 9(14)V99.
       77 Z-KALAN-CARI  PIC ZZ.
       1 SATIR12.
        2 PIC X(54) VALUE
         "√ƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒ".
        2 PIC X(61) VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¥".

       1 SATIR13.
         2               PIC X(2) VALUE "≥ ".
         2 Z-O-GUN1      PIC ZZ.
         2               PIC X    VALUE  "/".
         2 Z-O-AY1       PIC ZZ.
         2               PIC X    VALUE  "/".
         2 Z-O-YIL1      PIC ZZZZ.
         2               PIC X(3) VALUE  " ≥ ".
         2 Z-C-ACIKLAMA1 PIC X(25).
         2               PIC X(4) VALUE  "  ≥ ".
         2 Z-BORC        PIC ZZZ,ZZZ,ZZZ,ZZZ.ZZ.
         2               PIC X(4) VALUE  "  ≥ ".
         2 Z-ALACAK      PIC ZZZ,ZZZ,ZZZ,ZZZ.ZZ.
         2               PIC X(3) VALUE " ≥ ".

       1 SATIR14.
         2 PIC X(54) VALUE
          "≥                         ≥     ≥      ≥      ≥      ≥".
         2 PIC X(61) VALUE
          "            ≥            ≥             ≥".
       1 SATIR15.
         2 PIC X(54) VALUE
          "¿ƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒ".
         2 PIC X(61) VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒŸ".

       1 TOP-SATIR.
         2               PIC X(12) VALUE "BoráBakiye: ".
         2 Z-BAKIYE      PIC ZZZ,ZZZ,ZZZ,ZZZ.ZZ.
         2               PIC X(10) VALUE " ".
         2               PIC X(4)  VALUE  "  ≥ ".
         2 ZTT-BORC      PIC ZZZ,ZZZ,ZZZ,ZZZ.ZZ.
         2               PIC X(4)  VALUE  "  ≥ ".
         2 ZTT-ALACAK    PIC ZZZ,ZZZ,ZZZ,ZZZ.ZZ.
         2               PIC X(3)  VALUE " ≥".

       1 TARIH.
         2 YIL      PIC 99.
         2 SILES1   PIC X.
         2 AY       PIC 99.
         2 SILES2   PIC X.
         2 GUN      PIC 99.
       77 AL        PIC X(12).
       COPY "RENK.CBL".
       LINKAGE SECTION.
       77 DEMO  PIC 99.
       PROCEDURE DIVISION USING DEMO.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON CARI SICIL PRIN
               SOZLES ISME BILGI BASLIK.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           ACCEPT DATE-1 FROM DATE.
           MOVE T-GUN   TO SOZLES-GUN  BIT-SOZ-GUN
           MOVE 20      TO TX-YIL1.    MOVE T1-YIL  TO TX-YIL2.
      *    IF T-AY = 12 ADD 1 TO TX-YIL2 MOVE 0 TO T-AY.
           MOVE 21 TO SATIR-SAYISI SON.
           COMPUTE SATIR-SAY1 = SATIR-SAYISI + 1
           COMPUTE SATIR-SAY-1 = SATIR-SAYISI - 1
           MOVE 1 TO C-CINSI.
           MOVE T-AY    TO SOZLES-AY   BIT-SOZ-AY
           MOVE T-YIL   TO SOZLES-YIL  BIT-SOZ-YIL T-YIL4
           MOVE 3 TO BAS-SATIR.    COMPUTE BAS-SATIR1 =  BAS-SATIR + 1.
           COMPUTE BIT-SOZ-YIL = SOZLES-YIL + 1.

           OPEN INPUT AMIR.
      *     PERFORM DOSYA-KONTROL.
       SO-2.
           MOVE 1 TO AMIR-KEY.
           READ AMIR RECORD KEY AMIR-KEY.
           CLOSE AMIR.

       H2.
           OPEN INPUT BASLIK.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\FMUHASE>BAKIM CBIL.LBR YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           READ BASLIK NEXT AT END GO AL.
       AL.
           CLOSE BASLIK.

       BIL.
           OPEN INPUT BILGI.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\FMUHASE>BAKIM BILGI.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           IF HA = "35" GO BIL2.
           READ BILGI NEXT AT END GO BIL2.
       BIL2.
           CLOSE BILGI.
           IF CAL-YIL = 0   MOVE T-YIL TO CAL-YIL.

           MOVE CAL-AY  TO SOZLES-AY   BIT-SOZ-AY
           MOVE CAL-YIL TO SOZLES-YIL  BIT-SOZ-YIL T-YIL4
           COMPUTE BIT-SOZ-YIL = SOZLES-YIL + 1.

           PERFORM SIRA-NO THRU SON.

           OPEN INPUT CARI.
           IF HA = "35"  CLOSE CARI   OPEN OUTPUT CARI
                         CLOSE CARI   OPEN I-O    CARI.
      *    IF HA = "35" DISPLAY
      *     " Cari Hesap Tançtçmç Yapçnçz. " LINE 15 POSITION 15 REVERSE
      *     " Cari Hesap Tançtçmç Yapçnçz. " LINE 17 POSITION 15 REVERSE
      *     CLOSE CARI   ACCEPT Cev LINE 25        GO MENU.
           IF HA = "9(" DISPLAY "  DOSYA BOZUK BAKIM YAPINIZ.  "
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY " C:\FMUHASE>BAKIM CARI.DAT YAZIN ve Enter. "
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           MOVE 1 TO I-SAYAC.
       ALL1.
           CLOSE CARI.

           MOVE BASLIK1 TO Z-BASLIK1.      MOVE BASLIK2 TO Z-BASLIK2.
           INITIALIZE S-SIRA-NO1 ADI S.
       ZEMIN.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.
       AL1.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY 
             BASLIK3 LINE 1 POSITION 25  CONTROL CONTROL-VALUE
               "CariKod:                                  "
                   LINE 1 POSITION 1 CONTROL CONTROL-VALUE
            "Cari Ad:            " LINE 2 POSITION 1
                   CONTROL CONTROL-VALUE
             "BakiyeAlacak:               " LINE 1 POSITION 48
             " Bakiye Borá:               " LINE 2 POSITION 48.
       AL3.
           MOVE COLOR-NAME (3) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
           "  Tarih   ≥   Aáçklama                           ≥ò≥    Borá  
      -"     ≥     Alacak   " LINE 3 POSITION 1 CONTROL CONTROL-VALUE
           REVERSE MOVE 1 TO SAYFA1 Z-SAYFA1 SW.
       BASLA.
           IF SW = 27 GO MENU.
           IF SW = 68  ADD 1 TO S MOVE 0 TO SW        PERFORM SAYFA.
           IF SW = 67  SUBTRACT 1 FROM S MOVE 0 TO SW PERFORM SAYFA.
           IF SW = 8   MOVE S-SIRA-NO1 TO S-soy      GO SIRA-NO.
           IF SW = 9   MOVE S-SIRA-NO1 TO S-AD       GO SIRA-NO.
           IF SW = 10  MOVE S-SIRA-NO1 TO S-SIRA-NO
            MOVE 1 TO K  MOVE S-SIRA-NO TO ADI  PERFORM BUYUK 14 TIMES
            DISPLAY ADI LINE 2 POSITION 14
            MOVE ADI TO S-SIRA-NO  GO SIRA-NO.
           IF SW = 52 MOVE 0 TO SW      GO MENU.
           IF SW = 15 MOVE 0 TO SW      GO AKTA.
           IF SW = 53 GO SICIL-OKU.
       H1.
           INITIALIZE DIZI DIZI2.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (4) TO BACKGROUND-COLOR.
           IF SW = 8 MOVE S-AD TO S-soy GO SIRA-NO.
           IF SW = 9 MOVE 1 TO S        GO SIRA-NO.
           DISPLAY " " LINE 25 ERASE EOS CONTROL CONTROL-VALUE
             SPACE SIZE 79 LINE 25 POSITION 1
             "<PageDown> SonrakiKayçt, <PageUp> ônceki " LINE 25
               POSITION 1
            "<F8> Soy Sçralç, <F9> Ad Sçralç Liste <F10> Liste "
              LINE 24 POSITION 1.
           ACCEPT S-SIRA-NO1 LINE 1 POSITION 9 PROMPT UPDATE REVERSE LOW
              CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION SW  GO BASLA.
           IF DEMO = 0 GO SICIL-OKU.
           IF DEMO = 1 AND S-SIRA-NO1 = "1            " OR
              "2            " OR "3            "
              NEXT SENTENCE  ELSE  GO H1.
       SICIL-OKU.
           DISPLAY " " LINE 4 ERASE EOS
           IF S-SIRA-NO1 = SPACES  GO S6.
           MOVE S-SIRA-NO1 TO S-SIRA-NO SICIL-NO
           OPEN INPUT SICIL.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ."
                   LINE 22 POSITION 8 REVERSE BLINK
            "C:\FMUHASE>BAKIM SICIL.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           IF HA = "35"  GO S6.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY  CLOSE SICIL
            INITIALIZE S-AD S-SOY TEL TIC-UNVAN DIGER C-CINSI S-SOY
      *      MOVE O-SIRA2 TO S-SIRA-NO
            DISPLAY  S-AD LINE 2 POSITION 9  CONTROL CONTROL-VALUE
      *             S-SOY LINE 2 POSITION 27
             "          " LINE 1 POSITION 66  GO S6.
           CLOSE SICIL.
           MOVE S-SIRA-NO TO Y-CARI-NO O-SIRA3
           MOVE S-SIRA-NO TO Z-SIRA-NO
      *    IF C-CINSI = 1 or 0
      *       DISPLAY "MÅüteri" LINE 1 POSITION 66 LOW.
      *    IF C-CINSI = 2 DISPLAY "Satçcç " LINE 1 POSITION 66 LOW.
      *    IF C-CINSI = 3 DISPLAY "Banka  " LINE 1 POSITION 66 LOW.
      *    IF C-CINSI = 4 DISPLAY "Depo   " LINE 1 POSITION 66 LOW.
           DISPLAY Z-SIRA-NO LINE 1 POSITION 9 CONTROL CONTROL-VALUE
               S-AD LINE 2 POSITION 9. 
      *   S-SOY LINE 2 POSITION 27.
       S-OKU.
       S5.
           IF SW = 3  MOVE 1 TO DUZELT  GO S6.
           GO BAS.
       S6.
           IF SW = 9  MOVE 5 TO NEY  MOVE 0 TO SW  GO SIRA-NO.
           IF S-SIRA-NO1 = SPACES  MOVE SPACES TO S-AD S-SOY.
           DISPLAY " " LINE 25 ERASE EOS
            "<F8> Soy Sçralç, <F9> òsim Sçralç Liste(òlk Harfi Belirt)."
                  LINE 25 POSITION 1 REVERSE LOW.
           ACCEPT S-AD LINE 2 POSITION 9 PROMPT UPDATE NO BEEP
                  REVERSE LOW ON EXCEPTION SW  GO H1.
           MOVE 1 TO K.       MOVE S-AD TO ADI.
           PERFORM BUYUK 50 TIMES.
           DISPLAY ADI LINE 2 POSITION 9.
           MOVE ADI TO S-AD S-AD2.
      *S7.
      *    DISPLAY " " LINE 24 ERASE EOS
      *      "   Cari Soyad veya Cari Ad Devamçnç yazçnçz.  "
      *            LINE 25 POSITION 1 REVERSE LOW.
      *    ACCEPT S-SOY LINE 2 POSITION 27 PROMPT UPDATE NO BEEP REVERSE
      **    LOW ON EXCEPTION SW   DISPLAY SPACES SIZE 79 LINE 24  GO S6.
      *    IF S-SOY = "           " GO S6.
      *    MOVE S-SOY TO S-SOY2
           IF S-SIRA-NO1 NOT = SPACES  GO KAYI.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-ADSOY INVALID KEY   CLOSE SICIL
                 MOVE S-SIRA-NO1 TO S-SIRA-NO GO BASLA.
           MOVE S-SIRA-NO TO S-SIRA-NO1 Y-CARI-NO O-SIRA3
           IF S-SIRA-NO1 = SPACES  GO BASLA.
           DISPLAY S-SIRA-NO LINE 1 POSITION 9.
           CLOSE SICIL.
           DISPLAY Z-SIRA-NO LINE 1 POSITION 9 CONTROL CONTROL-VALUE
                        S-AD LINE 2 POSITION 9
      *                S-SOY LINE 2 POSITION 25
            GO H8.
       KAYI.
           DISPLAY SPACE LINE 23 ERASE EOS
            "  KAYIT YAPILIYOR  !!.. " LINE 23 POSITION 21 REVERSE beep.
       O-SICIL.
      *    OPEN INPUT SICIL.
      *    INITIALIZE S-SIRA-NO
      *    START SICIL KEY NOT LESS THAN S-SIRA-NO  INVALID KEY  GO O-S.
       O-SICIL1.
      *    READ SICIL NEXT AT END  GO O-S.
      *    GO O-SICIL1.
       O-S.
           CLOSE SICIL.
      *    ADD 1 TO O-SIRA      MOVE O-SIRA TO O-SIRA2.
      *    INITIALIZE SICIL-KAYIT.
       O-S2.

       AC2.
           OPEN I-O SICIL.           MOVE S-SIRA-NO1 TO S-SIRA-NO
           MOVE S-SOY2 TO S-SOY      MOVE S-AD2 TO S-AD
           REWRITE SICIL-KAYIT INVALID  WRITE SICIL-KAYIT.
           CLOSE SICIL.
************
       H8.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           IF SW = 27  MOVE 0 TO SW  GO S6.
           IF SW = 53  MOVE 0 TO SW  GO H88.
           IF SW = 52  MOVE 0 TO SW  GO S6.
           DISPLAY " " LINE 23 ERASE EOS
      *    ACCEPT TEL LINE 3 POSITION 9 NO BEEP PROMPT CONTROL
      *     CONTROL-VALUE UPDATE ON EXCEPTION SW  MOVE 1 TO AAAA  GO H8.
           IF DEMO = 0  GO H88.
           IF DEMO = 1 AND S-SIRA-NO1 =  "1            " OR
            "2            " OR "3            " NEXT SENTENCE ELSE GO H1.
       H88.
           IF SW = 27   MOVE 0 TO SW  GO BASLA.
           IF SW = 53   MOVE 0 TO SW  GO H9.
           IF SW = 52   MOVE 0 TO SW  GO H8.
           DISPLAY " "  LINE 23 ERASE EOS.
      *    ACCEPT TIC-UNVAN LINE 4 POSITION 9 NO BEEP PROMPT
      *           UPDATE ON EXCEPTION SW  MOVE 1 TO AAAA  GO H88.
       H9.
           IF SW = 27  MOVE 0 TO SW  GO BASLA.
           IF SW = 53  MOVE 0 TO SW  GO H81.
           IF SW = 52  MOVE 0 TO SW  GO H88.
           DISPLAY " " LINE 23 ERASE EOS.
      *    ACCEPT DIGER   LINE 5 POSITION 9 NO BEEP PROMPT
      *           UPDATE ON EXCEPTION SW  MOVE 1 TO AAAA  GO H9.
       ATA1.
           MOVE 1 TO I-SAYAC J SON-SAYAC.   MOVE 0 TO T-SAT CARI-TOPLAM.
           MOVE BAS-SATIR TO SAT.
       S-O.
*******
       H81.
           IF SW = 27  MOVE 0 TO SW  GO BASLA.
           IF SW = 53  MOVE 0 TO SW  GO H11.
           IF SW = 52  MOVE 0 TO SW  GO H8.
           DISPLAY " " LINE 23 ERASE EOS
              "   Devreden Borcu       " LINE 23 POSITION 20 REVERSE.
           MOVE S-SIRA-NO1 TO S-SIRA-NO SICIL-NO Z-SIRA-NO.
      *    DISPLAY "1 MÅüteri" LINE 1 POSITION 72 reverse low.
      *    DISPLAY "2 Satçcç " LINE 2 POSITION 72 reverse low.
      *    DISPLAY "3 Banka  " LINE 3 POSITION 72 reverse low.
      *    DISPLAY "4 Depo   " LINE 4 POSITION 72 reverse low.
      *    DISPLAY SOZLES-NO LINE 25 POSITION 2 LOW.
      *    ACCEPT C-CINSI LINE 1 POSITION 64 NO BEEP
      *           UPDATE low ON EXCEPTION SW MOVE 1 TO AAAA GO H81.
           IF C-CINSI = 0    MOVE 1 TO C-CINSI.
      *    DISPLAY C-CINSI LINE 1 POSITION 64.
       H11.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
      *    DISPLAY
      *     "         " LINE 1 POSITION 72 CONTROL CONTROL-VALUE
      *     "         " LINE 2 POSITION 72 
      *     "         " LINE 3 POSITION 72
      *     "         " LINE 4 POSITION 72
      *    IF C-CINSI = 1 or C-CINSI = 0
      *         DISPLAY "MÅüteri" LINE 1 POSITION 66.
      *    IF C-CINSI = 2 DISPLAY "Satçcç " LINE 1 POSITION 66.
      *    IF C-CINSI = 3 DISPLAY "Banka  " LINE 1 POSITION 66.
      *    IF C-CINSI = 4 DISPLAY "Depo   " LINE 1 POSITION 66.
      *    MOVE DEVIR-BORC TO Z-DEVIR-BORC.
      *    DISPLAY Z-DEVIR-BORC LINE 1 POSITION 64 LOW.
           DISPLAY "    KAYIT YAPILDI   !!... "
             LINE 23 POSITION 21 REVERSE  BEEP.
********************************************
       BAS.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
      *    DISPLAY " " LINE 8  ERASE EOS CONTROL CONTROL-VALUE.
           DISPLAY " " LINE 23 ERASE EOS.
      *    MOVE DEVIR-BORC TO Z-DEVIR-BORC.
      *    MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
      *    MOVE COLOR-NAME (4) TO BACKGROUND-COLOR.
       ACIL.
           DISPLAY "  " LINE BAS-SATIR1 ERASE EOS
           INITIALIZE TT-BORC T-BORC KALAN TT-BORC T-MIKTAR ODEME-TARIH
           OPEN INPUT CARI.           PERFORM HATA.
           MOVE S-SIRA-NO TO Y-CARI-NO
      *    ACCEPT CARI-NO LINE 25 UPDATE.
           MOVE 1 TO I-SAYAC.
           IF HA = "35"    DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            " Cari Hesap Tançtçmç Yapçnçz. " LINE 15 POSITION 15 REVERSE
            " Cari Hesap Tançtçmç Yapçnçz. " LINE 17 POSITION 15 REVERSE
            ACCEPT Cev LINE 25    GO MENU.
           START CARI KEY NOT LESS THAN ODEME-TARIH INVALID KEY
             DISPLAY " YENò KAYIT " LINE 25 POSITION 30 REVERSE
               MOVE 0 TO AA DIZI DIZI2 TT-BORC T-BORC KALAN TT-BORC
                    T-MIKTAR    CLOSE CARI    GO AK.
           MOVE 1 TO I-SAYAC J SON-SAYAC I AA.
           MOVE 0 TO T-MIKTAR T-BORC.         MOVE BAS-SATIR TO SAT.
           COMPUTE SAT4 = SAT + 1.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
       S-OKU2.
           READ CARI NEXT AT END  GO DEVAM.
           IF CARI-IPTAL = "ò" OR "i"   GO S-OKU2.
      *    DISPLAY Y-CARI-NO LINE 12  POSITION 1 LOW.
      *    DISPLAY S-SIRA-NO LINE 13  POSITION 1 LOW.
      *    ACCEPT ODEME-TARIH LINE 9  UPDATE UPDATE.
           IF I > 300  GO DD2.
           IF Y-CARI-NO = S-SIRA-NO  NEXT SENTENCE   ELSE  GO S-OKU2.
       I-OKU.
      *    MOVE DONEM-NO     TO Z-DONEM-NO(I-SAYAC) D-DONEM-NO(I-SAYAC)
           MOVE O-GUN        TO Z-O-GUN(I)       D-O-GUN(I)
           MOVE O-AY         TO Z-O-AY(I)        D-O-AY(I)
           MOVE O-YIL        TO D-O-YIL(I)       Z-O-YIL(I)
           MOVE C-ACIKLAMA   TO D-ACIKLAMA(I)
           MOVE I            TO SON-SAYAC.
           MOVE ODEME-MIKTAR TO Z-MIKTAR(I)    D-MIKTAR(I)
           MOVE BORCLANMA      TO D-BORCLANMA(I) Z-BORCLANMA(I) 
      *    MOVE FIYAT          TO D-FIYAT(I)     Z-FIYAT(I).
      *    MOVE ADET           TO D-ADET(I)      Z-ADET(I).
           MOVE IS-TUR         TO I-TUR(I).
           MOVE CA-CINS        TO CA-CINS1(I)
           MOVE I-SAYAC        TO SAYAC1(I).
           ADD  D-MIKTAR(I)    TO T-MIKTAR.
           ADD  D-BORCLANMA(I) TO T-BORC.        ADD 1 TO I.
           GO S-OKU2.
       DEVAM.
       DD2.
           CLOSE CARI.
       SON2.
           ADD 1 TO SAT.
           IF I < J OR J > 300
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40   GO AK.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
      *              CONTROL CONTROL-VALUE
            "/" LINE SAT POSITION 3 LOW  Z-O-AY(J) LINE SAT POSITION 4  
            "/" LINE SAT POSITION 6 LOW Z-O-YIL(J) LINE SAT POSITION 7
             D-ACIKLAMA(J) LINE SAT POSITION 12
                 SAYAC1(J) LINE SAT POSITION 45
                  I-TUR(J) LINE SAT POSITION 51
               Z-BORCLANMA(J) LINE SAT POSITION 52 
                  Z-MIKTAR(J) LINE SAT POSITION 66.
           ADD 1 TO J.   MOVE J TO S-SON.
        SIRA1.
      *    DISPLAY ZT-MIKTAR LINE 24 POSITION 49 REVERSE LOW.
           IF SAT > 23   MOVE 4 TO SAT   GO AK.
           GO SON2.
        AK.
           MOVE J TO S-SON.             SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J L.             MOVE SATIR-SAYISI TO SON SONZ.
           COMPUTE SON-1  = SON  - 1.   COMPUTE SONZ-1 = SONZ - 1.
           MOVE 70 TO DON DONZ          COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.   MOVE 0 TO SAT.
           COMPUTE TT-BORC = DEVIR-BORC + T-BORC
           COMPUTE KALAN   = TT-BORC - T-MIKTAR
           MOVE KALAN    TO Z-KALAN     MOVE T-MIKTAR TO ZT-MIKTAR
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           PERFORM P-KALAN
      *    MOVE TT-BORC TO ZTT-BORC
           IF KALAN = 0 AND T-MIKTAR > 0
              DISPLAY " BORÄ BòTTò !. " LINE 25 POSITION 30 LOW BLINK.
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           DISPLAY ZT-MIKTAR LINE 25 POSITION 60 REVERSE LOW
                   CONTROL CONTROL-VALUE.
           MOVE T-BORC TO ZT-BORC
           DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW
             " Bakiye Borá: " LINE 2 POSITION 48.
       Z3.
           DISPLAY " " LINE 25 ERASE EOS
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
      *    DISPLAY " " LINE 8 ERASE EOS CONTROL CONTROL-VALUE
      *     SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
      *     SET INTENSITY-LOW TO TRUE
           IF L > 9 MOVE J TO J-1 MOVE 1 TO L ADD 1 TO K J.
           COMPUTE SAT = K + BAS-SATIR.
           MOVE SAYFA1 TO Z-SAYFA1.
      *    DISPLAY T LINE 1 POSITION 47 REVERSE
      *    DISPLAY J LINE 1 POSITION 77 REVERSE
      *              CONTROL CONTROL-VALUE
      *    DISPLAY SAT      LINE 24 POSITION 10 REVERSE LOW.
      *    DISPLAY SW       LINE 24 POSITION 35 REVERSE LOW.
      *    DISPLAY K        LINE 25 POSITION 73 .
      *    DISPLAY Z-SAYFA1 LINE 25 POSITION 78 LOW.
           GO 1 2 3 4 5 6 7  DEPENDING L.
****************
       1.
           MOVE 0 TO SW.               MOVE 1 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            " <F1> Kayçt, <ònsert> Tekrarla, <F2> Yazçcç "
              LINE 25 POSITION 1 REVERSE low 
              DISPLAY ZT-MIKTAR LINE 25 POSITION 60 REVERSE LOW 
              DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW 
      *     DISPLAY J LINE 25 POSITION 77 REVERSE
           IF  D-O-GUN(J) = 0  MOVE SOZLES-GUN TO D-O-GUN(J).
           ACCEPT D-O-GUN(J) LINE SAT POSITION 1 UPDATE NO BEEP 
                  REVERSE LOW ON EXCEPTION SW
                  MOVE D-O-GUN(J) TO Z-O-GUN(J)
                  DISPLAY Z-O-GUN(J) LINE SAT POSITION 1    GO YON.
           MOVE D-O-GUN(J) TO Z-O-GUN(J) 
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1 .
           IF DEMO = 0 GO 2.
           IF DEMO = 1 AND S-SIRA-NO1 =  "1            " OR 
               "2            " OR "3            "
              NEXT SENTENCE  ELSE  GO H1.
       2.
           MOVE 0 TO SW.                 MOVE 2 TO L.
      *    IF J > 1 AND J > J-1   ADD 1 TO D-O-AY(J-1)
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            " <F1> Kayçt, <ònsert> Tekrarla, <F2> Yazçcç "
              LINE 25 POSITION 1 REVERSE low 
              DISPLAY ZT-MIKTAR LINE 25 POSITION 60 REVERSE LOW 
              DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW 
           IF D-O-AY(J) = 0  MOVE T-AY TO D-O-AY(J).
           ACCEPT D-O-AY(J) LINE SAT POSITION 4 UPDATE NO BEEP 
             REVERSE  LOW ON EXCEPTION SW    MOVE D-O-AY(J) TO Z-O-AY(J)
             DISPLAY Z-O-AY(J) LINE SAT POSITION 4  GO YON.
           MOVE D-O-AY(J) TO Z-O-AY(J) 
           DISPLAY Z-O-AY(J) LINE SAT POSITION 4.
       3.
           MOVE 0 TO SW.       MOVE 3 TO L.
           IF D-O-YIL(J) = 0   MOVE T-YIL TO D-O-YIL(J).
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            " <F1> Kayçt, <ònsert> Tekrarla, <F2> Yazçcç "
              LINE 25 POSITION 1 REVERSE low 
                ZT-MIKTAR LINE 25 POSITION 60 REVERSE LOW
                 ZT-BORC LINE 25 POSITION 44 REVERSE LOW
           ACCEPT D-O-YIL(J) LINE SAT POSITION 7 UPDATE NO BEEP LOW
            REVERSE ON EXCEPTION SW  MOVE D-O-YIL(J) TO Z-O-YIL(J)
               DISPLAY Z-O-YIL(J) LINE SAT POSITION 7      GO YON.
           MOVE D-O-YIL(J) TO Z-O-YIL(J).
           DISPLAY Z-O-YIL(J) LINE SAT POSITION 7 .
       4.
           MOVE 0 TO SW.           MOVE 4 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            " <F1> Kayçt, <ònsert> Tekrarla, <F2> Yazçcç "
              LINE 25 POSITION 1 REVERSE low 
              DISPLAY ZT-MIKTAR LINE 25 POSITION 60 REVERSE LOW 
              DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW 
           ACCEPT D-ACIKLAMA(J) LINE SAT POSITION 12 UPDATE NO BEEP
            REVERSE  LOW ON EXCEPTION SW
               DISPLAY D-ACIKLAMA(J) LINE SAT POSITION 12   GO YON.
           DISPLAY D-ACIKLAMA(J) LINE SAT POSITION 12 . 
      *    IF J = 1 MOVE D-ACIKLAMA(J) TO D-CARI-TOPLAM(J) Z-CARI-TOPLAM(J)
      *       DISPLAY Z-CARI-TOPLAM(J) LINE SAT POSITION 42 REVERSE LOW
      *         GO YON ELSE MOVE 0 TO I DD-CARI PERFORM IZ-TOP J TIMES. 
      *    MOVE D-CARI-TOPLAM(J) TO Z-CARI-TOPLAM(J).
      *    DISPLAY Z-CARI-TOPLAM(J) LINE SAT POSITION 42 REVERSE LOW.
      *    IF CARI-HAK < D-CARI-TOPLAM(J) 
      *      DISPLAY Z-CARI-TOPLAM(J) LINE SAT POSITION 42 REVERSE LOW BLINK.
       5.
      *    MOVE COLOR-NAME (5) TO BACKGROUND-COLOR.
      *    MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
      *    DISPLAY "  òülem        " LINE 6 POSITION 66 blink CONTROL CONTROL-VALUE
      *     "   TÅr         " LINE 7 POSITION 66 blink CONTROL CONTROL-VALUE.
           MOVE 1 TO SAYFA1 Z-SAYFA1   MOVE 0 TO SW   MOVE 5 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             "<N>Nakit, <C>Äek, <S>Senet, <K>KrediKartç, <D>Dißer "
                LINE 25 POSITION 1 REVERSE low.
            DISPLAY ZT-MIKTAR LINE 25 POSITION 60 REVERSE LOW 
              DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW 
           ACCEPT I-TUR(J) LINE SAT POSITION 51 UPDATE NO BEEP
                 REVERSE LOW ON EXCEPTION SW
      *       IF I-TUR(J) = SPACES   MOVE "N" TO I-TUR(J) IS-TUR   END-IF
               DISPLAY I-TUR(J) LINE SAT POSITION 51
               MOVE I-TUR(J) TO IS-TUR          GO YON.
      *     IF I-TUR(J) = SPACES    MOVE "N" TO I-TUR(J) IS-TUR.
           MOVE I-TUR(J) TO IS-TUR.
           DISPLAY I-TUR(J) LINE SAT POSITION 51.
       6.
      *    MOVE 0 TO SW.           MOVE 6 TO L.
      *    DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
      *      " <F1> Kayçt, <F6> Tekrarla  " 
      *         LINE 25 POSITION 1 REVERSE low.
      *    ACCEPT D-ADET(J) LINE SAT POSITION 30 UPDATE NO BEEP
      *         REVERSE LOW ON EXCEPTION SW
      *         MOVE D-ADET(J) TO Z-ADET(J)
      *         DISPLAY Z-ADET(J) LINE SAT POSITION 30    GO YON.
      *     MOVE D-ADET(J) TO Z-ADET(J)
      *     DISPLAY Z-ADET(J) LINE SAT POSITION 30 .
      *7.
      *    MOVE 0 TO SW.           MOVE 7 TO L.
      *    DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
      *     " <F1> Kayçt, <F6> Tekrarla " LINE 25 POSITION 1 REVERSE low
      *    ACCEPT D-FIYAT(J) LINE SAT POSITION 36 UPDATE NO BEEP
      *        REVERSE LOW ON EXCEPTION SW
      *        MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *        DISPLAY Z-FIYAT(J) LINE SAT POSITION 36      GO YON.
      *    MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *    DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 .
      *8.
           MOVE 0 TO SW.           MOVE 6 TO L.
      *     IF D-FIYAT(J) NOT = 0 AND D-ADET(J) NOT = 0 AND
      *        ( D-BORCLANMA(J) = 0 AND D-MIKTAR(J) = 0 )
      *        MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *        DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 low
      *        COMPUTE D-BORCLANMA(J) = D-FIYAT(J) * D-ADET(J).
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             "<F1>Kayçt, <ònsert>Tekrarla, <F2> Yazçcç, <F7>YerDeßiü " 
                LINE 25 POSITION 1 REVERSE low.
              DISPLAY ZT-MIKTAR LINE 25 POSITION 60 REVERSE LOW 
              DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW 
           ACCEPT D-BORCLANMA(J) LINE SAT POSITION 53 UPDATE NO BEEP 
              REVERSE LOW ON EXCEPTION SW
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J)
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 52 
              MOVE 0 TO T-BORC T-MIKTAR Z
              PERFORM HESAP J TIMES           MOVE T-BORC TO ZT-BORC
              DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW   GO YON.
 
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J).
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 52 
              MOVE 0 TO T-BORC T-MIKTAR Z
              PERFORM HESAP J TIMES
      *       COMPUTE TT-BORC = DEVIR-BORC + T-BORC
      *       COMPUTE KALAN = TT-BORC - T-MIKTAR
      *       MOVE KALAN TO Z-KALAN
      *       MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
      *       PERFORM P-KALAN
              MOVE T-BORC TO ZT-BORC
              DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW.
       7.
           MOVE 0 TO SW.           MOVE 7 TO L.                  
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             "<F1>Kayçt, <ònsert>Tekrarla, <F2> Yazçcç, <F7>YerDeßiü " 
                LINE 25 POSITION 1 REVERSE low.
              DISPLAY ZT-MIKTAR LINE 25 POSITION 60 REVERSE LOW 
              DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW 
           ACCEPT D-MIKTAR(J) LINE SAT POSITION 68 UPDATE NO BEEP
              REVERSE LOW ON EXCEPTION SW
              MOVE D-MIKTAR(J) TO Z-MIKTAR(J)
              DISPLAY Z-MIKTAR(J) LINE SAT POSITION 66
              MOVE 0 TO T-BORC T-MIKTAR Z    PERFORM HESAP J TIMES
      *       COMPUTE TT-BORC = DEVIR-BORC + T-BORC
      *       COMPUTE KALAN = TT-BORC - T-MIKTAR MOVE KALAN TO Z-KALAN
      *       MOVE COLOR-NAME (4) TO FOREGROUND-COLOR  PERFORM P-KALAN
              MOVE T-MIKTAR TO ZT-MIKTAR
              DISPLAY ZT-MIKTAR LINE 25 POSITION 60 REVERSE   GO YON.
              MOVE D-MIKTAR(J) TO Z-MIKTAR(J)
              DISPLAY Z-MIKTAR(J) LINE SAT POSITION 66 
              MOVE 0 TO T-BORC T-MIKTAR Z        MOVE J TO JJ.   
              PERFORM HESAP J TIMES
              COMPUTE TT-BORC = DEVIR-BORC + T-BORC
              COMPUTE KALAN = TT-BORC - T-MIKTAR
              MOVE KALAN TO Z-KALAN    MOVE T-MIKTAR TO ZT-MIKTAR
              MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
              PERFORM P-KALAN
              DISPLAY ZT-MIKTAR LINE 25 POSITION 60 REVERSE LOW.
              DISPLAY ZT-BORC LINE 25 POSITION 44 REVERSE LOW.
              MOVE 0 TO SW     MOVE 1 TO L.
              GO 1.
       YON.
      *    DISPLAY SW LINE 15 POSITION 1 REVERSE.
      *    ACCEPT  SW LINE 15 POSITION 8 UPDATE REVERSE.
           IF DEMO = 0 GO YON2.
           IF DEMO = 1 AND S-SIRA-NO1 =  "1            " OR 
               "2            " OR "3            "
              NEXT SENTENCE  ELSE  GO H1.
       YON2.
           COMPUTE SAT11  = SAT + 1
      *     MOVE KALAN TO Z-KALAN
      *     DISPLAY Z-KALAN LINE 4 POSITION 63.
      *     MOVE T-MIKTAR TO ZT-MIKTAR
      *    IF SAT = 23  J NOT = 1 AND SW = 6
      *       MOVE BAS-SATIR TO SAT SUBTRACT 15 FROM J
      *       PERFORM SON-2 16 TIMES     MOVE 1 TO L      GO Z3.
      *    IF SAT = 23 AND SW = 7 AND ( D-BORCLANMA(J) NOT = 0
      *                OR D-MIKTAR(J) NOT = 0 )
      *       MOVE BAS-SATIR TO SAT SUBTRACT 15 FROM J
      **      PERFORM SON-2 16 TIMES     MOVE 1 TO L      GO Z3.
      *    IF D-FIYAT(J) NOT = 0 AND D-ADET(J) NOT = 0 
      *      MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *      DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 LOW
      *      COMPUTE D-BORCLANMA(J) = D-FIYAT(J) * D-ADET(J).
      *    IF D-FIYAT(J) NOT = 0 AND D-ADET(J) NOT = 0 AND
      *       ( D-BORCLANMA(J) = 0 AND D-MIKTAR(J) = 0 )
      *       MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *       DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 low
      *       COMPUTE D-BORCLANMA(J) = D-FIYAT(J) * D-ADET(J).
      *    IF KALAN < 0
      *       DISPLAY " FAZLA ôDEME veya Satçcçya Borá Devam Ediyor.."
      *          LINE 25 POSITION 25 BLINK
      *         ELSE
      *       DISPLAY "           " LINE 25 POSITION 70.
      *    IF KALAN = 0 AND T-MIKTAR > 0
      *       DISPLAY "BòTTò" LINE SAT11 POSITION 76 BLINK.
      *    DISPLAY SW LINE 25 POSITION 78 REVERSE.
      *     52(14) Yukarç,   53(22) Aüaßç
           IF SW = 8  GO SILME.
           IF SW = 1  MOVE 1 TO JJ   GO KAYIT.
           IF SW = 2  GO YAZICI.
           IF SW = 27 OR SW = 0    MOVE 0 TO SW   GO H1.
           IF SW = 67 GO YUK-PEC3.
           IF SW = 68 GO AS-PEC3.
           IF SW = 52 AND SAT = BAS-SATIR1   AND   J NOT = 1
            MOVE BAS-SATIR TO SAT SUBTRACT 1 FROM J GIVING T MOVE T TO J
            PERFORM SON22 SATIR-SAYISI TIMES    MOVE T TO J   GO Z3.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 AND SAT > 23   MOVE BAS-SATIR TO SAT
            SUBTRACT SATIR-SAY-1 FROM J PERFORM SON-2 SATIR-SAYISI TIMES
            GO Z3.
           IF SW = 13 AND SAT = 23 AND L = 9
              MOVE BAS-SATIR TO SAT  SUBTRACT 15 FROM J
              PERFORM SON-2 SATIR-SAYISI TIMES   MOVE 1 TO L   GO Z3.

           IF SW = 53 GO ASAGI2.
           IF J NOT = 1 AND SW = 54     COMPUTE J4 = J - 1
              PERFORM TEKRAR            GO Z3.
           IF SW = 7 AND D-BORCLANMA(J) NOT = 0
             MOVE D-BORCLANMA(J) TO D-MIKTAR(J) MOVE 0 TO D-BORCLANMA(J)
             MOVE D-MIKTAR(J) TO Z-MIKTAR(J)
             DISPLAY Z-MIKTAR(J) LINE SAT POSITION 66
             MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J)
             DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 52       GO Z3.
           IF SW = 7 AND D-MIKTAR(J) NOT = 0
              MOVE D-MIKTAR(J) TO D-BORCLANMA(J)
              MOVE 0 TO D-MIKTAR(J)   MOVE D-MIKTAR(J) TO Z-MIKTAR(J)
              DISPLAY Z-MIKTAR(J) LINE SAT POSITION 66
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J)
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 52    GO Z3.
           IF SW = 13   COMPUTE J3 = J + 1    ADD 1 TO L     GO Z3.
           IF SW = 56 OR 19 OR 4   ADD 1  TO L  GO Z3.
           IF SW = 65  AND  L = 1  MOVE 5 TO L  GO Z3.
           IF SW = 17 OR 57 OR 3   SUBTRACT 1 FROM L   GO Z3.
           GO 1.
       ASAGI2.
           IF K > SON-1  MOVE SON TO K     ELSE     ADD 1 TO K J.
           GO Z3.
       YUKARI2.
           IF K < 2      MOVE 1 TO K       ELSE     SUBTRACT 1 FROM K J.
           GO Z3.
       YUK-PEC3.
           IF J < 23       MOVE BAS-SATIR TO SAT N   MOVE 1 TO T J
            PERFORM SON22 SATIR-SAYISI TIMES  MOVE T TO J  MOVE 1 TO N K
            GO Z3.
           MOVE BAS-SATIR TO SAT N   
           SUBTRACT SATIR-SAYISI FROM J GIVING T     MOVE T TO J
           PERFORM SON22 SATIR-SAYISI TIMES
           MOVE T TO J    MOVE 1 TO N K          GO Z3.
       AS-PEC3.
           IF J > 260    MOVE 0 TO SW  GO Z3.
           MOVE BAS-SATIR TO SAT  MOVE J TO T     MOVE S-SON TO J
           DISPLAY " " LINE BAS-SATIR1 ERASE EOS
           PERFORM SON22 SATIR-SAYISI TIMES       ADD SATIR-SAYISI TO T
           MOVE 0 TO SW.       MOVE T TO J
           GO Z3.
       TEKRAR.
           IF L = 1 MOVE D-O-GUN(J4)     TO D-O-GUN(J) Z-O-GUN(J).
           IF L = 2 MOVE D-O-AY(J4)      TO D-O-AY(J) Z-O-AY(J).
           IF L = 4 MOVE D-ACIKLAMA(J4)  TO D-ACIKLAMA(J)
           IF L = 5 MOVE I-TUR(J4)       TO IS-TUR.
      *    IF L = 6 MOVE D-ADET(J4)      TO D-ADET(J)   Z-ADET(J).
      *    IF L = 7 MOVE D-FIYAT(J4)     TO D-FIYAT(J)  Z-FIYAT(J).

           IF L = 6 MOVE D-BORCLANMA(J4) TO D-BORCLANMA(J)
                         Z-BORCLANMA(J).
           IF L = 7 MOVE D-MIKTAR(J4)    TO D-MIKTAR(J) Z-MIKTAR(J).
           IF L NOT = 8 ADD 1 TO L.
           PERFORM GORUN.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
                          "/" LINE SAT POSITION 3 LOW
                    Z-O-AY(J) LINE SAT POSITION 4
                          "/" LINE SAT POSITION 6 LOW
                   D-O-YIL(J) LINE SAT POSITION 7 
                     I-TUR(J) LINE SAT POSITION 51
                D-ACIKLAMA(J) LINE SAT POSITION 12
      *             Z-ADET(J) LINE SAT POSITION 30
      *            Z-FIYAT(J) LINE SAT POSITION 36
               Z-BORCLANMA(J) LINE SAT POSITION 52
                  Z-MIKTAR(J) LINE SAT POSITION 66.
       KONTROL.
           PERFORM HD32 THRU HD33.        PERFORM ACIL THRU HD33.
       KONT.
           ADD 1 TO I.
      *     IF D-C-SOZLES-NO(I)  NOT  =  YIL3
      *       COMPUTE SS = I - 1
      *       MOVE CARI-TOPLAM TO D-CARI-TOPLAM(SS) Z-CARI-TOPLAM(SS)
      *       DISPLAY Z-CARI-TOPLAM(SS) LINE SAT POSITION 42 REVERSE low
      *        MOVE D-C-SOZLES-NO(I) TO YIL3  
      *       MOVE 0 TO CARI-TOPLAM.
      *    MOVE C-SOZLES-NO1    TO C-SOZLES-NO
      *    ADD D-CARI-TOPLAM(I) TO CARI-TOPLAM.
       KAYIT.
       HD32.
           DISPLAY SPACE LINE 25 ERASE EOS
              "  KAYIT YAPILIYOR..  " LINE 25 POSITION 25 BLINK.
           OPEN I-O CARI.
           MOVE S-SIRA-NO TO Y-CARI-NO.           MOVE 1 TO I .
       HD321.
           IF D-O-YIL(I) = 0   GO HD33.
       HDD.
           MOVE D-O-GUN(I)         TO O-GUN
           MOVE D-O-AY(I)          TO O-AY
           MOVE D-O-YIL(I)         TO O-YIL
      *    MOVE D-O-NO(I)          TO O-NO
      *    MOVE D-MIKTAR(I)        TO ODEME-MIKTAR
           MOVE D-ACIKLAMA(I)      TO C-ACIKLAMA
           MOVE D-MIKTAR(I)        TO ODEME-MIKTAR.
           MOVE D-BORCLANMA(I)     TO BORCLANMA.
      *    MOVE D-FIYAT(I)         TO FIYAT.
      *    MOVE D-ADET(I)          TO ADET.
           MOVE I-TUR(I)           TO IS-TUR
      *     IF SAYAC1(I) < 10000    MOVE 3 TO CA-CINS   ELSE
              MOVE CA-CINS1(I) TO CA-CINS.
           IF SAYAC1(I) = 0    MOVE I TO I-SAYAC       ELSE
                               MOVE SAYAC1(I) TO I-SAYAC.
      *    ACCEPT CARI-KAYIT LINE 23 UPDATE.
           WRITE CARI-KAYIT INVALID KEY REWRITE CARI-KAYIT.
           ADD 1 TO I
           GO HD321.
       HD33.
      *    ACCEPT I-SAYAC LINE 24 UPDATE.
           CLOSE CARI.
      *     PERFORM O-SICIL THRU O-S.
       HD34.
      *    DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
      *      "<F1> Kayçt , <F2> Yazçcç " LINE 25 POSITION 1 REVERSE low.
           IF SAT = 23    MOVE BAS-SATIR TO SAT   SUBTRACT 15 FROM J
              PERFORM SON-2 16 TIMES              MOVE 1 TO L.
           IF K > SON-1   MOVE SON TO K   ELSE    ADD 1 TO K J.
           GO Z3.
       IZ-TOP.
           ADD 1 TO I.
      *    ADD D-YOL-IZNI(T-SAT) TO D-CARI-TOPLAM(J)
      *    IF D-DONEM-NO(J) = "Y" ADD D-ACIKLAMA(I) TO D-CARI-TOPLAM(J).
       SON-2.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           ADD 1 TO SAT J.
      *    IF SAYI1(J) = 0 DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
      *    MOVE SAYI1(J) TO DEG1(J)
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
                        "/" LINE SAT POSITION 3 
                  Z-O-AY(J) LINE SAT POSITION 4 
                        "/" LINE SAT POSITION 6
                 Z-O-YIL(J) LINE SAT POSITION 7 
              D-ACIKLAMA(J) LINE SAT POSITION 12
                   I-TUR(J) LINE SAT POSITION 51 
             Z-BORCLANMA(J) LINE SAT POSITION 52
      *           Z-ADET(J) LINE SAT POSITION 30 
      *          Z-FIYAT(J) LINE SAT POSITION 36 
                Z-MIKTAR(J) LINE SAT POSITION 66 .

       GORUN.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
                          "/" LINE SAT POSITION 3 LOW
                    Z-O-AY(J) LINE SAT POSITION 4
                          "/" LINE SAT POSITION 6 LOW
                   D-O-YIL(J) LINE SAT POSITION 7
                D-ACIKLAMA(J) LINE SAT POSITION 12 
                     I-TUR(J) LINE SAT POSITION 51 
      *             Z-ADET(J) LINE SAT POSITION 30 
      *            Z-FIYAT(J) LINE SAT POSITION 36 
               Z-BORCLANMA(J) LINE SAT POSITION 52  
                  Z-MIKTAR(J) LINE SAT POSITION 66.
       SOZ-YAZ.


       YAZICI.
           DISPLAY SPACES LINE 24 ERASE EOS
            "  Dar(A4) Kaßçt Kullançnçz.. " LINE 24 POSITION 20
             reverse LOW
           " PRiNTER HAZIRSA <ENTER> 'A DOKUNUN , <Esc>_ Vazgeáme "
            LINE 25 POSITION 15 REVERSE LOW
           ACCEPT CEVAP LINE 25 POSITION 76 PROMPT ON EXCEPTION SW 
                  GO H1.
       HB1.
      *    OPEN INPUT SICIL.
      *HB2.
      *    READ SICIL RECORD KEY S-SIRA-NO INVALID KEY GO HATA-S.
      *    MOVE S-SIRA-NO    TO Z-KIMLIK
           MOVE S-AD   TO Z-ADI   MOVE 0 TO SAYFA1
           OPEN OUTPUT PRIN.
       BASS.
           MOVE 7 TO SAT.              MOVE 0 TO SAYFA1.
           PERFORM GOREV.
       T-OKU1.
           ADD 1 TO SAYFA1.            MOVE SAYFA1 TO Z-SAYFA.
           WRITE DOKUM FROM SAT1.      WRITE DOKUM FROM SAT2.
           WRITE DOKUM FROM BOS.       WRITE DOKUM FROM SAT3.
           WRITE DOKUM FROM SAT5       WRITE DOKUM FROM SAT7       
           WRITE DOKUM FROM SATIR12    ADD 6 TO SAT.
       ZXC.
           MOVE 0 TO CA-CINS T-ALACAK T-BORC    MOVE 1 TO I-SAYAC
           MOVE S-SIRA-NO TO Y-CARI-NO.
           OPEN INPUT CARI.
       STAR1.
           START CARI KEY NOT LESS THAN CARI-NO INVALID KEY GO HATA-H.
       OKU1.
           READ CARI NEXT AT END  GO BITTI.
           IF CARI-IPTAL = "ò" OR "i"  GO OKU1.
           IF Y-CARI-NO = S-SIRA-NO  NEXT SENTENCE  ELSE GO OKU1.
      *    ACCEPT BORCLANMA LINE 8 POSITION 1 UPDATE REVERSE.
       EK1.
      *    IF C-SOZLES-NO = SPACES GO OKU1.
      *     PERFORM ISME THRU ISME1.
      *    MOVE Y-CARI-NO       TO Z-KIMLIK
      *    MOVE KURUM-SICIL-NO  TO Z-SICIL
      *    IF DONEM-NO = "Y" MOVE "Yçl."  TO Z-CESIT.
      *    IF DONEM-NO = "M" MOVE "Mzr."  TO Z-CESIT.
      *    IF DONEM-NO = " " MOVE "    "  TO Z-CESIT.
      *    MOVE DONEM-NO TO Z-DONEM.
           MOVE O-GUN    TO Z-O-GUN1.   MOVE O-AY TO Z-O-AY1.
           MOVE O-YIL    TO Z-O-YIL1    MOVE ODEME-MIKTAR TO Z-MIKTAR(I)
           MOVE ODEME-MIKTAR TO Z-ALACAK  MOVE BORCLANMA TO Z-BORC.
           ADD ODEME-MIKTAR TO T-ALACAK   ADD BORCLANMA TO T-BORC.
           MOVE C-ACIKLAMA   TO Z-C-ACIKLAMA1
           WRITE DOKUM FROM SATIR13.
      *    WRITE DOKUM FROM SAT9.
           ADD 1 TO SAT.
           IF SAT > 60              MOVE 0 TO SAT
              WRITE DOKUM FROM SATIR15         WRITE DOKUM FROM BOS
              WRITE DOKUM FROM BOS WRITE DOKUM FROM BOS  PERFORM T-OKU1.
           GO OKU1.
       BITTI.
           WRITE DOKUM FROM SATIR15
           MOVE T-ALACAK TO ZTT-ALACAK    MOVE T-BORC TO ZTT-BORC.
           COMPUTE BAKIYE =  T-BORC - T-ALACAK 
           MOVE BAKIYE TO Z-BAKIYE       WRITE DOKUM FROM TOP-SATIR
           DISPLAY " " LINE 25 ERASE EOS
             "* * *  DOKUM BiTTi ENTER 'E DOKUNUN  * * *"
                LINE 25 POSITION 16 BLINK.
           CLOSE CARI PRIN.
           ACCEPT CEV LINE 25 POSITION 62 PROMPT.
           GO Z3.
      *
      *                 SIRA NO SIRALAMA
      *
       SIRA-NO.
      *    IF NEY = 4 AND S-AD  = SPACES MOVE "A" TO S-AD.
      *    IF NEY = 5 AND S-SOY = SPACES MOVE "A" TO S-SOY.
           DISPLAY " " LINE 25 ERASE EOS.
           MOVE 2 TO SAT51.
           INITIALIZE ASAYI  DIZ-AD-SOY  S  DIZ-AD-SOY1. 
           MOVE COLOR-NAME(7) TO  FOREGROUND-COLOR.
           DISPLAY
             "   C.Kod         Cari Ad                           "
             LINE 2 POSITION 30 REVERSE LOW CONTROL CONTROL-VALUE.
           OPEN INPUT SICIL.
           IF NEY = 4     MOVE COLOR-NAME(7) TO FOREGROUND-COLOR
              START SICIL KEY NOT LESS THAN S-AD INVALID KEY
              PERFORM HATA-S  GO ZEMIN.
           IF SW = 8      MOVE 1 TO N K
              START SICIL KEY NOT LESS THAN S-SOY INVALID KEY
              PERFORM HATA-S  GO ZEMIN.
           IF SW = 9      MOVE 1 TO N K
              START SICIL KEY NOT LESS THAN S-AD  INVALID KEY
              PERFORM HATA-S  GO ZEMIN.
           IF SW = 10 START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID
              KEY PERFORM HATA-S  GO ZEMIN.
       SS-OKU.
           READ SICIL NEXT AT END  MOVE 0 TO S  CLOSE SICIL  GO SON.
           IF NEY = 4   MOVE S-AD TO ADI-K
             IF AAA(1) NOT = KARSILAS(1) MOVE 0 TO S CLOSE SICIL GO SON.
           ADD 1 TO S.
           IF S > 499    CLOSE SICIL   MOVE 0 TO S   GO SON.
           MOVE S-SIRA-NO TO SAYI1(S) SAYI2(S).
           MOVE S-SOY     TO DIZ-SOY(S) MOVE S-AD   TO DIZ-AD(S).
           MOVE C-CINSI   TO D-CINS(S).
           GO SS-OKU.
       SON.
           CLOSE SICIL.
           ADD 1 TO SAT51 S.
           IF SAYI1(S) = SPACES DISPLAY SPACES SIZE 38 LINE SAT51
              POSITION 40.
           DISPLAY
             "≤                                      " LINE SAT51
               POSITION 30 
               SAYI1(S) LINE SAT51 POSITION 32
              DIZ-AD(S) LINE SAT51 POSITION 45 
      **     DIZ-SOY(S) LINE SAT51 POSITION 56 
               SAYI2(S) LINE SAT51 POSITION 69.
        SIRA.
           IF SAT51 > 23         DISPLAY 
             "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
             LINE 25 POSITION 30 REVERSE MOVE 3 TO SAT51  GO AKTAR.
           IF SAYI1(S) = SPACES      ADD 1 TO SAT51     DISPLAY
              "≤                                                  "
             LINE SAT51 POSITION 30  ADD 1 TO SAT51     DISPLAY
               "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
             LINE SAT51 POSITION 30 REVERSE  MOVE 3 TO SAT51  GO AKTAR.
           GO SON.
        AKTAR.
           MOVE S TO S-SON.   ADD 1 TO S-SON.
           SUBTRACT 1 FROM S GIVING SSS SAYFA3.
           MOVE 1 TO N S.               MOVE 22 TO SON SONZ.
           COMPUTE SON-1  = SON - 1.
           COMPUTE SONZ-1 = SONZ - 1    MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1    MOVE 0 TO N1.
       ZZ3.
      *    MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE N1 = N + 2.
           COMPUTE SAYFA3 = ( S - 1 ) / 22 + 1.
           MOVE SAYFA3 TO Z-SAYFA3      MOVE S TO Z-S.
       DUR.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE 0 TO SW.
           ACCEPT SAYI1(S) LINE N1 POSITION 32 UPDATE CONVERT REVERSE
                  LOW NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE SAYI1(S) TO S-SIRA-NO
                  DISPLAY SAYI1(S) LINE N1 POSITION 32      GO AAA.
           MOVE SAYI1(S) TO S-SIRA-NO S-SIRA-NO1.
           PERFORM SAG-TARAF.
           MOVE "RED" TO FOREGROUND-COLOR.
           DISPLAY DIZ-AD(S) LINE 2 POSITION 9 CONTROL CONTROL-VALUE.
           GO SICIL-OKU.
       AAA.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
      *    IF SW = 27 PERFORM SAG-TARAF MOVE 0 TO SW GO H1.
           IF SW = 27 OR SW = 0 MOVE 100 TO SW    GO ZEMIN.
           IF SW = 13 AND SAYI1(S) = SPACES PERFORM SAG-TARAF
              MOVE 0 TO SW  GO BASLA.
           IF SW = 13  MOVE 0 TO SW
              MOVE S-SIRA-NO TO S-SIRA-NO1 Z-SIRA-NO GO SICIL-OKU.
           IF SW = 67 GO YUK-PEC.
           IF SW = 68 GO AS-PEC.
           IF SW = 53 AND N1 = 24  MOVE 2 TO SAT51
              SUBTRACT 21 FROM S PERFORM SON 22 TIMES        GO ZZ3.
           IF SW = 53 AND SAYI1(S) = SPACES GO ZZ3.
           IF SW = 52 AND N1 = 3 AND S NOT = 1 MOVE 2 TO SAT51
              SUBTRACT 1 FROM S GIVING T       MOVE T TO S
              PERFORM YUK 22 TIMES  MOVE T TO S       GO ZZ3.
           IF SW = 52 GO YUKARI.
           IF SW = 53 GO ASAGI.
       YUK-PEC.
           IF S < 23   MOVE 2 TO SAT51 N   MOVE 1 TO T S
              PERFORM YUK 22 TIMES  MOVE T TO S  MOVE 1 TO N  GO ZZ3.
           MOVE 2 TO SAT51 N  SUBTRACT 22 FROM S GIVING T  MOVE T TO S
           PERFORM YUK 22 TIMES   MOVE T TO S  MOVE 1 TO N   GO ZZ3.

       AS-PEC.
           MOVE 2 TO SAT51.       MOVE S TO T      MOVE S-SON TO S 
           PERFORM YUK SATIR-SAYISI TIMES   ADD 22 TO T
           MOVE 0 TO SW. MOVE T TO S           GO ZZ3.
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
      *YUKARI.
      *    MOVE J TO J2.    ADD 22 TO J2
      *    IF SAYI1(J2) = 0 GO 12.
       YUK.
           ADD 1 TO SAT51 .
           IF SAYI1(S) = SPACES 
               DISPLAY SPACES SIZE 38 LINE SAT51 POSITION 40.
           DISPLAY
              "≤      " LINE SAT51 POSITION 30 
               SAYI1(S) LINE SAT51 POSITION 32 
              DIZ-AD(S) LINE SAT51 POSITION 45 
      *      DIZ-SOY(S) LINE SAT51 POSITION 56 
               SAYI2(S) LINE SAT51 POSITION 69.
           ADD 1 TO S.      MOVE S TO S-SON.
*****************
       SAG-TARAF.
           DISPLAY
            "                                                    "
                   LINE 1 POSITION 30
           DISPLAY
            "                                                     "
                   LINE 2 POSITION 30
      *    DISPLAY
      *       "                                                   "
      *            LINE 4 POSITION 30
      *    DISPLAY
      *       "                                                   "
      *            LINE 5 POSITION 30.
           PERFORM AL1 THRU AL3.   MOVE 1 TO SAYFA1 Z-SAYFA1.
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
           OPEN INPUT SICIL.
           MOVE SPACES TO S-SIRA-NO
           START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY
              GO SON-KOD2.
       SON-OKU.
           READ SICIL NEXT AT END GO SON-KOD2.
           GO SON-OKU.
       SON-KOD2.
           MOVE S-SIRA-NO TO S-SIRA-NO1
      *     ADD 1 TO  S-SIRA-NO1
           CLOSE SICIL.           

       H5.
       HB521.
       HATA-H.
           PERFORM HATA.
           IF HA = "23" DISPLAY "CARI2004.DAT DOSYASINDA KAYIT YOK. "
                  LINE 23 POSITION 2 REVERSE.
           DISPLAY " ENTER 'E DOKUNUN " LINE 23 POSITION 50.
           CLOSE CARI.
           ACCEPT CEV LINE 23 POSITION 79 PROMPT ON EXCEPTION YO
                  GO MENU.
       
      *    PERFORM H51.          PERFORM H5.
      *
      *       K A Y I T    S i L M E
      *
       SILME.
           MOVE 0 TO YO SW     MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
            "        <S> Satçr Silme,   <ENTER> Vazgeáme     < >   "
              LINE 25 POSITION 26 BLINK LOW CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 75 PROMPT ON EXCEPTION YO GO AAA.
           IF CEV = "S" OR "s"  NEXT SENTENCE  ELSE  GO Z3.
           OPEN I-O CARI.   MOVE J TO JJ
           MOVE CA-CINS1(J) TO CA-CINS
           MOVE S-SIRA-NO TO Y-CARI-NO.   MOVE SAYAC1(J) TO I-SAYAC.
           READ CARI RECORD KEY CARI-NO INVALID KEY  CLOSE CARI
      *      DISPLAY S-SIRA-NO LINE 19  REVERSE
      *      ACCEPT I-SAYAC LINE 20 UPDATE REVERSE
                GO S-KAY2.
       SILX.
      *    ACCEPT I-SAYAC LINE 23 UPDATE REVERSE
           DELETE CARI INVALID KEY                 GO KAY6.
      *    ADD 1 TO JJ         MOVE SAYAC1(JJ) TO I-SAYAC.
      *    GO SILX.
       KAY6.
           CLOSE CARI.
      *    PERFORM AC THRU ACIL2.     GO SONLAMA.
           INITIALIZE DIZI2 DIZI KK ODEME-TARIH CARI-NO
 
           OPEN I-O CARI.
           START CARI KEY NOT LESS THAN ODEME-TARIH INVALID KEY
                 GO S-KAY2.
       S-KAY.
           READ CARI NEXT AT END  CLOSE CARI  GO S-KAY2.
           
           IF Y-CARI-NO = S-SIRA-NO AND
              CA-CINS1(J) = CA-CINS NEXT   SENTENCE   ELSE  GO S-KAY.
      *    ACCEPT I-SAYAC LINE 24 UPDATE REVERSE
           DELETE CARI INVALID KEY  GO S-KAY.
           IF I-SAYAC < 10000     ADD 1 TO KK    MOVE KK TO I-SAYAC.
           WRITE CARI-KAYIT.
      *          INVALID KEY REWRITE CARI-KAYIT.
           GO S-KAY.

      *    ACCEPT HESAP-SIRA LINE 10 POSITION 1 REVERSE UPDATE NO BEEP
      *    IF SAYAC1(K) = 0  MOVE K TO SAYAC  ELSE
      *                      MOVE SAYAC1(K) TO SAYAC.
       S-KAY2.
           CLOSE CARI.
      *    INITIALIZE HESAPNO(K4) HESAPNO(K4) ACIKLAMA(K4) ACIKLAMA(K4).
      *    OPEN I-O CARI.
      *    MOVE YAPRAK1   TO YAPRAK
      *    MOVE SON-SAYAC TO SAYAC.
      *    MOVE F-CINS2   TO F-CINS.
      *    READ CARI RECORD KEY CARI-KEY INVALID KEY CLOSE CARI GO ZEMIN.
      *SILX2.
      *    DELETE CARI INVALID KEY CLOSE CARI PERFORM HATA-I GO ZEMIN.
      *    DISPLAY SON-SAYAC LINE 14 POSITION 1 REVERSE 
      *    ACCEPT  SAYAC LINE 15 POSITION 1 REVERSE UPDATE NO BEEP
      *    CLOSE CARI.
      *    PERFORM AC THRU ACIL2.
           GO ACIL.
**************
           MOVE S-SIRA-NO TO Y-CARI-NO.        MOVE 0 TO I-SAYAC.
           OPEN I-O CARI.
           IF I-SAYAC = 0  MOVE 1 TO I-SAYAC  GO HS8.
       HS8.
           READ CARI RECORD KEY CARI-NO  INVALID KEY
                SUBTRACT 1 FROM I-SAYAC  GO HS9.
           ADD 1 TO I-SAYAC.
           GO HS8.
       HS9.
           IF I-SAYAC = 0  PERFORM HATA-A  GO SILME.
      *    PERFORM HD91.
       HS24.
           DISPLAY
            ": Bilgiyi                   :" LINE 22 POSITION 51
            ": Silecekmisiniz (E/H) ?  E :" LINE 23 POSITION 51
            ":...........................:" LINE 24 POSITION 51.
           ACCEPT CEV LINE 23 POSITION 77 ON EXCEPTION YO
                    GO H1.
           IF CEV = "h" OR "H"   CLOSE CARI
            DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
             "* *  KAYIT SiLiNMEDi  * *  BAûKA KAYIT VARSA (E) GiR * *"
                  LINE 22 POSITION 15   GO HS25.
           IF SW = 13 OR CEV = "E" OR "e" GO HS241.
           GO HS24.
       HS241.
           DELETE CARI INVALID KEY  PERFORM HATA-A
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            " KAYIT BULUNUP SiLiNEMEDi  **  BAûKA KAYIT VARSA (E/e) GiR"
              LINE 22 POSITION 15   GO HS25.
       DDD.
           CLOSE CARI.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
             "* *  KAYIT SiLiNDi  * *  BASKA KAYIT VARSA (E/e) GiR * *"
                LINE 22 POSITION 15.
       HS25.
           ACCEPT CEV LINE 22 POSITION 70 NO BEEP.
           IF CEV = "E" OR "e"  GO SILME.
           GO H1.
       ISME.
           MOVE ISME33 TO ISME-NO
           OPEN INPUT ISME.
           READ ISME RECORD KEY ISME-NO INVALID KEY    CLOSE ISME
                MOVE 0 TO SW  GO ISME1.
           CLOSE ISME.
      *    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY ISME-AD LINE 1 POSITION 29 CONTROL CONTROL-VALUE.
           MOVE ISME-AD TO Z-ISME.
       ISME1.

       KAYIT-S.
           DISPLAY " " LINE 25 ERASE EOS
             " <ENTER> Bilgi Kayçt , <Esc> Vazgeáme     < > "
                    LINE 25 POSITION 15 REVERSE low.
           ACCEPT CEVAP LINE 25 POSITION 58 LOW
                  PROMPT UPDATE ON EXCEPTION SW  GO H1.
           DISPLAY " " LINE 25 ERASE EOS.
           OPEN I-O SICIL.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           WRITE SICIL-KAYIT INVALID KEY REWRITE SICIL-KAYIT.
           CLOSE SICIL.
           GO ATA1.
       HATA.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           IF HA = "9(" OR "9+"
            DISPLAY "DOSYADA YAPISAL BOZUKLUK VAR. DATA BAKIM YAPIN."
              LINE 23 POSITION 1
            DISPLAY "veya CARI2005.DAT DOSYASI YOK. HATA 9x "
              LINE 24 POSITION 1
             DISPLAY "ENTER' E BASINIZ" LINE 23 POSITION 59
             ACCEPT CEV LINE 23 POSITION 75.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
             LINE 23 POSITION 10
             DISPLAY "ENTER' E BASINIZ" LINE 23 POSITION 55 
             ACCEPT CEV LINE 23 POSITION 75.
           IF HA = "24" DISPLAY "DISK FULL"
            LINE 22 POSITION 18 REVERSE 
             DISPLAY "ENTER' E BASINIZ" LINE 25 POSITION 55 
             ACCEPT CEV LINE 25 POSITION 75.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 23 POSITION 8 REVERSE BLINK
              DISPLAY "C:\FMUHASE>BAKIM CARI2004.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK 
             DISPLAY "ENTER' E BASINIZ" LINE 25 POSITION 55 
             ACCEPT CEV LINE 25 POSITION 75.
       HATA-A.
           PERFORM HATA.
           IF HA = "23" DISPLAY "   DOSYADA KAYIT BULUNAMADI" 
             LINE 22 POSITION 10.
           DISPLAY "ENTER' E BASINIZ" LINE 22 POSITION 55.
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
             "ENTER'a BASINIZ"  LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE SICIL.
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
           ADD 1 TO Z.     ADD D-MIKTAR(Z)    TO T-MIKTAR.
      *    SUBTRACT D-BORCLANMA(Z) FROM T-MIKTAR
           ADD D-BORCLANMA(Z) TO T-BORC.

       HESAP2.
           ADD 1 TO Z.        ADD D-BORCLANMA(Z) TO T-BORC.
       SON22.
           ADD 1 TO SAT.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
                          "/" LINE SAT POSITION 3 LOW
                    Z-O-AY(J) LINE SAT POSITION 4
                          "/" LINE SAT POSITION 6 LOW
                   Z-O-YIL(J) LINE SAT POSITION 7
                D-ACIKLAMA(J) LINE SAT POSITION 12
      *               I-SAYAC LINE SAT POSITION 25
      *             Z-ADET(J) LINE SAT POSITION 30
                    SAYAC1(J) LINE SAT POSITION 41
                     I-TUR(J) LINE SAT POSITION 51
               Z-BORCLANMA(J) LINE SAT POSITION 52
                  Z-MIKTAR(J) LINE SAT POSITION 66.
           ADD 1 TO J.   MOVE J TO S-SON.
      *    DISPLAY T LINE 2 POSITION 1 LOW
      *    ACCEPT  J LINE 3 POSITION 1 LOW UPDATE.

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

       AKTA.

      *        LKS  Aktarma iáin kullançldç.

      *     OPEN OUTPUT CARI.            CLOSE CARI.
      *    OPEN INPUT H-AKTAR.          OPEN I-O CARI.
       AKP.
           READ H-AKTAR NEXT AT END  GO AA2.
           IF ANA1 = SPACES  GO AKP.
           MOVE ANA1 TO Y-CARI-NO
           COMPUTE BORCLANMA ROUNDED = BORC-B / 1000000
           COMPUTE ODEME-MIKTAR ROUNDED = ALACAK-B / 1000000
           IF BORCLANMA = 0 AND ODEME-MIKTAR = 0 GO AKP.
           MOVE 1 TO I-SAYAC O-AY O-GUN
           MOVE T-YIL4 TO O-YIL     MOVE 0 TO CA-CINS 
           MOVE "GEÄEN YIL DEVRò   " TO C-ACIKLAMA
      *    DISPLAY ANA1     LINE 4 REVERSE.
      *    DISPLAY BORC-B   LINE 5 REVERSE.
      *    DISPLAY ALACAK-B LINE 6 REVERSE.
      *    DISPLAY BORCLANMA    LINE 5 POSITION 19 REVERSE.
      *    DISPLAY ODEME-MIKTAR LINE 6 POSITION 19 REVERSE.
      *    ACCEPT  BORCLANMA  LINE 7 REVERSE UPDATE
      *    REWRITE CARI-KAYIT INVALID KEY WRITE CARI-KAYIT.
           GO AKP.
       AA2.
           CLOSE CARI.           CLOSE H-AKTAR.
           GO ZEMIN.

       SAYFA.
           IF S = 0   MOVE 1 TO S.
      *     IF SAYI2(S) = SPACES   MOVE 1 TO S.
           DISPLAY
                SAYI1(S) LINE 1 POSITION 9  DIZ-AD(S) LINE 2 POSITION 9
      *        DIZ-SOY(S) LINE 2 POSITION 25
           MOVE SAYI1(S) TO S-SIRA-NO1 S-SIRA-NO 
           MOVE SAYI2(S) TO O-SIRA3
           PERFORM ACIL THRU AK.
       SICIL-OKU1.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY   CLOSE SICIL
                INITIALIZE S-AD S-SOY
             DISPLAY "                        "
                 LINE 1 POSITION 9 CONTROL CONTROL-VALUE
                   "                        " LINE 2 POSITION 9
                   "          " LINE 1 POSITION 64     GO S-OKU4.
           CLOSE SICIL.
           MOVE S-SIRA-NO TO Z-SIRA-NO
           IF C-CINSI = 1 or 0 DISPLAY "MÅüteri" LINE 1 POSITION 66 low.
           IF C-CINSI = 2 DISPLAY "Satçcç " LINE 1 POSITION 66 low.
           IF C-CINSI = 3 DISPLAY "Banka  " LINE 1 POSITION 66 LOW.
           IF C-CINSI = 4 DISPLAY "Depo   " LINE 1 POSITION 66 LOW.
           DISPLAY Z-SIRA-NO LINE 1 POSITION 9 CONTROL CONTROL-VALUE
             S-AD LINE 2 POSITION 9.
      *      S-SOY LINE 2 POSITION 25.
       S-OKU4.
       P-KALAN.
           DISPLAY "                  " LINE 1 POSITION 62
           DISPLAY "                  " LINE 2 POSITION 62
           IF KALAN > 0 DISPLAY Z-KALAN LINE 2 POSITION 62 CONTROL
                          CONTROL-VALUE LOW
                 ELSE   DISPLAY Z-KALAN LINE 1 POSITION 62 CONTROL
                          CONTROL-VALUE LOW.
       SIL.
           MOVE 0 TO DIZI.
       MENU.
           EXIT PROGRAM.