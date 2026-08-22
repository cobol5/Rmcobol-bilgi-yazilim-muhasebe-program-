      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.       AVANSX.
      *
      *           Bu Program Avans Hareket Kartç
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
           SELECT AVANS ASSIGN TO RANDOM AVANS-DAT
                  ORGANIZATION INDEXED   ACCESS MODE DYNAMIC
                  RECORD KEY AVANS-NO
                  ALTERNATE RECORD KEY ODEME-TARIH WITH DUPLICATES
                  FILE STATUS HA.
           COPY "SABIT1.CBL".
           COPY "END1.CBL".
           COPY "BASLIK1.CBL".
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-AVANS.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-END.CBL".
       COPY "FD-SABIT.CBL".

       FD PRIN  LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM PIC X(196).

       WORKING-STORAGE SECTION.
       1 AVANS-DAT.
         2 PIC X(4)         VALUE "AVAN".
         2 AVANS-YIL1         PIC 9(4).
         2 PIC X(4)         VALUE ".DAT".
       77 AD-SOY2        PIC X(22).
       77 AD-SOY         PIC X(22).
       77 BAS-SATIR      PIC 999.
       77 BAS-SATIR1     PIC 999.
      * 77 TEL            PIC X(9).
       77 T-ALACAK       PIC 9(16)V99.
       77 TT-ALACAK      PIC 9(16)V99.
       77 T-BORC         PIC 9(16)V99.
       77 TT-BORC        PIC 9(16)V99.
       77 ZT-ALACAK      PIC ZZZZZZZ,ZZZ,ZZZZZZ.
       77 ZT-BORC        PIC ZZZZZZ,ZZZ,ZZZZZZ.
       77 ZTT-BORC       PIC ZZZZZ,ZZZ,ZZZZZZ.
       77 J4             PIC 999.
       77 Z-KALAN        PIC ZZZZZ,ZZZ,ZZZ,ZZ9.
       77 KALAN          PIC S9(16)V99.
       77 Z              PIC 9999.
       77 R              PIC 9999.
       77 DUZELT         PIC 9.
      * 77 DIGER          PIC X(9).
       77 K1             PIC 9999.
       77 SICIL-NO2      PIC 9(6).
       77 SICIL-NO       PIC 9(6).
       77 DATE-1         PIC X(6).
       1 TARIH REDEFINES DATE-1.
         2 T1-YIL                PIC 9(2).
         2 T-AY                  PIC 9(2).
         2 T-GUN                 PIC 9(2).
       1 T-YIL.
         2 TX-YIL1                PIC 9(2).
         2 TX-YIL2                PIC 9(2).

       1 ADI-K.
         2 KARSILAS    PIC X     OCCURS 15 TIMES.
       1 ADI.
         2 AAA         PIC X     OCCURS 24 TIMES.
       1 ASAYI.
         2 SAYI1       PIC X(8)  OCCURS 200 TIMES.
         2 Z-SIRA      PIC Z(5)  OCCURS 200 TIMES.
       1 DIZ-AD-SOY.
         2 DIZ-SOY     PIC X(13) OCCURS 200 TIMES.
       1 DIZ-AD-SOY1.
         2 DIZ-AD      PIC X(13) OCCURS 200 TIMES.

       1 END-SON.
         2         PIC X(4) VALUE "A11".
         2         PIC X(4) VALUE ".IDX".

       1 DIZI.
         2 I-TUR          PIC X         OCCURS 300 TIMES.
         2 D-O-GUN        PIC 99        OCCURS 300 TIMES.
         2 D-O-YIL        PIC 9999      OCCURS 300 TIMES.
         2 D-O-AY         PIC 99        OCCURS 300 TIMES.
         2 D-ACIKLAMA     PIC X(35)     OCCURS 300 TIMES.
         2 D-ALACAK       PIC 9(14)     OCCURS 300 TIMES.
         2 Y-SAYAC        PIC 999       OCCURS 300 TIMES.
         2 D-BORCLANMA    PIC 9(14)     OCCURS 300 TIMES.

       1 DIZI2.
         2 Z-O-GUN        PIC ZZ                OCCURS 300 TIMES.
         2 Z-O-AY         PIC ZZ                OCCURS 300 TIMES.
         2 Z-O-YIL        PIC ZZZZ              OCCURS 300 TIMES.
         2 Z-C-ACIKLAMA   PIC X(35)             OCCURS 300 TIMES.
         2 Z-ALACAK       PIC ZZZZZ,ZZZ,ZZZZZZ  OCCURS 300 TIMES.
         2 Z-BORCLANMA    pIC ZZZZZ,ZZZ,ZZZZZZ  OCCURS 300 TIMES.

       77 HATA-PRINT     PIC XX.
       77 K              PIC 9999.
       77 K4             PIC 9999.
       77 K5             PIC 9999.
       77 KK             PIC 9999.
       77 T              PIC 9999.
       77 I              PIC 9999.
       77 II             PIC 9999.
       77 J              PIC 9999.
       77 JJ             PIC 9999.
       77 J-1            PIC 9999.
       77 S              PIC 9999.
       77 Z-S            PIC ZZZZ.
       77 S-SON          PIC 9999.
       77 ISLETME-NO1    PIC 9(4).
       77 AVANS-TOPLAM   PIC 9(4).
       77 Z-DEVIR-BORC   PIC ZZZZ,ZZZ,ZZZZZZ.ZZ.
       77 TT-BAKIYE      PIC  S9(14).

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
       77 SICIL-NO1      PIC 999999.
       77 Y-SIRA-NO      PIC 999999.
       77 Z-SIRA-NO      PIC Z(6).
       77 O-GUN2          PIC 99.
       77 O-YIL2          PIC 9.
       77 KID-GOSTERGE2   PIC 9(4).
       77 UCRET2          PIC 9(10).
       77 S-SIRA-NO1      PIC X(8).
       1 BOS             PIC X VALUE " ".
       77 KULLAN-AVANS    PIC 99.
       77 KALAN-AVANS     PIC 99.
       77 S-AVANS-SAYAC2  PIC 99.
       77 AKCIZ2          PIC X(234) VALUE ALL "H:".
       77 KIMLIK-NO1      PIC 9(4).

       1 SAT1.
         2 PIC X       VALUE "".
         2 Z-BASLIK1   PIC X(30).

       1 SAT2.
         2 PIC X(37)  VALUE "          ".
         2 PIC X(28)  VALUE "AVANS HAREKET KARTI".

       1 SAT3.
         2 PIC X(20)  VALUE "Cari Hesap Adç :".
         2 Z-SOY      PIC X(12).
         2 Z-ADI      PIC X(14).
         2 PIC X(22)   VALUE ALL SPACES.
         2 PIC X(8)    VALUE "Sayfa : ".
         2 Z-SAYFA     PIC Z(3).

       1 SAT5.
         2 PIC X(48) VALUE
          "⁄ƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒ".
         2 PIC X(61) VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒø".

       1 SAT9.
         2 PIC X(55) VALUE
          "≥            ≥                            ≥    ".
         2 PIC X(61) VALUE  "      ≥                 ≥".

       1 SAT7.
         2 PIC X(47) VALUE
          "≥    Tarihi  ≥ Aáçklama                   ≥    ".
         2 PIC X(61) VALUE  "     Borá     ≥       Alacak    ≥".

       1 SATIR-A.
         2      Z-BIT-YIL      PIC ZZ.
         2      PIC X(4)       VALUE "|   ".
         2      Z-KALAN-AVANS  PIC ZZ.
         2      PIC X(5)       VALUE "  |  ".
         2      PIC X(5)       VALUE "    |".

       77 AL             PIC X(13).
       77 AAAA           PIC 99.
       77 AA             PIC 99.
       77 SATIR-SAYISI   PIC 99999.
       77 Z-DONEM        PIC Z(4).
       1 SATIR12.
        2 PIC X(48)  VALUE
         "√ƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒ".
        2 PIC X(61)  VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒ≈ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¥".

       1 SATIR13.
         2               PIC X(2) VALUE "≥ ".
         2 Z-O-GUN1      PIC ZZ.
         2               PIC X    VALUE  "/".
         2 Z-O-AY1       PIC ZZ.
         2               PIC X    VALUE  "/".
         2 Z-O-YIL1      PIC ZZZZ.
         2               PIC XX   VALUE  " ≥".
         2 Z-C-ACIKLAMA1 PIC X(28).
         2               PIC X    VALUE  "≥".
         2 Z-BORC1       PIC ZZZZZZZ,ZZZ,ZZZZZZ.
         2               PIC X    VALUE  "≥".
         2 Z-ALACAK1     PIC ZZZZZZ,ZZZ,ZZZZZZ.
         2               PIC XX   VALUE "≥ ".

       1 SATIR131.
         2               PIC X(2)   VALUE "≥ ".
         2               PIC X(9)   VALUE  "Bakiye : ".
         2 ZT-BAKIYE     PIC ZZZZZZZ,ZZZ,ZZZZZZ.
         2 BAKIYE-TUR    PIC BXB.
         2               PIC X(11)   VALUE  "≥ Toplam : ".
         2 ZT-BORC1      PIC ZZZZZZZ,ZZZ,ZZZZZZ.
         2               PIC X      VALUE  "≥".
         2 ZT-ALACAK1    PIC ZZZZZZ,ZZZ,ZZZZZZ.
         2               PIC XX     VALUE "≥ ".

       1 SATIR14.
         2 PIC X(54) VALUE
          "≥                         ≥     ≥      ≥      ≥      ≥".
         2 PIC X(61) VALUE
          "            ≥            ≥             ≥".

       1 SATIR15.
         2 PIC X(48) VALUE
          "¿ƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒ".
         2 PIC X(61) VALUE
           "ƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒŸ".

       1 TARIH.
         2 YIL      PIC 99.
         2 SILES1   PIC X.
         2 AY       PIC 99.
         2 SILES2   PIC X.
         2 GUN      PIC 99.

       77 AKCIZ2    PIC X(79) VALUE ALL "-".
       77 AL        PIC X(12).
      * 77 C-CINSI     PIC 9.

       COPY "RENK.CBL".
      *LINKAGE SECTION.
       77 DEMO  PIC 99.
       PROCEDURE DIVISION .
      *PROCEDURE DIVISION USING DEMO.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON AVANS SICIL
                   PRIN ENDLESS BILGI BASLIK.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           ACCEPT DATE-1 FROM DATE.
           MOVE T-GUN   TO N
           MOVE 20      TO TX-YIL1.    MOVE T1-YIL  TO TX-YIL2.
           MOVE 18 TO SATIR-SAYISI.    MOVE 1 TO C-CINSI.
           MOVE T-YIL  TO CAL-YIL AVANS-YIL1.
           MOVE 5 TO BAS-SATIR.
       H2.
           OPEN INPUT BASLIK.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\SBORDRO>BAKIM CBIL.LBR YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           READ BASLIK NEXT AT END  GO AL.
       AL.
           CLOSE BASLIK.

           OPEN INPUT AMIR.
           MOVE 1 TO AMIR-KEY.
           READ AMIR RECORD KEY AMIR-KEY.
           CLOSE AMIR.

       BIL.
           OPEN INPUT BILGI.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
             DISPLAY "C:\SBORDRO>BAKIM BILGI.DAT Yazçn ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           IF HA = "35"  GO BIL2.
       OKU.
           READ BILGI NEXT AT END  GO BIL2.
           GO OKU.
       BIL2.
           CLOSE BILGI.
           MOVE CAL-YIL TO AVANS-YIL1
      *    ACCEPT AVA-YIL1  LINE 1 POSITION 14 REVERSE UPDATE .
      *    ACCEPT AVA-SEZON LINE 2 POSITION 14 REVERSE UPDATE .
***********

      *    OPEN INPUT SICIL.
           MOVE 0 TO S R
      *    INITIALIZE ASAYI  DIZ-AD-SOY  DIZ-AD-SOY1. 
      *    IF S-SIRA-NO = 0 MOVE 1 TO S-SIRA-NO.
      *    START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY GO HATA.
      *R-OKU.
      *    READ SICIL NEXT AT END MOVE 0 TO R CLOSE SICIL  GO RON.
      *    IF S-SIRA-NO = 0  GO R-OKU.
      *    ADD 1 TO S.
      *    IF S > 1500    CLOSE SICIL   MOVE 0 TO R   GO RON.
      *    MOVE S-SIRA-NO TO SAYI1(S)  Z-SIRA(S).
      *    MOVE S-SOY     TO DIZ-SOY(S).
      *    MOVE S-AD      TO DIZ-AD(S).
      *    MOVE C-CINSI   TO D-CINS(S).
      *    GO R-OKU.
      *RON.
      *    CLOSE SICIL.           MOVE 0 TO S.
      *    ACCEPT DIZ-AD(2)  LINE 2 POSITION 14 REVERSE UPDATE.
************
           MOVE 0 TO DEMO.
           OPEN INPUT AVANS.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
               LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\SBORDRO>BAKIM AVANS.DAT YAZIN ve Enter."
               LINE 23 POSITION 8 REVERSE BLINK
                  ACCEPT CEV LINE 23 POSITION 78 LOW.
           MOVE 1 TO SAYAC.
           IF HA = "35"  CLOSE AVANS   OPEN OUTPUT AVANS
                         CLOSE AVANS   OPEN I-O    AVANS   GO ALL1.
       ALL1.
           CLOSE AVANS.

           PERFORM SIRA-NO THRU SON.
           MOVE BASLIK1 TO Z-BASLIK1.
           MOVE SPACES TO S-SIRA-NO1 ADI.      MOVE 0 TO S
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
       AL2.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " AVANS HAREKET KARTI " LINE 1 POSITION
               31 reverse CONTROL CONTROL-VALUE.
       AL1.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY "PersonelKod:       "
                   LINE 1 POSITION 1 low CONTROL CONTROL-VALUE
                 "       Adç :               " LINE 2 POSITION 1  low
                 "    Soyadç :               " LINE 3 POSITION 1  low
               "Bakiye Alacak:               " LINE 2 POSITION 46 low
               "Bakiye Borá  :               " LINE 3 POSITION 46 low.
       AL3.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY
           "          ≥                               ≥Avans≥         
      -"    ≥               " LINE 4 POSITION 1 REVERSE 
             CONTROL CONTROL-VALUE
           "  Tarih   ≥   Aáçklama                    ≥ TÅr ≥     BORÄ  
      -"    ≥     ALACAK    " LINE 5 POSITION 1 REVERSE 
             CONTROL CONTROL-VALUE.
           MOVE 1 TO SAYFA1 Z-SAYFA1 SW.

       BASLA.
           IF SW = 68  ADD 1 TO S                PERFORM SAYFA.
           IF SW = 67  SUBTRACT 1 FROM S         PERFORM SAYFA.
           IF SW = 9   MOVE SPACES TO S-AD       GO SIRA-NO.
           IF SW = 19  CALL "AKTA"   CANCEL "AKTA" MOVE 0 TO SW..
           IF SW = 53  MOVE 0      TO Sw         GO HH1.
           IF SW = 10  MOVE SPACES TO S-SIRA-NO  GO SIRA-NO.
           IF SW = 27  OR 0    MOVE 0 TO SW    GO MENU.
       H1.
           INITIALIZE DIZI  DIZI2.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           IF SW = 9 MOVE 4 TO NEY  MOVE 0 TO SW 
                     MOVE 1 TO S    GO SIRA-NO.
           DISPLAY " " LINE 25 ERASE EOS CONTROL CONTROL-VALUE
                 SPACE SIZE 79 LINE 25 POSITION 1
           "<F9>AdSçralç Liste, <F10>Liste, <PageDown>SonrakiPersonel, <
      -"PageUp>ôncekiPers " LINE 25 POSITION 1.
           INITIALIZE AVANS-NO.

           ACCEPT S-SIRA-NO1 LINE 1 POSITION 14 PROMPT UPDATE REVERSE
             CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION SW   GO BASLA.
       HH1.
           IF DEMO = 0   GO SICIL-OKU.
           IF DEMO = 1 AND ( S-SIRA-NO1 = 1 OR 2 OR 3 )
               NEXT SENTENCE      ELSE     GO H1.
           IF S-SIRA-NO1 = SPACES GO S6.
       SICIL-OKU.
      *    ACCEPT S-SIRA-NO1 LINE 2 POSITION 14 PROMPT UPDATE REVERSE
           MOVE S-SIRA-NO1 TO S-SIRA-NO SICIL-NO  Y-AVANS-NO.
           OPEN INPUT SICIL.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                    LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\SBORDRO>BAKIM AVANS.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           IF HA = "35" GO S6.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY CLOSE SICIL
              MOVE SPACES TO S-AD TEL  DIGER       MOVE 0 TO C-CINSI
              DISPLAY S-AD LINE 2 POSITION 14 LOW CONTROL CONTROL-VALUE
                     S-SOY LINE 3 POSITION 14 LOW CONTROL CONTROL-VALUE
                  "                     " LINE 2 POSITION 60 
                  "                     " LINE 3 POSITION 60  GO S6.
           CLOSE SICIL.

           DISPLAY S-SIRA-NO1 LINE 1 POSITION 14 LOW CONTROL
                 CONTROL-VALUE
             S-AD LINE 2 POSITION 14 LOW CONTROL CONTROL-VALUE
            S-SOY LINE 3 POSITION 14 LOW CONTROL CONTROL-VALUE.
       S-OKU.
       S5.
           IF SW = 8  MOVE 1 TO DUZELT  GO S6.
           GO BAS.
       S6.
           IF SW = 9 MOVE 5 TO NEY MOVE 0 TO SW GO SIRA-NO.
           DISPLAY " " LINE 25 ERASE EOS
             "      Adç Yazçnçz .... " LINE 24 POSITION 20
             "<F9> òsim Sçralç Liste(òlk Harfi Belirt)."
                  LINE 25 POSITION 1 REVERSE LOW.
           ACCEPT S-AD LINE 2 POSITION 14 PROMPT UPDATE NO BEEP
                  ON EXCEPTION SW  GO H1.
           MOVE 1 TO K.           MOVE S-AD TO ADI.
           PERFORM BUYUK 14 TIMES.
           DISPLAY ADI LINE 2 POSITION 14 LOW.
           MOVE ADI TO S-AD.
       S7.
           PERFORM SAYFA.
           DISPLAY " " LINE 24 ERASE EOS
           ACCEPT S-SOY LINE 3 POSITION 14 PROMPT UPDATE NO BEEP
                  ON EXCEPTION SW
                  DISPLAY SPACES SIZE 79 LINE 24  GO S6.
           IF S-SOY = "           " GO S6.
           MOVE 1 TO K.           MOVE S-SOY TO ADI.
           PERFORM BUYUK 16 TIMES.       MOVE ADI TO S-SOY
           DISPLAY S-SOY LINE 3 POSITION 14 LOW.
           MOVE ADI TO S-SOY.
           IF S-SIRA-NO1 NOT = SPACES   GO H8.
      *     ACCEPT S-SIRA-NO LINE 15 UPDATE.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-AD INVALID KEY CLOSE SICIL  GO BASLA.
           MOVE S-SIRA-NO TO S-SIRA-NO1.
           IF S-SIRA-NO1 = SPACES GO BASLA.
           CLOSE SICIL.
           DISPLAY S-SIRA-NO1 LINE 1 POSITION 14 CONTROL CONTROL-VALUE
                        S-AD LINE 2 POSITION 14
                       S-SOY LINE 3 POSITION 14.
************
       H8.
           MOVE S-SIRA-NO1 TO S-SIRA-NO SICIL-NO  Y-AVANS-NO.
           OPEN I-O SICIL.
           REWRITE SICIL-KAYIT INVALID WRITE SICIL-KAYIT.
       HB22.
           CLOSE SICIL.
           DISPLAY 
             "   PERSONEL KAYIT YAPILDI   !!... " LINE 23 POSITION 21
             REVERSE  BEEP.
********************************************
       BAS.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
       ACIL.
           DISPLAY " " LINE 6 ERASE EOS
           MOVE 0 TO TT-BORC T-BORC KALAN TT-BORC T-ALACAK.
           OPEN INPUT AVANS.
           IF HA = "35" CLOSE AVANS   OPEN OUTPUT AVANS
                        CLOSE AVANS   OPEN I-O    AVANS
             DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
                 "<F1> Kayçt " LINE 25 POSITION 1 REVERSE low  GO AK.
           START AVANS KEY NOT LESS THAN AVANS-NO INVALID KEY
             DISPLAY " YENò KAYIT " LINE 25 POSITION 30 REVERSE
             INITIALIZE AA DIZI DIZI2 TT-BORC T-BORC KALAN TT-BORC
             T-ALACAK
            DISPLAY " " LINE 6 POSITION 1 ERASE EOS CLOSE AVANS  GO AK.
           MOVE 1 TO SAYAC J   AA.
           MOVE 0 TO T-ALACAK T-BORC I SON-SAYAC
           MOVE BAS-SATIR TO SAT.
           COMPUTE SAT4 = SAT + 1.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
       S-OKU2.
           READ AVANS NEXT AT END  GO DEVAM.
           IF I > 299  GO DEVAM.
           IF Y-AVANS-NO = S-SIRA-NO1   NEXT   SENTENCE  ELSE  GO DEVAM.
       I-OKU.
           ADD  1            TO I SON-SAYAC.
           MOVE SAYAC        TO Y-SAYAC(I)     
           MOVE O-GUN        TO Z-O-GUN(I)      D-O-GUN(I)
           MOVE O-AY         TO Z-O-AY(I)       D-O-AY(I)
           MOVE O-YIL        TO D-O-YIL(I)      Z-O-YIL(I)
           MOVE C-ACIKLAMA   TO Z-C-ACIKLAMA(I) D-ACIKLAMA(I)
           MOVE ODEME-ALACAK TO Z-ALACAK(I)     D-ALACAK(I)
           MOVE BORCLANMA    TO D-BORCLANMA(I)  Z-BORCLANMA(I)
           MOVE IS-TUR       TO I-TUR(I).
           ADD D-ALACAK(I)   TO T-ALACAK.
           ADD D-BORCLANMA(I) TO T-BORC.
           GO S-OKU2.
       DEVAM.
           CLOSE AVANS.
       SON2.
           ADD 1 TO SAT.
           IF I < J OR J > 300
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40  GO AK.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  LOW 
                          "/" LINE SAT POSITION 3  LOW
                    Z-O-AY(J) LINE SAT POSITION 4  LOW 
                          "/" LINE SAT POSITION 6  LOW
                   Z-O-YIL(J) LINE SAT POSITION 7  LOW
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12 LOW
                     I-TUR(J) LINE SAT POSITION 47 LOW
                            J LINE 25  POSITION 21 LOW
                   Y-SAYAC(J) LINE 25  POSITION 21 LOW
               Z-BORCLANMA(J) LINE SAT POSITION 49 LOW
                  Z-ALACAK(J) LINE SAT POSITION 65 LOW.
           ADD 1 TO J.
       SIRA1.
           IF SAT > 22 MOVE 4 TO SAT   GO AK.
           GO SON2.
        AK.
           MOVE J TO S-SON.          SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J L.          MOVE SATIR-SAYISI TO SON SONZ.
           COMPUTE SON-1  = SON  - 1.    COMPUTE SONZ-1 = SONZ - 1.
           MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.    MOVE 0 TO SAT.
           COMPUTE KALAN = T-BORC - T-ALACAK
           MOVE KALAN    TO Z-KALAN
           MOVE T-ALACAK TO ZT-ALACAK
           PERFORM P-KALAN
           MOVE TT-BORC TO ZTT-BORC
           IF KALAN = 0 AND T-ALACAK > 0
             DISPLAY " BORÄ BòTTò !. " LINE 24 POSITION 30 LOW BLINK.
           DISPLAY ZT-ALACAK LINE 24 POSITION 63 REVERSE
                   CONTROL CONTROL-VALUE.
           MOVE T-BORC TO ZT-BORC
           DISPLAY ZT-BORC LINE 24 POSITION 46 REVERSE.
       Z3.
           DISPLAY " " LINE 25 ERASE EOS
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           IF L > 9   MOVE J TO J-1   MOVE 1 TO L   ADD 1 TO K J.
           COMPUTE SAT = K + BAS-SATIR.
           MOVE SAYFA1 TO Z-SAYFA1.
           DISPLAY J LINE 24 POSITION  1 REVERSE CONTROL CONTROL-VALUE
           DISPLAY Y-SAYAC(J)  LINE 24 POSITION 7 REVERSE LOW.
           GO 1 2 3 4 5 6 7 DEPENDING L.
****************
       1.
           MOVE 0 TO SW.               MOVE 1 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            "<F1> Kayçt, <F2> Yaz, <F6> Tekrarla "
            LINE 25 POSITION 1  REVERSE low.
           IF D-O-GUN(J) = 0  MOVE T-GUN TO D-O-GUN(J).
           ACCEPT D-O-GUN(J) LINE SAT POSITION 1 UPDATE NO BEEP 
                  CONTROL CONTROL-VALUE REVERSE  ON EXCEPTION SW
                  MOVE D-O-GUN(J) TO Z-O-GUN(J)
                  DISPLAY Z-O-GUN(J) LINE SAT POSITION 1 LOW   GO YON.
           MOVE D-O-GUN(J) TO Z-O-GUN(J) 
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1 LOW.
           IF DEMO = 0 GO 2.
           IF DEMO = 1 AND (S-SIRA-NO1 = 1 OR 2 OR 3) NEXT SENTENCE
                    ELSE     GO H1.
       2.
           MOVE 0 TO SW.                 MOVE 2 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            "<F1> Kayçt, <F2> Yaz, <F6> Tekrarla "
                LINE 25 POSITION 1 REVERSE low.
           IF D-O-AY(J) = 0  MOVE T-AY TO D-O-AY(J).
           ACCEPT D-O-AY(J) LINE SAT POSITION 4 UPDATE NO BEEP 
                  REVERSE  ON EXCEPTION SW
              MOVE D-O-AY(J) TO Z-O-AY(J)
             DISPLAY Z-O-AY(J) LINE SAT POSITION 4  LOW   GO YON.
           MOVE D-O-AY(J) TO Z-O-AY(J) 
           DISPLAY Z-O-AY(J) LINE SAT POSITION 4  LOW.
       3.
           MOVE 0 TO SW.          MOVE 3 TO L.
           IF D-O-YIL(J) = 0 MOVE T-YIL TO D-O-YIL(J).
           ACCEPT D-O-YIL(J) LINE SAT POSITION 7 UPDATE NO BEEP 
              REVERSE  ON EXCEPTION SW
              MOVE D-O-YIL(J) TO Z-O-YIL(J)
              DISPLAY Z-O-YIL(J) LINE SAT POSITION 7  LOW    GO YON.
           MOVE D-O-YIL(J) TO Z-O-YIL(J).
           DISPLAY Z-O-YIL(J) LINE SAT POSITION 7  LOW.
       4.
           MOVE 0 TO SW.           MOVE 4 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            "<F1> Kayçt, <F2> Yaz, <F6> Tekrarla "
                LINE 25 POSITION 1 REVERSE low.
           ACCEPT D-ACIKLAMA(J) LINE SAT POSITION 12 UPDATE NO BEEP
                REVERSE  ON EXCEPTION SW
               MOVE D-ACIKLAMA(J) TO Z-C-ACIKLAMA(J)
               DISPLAY Z-C-ACIKLAMA(J) LINE SAT POSITION 12 LOW  GO YON.
           MOVE D-ACIKLAMA(J) TO Z-C-ACIKLAMA(J).
           DISPLAY Z-C-ACIKLAMA(J) LINE SAT POSITION 12 LOW. 

       5.
           MOVE 1 TO SAYFA1 Z-SAYFA1 SW.
           MOVE 0 TO SW.    MOVE 5 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             " <N> Nakit, <C> Äek, <S> Senet, <F> Fatura " 
                LINE 25 POSITION 1   REVERSE low.
           ACCEPT I-TUR(J) LINE SAT POSITION 47 UPDATE NO BEEP
                 REVERSE  ON EXCEPTION SW
               IF I-TUR(J) = SPACES MOVE "N" TO I-TUR(J) IS-TUR END-IF
               DISPLAY I-TUR(J) LINE SAT POSITION 47 LOW
               MOVE I-TUR(J) TO IS-TUR              GO YON.
           IF   I-TUR(J) = SPACES   MOVE "N" TO I-TUR(J) IS-TUR.
           MOVE I-TUR(J) TO IS-TUR.
           DISPLAY I-TUR(J) LINE SAT POSITION 47 LOW.

       6.
           MOVE 0 TO SW.           MOVE 6 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            "<F1> Kayçt, <F2> Yaz, <F6> Tekrarla "
                LINE 25 POSITION 1 REVERSE low.

           ACCEPT D-BORCLANMA(J) LINE SAT POSITION 51 UPDATE NO BEEP 
              REVERSE  ON EXCEPTION SW
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J)
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 49  LOW
              MOVE 0 TO T-BORC T-ALACAK Z
              PERFORM HESAP J TIMES
              MOVE T-BORC TO ZT-BORC
              DISPLAY ZT-BORC LINE 24 POSITION 45 REVERSE    GO YON.
           MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J).
           DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 49 LOW 
           MOVE 0 TO T-BORC T-ALACAK Z
           PERFORM HESAP J TIMES
           MOVE T-BORC TO ZT-BORC
           DISPLAY ZT-BORC LINE 24 POSITION 45 REVERSE .
       7.
           MOVE 0 TO SW.           MOVE 7 TO L.                  
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            "<F1> Kayçt, <F2> Yaz, <F6> Tekrarla, <F7> Yer Deßiü
      -" "  LINE 25 POSITION 1 REVERSE low.
           ACCEPT D-ALACAK(J) LINE SAT POSITION 67 UPDATE NO BEEP
              REVERSE  ON EXCEPTION SW
              MOVE D-ALACAK(J) TO Z-ALACAK(J)
              DISPLAY Z-ALACAK(J) LINE SAT POSITION 65 LOW
              MOVE 0 TO T-BORC T-ALACAK Z
              PERFORM HESAP J TIMES
              MOVE T-ALACAK TO ZT-ALACAK
              DISPLAY ZT-ALACAK LINE 24 POSITION 63 REVERSE   GO YON.
   
           MOVE D-ALACAK(J) TO Z-ALACAK(J)
           DISPLAY Z-ALACAK(J) LINE SAT POSITION 65  LOW.
           MOVE 0 TO T-BORC T-ALACAK Z           MOVE J TO JJ.   
           PERFORM HESAP J TIMES
           COMPUTE KALAN = T-BORC - T-ALACAK
           MOVE KALAN TO Z-KALAN
           MOVE T-ALACAK TO ZT-ALACAK
           PERFORM P-KALAN
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
           DISPLAY ZT-ALACAK LINE 24 POSITION 63 REVERSE .
           MOVE 0 TO SW     MOVE 1 TO L.         GO KAYIT.
       YON.
           DISPLAY SAT LINE 25 POSITION 75 REVERSE.
           IF DEMO = 0 GO YON2.
           IF DEMO = 1 AND (S-SIRA-NO1 = 1 OR 2 OR 3) NEXT SENTENCE
                    ELSE  GO H1.
       YON2.
           COMPUTE SAT11  = SAT + 1
           IF SW = 1  MOVE 1 TO JJ  MOVE 0 TO SW GO KAYIT.
           IF SW = 2  GO YAZICI.
           IF SW = 8  GO SILME.
      *    IF SW = 19  CALL "AKTA"   CANCEL "AKTA" MOVE 0 TO SW   GO Z3.
           IF SW = 27 OR 0   MOVE 0 TO SW   GO H1.
           IF SW = 67 GO YUK-PEC3.
           IF SW = 68 GO AS-PEC3.
           IF SW = 52 AND SAT = 6           AND   J  NOT = 1
              MOVE BAS-SATIR TO SAT
              SUBTRACT 1 FROM J GIVING T    MOVE T TO J
              PERFORM SON22 18 TIMES        MOVE T TO J     GO Z3.
           IF SW = 52 AND J = 1  GO H1.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 AND SAT > 22
              MOVE BAS-SATIR TO SAT     SUBTRACT 17 FROM J
              PERFORM SON-2 18 TIMES    GO Z3.

           IF SW = 13 AND SAT = 23 AND L = 9
              MOVE BAS-SATIR TO SAT SUBTRACT 17 FROM J
              PERFORM SON-2 18 TIMES   MOVE 1 TO L        GO Z3.
           IF SW = 53 GO ASAGI2.
           IF J NOT = 1 AND SW = 6  COMPUTE J4 = J - 1  PERFORM TEKRAR
              GO Z3.
           IF SW = 7 AND D-BORCLANMA(J) NOT = 0
              MOVE D-BORCLANMA(J) TO D-ALACAK(J)
              MOVE 0 TO D-BORCLANMA(J)
              MOVE D-ALACAK(J) TO Z-ALACAK(J)
              DISPLAY Z-ALACAK(J) LINE SAT POSITION 65
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J)
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 49   GO Z3.
           IF SW = 7 AND D-ALACAK(J) NOT = 0
              MOVE D-ALACAK(J) TO D-BORCLANMA(J)
              MOVE 0 TO D-ALACAK(J)
              MOVE D-ALACAK(J) TO Z-ALACAK(J)
              DISPLAY Z-ALACAK(J) LINE SAT POSITION 65
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J)
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 49    GO Z3.
           IF SW = 13    COMPUTE J3 = J + 1   ADD 1 TO L     GO Z3.
           IF SW = 56 OR 4  ADD 1 TO L  GO Z3.
           IF SW = 65 AND L = 1   MOVE 5 TO L   GO Z3.
           IF SW = 57 OR 3   SUBTRACT 1 FROM L  GO Z3.
           GO 1.
       ASAGI2.
           IF K > SON-1  MOVE SON TO K     ELSE     ADD 1 TO K J.
           GO Z3.
       YUKARI2.
           IF K < 2      MOVE 1 TO K       ELSE     SUBTRACT 1 FROM K J.
           GO Z3.
       YUK-PEC3.
           IF J < 20  MOVE BAS-SATIR TO SAT N   MOVE 1 TO T J
                      PERFORM SON2A SATIR-SAYISI TIMES
                      MOVE T TO J   MOVE 1 TO N K       GO Z3.
           MOVE BAS-SATIR TO SAT N
           SUBTRACT SATIR-SAYISI FROM J GIVING T
           MOVE T TO J    PERFORM SON2A SATIR-SAYISI TIMES 
           MOVE T TO J    MOVE 1 TO N K           GO Z3.
       AS-PEC3.
           MOVE 0 TO SW.
           MOVE BAS-SATIR TO SAT.     MOVE J TO T     MOVE S-SON TO J
           PERFORM SON2A SATIR-SAYISI TIMES
           ADD SATIR-SAYISI TO T      MOVE T TO J     GO Z3.
       SON2A.
           ADD 1 TO SAT.
      *     MOVE D-O-GUN(J)     TO Z-O-GUN(J).
      *     MOVE D-O-AY(J)      TO Z-O-AY(J).
      *     MOVE D-ACIKLAMA(J)  TO Z-C-ACIKLAMA(J).
      *     MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J).
      *     MOVE D-ALACAK(J)    TO Z-ALACAK(J).
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  LOW 
                          "/" LINE SAT POSITION 3  LOW
                    Z-O-AY(J) LINE SAT POSITION 4  LOW 
                          "/" LINE SAT POSITION 6  LOW
                   Z-O-YIL(J) LINE SAT POSITION 7  LOW
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12 LOW 
                     I-TUR(J) LINE SAT POSITION 47 LOW
                            J LINE 25  POSITION 40 LOW
                   Y-SAYAC(J) LINE 25  POSITION 44 LOW
               Z-BORCLANMA(J) LINE SAT POSITION 49 LOW 
                  Z-ALACAK(J) LINE SAT POSITION 65 LOW.
           ADD 1 TO J.    MOVE J TO S-SON.

       TEKRAR.
           IF L = 1 MOVE D-O-GUN(J4)     TO D-O-GUN(J) Z-O-GUN(J).
           IF L = 2 MOVE D-O-AY(J4)      TO D-O-AY(J)  Z-O-AY(J).
           IF L = 4 MOVE D-ACIKLAMA(J4)  TO D-ACIKLAMA(J)
                                          Z-C-ACIKLAMA(J).
           IF L = 5 MOVE I-TUR(J4)       TO IS-TUR.
           IF L = 6 MOVE D-BORCLANMA(J4) TO D-BORCLANMA(J)
                         Z-BORCLANMA(J).
           IF L = 7 MOVE D-ALACAK(J4)    TO D-ALACAK(J) Z-ALACAK(J).
           IF L NOT = 7   ADD 1 TO L.
           PERFORM GORUN.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
                          "/" LINE SAT POSITION 3 LOW
                    Z-O-AY(J) LINE SAT POSITION 4
                          "/" LINE SAT POSITION 6 LOW
                   D-O-YIL(J) LINE SAT POSITION 7 
                     I-TUR(J) LINE SAT POSITION 47
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12
               Z-BORCLANMA(J) LINE SAT POSITION 49
                  Z-ALACAK(J) LINE SAT POSITION 65.
       KONTROL.
      *     PERFORM ACIL THRU HD33.
       KONT.
           ADD 1 TO I.
       KAYIT.
           DISPLAY SPACE LINE 25 ERASE EOS
             "  KAYIT YAPILIYOR..  " LINE 25 POSITION 25 BLINK.
           MOVE 0 TO II
           OPEN I-O AVANS.
       HD321.
           ADD 1 TO II.
           IF D-O-YIL(II) = 0  GO HD33.
       HDD.
           MOVE II TO SAYAC
           MOVE S-SIRA-NO1      TO Y-AVANS-NO
           MOVE D-O-GUN(II)     TO O-GUN
           MOVE D-O-AY(II)      TO O-AY      
           MOVE D-O-YIL(II)     TO O-YIL     
           MOVE D-ACIKLAMA(II)  TO C-ACIKLAMA
           MOVE D-ALACAK(II)    TO ODEME-ALACAK.
           MOVE D-BORCLANMA(II) TO BORCLANMA.
      *    ACCEPT AVANS-KAYIT LINE 23 UPDATE.
           MOVE S-SIRA-NO1 TO Y-AVANS-NO Y-AVANS-NO2.
           WRITE AVANS-KAYIT INVALID KEY REWRITE AVANS-KAYIT.
           GO HD321.
       HD33.
      *    ACCEPT SAYAC LINE 24 UPDATE.
           CLOSE AVANS.
       HD34.
      *    IF SAT = 23 
      **      MOVE BAS-SATIR TO SAT SUBTRACT 15 FROM J
      *       PERFORM SON-2 16 TIMES         MOVE 1 TO L.*

      *    IF K > SON-1 MOVE SON TO K  ELSE  ADD 1 TO K J.
           GO Z3.
       IZ-TOP.
           ADD 1 TO I.
       SON-2.
           ADD 1 TO SAT J.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1 LOW
      *            CONTROL CONTROL-VALUE
                           "/" LINE SAT POSITION 3 LOW
                     Z-O-AY(J) LINE SAT POSITION 4 LOW
                           "/" LINE SAT POSITION 6 LOW
                    Z-O-YIL(J) LINE SAT POSITION 7 LOW
               Z-C-ACIKLAMA(J) LINE SAT POSITION 12 LOW
                      I-TUR(J) LINE SAT POSITION 47 LOW
                Z-BORCLANMA(J) LINE SAT POSITION 49 LOW
                   Z-ALACAK(J) LINE SAT POSITION 65 LOW.

       GORUN.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  
                          "/" LINE SAT POSITION 3  LOW
                    Z-O-AY(J) LINE SAT POSITION 4  
                          "/" LINE SAT POSITION 6  LOW
                   D-O-YIL(J) LINE SAT POSITION 7  
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12 
                     I-TUR(J) LINE SAT POSITION 47 
               Z-BORCLANMA(J) LINE SAT POSITION 49 
                  Z-ALACAK(J) LINE SAT POSITION 65.

       YAZICI.
           DISPLAY SPACES LINE 24 ERASE EOS
             "  Dar(A4) Kaßçt Kullançnçz.. " LINE 24 POSITION 2 
             reverse
 
           " PRòNTER HAZIRSA <ENTER> 'A BASIN  , <Esc>_ Vazgeáme "
              LINE 25 POSITION 15 BLINK.
           ACCEPT CEVAP LINE 25 POSITION 76 PROMPT ON EXCEPTION SW
              GO H1.
       HB1.
           MOVE S-AD TO Z-ADI   MOVE S-SOY TO Z-SOY
           MOVE 0    TO SAYFA1
           OPEN OUTPUT PRIN.
       BASS.
           MOVE 7 TO SAT.              MOVE 0 TO SAYFA1.
           PERFORM GOREV.
       T-OKU1.
           ADD 1 TO SAYFA1.            MOVE SAYFA1 TO Z-SAYFA.
           WRITE DOKUM FROM SAT1.      WRITE DOKUM FROM SAT2.
           WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM SAT3.      WRITE DOKUM FROM SAT5.
           WRITE DOKUM FROM SAT7
           WRITE DOKUM FROM SATIR12    ADD 7 TO SAT.
           INITIALIZE TT-BORC TT-ALACAK.
       ZXC.
           MOVE 1 TO SAYAC.
           MOVE S-SIRA-NO1 TO Y-AVANS-NO.
           OPEN INPUT AVANS.
       STAR1.
           START AVANS KEY NOT LESS THAN AVANS-NO INVALID KEY GO HATA-H.
       OKU1.
           READ AVANS NEXT AT END  GO BITTI.
           IF Y-AVANS-NO = S-SIRA-NO1   NEXT SENTENCE   ELSE    GO OKU1.
       EK1.
      
           MOVE O-GUN        TO Z-O-GUN1.
           MOVE O-AY         TO Z-O-AY1.
           MOVE O-YIL        TO Z-O-YIL1.
           MOVE ODEME-ALACAK TO Z-ALACAK(I)   Z-ALACAK1.
           MOVE BORCLANMA    TO Z-BORC1.
           MOVE C-ACIKLAMA   TO Z-C-ACIKLAMA1
           ADD  ODEME-ALACAK TO TT-ALACAK
           ADD  BORCLANMA    TO TT-BORC.

           WRITE DOKUM FROM SATIR13
      *.      WRITE DOKUM FROM SAT9.
           ADD 1 TO SAT.
           IF SAT > 62                    MOVE 0 TO SAT
              WRITE DOKUM FROM SATIR15    WRITE DOKUM FROM BOS         
              WRITE DOKUM FROM BOS        WRITE DOKUM FROM BOS 
              WRITE DOKUM FROM BOS        WRITE DOKUM FROM BOS 
              WRITE DOKUM FROM BOS        WRITE DOKUM FROM BOS 
              PERFORM T-OKU1.
           GO OKU1.
       BITTI.
           MOVE TT-ALACAK TO ZT-ALACAK1     MOVE TT-BORC TO ZT-BORC1.
           COMPUTE TT-BAKIYE = TT-BORC - TT-ALACAK.
           MOVE TT-BAKIYE TO ZT-BAKIYE
           IF TT-BAKIYE > 0  MOVE "B" TO BAKIYE-TUR  ELSE  
              MOVE "A" TO BAKIYE-TUR.

           WRITE DOKUM FROM SATIR15
           WRITE DOKUM FROM SATIR131
           DISPLAY " " LINE 24 ERASE EOS
             "* * *  DôKöM BòTTò ENTER 'E DOKUNUN  * * *"
              LINE 25 POSITION 16 BLINK LOW.
           CLOSE AVANS PRIN.
           ACCEPT CEV LINE 24 POSITION 62 PROMPT.
           GO Z3.
      *
      *                 SIRA NO SIRALAMA
      *
       SIRA-NO.
           DISPLAY " " LINE 24 ERASE EOS.
           MOVE 2 TO SAT51.    MOVE 0 TO S R
           INITIALIZE ASAYI  DIZ-AD-SOY  DIZ-AD-SOY1. 
           IF S-SIRA-NO = SPACES MOVE 0 TO S-SIRA-NO.
           MOVE COLOR-NAME(7) TO  BACKGROUND-COLOR.
           MOVE COLOR-NAME(4) TO  FOREGROUND-COLOR.
           DISPLAY
            "  B.No   Adç            Soyadç                     "
               LINE 2 POSITION 30 REVERSE CONTROL CONTROL-VALUE.
           OPEN INPUT SICIL.
      *    IF NEY = 4
      *       MOVE 1 TO K N           MOVE S-AD TO ADI
      *       PERFORM BUYUK 12 TIMES
      *       DISPLAY ADI LINE 1 POSITION 14 LOW
      *       MOVE ADI TO S-AD
      *       MOVE 2 TO SAT           MOVE 0 TO S
      *       MOVE COLOR-NAME(7) TO FOREGROUND-COLOR
      *       START SICIL KEY NOT LESS THAN S-AD   INVALID KEY GO HATA.
           START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY GO HATA.
           IF SW = 8          MOVE 1 TO N K
              START SICIL KEY NOT LESS THAN S-SOY INVALID KEY  GO HATA.
           IF SW = 9          MOVE 1 TO N K
              START SICIL KEY NOT LESS THAN S-AD INVALID KEY GO HATA.
       SS-OKU.
           READ SICIL NEXT AT END MOVE 0 TO R CLOSE SICIL  GO SON.
           IF S-SIRA-NO = SPACES   GO SS-OKU.
           IF NEY = 4   MOVE S-AD TO ADI-K
            IF AAA(1) NOT = KARSILAS(1)  MOVE 0 TO R CLOSE SICIL GO SON.
           ADD 1 TO S.
           IF S > 1500    CLOSE SICIL   MOVE 0 TO R   GO SON.
           MOVE S-SIRA-NO TO SAYI1(S)  Z-SIRA(S).
           MOVE S-SOY     TO DIZ-SOY(S).
           MOVE S-AD      TO DIZ-AD(S).
      *     ACCEPT SAYI1(S) LINE 5 POSITION 1 UPDATE REVERSE NO BEEP
      *    MOVE C-CINSI   TO D-CINS(S).
           GO SS-OKU.
       SON.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           ADD 1 TO SAT51 R.
           DISPLAY
             "≤                                                  " 
             LINE SAT51 POSITION 30 CONTROL CONTROL-VALUE
             "  " LINE SAT51 POSITION 37
             SAYI1(R) LINE SAT51 POSITION 32 LOW CONTROL CONTROL-VALUE
               "     " LINE SAT51 POSITION 49
             DIZ-AD(R) LINE SAT51 POSITION 40 LOW CONTROL CONTROL-VALUE
            DIZ-SOY(R) LINE SAT51 POSITION 54 LOW CONTROL CONTROL-VALUE
            "                 " LINE SAT51 POSITION 64.
      *    ACCEPT DIZ-AD(R) LINE SAT51 POSITION 39 UPDATE REVERSE.
        SIRA.
           IF SAT51 > 23 MOVE COLOR-NAME(4) TO  FOREGROUND-COLOR
            DISPLAY
               "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
                 LINE 25 POSITION 30 REVERSE CONTROL CONTROL-VALUE 
                MOVE 3 TO SAT51         GO AKTAR.
           IF SAYI1(R) = 0   ADD 1 TO SAT51             DISPLAY
              "≤                                                  "
                 LINE SAT51 POSITION 30   CONTROL CONTROL-VALUE 
              ADD 1 TO SAT51
              MOVE COLOR-NAME(4) TO  FOREGROUND-COLOR
              DISPLAY "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá     "
                 LINE SAT51 POSITION 30 REVERSE CONTROL CONTROL-VALUE 
                    MOVE 3 TO SAT51            GO AKTAR.
           GO SON.
        AKTAR.
           MOVE R TO S-SON.      ADD 1 TO S-SON.
           SUBTRACT 1 FROM S GIVING SSS SAYFA3 .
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
      *    DISPLAY Z-SAYFA3 LINE 2 POSITION 71 REVERSE .
      *    DISPLAY Z-S LINE 2 POSITION 77 REVERSE .
           DISPLAY SW LINE 24 POSITION 27 REVERSE .
      
       DUR.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.         MOVE 0 TO SW.
           DISPLAY
             DIZ-AD(S) LINE N1 POSITION 40 REVERSE CONTROL CONTROL-VALUE
                  "  " LINE N1 POSITION 53
            DIZ-SOY(S) LINE N1 POSITION 54 REVERSE CONTROL CONTROL-VALUE 
           ACCEPT SAYI1(S) LINE N1 POSITION 32 UPDATE CONVERT REVERSE
                   NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE SAYI1(S) TO S-SIRA-NO Z-SIRA(S)
             DISPLAY SAYI1(S) LINE N1 POSITION 32 LOW
                          "  " LINE N1 POSITION 53
                     DIZ-AD(S) LINE N1 POSITION 40 LOW
                    DIZ-SOY(S) LINE N1 POSITION 54 LOW       GO AAA.
           MOVE SAYI1(S) TO S-SIRA-NO S-SIRA-NO1.
           PERFORM SAG-TARAF.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY
                  DIZ-AD(S) LINE 2 POSITION 14  CONTROL CONTROL-VALUE
                 DIZ-SOY(S) LINE 3 POSITION 14  CONTROL CONTROL-VALUE 
            GO SICIL-OKU.
       AAA.
           IF SW = 27 OR 0   MOVE 100 TO SW       GO AL2.
           IF SW = 13 AND SAYI1(S) = SPACES   PERFORM SAG-TARAF
              MOVE 0 TO SW   GO BASLA.
           IF SW = 13   MOVE 0 TO SW
              MOVE S-SIRA-NO TO S-SIRA-NO1 Z-SIRA-NO    GO SICIL-OKU.
           IF SW = 67 GO YUK-PEC.
           IF SW = 68 GO AS-PEC.
           IF SW = 53 AND N1 = 24  MOVE 2 TO SAT51
              SUBTRACT 21 FROM S   PERFORM SON 22 TIMES       GO ZZ3.
           IF SW = 53 AND SAYI1(S) = 0 GO ZZ3.
           IF SW = 52 AND N1 = 3 AND S NOT = 1 MOVE 2 TO SAT51
              SUBTRACT 1 FROM S GIVING T       MOVE T TO S
              PERFORM YUK 22 TIMES             MOVE T TO S      GO ZZ3.
           IF SW = 52 GO YUKARI.
           IF SW = 53 GO ASAGI.
       YUK-PEC.
           IF S < 23  MOVE 2 TO SAT51 N   MOVE 1 TO T S
                      PERFORM YUK 22 TIMES 
                      MOVE T TO S  MOVE 1 TO N    GO ZZ3.
      *    SUBTRACT 1 FROM SAYFA3. 
           MOVE 2 TO SAT51 N
           SUBTRACT 22 FROM S GIVING T       MOVE T TO S
           PERFORM YUK 22 TIMES
           MOVE T TO S    MOVE 1 TO N
           GO ZZ3.

       AS-PEC.
           MOVE 2 TO SAT51.       MOVE S TO T      MOVE S-SON TO S 
           PERFORM YUK 22 TIMES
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
           ADD 1 TO SAT51 .
           IF SAYI1(S) = SPACES 
               DISPLAY SPACES SIZE 38 LINE SAT51 POSITION 40.
           DISPLAY "≤ " LINE SAT51 POSITION 30 LOW
                "     " LINE SAT51 POSITION 49
                   "  " LINE SAT51 POSITION 37
              SAYI1(S) LINE SAT51 POSITION 32 LOW
                "               " LINE SAT51 POSITION 64
             DIZ-SOY(S) LINE SAT51 POSITION 54 LOW
              DIZ-AD(S) LINE SAT51 POSITION 39 LOW.
           ADD 1 TO S.       MOVE S TO S-SON.

*****************

       SAG-TARAF.
           DISPLAY
            "                                                    "
                   LINE 2 POSITION 30
            "                                                     "
                   LINE 3 POSITION 30.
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
           DISPLAY "               " LINE SAT33 POSITION 65.
              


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
           CLOSE SICIL.           

       HATA-H.
           PERFORM HATA.
           IF HA = "23" DISPLAY "AVANS KUTUGUNDE KAYIT BULUNAMADI"
             LINE 23 POSITION 2 REVERSE.
           DISPLAY " ENTER 'E DOKUNUN " LINE 23 POSITION 50.
           CLOSE AVANS.
           ACCEPT CEV LINE 23 POSITION 79 PROMPT ON
              EXCEPTION YO GO MENU.
       
      *
      *           SON KAYDI    S i L M E
      *
       SILME.
      *    GO X3.
*****************
           OPEN I-O AVANS.
           MOVE S-SIRA-NO1 TO Y-AVANS-NO        MOVE J TO J2
      *     MOVE D-O-GUN(J) TO O-GUN
      *     MOVE D-O-AY(J)  TO O-AY
      *     MOVE D-O-YIL(J) TO O-YIL
           MOVE Y-SAYAC(J) TO SAYAC.
           READ AVANS RECORD KEY AVANS-NO INVALID KEY   GO SILX.
       SILX.
           DELETE AVANS INVALID KEY        GO KAY6.
           ADD 1 TO J
           MOVE D-O-GUN(J) TO O-GUN
           MOVE D-O-AY(J)  TO O-AY
           MOVE D-O-YIL(J) TO O-YIL
           MOVE Y-SAYAC(J) TO SAYAC.
           MOVE 0 TO Z-O-GUN(J)  Z-O-AY(J) Z-O-YIL(J) Z-ALACAK(J)
                     Z-BORCLANMA(J).
           GO SILX.

       KAY6.
           CLOSE AVANS.

           OPEN I-O AVANS.
           COMPUTE K4 = J2 + 1.
       S-KAY.
           COMPUTE K = K4 - 1    MOVE K TO SAYAC
           IF K4 > SON-SAYAC OR K4 > 300  GO S-KAY2.
           MOVE D-O-GUN(K4)     TO O-GUN D-O-GUN(K) Z-O-GUN(K)
           MOVE D-O-AY(K4)      TO O-AY D-O-AY(K) Z-O-AY(K)
           MOVE D-O-YIL(K4)     TO O-YIL D-O-YIL(K)  Z-O-YIL(K) 
           MOVE D-ACIKLAMA(K4)  TO C-ACIKLAMA D-ACIKLAMA(K)
           MOVE D-ALACAK(K4)    TO ODEME-ALACAK D-ALACAK(K) Z-ALACAK(K) 
           MOVE D-BORCLANMA(K4) TO BORCLANMA D-BORCLANMA(K)
                Z-BORCLANMA(K).
           MOVE S-SIRA-NO1      TO Y-AVANS-NO
      *    DISPLAY K4 LINE 14 POSITION 1 REVERSE 
      *    ACCEPT  K  LINE 15 POSITION 1 REVERSE UPDATE NO BEEP
      *    ACCEPT AVANS-KAYIT LINE 23 UPDATE.
           WRITE AVANS-KAYIT.
      *     INVALID KEY WRITE AVANS-KAYIT.
           ADD 1 TO K4
           GO S-KAY.
       S-KAY2.
           CLOSE AVANS.
           MOVE SON-SAYAC TO K5
           INITIALIZE D-O-GUN(K5) Z-O-GUN(K5) D-O-AY(K5) Z-O-AY(K5)
             D-O-YIL(K5) Z-O-YIL(K5) D-ACIKLAMA(K5) D-ALACAK(K5)
            Z-ALACAK(K5) D-BORCLANMA(K5) Z-BORCLANMA(K5).

           MOVE 1 TO K J          MOVE 6 TO SAT
           INITIALIZE AVANS-NO DIZI2.
           MOVE S-SIRA-NO1 TO Y-AVANS-NO S-SIRA-NO SICIL-NO
           MOVE T-YIL TO O-YIL     MOVE 1 TO O-AY O-GUN SAYAC
           GO ACIL.
********************
       KAYIT-S.
           DISPLAY " " LINE 24 ERASE EOS
              " <ENTER>_ Bilgi Kayçt , <Esc>_ Vazgeáme < > "
                    LINE 25 POSITION 15 REVERSE low. 
           ACCEPT CEVAP LINE 25 POSITION 56 LOW
                  PROMPT UPDATE ON EXCEPTION SW GO H1.
           DISPLAY " " LINE 24 ERASE EOS.
           OPEN I-O SICIL.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           WRITE SICIL-KAYIT INVALID KEY REWRITE SICIL-KAYIT.
           CLOSE SICIL.
           GO ATA1.
       HATA.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           IF HA = "9+" DISPLAY "YAPISAL BOZUKLUK VAR. BAKIM YAPINIZ."
              LINE 22 POSITION 10.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
              LINE 22 POSITION 10.
           IF HA = "24" DISPLAY "DISK FULL"
              LINE 22 POSITION 18 REVERSE.
           IF HA = "9(" DISPLAY "DOSYA BOZUK. BAKIM YAPINIZ."
               LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\SBORDRO>BAKIM AVANS.DAT YAZIN ve Enter."
               LINE 23 POSITION 8 REVERSE BLINK.
       HATA-A.
           PERFORM HATA.
           IF HA = "23" DISPLAY "   DOSYADA KAYIT BULUNAMADI" 
             LINE 22 POSITION 10.
           DISPLAY "ENTER' E BASINIZ" LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE AVANS.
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
           ADD D-ALACAK(Z)    TO T-ALACAK.
      *    SUBTRACT D-BORCLANMA(Z) FROM T-ALACAK
           ADD D-BORCLANMA(Z) TO T-BORC.

       HESAP2.
           ADD 1 TO Z.        ADD D-BORCLANMA(Z) TO T-BORC.
       SON22.
           ADD 1 TO SAT.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  LOW  
      *              CONTROL CONTROL-VALUE
                          "/" LINE SAT POSITION 3  LOW
                    Z-O-AY(J) LINE SAT POSITION 4  LOW 
                          "/" LINE SAT POSITION 6  LOW
                   Z-O-YIL(J) LINE SAT POSITION 7  LOW 
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12 LOW 
               Z-BORCLANMA(J) LINE SAT POSITION 49 LOW 
                  Z-ALACAK(J) LINE SAT POSITION 65 LOW.
           ADD 1 TO J.

       A-TEMIZ.
           DISPLAY
            "               " LINE 8  POSITION 65
            "               " LINE 9  POSITION 65
            "               " LINE 10 POSITION 65
            "               " LINE 11 POSITION 65
            "               " LINE 12 POSITION 65
            "               " LINE 13 POSITION 65
            "               " LINE 14 POSITION 65
            "               " LINE 15 POSITION 65
            "               " LINE 16 POSITION 65
            "               " LINE 17 POSITION 65
            "               " LINE 18 POSITION 65
            "               " LINE 19 POSITION 66
            "               " LINE 20 POSITION 66
            "               " LINE 21 POSITION 66
            "               " LINE 22 POSITION 66.
       SAYFA.
           IF S = 0  MOVE 1 TO S.
           IF SAYI1(S) = 0   MOVE 1 TO S.
           DISPLAY SAYI1(S) LINE 1 POSITION 14
                  DIZ-AD(S) LINE 2 POSITION 14 LOW
                 DIZ-SOY(S) LINE 3 POSITION 14 LOW
            "                     " LINE 2 POSITION 60 
            "                     " LINE 3 POSITION 60
           MOVE SAYI1(S) TO S-SIRA-NO1 S-SIRA-NO Y-AVANS-NO.
           PERFORM ACIL THRU AK.
       SICIL-OKU1.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY CLOSE SICIL
                MOVE SPACES TO S-AD
           DISPLAY "                        "
                 LINE 2 POSITION 14 CONTROL CONTROL-VALUE
                   "                        " LINE 3 POSITION 14
                   "          " LINE 1 POSITION 64         GO S-OKU4.
           CLOSE SICIL.
           MOVE S-SIRA-NO TO Z-SIRA-NO
      *    IF C-CINSI = 1 or C-CINSI = 0
      *                  DISPLAY "MÅüteri" LINE 1 POSITION 66 low.
      *    IF C-CINSI = 2 DISPLAY "Satçcç " LINE 1 POSITION 66 low.
      *    IF C-CINSI = 3 DISPLAY "Banka  " LINE 1 POSITION 66 LOW.
      *    IF C-CINSI = 4 DISPLAY "Depo   " LINE 1 POSITION 66 LOW.
           DISPLAY S-SIRA-NO LINE 1 POSITION 14 CONTROL CONTROL-VALUE
                        S-AD LINE 2 POSITION 14
                       S-SOY LINE 3 POSITION 14.
      *                  TEL LINE 3 POSITION 14
      *                DIGER LINE 5 POSITION 14
      *              C-CINSI LINE 1 POSITION 64.
       S-OKU4.
       P-KALAN.
           DISPLAY "                    " LINE 3 POSITION 60
           IF KALAN > 0 DISPLAY Z-KALAN LINE 3 POSITION 60 CONTROL
                         CONTROL-VALUE LOW
                ELSE   DISPLAY Z-KALAN LINE 2 POSITION 60 CONTROL
                         CONTROL-VALUE LOW.
       SIL.
           MOVE 0 TO DIZI DIZI2.
       H88.
           IF SW = 27  MOVE 0 TO SW  GO BASLA.
           IF SW = 53 MOVE 0 TO SW GO H9.
           IF SW = 52 MOVE 0 TO SW GO H8.
           DISPLAY " " LINE 23 ERASE EOS.
      *     ACCEPT TIC-UNVAN LINE 4 POSITION 14 NO BEEP PROMPT
      *            UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO H88.

       H9.
           IF SW = 27 MOVE 0 TO SW GO BASLA.
           IF SW = 53 MOVE 0 TO SW GO H81.
           IF SW = 52 MOVE 0 TO SW GO H88.
           DISPLAY " " LINE 23 ERASE EOS
           ACCEPT DIGER   LINE 5 POSITION 14 NO BEEP PROMPT
                  UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO H9.

       ATA1.
           MOVE 1 TO SAYAC J .
           MOVE 0 TO T-SAT AVANS-TOPLAM.
           MOVE BAS-SATIR TO SAT.
           COMPUTE BAS-SATIR1 =  BAS-SATIR + 1.
       S-O.
      *    READ AVANS NEXT AT END CLOSE AVANS GO ACIL.
      *    CLOSE AVANS.
*******
       H81.
           IF SW = 27 MOVE 0 TO SW GO BASLA.
           IF SW = 53 MOVE 0 TO SW GO H11.
           IF SW = 52 MOVE 0 TO SW GO H8.
           DISPLAY " " LINE 23 ERASE EOS
             "   Devreden Borcu       " LINE 23 POSITION 20 REVERSE.
      *    PERFORM KAYIT2.

           MOVE S-SIRA-NO1 TO S-SIRA-NO SICIL-NO Z-SIRA-NO.
           DISPLAY "1 MÅüteri" LINE 1 POSITION 72 reverse low.
           DISPLAY "2 Satçcç " LINE 2 POSITION 72 reverse low.
           DISPLAY "3 Banka  " LINE 3 POSITION 72 reverse low.
           DISPLAY "4 Depo   " LINE 4 POSITION 72 reverse low.
      *    DISPLAY SOZLES-NO LINE 25 POSITION 2 LOW.
           ACCEPT C-CINSI LINE 1 POSITION 64 NO BEEP
                  UPDATE low ON EXCEPTION SW MOVE 1 TO AAAA GO H81.
           IF C-CINSI = 0 MOVE 1 TO C-CINSI.
           DISPLAY C-CINSI LINE 1 POSITION 64 .
       H11.
      *    MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
      *    MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
      *    DISPLAY
      *     "         " LINE 1 POSITION 72 CONTROL CONTROL-VALUE
      *     "         " LINE 2 POSITION 72 
      *     "         " LINE 3 POSITION 72
      *     "         " LINE 4 POSITION 72
      *    IF C-CINSI = 1 or C-CINSI = 0 
      *         DISPLAY "MÅüteri" LINE 1 POSITION 66 .
      *    IF C-CINSI = 2 DISPLAY "Satçcç " LINE 1 POSITION 66 .
      *    IF C-CINSI = 3 DISPLAY "Banka  " LINE 1 POSITION 66 .
      *    IF C-CINSI = 4 DISPLAY "Depo   " LINE 1 POSITION 66 .**

      *     MOVE DEVIR-BORC TO Z-DEVIR-BORC.
      *     DISPLAY Z-DEVIR-BORC LINE 1 POSITION 64 LOW.

       MENU.
           EXIT PROGRAM.
