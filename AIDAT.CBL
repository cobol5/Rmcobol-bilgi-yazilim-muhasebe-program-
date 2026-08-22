       IDENTIFICATION DIVISION.
       PROGRAM-ID.       AIDAT.

      *
      *           Bu Program   öye aidat Kartç
      *          Bilgilerini òüler ve iüleme alçr.
      *

       DATE-WRITTEN.       21/6/2002.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   PLEXUS-P75.
       OBJECT-COMPUTER.   PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           COPY "SICIL1.CBL".
           COPY "BILGI1.CBL".
           COPY "SABIT1.CBL".
           SELECT CARI ASSIGN TO RANDOM "AIDAT.DAT"
                  ORGANIZATION INDEXED      ACCESS MODE DYNAMIC
                  RECORD KEY CARI-NO
                  ALTERNATE RECORD KEY ODEME-TARIH WITH DUPLICATES
                  FILE STATUS HA.
           SELECT UYE ASSIGN TO RANDOM "UYE.DAT"
                  ORGANIZATION INDEXED          ACCESS MODE DYNAMIC
                  RECORD KEY UYE-NO
                  ALTERNATE RECORD KEY N-AD      WITH DUPLICATES
                  ALTERNATE RECORD KEY N-SOY     WITH DUPLICATES
                  ALTERNATE RECORD KEY KAN-GRUP  WITH DUPLICATES
                  ALTERNATE RECORD KEY DOGUM-TAR WITH DUPLICATES
                  FILE STATUS HA.
           COPY "END1.CBL".
           COPY "BASLIK1.CBL".
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-CARI.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-END.CBL".
       COPY "FD-UYE.CBL".
       COPY "FD-SABIT.CBL".

       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       01 DOKUM PIC X(196).

       WORKING-STORAGE SECTION.
       77 AD-SOY2        PIC X(22).
       77 AD-SOY         PIC X(22).
       77 BAS-SATIR      PIC 999.
       77 T-ALACAK       PIC 9(16)V99.
       77 TT-ALACAK      PIC 9(16)V99.
       77 T-BORC         PIC 9(16)V99.
       77 TT-BAKIYE      PIC 9(16)V99.
       77 TT-BORC        PIC 9(16)V99.
       77 ZT-ALACAK      PIC ZZZZZZZZ,ZZZ,ZZZZZZ.
       77 ZT-BORC        PIC ZZZZZZZZ,ZZZ,ZZZZZZ.
       77 ZTT-BORC       PIC ZZZZZZZZ,ZZZ,ZZZZZZ.
       77 J4             PIC 999.
       77 Z-KALAN        PIC ZZZZZZZ,ZZZ,ZZZ,ZZZ.
       77 KALAN          PIC S9(16)V99.
       77 Z              PIC 9999.
       77 DUZELT         PIC 9.
       77 K1             PIC 9999.
       77 SICIL-NO2      PIC 9(4).
       77 DATE-1         PIC X(6).

       1 TARIH REDEFINES DATE-1.
         2 T1-YIL                PIC 9(2).
         2 T-AY                  PIC 9(2).
         2 T-GUN                 PIC 9(2).

       1 T-YIL.
         2 TX-YIL1                PIC 9(2).
         2 TX-YIL2                PIC 9(2).

       1 ADI-K.
         2 KARSILAS    PIC X     OCCURS 15   TIMES.
       1 ADI.
         2 AAA         PIC X     OCCURS 24   TIMES.
       1 ASAYI.
         2 SAYI1       PIC 9(5)  OCCURS 1500 TIMES.
         2 Z-SAYI      PIC ZZZZZ OCCURS 1500 TIMES.

       1 DIZ-AD-SOY.
         2 DIZ-SOY     PIC X(11) OCCURS 1500 TIMES.
         2 D-CINS      PIC 9     OCCURS 1500 TIMES.

       1 END-SON.
	  2         PIC X(4) VALUE "A001".
	  2         PIC X(4) VALUE ".IDX".

       1 DIZ-AD-SOY1.
         2 DIZ-AD      PIC X(15) OCCURS 1500 TIMES.

       1 DIZI.
         2 I-TUR          PIC X         OCCURS 300 TIMES.
         2 Y-SAYAC        PIC 999       OCCURS 300 TIMES.
         2 D-O-GUN        PIC 99        OCCURS 300 TIMES.
         2 D-O-YIL        PIC 9999      OCCURS 300 TIMES.
         2 D-O-AY         PIC 99        OCCURS 300 TIMES.
         2 D-ACIKLAMA     PIC X(35)     OCCURS 300 TIMES.
         2 D-ALACAK       PIC 9(16)     OCCURS 300 TIMES.
         2 D-BORCLANMA    PIC 9(16)     OCCURS 300 TIMES.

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
       77 J              PIC 9999.
       77 JJ             PIC 9999.
       77 J-1            PIC 9999.
       77 S              PIC 9999.
       77 Z-S            PIC ZZZZ.
       77 S-SON          PIC 9999.
       77 Z-UYE-NO       PIC ZZZZZ.
       77 ISME-NO1       PIC 9(4).
       77 CARI-TOPLAM    PIC 9(4).
       77 Z-DEVIR-BORC   PIC ZZZZZZZ,ZZZ,ZZZZZZ.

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
       77 UYE-NO1        PIC 9(5).
       1  BOS            PIC X VALUE " ".
       77 KULLAN-CARI    PIC 99.
       77 KALAN-CARI     PIC 99.
       77 S-CARI-SAYAC2  PIC 99.
       77 AKCIZ2         PIC X(234) VALUE ALL "H:".
       77 KIMLIK-NO1     PIC 9(4).

       1 SAT1.
         2 PIC X(7)    VALUE "    ".
         2 Z-BASLIK1   PIC X(30).
         2 PIC X(6)    VALUE ALL SPACES.
         2 PIC X(7)    VALUE "    ".
         2 PIC X(8)    VALUE "Sayfa : ".
         2 Z-SAYFA     PIC Z(3).

       1 SAT2.
         2 PIC X(7)   VALUE "     ".
         2 Z-BASLIK2  PIC X(30).
         2 PIC X(11)  VALUE SPACES.
       1 SAT3.
         2 PIC X(10)  VALUE "öye Adç :".
         2 Z-ADI      PIC X(14).
         2 Z-SOY      PIC X(16).
         2 Z-ISME     PIC X(15).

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
         2         Z-BIT-YIL     PIC ZZ.
         2         PIC X(4)      VALUE "|   ".
         2         Z-KALAN-CARI  PIC ZZ.
         2         PIC X(5)      VALUE "  |  ".
         2         PIC X(5)      VALUE "    |".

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
         2               PIC Xx   VALUE  " ≥".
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
         2 PIC X(61) VALUE "ƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒŸ".
       1 TARIH.
         2 YIL      PIC 99.
         2 SILES1   PIC X.
         2 AY       PIC 99.
         2 SILES2   PIC X.
         2 GUN      PIC 99.
       77 AKCIZ2         PIC X(79) VALUE ALL "-".
       77 AL             PIC X(13).
       77 AAAA           PIC 99.
       77 AA             PIC 99.
       77 SATIR-SAYISI   PIC 99999.

       COPY "RENK.CBL".
      *LINKAGE SECTION.
       77 DEMO  PIC 99.
      *PROCEDURE DIVISION USING DEMO.
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON CARI UYE PRIN
                ENDLESS BILGI BASLIK AMIR.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
      *    OPEN INPUT ENDLESS.
      *    IF HA = "35" DISPLAY
      *         " E Dosya uyumu yok.  Programcçnçza Baüvurunuz. "
      *           LINE 25 POSITION 10 REVERSE BLINK
      *           ACCEPT CEV LINE 25 POSITION 55
      *           close ENDLESS                  GO MENU.
      *    MOVE 1 TO KEY1
      *    READ ENDLESS NEXT AT END GO AA2.
      *AA2.
      *     IF SHX NOT = "SAFAR" CLOSE ENDLESS GO SON.
      *RENK-2.
           CLOSE ENDLESS.

           ACCEPT DATE-1 FROM DATE.
      *     MOVE T-GUN   TO   BIT-SOZ-GUN
           MOVE 20      TO TX-YIL1.    MOVE T1-YIL  TO TX-YIL2.
      *    IF T-AY = 12 ADD 1 TO TX-YIL2 MOVE 0 TO T-AY.
           MOVE 21 TO SATIR-SAYISI.
           MOVE 1 TO C-CINS.
      *    MOVE T-AY  TO SOZLES-AY   BIT-SOZ-AY
      *    MOVE T-YIL TO SOZLES-YIL  BIT-SOZ-YIL
           MOVE 3 TO BAS-SATIR.
      *    COMPUTE BIT-SOZ-YIL = SOZLES-YIL + 1.
       N.
           OPEN INPUT AMIR.
           MOVE 1 TO AMIR-KEY.
           READ AMIR RECORD KEY AMIR-KEY.
           CLOSE AMIR.
       H2.
           OPEN INPUT BASLIK.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\CARI>BAKIM CBIL.LBR YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           READ BASLIK NEXT AT END GO AL.
       AL.
           CLOSE BASLIK.

       BIL.
           OPEN INPUT BILGI.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\CARI>BAKIM BILGI.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           IF HA = "35" GO BIL2.
           READ BILGI NEXT AT END GO BIL2.
       BIL2.
           CLOSE BILGI.

      *     MOVE CAL-AY  TO T-AY 
      * SOZLES-AY   BIT-SOZ-AY
      *     MOVE CAL-YIL TO T-YIL
      *   SOZLES-YIL    BIT-SOZ-YIL
      *     COMPUTE BIT-SOZ-YIL = SOZLES-YIL + 1.

           OPEN INPUT CARI.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                         LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\CARI>BAKIM CARI.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           MOVE 1 TO I-SAYAC.
           IF HA = "35" CLOSE CARI   OPEN OUTPUT CARI
                        CLOSE CARI   OPEN I-O    CARI       GO ALL1.
           PERFORM SIRA-NO THRU SON.
       ALL1.
           CLOSE CARI.

           MOVE BASLIK1 TO Z-BASLIK1.    MOVE BASLIK2 TO Z-BASLIK2.
           MOVE SPACES  TO UYE-NO1.      MOVE SPACES  TO ADI.
       AL2.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.
      *        "     CARò HAREKET KARTI " LINE 1 POSITION 21.
       AL1.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY "   öye No  :                                  "
                   LINE 1 POSITION 1 CONTROL CONTROL-VALUE
               "Adç Soyadç :            " LINE 2 POSITION 1
               CONTROL CONTROL-VALUE
             "Kalan Alacak :               " LINE 1 POSITION 46
               CONTROL CONTROL-VALUE
             "Kalan   Borá :               " LINE 2 POSITION 46
               CONTROL CONTROL-VALUE.
       AL3.
           MOVE COLOR-NAME (5) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY
           "  Tarih   ≥   Aáçklama                        ≥ò≥     BORÄ  
      -"    ≥     ALACAK    " LINE 3 POSITION 1  CONTROL CONTROL-VALUE
           MOVE 1 TO SAYFA1 Z-SAYFA1 SW.
       BASLA.
           IF SW = 68  ADD 1 TO S              PERFORM SAYFA.
           IF SW = 67  SUBTRACT 1 FROM S       PERFORM SAYFA.
           IF SW = 9  OR 10      GO SIRA-NO.
           IF SW = 2   GO RAPOR.
           IF SW = 53  MOVE UYE-NO1 TO UYE-NO  GO SICIL-OKU.
      *    IF SW = 10  MOVE UYE-NO1 TO UYE-NO  GO SIRA-NO.
           IF SW = 27 OR  0   MOVE 0 TO SW     GO MENU.
       H1.
           INITIALIZE DIZI.       INITIALIZE DIZI2.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           IF SW = 9 MOVE 4 TO NEY  MOVE 0 TO SW 
                     MOVE 1 TO S    GO SIRA-NO.
           DISPLAY " " LINE 25 ERASE EOS CONTROL CONTROL-VALUE
                 SPACE SIZE 79 LINE 25 POSITION 1
            "öye Kaydçnç 'öye Kayçt' BîlÅmÅnden de yapabilirsiniz."
              LINE 24 POSITION 10
            "F9_AdöyeListe, F10_öyeListe, PageDown_Sonrakiöye, PgUp_ônce
      -"ki, F2_AidatRapor" LINE 25 POSITION 1.
           ACCEPT UYE-NO1 LINE 1 POSITION 14 PROMPT UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION SW  GO BASLA.
           IF DEMO = 0 GO SICIL-OKU.
           IF DEMO = 1 AND ( UYE-NO1 = 1 OR 2 OR 3 )
                   NEXT SENTENCE       ELSE        GO H1.
       SICIL-OKU.
           MOVE UYE-NO1 TO UYE-NO   Y-CARI-NO Z-UYE-NO.
           MOVE 1 TO I-SAYAC J I AA.
           DISPLAY Z-uye-NO LINE 1 POSITION 14 LOW
           IF UYE-NO1 = SPACES GO S6.
           OPEN INPUT UYE.
           READ UYE RECORD KEY UYE-NO INVALID KEY  CLOSE UYE
            MOVE 0 TO SW yo  INITIALIZE N-AD N-SOY
            DISPLAY SPACES  LINE 24 ERASE EOS
      *      " Bu No da Bilgi Yok.  Tançmlayçnçz ...! "
      *       LINE 24 POSITION 4 BLINK REVERSE
              " Bu No da Bilgi Yok.  Tançmlayçnçz ...! "
                LINE 25 POSITION 4 BLINK REVERSE
                PERFORM AL2 PERFORM SAG-TARAF
             DISPLAY Z-uye-NO LINE 1 POSITION 14 LOW           GO S6.
           CLOSE UYE.
           MOVE UYE-NO  TO Z-SIRA-NO 
      *     IF C-CINS = 1 or C-CINS = 0
      *        DISPLAY "MÅüteri" LINE 1 POSITION 66 LOW.
      *     IF C-CINS = 2 DISPLAY "Satçcç " LINE 1 POSITION 66 LOW.
      *     IF C-CINS = 3 DISPLAY "Banka  " LINE 1 POSITION 66 LOW.
      *     IF C-CINS = 4 DISPLAY "Depo   " LINE 1 POSITION 66 LOW.
           DISPLAY Z-UYE-NO LINE 1 POSITION 14 CONTROL CONTROL-VALUE
                       N-AD LINE 2 POSITION 14
                      N-SOY LINE 2 POSITION 28
            "                     " LINE 2 POSITION 60.
       S-OKU.
       S5.
           IF SW = 3  MOVE 1 TO DUZELT  GO S6.
           GO BAS.
       S6.
      *    PERFORM SAYFA.
           IF SW = 9   MOVE 5 TO NEY  MOVE 0 TO SW  GO SIRA-NO.
           DISPLAY " " LINE 24 ERASE EOS
           " Yeni öye Kaydç iáin  Adç Yazçnçz ..." LINE 24 POSITION 20
              "<F9> òsim Sçralç Liste(òlk Harfi Belirt)."
                   LINE 25 POSITION 1 REVERSE LOW.
           ACCEPT N-AD LINE 2 POSITION 14 PROMPT UPDATE NO BEEP
                  ON EXCEPTION SW  GO H1.
           MOVE 1 TO K.           MOVE N-AD TO ADI.
           PERFORM BUYUK 14 TIMES.
           DISPLAY ADI LINE 2 POSITION 14.     MOVE ADI TO N-AD.
       S7.
      *    PERFORM SAYFA.
           DISPLAY " " LINE 24 ERASE EOS
           " Yeni öye Kaydç iáin Soyadç Yazçnçz ..." LINE 24 POSITION 20
           ACCEPT N-SOY LINE 2 POSITION 28 PROMPT UPDATE NO BEEP
               ON EXCEPTION SW  DISPLAY SPACES SIZE 79 LINE 25  GO S6.
           IF UYE-NO1 NOT = 0  GO H8  else  go h1.
           OPEN INPUT UYE.
           READ UYE RECORD KEY N-AD INVALID KEY  CLOSE UYE  GO BASLA.
           MOVE UYE-NO TO UYE-NO1 Z-UYE-NO
           IF UYE-NO1 = SPACES GO BASLA.
           CLOSE UYE.
           DISPLAY Z-UYE-NO  LINE 1 POSITION 14 CONTROL CONTROL-VALUE
                        N-AD LINE 2 POSITION 14
                       N-SOY LINE 2 POSITION 28.
************
       H8.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           IF SW = 27  MOVE 0 TO SW GO S6.
           IF SW = 53  MOVE 0 TO SW GO H88.
           IF SW = 52  MOVE 0 TO SW GO S6.
           DISPLAY " " LINE 23 ERASE EOS
      *     ACCEPT TEL LINE 3 POSITION 14 NO BEEP PROMPT
      *               CONTROL CONTROL-VALUE
      *            UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO H8.
           IF DEMO = 0 GO H88.
           IF DEMO = 1 AND ( UYE-NO1 = 1 OR 2 OR 3) NEXT SENTENCE
                   ELSE    GO H1.
       H88.
           IF SW = 27 MOVE 0 TO SW  GO BASLA.
           IF SW = 53 MOVE 0 TO SW  GO H9.
           IF SW = 52 MOVE 0 TO SW  GO H8.
           DISPLAY " " LINE 23 ERASE EOS.
      *    ACCEPT TIC-UNVAN LINE 4 POSITION 14 NO BEEP PROMPT
      *           UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO H88.
       H9.
           IF SW = 27 MOVE 0 TO SW GO BASLA.
           IF SW = 53 MOVE 0 TO SW GO H81.
           IF SW = 52 MOVE 0 TO SW GO H88.
           DISPLAY " " LINE 23 ERASE EOS.
      *    ACCEPT DIGER   LINE 5 POSITION 14 NO BEEP PROMPT
      *           UPDATE ON EXCEPTION SW MOVE 1 TO AAAA GO H9.
       ATA1.
           MOVE 1 TO I-SAYAC J SON-SAYAC.
           MOVE 0 TO T-SAT CARI-TOPLAM.
           MOVE BAS-SATIR TO SAT.
       S-O.
       H81.
           IF SW = 27 MOVE 0 TO SW  GO BASLA.
           IF SW = 53 MOVE 0 TO SW  GO H11.
           IF SW = 52 MOVE 0 TO SW  GO H8.
           DISPLAY " " LINE 23 ERASE EOS
              "   Devreden Borcu       " LINE 23 POSITION 20 REVERSE.
           MOVE UYE-NO1 TO UYE-NO  Z-SIRA-NO.
      *    ACCEPT C-CINS LINE 1 POSITION 64 NO BEEP
      *           UPDATE low ON EXCEPTION SW MOVE 1 TO AAAA GO H81.
      *    IF C-CINS = 0 MOVE 1 TO C-CINS.
      *     DISPLAY C-CINS LINE 1 POSITION 64 .
       H11.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           DISPLAY SPACE LINE 25 ERASE EOS
            "  KAYIT YAPILIYOR  !!.. " LINE 25 POSITION 21 REVERSE beep.
       AC2.
           MOVE UYE-NO1 TO UYE-NO  Y-CARI-NO.
           OPEN I-O UYE.
           REWRITE UYE-KAY  INVALID WRITE UYE-KAY.
       HB22.
      *    accept C-CINS LINE 25 UPDATE.
           CLOSE UYE.

           DISPLAY SPACE LINE 23 ERASE EOS
            " öYE   KAYDI YAPILDI.   ENTER !!... " LINE 25 POSITION 21
             REVERSE   BEEP.
           accept CEV LINE 25 .
********************************************
       BAS.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           DISPLAY " " LINE 24 ERASE EOS.
      *    MOVE DEVIR-BORC TO Z-DEVIR-BORC.
      *    MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
      *    MOVE COLOR-NAME (4) TO BACKGROUND-COLOR.
       ACIL.
           DISPLAY "  " LINE 4 ERASE EOS
           MOVE 0 TO TT-BORC T-BORC KALAN TT-BORC T-ALACAK.
           OPEN INPUT CARI.
      *    ACCEPT CARI-NO LINE 25 UPDATE.
           MOVE 1 TO I-SAYAC J SON-SAYAC I AA.
           IF HA = "35" CLOSE CARI OPEN OUTPUT CARI
                        CLOSE CARI OPEN I-O    CARI
              DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
                "<F1> Kayçt " LINE 25 POSITION 1 REVERSE low  GO AK.
           START CARI KEY NOT LESS THAN CARI-NO INVALID KEY
              DISPLAY " YENò KAYIT " LINE 25 POSITION 30 REVERSE
              INITIALIZE AA DIZI DIZI2 TT-BORC T-BORC KALAN TT-BORC
                    T-ALACAK        CLOSE CARI             GO AK.
           MOVE 1 TO I-SAYAC J SON-SAYAC I AA.
           MOVE 0 TO T-ALACAK T-BORC.
           MOVE BAS-SATIR TO SAT.
           COMPUTE SAT4 = SAT + 1.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
      *    DISPLAY " " LINE SAT4 POSITION 1 ERASE EOS.
       S-OKU2.
           READ CARI NEXT AT END  GO DEVAM.
      *    ACCEPT CARI-KAYIT LINE 23 UPDATE UPDATE.
      *    DISPLAY I LINE 12 POSITION 1 LOW.
           IF I > 300  GO DD2.
           IF Y-CARI-NO = UYE-NO1   NEXT   SENTENCE ELSE GO DD2.
       I-OKU.
           MOVE I-SAYAC      TO I.
           MOVE O-GUN        TO Z-O-GUN(I)       D-O-GUN(I)
           MOVE O-AY         TO Z-O-AY(I)        D-O-AY(I)
           MOVE O-YIL        TO D-O-YIL(I)       Z-O-YIL(I)
           MOVE C-ACIKLAMA   TO Z-C-ACIKLAMA(I)  D-ACIKLAMA(I)
           MOVE I            TO SON-SAYAC.
           MOVE ODEME-ALACAK TO Z-ALACAK(I)      D-ALACAK(I)
           MOVE BORCLANMA    TO D-BORCLANMA(I)   Z-BORCLANMA(I) 
           MOVE IS-TUR       TO I-TUR(I-SAYAC).
           ADD  D-ALACAK(I)    TO T-ALACAK.
           ADD  D-BORCLANMA(I) TO T-BORC.
*************
           GO S-OKU2.
       DEVAM.
       DD2.
           CLOSE CARI.
      *    DISPLAY " GELDòM   " LINE 15 POSITION 64
      *             CONTROL CONTROL-VALUE.
      *    ACCEPT CEV.

       SON2.
           ADD 1 TO SAT.
           IF I < J OR J > 300
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40      GO AK.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
                          "/" LINE SAT POSITION 3
                    Z-O-AY(J) LINE SAT POSITION 4
                          "/" LINE SAT POSITION 6
                   Z-O-YIL(J) LINE SAT POSITION 7
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12
                     I-TUR(J) LINE SAT POSITION 48
                            J LINE 25  POSITION 44
               Z-BORCLANMA(J) LINE SAT POSITION 49
                  Z-ALACAK(J) LINE SAT POSITION 65.
           ADD 1 TO J.
           
       SIRA1.
           IF SAT > 24 MOVE 4 TO SAT   GO AK.
           GO SON2.
        AK.
           MOVE J TO S-SON.              SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J L.              MOVE SATIR-SAYISI TO SON SONZ.
           COMPUTE SON-1  = SON  - 1.    COMPUTE SONZ-1 = SONZ - 1.
           MOVE 70 TO DON DONZ           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.    MOVE 0 TO SAT.
           COMPUTE TT-BORC = T-BORC
           COMPUTE KALAN   = TT-BORC - T-ALACAK
           MOVE KALAN    TO Z-KALAN    MOVE T-ALACAK TO ZT-ALACAK
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           PERFORM P-KALAN        MOVE TT-BORC TO ZTT-BORC
           IF KALAN = 0 AND T-ALACAK > 0
              DISPLAY " BORÄ BòTTò !. " LINE 25 POSITION 30 LOW BLINK.
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE T-BORC TO ZT-BORC.
       Z3.
      *     DISPLAY " " LINE 25 ERASE EOS
           DISPLAY ZT-ALACAK LINE 25 POSITION 62 REVERSE LOW
                   CONTROL CONTROL-VALUE.
           DISPLAY ZT-BORC LINE 25 POSITION 43 REVERSE LOW.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
      *    DISPLAY " " LINE 8 ERASE EOS CONTROL CONTROL-VALUE
           SET INTENSITY-LOW TO TRUE
      *     SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.

           IF L > 9  MOVE J TO J-1  MOVE 1 TO L  ADD 1 TO K J.
           COMPUTE SAT = K + BAS-SATIR.
           MOVE SAYFA1 TO Z-SAYFA1.
           DISPLAY J LINE 25 POSITION 40 REVERSE CONTROL CONTROL-VALUE
           GO 1 2 3 4 5 6 7 DEPENDING L.
****************
       1.
           MOVE 0 TO SW.               MOVE 1 TO L.
           DISPLAY "F1_Kayçt, F2_Yazçcç, F6_Tekrarla " LINE 25 POSITION
              1 REVERSE  low.
           IF  D-O-GUN(J) = 0  MOVE T-GUN TO D-O-GUN(J).
           ACCEPT D-O-GUN(J) LINE SAT POSITION 1 UPDATE NO BEEP 
                  REVERSE LOW ON EXCEPTION SW
                  MOVE D-O-GUN(J) TO Z-O-GUN(J)
                  DISPLAY Z-O-GUN(J) LINE SAT POSITION 1    GO YON.
           MOVE D-O-GUN(J) TO Z-O-GUN(J) 
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1 .
           IF DEMO = 0 GO 2.
           IF DEMO = 1 AND ( UYE-NO1 = 1 OR 2 OR 3) NEXT SENTENCE
                    ELSE              GO H1.
       2.
           MOVE 0 TO SW.                 MOVE 2 TO L.
           DISPLAY 
            "F1_Kayçt, F2_Yazçcç, F6_Tekrarla " LINE 25 POSITION
              1 REVERSE  low.

           IF D-O-AY(J) = 0  MOVE T-AY TO D-O-AY(J).
           ACCEPT D-O-AY(J) LINE SAT POSITION 4 UPDATE NO BEEP 
                  REVERSE LOW ON EXCEPTION SW
              MOVE D-O-AY(J) TO Z-O-AY(J)
              DISPLAY Z-O-AY(J) LINE SAT POSITION 4     GO YON.
           MOVE D-O-AY(J) TO Z-O-AY(J) 
           DISPLAY Z-O-AY(J) LINE SAT POSITION 4 .
       3.
      *    IF AA = 0 MOVE T-YIL TO D-O-YIL(J)
           MOVE 0 TO SW.          MOVE 3 TO L.
           IF D-O-YIL(J) = 0 MOVE T-YIL TO D-O-YIL(J).
           DISPLAY 
            "F1_Kayçt, F2_Yazçcç, F6_Tekrarla " LINE 25 POSITION
              1 REVERSE  low.
           ACCEPT D-O-YIL(J) LINE SAT POSITION 7 UPDATE NO BEEP 
              REVERSE LOW ON EXCEPTION SW
               MOVE D-O-YIL(J) TO Z-O-YIL(J)
               DISPLAY Z-O-YIL(J) LINE SAT POSITION 7      GO YON.
           MOVE D-O-YIL(J) TO Z-O-YIL(J).
           DISPLAY Z-O-YIL(J) LINE SAT POSITION 7 .
       4.
           MOVE 0 TO SW.           MOVE 4 TO L.
           DISPLAY 
            "F1_Kayçt, F2_Yazçcç, F6_Tekrarla " LINE 25 POSITION
              1 REVERSE  low.
           ACCEPT D-ACIKLAMA(J) LINE SAT POSITION 12 UPDATE NO BEEP
                REVERSE LOW ON EXCEPTION SW
               MOVE D-ACIKLAMA(J) TO Z-C-ACIKLAMA(J)
               DISPLAY Z-C-ACIKLAMA(J) LINE SAT POSITION 12   GO YON.
           MOVE D-ACIKLAMA(J) TO Z-C-ACIKLAMA(J).
           DISPLAY Z-C-ACIKLAMA(J) LINE SAT POSITION 12 . 
      *    IF J = 1 
      *       MOVE D-ACIKLAMA(J) TO D-CARI-TOPLAM(J) Z-CARI-TOPLAM(J)
      *       DISPLAY Z-CARI-TOPLAM(J) LINE SAT POSITION 42 REVERSE LOW
      *         GO YON
      *          ELSE
      *       MOVE 0 TO I DD-CARI
      *       PERFORM IZ-TOP J TIMES. 
      *    MOVE D-CARI-TOPLAM(J) TO Z-CARI-TOPLAM(J).
      *    DISPLAY Z-CARI-TOPLAM(J) LINE SAT POSITION 42 REVERSE LOW.
      *    IF CARI-HAK < D-CARI-TOPLAM(J) 
      *      DISPLAY Z-CARI-TOPLAM(J) LINE SAT POSITION 42 REVERSE
      *      LOW BLINK.
       5.
      *    MOVE COLOR-NAME (5) TO BACKGROUND-COLOR.
      *    MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
      *    DISPLAY 
      *     "  òülem        " LINE 6 POSITION 66
      *         blink CONTROL CONTROL-VALUE
      *     "   TÅr         " LINE 7 POSITION 66
      *         blink CONTROL CONTROL-VALUE.
           MOVE 1 TO SAYFA1 Z-SAYFA1 SW.   MOVE 0 TO SW.   MOVE 5 TO L.
           DISPLAY
             " <N> Nakit, <C> Äek, <S> Senet, <F> Fatura " 
                LINE 25 POSITION 1   REVERSE low.
           ACCEPT I-TUR(J) LINE SAT POSITION 48 UPDATE NO BEEP
                 REVERSE LOW ON EXCEPTION SW
            IF I-TUR(J) = SPACES MOVE "N" TO I-TUR(J) IS-TUR END-IF
               DISPLAY I-TUR(J) LINE SAT POSITION 48
               MOVE I-TUR(J) TO IS-TUR            GO YON.
           IF I-TUR(J) = SPACES     MOVE "N" TO I-TUR(J) IS-TUR.
           MOVE I-TUR(J) TO IS-TUR.
           DISPLAY I-TUR(J) LINE SAT POSITION 48.
       6.
           MOVE 0 TO SW.           MOVE 6 TO L.
      *    IF D-FIYAT(J) NOT = 0 AND D-ADET(J) NOT = 0 AND
      *       ( D-BORCLANMA(J) = 0 AND D-ALACAK(J) = 0 )
      *       MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *       DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 low
      *       COMPUTE D-BORCLANMA(J) = D-FIYAT(J) * D-ADET(J).
           DISPLAY "F1_Kayçt, F2_Yazçcç, F6_Tekrarla, <F7> Yer Deßiü "
                LINE 25 POSITION 1 REVERSE low.
           ACCEPT D-BORCLANMA(J) LINE SAT POSITION 49 UPDATE NO BEEP 
              REVERSE LOW ON EXCEPTION SW
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J)
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 49 
              MOVE 0 TO T-BORC T-ALACAK Z
              PERFORM HESAP J TIMES
              MOVE T-BORC TO ZT-BORC
              DISPLAY ZT-BORC LINE 25 POSITION 43 REVERSE LOW   GO YON.
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J).
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 49 
              MOVE 0 TO T-BORC T-ALACAK Z
              PERFORM HESAP J TIMES          MOVE T-BORC TO ZT-BORC
              DISPLAY ZT-BORC LINE 25 POSITION 43 REVERSE LOW.
       7.
           MOVE 0 TO SW.           MOVE 7 TO L.                  
           DISPLAY "F1_Kayçt, F2_Yazçcç, F6_Tekrarla, <F7> Yer Deßiü "
                LINE 25 POSITION 1 REVERSE low.
           ACCEPT D-ALACAK(J) LINE SAT POSITION 65 UPDATE NO BEEP
              REVERSE LOW ON EXCEPTION SW
              MOVE D-ALACAK(J) TO Z-ALACAK(J)
              DISPLAY Z-ALACAK(J) LINE SAT POSITION 65
              MOVE 0 TO T-BORC T-ALACAK Z
              PERFORM HESAP J TIMES     
      *       PERFORM P-KALAN
              MOVE T-ALACAK TO ZT-ALACAK
              DISPLAY ZT-ALACAK LINE 25 POSITION 62 REVERSE     GO YON.
              MOVE D-ALACAK(J) TO Z-ALACAK(J)
              DISPLAY Z-ALACAK(J) LINE SAT POSITION 65 .
              MOVE 0 TO T-BORC T-ALACAK Z
              MOVE J TO JJ.             PERFORM HESAP J TIMES
      *       COMPUTE TT-BORC = DEVIR-BORC + T-BORC
              COMPUTE KALAN = TT-BORC - T-ALACAK
              MOVE KALAN TO Z-KALAN
              MOVE T-ALACAK TO ZT-ALACAK
              MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
              PERFORM P-KALAN
              DISPLAY ZT-ALACAK LINE 25 POSITION 62 REVERSE LOW.
              MOVE 0 TO SW     MOVE 1 TO L.
              GO KAYIT.

       YON.
      *    DISPLAY SW LINE 15 POSITION 1 REVERSE.
      *    ACCEPT  SW LINE 15 POSITION 8 UPDATE REVERSE.
           IF DEMO = 0 GO YON2.
           IF DEMO = 1 AND ( UYE-NO1 = 1 OR 2 OR 3) NEXT SENTENCE
                    ELSE              GO H1.
       YON2.
           COMPUTE SAT11  = SAT + 1
           IF SW = 1  MOVE 1 TO JJ   GO KAYIT.
           IF SW = 2  GO YAZICI.
           IF SW = 8  GO SILME.
      *    IF SW = 3  GO SICIL-OKU.
      *    IF SW = 4  GO SOZ-YAZ.
           IF SW = 27 OR 0   MOVE 0 TO SW  GO H1.
           IF SW = 67 MOVE 0 TO SW GO YUK-PEC3.
           IF SW = 68 MOVE 0 TO SW GO AS-PEC3.
           IF SW = 52 AND SAT = 4   AND   J  NOT = 1
              MOVE BAS-SATIR TO SAT
              SUBTRACT 1 FROM J GIVING T      MOVE T TO J
              PERFORM SON22 21 TIMES          MOVE T TO J    GO Z3.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 AND SAT > 23    MOVE BAS-SATIR TO SAT
              SUBTRACT 20 FROM J      PERFORM SON-2 SATIR-SAYISI TIMES
              GO Z3.
           IF SW = 13 AND SAT = 25 AND L = 7
              MOVE BAS-SATIR TO SAT   SUBTRACT 20 FROM J
              PERFORM SON-2 SATIR-SAYISI TIMES  MOVE 1 TO L  GO Z3.
           IF SW = 53 GO ASAGI2.
           IF J NOT = 1 AND SW = 6      COMPUTE J4 = J - 1
              PERFORM TEKRAR            GO Z3.
           IF SW = 7 AND D-BORCLANMA(J) NOT = 0
              MOVE D-BORCLANMA(J) TO D-ALACAK(J)
              MOVE 0 TO D-BORCLANMA(J)
              MOVE D-ALACAK(J) TO Z-ALACAK(J)
              DISPLAY Z-ALACAK(J) LINE SAT POSITION 65
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J)
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 49    GO Z3.
           IF SW = 7 AND D-ALACAK(J) NOT = 0
              MOVE D-ALACAK(J) TO D-BORCLANMA(J)
              MOVE 0 TO D-ALACAK(J)
              MOVE D-ALACAK(J) TO Z-ALACAK(J)
              DISPLAY Z-ALACAK(J) LINE SAT POSITION 65
              MOVE D-BORCLANMA(J) TO Z-BORCLANMA(J)
              DISPLAY Z-BORCLANMA(J) LINE SAT POSITION 49    GO Z3.
           IF SW = 13
              COMPUTE J3 = J + 1
      *       MOVE D-IA-GUN(J) TO D-IB-GUN(J3)
      *       MOVE D-IA-YIL(J) TO D-IB-YIL(J3)
      *       MOVE D-IA-AY(J)  TO D-IB-AY(J3)
              ADD 1 TO L       GO Z3.
           IF SW = 56 OR 4 ADD 1 TO L GO Z3.
           IF SW = 65 AND L = 1   MOVE 5 TO L   GO Z3.
           IF SW = 57 OR 3   SUBTRACT 1 FROM L  GO Z3.
      *     MOVE KALAN TO Z-KALAN
      *     DISPLAY Z-KALAN LINE 4 POSITION 63.
      *     MOVE T-ALACAK TO ZT-ALACAK
      *    IF SAT = 23  J NOT = 1 AND SW = 6
      *       MOVE BAS-SATIR TO SAT SUBTRACT 15 FROM J
      *       PERFORM SON-2 16 TIMES
      *       MOVE 1 TO L
      *       GO Z3.
      *    IF SAT = 23 AND SW = 7 AND ( D-BORCLANMA(J) NOT = 0
      *                OR D-ALACAK(J) NOT = 0 )
      *       MOVE BAS-SATIR TO SAT SUBTRACT 15 FROM J
      **      PERFORM SON-2 16 TIMES
      *       MOVE 1 TO L
      *       GO Z3.
      *    IF D-FIYAT(J) NOT = 0 AND D-ADET(J) NOT = 0 
      *       MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *       DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 LOW
      *       COMPUTE D-BORCLANMA(J) = D-FIYAT(J) * D-ADET(J).
      *     IF D-FIYAT(J) NOT = 0 AND D-ADET(J) NOT = 0 AND
      *        ( D-BORCLANMA(J) = 0 AND D-ALACAK(J) = 0 )
      *        MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *        DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 low
      *        COMPUTE D-BORCLANMA(J) = D-FIYAT(J) * D-ADET(J).
      *    IF KALAN < 0
      *       DISPLAY " FAZLA ôDEME veya Satçcçya Borá Devam Ediyor.."
      *          LINE 25 POSITION 25 BLINK
      *         ELSE
      *       DISPLAY "           " LINE 25 POSITION 70.
      *    IF KALAN = 0 AND T-ALACAK > 0
      *       DISPLAY "BòTTò" LINE SAT11 POSITION 76 BLINK.
      *    DISPLAY SW LINE 25 POSITION 78 REVERSE.
      *     52(14) Yukarç,   53(22) Aüaßç
           GO 1.
       ASAGI2.
           IF K > SON-1  MOVE SON TO K     ELSE     ADD 1 TO K J.
           GO Z3.
       YUKARI2.
           IF K < 2      MOVE 1 TO K       ELSE     SUBTRACT 1 FROM K J.
           GO Z3.
       YUK-PEC3.
           IF J < 23
              MOVE BAS-SATIR TO SAT N   MOVE 1 TO T J
              PERFORM SON2 SATIR-SAYISI TIMES 
              MOVE T TO J  MOVE 1 TO N K       GO Z3.
           MOVE BAS-SATIR TO SAT N
           SUBTRACT SATIR-SAYISI FROM J GIVING T
           MOVE T TO J
           PERFORM SON2 SATIR-SAYISI TIMES 
           MOVE T TO J  MOVE 1 TO N K      GO Z3.
       AS-PEC3.
           MOVE BAS-SATIR TO SAT.     MOVE J TO T     MOVE S-SON TO J
           PERFORM SON2 SATIR-SAYISI TIMES
           ADD SATIR-SAYISI TO T
           MOVE 0 TO SW.          MOVE T TO J        GO Z3.

      *    MOVE 2 TO SAT51.       MOVE S TO T      MOVE S-SON TO S 
      *    PERFORM YUK 22 TIMES
      *    ADD 22 TO T
      *    MOVE 0 TO SW. MOVE T TO S
      *    GO ZZ3.
       TEKRAR.
           IF L = 1 MOVE D-O-GUN(J4)     TO D-O-GUN(J) Z-O-GUN(J).
           IF L = 2 MOVE D-O-AY(J4)      TO D-O-AY(J) Z-O-AY(J).
           IF L = 4 MOVE D-ACIKLAMA(J4)  TO D-ACIKLAMA(J)
                                         Z-C-ACIKLAMA(J).
           IF L = 5 MOVE I-TUR(J4)       TO IS-TUR.
      *    IF L = 6 MOVE D-ADET(J4)      TO D-ADET(J)   Z-ADET(J).
      *    IF L = 7 MOVE D-FIYAT(J4)     TO D-FIYAT(J)  Z-FIYAT(J).
           IF L = 8 MOVE D-BORCLANMA(J4) TO D-BORCLANMA(J)
                         Z-BORCLANMA(J).
           IF L = 9 MOVE D-ALACAK(J4)    TO D-ALACAK(J) Z-ALACAK(J).
           IF L NOT = 9  ADD 1 TO L.
           PERFORM GORUN.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1
                          "/" LINE SAT POSITION 3 LOW
                    Z-O-AY(J) LINE SAT POSITION 4
                          "/" LINE SAT POSITION 6 LOW
                   Z-O-YIL(J) LINE SAT POSITION 7 
                     I-TUR(J) LINE SAT POSITION 48
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12
      *             Z-ADET(J) LINE SAT POSITION 30
      *             Z-FIYAT(J) LINE SAT POSITION 36
                Z-BORCLANMA(J) LINE SAT POSITION 49
                  Z-ALACAK(J) LINE SAT POSITION 65.
       KONTROL.
           PERFORM HD32 THRU HD33.      PERFORM ACIL THRU HD33.
       KONT.
           ADD 1 TO I.
      *     IF D-C-SOZLES-NO(I) NOT = YIL3
      *       COMPUTE SS = I - 1
      *       MOVE CARI-TOPLAM TO D-CARI-TOPLAM(SS) Z-CARI-TOPLAM(SS)
      *       DISPLAY Z-CARI-TOPLAM(SS) LINE SAT POSITION 42 REVERSE low
      *        MOVE D-C-SOZLES-NO(I) TO YIL3  
      *       MOVE 0 TO CARI-TOPLAM.
      *    MOVE C-SOZLES-NO1 TO C-SOZLES-NO
      *    ADD D-CARI-TOPLAM(I) TO CARI-TOPLAM.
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
           MOVE UYE-NO1 TO Y-CARI-NO.
           MOVE J TO I-SAYAC.

           OPEN I-O CARI.
       HD321.
           IF D-O-YIL(I-SAYAC) = 0 GO HD33.
       HDD.
           MOVE D-O-GUN(I-SAYAC)         TO O-GUN
           MOVE D-O-AY(I-SAYAC)          TO O-AY    
           MOVE D-O-YIL(I-SAYAC)         TO O-YIL    
      *    MOVE D-O-NO(I-SAYAC)          TO O-NO
      *    MOVE D-ALACAK(I-SAYAC)        TO ODEME-ALACAK
           MOVE D-ACIKLAMA(I-SAYAC)      TO C-ACIKLAMA
           MOVE D-ALACAK(I-SAYAC)        TO ODEME-ALACAK.
           MOVE D-BORCLANMA(I-SAYAC)     TO BORCLANMA.
      *     MOVE D-FIYAT(I-SAYAC)         TO FIYAT.
      *    MOVE D-ADET(I-SAYAC)          TO ADET.
      *    ACCEPT CARI-KAYIT LINE 23 UPDATE.
           WRITE CARI-KAYIT INVALID KEY REWRITE CARI-KAYIT.
      *    IF SON-SAYAC > I-SAYAC ADD 1 TO I-SAYAC GO HDD.
      *    ADD 1 TO I-SAYAC.
      *    GO HD321.
       HD33.
      *    ACCEPT I-SAYAC LINE 24 UPDATE.
           CLOSE CARI.
       HD34.
           IF SAT = 23 
              MOVE BAS-SATIR TO SAT     SUBTRACT 15 FROM J
              PERFORM SON-2 16 TIMES    MOVE 1 TO L.
           IF K > SON-1 MOVE SON TO K  ELSE  ADD 1 TO K J.
           GO Z3.
       IZ-TOP.
           ADD 1 TO I.
      *    ADD D-YOL-IZNI(T-SAT) TO D-CARI-TOPLAM(J)
       SON-2.
           ADD 1 TO SAT J.
      *    IF SAYI1(J) = 0 DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
      *    MOVE SAYI1(J) TO DEG1(J)
           DISPLAY 
      *     Z-C-SOZLES-NO(J) LINE SAT POSITION 1
                    Z-O-GUN(J) LINE SAT POSITION 1 
      *            CONTROL CONTROL-VALUE
                           "/" LINE SAT POSITION 3 
                     Z-O-AY(J) LINE SAT POSITION 4 
                           "/" LINE SAT POSITION 6 
                    Z-O-YIL(J) LINE SAT POSITION 7 
      *              Z-O-NO(J) LINE SAT POSITION 23 LOW
               Z-C-ACIKLAMA(J) LINE SAT POSITION 12 
                      I-TUR(J) LINE SAT POSITION 48 
                Z-BORCLANMA(J) LINE SAT POSITION 49 
      *              Z-ADET(J) LINE SAT POSITION 30 LOW
      *             Z-FIYAT(J) LINE SAT POSITION 36 LOW
                   Z-ALACAK(J) LINE SAT POSITION 65 .

       GORUN.
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  
                          "/" LINE SAT POSITION 3  LOW
                    Z-O-AY(J) LINE SAT POSITION 4  
                          "/" LINE SAT POSITION 6  LOW
                   Z-O-YIL(J) LINE SAT POSITION 7  
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12 
                     I-TUR(J) LINE SAT POSITION 48 
               Z-BORCLANMA(J) LINE SAT POSITION 49 
                  Z-ALACAK(J) LINE SAT POSITION 65.
       YAZICI.
           DISPLAY SPACES LINE 24 ERASE EOS
             "  Dar Kaßçt Kullançnçz.. " LINE 24 POSITION 2 reverse
            " PRiNTER HAZIRSA <ENTER> 'A BASIN , <Esc>_ Vazgeáme "
                LINE 25 POSITION 15 BLINK.
           ACCEPT CEVAP LINE 25 POSITION 76 PROMPT ON EXCEPTION SW
              GO H1.
      *     MOVE UYE-NO1 TO UYE-NO Y-CARI-NO.
       HB1.
      *    OPEN INPUT UYE.
      *HB2.
      *    READ UYE RECORD KEY UYE-NO INVALID KEY GO HATA-S.
      *    MOVE UYE-NO  TO Z-KIMLIK
           MOVE N-AD    TO Z-ADI       MOVE N-SOY   TO Z-SOY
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
           WRITE DOKUM FROM SAT7       
           WRITE DOKUM FROM SATIR12    ADD 7 TO SAT.
           INITIALIZE TT-BORC TT-ALACAK.
       ZXC.
           MOVE 1 TO I-SAYAC.
           MOVE UYE-NO1 TO Y-CARI-NO.
           OPEN INPUT CARI.
       STAR1.
           START CARI KEY NOT LESS THAN CARI-NO INVALID KEY 
               PERFORM HATA-H   GO AL2.
       OKU1.
           READ CARI NEXT AT END GO BITTI.
           IF Y-CARI-NO = UYE-NO1 NEXT SENTENCE ELSE     GO OKU1.
       EK1.
           MOVE O-GUN        TO Z-O-GUN1.
           MOVE O-AY         TO Z-O-AY1.
           MOVE O-YIL        TO Z-O-YIL1.
           MOVE ODEME-ALACAK TO Z-ALACAK(I)  Z-ALACAK1.
           MOVE BORCLANMA    TO Z-BORC1.
           MOVE C-ACIKLAMA   TO Z-C-ACIKLAMA1
           ADD  ODEME-ALACAK TO TT-ALACAK
           ADD  BORCLANMA    TO TT-BORC.

           WRITE DOKUM FROM SATIR13.
           ADD 1 TO SAT.
           IF SAT > 62              MOVE 0 TO SAT
              WRITE DOKUM FROM SATIR15         WRITE DOKUM FROM BOS         
              WRITE DOKUM FROM BOS             WRITE DOKUM FROM BOS 
              WRITE DOKUM FROM BOS             WRITE DOKUM FROM BOS 
              WRITE DOKUM FROM BOS             WRITE DOKUM FROM BOS 
              PERFORM T-OKU1.
           GO OKU1.
       BITTI.
           MOVE TT-ALACAK TO ZT-ALACAK1     MOVE TT-BORC TO ZT-BORC1.
           COMPUTE TT-BAKIYE = TT-BORC - TT-ALACAK.
           MOVE TT-BAKIYE TO ZT-BAKIYE
           IF TT-BAKIYE > 0  MOVE "B" TO BAKIYE-TUR  ELSE  
              MOVE "A" TO BAKIYE-TUR.
           WRITE DOKUM FROM SATIR15       WRITE DOKUM FROM SATIR131
           DISPLAY " " LINE 25 ERASE EOS
              "* DOKUM BiTTi ENTER 'E DOKUNUN  *"
                   LINE 25 POSITION 26 BLINK.
           CLOSE CARI PRIN.
           ACCEPT CEV LINE 25 POSITION 62 PROMPT.
           GO Z3.

      *
      *                 SIRA NO SIRALAMA
      *

       SIRA-NO.
      *    IF NEY = 4 AND N-AD  = SPACES MOVE "A" TO N-AD.
      *    IF NEY = 5 AND N-SOY = SPACES MOVE "A" TO N-SOY.
      *    MOVE SPACES TO N-AD N-SOY.
           DISPLAY " " LINE 25 ERASE EOS.
           MOVE 2 TO SAT51.
           INITIALIZE ASAYI S DIZ-AD-SOY DIZ-AD-SOY1 UYE-NO
      *    MOVE 1 TO S.
      *    MOVE ZEROES TO ASAYI.
           MOVE SPACES TO DIZ-AD-SOY.
      *    MOVE COLOR-NAME(1) TO  BACKGROUND-COLOR.
           MOVE COLOR-NAME(7) TO  FOREGROUND-COLOR.
           DISPLAY "  öye No         öye Adç                           "
               LINE 2 POSITION 30 REVERSE LOW CONTROL CONTROL-VALUE.
           OPEN INPUT UYE.
           IF NEY = 4         MOVE 1 TO K N         MOVE N-AD TO ADI
             PERFORM BUYUK 14 TIMES
             DISPLAY ADI LINE 1 POSITION 14 LOW
             MOVE ADI TO N-AD
             MOVE 2 TO SAT      MOVE 0 TO S
             MOVE COLOR-NAME(7) TO FOREGROUND-COLOR
             START UYE KEY NOT LESS THAN N-AD INVALID KEY  GO HATA.
           IF SW = 9       MOVE 1 TO N K
              START UYE KEY NOT LESS THAN N-AD INVALID KEY GO HATA.
           IF SW = 10      
            START UYE KEY NOT LESS THAN UYE-NO  INVALID KEY GO HATA.
       SS-OKU.
           READ UYE NEXT AT END  MOVE 0 TO S  CLOSE UYE  GO SON.
           IF NEY = 4 MOVE N-AD TO ADI-K
            IF AAA(1) NOT = KARSILAS(1)  MOVE 0 TO S  CLOSE UYE  GO SON.
           ADD 1 TO S.
           IF S > 1500  CLOSE UYE  GO SON.
           MOVE UYE-NO  TO SAYI1(S) Z-SAYI(S).
           MOVE N-SOY   TO DIZ-SOY(S).
           MOVE N-AD    TO DIZ-AD(S).
           MOVE C-CINS  TO D-CINS(S).
           GO SS-OKU.
       SON.
           ADD 1 TO SAT51 S.
           IF SAYI1(S) = SPACES DISPLAY SPACES SIZE 38
                            LINE SAT51 POSITION 40.
           DISPLAY
             "≤                                                  "
                         LINE SAT51 POSITION 30 
               Z-SAYI(S) LINE SAT51 POSITION 32
               DIZ-AD(S) LINE SAT51 POSITION 47 
              DIZ-SOY(S) LINE SAT51 POSITION 61 .
        SIRA.
           IF SAT51 > 23            DISPLAY 
             "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
               LINE 25 POSITION 30 REVERSE   MOVE 3 TO SAT51   GO AKTAR.
           IF SAYI1(S) = SPACES             ADD 1 TO SAT51      DISPLAY
              "≤                                                  "
                    LINE SAT51 POSITION 30 
             ADD 1 TO SAT51              DISPLAY 
               "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
             LINE SAT51 POSITION 30 REVERSE   MOVE 3 TO SAT51  GO AKTAR.
           GO SON.
        AKTAR.
           MOVE S TO S-SON.         ADD 1 TO S-SON.
           SUBTRACT 1 FROM S GIVING SSS SAYFA3 .
           MOVE 1 TO N S.           MOVE 22 TO SON SONZ.
           COMPUTE SON-1  = SON  - 1.           
           COMPUTE SONZ-1 = SONZ - 1    MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1    MOVE 0 TO N1.
       ZZ3.
           COMPUTE N1 = N + 2.
           COMPUTE SAYFA3 = ( S - 1 ) / 22 + 1.
           MOVE SAYFA3 TO Z-SAYFA3      MOVE S TO Z-S.
           DISPLAY SW LINE 25 POSITION 27 REVERSE .
       DUR.
           MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
           MOVE 0 TO SW.
           ACCEPT SAYI1(S) LINE N1 POSITION 32 UPDATE CONVERT REVERSE
                  LOW NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE SAYI1(S) TO Z-SAYI(S)
                  DISPLAY Z-SAYI(S) LINE N1 POSITION 32    GO AAA.
           PERFORM SAG-TARAF.
           MOVE "RED" TO FOREGROUND-COLOR.
           MOVE SAYI1(S) TO  UYE-NO1 UYE-NO Z-UYE-NO Y-CARI-NO
           DISPLAY Z-UYE-NO   LINE 1 POSITION 14 
           DISPLAY DIZ-AD(S)  LINE 2 POSITION 14 CONTROL CONTROL-VALUE.
           DISPLAY DIZ-SOY(S) LINE 2 POSITION 28
           GO ACIL.
       AAA.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
      *    IF SW = 27 PERFORM SAG-TARAF   MOVE 0 TO SW   GO H1.
           IF SW = 27 OR 0  PERFORM SAG-TARAF  MOVE 100 TO SW  GO BASLA.
           IF SW = 13 AND SAYI1(S) = SPACES  PERFORM SAG-TARAF
              MOVE 0 TO SW  GO BASLA.
           IF SW = 13  MOVE 0 TO SW
              MOVE UYE-NO TO UYE-NO1 Z-SIRA-NO    GO SICIL-OKU.
           IF SW = 67 GO YUK-PEC.
           IF SW = 68 GO AS-PEC.
           IF SW = 53 AND N1 = 24  MOVE 2 TO SAT51
              SUBTRACT 21 FROM S   PERFORM SON 22 TIMES     GO ZZ3.
           IF SW = 53 AND SAYI1(S) = SPACES  GO ZZ3.
           IF SW = 52 AND N1 = BAS-SATIR AND S NOT = 1 MOVE 2 TO SAT51
              SUBTRACT 1 FROM S GIVING T       MOVE T TO S
              PERFORM YUK 22 TIMES      MOVE T TO S        GO ZZ3.
           IF SW = 52 GO YUKARI.
           IF SW = 53 GO ASAGI.
       YUK-PEC.
           IF S < 23    MOVE 2 TO SAT51 N   MOVE 1 TO T S
              PERFORM YUK 22 TIMES
              MOVE T TO S  MOVE 1 TO N       GO ZZ3.
           MOVE 2 TO SAT51 N
           SUBTRACT 22 FROM S GIVING T       MOVE T TO S
           PERFORM YUK 22 TIMES 
           MOVE T TO S  MOVE 1 TO N          GO ZZ3.
       AS-PEC.
           MOVE 2 TO SAT51.       MOVE S TO T      MOVE S-SON TO S 
           PERFORM YUK 22 TIMES
           ADD 22 TO T            MOVE 0 TO SW. MOVE T TO S      GO ZZ3.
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
           DISPLAY
             "≤      " LINE SAT51 POSITION 30 
              SAYI1(S) LINE SAT51 POSITION 32 LOW
            DIZ-SOY(S) LINE SAT51 POSITION 70 LOW
             DIZ-AD(S) LINE SAT51 POSITION 47 LOW.
           ADD 1 TO S.      MOVE S TO S-SON.
*****************
       SAG-TARAF.
           DISPLAY
            "                                                    "
                   LINE 2 POSITION 30
           PERFORM AL2 THRU AL3.
           MOVE 1 TO SAYFA1 Z-SAYFA1.
           MOVE BAS-SATIR TO SAT33.
           MOVE COLOR-NAME (1) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           PERFORM TEMIZ SATIR-SAYISI TIMES.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
       TEMIZ.
           ADD 1 TO SAT33.           DISPLAY
            "                                                   "
            LINE SAT33 POSITION 30 CONTROL CONTROL-VALUE.
       SAG-TEMIZ.
           PERFORM S-TEMIZ 16 TIMES.

       S-TEMIZ.    
           ADD 1 TO SAT33.
           DISPLAY "               " LINE SAT33 POSITION 66.
       SON-KOD.
           OPEN INPUT UYE.
           MOVE SPACES TO UYE-NO
           START UYE KEY NOT LESS THAN UYE-NO INVALID KEY
              GO SON-KOD2.
       SON-OKU.
           READ UYE NEXT AT END GO SON-KOD2.
           GO SON-OKU.
       SON-KOD2.
           MOVE UYE-NO TO UYE-NO1
      *     ADD 1 TO  UYE-NO1
           CLOSE UYE.           

       HATA-H.
           PERFORM HATA.
           IF HA = "23" DISPLAY "AòDAT òûLENMEMòû. AòDAT GòRòNòZ."
             LINE 23 POSITION 2 REVERSE.
           DISPLAY " ENTER 'E DOKUNUN " LINE 23 POSITION 50.
           CLOSE CARI.
           ACCEPT CEV LINE 23 POSITION 79 PROMPT ON
                  EXCEPTION YO  GO MENU.
      *
      *           SON KAYDI    S i L M E
      *
       SILME.
           OPEN I-O CARI.
           MOVE UYE-NO1 TO UYE-NO Y-CARI-NO          MOVE J TO I-SAYAC.
           READ CARI RECORD KEY CARI-NO INVALID KEY  GO KAY6.
       HS8.
           DELETE CARI INVALID KEY  GO KAY6.
           ADD 1 TO I-SAYAC.
           GO HS8.
       KAY6.
           CLOSE CARI. 
       HS9.

           OPEN I-O CARI.           COMPUTE K4 = J + 1.
       S-KAY.
           COMPUTE K = K4 - 1       MOVE K TO I-SAYAC 
           IF K4 > SON-SAYAC   GO S-KAY2.
      *    DISPLAY K4 LINE 14 POSITION 1 REVERSE
      *    ACCEPT  K  LINE 15 POSITION 1 REVERSE UPDATE NO BEEP
           MOVE D-O-GUN(K4)     TO O-GUN D-O-GUN(K) Z-O-GUN(K)
           MOVE D-O-AY(K4)      TO O-AY  D-O-AY(K)  Z-O-AY(K)
           MOVE D-O-YIL(K4)     TO O-YIL D-O-YIL(K) Z-O-YIL(K)
           MOVE D-ACIKLAMA(K4)  TO C-ACIKLAMA D-ACIKLAMA(K)
           MOVE D-ALACAK(K4)    TO ODEME-ALACAK D-ALACAK(K) Z-ALACAK(K)
           MOVE D-BORCLANMA(K4) TO BORCLANMA D-BORCLANMA(K)
                Z-BORCLANMA(K).
      *    ACCEPT CARI-KAYIT LINE 23 UPDATE.
           MOVE UYE-NO1 TO Y-CARI-NO 
           WRITE CARI-KAYIT          ADD 1 TO K4
           GO S-KAY.
      *    ACCEPT HESAP-SIRA LINE 10 POSITION 1 REVERSE UPDATE NO BEEP
      *    IF Y-SAYAC(K) = 0  MOVE K TO SAYAC  ELSE
      *                       MOVE Y-SAYAC(K) TO SAYAC.
       S-KAY2.
           CLOSE CARI.
           MOVE SON-SAYAC TO K5
           INITIALIZE D-O-GUN(K5) Z-O-GUN(K5) D-O-AY(K5) Z-O-AY(K5)
             D-O-YIL(K5)  Z-O-YIL(K5) D-ACIKLAMA(K5) D-ALACAK(K5)
             Z-ALACAK(K5) D-BORCLANMA(K5) Z-BORCLANMA(K5).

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
           GO ACIL.
      *    GO SONLAMA.

       KAYIT-S.
           DISPLAY " " LINE 25 ERASE EOS
              " <ENTER>_ Bilgi Kayçt , <Esc>_ Vazgeáme < > "
                    LINE 25 POSITION 15 REVERSE low. 
           ACCEPT CEVAP LINE 25 POSITION 56 LOW
                  PROMPT UPDATE ON EXCEPTION SW GO H1.
           DISPLAY " " LINE 25 ERASE EOS.
           OPEN I-O UYE.
           MOVE UYE-NO1 TO UYE-NO.
           WRITE UYE-KAY INVALID KEY REWRITE UYE-KAY.
           CLOSE UYE.
           GO ATA1.
       HATA.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           IF HA = "91" DISPLAY "YAPISAL BOZUKLUK VAR"
            LINE 22 POSITION 10.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
            LINE 22 POSITION 10.
           IF HA = "24" DISPLAY "DISK FULL"
            LINE 22 POSITION 18 REVERSE.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\CARI>BAKIM CARI.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK.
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
           CLOSE UYE.
       HATA-S1.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
            "SICIL DOSYASINDA KAYIT BULUNAMADI" LINE 22 POSITION 10
            "RETURN' E BASINIZ"  LINE 22 POSITION 55.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE UYE.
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
      *    IF D-O-YIL(J) = 0 OR J > 200
      *       DISPLAY SPACES SIZE 38 LINE SAT POSITION 40 GO AK.
      *    MOVE SAYI1(J) TO DEG1(J)
           DISPLAY Z-O-GUN(J) LINE SAT POSITION 1  
      *              CONTROL CONTROL-VALUE
                          "/" LINE SAT POSITION 3  LOW
                    Z-O-AY(J) LINE SAT POSITION 4  
                          "/" LINE SAT POSITION 6  LOW
                   Z-O-YIL(J) LINE SAT POSITION 7  
              Z-C-ACIKLAMA(J) LINE SAT POSITION 12 
      *               I-SAYAC LINE SAT POSITION 25
      *             Z-ADET(J) LINE SAT POSITION 30 
      *            Z-FIYAT(J) LINE SAT POSITION 36
               Z-BORCLANMA(J) LINE SAT POSITION 49 
                  Z-ALACAK(J) LINE SAT POSITION 65 .

      *    IF CARI-HAK < D-CARI-TOPLAM(J) 
      *    DISPLAY J LINE 10 POSITION 42 LOW.
           ADD 1 TO J.

       SAYFA.
           IF S = 0  MOVE 1 TO S.
           IF SAYI1(S) = SPACES   MOVE 1 TO S.
           DISPLAY SAYI1(S) LINE 1 POSITION 14
                  DIZ-AD(S) LINE 2 POSITION 14
                 DIZ-soy(S) LINE 2 POSITION 28
           MOVE SAYI1(S) TO UYE-NO1 UYE-NO Y-CARI-NO.
           PERFORM ACIL THRU AK.
       SICIL-OKU1.

           OPEN INPUT UYE.
           READ UYE RECORD KEY UYE-NO INVALID KEY CLOSE UYE
                MOVE SPACES TO N-AD
             DISPLAY "                        "
                         LINE 2 POSITION 14 CONTROL CONTROL-VALUE
            "          " LINE 1 POSITION 64       GO S-OKU4.
           CLOSE UYE.

           MOVE UYE-NO TO Z-UYE-NO.
      *    IF C-CINS = 1 or C-CINS = 0
      *                  DISPLAY "MÅüteri" LINE 1 POSITION 66 low.*
      *    IF C-CINS = 2 DISPLAY "Satçcç " LINE 1 POSITION 66 low.
      *    IF C-CINS = 3 DISPLAY "Banka  " LINE 1 POSITION 66 LOW.
      *    IF C-CINS = 4 DISPLAY "Depo   " LINE 1 POSITION 66 LOW.
           DISPLAY Z-UYE-NO LINE 1 POSITION 14 CONTROL CONTROL-VALUE
              N-AD LINE 2 POSITION 14     N-soy LINE 2 POSITION 28.
       S-OKU4.
       P-KALAN.
           DISPLAY "                    " LINE 2 POSITION 60
           IF KALAN > 0
            DISPLAY Z-KALAN LINE 2 POSITION 60 CONTROL CONTROL-VALUE LOW
             ELSE DISPLAY Z-KALAN LINE 2 POSITION 60 CONTROL
                        CONTROL-VALUE LOW .
       SIL.
           MOVE 0 TO DIZI DIZI2.
      *6.
      *    DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
      *      " <F1> Kayçt, <F6> Tekrarla  " 
      *         LINE 25 POSITION 1 REVERSE low.
      *    ACCEPT D-ADET(J) LINE SAT POSITION 30 UPDATE NO BEEP
      *         REVERSE LOW ON EXCEPTION SW
      *         MOVE D-ADET(J) TO Z-ADET(J)
      *         DISPLAY Z-ADET(J) LINE SAT POSITION 30 
      *         GO YON.
      *     MOVE D-ADET(J) TO Z-ADET(J)
      *     DISPLAY Z-ADET(J) LINE SAT POSITION 30 .
      *7.
      *    MOVE 0 TO SW.           MOVE 7 TO L.
      *    DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
      *      " <F1> Kayçt, <F6> Tekrarla  " 
      *           LINE 25 POSITION 1 REVERSE low.
      *    ACCEPT D-FIYAT(J) LINE SAT POSITION 36 UPDATE NO BEEP
      *        REVERSE LOW ON EXCEPTION SW
      *        MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *        DISPLAY Z-FIYAT(J) LINE SAT POSITION 36       GO YON.
      *    MOVE D-FIYAT(J) TO Z-FIYAT(J)
      *    DISPLAY Z-FIYAT(J) LINE SAT POSITION 36 .
       RAPOR.
           CALL "UYERAPOR" CANCEL "UYERAPOR" GO AL2.
       MENU.
           EXIT PROGRAM.
