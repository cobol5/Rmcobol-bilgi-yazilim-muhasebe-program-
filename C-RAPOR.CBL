      $set nomf rm
       IDENTIFICATION DIVISION.
       PROGRAM-ID.        ODEME-X.
       AUTHOR. HASAN TURAN.
       DATE-WRITTEN.  18/2/1999.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. PLEXUS-P75.
       OBJECT-COMPUTER. PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           COPY "SICIL1.CBL".
           COPY "BILGI1.CBL".
           COPY "SABIT1.CBL".
           COPY "CARI1.CBL".
           COPY "BASLIK1.CBL".
           COPY "SOZLES1.CBL".
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-CARI.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-SOZLE.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-SABIT.CBL".
       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       01 DOKUM PIC X(136).
       WORKING-STORAGE SECTION.
       1 CARI-DAT.
          2              PIC XXXX VALUE "CARI".
          2 T-YIL4       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".
       77 AD-SOY2          PIC X(22).
       77 AD-SOY           PIC X(22).
       77 BAS-SATIR        PIC 999.
       77 SAT51            PIC 999.
       77 IS-TUR1          PIC XX.
       77 T-MIKTAR         PIC 9(12)V99.
       77 TT-MIKTAR        PIC 9(12)V99.
       77 T-BORC           PIC 9(12)V99.
       77 TT-BORC          PIC 9(12)V99.
       77 KALAN            PIC S9(12)V99.
       77 TT-KALAN         PIC S9(12)V99.
       77 TT-KIRA-BEDEL    PIC 9(12)V99.
       77 ZTT-KIRA-BEDEL   PIC ZZZZ,ZZZ.ZZ.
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
       1 ASAYI.
         2 SAYI1      PIC X(13) OCCURS 2000 TIMES.
       1 DIZ-AD-SOY.
         2 DIZ-SOY    PIC X(12) OCCURS 2000 TIMES.
       1 DIZ-AD-SOY1.
         2 DIZ-AD     PIC X(12) OCCURS 2000 TIMES.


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
       1 BASLA-TAR.
         3 BAS-SOZ-YIL1     PIC 9999.
         3 BAS-SOZ-AY1      PIC 99.
         3 BAS-SOZ-GUN1     PIC 99.

       1 BITIS-TAR.
         3 BIT-SOZ-YIL1     PIC 9999.
         3 BIT-SOZ-AY1      PIC 99.
         3 BIT-SOZ-GUN1     PIC 99.

       1 Y-TARIH.
         2 Y-YIL      PIC 9999.
         2 Y-AY       PIC 99.
         2 Y-GUN      PIC 99.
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
       77 SW             PIC 999.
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
       77 UCRET2         PIC 9(10)V99.
       77 S-SIRA-NO1     PIC X(13).
       01 BOS            PIC X VALUE " ".
       77 KULLAN-CARI    PIC 99.
       77 KALAN-CARI     PIC 99.
       77 S-CARI-SAYAC2  PIC 99.
       77 AKCIZ2         PIC X(234) VALUE ALL "H:".
       1 SAT1. 
          2 PIC X(2)  VALUE "".
          2 Z-BASLIK1   PIC X(40).
          2 PIC X(18)    VALUE "  CARò RAPOR".
       1 SAT2.
          2 X-SOZ-TAR.
            3 PIC XX          VALUE " ".
            3 X-BAS-SOZ-GUN1     PIC Z9.
            3 PIC X            VALUE ".".
            3 X-BAS-SOZ-AY1      PIC Z9.
            3 PIC X            VALUE ".".
            3 X-BAS-SOZ-YIL1     PIC ZZZ9.
            3 PIC XXX          VALUE " - ".
            3 X-BIT-SOZ-GUN1     PIC Z9.
            3 PIC X            VALUE ".".
            3 X-BIT-SOZ-AY1      PIC Z9.
            3 PIC X            VALUE ".".
            3 X-BIT-SOZ-YIL1     PIC ZZZ9.
          2 PIC X(56)   VALUE ALL SPACES.
          2 PIC X(8)    VALUE "Sayfa : ".
          2 Z-SAYFA     PIC Z(3).

       1 BASLIK-1.
         2 PIC X(52) VALUE
       "                                       ≥ Son òülem ≥".
         2 PIC X(23) VALUE
         "                ≥      ".
         2 PIC X(41) VALUE  "          ≥               ≥      ".
       1 BASLIK-2.
        2 PIC X(52) VALUE
       "    Cari Adç                           ≥  Tarihi   ≥".
        2 PIC X(23) VALUE "       B O R Ä  ≥   A L".
        2 PIC X(41) VALUE " A C A K  ≥       Bakiye  ≥      ".

       1 SAT9.
         2 PIC X(55) VALUE
         "≥      ≥            ≥                            ≥    ".
         2 PIC X(61) VALUE  "            ≥".

       1 DF.
         2 X-SOY           PIC X(14).
       1 SATIR-A.
         2 X-AD            PIC X(40).
      *   2 X-TIC-UNVAN   PIC X(15).
         2 ZY-GUN          PIC ZZZ.
         2 PIC X           VALUE ".".
         2 ZY-AY           PIC ZZ.
         2 PIC X           VALUE ".".
         2 ZY-YIL          PIC ZZZZ.
         2 ZT-MIKTAR       PIC ZZZZZ,ZZZ,ZZZ.ZZ.
         2 PIC X           VALUE " ".
         2 ZT-BORC         PIC ZZZZZ,ZZZ,ZZZ.ZZ.
         2 PIC X           VALUE " ".
         2 Z-KALAN         PIC --------,--Z.ZZ.
         2 Z-DUSUNCELER    PIC X(6).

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
          2               PIC X(3) VALUE  "  ≥".
          2 Z-MIKTAR1     PIC ZZZZZ,ZZZ,ZZZ.ZZ.
       1 TOP-SATIR.
         2           PIC X(12) VALUE  " ".
         2 PIC X(38) VALUE "                  T O P L A M : ".
         2 ZTT-BORC         PIC ZZZZZZ,ZZZ,ZZZ.ZZ.
         2 ZTT-MIKTAR       PIC ZZZZZZ,ZZZ,ZZZ.ZZ.
         2 ZTT-KALAN        PIC ------,---,ZZZ.ZZ.
      *  2 PIC X(54) VALUE
      *   "≥                         ≥     ≥      ≥      ≥      ≥".
      *  2 PIC X(61) VALUE
      *   "            ≥            ≥             ≥".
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
       77 CIZ2         PIC X(100) VALUE ALL "ƒ".
       77 AL           PIC X(12).
       COPY "RENK.CBL".
       COMMUNICATION SECTION.
      *77 AL4            PIC X(12).
     
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON CARI SICIL PRIN BASLIK
              AMIR.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           ACCEPT DATE-1 FROM DATE.
           MOVE "H"     TO C-CINS.   
           MOVE 20      TO TX-YIL1.    MOVE T1-YIL  TO TX-YIL2.
      *    IF T-AY = 12 ADD 1 TO TX-YIL2 MOVE 0 TO T-AY.
           MOVE 1       TO BAS-SOZ-AY1 BAS-SOZ-GUN1 C-CINSI.
           MOVE T-AY    TO BIT-SOZ-AY1  MOVE T-GUN   TO BIT-SOZ-GUN1.
           MOVE T-YIL   TO BIT-SOZ-YIL1 BAS-SOZ-YIL1 T-YIL4
           MOVE 6 TO BAS-SATIR.
       H2.
           OPEN INPUT BASLIK.
           IF HA = "35" GO AL.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY " CBIL.LBR  Bozuk."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           READ BASLIK NEXT AT END GO AL.
       AL.
           CLOSE BASLIK.
           MOVE BASLIK1 TO Z-BASLIK1.   MOVE "     " TO S-SIRA-NO1.
       AMIR-YAZ.
           OPEN INPUT AMIR.
           IF HA = "35" GO ABIL2.
           MOVE 1 TO AMIR-KEY.         READ AMIR RECORD KEY AMIR-KEY.
       ABIL2.
           CLOSE AMIR.

       BIL.
           OPEN INPUT BILGI.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY " BILGI.DAT Dosyasç."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           IF HA = "35"  GO BIL2.
           READ BILGI NEXT AT END  GO BIL2.
       BIL2.
           CLOSE BILGI.
           IF CAL-YIL = 0 MOVE T-YIL TO CAL-YIL.
           MOVE CAL-AY  TO T-AY  SOZLES-AY   BIT-SOZ-AY
           MOVE CAL-YIL TO T-YIL SOZLES-YIL  BIT-SOZ-YIL1 BAS-SOZ-YIL1
                T-YIL4

           MOVE ZEROES TO ADI.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
       HH.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
               "           òülem TÅrÅ : _ (N/K/T/C/S) "
               LINE  9 POSITION 3 LOW
               "              Cari No : _____________ "
               LINE 10 POSITION 3 LOW CONTROL CONTROL-VALUE

               "           Cari Cinsi : _ (M/S/B/D/H)"
               LINE 11 POSITION 3 LOW CONTROL CONTROL-VALUE
               "        Baülama Tarih : __/__/____ (GÅn/Ay/Yçl)"
               LINE 12 POSITION 3 LOW CONTROL CONTROL-VALUE
               "          Bitiü Tarih : __/__/____ (GÅn/Ay/Yçl)"
               LINE 13 POSITION 3 LOW

      *      "F1Ekran, F2Yazçcç "    LINE 24 POSITION 1  LOW
      *    LINE 2 POSITION 31 REVERSE LOW CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " CARò HESAP
      - "          ALACAK-BORÄ TAKòP " LINE 1 POSITION 1 
               REVERSE CONTROL CONTROL-VALUE.
******************
       H1.
           MOVE 0 TO NEY AAAA YO S-SIRA-NO.
           MOVE 100 TO SW.
       KARAR.
           IF SW = 10 OR SW = 27 GO MENU.
           MOVE 0 TO ISME3 ISCI-KOD2.
           PERFORM SAYFA.
           IF SW = 10  MOVE 0 TO S-SIRA-NO    MOVE 3 TO NEY  GO SIRA-NO.
           IF SW = 9  MOVE SPACES TO S-ADSOY  MOVE 7 TO NEY  GO SIRA-NO.
           IF SW = 1 OR SW = 3 GO EKRAN.
      *    IF SW = 3 GO HS.
      *    IF SW = 53 MOVE 0 TO SW GO HB3.
       SIRA-GIR.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY "F1" LINE 24 POSITION 1  LOW CONTROL CONTROL-VALUE
                   "F2" LINE 24 POSITION 10 LOW CONTROL CONTROL-VALUE
                   "F3" LINE 24 POSITION 20 LOW CONTROL CONTROL-VALUE
                   "F4" LINE 24 POSITION 36 LOW CONTROL CONTROL-VALUE
      *             "F5" LINE 24 POSITION 54 LOW CONTROL CONTROL-VALUE
                   "F9" LINE 25 POSITION 1  LOW CONTROL CONTROL-VALUE
                  "F10" LINE 25 POSITION 24 LOW CONTROL CONTROL-VALUE
           MOVE 0 TO AAAA.
      *     IF SW = 5   MOVE 0 TO S-SIRA-NO   MOVE 4 TO NEY  GO SIRA-NO.
       H6.
           DISPLAY " " LINE 23 ERASE eos
            "<N> Nakit, <K> KrediKartç, <T> Taksit, <C> Äek, <S> Senet"
                           LINE 23 POSITION 1 LOW
            "F1Ekran, F2Yazçcç, F3Ekran(Kod) , F4 Yazçcç(Kod) "
               LINE 24 POSITION 1 LOW
            PERFORM SIRA-GIR      
            DISPLAY IS-TUR1 LINE 9 POSITION 27 LOW CONTROL CONTROL-VALUE
                    C-CINS LINE 11 POSITION 27 LOW CONTROL CONTROL-VALUE
              BAS-SOZ-GUN1 LINE 12 POSITION 27 LOW CONTROL CONTROL-VALUE
               BAS-SOZ-AY1 LINE 12 POSITION 30 LOW CONTROL CONTROL-VALUE
              BAS-SOZ-YIL1 LINE 12 POSITION 33 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-GUN1 LINE 13 POSITION 27 LOW CONTROL CONTROL-VALUE
               BIT-SOZ-AY1 LINE 13 POSITION 30 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-YIL1 LINE 13 POSITION 33 LOW CONTROL CONTROL-VALUE
           IF SW = 53  MOVE 0 TO SW  GO BA-1.
           IF SW = 27 OR 52  MOVE 0 TO SW  GO MENU.
           IF SW = 1  OR 3   GO EKRAN.
           IF SW = 2   OR 4 GO YAZICI.
           ACCEPT IS-TUR1 LINE 9 POSITION 27 NO BEEP PROMPT UPDATE
                  LOW CONTROL CONTROL-VALUE ON EXCEPTION SW  GO H6.
       BA-1.
           DISPLAY " " LINE 23 ERASE eos
       "F9CariListe(òsimSçra), F10 Cari Liste  "  LINE 25 POSITION 1 LOW
           "F1Ekran, F2Yazçcç, F3Ekran(Kod) , F4 Yazçcç(Kod) "
             LINE 24 POSITION 1 LOW
            PERFORM SIRA-GIR      
            DISPLAY C-CINS LINE 11 POSITION 27 LOW CONTROL CONTROL-VALUE
              BAS-SOZ-GUN1 LINE 12 POSITION 27 LOW CONTROL CONTROL-VALUE
               BAS-SOZ-AY1 LINE 12 POSITION 30 LOW CONTROL CONTROL-VALUE
              BAS-SOZ-YIL1 LINE 12 POSITION 33 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-GUN1 LINE 13 POSITION 27 LOW CONTROL CONTROL-VALUE
               BIT-SOZ-AY1 LINE 13 POSITION 30 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-YIL1 LINE 13 POSITION 33 LOW CONTROL CONTROL-VALUE
           IF SW = 10  MOVE 0 TO S-SIRA-NO  NEY    GO SIRA-NO.
           IF SW = 9   MOVE SPACES TO S-ADSOY  MOVE 7 TO NEY GO SIRA-NO.
           IF SW = 52  MOVE 0 TO SW   GO H6.
           IF SW = 53  MOVE 0 TO SW   GO BA-2.
           IF SW = 27  MOVE 0 TO SW   GO MENU.
           IF SW = 2 OR 4   GO YAZICI.
           IF SW = 1 OR 3   GO EKRAN.
           ACCEPT S-SIRA-NO1 LINE 10 POSITION 27 NO BEEP PROMPT UPDATE
             CONTROL CONTROL-VALUE LOW ON EXCEPTION SW   MOVE 0 TO AAAA
             GO BA-1.
       BA-2.
           IF S-SIRA-NO1 NOT = SPACES NEXT SENTENCE  ELSE  GO CIN-GIR.
           OPEN INPUT SICIL.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           READ SICIL RECORD KEY S-SIRA-NO
           CLOSE SICIL.
           DISPLAY S-AD LINE 10 POSITION 47 LOW
                  S-SOY LINE 10 POSITION 60 LOW
                    " " LINE 23 ERASE EOS
             "M_ MÅüteri, S_Satçcç, B_Banka, D_ Depo, H_ Hepsi"
                LINE 23 POSITION 6 low
             "F1Ekran, F2Yazçcç, F3Ekran(Kod) , F4 Yazçcç(Kod) "
                LINE 24 POSITION 1 LOW
            PERFORM SIRA-GIR      .
       CIN-GIR.
            DISPLAY C-CINS LINE 11 POSITION 27 LOW CONTROL CONTROL-VALUE
              BAS-SOZ-GUN1 LINE 12 POSITION 27 LOW CONTROL CONTROL-VALUE
               BAS-SOZ-AY1 LINE 12 POSITION 30 LOW CONTROL CONTROL-VALUE
              BAS-SOZ-YIL1 LINE 12 POSITION 33 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-GUN1 LINE 13 POSITION 27 LOW CONTROL CONTROL-VALUE
               BIT-SOZ-AY1 LINE 13 POSITION 30 LOW CONTROL CONTROL-VALUE
              BIT-SOZ-YIL1 LINE 13 POSITION 33 LOW CONTROL CONTROL-VALUE
              IS-TUR1      LINE 9  POSITION 27 low CONTROL CONTROL-VALUE
           IF SW = 52  MOVE 0 TO SW  GO BA-1.
           IF SW = 53  MOVE 0 TO SW  GO B5.
           IF SW = 27  MOVE 0 TO SW  GO MENU.
           IF SW = 2   OR 4  GO YAZICI.
           IF SW = 1   OR 3 GO EKRAN.
           ACCEPT C-CINS LINE 11 POSITION 27 NO BEEP PROMPT UPDATE
             LOW CONTROL CONTROL-VALUE ON EXCEPTION SW  MOVE 0 TO AAAA
             GO BA-2.
       B5.
           DISPLAY " " LINE 25 ERASE EOS
            "F1Ekran, F2Yazçcç, F3Ekran(Kod) , F4 Yazçcç(Kod) "
              LINE 24 POSITION 1 LOW
           PERFORM SIRA-GIR      
           MOVE 0 TO AAAA 
           IF SW = 1  OR 3  GO EKRAN.
           IF SW = 2  OR 4 GO YAZICI.
           IF SW = 27  MOVE 0 TO SW  GO SIRA-GIR.
           IF SW = 52  MOVE 0 TO SW  GO BA-2.
           IF SW = 53  MOVE 0 TO SW  GO BS51.
           ACCEPT BAS-SOZ-GUN1 LINE 12 POSITION 27 NO BEEP PROMPT UPDATE
                  LOW CONTROL CONTROL-VALUE ON EXCEPTION SW  GO B5.
           IF BAS-SOZ-GUN1 > 31  GO B5.
       BS51.
           DISPLAY " " LINE 25 ERASE EOS
           "F1Ekran, F2Yazçcç, F3Ekran(Kod) , F4 Yazçcç(Kod) "
             LINE 24 POSITION 1 LOW
            PERFORM SIRA-GIR      
           IF SW = 52  MOVE 0 TO SW  GO B5.
           IF SW = 53  MOVE 0 TO SW  GO BS6.
           IF SW = 2  OR 4  GO YAZICI.
           IF SW = 1  OR 3  GO EKRAN.
           IF SW = 27  MOVE 0 TO SW  GO SIRA-GIR.
           ACCEPT BAS-SOZ-AY1 LINE 12 POSITION 30 NO BEEP PROMPT UPDATE
                  LOW CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE 0 TO AAAA  GO BS51.
           IF  BAS-SOZ-AY1 > 12 GO BS51.
       BS6.
           DISPLAY " " LINE 25 ERASE EOS
             "F1Ekran, F2Yazçcç, F3Ekran(Kod) , F4 Yazçcç(Kod) "
               LINE 24 POSITION 1 LOW      PERFORM SIRA-GIR
           IF SW = 27 MOVE 0 TO SW  GO SIRA-GIR.
           IF SW = 2 OR 4  GO YAZICI.
           IF SW = 52 MOVE 0 TO SW GO BS51.
           IF SW = 53 MOVE 0 TO SW GO h5.
           IF SW = 1  OR  3 GO EKRAN.
      *     DISPLAY " " LINE 23 ERASE EOS
      *          "    Sîzleüme tarihi.    " LINE 23 POSITION 20 REVERSE
           ACCEPT BAS-SOZ-YIL1 LINE 12 POSITION 33 NO BEEP LOW
                  PROMPT UPDATE  CONTROL CONTROL-VALUE 
                  ON EXCEPTION SW MOVE 1 TO AAAA GO BS6.
           IF  BAS-SOZ-YIL1 < 0 GO BS6.
       H5.
           DISPLAY " " LINE 25 ERASE EOS
            "F1Ekran, F2Yazçcç, F3Ekran(Kod) , F4 Yazçcç(Kod) "
              LINE 24 POSITION 1 LOW
            PERFORM SIRA-GIR      
           MOVE 0 TO AAAA 
           IF SW = 1  OR 3 GO EKRAN.
           IF SW = 2  OR 4 GO YAZICI.
           IF SW = 27  MOVE 0 TO SW  GO MENU.
           IF SW = 52  MOVE 0 TO SW  GO BS6.
           IF SW = 53  MOVE 0 TO SW  GO HS51.
           ACCEPT BIT-SOZ-GUN1 LINE 13 POSITION 27 NO BEEP PROMPT
                  UPDATE LOW  CONTROL CONTROL-VALUE
                  ON EXCEPTION SW   GO H5.
           IF  BIT-SOZ-GUN1 > 31  GO H5.
       HS51.
           DISPLAY " " LINE 25 ERASE EOS
           "F1Ekran, F2Yazçcç, F3Ekran(Kod) , F4 Yazçcç(Kod) "
             LINE 24 POSITION 1 LOW
            PERFORM SIRA-GIR      
           IF SW = 52  MOVE 0 TO SW  GO H5.
           IF SW = 53  MOVE 0 TO SW  GO HS6.
           IF SW = 1 OR 3 GO EKRAN.
           IF SW = 2 OR 4  GO YAZICI.
           IF SW = 27  MOVE 0 TO SW  GO SIRA-GIR.
           ACCEPT BIT-SOZ-AY1 LINE 13 POSITION 30 NO BEEP PROMPT 
                  UPDATE LOW   CONTROL CONTROL-VALUE   ON EXCEPTION SW
                  MOVE 0 TO AAAA   GO HS51.
           IF  BIT-SOZ-AY1 > 12 GO HS51.
       HS6.
           DISPLAY " " LINE 25 ERASE EOS
           "F1Ekran, F2Yazçcç, F3Ekran(Kod) , F4 Yazçcç(Kod) "
             LINE 24 POSITION 1 LOW
            PERFORM SIRA-GIR      
           IF SW = 27  MOVE 0 TO SW  GO SIRA-GIR.
           IF SW = 52  MOVE 0 TO SW  GO HS51.
           IF SW = 53  MOVE 0 TO SW  GO H6.
           IF SW = 1  OR 3  GO EKRAN.
           IF SW = 2  OR 4  GO YAZICI.
           DISPLAY "                                            " 
              LINE 23 POSITION 1 
      *    DISPLAY " " LINE 23 ERASE EOS
      *          "    Sîzleüme tarihi.    " LINE 23 POSITION 20 REVERSE
           ACCEPT BIT-SOZ-YIL1 LINE 13 POSITION 33 NO BEEP LOW
                  CONTROL CONTROL-VALUE
                  PROMPT UPDATE ON EXCEPTION SW  MOVE 1 TO AAAA  GO HS6.
           IF BIT-SOZ-YIL1 < 0 GO HS6.

           GO SIRA-GIR.

       EKRAN.
           MOVE 0 TO TT-MIKTAR TT-KALAN TT-BORC TT-KIRA-BEDEL.
           IF C-CINS = "H" OR "h"  MOVE 0 TO C-CIN.
           IF C-CINS = "M" OR "m"  MOVE 1 TO C-CIN.
           IF C-CINS = "S" OR "s"  MOVE 2 TO C-CIN.
           IF C-CINS = "B" OR "b"  MOVE 3 TO C-CIN.
           IF C-CINS = "D" OR "d"  MOVE 4 TO C-CIN.
       BASLIK.
           MOVE 2 TO SAT.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (5) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY
           "                     ≥ Sonòülem ≥                ≥      
      -"     ≥              " LINE 1 POSITION 1 CONTROL CONTROL-VALUE
           "    Cari Adç         ≥  Tarihi  ≥       B O R Ä  ≥   A L A C
      -" A K ≥     Bakiye   " LINE 2 POSITION 1 CONTROL CONTROL-VALUE.
           MOVE 1 TO SAYFA1 Z-SAYFA1.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY BAS-SOZ-GUN1 LINE 1 POSITION 1 CONTROL CONTROL-VALUE
                           "." LINE 1 POSITION 3  CONTROL CONTROL-VALUE
                   BAS-SOZ-AY1 LINE 1 POSITION 4  CONTROL CONTROL-VALUE
                           "." LINE 1 POSITION 6  CONTROL CONTROL-VALUE
                  BAS-SOZ-YIL1 LINE 1 POSITION 7  CONTROL CONTROL-VALUE
                          "-"  LINE 1 POSITION 11 CONTROL CONTROL-VALUE
                  BIT-SOZ-GUN1 LINE 1 POSITION 12 CONTROL CONTROL-VALUE
                          "."  LINE 1 POSITION 14 CONTROL CONTROL-VALUE 
                  BIT-SOZ-AY1  LINE 1 POSITION 15 CONTROL CONTROL-VALUE
                          "."  LINE 1 POSITION 17 CONTROL CONTROL-VALUE 
                  BIT-SOZ-YIL1 LINE 1 POSITION 18 CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       ISLETME.
       SOZ-OKU.
           MOVE 1 TO Y-CARI-NO.
       H4A.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           OPEN INPUT SICIL.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\CARI>BAKIM SICIL.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           IF SW = 3      MOVE S-SIRA-NO1 TO S-SIRA-NO 
              START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY
              CLOSE SICIL  GO BASLA.
           IF SW = 1      MOVE S-SIRA-NO1 TO S-ADSOY 
             START SICIL KEY NOT LESS THAN S-ADSOY INVALID KEY
                      CLOSE SICIL GO BASLA.
       BASLA.
           READ SICIL NEXT AT END GO BITTI2.
      *    ACCEPT S-ADSOY LINE 25 UPDATE.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           IF C-CIN = 0  GO ACIL.
           IF C-CIN NOT = C-CINSI GO BASLA.
       ACIL.
           MOVE S-SIRA-NO    TO Y-CARI-NO.
           MOVE 1 TO I-SAYAC J SON-SAYAC   MOVE 0 TO T-SAT CARI-TOPLAM.
           OPEN INPUT CARI.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                         LINE 22 POSITION 8 REVERSE
              ACCEPT CEV LINE 23 POSITION 78 LOW.
           IF HA = "35" CLOSE CARI 
              DISPLAY " KAYIT YOK !.. " LINE 25 POSITION 1 REVERSE
                 ACCEPT CEV LINE 25 LOW      GO KARAR.
           START CARI KEY NOT LESS THAN CARI-NO INVALID KEY
                 CLOSE CARI  GO BASLA.
           MOVE 1 TO I-SAYAC J SON-SAYAC I.
           MOVE 0 TO T-MIKTAR T-BORC O-GUN ZY-GUN O-AY ZY-AY O-YIL
                     ZY-YIL.
       S-OKU2.
           READ CARI NEXT AT END GO DEVAM.
           IF CARI-IPTAL = "ò" OR "i" GO S-OKU2.
           IF ODEME-TARIH < BASLA-TAR GO S-OKU2.
           IF ODEME-TARIH > BITIS-TAR GO S-OKU2.
      *    IF BAS-SOZ-YIL1 > O-YIL GO S-OKU2.
      *    IF BIT-SOZ-YIL1 < O-YIL GO S-OKU2.
           IF Y-CARI-NO =  S-SIRA-NO   NEXT SENTENCE   ELSE   GO DEVAM.
           IF IS-TUR1 = " " GO SOR-YIL.
           IF IS-TUR NOT = IS-TUR1 GO S-OKU2.
       SOR-YIL.
      *    IF ( O-AY GREATER THAN BIT-SOZ-AY1 ) AND BIT-SOZ-YIL1 = O-YIL GO S-OKU2.
      *    IF ( O-AY LESS THAN BAS-SOZ-AY1 ) AND BAS-SOZ-YIL1 = O-YIL GO S-OKU2.
       I-OKU.
           MOVE I TO SON-SAYAC.      ADD ODEME-MIKTAR TO T-MIKTAR.
           ADD BORCLANMA TO T-BORC   MOVE O-GUN TO Y-GUN ZY-GUN
           MOVE O-AY TO Y-AY  ZY-AY  MOVE O-YIL TO Y-YIL ZY-YIL
           ADD 1 TO I.
           GO S-OKU2.
       DEVAM.
           CLOSE CARI.
           COMPUTE KALAN = T-BORC - T-MIKTAR  MOVE KALAN TO Z-KALAN
           MOVE T-MIKTAR   TO ZT-MIKTAR.   ADD T-MIKTAR TO TT-MIKTAR.
           MOVE T-BORC     TO ZT-BORC.     ADD T-BORC   TO TT-BORC.
           ADD  KALAN      TO TT-KALAN   ADD KIRA-BEDEL TO TT-KIRA-BEDEL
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
              DISPLAY "Yok" LINE SAT POSITION 26 LOW
                      CONTROL CONTROL-VALUE.

      *    IF KALAN = 0 OR KALAN < 0 DISPLAY "ôdeme Bitti." LINE SAT POSITION 70 LOW
      *                CONTROL CONTROL-VALUE.
           MOVE KIRA-BEDEL TO Z-KIRA-BEDEL.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR
           DISPLAY S-AD LINE SAT POSITION 1  LOW CONTROL CONTROL-VALUE
      *           S-SOY LINE SAT POSITION 12 LOW CONTROL CONTROL-VALUE
                 ZY-GUN LINE SAT POSITION 22 LOW CONTROL CONTROL-VALUE
                    "." LINE SAT POSITION 25 LOW CONTROL CONTROL-VALUE
                  ZY-AY LINE SAT POSITION 26 LOW CONTROL CONTROL-VALUE
                    "." LINE SAT POSITION 28 LOW CONTROL CONTROL-VALUE
                 ZY-YIL LINE SAT POSITION 29 LOW CONTROL CONTROL-VALUE
                ZT-BORC LINE SAT POSITION 33 LOW CONTROL CONTROL-VALUE
              ZT-MIKTAR LINE SAT POSITION 49 LOW CONTROL CONTROL-VALUE
                Z-KALAN LINE SAT POSITION 66 LOW .
           IF SAT > 22      MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
               DISPLAY " <ENTER>_ DîkÅme Devam, <Esc>_ Äçk   "
                   LINE 25 POSITION 24 REVERSE CONTROL CONTROL-VALUE
              MOVE TT-BORC       TO ZTT-BORC
              MOVE TT-MIKTAR     TO ZTT-MIKTAR
              MOVE TT-KALAN      TO ZTT-KALAN
              MOVE TT-KIRA-BEDEL TO ZTT-KIRA-BEDEL
              DISPLAY ZTT-MIKTAR LINE 24 POSITION 42 REVERSE
                      ZTT-BORC   LINE 24 POSITION 27 REVERSE
               ZTT-KALAN LINE 24 POSITION 63  REVERSE  ELSE  GO BASLA.
       E14.  
           ACCEPT CEVAP LINE 25 POSITION 60 
              PROMPT ON EXCEPTION YO  CLOSE SOZLES  MOVE 0 TO SW  GO HH.
           PERFORM BASLIK.
           IF CEVAP = "M" OR CEVAP = "m" CLOSE SOZLES GO MENU.
           GO BASLA.
       BITTI2.

           DISPLAY "  * * *  DôKöM BiTTi ENTER 'E DOKUNUN.  * * *  "
              LINE 25 POSITION 16 REVERSE.
           CLOSE SICIL.
           MOVE TT-BORC TO ZTT-BORC MOVE TT-KIRA-BEDEL TO ZTT-KIRA-BEDEL
           MOVE TT-MIKTAR TO ZTT-MIKTAR     MOVE TT-KALAN TO ZTT-KALAN
           DISPLAY ZTT-MIKTAR LINE 24 POSITION 47 REVERSE
                     ZTT-BORC LINE 24 POSITION 31 REVERSE
                    ZTT-KALAN LINE 24 POSITION 64 REVERSE
           ACCEPT CEV LINE 25 POSITION 72 PROMPT 
               ON EXCEPTION YO  CLOSE SOZLES  MOVE 0 TO SW  GO HH.
           GO HH.

       YAZICI.
           IF SW = 27 GO H1.
           IF SW = 10 GO YAZ-DOSYA.
           DISPLAY SPACES LINE 24 ERASE EOS
             "  Dar(A4)(80'lik) Kaßçt Kullançnçz.. " LINE 24 POSITION 2
              reverse
              " PRiNTER HAZIRSA <ENTER> 'A DOKUNUN , <Esc>_ Vazgeáme "
              LINE 25 POSITION 15 BLINK.
           ACCEPT CEVAP LINE 25 POSITION 76 PROMPT ON EXCEPTION
                  SWW GO YAZICI.
       HB1.
           MOVE 0 TO TT-MIKTAR TT-KALAN TT-BORC TT-KIRA-BEDEL.
           IF C-CINS = "H"  OR  C-CINS = "h"  MOVE 0 TO C-CIN.
           IF C-CINS = "M"  OR  C-CINS = "m"  MOVE 1 TO C-CIN.
           IF C-CINS = "S"  OR  C-CINS = "s"  MOVE 2 TO C-CIN.
           IF C-CINS = "B" OR  C-CINS = "b" MOVE 3 TO C-CIN.
           IF C-CINS = "D" OR  C-CINS = "d" MOVE 4 TO C-CIN.
           MOVE BAS-SOZ-GUN1 TO X-BAS-SOZ-GUN1
           MOVE BAS-SOZ-AY1  TO X-BAS-SOZ-AY1 
           MOVE BAS-SOZ-YIL1 TO X-BAS-SOZ-YIL1
           MOVE BIT-SOZ-GUN1 TO X-BIT-SOZ-GUN1
           MOVE BIT-SOZ-AY   TO X-BIT-SOZ-AY1 
           MOVE BIT-SOZ-YIL1 TO X-BIT-SOZ-YIL1

           OPEN OUTPUT PRIN.
       BASS.
           MOVE 0 TO SAT.               MOVE 0 TO SAYFA1.
       Y-BASLIK.
           ADD 1 TO SAYFA1.             MOVE SAYFA1 TO Z-SAYFA.
           WRITE DOKUM FROM BOS         WRITE DOKUM FROM SAT1. 
           WRITE DOKUM FROM SAT2.       WRITE DOKUM FROM CIZ2.
           WRITE DOKUM FROM BASLIK-1.   WRITE DOKUM FROM BASLIK-2.
           WRITE DOKUM FROM CIZ2.       MOVE 7 TO SAT.
       SICIL-AC.
           OPEN INPUT SICIL.
           IF SW = 4      MOVE S-SIRA-NO1 TO S-SIRA-NO
              START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY
              CLOSE SICIL  GO Y-BASLA.
           IF SW = 2      MOVE S-SIRA-NO1 TO S-ADSOY
              START SICIL KEY NOT LESS THAN S-ADSOY INVALID KEY
              CLOSE SICIL  GO Y-BASLA.
       Y-BASLA.
           READ SICIL NEXT AT END GO Y-BITTI2.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           IF C-CIN = 0 GO Y-ACIL.
           IF C-CIN NOT = C-CINSI  GO Y-BASLA.
       Y-ACIL.
           MOVE S-AD TO X-AD      MOVE S-SOY TO X-SOY
           MOVE S-SIRA-NO  TO Y-CARI-NO.
           MOVE 1 TO I-SAYAC J SON-SAYAC   MOVE 0 TO T-SAT CARI-TOPLAM.
           OPEN INPUT CARI.
           IF HA = "35"  CLOSE CARI
              DISPLAY " KAYIT YOK.. " LINE 25 POSITION 1 REVERSE GO B5.
           START CARI KEY NOT LESS THAN CARI-NO  INVALID KEY
                 CLOSE CARI   GO Y-BASLA.
           MOVE 1 TO I-SAYAC J SON-SAYAC I.
           MOVE 0 TO T-MIKTAR T-BORC O-GUN ZY-GUN O-AY ZY-AY O-YIL
                     ZY-YIL.
       Y-OKU2.
           READ CARI NEXT AT END GO Y-DEVAM.
           IF CARI-IPTAL = "ò" OR "i" GO Y-OKU2.
           IF ODEME-TARIH < BASLA-TAR  GO Y-OKU2.
           IF ODEME-TARIH > BITIS-TAR  GO Y-OKU2.
      *    IF BAS-SOZ-YIL1 > O-YIL GO Y-OKU2.
      *    IF BIT-SOZ-YIL1 < O-YIL GO Y-OKU2.
           IF Y-CARI-NO =  S-SIRA-NO  NEXT SENTENCE   ELSE   GO Y-DEVAM.
           IF IS-TUR1 = " "  GO Y-SOR-YIL.
           IF IS-TUR NOT = IS-TUR1  GO Y-OKU2.
       Y-SOR-YIL. 
      *    IF ( O-AY GREATER THAN BIT-SOZ-AY1 ) AND BIT-SOZ-YIL1 = O-YIL GO Y-OKU2.
      *    IF ( O-AY LESS THAN BAS-SOZ-AY1 ) AND BAS-SOZ-YIL1 = O-YIL GO Y-OKU2.
       Y-OKU.
           MOVE I TO SON-SAYAC.         ADD ODEME-MIKTAR TO T-MIKTAR.
           ADD BORCLANMA TO T-BORC.
           MOVE O-GUN TO Y-GUN ZY-GUN   MOVE O-AY  TO Y-AY  ZY-AY
           MOVE O-YIL TO Y-YIL ZY-YIL   ADD 1 TO I.
           GO Y-OKU2.
       Y-DEVAM.
           CLOSE CARI.
           COMPUTE KALAN = T-BORC - T-MIKTAR.    MOVE KALAN TO Z-KALAN
           MOVE T-MIKTAR   TO ZT-MIKTAR.    ADD T-MIKTAR TO TT-MIKTAR.
           MOVE T-BORC     TO ZT-BORC.      ADD T-BORC   TO TT-BORC.
           ADD KALAN TO TT-KALAN.      ADD KIRA-BEDEL TO TT-KIRA-BEDEL.
           IF T-MIKTAR = 0 AND T-BORC = 0 GO Y-BASLA.
       Y-SON2.
           ADD 1 TO J I.
           IF T-MIKTAR = 0   AND   T-BORC = 0  GO Y-OKU2.
           MOVE  "             " TO Z-DUSUNCELER.
      *    IF BIT-SOZ-AY1 = Y-AY AND BIT-SOZ-GUN1  NOT LESS THAN  Y-GUN
      *       AND ( T-MIKTAR > 0 OR T-BORC > 0 )
      *        MOVE "            " TO Z-DUSUNCELER       ELSE
      *        MOVE "    Yok !.  " TO Z-DUSUNCELER.
           DISPLAY S-ADSOY LINE 18 POSITION 20 REVERSE.
           MOVE KIRA-BEDEL TO Z-KIRA-BEDEL.
           WRITE DOKUM FROM SATIR-A.        WRITE DOKUM FROM BOS.
           ADD 2 TO SAT.
           IF SAT > 60  MOVE 0 TO SAT   MOVE TT-BORC TO ZTT-BORC
              MOVE TT-MIKTAR     TO ZTT-MIKTAR
              MOVE TT-KALAN      TO ZTT-KALAN
              MOVE TT-KIRA-BEDEL TO ZTT-KIRA-BEDEL
              WRITE DOKUM FROM CIZ2    WRITE DOKUM FROM TOP-SATIR
              WRITE DOKUM FROM BOS     WRITE DOKUM FROM BOS
              ADD 4 TO SAT             PERFORM Y-BASLIK.
           GO Y-BASLA.
       Y-BITTI2.
           MOVE TT-BORC  TO ZTT-BORC   MOVE TT-MIKTAR TO ZTT-MIKTAR
           MOVE TT-KALAN TO ZTT-KALAN
           MOVE TT-KIRA-BEDEL TO ZTT-KIRA-BEDEL
           WRITE DOKUM FROM CIZ2       WRITE DOKUM FROM TOP-SATIR.
           DISPLAY SPACES LINE 24 ERASE EOS
             "  *      DôKöM BiTTi ENTER 'E DOKUNUN.     *  "
                    LINE 25 POSITION 16 REVERSE BEEP.
           CLOSE SICIL CARI PRIN.
           ACCEPT CEV LINE 25 POSITION 72 PROMPT 
               ON EXCEPTION YO  CLOSE SOZLES  MOVE 0 TO SW  GO HH.
           GO HH.

      *
      *             Cari Liste
      *
       SIRA-NO.
      *    IF NEY = 4 AND S-AD  = SPACES  MOVE "A" TO S-AD.
      *    IF NEY = 5 AND S-SOY = SPACES  MOVE "A" TO S-SOY.
      *    MOVE SPACES TO S-AD S-SOY.
           MOVE 2 TO SAT51.
           INITIALIZE ASAYI  DIZ-AD-SOY DIZ-AD-SOY1 S S-SIRA-NO
            DIZ-AD-SOY.
      *    MOVE 1 TO S  MOVE ZEROES TO ASAYI.
           MOVE COLOR-NAME(4) TO  BACKGROUND-COLOR.
           MOVE COLOR-NAME(7) TO  FOREGROUND-COLOR.
           DISPLAY " Cari Kod        Cari Ad                           "
               LINE 2 POSITION 30  CONTROL CONTROL-VALUE.
           OPEN INPUT SICIL.
           IF NEY = 4     MOVE 1 TO K N      MOVE S-AD TO ADI
            DISPLAY ADI LINE 1 POSITION 14 LOW
            MOVE ADI TO S-AD   MOVE 2 TO SAT      MOVE 0 TO S
            MOVE COLOR-NAME(7) TO FOREGROUND-COLOR
            START SICIL KEY NOT LESS THAN S-AD INVALID KEY GO HATA.
           IF SW = 9    MOVE 1 TO N K
              START SICIL KEY NOT LESS THAN S-AD INVALID KEY GO HATA.
           IF SW = 10
            START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY GO HATA.
       SS-OKU.
           READ SICIL NEXT AT END  MOVE 0 TO S  CLOSE SICIL  GO SON.
      *    IF NEY = 4 MOVE S-AD TO ADI-K
      *     IF AAA(1) NOT = KARSILAS(1) MOVE 0 TO S CLOSE SICIL  GO SON.
           MOVE COLOR-NAME(8) TO  FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO  BACKGROUND-COLOR.
           ADD 1 TO S.    MOVE S-SIRA-NO TO SAYI1(S).
      *    MOVE TEL   TO DIZ-SOY(S).
           MOVE S-SOY TO DIZ-SOY(S).      MOVE S-AD TO DIZ-AD(S).
           GO SS-OKU.
       SON.
           ADD 1 TO SAT51 S.
           IF SAYI1(S) = SPACES DISPLAY SPACES SIZE 38
                         LINE SAT51 POSITION 40.
           DISPLAY
            "≤                                                 " LINE
                 SAT51 POSITION 30 LOW CONTROL CONTROL-VALUE
              SAYI1(S) LINE SAT51 POSITION 32 LOW CONTROL CONTROL-VALUE
            DIZ-AD(S)  LINE SAT51 POSITION 47 LOW CONTROL CONTROL-VALUE
            DIZ-SOY(S) LINE SAT51 POSITION 60 LOW CONTROL CONTROL-VALUE.
        SIRA.
           IF SAT51 > 23        DISPLAY 
              "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
               LINE 25 POSITION 30 REVERSE    MOVE 3 TO SAT51  GO AKTAR.
           IF SAYI1(S) = SPACES  ADD 1 TO SAT51     DISPLAY
              "≤                                                  "
            LINE SAT51 POSITION 30         ADD 1 TO SAT51    DISPLAY 
               "Yîn ve Page Tuülarçnç Kullançn, <Enter>_Seá        "
              LINE SAT51 POSITION 30 REVERSE  MOVE 3 TO SAT51  GO AKTAR.
           GO SON.
        AKTAR.
           MOVE S TO S-SON.   ADD 1 TO S-SON.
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
      *    DISPLAY SW LINE 24 POSITION 27 REVERSE .
       DUR.
      *    MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE 0 TO SW.
           ACCEPT SAYI1(S) LINE N1 POSITION 32 UPDATE REVERSE
                  LOW NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE SAYI1(S) TO S-SIRA-NO
                  DISPLAY SAYI1(S) LINE N1 POSITION 32  GO AAA.
           MOVE SAYI1(S) TO S-SIRA-NO S-SIRA-NO1.
           PERFORM SAG-TARAF.
           MOVE COLOR-NAME(4) TO  FOREGROUND-COLOR.
           DISPLAY DIZ-AD(S) LINE 10 POSITION 40 CONTROL CONTROL-VALUE
            S-SIRA-NO1 LINE 10 POSITION 27 LOW CONTROL CONTROL-VALUE.
           MOVE 0 TO SW.
           GO BA-2.
       AAA.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
           IF SW = 27  PERFORM SAG-TARAF  MOVE 0 TO SW  GO SIRA-GIR.
           IF SW = 27 OR 0   PERFORM SAG-TARAF   MOVE 100 TO SW
              GO BASLA.
           IF SW = 13 AND SAYI1(S) = SPACES   PERFORM SAG-TARAF
              MOVE 0 TO SW  GO BASLA.
           IF SW = 13  MOVE 0 TO SW
              MOVE S-SIRA-NO TO S-SIRA-NO1 Z-SIRA-NO  GO SIRA-GIR.
           IF SW = 67 GO YUK-PEC.
           IF SW = 68 GO AS-PEC.
           IF SW = 53 AND N1 = 24  MOVE 2 TO SAT51
              SUBTRACT 21 FROM S PERFORM SON 22 TIMES    GO ZZ3.
           IF SW = 53 AND SAYI1(S) = SPACES GO ZZ3.
           IF SW = 52 AND N1 = 3 AND S NOT = 1 MOVE 2 TO SAT51
              SUBTRACT 1 FROM S GIVING T       MOVE T TO S
              PERFORM YUK 22 TIMES   MOVE T TO S    GO ZZ3.
           IF SW = 52 GO YUKARI.
           IF SW = 53 GO ASAGI.
       YUK-PEC.
           IF S < 23         MOVE 2 TO SAT51 N   MOVE 1 TO T S
            PERFORM YUK 22 TIMES  MOVE T TO S  MOVE 1 TO N  GO ZZ3.
      *     SUBTRACT 1 FROM SAYFA3. 
           MOVE 2 TO SAT51 N  SUBTRACT 22 FROM S GIVING T  MOVE T TO S
           PERFORM YUK 22 TIMES   MOVE T TO S   MOVE 1 TO N    GO ZZ3.
       AS-PEC.
           MOVE 2 TO SAT51.       MOVE S TO T      MOVE S-SON TO S 
           PERFORM YUK 22 TIMES   ADD 22 TO T
           MOVE 0 TO SW.  MOVE T TO S        GO ZZ3.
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
      *    ADD 1 TO S.
      *    MOVE S TO S-SON.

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
       SAG-TARAF.
           PERFORM HH.
           MOVE 1 TO SAYFA1 Z-SAYFA1.          MOVE 4 TO SAT33.
       TEMIZ.
           ADD 1 TO SAT33
           DISPLAY
             "                                                   "
                 LINE SAT33 POSITION 30 CONTROL CONTROL-VALUE.
       HB521.
       HATA-H.
           PERFORM HATA.
           IF HA = "23" DISPLAY "CARI KUTUGUNDE KAYIT BULUNAMADI"
             LINE 23 POSITION 2 REVERSE.
           DISPLAY " ENTER 'E DOKUNUN " LINE 23 POSITION 50.
           CLOSE CARI.
           ACCEPT CEV LINE 23 POSITION 79 PROMPT ON
              EXCEPTION YO GO MENU.
       
       YAZ-DOSYA.
           MOVE 0 TO SW.
           DISPLAY " Yazçcç Dosya Adç : "
                LINE 5 POSITION 1 CONTROL CONTROL-VALUE REVERSE.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           ACCEPT YAZ-DOSYA LINE 5 POSITION 21 CONTROL CONTROL-VALUE
                 REVERSE NO BEEP UPDATE ON EXCEPTION SW GO H1.
           GO H1.

       HATA.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           IF HA = "9(" OR "9+"  DISPLAY "YAPISAL BOZUKLUK VAR"
             LINE 22 POSITION 10.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
             LINE 22 POSITION 10.
           IF HA = "24" DISPLAY "DISK FULL"
             LINE 22 POSITION 18 REVERSE.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ."
             LINE 22 POSITION 8 REVERSE BLINK
              DISPLAY "C:\KUAFERA>BAKIM CARI.DAT YAZIN ve Enter."
                   LINE 23 POSITION 8 REVERSE BLINK.
       HATA-A.
           PERFORM HATA.
           IF HA = "23" DISPLAY " DOSYADA KAYIT BULUNAMADI" 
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

       MENU.
           EXIT PROGRAM.
