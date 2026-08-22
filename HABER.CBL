      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.     MUSTERI1.
       AUTHOR.         HASAN TURAN.
       DATE-WRITTEN.   28/12/2001.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.  ACER-433.
       OBJECT-COMPUTER.  ACER-433.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           COPY "SICIL1.CBL".
           COPY "HES-NO1.CBL".
           COPY "CESIT1.CBL".
           COPY "SABIT1.CBL".
           COPY "SON1.CBL".
           COPY "FIS1.CBL".
           COPY "BASLIK1.CBL".
           COPY "GARSON1.CBL".
           SELECT BILGI ASSIGN TO    RANDOM "BILGI.DAT"
                  ORGANIZATION INDEXED       ACCESS MODE DYNAMIC
                  RECORD KEY BILGI-NO        FILE STATUS HA.
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-FIS.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-HES2.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-CESIT.CBL".
       COPY "FD-SON.CBL".
       COPY "FD-GARSON.CBL".
       COPY "FD-SABIT.CBL".
       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM PIC   X(236).
       WORKING-STORAGE SECTION.
       77 Z-DEVI-AYN    PIC ZZZ,ZZZ,ZZZ.ZZ.
       77 HESAP-NO11    PIC X(10).
       77 HESAP-NO2     PIC X(4).
       77 HESAP-NO22    PIC X(4).
       77 HESAP-NO3     PIC X(15).

       77 HESAP-NO5     PIC X(4).
       77 HESAP-NO6     PIC X(4).
       77 HESAP-ADI2    PIC X(14).
       77 EM-GE-AL1     PIC 9(4).
       77 EM-GI-RED1    PIC 9(4).
       77 T-BORC        PIC 9(15).
       77 U-GUN         PIC 9(3).
      *COPY "TESELDAT.CBL".
       1 FIS-DAT.
          2              PIC XXXX VALUE "FATU".
          2 T-YIL3       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".
       1 ADI.
         2 AAA           PIC X   OCCURS 22 TIMES.
       1 ESEC.
         2 HESS-NO       PIC X(5)          OCCURS 1000 TIMES.
         2 YH-NO         PIC ZZZ           OCCURS 1000 TIMES.
         2 DIZ-ADI       PIC X(20)         OCCURS 1000 TIMES.
         2 BIR-FIYAT     PIC ZZZZZZ        OCCURS 1000 TIMES.
      *  2 MAL-ADI       PIC X(26)         OCCURS 15 TIMES.
       77 H              PIC XX.
       77 J              PIC 999.
       77 J2             PIC 999.
       77 T              PIC 999.
       77 PP             PIC 999.
       77 S-SON          PIC 999.
       77 SONA           PIC 99.
       77 SON-1          PIC 99.
       77 SATI           PIC 999.
       77 AAAA           PIC 9.
       77 N1             PIC 999.
       77 SONZ           PIC 999.
       77 SONZ-1         PIC 99.
       77 DON            PIC 99.
       77 DON-1          PIC 99.
       77 DONZ           PIC 99.
       77 DONZ-1         PIC 99.
       77 HESAP-ADIZ     PIC X(26).
       77 HESAP-ADI1     PIC X(26).
       77 JJJ            PIC 999.
       77 K              PIC 999.
       77 K3            PIC 999.
       77 R             PIC 999.
       77 K1            PIC 999.
       77 KK            PIC 999.
       77 MM            PIC 999.
       77 HATA-PRINT    PIC XX.
       77 A-ESAS        PIC 9(15).
       77 A-BORC        PIC 9(15).
       77 A-BAKIYE      PIC S9(15).
       77 T-KKDVLI1     PIC 9(15).
       77 HA           PIC XX.
       77 N            PIC 999.
       77 M            PIC 999.
       77 O            PIC 999.
       77 I            PIC 999.
       77 II           PIC 999.
       77 YO           PIC 99.
       77 AY3          PIC 99.
       77 SW           PIC 99.
       77 SAY          PIC 999.
       77 YAPRAK1      PIC 999.
       77 BAKIYE       PIC S9(14).
       77 SAY1         PIC 99.
       77 IK-NO1            PIC 9(4).
       77 SIRA              PIC 9(8).
       77 S-SIRA-NO1        PIC X(12).
       77 S-SIRA-NO2        PIC X(12).
       77 S-SIRA            PIC X(12).
       77 CEV               PIC X.
       77 SAT               PIC 99.
       77 Z-HESAP-NO2       PIC X(8).
       77 Z-HESAP-ADI2      PIC X(30).
       77 Z-CESIT-ADI       PIC X(13).
       77 DATE-1            PIC X(6).

       1 TARIH1 REDEFINES DATE-1.
         2 T1-YIL      PIC 9(2).
         2 T-AY        PIC 9(2).
         2 T-GUN       PIC 9(2).

       1 T-YIL.
         2 TX-YIL1     PIC 9(2).
         2 TX-YIL2     PIC 9(2).

       1 TARIH2-A.
         2 SILES1      PIC X.
         2 AY1         PIC 99.
         2 SILES2      PIC X.
         2 GUN1        PIC 99.

       77 YIL2         PIC 9999.
       1 TARIH2.
         2 YIL1        PIC 9999.
         2 AY2         PIC 99.
         2 GUN2        PIC 99.

       1 TARIH-A.
         2 YIL-A       PIC 9999.
         2 AY-A        PIC 99.
         2 GUN-A       PIC 99.

         77 GUN-2       PIC 999.
         77 FARK-GUN    PIC 999.

       1 BOS           PIC X      VALUE ALL " ".
       1 CIZ           PIC X(80)  VALUE ALL "ƒ".

       77 ZE-ACIKLA    PIC X(20).
       77 AL           PIC X(13).

       1 BAS1.
      *  2 PIC X       VALUE "".
         2 PIC X(14)   VALUE "            ".
         2 Z-HESAP-NO  PIC X(18).
         2 PIC X(17)   VALUE ALL " ".
         2 PIC X       VALUE "".
         2             PIC X(38) VALUE " MöûTERò òûLEM RAPORU     ".

       1 BAS1-2.
         2 PIC X(13)   VALUE "MÅüteri : ".
         2 Z-HESAP-NO1 PIC X(15).
         2 PIC X(40)   VALUE ALL " ".
         2 PIC X       VALUE "".
         2             PIC X(38) VALUE " MöûTERò òûLEM RAPORU     ".

       1 BAS2.
         2 PIC X(11)    VALUE " MÅüteri : ".
         2 Z-ADI  PIC X(14).
         2 Z-SOY  PIC X(16).
         2 PIC X(2)     VALUE ALL " ".
         2 Z-KOD        PIC X(12).
         2 PIC X(5)     VALUE ALL " ".
         2 DATE-2       PIC X(6).
         2 PIC X(5)     VALUE "     ".
         2 Z-SAYFA      PIC ZZZ.

       1 BAS4.
         2 PIC X(56) VALUE
           "  Tarih   ≥ òülem Adç           ≥ òülemi Yapan         ≥".
         2 PIC X(57) VALUE  "Ad.No≥         Tutar   ≥".

       1 SATIR1.
         2 ZZ-GUN1         PIC ZZ.
         2 PIC X           VALUE ".".
         2 ZZ-AY1          PIC ZZ.
         2 PIC X           VALUE ".".
         2 ZZ-YIL1         PIC ZZZZ.
         2 Z-HESAP-ADI     PIC BX(21).
         2 Z-ACIKLAMA      PIC BX(20).
         2 ZZ-YAPRAK1      PIC ZZZZZZZ.
         2 ZZ-KKDVLI1      PIC ZZZZZZZZZZ,ZZZ,ZZZ.

        1 Z-FAT.
          2 Z-FAT-NO        PIC  X.
          2 XY-HESAP-NO     PIC Z(3).
          2 CIKIS-YAPRAK    PIC zZZZZZ.
          2 Z-SILME-MIK     PIC BZZZZZ,ZZZ.Z.
          2 Z-SERI-NO       PIC BX(7).
          2 Z-GUN2          PIC ZZ.
          2 Z-AY2           PIC ZZ.
          2 Z-YIL2          PIC ZZZZ.
          2 PIC X(2)        VALUE " ".
          2 CIKIS-GUN       PIC ZZ.
          2 CIKIS-AY        PIC ZZ.
          2 CIKIS-YIL       PIC ZZZZ.
          2 BASKA-GUN       PIC ZZ.
          2 BASKA-AY        PIC ZZ.
          2 BASKA-YIL       PIC ZZZZ.
         2 ZZ-ALACAK       PIC ZZZZZZZZ,ZZZ,ZZZ.
         2 ZZ-BAKIYE1      PIC ZZZZZZZZ,ZZZ,ZZZ.
         2 Z-BAKIYE-TUR    PIC BX.

       1 A-GENEL.
         2 PIC X(24)        VALUE ALL " ".
         2 ZM-ALACAK        PIC ZZZZ.
         2 PIC X(24)        VALUE ALL " ".
         2 PIC X(10)        VALUE "  TOPLAM :".
         2 ZM-BORC          PIC ZZZZ,ZZZ,ZZZ,ZZZ.
         2 ZM-BAKIYE        PIC ZZZZ,ZZZ,ZZZ,ZZZ.
         2 Z-BAKIYE-TUR1    PIC BX.

       1 T-GENEL.
         2 PIC X(20)        VALUE ALL " ".
         2 ZTTT-ALACAK      PIC ZZZZ.
         2 PIC X(20)        VALUE ALL " ".
         2 PIC X(14)        VALUE "GENEL TOPLAM :".
         2 ZTTT-BORC        PIC ZZZZZZZZ,ZZZ,ZZZ,ZZZ.
         2 ZTTT-BAKIYE      PIC ZZZZZ,ZZZ,ZZZZZZ.
         2 Z-BAKIYE-TUR2   PIC BX.

       1 AY-TOPLAM.
         2 PIC X(29)        VALUE ALL " ".
         2 ZA-BORC          PIC ZZZZ,ZZZ,ZZZ,ZZZ.
         2 PIC X(5)         VALUE  "   ".
         2 ZA-BAKIYE        PIC ZZZZ,ZZZ,ZZZ,ZZZ.
         2 PIC X(8)         VALUE ALL " ".
         2 Z-AYAD           PIC X(7).
         2 PIC X(18)        VALUE  " AY SONU ".

       1 E-SATIR.
         2 Z-GUN1           PIC ZZ.
         2 PIC X            VALUE ".".
         2 Z-AY1            PIC ZZ.
         2 PIC X            VALUE ".".
         2 Z-YIL3           PIC ZZZZ.
         2 E-ISLEM          PIC BX(14).
         2 E-ACIKLA         PIC BX(14).
         2 Z-YAPRAK1        PIC ZZZZ.
         2 Z-KKDVLI1        PIC ZZZZZZZZZZ.
         2 E-ADI            PIC BX(11).
         2 E-SOY            PIC BX(11).
       1 E-SATIR2.
         2 S-SIRA2          PIC BX(12).
      *  2 Z-ALACAK         PIC ZZZZZ,ZZZ,ZZZ.
      *  2 Z-BAKIYE1        PIC ZZZZZZ,ZZZ,ZZZ.
      *  2 BAKIYE-TUR       PIC BX.

       1 BAS6            PIC X(80) VALUE ALL "ƒ".
       1 TCIZ            PIC X(80) VALUE ALL "ƒ".
       1 CCIZ            PIC X(80) VALUE ALL "Õ".

       77 ACIK1             PIC X(21).
       77 FIS1              PIC 9(15).
       77 FIS31             PIC 9(15).
       77 FIS3              PIC ZZ,ZZZ,ZZZ,ZZZ.
       77 ZT-FARK           PIC -ZZZ,ZZZ,ZZZ,ZZZ.
       77 FARK              PIC S9(13).

       77 T-FAT-MAAS-TUT    PIC 9(12) VALUE 0.
       77 T-FATURA-TOP      PIC 9(12) VALUE 0.
       77 T-IADE-TOP        PIC 9(10).
       77 Z-NO              PIC Z(4).

       1 T-GENEL1.
         2 ZTT-BORC        PIC ZZZZ,ZZZ,ZZZ,ZZZ.
         2 ZTT-BAKIYE      PIC -ZZZZ,ZZZ,ZZZ,ZZZ.
         2 PIC X(38)       VALUE "  <== MALZEME TOPLAM ".

       77 T-BAKIYE         PIC S9(15).
       77 TT-BAKIYE        PIC S9(15).
       77 TT-BAKIYE1       PIC S9(15).
       77 T-ALACAK         PIC 9(15).
       77 TTT-BAKIYE       PIC S9(15).
       77 TTT-BORC         PIC 9(15).
       77 TTT-ALACAK       PIC 9(15).
       77 TT-BORC          PIC 9(15).
       77 TT-ALACAK        PIC 9(15).
       77 S-BAS            PIC A.

       1 AYLARIMIZ.
         2 PIC X(42) VALUE "OCAK   ûUBAT  MART   NiSAN  MAYIS  HAZiRAN".
         2 PIC X(42) VALUE "TEMMUZ A¶USTOSEYLöL  EKiM   KASIM  ARALIK ".

       1 AY4 REDEFINES AYLARIMIZ.
         2 AYLAR OCCURS 12 TIMES PIC X(7).

       77 DERS-AY      PIC 99.
       77 DERS-YIL     PIC 9999.
       77 BASLA-YIL    PIC 9999.
       77 SAYFA        PIC 9999 VALUE 0.

       COPY "RENK.CBL".
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON FIS PRIN HES-NO SON
                 AMIR GARSON SICIL.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           ACCEPT DATE-1 FROM DATE.
           ACCEPT GUN-2 FROM DAY.
           MOVE 20   TO TX-YIL1.        MOVE T1-YIL TO TX-YIL2.
           MOVE 1    TO GUN1 AY1 K3     MOVE 31     TO GUN2.
           MOVE T-AY TO AY2.            MOVE DATE-1 TO DATE-2 .
           INITIALIZE HESAP-NO11 Z-HESAP-NO HESAP-NO6  HESAP-KOD.
           MOVE 15 TO U-GUN
           MOVE "H" TO S-BAS.
       P41.
           OPEN INPUT BASLIK.
           IF HA = "35" CLOSE BASLIK GO K1A.
           READ BASLIK NEXT AT END GO K1A.
       K1A. 
           CLOSE BASLIK.

           OPEN INPUT BILGI.
           IF HA = "35"   CLOSE BILGI   GO KKK1.
       BIL-OKU.  
           READ BILGI NEXT AT END   GO KKK1.
           GO BIL-OKU.
       KKK1.
           CLOSE BILGI.
           MOVE CAL-YIL TO T-YIL YIL1 T-YIL3 BASLA-YIL  MOVE 12 TO AY2.
       AMIR-YAZ.
           OPEN INPUT AMIR.      MOVE 1 TO AMIR-KEY.
           READ AMIR RECORD KEY AMIR-KEY.
           CLOSE AMIR.
      *    ACCEPT YAZ-DOSYA LINE 19 POSITION 1 LOW 
      *         NO BEEP PROMPT UPDATE  ON EXCEPTION SW  GO BAS.
      *    MOVE BASLIK1 TO Z-BASLIK.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE "WHITE" TO BACKGROUND-COLOR.
       K1.
           INITIALIZE ADI SW YO .
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE  CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY
           "€€€€€€€≤≤≤≤≤≤≤≤±±±±±±±∞∞∞∞∞∞  MöûTERò HABER SERVòSò  ∞∞∞∞∞∞±
      -"±±±±±±≤≤≤≤≤≤≤€€€€€€€" LINE 2 POSITION 1 CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
           "€€€€€€€≤≤≤≤≤≤≤≤±±±±±±±∞∞∞∞∞∞  MöûTERò HABER SERVòSò ∞∞∞∞∞∞∞±
      -"±±±±±±≤≤≤≤≤≤≤€€€€€€€" LINE 3 POSITION 1 CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY 
             " Kaá GÅn ônceden Uyarsçn: __      " LINE 11 POSITION 12
               LOW CONTROL CONTROL-VALUE
            " Baülama Tarihi :   /        (GÅn/Ay)" LINE 12 POSITION
             20 LOW  CONTROL CONTROL-VALUE
            "   Bitiü Tarihi :   /  /     (GÅn/Ay/Yçl)" LINE 13
              POSITION 20 LOW CONTROL CONTROL-VALUE
             "Baülama Cari  Kod :           " LINE 14 POSITION 18
               LOW CONTROL CONTROL-VALUE
             "Bitiü   Cari  Kod :           " LINE 15 POSITION 18
               LOW CONTROL CONTROL-VALUE 
      *      "   HerMÅüteri SayfaBaüç : _ (E/H) " LINE 17 POSITION 12
      *        LOW CONTROL CONTROL-VALUE
           DISPLAY GUN1 LINE 12 POSITION 38 LOW
                   GUN2 LINE 13 POSITION 38 LOW
                    AY1 LINE 12 POSITION 41 LOW
                    AY2 LINE 13 POSITION 41 LOW
      *       BASLA-YIL LINE 12 POSITION 44 LOW
                   YIL1 LINE 13 POSITION 44 LOW
             S-SIRA-NO1 LINE 14 POSITION 38 LOW
             S-SIRA-NO2 LINE 15 POSITION 38 LOW
                  U-GUN LINE 11 POSITION 38 LOW
      *           S-BAS LINE 17 POSITION 38 LOW
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY CIZ LINE 23 POSITION 1 LOW.
       P6.
           DISPLAY " " LINE 24 ERASE EOS
           "<F1> Ekran, <F2> Yazçcç
      -"    "  LINE 25 POSITION 1 REVERSE.
           IF SW = 1   GO EKRAN.
           IF SW = 2   GO YAZICI.
      *    IF SW = 14 OR 52  MOVE 0 TO SW  GO P5.
           IF SW = 22 OR 53  MOVE 0 TO SW  GO B-GUN.
           IF SW = 9   GO MESAP-LISTE.
           IF SW = 10  GO MESAP-LISTE.
           IF SW = 27  MOVE 0 TO SW  GO MENU.
           ACCEPT U-GUN LINE 11 POSITION 38 UPDATE LOW NO BEEP
                  PROMPT ON EXCEPTION SW   GO P6.
       BAS2.
           IF SW = 1 OR 3  GO EKRAN.
           IF SW = 2  GO YAZICI.
           IF SW = 22 OR 53  MOVE 0 TO SW GO B-P1.
           IF SW = 14 OR 52  MOVE 0 TO SW GO P6.
       B-GUN.
           DISPLAY 
             "≤≤≤≤≤≤≤±±±±±±  DîkÅm iáin Tarih Giriniz.  ±±±±±≤≤≤≤≤≤"
                  LINE 24 POSITION 10 REVERSE CONTROL CONTROL-VALUE
           "<F1> Ekran, <F2> Yazçcç
      -"    "  LINE 25 POSITION 1 REVERSE.
           DISPLAY GUN1 LINE 12 POSITION 38 LOW
                   GUN2 LINE 13 POSITION 38 LOW
                    AY1 LINE 12 POSITION 41 LOW
                    AY2 LINE 13 POSITION 41 LOW
      *       BASLA-YIL LINE 12 POSITION 44 LOW
                   YIL1 LINE 13 POSITION 44 LOW
             S-SIRA-NO1 LINE 14 POSITION 38 LOW 
             S-SIRA-NO2 LINE 15 POSITION 38 LOW
             HESAP-ADI1 LINE 14 POSITION 38 LOW
                  U-GUN LINE 11 POSITION 38 LOW
      *           S-BAS LINE 17 POSITION 38 LOW 
            ACCEPT GUN1 LINE 12 POSITION 38 LOW
                NO BEEP PROMPT UPDATE  ON EXCEPTION SW GO BAS2.
           IF GUN1 > 31 GO B-GUN.
       B-P1.
           MOVE 1 TO AY1.
           DISPLAY " " LINE 23 ERASE EOS
             "≤≤≤≤≤≤≤±±±±±±  DîkÅm iáin Tarih Giriniz.  ±±±±±≤≤≤≤≤≤"
              LINE 24 POSITION 10 LOW  CONTROL CONTROL-VALUE
           "<F1> Ekran, <F2> Yazçcç
      -"    "  LINE 25 POSITION 1 REVERSE.
           IF SW = 1 OR 3 GO EKRAN.
           IF SW = 2   GO YAZICI.
           IF SW = 14 OR 52  MOVE 0 TO SW  GO B-GUN.
           IF SW = 22 OR 53  MOVE 0 TO SW  GO GUN.
           IF SW = 27  MOVE 0 TO SW  GO S-BAS.
      *    IF SW = 52  GO P3.
           ACCEPT AY1 LINE 12 POSITION 41 UPDATE  LOW  PROMPT
              NO BEEP ON EXCEPTION SW  GO B-P1.
           IF AY1 > 12  GO B-P1.
       BAS-YIL.
      *    DISPLAY " " LINE 24 ERASE EOS
      *    "<F1> Ekran, <F2> Yazçcç
      *"    "  LINE 25 POSITION 1 REVERSE.
      *    IF SW = 1 OR 3 GO EKRAN.
      *    IF SW = 2      GO YAZICI.
      *    IF SW = 14 OR 52  MOVE 0 TO SW  GO B-P1.
      *    IF SW = 22 OR 53  MOVE 0 TO SW  GO GUN.
      *    IF SW = 27 GO MENU.
      *    ACCEPT BASLA-YIL LINE 12 POSITION 44 UPDATE LOW NO BEEP
      *        PROMPT ON EXCEPTION SW   GO BAS-YIL.
       GUN.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 23 ERASE EOS
              "≤≤≤≤≤≤≤±±±±±±  DîkÅm iáin Tarih Giriniz.  ±±±±±≤≤≤≤≤≤"
              LINE 24 POSITION 10 LOW CONTROL CONTROL-VALUE
           "<F1> Ekran, <F2> Yazçcç
      -"    "  LINE 25 POSITION 1 REVERSE.
           IF SW = 1 OR 3 GO EKRAN.
           IF SW = 2  GO YAZICI.
           IF SW = 14 OR 52 MOVE 0 TO SW GO B-P1.
           IF SW = 22 OR 53 MOVE 0 TO SW GO P1.
           IF SW = 27 MOVE 0 TO SW GO S-BAS.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           ACCEPT GUN2 LINE 13 POSITION 38 LOW UPDATE PROMPT
               NO BEEP  ON EXCEPTION SW GO GUN.
           IF GUN2 > 31 GO GUN.
       P1.
           DISPLAY " " LINE 24 ERASE EOS
           "<F1> Ekran, <F2> Yazçcç
      -"    "  LINE 25 POSITION 1 REVERSE.
           IF SW = 1 OR 3 GO EKRAN.
           IF SW = 2 GO YAZICI.
           IF SW = 14 OR 52 MOVE 0 TO SW GO GUN.
           IF SW = 22 OR 53 MOVE 0 TO SW GO P2.
           IF SW = 27 MOVE 0 TO SW GO S-BAS.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           ACCEPT AY2 LINE 13 POSITION 41 UPDATE LOW PROMPT
               NO BEEP  ON EXCEPTION SW GO P1.
           IF  AY2 > 12 GO P1.
       P2.
           DISPLAY " " LINE 24 ERASE EOS
           "<F1> Ekran, <F2> Yazçcç
      -"    "  LINE 25 POSITION 1 REVERSE.
           IF SW = 1 OR 3 GO EKRAN.
           IF SW = 2  GO YAZICI.
           IF SW = 14 OR 52 MOVE 0 TO SW GO P1.
           IF SW = 22 OR 53 MOVE 0 TO SW GO P3.
           IF SW = 27 MOVE 0 TO SW GO S-BAS.
           ACCEPT YIL1 LINE 13 POSITION 44 UPDATE LOW NO BEEP
                  PROMPT ON EXCEPTION SW  GO P2.
           MOVE YIL1 TO  T-YIL3.
       P3.
           MOVE 1 TO PP.
           DISPLAY " " LINE 24 ERASE EOS
           "<F1> Ekran, <F2> Yazçcç
      -"    "  LINE 25 POSITION 1 REVERSE.
           IF SW = 1  GO EKRAN.
           IF SW = 2  GO YAZICI.
           IF SW = 14 OR 52  MOVE 0 TO SW  GO P2.
           IF SW = 22 OR 53  MOVE 0 TO SW  GO P4.
           IF SW = 9  GO MESAP-LISTE.
           IF SW = 10 GO MESAP-LISTE.
           IF SW = 27 OR 14 GO B-GUN.
           ACCEPT S-SIRA-NO1 LINE 14 POSITION 38 UPDATE LOW NO BEEP
                  PROMPT ON EXCEPTION SW   GO P3.
       P4.
           MOVE S-SIRA-NO1 TO S-SIRA-NO .
           PERFORM SICIL-OKU.
           DISPLAY S-AD LINE 14 POSITION 51 LOW CONTROL CONTROL-VALUE
                  S-SOY LINE 14 POSITION 64 LOW CONTROL CONTROL-VALUE.
      *          ADRES1 LINE 15 POSITION 60 LOW CONTROL CONTROL-VALUE.
       P5.
           DISPLAY " " LINE 24 ERASE EOS
           "<F1> Ekran, <F2> Yazçcç
      -"    "  LINE 25 POSITION 1 REVERSE.
           IF SW = 1   GO EKRAN.
           IF SW = 2   GO YAZICI.
           IF SW = 14 OR 52  MOVE 0 TO SW  GO P3.
           IF SW = 22 OR 53  MOVE 0 TO SW  GO S-BAS.
           IF SW = 9   GO MESAP-LISTE.
           IF SW = 10  GO MESAP-LISTE.
           IF SW = 27 OR 14  GO B-GUN.
           ACCEPT S-SIRA-NO2 LINE 15 POSITION 38 UPDATE LOW NO BEEP
                  PROMPT ON EXCEPTION SW   GO P5.
       S-BAS.
           MOVE S-SIRA-NO2 TO S-SIRA-NO .
           PERFORM SICIL-OKU.
           DISPLAY S-AD LINE 15 POSITION 51 LOW CONTROL CONTROL-VALUE
                  S-SOY LINE 15 POSITION 64 LOW CONTROL CONTROL-VALUE.
      *P7.
      *    IF SW = 14 OR 52  MOVE 0 TO SW  GO P6.
      *    IF SW = 22 OR 53  MOVE 0 TO SW  GO B-GUN.
      *    IF SW = 27 OR 14 GO B-GUN.
      *    IF SW = 1 OR 3 GO EKRAN.
      *    IF SW = 2      GO YAZICI.
      *    MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
      *    DISPLAY "  Her Hesabç Ayrç sayfaya yazmak iáin E Yazçnçz.  "
      *           LINE 24 POSITION 10 REVERSE CONTROL CONTROL-VALUE
      *      "<F1> Ekran, <F2> Yazçcç " LINE 25 POSITION 1 REVERSE.
      *    MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *     DISPLAY GUN2 LINE 13 POSITION 38 LOW
      *            S-BAS LINE 15 POSITION 38 LOW 
      *              AY1 LINE 12 POSITION 41 LOW
      *              AY2 LINE 13 POSITION 41 LOW
      *             YIL1 LINE 13 POSITION 44 LOW
      *       S-SIRA-NO1 LINE 14 POSITION 38 LOW
      *       S-SIRA-NO2 LINE 15 POSITION 38 LOW
      *            U-GUN LINE 16 POSITION 38 LOW
      *     ACCEPT S-BAS LINE 17 POSITION 38 LOW 
      *         NO BEEP PROMPT UPDATE  ON EXCEPTION SW  GO P7.
      *    MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           GO B-GUN.

       EKRAN.
           MOVE BASLA-YIL TO YIL-B.
      *     accept T-YIL3  LINE 23 UPDATE REVERSE NO BEEP.
           MOVE 0 TO  TTT-BAKIYE TTT-BORC TT-BAKIYE TT-BORC
              T-BORC T-BAKIYE TT-ALACAK T-ALACAK TTT-ALACAK.
           MOVE S-SIRA-NO1 TO S-SIRA-NO .
           PERFORM SICIL-OKU.   MOVE O-SIRA TO CARI-KOD

           OPEN INPUT FIS.
           PERFORM DOS-KONT   
      *     MOVE HESAP-NO11 TO HESAP-KOD.  
            MOVE GUN1 TO GUN-B
           MOVE AY1        TO AY3 AY-B.  
           START FIS KEY NOT LESS THAN CARI-KOD INVALID KEY
            DISPLAY SPACES LINE 23 ERASE EOS
             " Fòû KAYDI BULUNAMADI. " LINE 22 POSITION 25 BLINK REVERSE
                CLOSE FIS    ACCEPT CEV    GO MENU.
       EKRAN21.
           READ FIS NEXT AT END  CLOSE FIS  GO EKR.
      *    accept TARIH-F  LINE 23 UPDATE REVERSE NO BEEP.
      *    IF HESAP-KOD = SPACES GO EKRAN21.
      *    IF BASLA-YIL > YIL-B  GO EKRAN21.
           IF S-SIRA-NO2 NOT = SPACES  AND  CARI-KOD > S-SIRA-NO2
              GO EKRAN21.
       EKR.
           CLOSE FIS.
           MOVE CARI-KOD TO S-SIRA .
      *    PERFORM SICIL-OKU.
       
       EK-DOK.
           OPEN INPUT FIS.      MOVE 1 TO AY3 K.
      *       PERFORM DOS-KONT 
           INITIALIZE SIRA O A-ESAS A-BORC A-BAKIYE.
       T-STAR.
           MOVE BASLA-YIL TO YIL-B.
           INITIALIZE TARIH-F   YAPRAK A-ESAS T-BAKIYE R.
           MOVE GUN1 TO GUN-B   MOVE AY1 TO AY3 AY-B.
           MOVE S-SIRA TO CARI-KOD
           START FIS KEY NOT LESS THAN CARI-KOD INVALID KEY
             DISPLAY SPACES LINE 23 ERASE EOS " Fòû KAYDI BULUNAMADI. "
              LINE 22 POSITION 25 BLINK REVERSE  CLOSE FIS  ACCEPT CEV
              GO MENU.
       E1.
      *    IF HESAP-KOD NOT = SPACES        MOVE 0 TO TT-BAKIYE
      *    MOVE HESAP-KOD TO HESAP-NO3    ELSE     GO E-P6.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(3) TO FOREGROUND-COLOR.
           DISPLAY "  Tarih   ≥òülem         ≥" LINE 1 POSITION 1
                LOW
            "iülemi Yapan ≥Ad.No≥Tutar  ≥ Adç Soyadç HABER VER" 
            LINE 1 POSITION  27 LOW
           MOVE 2 TO SAT.           ADD 1 TO K1.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.      MOVE 0 TO K.
       E-P6.
           READ FIS NEXT AT END   ADD 1 TO M   GO BITTI.
      *     accept TARIH-B  LINE 24 UPDATE REVERSE NO BEEP.
           IF BASLA-YIL > YIL-B   GO E-P6.
           IF YIL1 < YIL-B        GO E-P6.
      *    DISPLAY HESAP-NO3 LINE 11 REVERSE
      *    ACCEPT HESAP-KOD LINE 12 UPDATE REVERSE NO BEEP.
      *    IF YIL-B NOT = YIL1  GO E-P6.
           ADD 1 TO K.
           COMPUTE FARK-GUN = GUN-2 - GUN-1
      *    ACCEPT FARK-GUN  LINE 12 UPDATE REVERSE NO BEEP.
           IF U-GUN > FARK-GUN GO E-P6.
           IF S-SIRA-NO2 NOT = SPACES AND CARI-KOD > S-SIRA-NO2
              GO BITTI.
           MOVE GUN-B TO GUN-A  MOVE AY-B TO AY-A  MOVE YIL-B TO YIL-A.
           IF TARIH-A > TARIH2  GO E-P6.
       E-DIZI.
       E-D.
           IF CARI-KOD NOT = S-SIRA
              MOVE S-SIRA TO O-SIRA     PERFORM SICIL-OKU2
              MOVE S-AD  TO E-ADI       MOVE S-SOY TO E-SOY
              MOVE 0 TO TT-ALACAK T-ALACAK TT-BAKIYE TT-BORC T-BORC
                   ELSE   GO E-P6.
           MOVE CARI-KOD TO S-SIRA S-SIRA2.
       E-DIZI1.
           MOVE AY-B  TO AY3.   ADD 1 TO I.    MOVE ACIKLA TO ACIK1
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       E-SATIR.
           ADD 1 TO N
           MOVE YAPRAK TO Z-YAPRAK1   MOVE YIL-B TO Z-YIL3  
           MOVE GUN-B  TO Z-GUN1      MOVE AY-B  TO Z-AY1
           COMPUTE TUTAR  = TUTAR / 1000
      *     MOVE MMIKTAR TO Z-ALACAK
           ADD  MMIKTAR  TO T-ALACAK  TT-ALACAK  TTT-ALACAK
           ADD  TUTAR  TO T-BORC    TT-BORC    TTT-BORC    A-BORC
           MOVE TUTAR  TO Z-KKDVLI1.
           ADD 1 TO R.
           MOVE HESAP-KOD TO HESAP-NO.   PERFORM K-HESAP THRU K-HESAP1.
           MOVE HESAP-ADI TO E-ISLEM.
           MOVE GARSON-KOD TO G-SIRA-NO  PERFORM GARSON-OKU
           MOVE G-AD TO E-ACIKLA.
           MOVE S-SIRA TO O-SIRA       PERFORM SICIL-OKU2
      *    DISPLAY S-SIRA-NO LINE 24  POSITION 55  REVERSE
      *    ACCEPT  S-AD LINE 25  POSITION 55 UPDATE REVERSE
           MOVE S-AD  TO E-ADI    MOVE S-SOY TO E-SOY

           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY E-SATIR LINE SAT POSITION 1 LOW CONTROL CONTROL-VALUE
      *           S-AD LINE SAT POSITION 55 LOW    
      *          S-SOY LINE SAT POSITION 65 LOW    
      *        CARI-KOD LINE SAT POSITION 30 REVERSE
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
      *    IF U-GUN < FARK-GUN 
      *      DISPLAY "HABER VER" LINE SAT POSITION 72  BLINK REVERSE
      *              CONTROL CONTROL-VALUE.
           ADD 1 TO SAT.
           IF SAT > 22   PERFORM E7   GO E-P6        ELSE     GO E-P6.
       E7.
           DISPLAY SPACE LINE 25 ERASE EOS            PERFORM BITTI.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.    MOVE 3 TO SAT.
           DISPLAY   " <ENTER> DîkÅme Devam "
                 LINE 25 POSITION 27 REVERSE CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 80 PROMPT NO BEEP
                  ON EXCEPTION SW  CLOSE FIS HES-NO   GO K1.
           DISPLAY " " LINE 3 ERASE EOS
           IF CEV = "M" OR "m"   CLOSE HES-NO FIS  GO MENU.
       E8.
           GO E1.
       BITTI.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE TT-BAKIYE TO ZM-BAKIYE
           MOVE T-BORC   TO ZM-BORC
           MOVE TT-ALACAK TO ZZ-ALACAK.
      *    IF TT-BAKIYE > 0  MOVE "B" TO BAKIYE-TUR   ELSE
      *             MOVE "A" TO BAKIYE-TUR.
           DISPLAY ZM-BORC LINE 24 POSITION 47 REVERSE CONTROL 
              CONTROL-VALUE.
      *          ZM-BAKIYE LINE 24 POSITION 63 REVERSE CONTROL
      *       CONTROL-VALUE 
      *          ZZ-ALACAK LINE 24 POSITION 50 REVERSE CONTROL
      *       CONTROL-VALUE 
      *          BAKIYE-TUR LINE 24 POSITION 79 REVERSE CONTROL
      *       CONTROL-VALUE.
       E-G-TOP2.
           CLOSE FIS.
           MOVE TTT-BAKIYE  TO ZTTT-BAKIYE.
           MOVE TTT-BORC    TO ZTTT-BORC.
           MOVE TTT-ALACAK  TO ZZ-ALACAK.
      *    IF TTT-BAKIYE > 0  MOVE "B" TO BAKIYE-TUR   ELSE
      *             MOVE "A" TO BAKIYE-TUR.
           DISPLAY ZTTT-BORC LINE 25 POSITION 43 REVERSE CONTROL
               CONTROL-VALUE
      *          ZTTT-BAKIYE LINE 25 POSITION 63 REVERSE CONTROL
      *        CONTROL-VALUE
      *            ZZ-ALACAK LINE 25 POSITION 50 REVERSE CONTROL 
      *        CONTROL-VALUE
      *          BAKIYE-TUR LINE 25 POSITION 79 REVERSE CONTROL
      *       CONTROL-VALUE 
             " GENEL TOPLAM : " LINE 25 POSITION 28 LOW
                   " BiTTi " LINE 25 POSITION 2 REVERSE BLINK.
           MOVE 0 TO TTT-BAKIYE TTT-BORC.
           ACCEPT CEV LINE 25 POSITION 79 PROMPT ON EXCEPTION SW  GO K1.
           GO K1.
       GARSON-OKU.
           OPEN INPUT GARSON
           READ GARSON RECORD KEY G-SIRA-NO INVALID KEY
                 INITIALIZE G-AD  .
           CLOSE GARSON.
       K-HESAP.
           OPEN INPUT HES-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY
                MOVE SPACES TO HESAP-ADI-A   HESAP-ADI.
           CLOSE HES-NO.
       K-HESAP1.

      *
      *                  Y A Z I C I 
      *

       YAZICI.
           IF SW = 27  MOVE 0 TO SW  GO B-GUN.
           MOVE AYLAR(AY1) TO Z-AYAD    
           DISPLAY " " LINE 22 ERASE EOS
              "Yazçcçya Dar(A4) Kaßçt Yerleütiriniz." 
                 LINE 22 POSITION 2 LOW
              "  Yazçcç Hazçrsa <ENTER>'a Dokunun, <Esc>_ Vazgeá  "
                 LINE 25 POSITION 20 REVERSE.

           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    DISPLAY "<F3> FISLöM BîlÅmÅ DîkÅmÅ. " LINE 23 POSITION 2
      *            REVERSE CONTROL CONTROL-VALUE.
           MOVE 1 TO M I.           MOVE 0 TO SAYFA Z-SAYFA.
           ACCEPT CEV LINE 25 POSITION 73 ON EXCEPTION SW GO YAZICI. 
           DISPLAY " " LINE 20 ERASE EOS
              "       Yazçcçdan DîkÅm Alçnçyor  ........." 
                 LINE 23 POSITION 20 REVERSE blink.

        ZEMIN.
           OPEN INPUT SON.
           IF HA = "35"  CLOSE SON   OPEN OUTPUT SON
                         CLOSE SON   OPEN I-O    SON.
           CLOSE SON.
           MOVE BASLA-YIL TO YIL-B.
           MOVE 0 TO  TTT-BAKIYE TTT-BORC TT-BAKIYE TT-BORC
              T-BORC T-BAKIYE TT-ALACAK T-ALACAK  TTT-ALACAK.
           OPEN INPUT FIS.
           INITIALIZE TARIH-F
           MOVE HESAP-NO11 TO HESAP-KOD.     MOVE GUN1 TO GUN-B
           MOVE AY1        TO AY3 AY-B.     MOVE S-SIRA-NO1 TO CARI-KOD
           START FIS KEY NOT LESS THAN CARI-KOD INVALID KEY
                DISPLAY SPACES LINE 23 ERASE EOS
                  "      Fòû KAYDI BULUNAMADI.     "
                    LINE 22 POSITION 25 BLINK REVERSE
                 CLOSE FIS    ACCEPT CEV           GO MENU.
       YAZ21.
           READ FIS NEXT AT END  CLOSE FIS  GO YYAZ.
      *    accept TARIH-F  LINE 23 UPDATE REVERSE NO BEEP.
           IF CARI-KOD  = SPACES  GO YAZ21.
           IF BASLA-YIL > YIL-B   GO YAZ21.
           MOVE HESAP-KOD TO HESAP-NO HESAP-NO3.
           IF S-SIRA-NO2 NOT = SPACES AND CARI-KOD > S-SIRA-NO2
              GO YAZ21.
      *    PERFORM HESAP THRU HESAP1
      *    accept HESAP-KOD LINE 25 UPDATE REVERSE NO BEEP.
           CLOSE FIS.
       YYAZ.
************
           MOVE CARI-KOD TO S-SIRA O-SIRA.
           PERFORM SICIL-OKU2
           MOVE 0 TO YAPRAK A-ESAS R.
           MOVE BASLA-YIL TO YIL-B.
           MOVE 0 TO TTT-BAKIYE TTT-BORC TT-BAKIYE TT-BORC
              T-BORC T-BAKIYE MM TTT-ALACAK TT-ALACAK T-ALACAK.
       Y-DOK.
           OPEN OUTPUT PRIN.           OPEN INPUT FIS.
           MOVE 1 TO AY3 K.
           MOVE 0 TO ZZ-KKDVLI1 A-BORC TTT-BORC TTT-BAKIYE  TTT-ALACAK
                SIRA O A-ESAS.
       Y-STAR.
           MOVE 0 TO YAPRAK  A-ESAS R .
           MOVE GUN1 TO GUN-B
           MOVE AY1  TO AY3 AY-B.
           MOVE BASLA-YIL TO YIL-B YIL-A 
           INITIALIZE TARIH-F.
           MOVE S-SIRA TO CARI-KOD
           START FIS KEY NOT LESS THAN CARI-KOD INVALID KEY
              DISPLAY SPACES LINE 23 ERASE EOS
               "      Fòû KAYDI BULUNAMADI.     "
                  LINE 22 POSITION 25 BLINK REVERSE
                     CLOSE FIS    ACCEPT CEV                  GO MENU.
       Y1.
           MOVE 0   TO A-BORC A-BAKIYE
           MOVE AY1 TO AY3       MOVE HESAP-KOD TO HESAP-NO .
      *    ACCEPT HESAP-KOD LINE 25 UPDATE REVERSE NO BEEP.
           MOVE CARI-KOD TO S-SIRA O-SIRA.
           PERFORM SICIL-OKU2   MOVE S-AD TO Z-ADI   MOVE S-SOY TO Z-SOY
           MOVE S-SIRA-NO TO Z-KOD          PERFORM BASLIK.
           DISPLAY S-AD LINE 18 POSITION 1  REVERSE
                  S-SOY LINE 18 POSITION 15 REVERSE
               CARI-KOD LINE 18 POSITION 30 REVERSE
           ADD 1 TO K1.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.    MOVE 0 TO K.
       Y-P6.
           MOVE 0 TO CIKIS-GUN CIKIS-AY CIKIS-YIL 
              CIKIS-YAPRAK BASKA-GUN BASKA-AY BASKA-YIL
                    Z-AY2 Z-YIL2 Z-GUN2.
           READ FIS NEXT AT END  GO FIS-SON.
           IF BASLA-YIL > YIL-B  GO Y-P6.
           IF YIL1 < YIL-B  GO Y-P6.
           ADD 1 TO K.
           IF S-SIRA-NO2 NOT = SPACES AND CARI-KOD > S-SIRA-NO2
              GO FIS-SON.
           MOVE GUN-B TO GUN-A.   MOVE AY-B TO AY-A.
           MOVE YIL-B TO YIL-A.
           IF TARIH-A > TARIH2    GO Y-P6.
       Y-DIZI.
           ADD 1 TO M.
           IF  CARI-KOD NOT = S-SIRA       MOVE 0 TO SIRA
               MOVE CARI-KOD TO O-SIRA     PERFORM SICIL-OKU2
               PERFORM Y-BITTI    PERFORM Y1   MOVE 0 TO T-BORC.
           ADD 1 TO MM.
           MOVE HESAP-KOD  TO  HESAP-NO3  HESAP-NO.
       Y-DIZI1.
      *    IF AY-B NOT = AY3  AND  TT-BORC NOT = 0
      *       MOVE A-BORC TO ZA-BORC   MOVE A-BAKIYE    TO ZA-BAKIYE
      *       MOVE 0 TO A-BORC A-BAKIYE   MOVE AYLAR(AY3) TO Z-AYAD
      *       WRITE DOKUM FROM TCIZ
      *    WRITE DOKUM FROM AY-TOPLAM
      *       MOVE TT-BAKIYE TO ZM-BAKIYE
      *       MOVE TT-BORC TO ZM-BORC
      *       MOVE 0 TO TT-BAKIYE TT-BORC
      *       WRITE DOKUM FROM A-GENEL
      *       WRITE DOKUM FROM TCIZ    ADD 3 TO SAY.
           MOVE AY-B TO AY3.           ADD 1 TO I.
           MOVE ACIKLA TO ACIK1
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       Y-SATIR.
           ADD 1 TO N                MOVE YAPRAK TO ZZ-YAPRAK1
           MOVE YIL-B   TO ZZ-YIL1 Z-YIL2
           MOVE GUN-B   TO ZZ-GUN1 Z-GUN2    MOVE AY-B   TO ZZ-AY1 
           MOVE AY-B    TO Z-AY2
           MOVE TUTAR  TO ZZ-KKDVLI1.     MOVE MMIKTAR TO ZZ-ALACAK.
           ADD  TUTAR   TO T-BORC   TT-BORC    TTT-BORC  A-BORC.    
           ADD  MMIKTAR TO T-ALACAK TT-ALACAK  TTT-ALACAK
           ADD 1 TO R.
           MOVE HESAP-KOD  TO HESAP-NO.   PERFORM K-HESAP THRU K-HESAP1.
           MOVE HESAP-ADI  TO Z-HESAP-ADI
           MOVE GARSON-KOD TO G-SIRA-NO
           PERFORM GARSON-OKU          MOVE G-AD TO Z-ACIKLAMA.
           WRITE DOKUM FROM SATIR1     ADD 1 TO SAY
           IF SAY > 59  WRITE DOKUM FROM TCIZ
                        MOVE TT-BAKIYE  TO ZM-BAKIYE
                        MOVE TT-BORC    TO ZM-BORC
                        MOVE TT-ALACAK  TO ZM-ALACAK   PERFORM B-TUR
                        WRITE DOKUM FROM A-GENEL
                        MOVE 0 TO TT-BAKIYE TT-BORC TT-ALACAK
                        WRITE DOKUM FROM BOS   WRITE DOKUM FROM BOS
                        WRITE DOKUM FROM BOS   WRITE DOKUM FROM BOS
                        PERFORM BASLIK         GO Y-P6.
           GO Y-P6.
       Y7.
           PERFORM Y-BITTI.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
       Y-BITTI.
           MOVE 0 TO SIRA.
           MOVE TT-BAKIYE TO ZM-BAKIYE   MOVE T-BORC  TO ZM-BORC
           MOVE TT-ALACAK  TO ZM-ALACAK
           MOVE A-BORC  TO ZA-BORC  MOVE A-BAKIYE    TO ZA-BAKIYE
           MOVE 0 TO A-BORC A-BAKIYE   MOVE AYLAR(AY3) TO Z-AYAD
      *    IF TT-BAKIYE > 0  MOVE "B" TO Z-BAKIYE-TUR1   ELSE
      *             MOVE "A" TO Z-BAKIYE-TUR1.
      *    IF TT-BAKIYE = 0  MOVE " " TO Z-BAKIYE-TUR1.
           IF MM > 0  WRITE DOKUM FROM BAS6   WRITE DOKUM FROM A-GENEL
                  ADD 2 TO SAY          PERFORM S-BAS2.
        
           IF SAY > 55 AND (S-BAS = "H" OR "h")
              COMPUTE SAY = 66 - SAY       PERFORM BOS SAY TIMES.
      *     ADD 2 TO SAY.
           MOVE 0 TO TT-BAKIYE TT-BORC TT-ALACAK.
           
       FIS-SON.
           IF SAY > 63 PERFORM BOS 10 TIMES.
           MOVE TT-BAKIYE TO ZM-BAKIYE
           MOVE TT-ALACAK TO ZM-ALACAK
           MOVE TT-BORC   TO ZM-BORC
      *    IF TT-BAKIYE > 0  MOVE "B" TO Z-BAKIYE-TUR1   ELSE
      *             MOVE "A" TO Z-BAKIYE-TUR1.
      *    IF TT-BAKIYE = 0  MOVE " " TO Z-BAKIYE-TUR1.
           MOVE 0 TO TT-BAKIYE TT-BORC TT-ALACAK
           WRITE DOKUM FROM BAS6      WRITE DOKUM FROM A-GENEL.
       GENE-TOPLAM.
      *    MOVE TTT-BAKIYE TO ZTTT-BAKIYE
           MOVE TTT-ALACAK TO ZTTT-ALACAK
           MOVE TTT-BORC   TO ZTTT-BORC.
      *    IF TTT-BAKIYE > 0  MOVE "B" TO Z-BAKIYE-TUR2   ELSE
      *             MOVE "A" TO Z-BAKIYE-TUR2.
      *    IF TTT-BAKIYE = 0  MOVE " " TO Z-BAKIYE-TUR2.
           WRITE DOKUM FROM CCIZ           WRITE DOKUM FROM T-GENEL.
           MOVE 0 TO T-BAKIYE TTT-BAKIYE TTT-BORC TTT-ALACAK.
           ADD 4 TO SAY.      CLOSE HES-NO FIS.
           COMPUTE SAY = 66 - SAY       PERFORM BOS SAY TIMES.
           DISPLAY SPACE LINE 23 ERASE EOS
               "  DôKöM BiTTi <ENTER> 'A DOKUNUN.  1  "
                 LINE 23 POSITION 20 REVERSE BLINK.
           CLOSE PRIN           MOVE 0 TO SW.
           GO K1.
       S-BAS2.
           IF S-BAS = "E" OR "e"
               COMPUTE SAY = 66 - SAY    PERFORM BOS SAY TIMES  else
                  PERFORM BOS 2 TIMES.

       B-TUR.
      *    IF TT-BAKIYE > 0  MOVE "B" TO Z-BAKIYE-TUR1   ELSE
      *             MOVE "A" TO Z-BAKIYE-TUR1.
      *    IF TT-BAKIYE = 0  MOVE " " TO Z-BAKIYE-TUR1.

       HESAP.
           OPEN INPUT HES-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY
                MOVE SPACES TO HESAP-ADI-A Z-HESAP-ADI2  GO HESAP1.
           MOVE HESAP-ADI TO Z-HESAP-ADI   Z-HESAP-ADI2.
       HESAP1.
           CLOSE HES-NO.

       BOS.
           WRITE DOKUM FROM BOS.           ADD 1 TO SAY.
       BASLIK.
           MOVE 0 TO  I.
           ADD 1 TO SAYFA MOVE SAYFA TO Z-SAYFA
           WRITE DOKUM FROM BAS1.           WRITE DOKUM FROM BAS2.
           WRITE DOKUM FROM BAS6.           WRITE DOKUM FROM BAS4.
           WRITE DOKUM FROM BAS6.
           IF S-BAS = "E" OR "e" MOVE 5 TO SAY else  add 5 TO SAY.
       BASLIK1.
           MOVE 0 TO  I.
           ADD 1 TO SAYFA MOVE SAYFA TO Z-SAYFA
           WRITE DOKUM FROM BAS1.           WRITE DOKUM FROM BAS2.
           WRITE DOKUM FROM BAS6.           WRITE DOKUM FROM BAS4.
           WRITE DOKUM FROM BAS6.
           MOVE 5 TO SAY.
       BASLIK2.
           MOVE 0 TO  I.
           ADD 1 TO SAYFA MOVE SAYFA TO Z-SAYFA
           WRITE DOKUM FROM BAS1-2          WRITE DOKUM FROM BAS2.
           WRITE DOKUM FROM BAS6.           WRITE DOKUM FROM BAS4.
           WRITE DOKUM FROM BAS6.
           MOVE 5 TO SAY.

       SICIL-OKU.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY   
               INITIALIZE S-AD S-SOY.
           CLOSE SICIL.

       SICIL-OKU2.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY O-SIRA INVALID KEY   
               INITIALIZE S-AD S-SOY.
           CLOSE SICIL.

       MESAP-LISTE.
           INITIALIZE J ESEC.
           DISPLAY " " LINE 24 ERASE EOS.
           MOVE 2 TO SAT.           MOVE 1 TO K.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY " AnaKod   Malzeme Adç         Fiyat(YTL)"
                  LINE 2 POSITION 39 REVERSE CONTROL CONTROL-VALUE.
           OPEN INPUT FIS.
           IF HA = "35"
              DISPLAY "    Malzeme Yok. Malzeme Tançtçmç Yapçnçz. "
                    LINE 25 POSITION 10 REVERSE BLINK
               ACCEPT HA LINE 25 POSITION 78 UPDATE REVERSE
                 MOVE 2 TO SATI   MOVE 0 TO SW YO   GO P4.
           MOVE HESAP-ADI1 TO HESAP-ADI
              MOVE 4 TO N1   MOVE 1 TO N  MOVE 2 TO SAT  MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
           START FIS KEY NOT LESS THAN TARIH-F INVALID KEY
                CLOSE FIS       PERFORM HATA-S  MOVE 0 TO SW  GO P4.
           MOVE 0 TO SW YO.
       M-OKU2.
           READ FIS NEXT AT END MOVE 0 TO J MOVE 2 TO SAT CLOSE FIS
             GO MON2.
           IF HESAP-ADI = HESAP-ADIZ  GO M-OKU2.
           MOVE HESAP-ADI TO HESAP-ADIZ.
           ADD 1 TO J.
           IF J > 1000  CLOSE FIS   MOVE 0 TO J  MOVE 2 TO SAT  GO MON2.
           MOVE HESAP-KOD     TO HESS-NO(J)
      *    MOVE Y-HESAP-NO    TO YH-NO(J)
           MOVE HESAP-ADI     TO DIZ-ADI(J).
           DIVIDE MMIKTAR  BY 1000 GIVING BIR-FIYAT(J).
           GO M-OKU2.
       MON2.
           ADD 1 TO SAT J.
           IF HESS-NO(J) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥                                         "
                LINE SAT POSITION 39 LOW
                    HESS-NO(J) LINE SAT POSITION 40 LOW
                    DIZ-ADI(J) LINE SAT POSITION 49 LOW 
                  BIR-FIYAT(J) LINE SAT POSITION 71 LOW.
       MIRA1.
           IF SAT > 23
              DISPLAY "Yîn Tuü Kullan.,     <Enter>_Seá          "
                LINE 25 POSITION 39 REVERSE   MOVE 3 TO SAT    GO MAK.

           IF HESS-NO(J) = 0               ADD 1 TO SAT
              DISPLAY "≥                                        "
                LINE SAT POSITION 39 low   ADD 1 TO SAT
              DISPLAY "Yîn Tuü.Kullan,     <Enter> Seá          "
                LINE SAT POSITION 39 REVERSE   MOVE 3 TO SAT   GO MAK.
           GO MON2.
       MAK.
           MOVE J TO S-SON.   ADD 1 TO S-SON.
           SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO N J.              MOVE 22 TO SONA SONZ.
           COMPUTE SON-1  = SONA - 1.           
           COMPUTE SONZ-1 = SONZ - 1.  MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.  MOVE 0 TO N1.
       M3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE N1 = N + 2.
       M12.
      *    DISPLAY J  LINE 15 POSITION 1 LOW.
      *    DISPLAY SW LINE 17 POSITION 1 LOW.
           MOVE 0 TO SW YO
           ACCEPT DIZ-ADI(J) LINE N1 POSITION 49 UPDATE  REVERSE
              BLINK NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
              DISPLAY DIZ-ADI(J) LINE N1 POSITION 49 LOW  GO MAAA2.
           MOVE 2 TO SATI.           PERFORM K1
           IF PP = 1  MOVE HESS-NO(J) TO HESAP-NO11
              MOVE DIZ-ADI(J) TO HESAP-ADI1
              DISPLAY HESAP-ADI1 LINE 14 POSITION 47    GO P3.
           MOVE 0 TO SW YO
           GO P3.

       MAAA2.

      * 52(14) Yukarç, 53(22) Aüaßç

           IF AAAA = 1 AND SW = 27   MOVE 2 TO SATI
              MOVE 0 TO SW  GO P4.
           IF SW = 27  MOVE 2 TO SATI MOVE 0 TO SW YO    GO P4.
           IF SW = 22 OR 53 AND HESS-NO(J) = SPACES GO M3.
           IF SW = 13 AND HESS-NO(J) = SPACES   MOVE 2 TO SATI
              MOVE 0 TO SW YO  GO P4.
           IF SW =15 OR 67  GO MYUK-PEC2.
           IF SW = 23  GO MAS-PEC2.

           IF SW = 14 OR 52 AND N1 = 3 AND J NOT = 1   MOVE 2 TO SAT
              SUBTRACT 1 FROM J GIVING T  MOVE T TO J
              PERFORM MYUK 22 TIMES       MOVE T TO J  GO M3.

           IF SW = 14 OR 52  GO MYUKARI2.
           IF SW = 22 OR 53 AND N1 = 24  MOVE 2 TO SAT
              SUBTRACT 21 FROM J   PERFORM MON2 22 TIMES    GO M3.
           IF SW = 22 OR 53  GO MASAGI2.

           IF SW = 13 MOVE 2 TO SATI
              MOVE HESS-NO(J) TO HESAP-NO2 HESAP-NO
              DISPLAY HESAP-NO2 LINE K1 POSITION 1  LOW
                      HESAP-ADI LINE K1 POSITION 8 LOW     GO P4.
           GO M12.
 **************
       MYUK-PEC2.
           IF J < 23  MOVE 2 TO SAT N  MOVE 1 TO T J
              PERFORM MYUK 22 TIMES    MOVE T TO J  MOVE 1 TO N  GO M3.
           MOVE 2 TO SAT N  SUBTRACT 22 FROM J GIVING T    MOVE T TO J
           PERFORM MYUK 22 TIMES     MOVE T TO J   MOVE 1 TO N   GO M3.

       MAS-PEC2.
           MOVE 2 TO SAT.   MOVE J TO T    MOVE S-SON TO J 
           PERFORM MYUK 22 TIMES ADD 22 TO T MOVE 0 TO SW YO MOVE T TO J
           GO M3.

       MASAGI2.
           IF N > SON-1   MOVE SONA TO N   ELSE     ADD 1 TO N J.
           GO M3.
       MYUKARI2.
           IF N < 2    MOVE 1 TO N   ELSE     SUBTRACT 1 FROM N J.
           GO M3.
       MYUKARI.
           MOVE J TO J2.        ADD 22 TO J2
           IF HESS-NO(J2) = SPACES GO M12.
       MYUK.
           ADD 1 TO SAT.
           IF HESS-NO(J) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥        " LINE SAT POSITION 39 LOW
                    HESS-NO(J) LINE SAT POSITION 40 LOW
                      YH-NO(J) LINE SAT POSITION 45 
                    DIZ-ADI(J) LINE SAT POSITION 48 LOW
                  BIR-FIYAT(J) LINE SAT POSITION 71 LOW.
           ADD 1 TO J.      MOVE J TO S-SON.

       DOS-KONT.
           IF HA = "35"      DISPLAY SPACES LINE 23 ERASE EOS
                " MAKBUZ KAYDI BULUNAMADI ...  ENTER a Dokunun... " 
                  LINE 23 POSITION 15 REVERSE   CLOSE FIS
                     ACCEPT CEV LINE 24 POSITION 75     GO EK-DOK.
           IF HA = "9("      DISPLAY   SPACES LINE 23 ERASE EOS
              " DATA DOSYASI BOZUK, BAKIM YAPILMALI." 
                  LINE 23 POSITION 15 REVERSE
              ACCEPT CEV LINE 25 POSITION 78  CLOSE FIS   GO MENU.
       HATA.
           DISPLAY SPACE LINE 23 ERASE EOS.
           IF HA = "9(" DISPLAY "YAPISAL BOZUKLUK VAR"
              LINE 24 POSITION 10 REVERSE.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
              LINE 24 POSITION 10 REVERSE. 
           IF HA = "24" DISPLAY "DòSK FULL" LINE 24 POSITION 18 REVERSE.
       HATA-S.
           PERFORM HATA.
           IF HA = "23" DISPLAY "BiLGi KAYDI BULUNAMADI" 
              LINE 24 POSITION 5 REVERSE BLINK.
           DISPLAY "   BiLGi GiRiNiZ" LINE 24 POSITION 50 REVERSE.
           ACCEPT CEV LINE 24 POSITION 75.
           CLOSE FIS GO K1.
       HATA-S1.
           PERFORM HATA.
           IF HA = "23" DISPLAY " BiLGi KAYDI BULUNAMADI "
                LINE 24 POSITION 5 REVERSE BLINK.
           DISPLAY "   BiLGi GiRiNiZ" LINE 24 POSITION 50 REVERSE.
           ACCEPT CEV LINE 24 POSITION 75.
           CLOSE FIS GO K1.
       MENU.
           EXIT PROGRAM.