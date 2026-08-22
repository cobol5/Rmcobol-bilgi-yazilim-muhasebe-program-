      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.            SICIL-K.
       AUTHOR.             HASAN TURAN.
       INSTALLATION.        15/11/1992.
       DATE-WRITTEN.        16/11/1992.
       SECURITY.          HIZMETE OZEL.
       ENVIRONMENT  DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.     UNISYS.
       OBJECT-COMPUTER.     UNISYS.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       COPY "SICIL1.CBL".
       COPY "BILGI1.CBL".
       COPY "BASLIK1.CBL".
           SELECT H-AKTAR ASSIGN TO RANDOM "CARI.txt"
                  ORGANIZATION LINE SEQUENTIAL
                  FILE STATUS HA.
           COPY "CARI1.CBL".
           COPY "SOZLES1.CBL".
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-SOZLE.CBL".
       COPY "FD-CARI.CBL".
       COPY "FD-BASLIK.CBL".
       FD H-AKTAR LABEL RECORD STANDARD DATA RECORD END-KAY.
       1 END-KAY.
         2 ANA1        PIC X(17).
         2 HES-AD      PIC X(54).
         2 BIRIM       PIC X(8).
         2 AKALAN       PIC X(100).
         2 ASINIF       PIC X(3).
       WORKING-STORAGE SECTION.
       1 CARI-DAT.
          2              PIC XXXX VALUE "CARI".
          2 T-YIL4       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".
       1 S7.
         2 SEC          PIC X      OCCURS 9   TIMES.
       1 ADI-K.
         2 KARSILAS     PIC X      OCCURS 15  TIMES.
       1 ZSEC.
         2 DEG1         PIC ZZZZ   OCCURS 900 TIMES.
       1 ASAYI.
         2 SAYI1        PIC X(14)  OCCURS 1200 TIMES.
       1 DIZ-AD-SOY. 
         2 DIZ-TEL       PIC X(15) OCCURS 1200 TIMES.
         2 DIZ-AD        PIC X(45) OCCURS 1200 TIMES.
         2 DIZ-SOY       PIC X(12) OCCURS 1200 TIMES.
         2 D-CINS        PIC 9     OCCURS 1200 TIMES.
         2 TEV-GUN       PIC ZZ    OCCURS 1200 TIMES.
         2 TEV-AY        PIC ZZ    OCCURS 1200 TIMES.
         2 TEV-YIL       PIC ZZZZ  OCCURS 1200 TIMES.
         2 DDOGUM-GUN    PIC ZZ    OCCURS 1200 TIMES.
         2 DDOGUM-AY     PIC ZZ    OCCURS 1200 TIMES.
         2 DDOGUM-YIL    PIC ZZZZ  OCCURS 1200 TIMES.
       77 CEV         PIC XX.
       77 K           PIC 9999.
       77 GEL         PIC 9999.
       77 K1          PIC 9999.
       77 J           PIC 9999.
       77 S           PIC 9999.
       77 J2          PIC 9999.
       77 JJJ         PIC 9999.
       77 AL          PIC X.
       77 SON         PIC 99.
       77 SON-1       PIC 99.
       77 DON         PIC 99.
       77 DON-1       PIC 99.
       77 SONZ        PIC 99.
       77 SONZ-1      PIC 99.
       77 DONZ        PIC 99.
       77 DONZ-1      PIC 99.
       77 Z-SINIF     PIC Z.
       77 SAT         PIC 999.
       77 NEY         PIC 99.
       77 Y-MEDENI    PIC X(7).
       1 ADI.
         2 AAA               PIC X OCCURS 53 TIMES.
       1 SAY.
         2 P                 PIC X OCCURS 13 TIMES.
       77 S-SIRA-NO1         PIC X(13).
       77 Z-SIRA-NO          PIC X(13).
       77 YO                 PIC 99.
       77 HA                 PIC XX.
       77 SW                 PIC 99. 
       77 SECIM              PIC 9.
       77 SECIM1             PIC 9(2).
       77 Z-INDIRIM          PIC ZZZ.ZZ.
       77 Z-BORCU            PIC ZZZZ,ZZZ,ZZZ.ZZ.
       77 Z-TEMINAT-MIK      PIC ZZZZ,ZZZ,ZZZ.ZZ.
       77 CEVAP              PIC X.
       77 CIZ                PIC X(80) VALUE ALL "ƒ".
       77 DAY-1              PIC 99/999.
       77 TIME-1             PIC XXBXXBXX.
       77 KOL1               PIC 99.
       77 KOL2               PIC 99.
       77 KOL3               PIC 99.
       77 A                  PIC 99.
       COPY "RENK.CBL".
       77 DATE-1             PIC X(6).
       1 TARIH REDEFINES DATE-1.
          2 T1-YIL                PIC 9(2).
          2 T-AY                  PIC 9(2).
          2 T-GUN                 PIC 9(2).
       1 T-YIL.
         2 TX-YIL1                PIC 9(2).
         2 TX-YIL2                PIC 9(2).

       77 TT-GUN             PIC 99.
       77 TT-YIL             PIC 9999.
       77 Z-YENI-GUN         PIC ZZ.
       77 Z-YENI-AY          PIC ZZ.
       77 Z-YENI-YIL         PIC ZZZZ.
       77 Z-DOGUM-GUN        PIC ZZ.
       77 Z-DOGUM-AY         PIC ZZ.
       77 Z-DOGUM-YIL        PIC ZZZZ.
       77 Z-VAKIF-UYE-NO     PIC X(11).
       77 TT-AY              PIC 99.
       77 TOP-AY             PIC 9999.
       77 O-SIRA2            PIC X(13).
       77 O-SIRA3            PIC X(13).
       77 DERE               PIC 99.
       77 KADE               PIC 9.
       77 ZT-YIL             PIC ZZZZ.
       77 ZT-AY              PIC ZZ.
       77 Z-BANKA-NO         PIC X(14).
       LINKAGE SECTION.
       77 DEMO  PIC 99.
       PROCEDURE DIVISION USING DEMO.
       DECLARATIVES.
       BAS1 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON SICIL CARI BILGI
               BASLIK.
       BAS2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.

       BASLA.
           ACCEPT DATE-1 FROM DATE.
           MOVE T-AY   TO ZT-AY.          MOVE 20     TO TX-YIL1.
           MOVE T1-YIL TO TX-YIL2.        MOVE T-YIL  TO ZT-YIL T-YIL4.
           MOVE 1      TO KOL1    
           MOVE 30     TO KOL2.           MOVE 20     TO KOL3.
           INITIALIZE S-SIRA-NO1 SW J.

           OPEN INPUT SICIL.

      * Aüaßç satçrç Ersinden sonra sil.

           IF HA = "39"  OPEN OUTPUT SICIL CLOSE SICIL OPEN INPUT SICIL.
           IF HA NOT = "00" PERFORM HATA.
           IF HA = "35"   DISPLAY SPACES LINE 24 ERASE EOS
            "SICIL òSòMLò DATA DOSYASI HENöZ YOK ! BòLGò GòRòûò YAPINIZ"
                  LINE 24 POSITION 20 REVERSE
              CLOSE SICIL  OPEN OUTPUT SICIL
              CLOSE SICIL  OPEN I-O    SICIL   CLOSE SICIL  GO SET-ET.
           PERFORM SIRA-NO2  THRU SON2A.
           CLOSE SICIL.   
       SET-ET.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE "WHITE" TO BACKGROUND-COLOR.
       S.
           OPEN INPUT BILGI.
           IF HA = "35"   GO S1.
       OKU.
           READ BILGI NEXT AT END GO S1.
           GO OKU.
       S1.
           CLOSE BILGI.

       BASLIK.
           OPEN INPUT BASLIK.
           IF HA = "35"  GO REN.
           READ BASLIK NEXT AT END GO REN.
           CLOSE BASLIK.

       O-SICIL.
      *    OPEN INPUT SICIL.
      *    START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY GO O-S.
      *O-SICIL1.
      *    READ SICIL NEXT AT END  GO O-S.
      *    GO O-SICIL1.
      *O-S.
      *    CLOSE SICIL.

       REN.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY "  Cari Hesap Kod : "
                LINE 4 POSITION KOL1 LOW CONTROL CONTROL-VALUE
            " Cari(Firma) Adç :             " LINE 5  POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "Soyad(Firma Adç) :             " LINE 6  POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "   Ticaret önvan :             " LINE 7  POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "        Cari TÅr :             " LINE 8  POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "VergiDaire/HesNo :             " LINE 9  POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "         Adres 1 :             " LINE 10 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "         Adres 2 :             " LINE 11 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "      Telefonlar :             " LINE 12 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "    Cep Telefonu :             " LINE 13 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "     òü Telefonu :             " LINE 14 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "                 :             " LINE 15 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "    Doßum Tarihi :             " LINE 16 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "   Kredi Kart No :             " LINE 17 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "         Mesleßi :             " LINE 18 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "          e-mail :             " LINE 19 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            " òndirim YÅzdesi :             " LINE 20 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
            "             Not :             " LINE 21 POSITION KOL1 LOW
              CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           IF DEMO = 1 
              DISPLAY " KISITLI-DEMO PROGRAM " LINE 4 POSITION 46 LOW.
           DISPLAY
             "
      -"      Cari Hesap Kart " LINE 1 POSITION 1 REVERSE
             CONTROL CONTROL-VALUE
             BASLIK3 LINE 1 POSITION 2 REVERSE CONTROL CONTROL-VALUE.
           MOVE 0 TO NEY SW.
       S3.
      *    PERFORM SAYFA.
           IF SW = 27 GO CIKIS2.
      *    IF SW = 5 MOVE 4 TO NEY GO SIRA-NO.
      *    IF SW = 5 MOVE S-SIRA-NO1 TO S-SIRA-NO MOVE 3 TO NEY
      *       GO SIRA-NO.
           IF SW = 5  GO SILME.
      *     IF SW = 15 GO AKTAR.
           IF SW = 53 MOVE 0 TO SW GO S5.
           IF SW = 52 MOVE 0 TO SW GO CIKIS2.
           IF SW = 27 MOVE 0 TO SW GO S4.
       S4.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
            "F6_SoyadListe, F7_       Liste, F8_DoßumListe, F9_òsimListe  
      -", F10_KodListe "
               LINE 24 POSITION 1 low CONTROL CONTROL-VALUE
           "<Page Down> Sonraki Kayçt, <Page Up> ônceki Kayçt, <F5>Silme 
      -"                     "
                LINE 25 POSITION 1 LOW CONTROL CONTROL-VALUE.
      *   IF SW = 15  MOVE 0 TO SW    GO AKTA.
           IF SW = 68  ADD 1 TO S      PERFORM SAYFA
              MOVE SAYI1(S) TO S-SIRA-NO1 S-SIRA-NO.
           IF SW = 67   SUBTRACT 1 FROM S   PERFORM SAYFA
              MOVE SAYI1(S) TO S-SIRA-NO1 S-SIRA-NO.
           IF SW = 6 OR 7 OR 8 OR 9 OR 10  MOVE 0 TO NEY   GO SIRA-NO.
           IF SW = 9   MOVE 4 TO NEY      GO SIRA-NO.
           INITIALIZE SW SICIL-KAYIT.
           ACCEPT S-SIRA-NO1 LINE 4 POSITION KOL3 LOW UPDATE
                  PROMPT NO BEEP TAB ON EXCEPTION SW    GO S3.
       S5.
           MOVE 1 TO K.     MOVE S-SIRA-NO1 to ADI.
           PERFORM BUYUK 13 TIMES.
           MOVE ADI TO S-SIRA-NO1 S-SIRA-NO.
           DISPLAY S-SIRA-NO1 LINE 4 POSITION KOL3 REVERSE
                 CONTROL CONTROL-VALUE.

           IF DEMO = 0 GO SICIL-OKU.
           IF DEMO = 1 AND ( S-SIRA-NO1 =  "1            " 
              OR    "2            " OR "3            " )
              NEXT SENTENCE  ELSE  GO S4.
       SICIL-OKU.
           IF S-SIRA-NO1 = SPACES  GO S6.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.    MOVE 0 TO K J.

           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY
                PERFORM SIL  CLOSE SICIL   MOVE 0 TO SW    GO S6.
           CLOSE SICIL.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE S-SIRA-NO TO O-SIRA3 Z-SIRA-NO
           DISPLAY S-AD LINE 5 POSITION KOL3 LOW
                  S-SOY LINE 6 POSITION KOL3 LOW.
           PERFORM D1.
       S6.
           DISPLAY S-SIRA-NO LINE 3 POSITION 61 CONTROL CONTROL-VALUE.
           IF SW = 53  MOVE 0 TO SW   GO S7.
           IF SW = 52  MOVE 0 TO SW   GO S4.
           IF SW = 27  MOVE 0 TO SW   GO S4.
           IF SW = 6   MOVE 4 TO NEY  GO KOD-DEGIS.
           IF SW = 9   MOVE 4 TO NEY  GO SIRA-NO.
      *    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY
            "                                                           
      -"                      " LINE 24 POSITION 1 CONTROL CONTROL-VALUE
             " <F9> Alfabetik òsim Liste, <F6> CariKod Deßiü
      -"               " LINE 25 POSITION 1 LOW CONTROL CONTROL-VALUE
           ACCEPT S-AD LINE 5 POSITION KOL3 LOW PROMPT UPDATE
                       NO BEEP ON EXCEPTION SW  GO S6.
       S7.
           MOVE 1 TO K.   MOVE S-AD TO ADI.   PERFORM BUYUK 50 TIMES.
           MOVE ADI TO S-AD.   DISPLAY S-AD LINE 5 POSITION KOL3 LOW.

           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO YET.
           IF SW = 52  MOVE 0 TO SW  GO S6.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY " " LINE 24 ERASE EOS
            " <F5> Alfabetik òületici Liste " LINE 25 POSITION 1 REVERSE
           ACCEPT S-SOY LINE 6 POSITION KOL3 LOW PROMPT UPDATE NO BEEP
             ON  EXCEPTION SW  DISPLAY SPACES SIZE 79 LINE 24   GO S7.
       OK.
           IF S-SIRA-NO1 NOT = SPACES  GO YET.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-ADSOY INVALID KEY
      *          MOVE O-SIRA2 TO S-SIRA-NO
              CLOSE SICIL  GO S4.
           MOVE S-SIRA-NO TO S-SIRA-NO1.
           DISPLAY S-SIRA-NO LINE 4 POSITION KOL3 LOW.
      *     MOVE S-SIRA-NO TO O-SIRA3
           PERFORM D1.
           CLOSE SICIL.
       YET.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 1.
           IF SW = 52  MOVE 0 TO SW  GO S6.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY
            "
      -"             " LINE 24 POSITION 1  CONTROL CONTROL-VALUE
             "                                                  "
                LINE 25 POSITION 1 LOW.
           ACCEPT TIC-UNVAN LINE 7 POSITION KOL3 LOW PROMPT UPDATE NO
            BEEP ON EXCEPTION SW DISPLAY SPACES SIZE 79 LINE 24  GO YET.
       1.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 2.
           IF SW = 52  MOVE 0 TO SW  GO S7.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY 
      *     " KulÅpler iáin yazçlmaz !!!...  " LINE 24 POSITION 18 low
      *      " <F1> Kayçt  " LINE 25 POSITION 1 REVERSE
      *    ACCEPT BABA-ADI LINE 8 POSITION KOL3 LOW PROMPT UPDATE NO
      *           BEEP ON EXCEPTION SW DISPLAY SPACES SIZE 79 LINE 24
             " <M> MÅüteri, <S> Satçcç, <B> Banka                 "
                LINE 25 POSITION 1 LOW.
           ACCEPT C-CINSI LINE 8 POSITION KOL3 LOW PROMPT UPDATE NO
                  BEEP ON EXCEPTION SW           GO 1.
           IF C-CINSI = SPACES  MOVE 1 TO C-CINSI.
      *    MOVE MAAS-SEKLI TO ADI.
      *    PERFORM BUYUK.
           DISPLAY C-CINSI LINE 8 POSITION KOL3 LOW.
      *    MOVE ADI TO MAAS-SEKLI.
      *    IF SW = 2 PERFORM SIL MOVE 0 TO SW GO S3.
       2.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 3.
           IF SW = 52  MOVE 0 TO SW  GO 1.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY " <F1> Kayçt                                       "
                LINE 25 POSITION 1
           ACCEPT VER-DAI LINE 9 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 2.

      *-   ACCEPT DOGUM-YER LINE 9 POSITION KOL3 LOW PROMPT UPDATE NO
      *       BEEP ON EXCEPTION SW DISPLAY SPACES SIZE 79 LINE 24 GO 2.
       3.
      *    DISPLAY " " LINE 24 ERASE EOS
      *       "  Adres 1 Yazçnçz !.. "  LINE 24 POSITION 22 REVERSE.
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 4.
           IF SW = 52 MOVE 0 TO SW GO 1.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 
           ACCEPT ADRES1 LINE 10 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 3.
       4.
      *     IF DEMO = 1 AND S-SIRA-NO1 = 1 OR 2 OR 3 NEXT SENTENCE
      *                 ELSE  GO S4.
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 5.
           IF SW = 52 MOVE 0 TO SW GO 3.
           IF SW = 27 MOVE 0 TO SW GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 
           ACCEPT ADRES2 LINE 11 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 4.
       5.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 LOW
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 6.
           IF SW = 52 MOVE 0 TO SW GO 4.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT TEL LINE 12 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 5.
       6.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 LOW
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 7.
           IF SW = 52 MOVE 0 TO SW GO 5.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT C-TEL LINE 13 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 6.
       7.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 LOW
           IF SW = 1  MOVE 0 TO SW GO KAYIT.
           IF SW = 53 MOVE 0 TO SW GO 8.
           IF SW = 52 MOVE 0 TO SW GO 6.
           IF SW = 27 MOVE 0 TO SW GO S4.
           ACCEPT I-TEL LINE 14 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 7.
       8.
      *    IF SW = 1 MOVE 0 TO SW GO KAYIT.
      *    IF SW = 53 MOVE 0 TO SW GO 9.
      *    IF SW = 52 MOVE 0 TO SW GO 7.
      *    IF SW = 27 MOVE 0 TO SW GO S4.
      *    DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
      *    ACCEPT EV-GUN LINE 15 POSITION KOL3 LOW
      *           PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 8.
      *9.
      *    IF SW = 1 MOVE 0 TO SW GO KAYIT.
      *    IF SW = 53 MOVE 0 TO SW GO 10.
      *    IF SW = 52 MOVE 0 TO SW GO 8.
      *    IF SW = 27 MOVE 0 TO SW GO S4.
      *    DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
      *    ACCEPT EV-AY LINE 15 POSITION 23 LOW
      *           PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 9.
      *10.
      *    DISPLAY " " LINE 24 ERASE EOS.
      *    IF SW = 1   MOVE 0 TO SW  GO KAYIT.
      *    IF SW = 53  MOVE 0 TO SW  GO 11.
      *    IF SW = 52  MOVE 0 TO SW  GO 9.
      *    IF SW = 27  MOVE 0 TO SW  GO S4.
      *    DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 .
      *    ACCEPT EV-YIL LINE 15 POSITION 26 LOW
      *           PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 10.
       11.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 12.
           IF SW = 52  MOVE 0 TO SW  GO 7.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
           ACCEPT DOGUM-GUN LINE 16 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 11.
       12.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 13.
           IF SW = 52  MOVE 0 TO SW  GO 11.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
           ACCEPT DOGUM-AY LINE 16 POSITION 23 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 12.
       13.
           DISPLAY " " LINE 24 ERASE EOS.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 14.
           IF SW = 52  MOVE 0 TO SW  GO 12.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
           ACCEPT DOGUM-YIL LINE 16 POSITION 26 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 13.
       14.
      *    DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 
      *    IF SW = 1   MOVE 0 TO SW  GO KAYIT.
     **    IF SW = 53  MOVE 0 TO SW  GO 15.
      *    IF SW = 52  MOVE 0 TO SW  GO 13.
      *    IF SW = 27  MOVE 0 TO SW  GO S4.
      *    ACCEPT TEMINAT-MIK LINE 14 POSITION KOL3 LOW
      *           PROMPT UPDATE NO BEEP CONVERT ON EXCEPTION SW  GO 12.
       15.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1 
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 16.
           IF SW = 52  MOVE 0 TO SW  GO 13.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           ACCEPT BANKA-HES-NO LINE 17 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW GO 15.
       16.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 17.
           IF SW = 52  MOVE 0 TO SW  GO 15.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
           ACCEPT MESLEK LINE 18 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 16.
       17.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 18.
           IF SW = 52  MOVE 0 TO SW  GO 16.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY " <F1> Kayçt                                       "
                LINE 25 POSITION 1
           ACCEPT E-MAIL LINE 19 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 17.
       18.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 19.
           IF SW = 52  MOVE 0 TO SW  GO 17.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY " <F1> Kayçt                                       "
                LINE 25 POSITION 1
           ACCEPT INDIRIM LINE 20 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 18.
       19.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 20.
           IF SW = 52  MOVE 0 TO SW  GO 18.
           IF SW = 27  MOVE 0 TO SW  GO S4.
           DISPLAY " <F1> Kayçt                                       "
                LINE 25 POSITION 1
           ACCEPT NOTLAR LINE 21 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 19.
       20.
           DISPLAY "               " LINE 25 POSITION 1 
             "     Kayçt YAPILIYOR ...                            "
                 LINE 25 POSITION 15 BLINK.
      *    ACCEPT CEVAP LINE 25 POSITION 56 LOW
      *            PROMPT UPDATE ON EXCEPTION SW GO 11.
      *    DISPLAY " " LINE 24 ERASE EOS.
      *     IF CEVAP = "H" OR "h"   PERFORM SIL   MOVE 0 TO SW   GO S4.
       KAYIT.
           OPEN I-O SICIL.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           WRITE SICIL-KAYIT  INVALID KEY REWRITE SICIL-KAYIT.
           CLOSE SICIL.
      *     PERFORM O-SICIL THRU O-S.

       SIL.
           MOVE "BLACK" TO FOREGROUND-COLOR
           DISPLAY SPACES SIZE 12 LINE 3 POSITION KOL3
                "                  " LINE 6 POSITION KOL3
                    CONTROL CONTROL-VALUE
                "                  " LINE 2 POSITION KOL3
                "                  " LINE 3 POSITION KOL3
      *         "                  " LINE 4 POSITION KOL3
                "                           " LINE 7 POSITION KOL3
                "                           " LINE 8 POSITION KOL3
                "                           " LINE 9 POSITION KOL3
      *      "    Doßum Tarihi :   /  /     " LINE 10 POSITION KOL1 LOW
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

       KOD-DEGIS.
           DISPLAY SPACES  LINE 24 ERASE EOS
            " Cari Kod Deßiütirme òülemi iáin Yeni Kod(Olmayan) Yazçn. "
                       LINE 25 POSITION 16 reverse
           ACCEPT S-SIRA-NO1 LINE 4 POSITION KOL3 LOW UPDATE
                  PROMPT NO BEEP TAB ON EXCEPTION SW    GO S3.
           MOVE S-SIRA-NO1 TO S-SIRA-NO
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY  GO KOD-DEGIS2.
            DISPLAY "  Bu Kodda Kayçt Var. Baüka Yazçnçz. "
              LINE 23 POSITION 26 reverse
            DISPLAY "  Bu Kodda Kayçt Var. Baüka Yazçnçz. "
              LINE 24 POSITION 26 reverse  CLOSE SICIL   GO KOD-DEGIS.

       KOD-DEGIS2.
      *     MOVE O-SIRA3 TO S-SIRA-NO
           OPEN I-O SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY 
              DISPLAY "YOKKKKKKKKK SòLME" LINE 23  POSITION 36 reverse
              ACCEPT CEVAP LINE 25 POSITION 56 LOW.
           DELETE SICIL.
           CLOSE SICIL.

           OPEN I-O SICIL.
      *     READ SICIL RECORD KEY S-SIRA-NO INVALID KEY 
      *        DISPLAY "YOKKKKKKKKK " LINE 23 
      *        ACCEPT CEVAP LINE 25 POSITION 56 LOW.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           WRITE SICIL-KAYIT  INVALID KEY REWRITE SICIL-KAYIT.
           CLOSE SICIL.
           DISPLAY SPACES  LINE 24 ERASE EOS
           DISPLAY "   iülem TAMAM. Enter'a Basçn. "
                        LINE 24 POSITION 36 reverse
              ACCEPT CEVAP LINE 25 POSITION 56 LOW
      *     PERFORM O-SICIL THRU O-S.
           GO S3.
      *    go KAYIT.
       D1.
           MOVE TEMINAT-MIK TO Z-TEMINAT-MIK
           MOVE BORCU       TO Z-BORCU.
           MOVE S-SIRA-NO   TO Z-SIRA-NO.
           MOVE INDIRIM     TO Z-INDIRIM.
           DISPLAY S-AD      LINE 5  POSITION KOL3 LOW
                   S-SOY     LINE 6  POSITION KOL3 LOW
                TIC-UNVAN    LINE 7  POSITION KOL3 LOW 
                C-CINSI      LINE 8  POSITION KOL3 LOW
                VER-DAI      LINE 9  POSITION KOL3 LOW
                ADRES1       LINE 10 POSITION KOL3 LOW
                ADRES2       LINE 11 POSITION KOL3 LOW
                TEL          LINE 12 POSITION KOL3 LOW
                C-TEL        LINE 13 POSITION KOL3 LOW
                I-TEL        LINE 14 POSITION KOL3 LOW
      *         DOGUM-YER    LINE 9  POSITION KOL3 LOW
                EV-GUN       LINE 15 POSITION KOL3 LOW
                "."          LINE 15 POSITION 22   LOW
                EV-AY        LINE 15 POSITION 23   LOW
                "."          LINE 15 POSITION 25   LOW
                EV-YIL       LINE 15 POSITION 26   LOW
                DOGUM-GUN    LINE 16 POSITION KOL3 LOW
                "."          LINE 16 POSITION 22   LOW
                DOGUM-AY     LINE 16 POSITION 23   LOW
                "."          LINE 16 POSITION 25   LOW
                DOGUM-YIL    LINE 16 POSITION 26   LOW
                BANKA-HES-NO LINE 17 POSITION KOL3 LOW
                      MESLEK LINE 18 POSITION KOL3 LOW
                      E-MAIL LINE 19 POSITION KOL3 LOW
                   Z-INDIRIM LINE 20 POSITION KOL3 LOW
                      NOTLAR LINE 21 POSITION KOL3 LOW.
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
           ACCEPT S-SIRA-NO1 LINE 4 POSITION KOL3 LOW PROMPT UPDATE
                  NO BEEP ON EXCEPTION SW GO S4.
           DISPLAY 
             "                                                  "
                    LINE 24 POSITION 17.
           IF S-SIRA-NO1 = SPACES  GO SL2.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.

           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY
             DISPLAY
               "        Bu Sçrada Bilgi Yok ...!            "
                 LINE 25 POSITION 17 BLINK LOW CLOSE SICIL 
             ACCEPT CEVAP LINE 25 POSITION 65 GO SILME.
           DISPLAY S-AD LINE 5 POSITION KOL3 LOW
                  S-SOY LINE 6 POSITION KOL3 LOW.
           PERFORM D1 GO SL4.
       SL2.
      *    DISPLAY SPACES  LINE 24 ERASE EOS
      *        " **   SiLiNECEK CARò AD GiRiNiZ   ** "
      *       LINE 24 POSITION 17 REVERSE LOW.
           ACCEPT S-AD LINE 6 POSITION KOL3 PROMPT NO BEEP ON
                  EXCEPTION SW DISPLAY SPACES SIZE 80 LINE 24  GO SL1.
       SL3.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-ADSOY INVALID KEY
            DISPLAY "                            " LINE 2 POSITION 27
              GO S3.
           DISPLAY S-SIRA-NO LINE 5 POSITION KOL3 LOW.
           PERFORM D1.
       SL4.
           close sicil.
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
           IF CEVAP = "E" OR "e"     GO DELET       ELSE
                   DISPLAY " KAYITLAR SiLiNMEDi ENTER'a DOKUNUN !..."
                     LINE 25 POSITION 15 BLINK LOW.
           CLOSE SICIL.
           ACCEPT CEVAP LINE 25 POSITION 60 NO BEEP.
           PERFORM SIL   MOVE 0 TO SW   GO SILME.

      *
      *  SIRA NO SIRALAMA
      *

       SIRA-NO.
      *    IF NEY = 4 AND S-AD = SPACES MOVE "A" TO S-AD.
      *    IF NEY = 5 AND S-SOY = SPACES MOVE "A" TO S-SOY.
           DISPLAY " " LINE 24 ERASE EOS.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY 
           " Cari Kod       Cari Adç                                     
      -"Telefon       " LINE 2 POSITION 7 REVERSE CONTROL CONTROL-VALUE.   
       SIRA-NO2.
           MOVE 2 TO SAT.
           INITIALIZE ASAYI DIZ-AD-SOY J GEL ASAYI S.
            MOVE  S-SIRA-NO1 TO S-SIRA-NO
           OPEN INPUT SICIL.
           IF SW = 10
            START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY GO HATA.
           IF SW = 9     MOVE 2 TO SAT  MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START SICIL KEY NOT LESS THAN S-AD INVALID KEY  GO HATA.
           IF SW = 8
              START SICIL KEY NOT LESS THAN DOGUM-TARIH INVALID KEY
              GO HATA.
           IF SW = 7
             START SICIL KEY NOT LESS THAN EV-TARIH INVALID KEY GO HATA.
           IF SW = 6
              START SICIL KEY NOT LESS THAN S-SOY INVALID KEY  GO HATA.
       S-OKU2.
           READ SICIL NEXT AT END  MOVE 1 TO J  CLOSE SICIL  GO SON2A.
      *     IF NEY = 4 MOVE S-AD TO ADI-K
      *    IF AAA(1) NOT = KARSILAS(1)  MOVE 1 TO J CLOSE SICIL GO SON2.
            IF S-SIRA-NO = SPACES GO S-OKU2.
            ADD 1 TO J.    MOVE S-SIRA-NO TO SAYI1(J).
            MOVE TEL TO DIZ-TEL(J).      MOVE S-AD    TO DIZ-AD(J).
            MOVE S-SOY     TO DIZ-SOY(J) MOVE C-CINSI TO D-CINS(J).
            MOVE EV-GUN    TO TEV-GUN(J) MOVE EV-AY   TO TEV-AY(J).
            MOVE EV-YIL    TO TEV-YIL(J).
            MOVE DOGUM-GUN TO DDOGUM-GUN(J).
            MOVE DOGUM-AY  TO DDOGUM-AY(J).
            MOVE DOGUM-YIL TO DDOGUM-YIL(J).
            GO S-OKU2.
       SON2A.

       SON2.
           ADD 1 TO SAT.
           IF SAYI1(J) = 0  DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY "≤           " LINE SAT POSITION 7 LOW
              SAYI1(J) LINE SAT POSITION 8  LOW CONTROL CONTROL-VALUE 
             DIZ-AD(J) LINE SAT POSITION 23 LOW CONTROL CONTROL-VALUE 
            DIZ-SOY(J) LINE SAT POSITION 58 LOW CONTROL CONTROL-VALUE 
      *           TEV-GUN(J) LINE SAT POSITION 43 LOW
      *              "."     LINE SAT POSITION 45 LOW
      *            TEV-AY(J) LINE SAT POSITION 46 LOW
      *              "."     LINE SAT POSITION 48 LOW
      *           TEV-YIL(J) LINE SAT POSITION 49 LOW
      *        DDOGUM-GUN(J) LINE SAT POSITION 54 LOW
      *              "."     LINE SAT POSITION 56 LOW
      *        DDOGUM-AY(J)  LINE SAT POSITION 57 LOW
      *              "."     LINE SAT POSITION 59 LOW
      *        DDOGUM-YIL(J) LINE SAT POSITION 60 LOW
             DIZ-TEL(J) LINE SAT POSITION 67 LOW CONTROL CONTROL-VALUE 

           ADD 1 TO J.
        SIRA1.
           IF SAT > 23     DISPLAY 
             " Yîn ve Page Tuülarçnç Kullançn. , <Enter> Seá     
      -"                "
                LINE 25 POSITION 7 REVERSE   MOVE 3 TO SAT    GO AK.
           IF SAYI1(J) = 0            ADD 1 TO SAT
             DISPLAY
              "≤                                                  
      -"           "
                 LINE SAT POSITION 10 LOW             ADD 1 TO SAT
            DISPLAY
             " Yîn ve Page Tuülarçnç Kullançn. , <Enter> Seáme   
      -"           "
               LINE SAT POSITION 10 REVERSE LOW   MOVE 3 TO SAT  GO AK.
           GO SON2.
        AK.
           SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J.               MOVE 22 TO SON SONZ.
           COMPUTE SON-1  = SON - 1.           
           COMPUTE SONZ-1 = SONZ - 1.   MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1.   MOVE 0 TO K1.
       Z3.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           COMPUTE K1 = K + 2.
      *    DISPLAY JJJ LINE 25 POSITION 2 LOW.
       122.
           MOVE 0 TO SW.
           ACCEPT SAYI1(J) LINE K1 POSITION 8 UPDATE  REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
               MOVE SAYI1(J) TO S-SIRA-NO
               DISPLAY SAYI1(J) LINE K1 POSITION 8 LOW
                   CONTROL CONTROL-VALUE       GO AAA2.
           PERFORM REN.    MOVE SAYI1(J) TO S-SIRA-NO.
           MOVE S-SIRA-NO TO S-SIRA-NO1 Z-SIRA-NO
           DISPLAY S-SIRA-NO1 LINE 4 POSITION KOL3 LOW 
           GO SICIL-OKU.
       AAA2.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27      PERFORM REN  MOVE 0 TO SW   GO S4.
           IF SW = 53 AND SAYI1(J) = spaces GO Z3.
           IF SW = 13 AND SAYI1(J) = SPACES PERFORM SAG-TARAF
              MOVE 0 TO SW   GO S4.
           IF SW = 67 GO YUK-PEC2.
           IF SW = 68 GO AS-PEC2.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 GO ASAGI2.
           IF SW = 13 PERFORM SAG-TARAF
              MOVE S-SIRA-NO TO S-SIRA-NO1 Z-SIRA-NO    GO SICIL-OKU.
       YUK-PEC2.
           IF JJJ < 23 GO Z3.
           IF JJJ > 22 AND JJJ < 45 MOVE 1 TO J MOVE 2 TO SAT
            MOVE 1 TO K PERFORM SON2 22 TIMES MOVE 1 TO J MOVE 22 TO JJJ 
              MOVE 1 TO K  MOVE 0 TO K1              GO Z3.
           IF JJJ > 43 AND JJJ < 67
              MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM SON2 22 TIMES      MOVE 23 TO J MOVE 1 TO K
              MOVE 44 TO JJJ MOVE 0 TO K1            GO Z3.
           IF JJJ > 64 AND JJJ < 89 MOVE 45 TO J MOVE 2 TO SAT
            MOVE 1 TO K PERFORM SON2 22 TIMES  
             MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 GO Z3.
           IF JJJ > 85 AND JJJ < 111 
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *     DISPLAY " PAGE UP 2"  LINE 25 POSITION 10 
            PERFORM SON2 22 TIMES  
      *     PERFORM SON2 UNTIL J = 89 OR SAYI1(J) = 0
            MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 GO Z3.
           IF JJJ > 106 AND JJJ < 133
             MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
             PERFORM SON2 22 TIMES
             MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1 
             GO Z3.
           IF JJJ > 127 AND JJJ < 155 
              MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K 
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
            MOVE 23 TO J MOVE 44 TO JJJ MOVE 1 TO K MOVE 0 TO K1  GO Z3.
           IF JJJ > 43 AND JJJ < 66  
            MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      PERFORM SON2 UNTIL J > 66 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 GO Z3.
           IF JJJ > 65 AND JJJ < 88  
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      PERFORM SON2 UNTIL J > 88 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1  GO Z3.
           IF JJJ > 87 AND JJJ < 110 
            MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      DISPLAY " pAGE dOWN 89"  LINE 25 POSITION 10 
      *     PERFORM SON2 UNTIL J > 110 OR SAYI1(J) = 0
            PERFORM SON2 22 TIMES  
            MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1 GO Z3.
           IF JJJ > 109 AND JJJ < 132 
            MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM SON2 22 TIMES  
            MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ  GO Z3.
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
            MOVE 177 TO J  MOVE 1 TO K  MOVE 198 TO JJJ  GO Z3.
           IF JJJ > 197 AND JJJ < 220 
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
      *     DISPLAY " pAGE dOWN 2" LINE 25 POSITION 10
            PERFORM SON2 UNTIL J > 220 OR SAYI1(J) = 0
            MOVE 199 TO J  MOVE 1 TO K  MOVE 220 TO JJJ   GO Z3.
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
           OPEN I-O SICIL.
      *    MOVE S-SIRA-NO1 TO S-SIRA-NO Y-CARI-NO.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY 
             DISPLAY SPACE SIZE 74 LINE 22 POSITION 4
               "  KAYIT BULUNUP, SiLiNEMEDi.  ENTER a Dokunun.  "       
                LINE 21 POSITION 15 LOW BLINK CLOSE SICIL GO CARI-SIL.
           DELETE SICIL.
           CLOSE SICIL.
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
           MOVE S-SIRA-NO1 TO Y-CARI-NO.
           START CARI KEY NOT LESS THAN CARI-NO INVALID KEY
                      CLOSE CARI GO HS25.
      *    ACCEPT Y-CARI-NO LINE 2 POSITION 1 UPDATE REVERSE.
      *    IF I-SAYAC = 0  CLOSE CARI GO HS25.
      *    IF I-SAYAC = 0 MOVE 1 TO I-SAYAC GO HS8.
       HS8.
           READ CARI NEXT AT END GO HS9.
           IF S-SIRA-NO1 NOT = Y-CARI-NO GO HS9.
      *    ACCEPT Y-CARI-NO LINE 3 POSITION 1 UPDATE REVERSE.
      *    DELETE CARI.
           DELETE CARI INVALID KEY
              DISPLAY SPACE SIZE 74 LINE 23 POSITION 4
                "  KAYIT BULUNUP, SiLiNEMEDi.  ENTER a Dokunun.  "
                       LINE 23 POSITION 15
                 ACCEPT CEV LINE 22 POSITION 75  GO HS25.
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
      *       CALL "D-PERS.COB" USING S-SIRA-NO1
      *       CANCEL "D-PERS.COB"
      *       MOVE 0 TO SW   PERFORM REN
      **     GO SICIL-OKU.
           IF SW = 10 GO CIKIS2.             
       SAYFA1.
      *    IF SW = 68  ADD 1 TO S-SIRA-NO1 
      *      MOVE S-SIRA-NO1 TO S-SIRA-NO 
      *       PERFORM SICIL-OKU1 THRU S-OKU.
      *    IF SW = 67  SUBTRACT 1 FROM S-SIRA-NO1 
      *       IF S-SIRA-NO1 = 0 MOVE 1 TO S-SIRA-NO1 END-IF
      *       MOVE S-SIRA-NO1 TO S-SIRA-NO 
      *       PERFORM SICIL-OKU1 THRU S-OKU.
       KAYIT2.
           IF SW = 1 GO 12.
           IF SW = 2 PERFORM SIL MOVE 0 TO SW GO S3.
           IF SW = 10 GO CIKIS2.             
      *    IF SW = 68  ADD 1 TO S-SIRA-NO1 
      *      MOVE S-SIRA-NO1 TO S-SIRA-NO 
      *       PERFORM SICIL-OKU1 THRU S-OKU.
      *    IF SW = 67  SUBTRACT 1 FROM S-SIRA-NO1 
      *       IF S-SIRA-NO1 = 0 MOVE 1 TO S-SIRA-NO1 END-IF
      *       MOVE S-SIRA-NO1 TO S-SIRA-NO 
      *       PERFORM SICIL-OKU1 THRU S-OKU.
       KAYIT1.
           DISPLAY " " LINE 25 ERASE EOS
            "<F1>_ KAYIT, <F2>_ Vazgeáme " LINE 25 POSITION 1 LOW.
      *     IF SW = 1 GO 13.
           IF SW = 2 PERFORM SIL  MOVE 0 TO SW
               GO S3.
      *    IF SW = 10 PERFORM D51A GO CIKIS2.              
       SAYFA.
           IF S = 0 MOVE 1 TO S.
           IF SAYI1(S) = SPACES  MOVE 1 TO S.
           DISPLAY SAYI1(S) LINE 4 POSITION KOL3 LOW
                  D-CINS(S) LINE 8 POSITION KOL3  LOW
                  DIZ-AD(S) LINE 5 POSITION KOL3 LOW
                DIZ-SOY(S)   LINE 6  POSITION KOL3 LOW
                DIZ-TEL(S)   LINE 12 POSITION KOL3 LOW
      *         DOGUM-YER    LINE 9  POSITION KOL3 LOW
                TEV-GUN(S)   LINE 13 POSITION KOL3 LOW
                TEV-AY(S)    LINE 13 POSITION 23   LOW
                TEV-YIL(S)   LINE 13 POSITION 26   LOW
                DDOGUM-GUN(S) LINE 14 POSITION KOL3 LOW
                DDOGUM-AY(S)  LINE 14 POSITION 23   LOW
                DDOGUM-YIL(S) LINE 14 POSITION 26   LOW.
               MOVE SAYI1(S) TO S-SIRA-NO
               PERFORM SICIL-OKU1. PERFORM D2.
       SICIL-OKU1.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO.
           CLOSE SICIL.
       D2.
      *     MOVE INDIRIM     TO Z-INDIRIM.
           PERFORM D1.
       AKTA.
           CALL "AKTA" CANCEL "AKTA".
           GO S4.
       HATA-A.
           PERFORM HATA.
           IF HA = "23"   DISPLAY " CARò HAREKET KAYDI BULUNAMADI... "
               LINE 22 POSITION 10 LOW.
           DISPLAY " ENTER' A DOKUNUN.. " LINE 22 POSITION 55 LOW.
           ACCEPT CEV LINE 22 POSITION 75.
           DISPLAY SPACE SIZE 74 LINE 22 POSITION 4.
           CLOSE CARI.
       AKTAR.
      *   Aktarma iáin kullançldç.
      *    OPEN OUTPUT SICIL.           CLOSE SICIL.
      *    OPEN INPUT H-AKTAR.          OPEN I-O SICIL.
       AKP.
           READ H-AKTAR NEXT AT END  GO AA2.
           IF ANA1 = SPACES GO AKP.
           MOVE ANA1   TO S-SIRA-NO
           MOVE HES-AD TO S-AD 
      *    MOVE BIRIM  TO BIRIMI    MOVE 18 TO KDV-ORAN
           DISPLAY ANA1    LINE 4 REVERSE.
           DISPLAY HES-AD  LINE 5 REVERSE.
      *    DISPLAY BIRIMI  LINE 6 REVERSE.
      *    ACCEPT  HES-AD  LINE 7 REVERSE UPDATE
      *    REWRITE SICIL-KAYIT INVALID KEY WRITE SICIL-KAYIT.
           GO AKP.
       AA2.
           CLOSE SICIL.           CLOSE H-AKTAR.
           GO REN.

       HATA.
      *    DISPLAY " " LINE 24 ERASE EOS.
           IF HA = "39" DISPLAY "DOSYA UYUMSUZ. HATA 39 " 
              LINE 24 POSITION 10 REVERSE
            ACCEPT CEVAP LINE 24 POSITION 66   CLOSE SICIL
             EXIT PROGRAM.
           IF HA = "23" DISPLAY "  KAYIT BULUNAMADI  " 
              LINE 24 POSITION 10 REVERSE.
           IF HA = "9+" DISPLAY "YAPISAL BOZUKLUK VAR. HATA 9+"
              LINE 24 POSITION 10.
           IF HA = "22" DISPLAY "BU KAYIT DAHA ôNCE GiRiLDi"
              LINE 24 POSITION 10. 
           IF HA = "24" DISPLAY "     DiSK FULL      "
              LINE 24 POSITION 10.
           DISPLAY "<ENTER>'a DOKUNUN...!" LINE 24 POSITION 43 REVERSE.
           ACCEPT CEVAP LINE 24 POSITION 66.
       CIKIS1.
           CLOSE SICIL.
       CIKIS2.
           EXIT PROGRAM.
