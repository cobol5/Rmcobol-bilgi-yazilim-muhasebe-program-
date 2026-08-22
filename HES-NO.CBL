      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.     öRöN-NO-X.
       AUTHOR.     HASAN TURAN.
       DATE-WRITTEN. 28/5/1993.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.    MASTER486SX.
       OBJECT-COMPUTER.    MASTER486SX.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           COPY "SABIT1.CBL".
           COPY "HES-NO1.CBL".
           SELECT H-AKTAR ASSIGN TO RANDOM "ERSIN2.txt"
                  ORGANIZATION LINE SEQUENTIAL     FILE STATUS HA.
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-HES2.CBL".
       COPY "FD-SABIT.CBL".
       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM   PIC X(120).
       FD H-AKTAR LABEL RECORD STANDARD DATA RECORD END-KAY.
       1 END-KAY.
         2 ANA1         PIC X(16).
         2 HES-AD       PIC X(40).
         2 BIRIM        PIC X(8).
         2 AKALAN       PIC X(100).
         2 ASINIF       PIC X(3).
       WORKING-STORAGE SECTION.
       77 HESAP-NO1     PIC X(19).
       77 AD-SOY2       PIC X(22).
       77 HATA-PRINT    PIC XX.
       1 ADI.
         2   AAA  PIC X OCCURS 22 TIMES.
       77 H       PIC XX.
       77 K       PIC 99999.         
       77 HA      PIC XX.
       77 N       PIC 99.
       77 YO      PIC 99.
       77 SW      PIC 99.
       77 KOL1       PIC 999.
       77 KOL3       PIC 999.
       77 SAY        PIC 999.
       77 POS2       PIC 99.
       77 E-YIL1     PIC 9999.
       77 SINIF1     PIC X(11).
       77 OKUL       PIC X(7).
       77 CEV        PIC X.
       77 SAT        PIC 99.
       77 DATE-1     PIC XX/XX/XX.
       1 TARIH.
          2 YIL     PIC 99.
          2 SILES1  PIC X.
          2 AY      PIC 99.
          2 SILES2  PIC X.
          2 GUN     PIC 99.

       77 ACIKLAMA1   PIC X(10).
       1 ASAYI.
         2 SAYI1      PIC X(14)  OCCURS  1500 TIMES.
       77 AKCIZ2      PIC X(115) VALUE ALL "ƒ".
       77 AL          PIC X(13).
       1 BOS          PIC X  VALUE ALL " ".
       1 CIZ          PIC X(80) VALUE ALL "ƒ".
       1 BAS6         PIC X(57) VALUE ALL "=".

       1 BAS1.
      *  2 YAZ-KOD1   PIC  XX.
         2 PIC XX     VALUE "".
         2            PIC X(15) VALUE ALL " ".
         2 PIC X      VALUE "".
         2            PIC X(48) VALUE "öRöN-òûLEM-STOK LòSTE".

       1 BAS2.
         2 PIC X(61) VALUE
          "örÅn-òülem-Stok                                           ".
         2 PIC X(49) VALUE "                                    ".

       1 BAS3.
        2 PIC X(61)  VALUE
          "  Kod             örÅn-òülem Adç                     ".
        2 PIC X(62) VALUE 
          "Fiyatlar    YTL.                       KDV  D ind. öretici ".

       77 Z-FIYAT1         PIC ZZZZZZZ.ZZ.
       1 SATIR1.
          2 Z-HES-NO         PIC X(15).
          2 Z-HESAP-ADI      PIC X(35).
          2 Z-H-FIYAT        PIC ZZZZZZ,ZZZ.ZZ.
          2 Z-FIYAT2         PIC ZZZZZZ,ZZZ.ZZ.
          2 Z-FIYAT3         PIC ZZZZZZ,ZZZ.ZZ.
          2 Z-FIYAT4         PIC ZZZZZZ,ZZZ.ZZ.
          2 Z-KDV-ORAN       PIC ZZZ.Z.
          2                  PIC X VALUE " ".
          2 Z-KDV-DAHIL      PIC X.
          2                  PIC XXX VALUE " ".
          2 Z-IND-VAR        PIC X.
          2                  PIC Xx VALUE " ".
          2 Z-ACIKLAMA       PIC X(12).

       1 A.
         2 PIC X(42) VALUE "OCAK   ûUBAT  MART   NiSAN  MAYIS  HAZiRAN".
         2 PIC X(42) VALUE "TEMMUZ A¶USTOSEYLöL  EKiM   KASIM  ARALIK ".
       1 AY1 REDEFINES A.
         2 AYLAR    OCCURS 12  TIMES PIC X(7). 
       COPY "RENK.CBL".
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON HES-NO AMIR.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           ACCEPT DATE-1 FROM DATE.
           MOVE DATE-1 TO TARIH.     MOVE 1 TO HA.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.

       AMIR-YAZ.
           OPEN INPUT AMIR.
           MOVE 1 TO AMIR-KEY.
           READ AMIR RECORD KEY AMIR-KEY.
           CLOSE AMIR.
           MOVE 9 TO KOL1.   MOVE 28 TO KOL3.   MOVE 0 TO K.

           OPEN INPUT HES-NO.
           IF HA = "35" CLOSE HES-NO  OPEN OUTPUT HES-NO
              CLOSE HES-NO  OPEN I-O HES-NO  CLOSE HES-NO  GO DBIT.
       D5.
           READ HES-NO NEXT AT END   GO DBIT.
           IF HESAP-NO = SPACES  GO D5.
           IF K > 1488 GO DBIT.
           ADD 1 TO K           MOVE HESAP-NO TO SAYI1(K).
           GO D5.
       DBIT.
           CLOSE HES-NO.         MOVE 0 TO K.
       K1.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE ZEROES TO ADI.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY "örÅn-òülem-Stok Kod :  " LINE 8  POSITION 6 LOW
                 CONTROL CONTROL-VALUE
                "      örÅn Adç :  " LINE 9  POSITION 11 LOW
                 CONTROL CONTROL-VALUE
              "   Kçsa örÅn Adç :  " LINE 10 POSITION 9  LOW
                 CONTROL CONTROL-VALUE
              "          Birimi :  " LINE 11 POSITION 9  LOW
                 CONTROL CONTROL-VALUE
              "     Prime Dahil :   (E/H) " LINE 12 POSITION 9  LOW
                 CONTROL CONTROL-VALUE
              "     òndirim Var :   (E/H) " LINE 13 POSITION 9  LOW
                 CONTROL CONTROL-VALUE
             "         Fiyat 1 :             " LINE 14 POSITION KOL1 LOW
                 CONTROL CONTROL-VALUE
             "         Fiyat 2 :             " LINE 15 POSITION KOL1 LOW
                 CONTROL CONTROL-VALUE
             "         Fiyat 3 :             " LINE 16 POSITION KOL1 LOW
                 CONTROL CONTROL-VALUE
             "         Fiyat 4 :             " LINE 17 POSITION KOL1 LOW
                 CONTROL CONTROL-VALUE
             "       KDV Oranç :           " LINE 18 POSITION KOL1 LOW
                 CONTROL CONTROL-VALUE
             "       KDV Dahil :   (E/H)  " LINE 19 POSITION KOL1 LOW
                 CONTROL CONTROL-VALUE
             "            örÅn :   (E/H)  " LINE 20 POSITION kol1 LOW
                 CONTROL CONTROL-VALUE
             "         öretici :             " LINE 21 POSITION KOL1 LOW
                 CONTROL CONTROL-VALUE
             "        Aáçklama :             " LINE 22 POSITION KOL1 LOW
                 CONTROL CONTROL-VALUE
           INITIALIZE YO HESAP-NO1.
       H1.
           PERFORM SAYFA      MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
            "                                                          "
               LINE 1 POSITION 1 REVERSE CONTROL CONTROL-VALUE
            " òûLEM-öRöN-STOK TANIMLAMA " LINE 1 POSITION 54 REVERSE
               CONTROL CONTROL-VALUE SPACE LINE 23 ERASE EOS
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY CIZ LINE 23 POSITION 1 CONTROL CONTROL-VALUE
            "<F1> örÅn-òülem Liste, <F2> Yazçcç, <F7> Silme, <F4> Alfabe
      -"tik örÅn Liste" LINE 24 POSITION 1 LOW
            "<PageDown> Sonraki örÅn-òülem, <PageUp> ôncekiörÅn-òülem
      -"              " LINE 25 POSITION 1 LOW.
           IF YO = 1 OR 4 GO EKRAN.
           IF YO = 2  GO YAZICI.
           IF YO = 7  GO HS.
           IF YO = 14 OR 27 OR 52  GO MENU.
           IF YO = 22 OR 19  MOVE 0 TO YO   GO YAN.
           IF YO = 22 OR 53  MOVE 0 TO YO   GO H2.
           IF YO = 9  GO AKTAR.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      *    DISPLAY "________-____" LINE 11 POSITION 28 LOW CONTROL
      *              CONTROL-VALUE.
           ACCEPT HESAP-NO1 LINE 8 POSITION 28 NO BEEP LOW
             CONTROL CONTROL-VALUE UPDATE PROMPT ON EXCEPTION YO  GO H1.
       H2.
           IF HESAP-NO1 = 0  GO H1.
           MOVE HESAP-NO1 TO HESAP-NO.
           OPEN INPUT HES-NO.
           IF HA = "35" CLOSE HES-NO  OPEN OUTPUT HES-NO
                        CLOSE HES-NO  OPEN I-O    HES-NO.
           IF HA = "9("
              DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI"
                 LINE 23 POSITION 15 REVERSE
             ACCEPT CEV LINE 25 POSITION 79   CLOSE HES-NO     GO MENU.
       H4.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY  CLOSE HES-NO
            INITIALIZE HESAP-KAYIT  MOVE HESAP-NO1 TO HESAP-NO  GO H41A.
           CLOSE HES-NO.
       H41A.
           PERFORM HD.
           DISPLAY " " LINE 23 ERASE EOS
               " <F1>_ Kayçt " LINE 25 POSITION 1 LOW.
           IF YO = 27 OR 14  MOVE 0 TO YO  PERFORM HD26  GO H1.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO H5.
           IF YO = 52  MOVE 0 TO YO  GO H1.
           IF YO = 1   GO KAYIT.
           PERFORM SAYFA.
       H41.
           MOVE HESAP-NO TO HESAP-NO1.
           ACCEPT HESAP-ADI LINE 9  POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE  NO BEEP ON EXCEPTION YO  GO H41A.
       H42.
           DISPLAY " " LINE 23 ERASE EOS
              " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 27  MOVE 0 TO YO  GO H1.
           IF YO = 52  MOVE 0 TO YO  GO H41.
           PERFORM SAYFA.
           IF YO = 22  OR 53   MOVE 0 TO YO   GO H7.
       H5.
           ACCEPT HESAP-ADI-A LINE 10 POSITION 28 PROMPT LOW UPDATE
             CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H42.
       1.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H5.
           PERFORM SAYFA.
           DISPLAY " " LINE 23 ERASE EOS 
              " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 27        MOVE 0 TO YO  GO H41.
           IF YO = 52        MOVE 0 TO YO  GO H5.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO 2.
           ACCEPT BIRIMI  LINE 11 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO    GO 1.
       2.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H5.
           PERFORM SAYFA.
           DISPLAY " " LINE 23 ERASE EOS 
              " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 27        MOVE 0 TO YO  GO H41.
           IF YO = 52        MOVE 0 TO YO  GO 1.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO H6.
           ACCEPT PRIM-VAR LINE 12 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO    GO 2.
       H6.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H5.
           PERFORM SAYFA.
           DISPLAY " " LINE 23 ERASE EOS 
              " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 22        MOVE 0 TO YO  GO H8.
           IF YO = 27        MOVE 0 TO YO  GO H41.
           IF YO = 52        MOVE 0 TO YO  GO H5.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO H7.
           ACCEPT IND-VAR LINE 13 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO    GO H6.
       H7.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H5.
           PERFORM SAYFA.
           DISPLAY " " LINE 23 ERASE EOS 
              " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 27        MOVE 0 TO YO  GO H41.
           IF YO = 52        MOVE 0 TO YO  GO H6.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO 3.
           ACCEPT H-FIYAT LINE 14 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H7.
       3.
           MOVE H-FIYAT TO Z-H-FIYAT.
           DISPLAY Z-H-FIYAT  LINE 14 POSITION 28 LOW.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 4.
           IF SW = 52  MOVE 0 TO SW  GO H7.
           IF SW = 27  MOVE 0 TO SW  GO H41.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
           ACCEPT FIYAT2 LINE 15 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 3.
       4.
           MOVE FIYAT2 TO Z-FIYAT2.
           DISPLAY Z-FIYAT2 LINE 15 POSITION 28 LOW.
      *    DISPLAY " " LINE 24 ERASE EOS.
      *     PERFORM D1.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 5.
           IF SW = 52  MOVE 0 TO SW  GO 3.
           IF SW = 27  MOVE 0 TO SW  GO H41.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
           ACCEPT FIYAT3 LINE 16 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 4.
       5.
           MOVE FIYAT3 TO Z-FIYAT3.
           DISPLAY Z-FIYAT3  LINE 16 POSITION 28 LOW.
           IF SW = 1   MOVE 0 TO SW  GO KAYIT.
           IF SW = 53  MOVE 0 TO SW  GO 6.
           IF SW = 52  MOVE 0 TO SW  GO 4.
           IF SW = 27  MOVE 0 TO SW  GO H41.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1.
           ACCEPT FIYAT4 LINE 17 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 5.
       6.
           MOVE FIYAT4 TO Z-FIYAT4.
           DISPLAY Z-FIYAT4 LINE 17 POSITION 28 LOW.
           DISPLAY " " LINE 23 ERASE EOS 
                   " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1  GO KAYIT.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO H8.
           IF YO = 52        MOVE 0 TO YO  GO 5.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H5.
           ACCEPT KDV-ORAN LINE 18 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE  NO BEEP ON EXCEPTION YO  GO 6.
       H8.
           DISPLAY " " LINE 23 ERASE EOS
            " <F1>_ Kayçt " LINE 25 POSITION 1 LOW.
           IF YO = 1  GO KAYIT.
           move KDV-ORAN TO Z-KDV-ORAN.
           DISPLAY Z-KDV-ORAN LINE 18 POSITION 28 LOW.
           IF YO = 52         MOVE 0 TO YO  GO 6.
           IF YO = 22 OR 53   MOVE 0 TO YO  GO H9.
           IF YO = 27 OR 14   MOVE 0 TO YO  GO H1.
      *     IF KDV-DAHIL = SPACES     MOVE "E" TO KDV-DAHIL.
           ACCEPT KDV-DAHIL LINE 19 POSITION 28 PROMPT LOW UPDATE
              CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H8.
       H9.
      *    DISPLAY " " LINE 24 ERASE EOS
      *       "  Adres 1 Yazçnçz !.. "  LINE 24 POSITION 22 REVERSE.
           IF SW = 1 OR 53  MOVE 0 TO SW  GO H10.
           IF SW = 52  MOVE 0 TO SW  GO H8.
           IF SW = 27  MOVE 0 TO SW  GO H41.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1
           ACCEPT URUN LINE 20 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO H9.
       H10.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           move KDV-DAHIL  TO Z-KDV-DAHIL.
           DISPLAY KDV-DAHIL LINE 19 POSITION 28 LOW.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H1.
           IF YO = 1  GO KAYIT.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO 7.
           IF YO = 52        MOVE 0 TO YO  GO H9.
           ACCEPT H-ACIKLAMA LINE 21 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H10.
       7.
      *    DISPLAY " " LINE 24 ERASE EOS
      *       "  Adres 1 Yazçnçz !.. "  LINE 24 POSITION 22 REVERSE.
           IF SW = 1 OR 53  MOVE 0 TO SW  GO KAYIT.
           IF SW = 52  MOVE 0 TO SW  GO H10.
           IF SW = 27  MOVE 0 TO SW  GO H41.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1
           ACCEPT URETICI LINE 22 POSITION KOL3 LOW
                  PROMPT UPDATE NO BEEP ON EXCEPTION SW  GO 7.
       KAYIT.
           DISPLAY SPACE LINE 23 ERASE EOS
             "   Kayçt YAPILIYOR   " LINE 24 POSITION 21 REVERSE BEEP
             "   Kayçt YAPILIYOR   " LINE 24 POSITION 51 REVERSE BEEP.
      *    ACCEPT CEV LINE 24 POSITION 55 PROMPT
      *           ON EXCEPTION YO MOVE 0 TO YO GO H41.
      *    IF CEV = "I" OR CEV = "i"  CLOSE HES-NO  GO H1.
       AC2.
           OPEN I-O HES-NO.
           REWRITE HESAP-KAYIT INVALID KEY WRITE HESAP-KAYIT.
       HB22.
           CLOSE HES-NO.
           PERFORM K1.
           GO H1.
       HD.
           move KDV-ORAN   TO Z-KDV-ORAN.
           move KDV-DAHIL  TO Z-KDV-DAHIL.
           move H-FIYAT    TO Z-H-FIYAT  .
           move FIYAT2     TO Z-FIYAT2 .
           move FIYAT3     TO Z-FIYAT3 .
           move FIYAT4     TO Z-FIYAT4 .
           move H-ACIKLAMA TO Z-ACIKLAMA.
           DISPLAY SPACE LINE 23 ERASE EOS
             HESAP-ADI-A LINE 10 POSITION 28   LOW
             BIRIMI      LINE 11 POSITION 28   LOW
             PRIM-VAR    LINE 12 POSITION 28   LOW
             IND-VAR     LINE 13 POSITION 28   LOW
               Z-H-FIYAT LINE 14 POSITION 28   LOW
                Z-FIYAT4 LINE 17 POSITION 28   LOW
                Z-FIYAT3 LINE 16 POSITION 28   LOW
                Z-FIYAT2 LINE 15 POSITION 28   LOW
               HESAP-ADI LINE 9  POSITION 28   LOW
              Z-KDV-ORAN LINE 18 POSITION 28   LOW
               KDV-DAHIL LINE 19 POSITION 28   LOW 
                  URUN   LINE 20 POSITION 28   LOW 
              Z-ACIKLAMA LINE 21 POSITION 28   LOW 
                 URETICI LINE 22 POSITION KOL3 LOW.
       HD26.
            DISPLAY "________________________________________"
                LINE 12 POSITION 28
             "_________" LINE 13 POSITION 28
             "_______________" LINE 14 POSITION 28
             "_" LINE 15 POSITION 28
             "______________________________" LINE 16 POSITION 28.
      *
      *    KAYIT    S i L M E
      *
       HS.
           DISPLAY SPACE LINE 20 ERASE EOS
             " DiKKAT ! Silme Durumundasçnçz !.  örÅn Kod Giriniz."
               LINE 22 POSITION 10 reverse BLINK.
      *    PERFORM HDA THRU HD5.
           ACCEPT HESAP-NO1 LINE 8 POSITION 28 PROMPT NO BEEP
               ON EXCEPTION YO MOVE 0 TO YO        GO K1.
       YAN-SIL.
      *    DISPLAY "-" LINE 11 POSITION 35 LOW.
      *    ACCEPT Y-HESAP-NO LINE 11 POSITION 36 PROMPT NO BEEP 
      *       ON EXCEPTION YO        GO HS.
       HSA.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY 
            "  örÅn Kod Tançmlanmamçü,  örÅn Tançmlayçnçz ! "
                LINE 20 POSITION 5 REVERSE BLINK
             DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
             ACCEPT CEV LINE 24 POSITION 75  CLOSE HES-NO  GO MENU.
           IF HA = "9("
            DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
               LINE 23 POSITION 15 REVERSE BLINK
            "Programdan Äçk C:\KUAFOR>BAKIM HES-NO.DAT yaz ve <ENTER>" 
               LINE 24 POSITION 12 REVERSE 
             "veya Komut Satçrçna 'BAKIM1' yaz <ENTER>'a Dokun"
               LINE 25 POSITION 10 REVERSE
             ACCEPT CEV LINE 24 POSITION 75  CLOSE HES-NO   GO MENU.
       HS7.
           MOVE HESAP-NO1 TO HESAP-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY CLOSE HES-NO 
             PERFORM HATA-I GO K1.
           DISPLAY HESAP-ADI LINE 9 POSITION 28 LOW
                 HESAP-ADI-A LINE 10 POSITION 28 LOW.
           CLOSE HES-NO.
       HS24.
           DISPLAY SPACE LINE 20 ERASE EOS
              "  S_ Silme, <Esc>_ Vazgeáme    < >"
                 LINE 24 POSITION 27 LOW REVERSE.
           ACCEPT CEV LINE 24 POSITION 59 PROMPT ON EXCEPTION YO  GO K1.
           IF CEV = "S" OR "s"  NEXT SENTENCE  ELSE
              CLOSE HES-NO     DISPLAY SPACE LINE 23 ERASE EOS
               " Kayçt Silinmedi  * *  Baüka Kayçt Varsa (E/e) Giriniz"
                LINE 24 POSITION 14 LOW            GO HS25.
       HS241.
           OPEN I-O HES-NO.
           MOVE HESAP-NO1 TO HESAP-NO.
           DELETE HES-NO INVALID KEY CLOSE HES-NO PERFORM HATA-I  GO K1.
       DDD.
           CLOSE HES-NO.
           DISPLAY SPACE LINE 23 ERASE EOS
            "** Kayçt Silindi ** Silinecek kayçt Varsa (E/e) Giriniz"
               LINE 24 POSITION 14 LOW.
       HS25.
           ACCEPT CEV LINE 24 POSITION 70 PROMPT.
           IF CEV = "E" OR "e"   PERFORM HD26   GO HS.
           PERFORM HD26  GO K1.
      *
      *                    E  K  R  A  N
      *
       EKRAN.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY 
            " Kod            örÅn-òülem-Stok Adç             Fiyat1    
      -"  Fiyat2       Fiyat3" LINE 1 CONTROL CONTROL-VALUE.
       E11.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY 
             "  örÅn Kod Tançmlanmamçü,  örÅn Tançmlayçnçz ! "
                 LINE 20 POSITION 5 REVERSE BLINK
             DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
             ACCEPT CEV LINE 24 POSITION 75   CLOSE HES-NO    GO MENU.
           IF HA = "9("
             DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI"
               LINE 23 POSITION 15 REVERSE BLINK
            "Programdan Äçk C:\KUAFOR>BAKIM HES-NO.DAT yaz ve <ENTER>" 
                LINE 24 POSITION 12 REVERSE
             "veya Komut Satçrçna 'BAKIM1' yaz <ENTER>'a Dokun"
                LINE 25 POSITION 10 REVERSE
              ACCEPT CEV LINE 24 POSITION 75   CLOSE HES-NO     GO MENU.
       E4.
           MOVE 2 TO SAT.
           IF YO = 1  MOVE HESAP-NO1 TO HESAP-NO
              START HES-NO KEY NOT LESS THAN HESA-NO INVALID KEY
                DISPLAY "* START HATALI * " LINE 24 POSITION 25 LOW
                PERFORM HATA-I   CLOSE HES-NO        GO K1.
           IF YO = 4
      *  MOVE HESAP-ADI TO HESAP-ADI
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
                DISPLAY "* START HATALI * " LINE 24 POSITION 25 LOW
                PERFORM HATA-I   CLOSE HES-NO        GO K1.

       E5.
           READ HES-NO NEXT AT END GO BITTI.
           IF HESAP-NO = SPACES GO E5.
       E6.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE KDV-ORAN   TO Z-KDV-ORAN.
           move KDV-DAHIL  TO Z-KDV-DAHIL.
           move H-ACIKLAMA TO Z-ACIKLAMA.
           DIVIDE H-FIYAT BY 1 GIVING Z-FIYAT1 .
           DIVIDE FIYAT2  BY 1 GIVING Z-FIYAT2 .
           DIVIDE FIYAT3  BY 1 GIVING  Z-FIYAT3 .
           DIVIDE FIYAT4  BY 1 GIVING Z-FIYAT4 .
           DISPLAY HESAP-NO LINE SAT POSITION 1 LOW CONTROL
                   CONTROL-VALUE
                Z-FIYAT3 LINE SAT POSITION 68 LOW
                Z-FIYAT2 LINE SAT POSITION 55 LOW
               HESAP-ADI LINE SAT POSITION 17 LOW
                Z-FIYAT1 LINE SAT POSITION 45 LOW 
      *          IND-VAR     LINE SAT POSITION 77 LOW
      *         Z-KDV-ORAN   LINE SAT POSITION 79 LOW
      *        KDV-DAHIL    LINE SAT POSITION 80 LOW.
      *        Z-ACIKLAMA   LINE SAT POSITION 70 LOW.
           ADD 1 TO SAT.
           IF SAT > 24     MOVE COLOR-NAME (1) TO FOREGROUND-COLOR
             DISPLAY SPACE  LINE 25 ERASE EOS
               "    <ENTER>_ DôKöMe Devam ,  <Esc>_ Baüa Dînme    "
                LINE 25 POSITION 19 REVERSE CONTROL CONTROL-VALUE
             MOVE 2 TO SAT
             ACCEPT CEV LINE 25 POSITION 66 PROMPT no beep
                ON EXCEPTION YO   CLOSE HES-NO   GO K1    ELSE   GO E5.
           GO E5.
       BITTI.
           IF SAT < 24   DISPLAY SPACE LINE SAT ERASE EOS.
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR
           DISPLAY SPACE LINE 24 ERASE EOS
               "'     DôKöM BiTTi <ENTER>'A DOKUNUN      '"
                 LINE 25 POSITION 19 REVERSE CONTROL CONTROL-VALUE.
           CLOSE HES-NO.
           ACCEPT CEV LINE 25 POSITION 66 PROMPT ON EXCEPTION YO  GO K1.
           GO K1.

       A-EKRAN.
           PERFORM EKRAN.
       A11.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY 
             "  örÅn Kod Tançmlanmamçü,  örÅn Tançmlayçnçz ! "
                LINE 20 POSITION 5 REVERSE BLINK
              DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
              ACCEPT CEV LINE 24 POSITION 75      CLOSE HES-NO  GO MENU.
           IF HA = "9("
             DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI"
              LINE 23 POSITION 15 REVERSE BLINK
             ACCEPT CEV LINE 24 POSITION 75    CLOSE HES-NO    GO MENU.
       A4.
           MOVE 1 TO HESAP-NO.
       A5.
           READ HES-NO NEXT AT END GO A-BITTI.
       A6.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE KDV-ORAN TO Z-KDV-ORAN    move KDV-DAHIL TO Z-KDV-DAHIL.
           move H-ACIKLAMA TO Z-ACIKLAMA.
           DISPLAY HESAP-NO LINE SAT POSITION 1 LOW CONTROL
               CONTROL-VALUE
               HESAP-ADI    LINE SAT POSITION 18 LOW
               Z-H-FIYAT    LINE SAT POSITION 43 LOW 
               Z-KDV-ORAN   LINE SAT POSITION 62 LOW
               KDV-DAHIL    LINE SAT POSITION 67 LOW
               Z-ACIKLAMA   LINE SAT POSITION 70 LOW.
           ADD 1 TO SAT.
           IF SAT > 24   MOVE COLOR-NAME (1) TO FOREGROUND-COLOR
             DISPLAY SPACE  LINE 25 ERASE EOS 
                "    <ENTER>_ DôKöMe Devam ,  <Esc>_ Baüa Dînme    "
               LINE 25 POSITION 19 REVERSE CONTROL CONTROL-VALUE
              MOVE 2 TO SAT
              ACCEPT CEV LINE 25 POSITION 66 PROMPT no beep
                ON EXCEPTION YO  CLOSE HES-NO  GO K1  ELSE  GO A5.
           GO A5.
       A-BITTI.
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR
           DISPLAY SPACE  LINE 24 ERASE EOS 
             "'     DôKöM BiTTi <ENTER>'A DOKUNUN      '"
             LINE 25 POSITION 19 REVERSE CONTROL CONTROL-VALUE.
           CLOSE HES-NO.
           ACCEPT CEV LINE 25 POSITION 66 PROMPT ON EXCEPTION YO GO K1.
           GO K1.

       YAZICI.
           DISPLAY " " LINE 23 ERASE EOS
              "Yazçcçya Dar(A4) Kaßçt Yerleütiriniz."
                   LINE 23 POSITION 2 LOW
             "  Yazçcç Hazçrsa <ENTER>'a Dokunun , <Esc>_ Vazgeáme  "
                   LINE 25 POSITION 20 REVERSE BLINK.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           ACCEPT CEV LINE 25 POSITION 76 PROMPT ON EXCEPTION YO  GO K1.
           OPEN OUTPUT PRIN.                OPEN INPUT HES-NO.
           PERFORM BASLIK1.
           DISPLAY
            "       Yazçcç DîkÅm Alçyor Bekleyiniz !!!!.........     "
                   LINE 25 POSITION 20 REVERSE BLINK.
       Y4.
           MOVE SPACES TO HESAP-NO.           MOVE 2 TO SAT.
           START HES-NO KEY NOT LESS THAN HESA-NO INVALID KEY
              DISPLAY "* START HATALI * " LINE 24 POSITION 25 LOW
               PERFORM HATA-I     CLOSE HES-NO          GO K1.
       Y5.
           READ HES-NO NEXT AT END GO Y-BITTI.
       Y6.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE HESAP-NO  TO Z-HES-NO      MOVE KDV-ORAN TO Z-KDV-ORAN.
           move H-ACIKLAMA TO Z-ACIKLAMA.
           move KDV-DAHIL TO Z-KDV-DAHIL   MOVE HESAP-ADI TO Z-HESAP-ADI
           MOVE IND-VAR TO Z-IND-VAR
           DIVIDE H-FIYAT BY 1 GIVING Z-H-FIYAT  .
           DIVIDE FIYAT2  BY 1 GIVING Z-FIYAT2 .
           DIVIDE FIYAT3  BY 1 GIVING Z-FIYAT3 .
           DIVIDE FIYAT4  BY 1 GIVING Z-FIYAT4 .
           WRITE DOKUM FROM SATIR1
           IF SAY > 60 WRITE DOKUM FROM BOS  WRITE DOKUM FROM BOS
                       WRITE DOKUM FROM BOS  PERFORM BASLIK1     GO Y5.
           GO Y5.
       Y-BITTI.
           CLOSE HES-NO PRIN.
           DISPLAY SPACE LINE 21 ERASE EOS
              "     DôKöM BiTTi ... <ENTER> 'A DOKUNUN ...     "
                     LINE 23 POSITION 20 REVERSE BLINK.
           ACCEPT CEV LINE 25 POSITION 73 ON EXCEPTION SW GO K1. 
           MOVE 0 TO SW.
           GO K1.

       BASLIK1.
           WRITE DOKUM FROM BAS1.           WRITE DOKUM FROM BAS2.
           WRITE DOKUM FROM BAS3.           WRITE DOKUM FROM AKCIZ2.
           MOVE 4 TO SAY.

       SAYFA.
           IF YO = (15 OR 67) AND K > 1     SUBTRACT 1 FROM K
             MOVE SAYI1(K) TO Z-HES-NO HESAP-NO   HESAP-NO1
             PERFORM GORUNTU             MOVE 0 TO YO.
           IF YO = (23 OR 68) AND K NOT LESS THAN 0
             ADD 1 TO K   MOVE SAYI1(K) TO Z-HES-NO HESAP-NO HESAP-NO1  
             PERFORM GORUNTU             MOVE 0 TO YO.
       GORUNTU.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY 
              "  örÅn Kod Tançmlanmamçü,  örÅn Tançmlayçnçz ! "
                 LINE 20 POSITION 5 REVERSE BLINK
             DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
             ACCEPT CEV LINE 24 POSITION 75 CLOSE HES-NO   GO MENU.
           IF HA = "9("
            DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
               LINE 23 POSITION 15 REVERSE
             ACCEPT CEV LINE 25 POSITION 79     CLOSE HES-NO   GO MENU.
           INITIALIZE HESAP-ADI HESAP-ADI-A KDV-ORAN
           READ HES-NO RECORD KEY HESA-NO.
           CLOSE HES-NO.
           PERFORM HD.
       YAN.
           IF YO = 14 OR 17 OR 27  MOVE 0 TO YO  GO H1.
           IF YO = 22 OR 19  MOVE 0 TO YO  GO H2.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       AKTAR.
      *   Aktarma iáin kullançldç.
           OPEN OUTPUT HES-NO.           CLOSE HES-NO.
           OPEN INPUT H-AKTAR.           OPEN I-O HES-NO.
       AKP.
           READ H-AKTAR NEXT AT END  GO AA2.
           MOVE ANA1   TO HESAP-NO
           MOVE HES-AD TO HESAP-ADI HESAP-ADI-A
           MOVE BIRIM  TO BIRIMI
           MOVE 18 TO KDV-ORAN
           DISPLAY HESAP-NO LINE 4 REVERSE.
           DISPLAY HES-AD  LINE 5 REVERSE.
           DISPLAY BIRIMI  LINE 6 REVERSE.
      *    ACCEPT  HES-AD  LINE 7 REVERSE UPDATE
           REWRITE HESAP-KAYIT INVALID KEY WRITE HESAP-KAYIT.
           GO AKP.
       AA2.
           CLOSE HES-NO.           CLOSE H-AKTAR.
           GO K1.
       HATA.
           DISPLAY SPACE  LINE 24 ERASE EOS.
           IF HA = "9+" DISPLAY "YAPISAL BOZUKLUK VAR"
            LINE 24 POSITION 10 REVERSE  ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
            LINE 24 POSITION 10 REVERSE  ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "24" DISPLAY "DiSK FULL" LINE 24 POSITION 18 REVERSE
            ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "00" DISPLAY "  örÅn Baüarçlç. Enter Dokunun. " 
            LINE 24 POSITION 15 REVERSE  ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "23" DISPLAY "HES-NO DOSYASINDA KAYIT BULUNAMADI" 
            LINE 24 POSITION 15 REVERSE  ACCEPT CEV LINE 24 POSITION 75.
       HATA-I.
           PERFORM HATA.
           IF HA = "00" DISPLAY "HESAP NO KAYDI BULUNAMADI."
              LINE 24 POSITION 10 REVERSE.
           IF HA = "23" DISPLAY "HES-NO DOSYASINDA KAYIT BULUNAMADI."
              LINE 24 POSITION 10 REVERSE.
           DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 55 REVERSE.
           ACCEPT CEV LINE 24 POSITION 75.
       HD121.
           DISPLAY SPACE LINE 23 ERASE EOS
             "**    <F1>_ Kayçt , <F2>_ MenÅ    **" LINE 24 POSITION 21.
           IF YO = 1  GO H1.
           IF YO = 2  GO MENU.
       MENU.
           EXIT PROGRAM.