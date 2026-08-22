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
           COPY "HES-NO2.CBL".
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-HESNO.CBL".
       COPY "FD-SABIT.CBL".
       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM   PIC X(120).
       WORKING-STORAGE SECTION.
       77 HESAP-NO1     PIC X(19).
       77 AD-SOY2       PIC X(22).
       77 HATA-PRINT    PIC XX.
       1 ADI.
         2   AAA  PIC X OCCURS 22 TIMES.
       77 H     PIC XX.
       77 K     PIC 99.         
       77 HA    PIC XX.
       77 N     PIC 99.
       77 YO    PIC 99.
       77 SW    PIC 99.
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

       77 ACIKLAMA1     PIC X(10).
       1 ASAYI.
         2 SAYI1    PIC X(16)  OCCURS  200 TIMES.
       77 AKCIZ2    PIC X(115) VALUE ALL "ƒ".
       77 AL        PIC X(13).
       1 BOS        PIC X  VALUE ALL " ".
       1 CIZ        PIC X(80) VALUE ALL "ƒ".
       1 BAS6       PIC X(57) VALUE ALL "=".

       1 BAS1.
      *  2 YAZ-KOD1   PIC  XX.
         2 PIC XX     VALUE "".
         2            PIC X(15) VALUE ALL " ".
         2 PIC X      VALUE "".
         2            PIC X(38) VALUE "BOYA LòSTE".

       1 BAS2.
         2 PIC X(61) VALUE  "Boya      ".

       1 BAS3.
        2 PIC X(61)  VALUE
         "  Kod             Boya Adç                           ".

       1 SATIR1.
          2 Z-HES-NO         PIC X(13).
          2 Z-HESAP-ADI      PIC X(25).
          2                  PIC X VALUE " ".
          2 Z-H-FIYAT        PIC ZZZZZZZZZ,ZZZ.
          2 Z-FIYAT2         PIC ZZZZZZZZZ,ZZZ.
          2 Z-FIYAT3         PIC ZZZZZZZZZ,ZZZ.
          2 Z-FIYAT4         PIC ZZZZZZZZZ,ZZZ.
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
        2 AYLAR OCCURS 12 TIMES PIC X(7). 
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
           MOVE 9 TO KOL1.        MOVE 28 TO KOL3.

           MOVE 0 TO K.
           OPEN INPUT HES-NO.
           IF HA = "35" GO DBIT. 
      *       CLOSE HES-NO  OPEN OUTPUT HES-NO
      *                  CLOSE HES-NO  OPEN I-O    HES-NO   GO DBIT.
       D5.
           READ HES-NO NEXT AT END  GO DBIT.
           IF HESAP-NO = SPACES     GO D5.
           ADD 1 TO K    MOVE HESAP-NO TO SAYI1(K).
           GO D5.
       DBIT.
           CLOSE HES-NO.
           MOVE 0 TO K.
       K1.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE ZEROES TO ADI.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY
                "      Boya Kod :    " LINE 9  POSITION 11 LOW
               CONTROL CONTROL-VALUE
                "      Boya Adç :    " LINE 10 POSITION 11 LOW
               CONTROL CONTROL-VALUE
              "   Kçsa Boya Adç :    " LINE 11 POSITION 9 LOW
               CONTROL CONTROL-VALUE
              "          Birimi :         " LINE 12 POSITION 9 LOW
               CONTROL CONTROL-VALUE
              "                 :         " LINE 13 POSITION 9 LOW
               CONTROL CONTROL-VALUE
             "                 :             " LINE 14 POSITION KOL1 LOW
               CONTROL CONTROL-VALUE
             "                 :             " LINE 15 POSITION KOL1 LOW
               CONTROL CONTROL-VALUE
             "                 :             " LINE 16 POSITION KOL1 LOW
               CONTROL CONTROL-VALUE
             "                 :             " LINE 17 POSITION KOL1 LOW
               CONTROL CONTROL-VALUE
             "                 :           " LINE 18 POSITION KOL1 LOW
               CONTROL CONTROL-VALUE
             "                 :         "   LINE 19 POSITION KOL1 LOW
               CONTROL CONTROL-VALUE
             "                 :             " LINE 20 POSITION KOL1 LOW
               CONTROL CONTROL-VALUE
             "                 :             " LINE 21 POSITION KOL1 LOW
               CONTROL CONTROL-VALUE
           INITIALIZE YO HESAP-NO1.
       H1.
           PERFORM SAYFA.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
            "                                                          "
               LINE 1 POSITION 1 REVERSE CONTROL CONTROL-VALUE
            "            BOYA TANIMLAMA " LINE 1 POSITION 54 REVERSE
               CONTROL CONTROL-VALUE SPACE LINE 22 ERASE EOS
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 23 ERASE EOS
             CIZ LINE 23 POSITION 1 CONTROL CONTROL-VALUE
            "<F1> Boya Liste, <F2> Yazçcç, <F3> Silme, <F4> Alfabetik Bo
      -"ya Liste" LINE 24 POSITION 1 LOW
            "<PageDown> Sonraki Boya , <PageUp> ôncekiBoya      
      -"              " LINE 25 POSITION 1 LOW.
           IF YO = 1 OR 4 GO EKRAN.
           IF YO = 2  GO YAZICI.
           IF YO = 3  GO HS.
           IF YO = 14 OR 27 OR 52  GO MENU.
           IF YO = 22 OR 19  MOVE 0 TO YO   GO YAN.
           IF YO = 22 OR 53  MOVE 0 TO YO   GO H2.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      *    DISPLAY "________-____" LINE 11 POSITION 28 LOW CONTROL
      *              CONTROL-VALUE.
           ACCEPT HESAP-NO1 LINE 9 POSITION 28 NO BEEP LOW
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
           "Komut Satçrçna C:\KUAFOR>BAKIM HES-NO.DAT yaz <ENTER>'a Doku
      -"n.  " LINE 24 POSITION 10 REVERSE
           " veya Komut Satçrçna C:\KUAFOR>BAKIM1 yaz <ENTER>'a dokun"
                LINE 25 POSITION 10 REVERSE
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
           ACCEPT HESAP-ADI LINE 10 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE  NO BEEP ON EXCEPTION YO  GO H41A.
       H42.
           DISPLAY " " LINE 23 ERASE EOS
              " <F1>_ Kayçt " LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 27  MOVE 0 TO YO  GO H1.
           IF YO = 52  MOVE 0 TO YO  GO H41.
           PERFORM SAYFA.
           IF YO = 22  OR 53   MOVE 0 TO YO   GO H7.
       H5.
           ACCEPT HESAP-ADI-A LINE 11 POSITION 28 PROMPT LOW UPDATE
             CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H42.
       H6a.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H5.
           PERFORM SAYFA.
           DISPLAY " " LINE 23 ERASE EOS
              " <F1>_ Kayçt " LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 22        MOVE 0 TO YO  GO H8.
           IF YO = 27        MOVE 0 TO YO  GO H41.
           IF YO = 52        MOVE 0 TO YO  GO H5.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO H7.
           ACCEPT BIRIMI LINE 12 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO    GO H6a.
       H6.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H5.
           PERFORM SAYFA.
           DISPLAY " " LINE 23 ERASE EOS
              " <F1>_ Kayçt " LINE 25 POSITION 1 LOW.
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
           IF YO = 22        MOVE 0 TO YO  GO H8.
           IF YO = 27        MOVE 0 TO YO  GO H41.
           IF YO = 52        MOVE 0 TO YO  GO H6.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO 3.
           ACCEPT H-FIYAT LINE 14 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H7.
           MOVE H-FIYAT TO Z-H-FIYAT.
       3.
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
           IF KDV-DAHIL = SPACES     MOVE "E" TO KDV-DAHIL.
           ACCEPT KDV-DAHIL LINE 19 POSITION 28 PROMPT LOW UPDATE
              CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H8.
       H9.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           move KDV-DAHIL  TO Z-KDV-DAHIL.
           DISPLAY KDV-DAHIL LINE 19 POSITION 28 LOW.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H1.
           IF YO = 1  GO KAYIT.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO 7.
           IF YO = 52        MOVE 0 TO YO  GO H8.
           ACCEPT H-ACIKLAMA LINE 20 POSITION 28 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H9.
       7.
      *    DISPLAY " " LINE 24 ERASE EOS
      *       "  Adres 1 Yazçnçz !.. "  LINE 24 POSITION 22 REVERSE.
           IF SW = 1 OR 53  MOVE 0 TO SW  GO KAYIT.
           IF SW = 52  MOVE 0 TO SW  GO H9.
           IF SW = 27  MOVE 0 TO SW  GO H41.
           DISPLAY " <F1> Kayçt  " LINE 25 POSITION 1
           ACCEPT URETICI LINE 21 POSITION KOL3 LOW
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
      *    MOVE HESAP-NO1 TO HESAP-NO.
           REWRITE HESAP-KAYIT INVALID KEY WRITE HESAP-KAYIT.
      *    PERFORM HATA.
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
               HESAP-ADI LINE 10 POSITION 28   LOW
             HESAP-ADI-A LINE 11 POSITION 28   LOW
                  BIRIMI LINE 12 POSITION 28  LOW
             IND-VAR     LINE 13 POSITION 28   LOW
               Z-H-FIYAT LINE 14 POSITION 28   LOW
                Z-FIYAT2 LINE 15 POSITION 28   LOW
                Z-FIYAT3 LINE 16 POSITION 28   LOW
                Z-FIYAT4 LINE 17 POSITION 28   LOW
              Z-KDV-ORAN LINE 18 POSITION 28   LOW
               KDV-DAHIL LINE 19 POSITION 28   LOW 
              Z-ACIKLAMA LINE 20 POSITION 28   LOW 
                 URETICI LINE 21 POSITION KOL3 LOW.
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
            " DiKKAT ! Silme Durumundasçnçz !.  Boya Kod Giriniz."
               LINE 22 POSITION 10 reverse BLINK.
      *    PERFORM HDA THRU HD5.
           ACCEPT HESAP-NO1 LINE 9 POSITION 28 PROMPT NO BEEP 
             ON EXCEPTION YO MOVE 0 TO YO        GO K1.
       YAN-SIL.
      *    DISPLAY "-" LINE 11 POSITION 35 LOW.
      *    ACCEPT Y-HESAP-NO LINE 11 POSITION 36 PROMPT NO BEEP 
      *       ON EXCEPTION YO        GO HS.
       HSA.
           OPEN I-O HES-NO.
           IF HA = "35" DISPLAY 
            "  Boya Kod Tançmlanmamçü,  Boya Tançmlayçnçz ! "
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
           DISPLAY HESAP-ADI LINE 11 POSITION 28 LOW
                 HESAP-ADI-A LINE 12 POSITION 28 LOW.
       HS24.
           DISPLAY SPACE LINE 20 ERASE EOS
            "  S_ Silme , <ENTER>_ Vazgeáme    < >"
           LINE 24 POSITION 27 LOW REVERSE.
           ACCEPT CEV LINE 24 POSITION 62 PROMPT ON EXCEPTION YO GO HS.
           IF CEV = "S" OR CEV  = "s" NEXT SENTENCE ELSE
            CLOSE HES-NO
            DISPLAY SPACE LINE 23 ERASE EOS
              " Kayçt Silinmedi  * *  Baüka Kayçt Varsa (E/e) Giriniz"
             LINE 24 POSITION 14 LOW            GO HS25.
       HS241.
           MOVE HESAP-NO1 TO HESAP-NO.
           DELETE HES-NO INVALID KEY CLOSE HES-NO
                PERFORM HATA-I  GO K1 .
       DDD.
           CLOSE HES-NO.
           DISPLAY SPACE LINE 23 ERASE EOS
             "** Kayçt Silindi ** Silinecek kayçt Varsa (E/e) Giriniz"
                LINE 24 POSITION 14 LOW.
       HS25.
           ACCEPT CEV LINE 24 POSITION 70 PROMPT.
           IF CEV = "E" OR CEV = "e" PERFORM HD26 GO HS.
           PERFORM HD26 GO K1.

      *
      *           E  K  R  A  N
      *
       EKRAN.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY 
           "Kod         Boya Adç                   
      -"                    " LINE 1 POSITION 1 CONTROL CONTROL-VALUE.
       E11.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY 
             "  Boya Kod Tançmlanmamçü,  Boya Tançmlayçnçz ! "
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
           IF YO = 1 MOVE SPACES TO HESAP-NO
              START HES-NO KEY NOT LESS THAN HESA-NO INVALID KEY
                DISPLAY "* START HATALI * " LINE 24 POSITION 25 LOW
                PERFORM HATA-I   CLOSE HES-NO        GO K1.
           IF YO = 4 MOVE SPACES TO HESAP-ADI
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
                DISPLAY "* START HATALI * " LINE 24 POSITION 25 LOW
                PERFORM HATA-I   CLOSE HES-NO        GO K1.

       E5.
           READ HES-NO NEXT AT END GO BITTI.
       E6.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE KDV-ORAN   TO Z-KDV-ORAN.
           move KDV-DAHIL  TO Z-KDV-DAHIL.
           move H-ACIKLAMA TO Z-ACIKLAMA.
           DIVIDE H-FIYAT BY 1000 GIVING Z-H-FIYAT  .
           DIVIDE FIYAT2  BY 1000 GIVING Z-FIYAT2 .
           DIVIDE FIYAT3  BY 1000 GIVING Z-FIYAT3 .
           DIVIDE FIYAT4  BY 1000 GIVING Z-FIYAT4 .
           DISPLAY HESAP-NO LINE SAT POSITION 1 LOW CONTROL
                   CONTROL-VALUE
               HESAP-ADI    LINE SAT POSITION 13 LOW
               Z-H-FIYAT    LINE SAT POSITION 30 LOW 
                Z-FIYAT2    LINE SAT POSITION 43 LOW
                Z-FIYAT3    LINE SAT POSITION 57 LOW
                IND-VAR     LINE SAT POSITION 70 LOW
               Z-KDV-ORAN   LINE SAT POSITION 74 LOW
               KDV-DAHIL    LINE SAT POSITION 80 LOW.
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
           ACCEPT CEV LINE 25 POSITION 66 PROMPT ON EXCEPTION YO GO K1.
           GO K1.

       A-EKRAN.
           PERFORM EKRAN.
       A11.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY 
            "  Boya Kod Tançmlanmamçü,  Boya Tançmlayçnçz ! "
                LINE 20 POSITION 5 REVERSE BLINK
             DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
             ACCEPT CEV LINE 24 POSITION 75      CLOSE HES-NO  GO MENU.
           IF HA = "9("
            DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
             LINE 23 POSITION 15 REVERSE BLINK
            "Programdan Äçk C:\KUAFOR>BAKIM HES-NO.DAT yaz ve <ENTER>" 
               LINE 24 POSITION 12 REVERSE 
            "veya Komut Satçrçna 'BAKIM1' yaz <ENTER>'a Dokun"
                LINE 25 POSITION 10 REVERSE
             ACCEPT CEV LINE 24 POSITION 75    CLOSE HES-NO    GO MENU.
       A4.
           MOVE 1 TO HESAP-NO.
       A5.
           READ HES-NO NEXT AT END GO A-BITTI.
       A6.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE KDV-ORAN   TO Z-KDV-ORAN.
           move KDV-DAHIL  TO Z-KDV-DAHIL.   
           move H-ACIKLAMA TO Z-ACIKLAMA.
           DISPLAY HESAP-NO LINE SAT POSITION 1 LOW CONTROL
               CONTROL-VALUE
               HESAP-ADI    LINE SAT POSITION 18 LOW
               Z-H-FIYAT    LINE SAT POSITION 43 LOW 
               Z-KDV-ORAN   LINE SAT POSITION 62 LOW
               KDV-DAHIL    LINE SAT POSITION 67 LOW
               Z-ACIKLAMA   LINE SAT POSITION 70 LOW.

           ADD 1 TO SAT.
      *    IF SAT < 24 DISPLAY SPACE LINE SAT ERASE EOS.
           IF SAT > 24 
             MOVE COLOR-NAME (1) TO FOREGROUND-COLOR
             DISPLAY SPACE  LINE 25 ERASE EOS 
                "    <ENTER>_ DôKöMe Devam ,  <Esc>_ Baüa Dînme    "
               LINE 25 POSITION 19 REVERSE CONTROL CONTROL-VALUE
              MOVE 2 TO SAT
              ACCEPT CEV LINE 25 POSITION 66 PROMPT no beep
                ON EXCEPTION YO CLOSE HES-NO GO K1
                  ELSE         GO A5.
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
           DISPLAY " " LINE 22 ERASE EOS
              "Yazçcçya Dar(A4) Kaßçt Yerleütiriniz."
                   LINE 22 POSITION 2 LOW
             "  Yazçcç Hazçrsa <ENTER>'a Dokunun  ,<Esc>_ Vazgeáme  "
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
           MOVE HESAP-NO      TO Z-HES-NO.    
      *    MOVE Y-HESAP-NO    TO ZY-HES-NO.    
           MOVE KDV-ORAN      TO Z-KDV-ORAN.
           move H-ACIKLAMA    TO Z-ACIKLAMA.
           move KDV-DAHIL  TO Z-KDV-DAHIL.
           MOVE HESAP-ADI   TO Z-HESAP-ADI
      *    MOVE HESAP-no    TO X-HESAP-NO
      *    MOVE Y-HESAP-no  TO XY-HESAP-NO
           MOVE IND-VAR TO Z-IND-VAR
           DIVIDE H-FIYAT BY 1000 GIVING Z-H-FIYAT  .
           DIVIDE FIYAT2  BY 1000 GIVING Z-FIYAT2 .
           DIVIDE FIYAT3  BY 1000 GIVING Z-FIYAT3 .
           DIVIDE FIYAT4  BY 1000 GIVING Z-FIYAT4 .
           WRITE DOKUM FROM SATIR1
      *     ADD 2 TO SAY
           IF SAY > 60 WRITE DOKUM FROM BOS   WRITE DOKUM FROM BOS
                       WRITE DOKUM FROM BOS   PERFORM BASLIK1
      *                ADD 3 TO SAY
                       GO Y5.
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
           IF YO = (15 OR 67) AND K > 1             SUBTRACT 1 FROM K
              MOVE SAYI1(K) TO Z-HES-NO HESAP-NO   HESAP-NO1
              PERFORM GORUNTU             MOVE 0 TO YO.
           IF YO = (23 OR 68) AND K NOT LESS THAN 0    ADD 1 TO K
              MOVE SAYI1(K) TO Z-HES-NO HESAP-NO   HESAP-NO1
              PERFORM GORUNTU             MOVE 0 TO YO.
       GORUNTU.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY 
              "  Boya Kod Tançmlanmamçü,  Boya Tançmlayçnçz ! "
                 LINE 20 POSITION 5 REVERSE BLINK
             DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
             ACCEPT CEV LINE 24 POSITION 75 CLOSE HES-NO   GO MENU.
           IF HA = "9("
            DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI"
               LINE 23 POSITION 15 REVERSE
           "Komut Satçrçna C:\KUAFOR>BAKIM HES-NO.DAT yaz <ENTER>'a Doku
      -"n. " LINE 24 POSITION 12 REVERSE
            " veya Komut Satçrçna C:\KUAFOR>BAKIM1 yaz <ENTER>'a dokun."
               LINE 25 POSITION 10 REVERSE
             ACCEPT CEV LINE 25 POSITION 79     CLOSE HES-NO   GO MENU.
           MOVE SPACES TO HESAP-ADI HESAP-ADI-A
           MOVE 0 TO KDV-ORAN 
           READ HES-NO RECORD KEY HESA-NO.
           CLOSE HES-NO.
           PERFORM HD.
           DISPLAY HESAP-NO1 LINE 9  POSITION 28 LOW
                   HESAP-ADI LINE 10 POSITION 28 LOW.
           
       YAN.
           IF YO = 14 OR 17 OR 27  MOVE 0 TO YO  GO H1.
           IF YO = 22 OR 19        MOVE 0 TO YO  GO H2.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *    DISPLAY "-" LINE 11 POSITION 35 LOW.

       HATA.
           DISPLAY SPACE  LINE 24 ERASE EOS.
           IF HA = "9+" or "9(" DISPLAY " YAPISAL BOZUKLUK VAR "
            LINE 24 POSITION 10 REVERSE  ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "22" DISPLAY " BU BiLGi DAHA ôNCE GiRiLDi "
            LINE 24 POSITION 10 REVERSE  ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "24" DISPLAY " DiSK FULL" LINE 24 POSITION 18 REVERSE
            ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "00" DISPLAY " òülem Baüarçlç. Enter Dokunun. " 
            LINE 24 POSITION 15 REVERSE  ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "23" DISPLAY "HES-NO DOSYASINDA KAYIT BULUNAMADI"
            LINE 24 POSITION 15 REVERSE  ACCEPT CEV LINE 24 POSITION 75.
       HATA-I.
           PERFORM HATA.
           IF HA = "00" DISPLAY "HESAP NO KAYDI BULUNAMADI" 
                          LINE 24 POSITION 10 REVERSE.
           IF HA = "23" DISPLAY "HES-NO DOSYASINDA KAYIT BULUNAMADI"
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
