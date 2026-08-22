       IDENTIFICATION DIVISION.
       PROGRAM-ID.    HESAP-NO-X.
       AUTHOR.     HASAN TURAN.
       DATE-WRITTEN. 28/5/1993.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   MASTER486SX.
       OBJECT-COMPUTER.   MASTER486SX.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT H-AKTAR ASSIGN TO RANDOM "D1.txt"
                  ORGANIZATION LINE SEQUENTIAL
                  FILE STATUS HA.
           COPY "HES-NO2.CBL".
           SELECT PRIN ASSIGN TO PRINT "PRINTER" FILE STATUS HATA-PRINT.
      *    SELECT PRIN ASSIGN TO PRINT "Y".
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-HESNO.CBL".
       FD H-AKTAR LABEL RECORD STANDARD DATA RECORD END-KAY.
       1 END-KAY.
         2             PIC XX.
         2 ANA1        PIC X(19).
         2 HES-AD      PIC X(78).
         2 ACIK        PIC X(10).
         2 AKALAN       PIC X(5).
         2 ASINIF       PIC X(4).
         2 AGRUP        PIC X(2).
         2 AGRUPD       PIC X(4).
         2 AH-KOD       PIC X(7).
         2 ADETAY1      PIC X(2).
         2 ADETAY1D     PIC X(4).
         2 ADETAY2      PIC X(2).
         2 ADETAY2D     PIC X(4).
         2 ADETAY3      PIC X(2).
         2 ADETAY3D     PIC X(3).
         2 ADETAY4      PIC X(2).
         2 ADETAY4D     PIC X(4).
       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM   PIC X(100).
       WORKING-STORAGE SECTION.
       77 HESAP-NO1     PIC X(22).
       77 ZY-HESAP-NO   PIC Z(5).
       77 AD-SOY2       PIC X(22).
       77 HATA-PRINT   PIC XX.
       1 ANA2 .
        2 ANA11       PIC X(3).
        2 F1          PIC X.
        2 ANA22       PIC X(2).
        2 F2          PIC X.
        2 ANA33       PIC X(2).
        2 F3          PIC X.
        2 ANA44       PIC X(2).
        2 F4          PIC X.
        2 ANA55       PIC X(2).
       1 ADI.
         2 AAA PIC X OCCURS 22 TIMES.
       1 GRUP-AX.
           3 GRUPX            PIC 9(6).
           3 DETAYX1          PIC 9(6).
           3 DETAYX2          PIC 9(6).
           3 DETAYX3          PIC 9(6).
           3 DETAYX4          PIC 9(6).
       77 H   PIC XX.
       77 K   PIC 99.         
       77 HA  PIC XX.
       1 ESEC.
         2 HESS-NO      PIC X(17)         OCCURS 2200 TIMES.
         2 DIZ-ADI      PIC X(60)         OCCURS 2200 TIMES.
       1 ASAYI.
         2 HESAPNO        PIC X(18)      OCCURS 200 TIMES.
         2 HESAPNOA       PIC X(5)       OCCURS 200 TIMES.
       77 N1              PIC 999.
       77 J               PIC 9999.
       77 JJ              PIC 9999.
       77 JJ2             PIC 9999.
       77 JJJ             PIC 9999.
       77 J1              PIC 9999.
       77 KK1             PIC 9999.
       77 SATI            PIC 999.
      *77 SON             PIC 9999.
       77 S-SON          PIC 9999.
       77 SONZ           PIC 999.
       77 SONA           PIC 999.
       77 SON-1          PIC 999.
       77 DON            PIC 999.
       77 DON-1          PIC 999.
       77 SONN           PIC 9999.
       77 D              PIC 999.
       77 SONZ-1         PIC 999.
       77 DONZ           PIC 999.
       77 DONZ-1         PIC 999.
       77 HESAP-NO2      PIC XXXXXXX.
       77 HESAP3         PIC 9999.
       77 HESAP-ADI1     PIC X(17).
       77 HESAP4         PIC 9999.
       77 Z-HESAP-ADI2   PIC X(5).
       77 T              PIC 9999.
       77 J2             PIC 9999.
       77 AAAA           PIC 9.
       77 K11   PIC 99.         
       77 N     PIC 99.
       77 YO    PIC 99.
       77 SW    PIC 99.
       77 SAY   PIC 999.
       77 POS2            PIC 99.
       77 E-YIL1          PIC 9999.
       77 SINIF1          PIC X(11).
       77 OKUL            PIC X(7).
       77 CEV        PIC X.
       77 SAT        PIC 99.
       77 DATE-1     PIC XX/XX/XX.
       01 TARIH.
          02 YIL     PIC 99.
          02 SILES1  PIC X.
          02 AY      PIC 99.
          02 SILES2  PIC X.
          02 GUN     PIC 99.
       77 ACIKLAMA1     PIC X(10).
       77 AKCIZ2      PIC X(99) VALUE ALL "ƒ".
       1  BOS         PIC X VALUE ALL " ".
       1  CIZ         PIC X(99) VALUE ALL "ƒ".
       77 AL          PIC X(13).
       1  BAS6        PIC X(57) VALUE ALL "=".

       1 BAS1.
      *  2 YAZ-KOD1   PIC  XX.
         2 PIC XX     VALUE "".
         2            PIC X(15) VALUE ALL " ".
         2 PIC X      VALUE "".
         2            PIC X(38) VALUE "HESAP PLANI".
       1 BAS2.
         2 PIC X(61) VALUE
        "  Hesap                                                      ".
         2 PIC X(49) VALUE "                              ".
       1 BAS3.
         2 PIC X(61)  VALUE
        "    Kod           Hesap Adç                           Oran   ".
         2 PIC X(52) VALUE " Dahil            Aáçklama ".

       1 SATIR1.
          2 Z-HES-NO         PIC X(18).
      *   2                  PIC X VALUE "-".
      *   2 ZY-HES-NO        PIC Z(4).
      *   2                  PIC X VALUE " ".
          2 Z-HESAP-ADI      PIC X(40).
          2                  PIC X VALUE " ".
          2 Z-KDV-ORAN       PIC ZZ.Z.
          2                  PIC X VALUE " ".
          2 Z-KDV-DAHIL         PIC X.
          2                  PIC X VALUE " ".
          2 Z-ACIKLAMA       PIC X(35).

       1 A.
        2 PIC X(42) VALUE "OCAK   ûUBAT  MART   NiSAN  MAYIS  HAZiRAN".
        2 PIC X(42) VALUE "TEMMUZ A¶USTOSEYLöL  EKiM   KASIM  ARALIK ".
       1 AY1 REDEFINES A.
         2 AYLAR OCCURS 12 TIMES PIC X(7). 
       COPY "RENK.CBL".
       PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON HES-NO.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           ACCEPT DATE-1 FROM DATE  MOVE DATE-1 TO TARIH  MOVE 1 TO HA.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           INITIALIZE YO HESAP-NO1.
       K1.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           MOVE ZEROES TO ADI.
           DISPLAY " " LINE 1 ERASE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY 
            "Hesap Kod:" LINE 11 POSITION 2 LOW CONTROL CONTROL-VALUE
            "Hesap Adç:" LINE 12 POSITION 2 LOW CONTROL CONTROL-VALUE
            "K.HesapAd:" LINE 14 POSITION 2 LOW CONTROL CONTROL-VALUE
            "Aáçklama :" LINE 15 POSITION 2 LOW CONTROL CONTROL-VALUE
            "    Grup :" LINE 16 POSITION 2 LOW CONTROL CONTROL-VALUE
            "Hesap Kod:" LINE 17 POSITION 2 LOW CONTROL CONTROL-VALUE.
           INITIALIZE YO .
       H1.
           PERFORM SAYFA   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY   
            " Muhasebe                                                 "
             LINE 1 POSITION 1 REVERSE CONTROL CONTROL-VALUE
             "                HESAP PLAN " LINE 1 POSITION 54 REVERSE
             CONTROL CONTROL-VALUE  SPACE LINE 22 ERASE EOS
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY CIZ LINE 23 POSITION 1 CONTROL CONTROL-VALUE
            "<F1> Ekran, <F2> Yazçcç,  <F3> Silme, <F4> Alfabetik Hesap
      -"Liste" LINE 25 POSITION 1 LOW.
           IF YO = 1  GO EKRAN.
           IF YO = 2  GO YAZICI.
           IF YO = 3  GO HS.
           IF YO = 4  GO A-EKRAN.
           IF YO = 9  GO AKTAR.
           IF YO = 52 OR 27  GO MENU.
           IF YO = 53 OR 19  MOVE 0 TO YO   GO h2.
           IF YO = 10 OR 9   MOVE 0 TO YO   GO HESAP-LISTE
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY 
            "              XXX XX XX XX XX  Formatçnda Girin
      -"     " LINE 24 POSITION 1 LOW.
      *     DISPLAY "________-____" LINE 11 POSITION 28 LOW CONTROL
      *              CONTROL-VALUE.
           ACCEPT HESAP-NO1 LINE 11 POSITION 12 NO BEEP LOW
              CONTROL CONTROL-VALUE UPDATE PROMPT ON EXCEPTION YO GO H1.
       H2.
           IF HESAP-NO1 = SPACES GO H1.
           MOVE HESAP-NO1 TO HESAP-NO.
           OPEN INPUT HES-NO.
           IF HA = "35" CLOSE HES-NO  OPEN OUTPUT HES-NO
                        CLOSE HES-NO  OPEN I-O    HES-NO.
           IF HA = "9("
            DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI"
             LINE 23 POSITION 15 REVERSE ACCEPT CEV LINE 25 POSITION 79
              CLOSE HES-NO     GO MENU.
       H4.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY  CLOSE HES-NO
            INITIALIZE HESAP-ADI HESAP-ADI-A KDV-ORAN KDV-DAHIL
             CLOSE HES-NO  GO H41.
           CLOSE HES-NO.
           PERFORM HD.
       H41A.
           DISPLAY " " LINE 23 ERASE EOS
             " <F1>_ Kayçt " LINE 25 POSITION 1 LOW.
           IF YO = 27  OR 52  MOVE 0 TO YO  PERFORM HD26  GO H1.
           IF YO = 53  MOVE 0 TO YO  GO H5.
           IF YO = 1   GO KAYIT.
           PERFORM SAYFA.
       H41.
           MOVE HESAP-NO TO HESAP-NO1.
           DISPLAY " " LINE 23 ERASE eos
           ACCEPT HESAP-ADI LINE 12 POSITION 12 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE  NO BEEP ON EXCEPTION YO  GO H41A.
       H42.
           DISPLAY " " LINE 23 ERASE EOS
              " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1  GO KAYIT.
           IF YO = 27 OR 52  MOVE 0 TO YO  GO H41.
           PERFORM SAYFA.
           IF YO = 53   MOVE 0 TO YO   GO H7.
       H5.
           DISPLAY " " LINE 23 ERASE eos
           ACCEPT HESAP-ADI-A LINE 14 POSITION 12 PROMPT LOW UPDATE
             CONTROL CONTROL-VALUE  NO BEEP ON   EXCEPTION YO  GO H42.
       H6.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H5.
           PERFORM SAYFA.
       H7.
      *    DISPLAY " " LINE 23 ERASE EOS 
      *            " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
      *    IF YO = 1  GO KAYIT.
           IF YO = 53  MOVE 0 TO YO  GO KAYIT.
           IF YO = 27 OR 52  MOVE 0 TO YO  GO H41.
      *    ACCEPT KDV-ORAN LINE 14 POSITION 28 PROMPT LOW UPDATE
      *        CONTROL CONTROL-VALUE  NO BEEP ON EXCEPTION YO GO H7.
      *H8.
      *    DISPLAY " " LINE 23 ERASE EOS.
      *    DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
      *    IF YO = 1  GO KAYIT.
      *    move KDV-ORAN TO Z-KDV-ORAN.
      *    DISPLAY Z-KDV-ORAN LINE 14 POSITION 28 LOW.
      *    IF YO = 22 MOVE 0 TO YO GO H9.
      *    IF YO = 27 OR YO = 14 MOVE 0 TO YO GO H7.
      *    ACCEPT KDV-DAHIL LINE 15 POSITION 28 PROMPT LOW UPDATE
      *       CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO GO H8.
      *H9.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 53  MOVE 0 TO YO  GO KAYIT.
           IF YO = 27 OR 14  MOVE 0 TO YO  GO H6.
           ACCEPT H-ACIKLAMA LINE 15 POSITION 12 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H7.
       H10.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 53  MOVE 0 TO YO  GO H11.
           IF YO = 52 OR 14  MOVE 0 TO YO  GO H7.
           IF YO = 27 MOVE 0 TO YO  GO H41.
           ACCEPT grup LINE 16 POSITION 12 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H10.
       H11.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 53  MOVE 0 TO YO  GO H12.
           IF YO = 52 OR 14  MOVE 0 TO YO  GO H10.
           IF YO = 27 MOVE 0 TO YO  GO H41.
           ACCEPT H-KOD LINE 17 POSITION 12  LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H11.
       H12.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 53  MOVE 0 TO YO  GO H13.
           IF YO = 52  OR 14  MOVE 0 TO YO  GO H11.
           IF YO = 27  MOVE 0 TO YO  GO H41.
           ACCEPT DETAY1 LINE 18 POSITION 12 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H12.
       H13.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 53  MOVE 0 TO YO  GO H14.
           IF YO = 52 OR 14  MOVE 0 TO YO  GO H12.
           IF YO = 27  MOVE 0 TO YO  GO H41.
           ACCEPT DETAY2 LINE 19 POSITION 12 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H13.
       H14.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 53  MOVE 0 TO YO  GO H15.
           IF YO = 52 OR 14  MOVE 0 TO YO  GO H13.
           IF YO = 27  MOVE 0 TO YO  GO H41.
           ACCEPT DETAY3 LINE 20 POSITION 12 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H14.
       H15.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 53  MOVE 0 TO YO  GO H16.
           IF YO = 52 OR 14  MOVE 0 TO YO  GO H14.
           IF YO = 27 MOVE 0 TO YO  GO H41.
           ACCEPT DETAY4 LINE 21 POSITION 12 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H15.
       H16.
           DISPLAY " " LINE 23 ERASE EOS.
           DISPLAY " <F1>_ Kayçt "  LINE 25 POSITION 1 LOW.
           IF YO = 1   GO KAYIT.
           IF YO = 53  MOVE 0 TO YO  GO KAYIT.
           IF YO = 52 OR 14  MOVE 0 TO YO  GO H15.
           IF YO = 27 MOVE 0 TO YO  GO H41.
           ACCEPT KALAN LINE 22 POSITION 12 PROMPT LOW UPDATE
               CONTROL CONTROL-VALUE NO BEEP ON EXCEPTION YO  GO H16.
       KAYIT.
           move H-ACIKLAMA TO Z-ACIKLAMA.
           DISPLAY Z-ACIKLAMA LINE 16 POSITION 12 LOW.
           DISPLAY SPACE LINE 23 ERASE EOS
            "    Kayçt Yapçlçyor.    " LINE 24 POSITION 21 REVERSE beep 
            "    Kayçt Yapçlçyor.    " LINE 25 POSITION 21 REVERSE beep.
      *    ACCEPT CEV LINE 24 POSITION 55 PROMPT
      *           ON EXCEPTION YO  MOVE 0 TO YO  GO H41.
      *    IF CEV = "I" OR CEV = "i"  CLOSE HES-NO  GO H1.
       AC2.
           OPEN I-O HES-NO.
           REWRITE HESAP-KAYIT INVALID KEY WRITE HESAP-KAYIT.
       HB22.
           CLOSE HES-NO.        PERFORM HD26.       MOVE 0 TO YO.
           GO H1.
       HD.
           move KDV-ORAN   TO Z-KDV-ORAN move KDV-DAHIL  TO Z-KDV-DAHIL.
           move H-ACIKLAMA TO Z-ACIKLAMA.
           DISPLAY SPACE LINE 23 ERASE EOS
               HESAP-ADI LINE 12 POSITION 12 LOW
             HESAP-ADI-A LINE 14 POSITION 12 LOW
              Z-ACIKLAMA LINE 15 POSITION 12 LOW 
                    grup LINE 16 POSITION 12 LOW 
                   H-KOD LINE 17 POSITION 12 LOW 
                  DETAY1 LINE 18 POSITION 12 LOW 
                  DETAY2 LINE 19 POSITION 12 LOW  
                  DETAY3 LINE 20 POSITION 12 LOW  
                  DETAY4 LINE 21 POSITION 12 LOW.
       HD26.
            DISPLAY "________________________________________"
               LINE 12 POSITION 28
             "_________" LINE 13 POSITION 28
             "______________________________" LINE 14 POSITION 28.
      *
      *    KAYIT    S i L M E
      *
       SIL.
       HS.
           DISPLAY SPACE LINE 20 ERASE EOS
            " DiKKAT ! Silme Durumundasçnçz !. Hesap Kod Giriniz."
               LINE 22 POSITION 10 reverse BLINK.
           ACCEPT HESAP-NO1 LINE 11 POSITION 28 PROMPT UPDATE NO BEEP 
             ON EXCEPTION YO  GO H1.
       HSA.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY 
             " Hesap Kod Tançmlanmamçü, Hesap Tançmlayçnçz ! "
                LINE 20 POSITION 5 REVERSE BLINK
             DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
             ACCEPT CEV LINE 24 POSITION 75  CLOSE HES-NO   GO MENU.
           IF HA = "9("
            DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
               LINE 23 POSITION 15 REVERSE BLINK
             ACCEPT CEV LINE 24 POSITION 75  CLOSE HES-NO    GO MENU.
       HS7.
           MOVE HESAP-NO1 TO HESAP-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY CLOSE HES-NO 
                PERFORM HATA-I  GO K1.
           DISPLAY HESAP-ADI LINE 12 POSITION 28 LOW
                 HESAP-ADI-A LINE 13 POSITION 28 LOW.
           CLOSE HES-NO.
       HS24.
           DISPLAY SPACE LINE 20 ERASE EOS
              "  S_ Silme , <ENTER>_ Vazgeáme    < >"
               LINE 24 POSITION 27 LOW REVERSE.
           ACCEPT CEV LINE 24 POSITION 62 PROMPT ON EXCEPTION YO  GO HS.
           IF CEV = "S" OR "s"  NEXT SENTENCE  ELSE   CLOSE HES-NO
            DISPLAY SPACE LINE 23 ERASE EOS
              " Kayçt Silinmedi  * *  Baüka Kayçt Varsa (E/e) Giriniz"
                 LINE 24 POSITION 14 LOW  GO HS25.
       HS241.
           OPEN I-O HES-NO.
           MOVE HESAP-NO1 TO HESAP-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY CLOSE HES-NO 
             PERFORM HATA-I  GO K1.
           DELETE HES-NO INVALID KEY CLOSE HES-NO
            DISPLAY SPACE LINE 23 ERASE EOS
             "** Kayçt Bulunamadç ** " LINE 23 POSITION 14 LOW.
                PERFORM HATA-I  GO hs25.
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
            "HesapKod         Hesap Adç                       Aáçklama 
      -"       " LINE 1 POSITION 1 CONTROL CONTROL-VALUE.
       E11.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY
             " Hesap Kod Tançmlanmamçü, Hesap Tançmlayçnçz ! "
                 LINE 20 POSITION 5 REVERSE BLINK
             DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
             ACCEPT CEV LINE 24 POSITION 75  CLOSE HES-NO  GO MENU.
           IF HA = "9("
             DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI"
              LINE 23 POSITION 15 REVERSE BLINK
            "Programdan Äçk C:\SBORDRO>BAKIM HESPLAN.DAT yaz ve <ENTER>" 
                 LINE 24 POSITION 12 REVERSE
             "veya BAKIM Programçnç Äalçütçrçn."
                 LINE 25 POSITION 20 REVERSE
              ACCEPT CEV LINE 24 POSITION 75  CLOSE HES-NO   GO MENU.
        E4.
           MOVE SPACES TO HESAP-NO.           MOVE 2 TO SAT.
           START HES-NO KEY NOT LESS THAN HESA-NO INVALID KEY
              DISPLAY "* START HATALI * " LINE 24 POSITION 25 LOW
              PERFORM HATA-I       CLOSE HES-NO            GO K1.
       E5.
           READ HES-NO NEXT AT END GO BITTI.
      *    ACCEPT   HESA-NO LINE 8 POSITION 1 UPDATE REVERSE.
       E6.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE HESAP-NO   TO Z-HES-NO.    
      *     MOVE Y-HESAP-NO TO ZY-HES-NO.    
           MOVE KDV-ORAN   TO Z-KDV-ORAN.
           move KDV-DAHIL  TO Z-KDV-DAHIL.
           move H-ACIKLAMA TO Z-ACIKLAMA.

           DISPLAY Z-HES-NO LINE SAT POSITION 1 LOW CONTROL
                   CONTROL-VALUE
      *        ZY-HES-NO    LINE SAT POSITION 8  LOW
               HESAP-ADI    LINE SAT POSITION 18 LOW.
      *         Z-KDV-ORAN   LINE SAT POSITION 52 LOW
      *         KDV-DAHIL    LINE SAT POSITION 57 LOW
      *         Z-ACIKLAMA   LINE SAT POSITION 52 LOW.
           ADD 1 TO SAT.
           IF SAT > 24     MOVE COLOR-NAME (1) TO FOREGROUND-COLOR
             DISPLAY SPACE  LINE 25 ERASE EOS
               "    <ENTER>_ DôKöMe Devam ,  <Esc>_ Baüa Dînme    "
                 LINE 25 POSITION 19 REVERSE CONTROL CONTROL-VALUE
             MOVE 2 TO SAT
             ACCEPT CEV LINE 25 POSITION 66 PROMPT no beep
                 ON EXCEPTION YO   CLOSE HES-NO  GO K1
                   ELSE
              GO E5.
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
            " Hesap Kod Tançmlanmamçü, Hesap Tançmlayçnçz ! "
                LINE 20 POSITION 5 REVERSE BLINK
             DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
             ACCEPT CEV LINE 24 POSITION 75 CLOSE HES-NO GO MENU.
           IF HA = "9("
            DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
             LINE 23 POSITION 15 REVERSE BLINK
            "Programdan Äçk C:\SBORDRO>BAKIM HESPLAN.DAT yaz ve <ENTER>" 
               LINE 24 POSITION 12 REVERSE 
            "veya Komut Satçrçna 'BAKIM1' yaz <ENTER>'a Dokun"
                LINE 25 POSITION 10 REVERSE
             ACCEPT CEV LINE 24 POSITION 75  CLOSE HES-NO  GO MENU.
       A4.
           MOVE 1 TO HESAP-NO.
           MOVE SPACES TO HESAP-ADI.           MOVE 2 TO SAT.
           START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
              DISPLAY "* START HATALI * " LINE 24 POSITION 25 LOW
              PERFORM HATA-I          CLOSE HES-NO         GO K1.
       A5.
           READ HES-NO NEXT AT END GO A-BITTI.
       A6.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE KDV-ORAN   TO Z-KDV-ORAN move KDV-DAHIL  TO Z-KDV-DAHIL.   
           move H-ACIKLAMA TO Z-ACIKLAMA.
           DISPLAY HESAP-NO LINE SAT POSITION 1 LOW CONTROL
               CONTROL-VALUE
      *           "-"       LINE SAT POSITION 7 LOW
      *         ZY-HES-NO   LINE SAT POSITION 8  LOW
               HESAP-ADI    LINE SAT POSITION 18 LOW
      *         Z-KDV-ORAN   LINE SAT POSITION 52 LOW
      *         KDV-DAHIL    LINE SAT POSITION 57 LOW
               Z-ACIKLAMA   LINE SAT POSITION 50 LOW.
           ADD 1 TO SAT.
           IF SAT > 24   MOVE COLOR-NAME (1) TO FOREGROUND-COLOR
             DISPLAY SPACE  LINE 25 ERASE EOS 
                "    <ENTER>_ DôKöMe Devam ,  <Esc>_ Baüa Dînme    "
               LINE 25 POSITION 19 REVERSE CONTROL CONTROL-VALUE
              MOVE 2 TO SAT
              ACCEPT CEV LINE 25 POSITION 66 PROMPT no beep
                ON EXCEPTION YO CLOSE HES-NO GO K1     ELSE   GO A5.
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
              "Yazçcçya A4 Kaßçt Yerleütiriniz."
                   LINE 22 POSITION 2 LOW
             "  Yazçcç Hazçrsa <ENTER>'a Dokunun  ,<Esc>_ Vazgeáme  "
                   LINE 25 POSITION 20 REVERSE BLINK.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           ACCEPT CEV LINE 25 POSITION 76 PROMPT ON EXCEPTION YO GO K1.
           OPEN OUTPUT PRIN.                OPEN INPUT HES-NO.
           PERFORM BASLIK1.
           DISPLAY
            "       Yazçcç DîkÅm Alçyor Bekleyiniz !!!!.........     "
                   LINE 25 POSITION 20 REVERSE BLINK.

       Y4.
           MOVE SPACES TO HESAP-NO.           MOVE 2 TO SAT.
           START HES-NO KEY NOT LESS THAN HESA-NO INVALID KEY
              DISPLAY "* START HATALI * " LINE 24 POSITION 25 LOW
              PERFORM HATA-I         CLOSE HES-NO           GO K1.
       Y5.
           READ HES-NO NEXT AT END  GO Y-BITTI.
       Y6.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE HESAP-NO      TO Z-HES-NO.    
      *    MOVE Y-HESAP-NO    TO ZY-HES-NO.    
           MOVE KDV-ORAN      TO Z-KDV-ORAN.
           move H-ACIKLAMA    TO Z-ACIKLAMA.
      *    MOVE ALT-HESAP   TO Y-HESAP-NO
           MOVE HESAP-ADI   TO Z-HESAP-ADI
      *    MOVE HESAP-no    TO X-HESAP-NO
      *    MOVE Y-HESAP-no  TO XY-HESAP-NO
           WRITE DOKUM FROM SATIR1    WRITE DOKUM FROM BOS.
           ADD 2 TO SAY
           IF SAY > 60 WRITE DOKUM FROM BOS   WRITE DOKUM FROM BOS
                       WRITE DOKUM FROM BOS   PERFORM BASLIK1   GO Y5.
           GO Y5.
       Y-BITTI.
           CLOSE HES-NO PRIN.
           DISPLAY SPACE LINE 21 ERASE EOS
              "     DôKöM BiTTi ... <ENTER> 'A DOKUNUN ...     "
                     LINE 23 POSITION 20 REVERSE BLINK.
           ACCEPT CEV LINE 25 POSITION 73 ON EXCEPTION SW  GO K1. 
           MOVE 0 TO SW.
           GO K1.

       HESAP-LISTE.
           MOVE J TO JJ        INITIALIZE J.
           DISPLAY " " LINE 24 ERASE EOS.
           MOVE 2 TO SAT   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY
            " HesapKod         Hesap Adç                         "
              LINE 2 POSITION 2  REVERSE CONTROL CONTROL-VALUE.
           OPEN INPUT HES-NO.
           IF HA = "35"   DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "  Hesap Planç Yok. Tançmlayçnçz !!!.  <ENTER> òleri "
              LINE 15 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
                   ACCEPT CEV LINE 5 POSITION 12  CLOSE HES-NO  go K1.
           if YO = 10        MOVE HESAPNO(K) TO HESAP-NO
             MOVE 4 TO N1    MOVE 1 TO N    MOVE 2 TO SAT    MOVE 0 TO J
             MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
             START HES-NO KEY NOT LESS THAN HESAP-NO INVALID KEY
              CLOSE HES-NO  PERFORM HATA-I  PERFORM K1
                   MOVE 0 TO SW  GO H1.
           IF YO = 9  MOVE 1 TO N  MOVE HESAPNOA(K) TO HESAP-ADI ADI
              MOVE 2 TO SAT MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY 
               CLOSE HES-NO  PERFORM HATA-I   PERFORM K1
               MOVE 0 TO SW YO  GO H1.
       F-OKU2.
           READ HES-NO NEXT AT END  MOVE 0 TO J  MOVE 2 TO SAT
                CLOSE HES-NO   GO FON2.
           IF HESAP-NO = SPACES  OR  HESAP-NO = "00000"  GO F-OKU2.
      *     MOVE HESAP-ADI TO ADI-K
      *     IF ADA = 4 AND AAA(1) NOT = KARSILAS(1)   MOVE 0 TO J
      *           MOVE 2 TO SAT   CLOSE HES-NO   GO FON2.
           ADD 1 TO J.
           IF J > 2199   CLOSE HES-NO    MOVE 0 TO J   MOVE 2 TO SAT
              GO FON2.
           MOVE HESAP-NO TO HESS-NO(J)   MOVE HESAP-ADI TO DIZ-ADI(J).
           GO F-OKU2.
       FON2.
           ADD 1 TO SAT J.
           IF HESS-NO(J) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥                                         "
                    LINE SAT POSITION 2  LOW
                    HESS-NO(J) LINE SAT POSITION 3  LOW
                    DIZ-ADI(J) LINE SAT POSITION 20 LOW.
        GIRA1.
           IF SAT > 23
              DISPLAY "Yîn Tuü Kullan.,     <Enter>_Seá          "
                LINE 25 POSITION 29 REVERSE   MOVE 3 TO SAT    GO FAK.
           IF HESS-NO(J) = 0                   ADD 1 TO SAT
              DISPLAY "≥                                        "
                 LINE SAT POSITION 2  low      ADD 1 TO SAT
              DISPLAY "Yîn Tuü.Kullan,     <Enter> Seá          "
                LINE SAT POSITION 2  REVERSE   MOVE 3 TO SAT   GO FAK.
           GO FON2.
        FAK.
           MOVE J TO S-SON.             ADD 1 TO S-SON.
           SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO N J.               MOVE 22 TO SONA SONZ.
           COMPUTE SON-1  = SONA - 1.
           COMPUTE SONZ-1 = SONZ - 1.   MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.    MOVE 0 TO N1.
       F3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE N1 = N + 2.
      *    DISPLAY JJJ LINE 25 POSITION 2 LOW.
       F12.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
      *    DISPLAY J  LINE 15 POSITION 1 LOW.
      *    DISPLAY SW LINE 17 POSITION 1 LOW.
           MOVE 0 TO SW YO
           DISPLAY DIZ-ADI(J) LINE N1 POSITION 20 REVERSE
              CONTROL CONTROL-VALUE 
           ACCEPT HESS-NO(J)  LINE N1 POSITION 3  UPDATE REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
               DISPLAY HESS-NO(J) LINE N1 POSITION 3  LOW
               DISPLAY DIZ-ADI(J) LINE N1 POSITION 20 LOW GO FAAA2.
           MOVE 2 TO SATI.    MOVE HESS-NO(J) TO HESAP-NO1
           MOVE DIZ-ADI(J) TO HESAP-ADI       PERFORM K1.
           DISPLAY HESAP-ADI  LINE 12 POSITION 12 LOW
           MOVE 0 TO SW YO      MOVE JJ TO J
           GO H1.

       FAAA2.
      *       52(14) Yukarç, 53(22) Aüaßç
           IF AAAA = 1 AND SW = 27     MOVE 2 TO SATI
              PERFORM K1 MOVE 0 TO SW  GO H1.
      *       DISPLAY HESAP-ADI LINE K11 POSITION 58 LOW
           IF SW = 27  MOVE 2 TO SATI
              PERFORM K1  MOVE 0 TO SW YO
              MOVE JJ TO J       MOVE 0 TO SW YO        GO H1.
           IF SW = 53 AND HESS-NO(J) = SPACES   GO F3.
           IF SW = 13 AND HESS-NO(J) = SPACES   MOVE 2 TO SATI
              MOVE 0 TO SW YO   GO H1.
           IF SW = 67 GO FYUK-PEC2.
           IF SW = 68 AND J < 2165  MOVE 0 TO SW  GO FAS-PEC2.

           IF SW = 52 AND N1 = 3 AND J NOT = 1 MOVE 2 TO SAT
              SUBTRACT 1 FROM J GIVING T       MOVE T TO J
              PERFORM YUK 22 TIMES             MOVE T TO J    GO F3.
           IF SW = 52  GO FYUKARI2.
           IF SW = 53  AND  N1 = 24  MOVE 2 TO SAT
              SUBTRACT 21 FROM J     PERFORM FON2 22 TIMES    GO F3.
           IF SW = 53  GO FASAGI2.
      *    IF SW = 13  MOVE 2 TO SATI          PERFORM K1
      *       MOVE HESS-NO(J) TO HESAP-NO2 HESAP-NO
      *       DISPLAY HESAP-NO2 LINE K11 POSITION 1 LOW
      *               HESAP-ADI LINE K11 POSITION 17    GO H1.
           GO F12.
**************
       FYUK-PEC2.
           IF J < 23    MOVE 2 TO SAT N   MOVE 1 TO T J
              PERFORM YUK 22 TIMES   MOVE T TO J  MOVE 1 TO N  GO F3.
           MOVE 2 TO SAT N  SUBTRACT 22 FROM J GIVING T   MOVE T TO J
           PERFORM YUK 22 TIMES MOVE T TO J  MOVE 1 TO N    GO F3.

       FAS-PEC2.
           MOVE 2 TO SAT MOVE J TO T MOVE S-SON TO J
           PERFORM YUK 22 TIMES
           ADD 22 TO T  MOVE 0 TO SW YO.  MOVE T TO J    GO F3.

       FASAGI2.
           IF N > SON-1  MOVE SONA TO N  ELSE    ADD 1 TO N J.
           GO F3.
       FYUKARI2.
           IF N < 2   MOVE 1 TO N   ELSE    SUBTRACT 1 FROM N J.
           GO F3.
       FYUKARI.
           MOVE J TO J2.    ADD 22 TO J2
           IF HESS-NO(J2) = SPACES GO F12.
       YUK.
           ADD 1 TO SAT.
           IF HESS-NO(J) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥                                         "
                    LINE SAT POSITION 2  LOW
                    HESS-NO(J) LINE SAT POSITION 3  LOW
                    DIZ-ADI(J) LINE SAT POSITION 20 LOW.
           ADD 1 TO J.      MOVE J TO S-SON.

       BASLIK1.
           WRITE DOKUM FROM BAS1.         WRITE DOKUM FROM BAS2.
           WRITE DOKUM FROM BAS3.         WRITE DOKUM FROM AKCIZ2.
           MOVE 4 TO SAY.

       SAYFA.
           IF YO = 15    MOVE HESAP-NO1 TO Z-HES-NO HESAP-NO  
             PERFORM GORUNTU             MOVE 0 TO YO.
           IF YO = 23    MOVE HESAP-NO1 TO Z-HES-NO HESAP-NO  
             PERFORM GORUNTU             MOVE 0 TO YO.
       AKTAR.
      *     Aktarma iáin kullançldç.
           OPEN OUTPUT HES-NO.           CLOSE HES-NO.
           OPEN INPUT H-AKTAR.           OPEN I-O HES-NO.
       AKP.
           READ H-AKTAR NEXT AT END  GO AA2.
           IF ANA1 < 100 OR  > 999   GO AKP.
           MOVE ANA1    TO ANA2 INITIALIZE F1 F2 F3 F4
          MOVE ANA2    TO HESAP-NO
           MOVE HES-AD  TO HESAP-ADI HESAP-ADI-A
           MOVE ACIK    TO HACIK 
           MOVE AKALAN  TO KALAN 
           MOVE ASINIF  TO SINIF 
           MOVE AH-KOD  TO H-KOD
           MOVE AGRUP   TO GRUP 
           MOVE ADETAY1 TO DETAY1 
           MOVE ADETAY2 TO DETAY2 
           MOVE ADETAY3 TO DETAY3 
           MOVE ADETAY4 TO DETAY4 

      *    MOVE GRUPX   TO GRUP
      *    MOVE DETAYX1 TO DETAY1 
      *    MOVE DETAYX2 TO DETAY2 
      *    MOVE DETAYX3 TO DETAY3 
      *    MOVE DETAYX4 TO DETAY4 
           DISPLAY HES-AD LINE 2  REVERSE.
           DISPLAY AGRUP   LINE 3  REVERSE.
           DISPLAY AH-KOD LINE 4 REVERSE..
           DISPLAY ADETAY1 LINE 5  REVERSE.
           DISPLAY ADETAY2 LINE 6  REVERSE.
      *     ACCEPT  ADETAY3 LINE 7  REVERSE UPDATE
           REWRITE HESAP-KAYIT INVALID KEY WRITE HESAP-KAYIT.
           GO AKP.
       AA2.
           CLOSE HES-NO.           CLOSE H-AKTAR.
           GO K1.
       GORUNTU.
           OPEN INPUT HES-NO.
           IF HA = "35" DISPLAY 
              " Hesap Kod Tançmlanmamçü, Hesap Tançmlayçnçz ! "
                 LINE 20 POSITION 5 REVERSE BLINK
             DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 25 REVERSE
             ACCEPT CEV LINE 24 POSITION 75   CLOSE HES-NO   GO MENU.
           IF HA = "9("
            DISPLAY "HES-NO òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
             LINE 23 POSITION 15 REVERSE
           "Komut Satçrçna C:\SBORDRO>BAKIM HESPLAN.DAT yaz <ENTER>'a Do
      -"kun" LINE 24 POSITION 12 REVERSE
           " veya Komut Satçrçna C:\SBORDRO>BAKIM1 yaz <ENTER>'a dokun"
             LINE 25 POSITION 10 REVERSE
             ACCEPT CEV LINE 25 POSITION 79   CLOSE HES-NO    GO MENU.
           INITIALIZE HESAP-ADI HESAP-ADI-A  KDV-ORAN 
           READ HES-NO RECORD KEY HESA-NO.
           CLOSE HES-NO.
           PERFORM HD.
           DISPLAY Z-HES-NO LINE 11 POSITION 28 LOW
                  HESAP-ADI LINE 12 POSITION 28 LOW.
       YAN.
           IF YO = 14 OR 17 OR 27 MOVE 0 TO YO  GO H1.
           IF YO = 22 OR 19       MOVE 0 TO YO  GO H2.
      *     MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *     DISPLAY " " LINE 23 ERASE EOS.
      *     ACCEPT Y-HESAP-NO LINE 11 POSITION 37 NO BEEP LOW
      *      CONTROL CONTROL-VALUE UPDATE PROMPT ON EXCEPTION YO GO YAN.

       HATA.
           DISPLAY SPACE  LINE 24 ERASE EOS.
           IF HA = "9+" DISPLAY "YAPISAL BOZUKLUK VAR"
                         LINE 24 POSITION 10 REVERSE
              ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
                         LINE 24 POSITION 10 REVERSE 
              ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "24" DISPLAY "DiSK FULL" LINE 24 POSITION 18 REVERSE
                ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "00" DISPLAY " òülem Baüarçlç. Enter Dokunun. " 
                          LINE 24 POSITION 15 REVERSE
            ACCEPT CEV LINE 24 POSITION 75.
           IF HA = "23" DISPLAY "HES-NO DOSYASINDA KAYIT BULUNAMADI" 
                           LINE 24 POSITION 15 REVERSE
            ACCEPT CEV LINE 24 POSITION 75.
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
           IF YO = 1 GO H1.
           IF YO = 2 GO MENU.
       MENU.
           EXIT PROGRAM.