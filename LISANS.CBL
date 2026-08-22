      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.     LISANS-X.
       AUTHOR.      HASAN TURAN.
       DATE-WRITTEN. 01/11/1992.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.     PLEXUS-P75.
       OBJECT-COMPUTER.     PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       COPY "SIC-LIS1.CBL".
       COPY "BILGI1.CBL".
       COPY "BASLIK1.CBL".
       COPY "DEFTER1.CBL".
       COPY "BRANS1.CBL".
      *COPY "VERGI1.CBL".
       COPY "KLUP1.CBL".

           $SET IDXFORMAT"4".
       COPY "LISANS1.CBL".

      *    SELECT PRIN ASSIGN TO PRINT "PRINTER" FILE STATUS HATA-PRINT.
           SELECT PRIN ASSIGN TO PRINT "Y".
      *COPY "NET1.CBL".
       DATA DIVISION.
       FILE SECTION.
      *COPY "FD-LISANS".
       COPY "FDSICLIS.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-BASLIK.CBL".
       COPY "FD-DEFTE.CBL".
       COPY "FD-KLUP.CBL".
      *COPY "FD-VERGI.CBL".
      *COPY "FD-NET.CBL".
       COPY "FD-BRANS.CBL".
       COPY "FD-LISANS.CBL".

       FD PRIN  LABEL RECORD STANDARD DATA RECORD DOKUM.
       01 DOKUM PIC X(160).
       WORKING-STORAGE SECTION.
       1 ADI-K.
         2 KARSILAS      PIC X     OCCURS 25 TIMES.
       1 ZSEC.
         2 DEG1          PIC X(12) OCCURS 700 TIMES.
       1 KLUP-DIZI.
         2 DEG-F         PIC X(10) OCCURS 500 TIMES.
         2 DIZ-KLUP      PIC X(25) OCCURS 500 TIMES.
       1 ZSEC2.
         2 DEG2          PIC Z(4)  OCCURS 700 TIMES.
       1 ASAYI2.
         2 SAYI11        PIC 9(4)  OCCURS 700 TIMES.
       1 TARIH-Z.
         2 Z-O-GUN       PIC ZZ    OCCURS 300 TIMES.
         2 Z-O-AY        PIC ZZ    OCCURS 300 TIMES.
         2 Z-O-YIL       PIC ZZZZ  OCCURS 300 TIMES.
         2 D-O-GUN       PIC 99    OCCURS 300 TIMES.
         2 D-O-AY        PIC 99    OCCURS 300 TIMES.
         2 D-O-YIL       PIC 9999  OCCURS 300 TIMES.
         2 D-NEREDEN     PIC X(14) OCCURS 300 TIMES.
         2 D-KLUP-KOD2   PIC X(10) OCCURS 200 TIMES.
         2 DIZ-RENK      PIC X(13) OCCURS 700 TIMES.
         2 DIZ-BRANS     PIC X(13) OCCURS 700 TIMES.
         2 D-BRANS33     PIC 9(4)  OCCURS 700 TIMES.
         2 Z-BRANS       PIC Z(4)  OCCURS 700 TIMES.
         2 D-ISLEM       PIC X(3)  OCCURS 300 TIMES.
         2 D-ACIKLAMA   PIC X(29) OCCURS 300 TIMES.

       1 DIZ-AD-SOY.
         2 DIZ-SOY       PIC X(16) OCCURS 700 TIMES.
         2 DIZ-AD        PIC X(14) OCCURS 700 TIMES.

       77 HATA-PRINT     PIC XX.
       77 K              PIC 9999.
       77 Z-SAYFA1       PIC 9999.
       77 J-1            PIC 9999.
       77 SAT4           PIC 9999.
       77 SAT11          PIC 9999.
       77 S-SON          PIC 9999.
       77 Z              PIC 9999.
       77 L              PIC 9999.
       77 T              PIC 9999.
       77 TT             PIC 9999.
       77 J3             PIC 9999.
       77 SATIR          PIC 9999.
       77 SATIR2         PIC 9999.
       77 SATIR3         PIC 9999.
       77 SATIR4         PIC 9999.
       77 SATIR5         PIC 9999.
       77 BAS-SATIR      PIC 9999.
       77 SATIR-SAYISI   PIC 9999.
       77 SAYFA1         PIC 9999.
       77 AA             PIC 9.
       77 AAAA           PIC 9.
       77 GEL            PIC 9999.
       77 LISANS-AY      PIC 99.
       77 LISANS-GUN     PIC 99.
       77 LISANS-YIL     PIC 9999.
       77 K1             PIC 9999.
       77 J              PIC 9999.
       77 JJ             PIC 9999.
       77 JJJ            PIC 9999.
       77 JJJJ           PIC 9999.
       77 JJJJJ          PIC 9999.
       77 KKKKK          PIC 9999.
       77 GOS1           PIC 9999.
       77 Z-GOS1A        PIC 9999.
       77 J2             PIC 9999.
       77 BB             PIC 99.
       77 BRANS-NO1      PIC ZZZZ.
       77 BRANS4         PIC 9999.
       77 SON-SAYAC      PIC 999.
       77 SON            PIC 999.
       77 SON-1          PIC 99.
       77 DON            PIC 99.
       77 DON-1          PIC 99.
       77 SONZ           PIC 99.
       77 SONZ-1         PIC 99.
       77 DONZ           PIC 99.
       77 DONZ-1         PIC 99.
       77 Z-KLUP-ADI     PIC X(18).
       77 KLUP-ADI1      PIC X(23).
       77 BRANS-ADI1     PIC X(8).
       77 KLUP-NO1       PIC X(6).
       77 SAT            PIC 999.
       77 SATI           PIC 999.
       77 NEY            PIC 99.
       77 KIMLIK-NO1     PIC 9(4).
       77 AD-SOY2        PIC X(22).
       1 ADI.
          2 AAA           PIC X     OCCURS 22 TIMES.
       77 H               PIC XX.
       77 I               PIC 999.
       77 HA              PIC XX.
       77 N               PIC 99.
       77 YO              PIC 99.
       77 SW              PIC 99.
       77 SAY              PIC 99.
       77 SAY1             PIC 99.
       77 Z-AY             PIC ZZ.
       77 S-SIRA-NO1       PIC X(12).
       77 CEV              PIC X.
       77 Z-SIRA-NO        PIC Z(3).
       77 AL               PIC X(13).
       77 DATE-1           PIC X(6).
       1 TARIH REDEFINES   DATE-1.
          2 T1-YIL         PIC 9(2).
          2 T-AY           PIC 9(2).
          2 T-GUN          PIC 9(2).
       1 T-YIL.
          2 TX-YIL1        PIC 9(2).
          2 TX-YIL2        PIC 9(2).

       1 BOS               PIC X VALUE ALL " ".
       1 BAS-1.
         2 PIC X(24)  VALUE "No Adç     Soyadç       ".
         2 PIC X(60)  VALUE 
           "    Branü    Lisans No     Nereden Verildi  Ver.Tarih ".

       1 CIZ         PIC X(80) VALUE ALL "ƒ".

       1 BAS1.
         2 PIC XX     VALUE "".
         2            PIC X(13) VALUE "           : ".
         2 LISANS1    PIC X(25).
         2            PIC X(18) VALUE ALL " ".
         2 Z-BASLIK1  PIC X(30).

       1 BAS2.
         2              PIC X(13) VALUE "           : ".
         2 LISANS2      PIC X(25).
         2              PIC X(18) VALUE ALL " ".
         2 Z-BASLIK2    PIC X(30).
         2              PIC X(41) VALUE ALL " ".
         2              PIC X(13) VALUE "Branü      : ".
         2 Z-BRANS-ADI  PIC X(20).

       1 BAS3.        
         2             PIC X(13) VALUE "           : ".
         2 LISANS3     PIC X(25).
         2             PIC X(19) VALUE ALL " ".
         2 PIC X(28)   VALUE " SPORCU KAYITLARI ".
         2             PIC X(10) VALUE ALL " ".
         2 Z-GUN       PIC ZZ.
         2             PIC X VALUE ".".
         2 Z-AYAD      PIC X(7).
         2             PIC X VALUE ".".
         2 Z-YIL       PIC X(4).
         2             PIC X(17) VALUE ALL " ".
         2             PIC X(13) VALUE "           : ".
         2 YER         PIC X(20).

       1 BAS4.
         2       PIC X(4)  VALUE "Sçra".
         2       PIC X(24) VALUE ALL " ".

       1 BAS5.
         2  PIC X(4) VALUE "No  ".
         2 PIC X(25) VALUE " Adç         Soyadç      ".
         2 PIC X(20) VALUE " KulÅp              ".

       1 BAS6           PIC X(158) VALUE ALL "=".

       1 SATIR1.
          2 Z-SIRA-NO1      PIC Z(3).
          2                 PIC XX VALUE "  ".
          2 Z-AD            PIC X(11).
          2                 PIC X VALUE " ".
          2 Z-SOY           PIC X(11).
          2                 PIC X VALUE  " ".
          2 KLUPI           PIC X(21).
          2                 PIC X VALUE " ".
          2 Z-SEANS         PIC ZZ.Z.
          2                 PIC XXX VALUE "  ".
          2 Z-GOS-TUT       PIC ZZZZ,ZZZ,ZZZ.
          2 PIC X           VALUE " ".
          2 Z-ZAM           PIC Z,ZZZ,ZZZ.
       1 BAS11.
          2 PIC XX          VALUE "M".
      *   2 PIC X(8)        VALUE "Branü : ".  
          2 Z-BRANS-ADI1    PIC X(19).
          2 PIC X(6)        VALUE ALL " ".
          2 Z-BASLIK11      PIC X(30).
          2 PIC X(7)        VALUE ALL " ".
          2 LISANS11        PIC X(19).
       1 BAS21.
      *  2          PIC X(5) VALUE "Yer: ".
         2 YER1            PIC X(19).
         2 PIC X(6) VALUE ALL " ".
         2 Z-BASLIK21      PIC X(30).
         2 PIC X(7) VALUE ALL " ".
         2 LISANS21      PIC X(19).
       1 BAS31.        
         2 Z-GUN1          PIC ZZ.
         2 PIC X VALUE ".".
         2 Z-AYAD1         PIC X(7).
         2 PIC X VALUE ".".
         2 Z-YIL1          PIC X(4).
         2 PIC X(6) VALUE ALL " ".
         2 PIC X VALUE "".
         2 PIC X(40) VALUE "                      ".
       1 BAS41.
         2 PIC X(4)  VALUE "Sçra".
         2 PIC X(26) VALUE ALL " ".
         2 PIC X(15) VALUE "               ".
       1 BAS51.
         2 PIC X(4)  VALUE " No ".
         2 PIC X(26) VALUE "  Adç          Soyadç     ".
         2 PIC X(15)  VALUE "       KulÅp".
       1 BAS61           PIC X(80) VALUE ALL "=".
       1 A.
         2 PIC X(42) VALUE "OCAK   ûUBAT  MART   NiSAN  MAYIS  HAZiRAN".
         2 PIC X(42) VALUE "TEMMUZ A¶USTOSEYLöL  EKiM   KASIM  ARALIK ".

       1 AY1 REDEFINES A.
         2 AYLAR OCCURS 12 TIMES PIC X(7).
       COPY "RENK.CBL".
       LINKAGE SECTION.
       77 DEMO PIC 99.
       PROCEDURE DIVISION USING DEMO.
       DECLARATIVES.
       YO1 SECTION 49. 
           USE AFTER STANDARD ERROR PROCEDURE ON SIC-LIS KLUP
               LISANS BRANS PRIN DEFTER BILGI BASLIK.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       K.
           ACCEPT DATE-1 FROM DATE.
           MOVE DATE-1 TO TARIH.
           MOVE T-AY   TO Z-AY LISANS-AY     MOVE 19    TO TX-YIL1.
           MOVE T1-YIL TO TX-YIL2.           MOVE T-GUN TO LISANS-GUN.
           MOVE 6      TO BAS-SATIR.         MOVE 17    TO SATIR-SAYISI

           OPEN INPUT BASLIK.
           READ BASLIK NEXT AT END GO K1A.
       K1A. 
           CLOSE BASLIK.

           OPEN INPUT BILGI.
       K1B.
           READ BILGI NEXT AT END GO K1C.
           GO K1B.
       K1C.
           CLOSE BILGI.
           MOVE CAL-AY  TO T-AY .
           MOVE CAL-YIL TO T-YIL  Z-YIL    LISANS-YIL.
           MOVE IL-KOD  TO IL-NO IL-KLUP-NO.
 
           MOVE BASLIK1 TO Z-BASLIK1 Z-BASLIK11.
           MOVE BASLIK2 TO Z-BASLIK2 Z-BASLIK21.
   
           OPEN INPUT SIC-LIS.
           IF HA = "35" DISPLAY SPACES LINE 24 ERASE EOS
              " SIC-LIS òSòMLò DOSYA HENöZ YOK ! BòLGò GòRòûò YAPINIZ. " 
                      LINE 24 POSITION 20 REVERSE
                 CLOSE SIC-LIS OPEN OUTPUT SIC-LIS
                 CLOSE SIC-LIS OPEN I-O    SIC-LIS
                 CLOSE SIC-LIS
                 GO SON4.
           CLOSE SIC-LIS.

           OPEN INPUT SIC-LIS.
           MOVE 0 TO J.
           START SIC-LIS KEY NOT LESS THAN SIC-LIS-KEY INVALID KEY
                 GO HATA.
       S-OKU4.
           READ SIC-LIS NEXT AT END MOVE 1 TO J CLOSE SIC-LIS GO SON4.
           ADD 1 TO J.
           MOVE S-SIRA-NO TO DEG1(J).
           MOVE S-SOY     TO DIZ-SOY(J).
           MOVE S-AD      TO DIZ-AD(J).
           GO S-OKU4.
       SON4.   

       K1.
           MOVE 0 TO YO SW BB.
           INITIALIZE ADI.       INITIALIZE DIZ-AD-SOY.
           INITIALIZE TARIH-Z.
***************
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
      *    SET INTENSITY-LOW  TO TRUE
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
       H3.
           DISPLAY " " LINE 1 POSITION 1 ERASE CONTROL CONTROL-VALUE.
      *    DISPLAY BASLIK3 LINE 2 POSITION 1 ERASE CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY
            "     Sporcu Kod :      " LINE 1 POSITION 1  LOW
              CONTROL CONTROL-VALUE
            "            Adç :      " LINE 2 POSITION 1  LOW
            "         Soyadç :      " LINE 3 POSITION 1  LOW
            "       Cinsiyet : _ (E/B)" LINE 4 POSITION 1  LOW
            "Doßum Yer :      " LINE 1 POSITION 41 LOW
            "    Doßum Tarih :      " LINE 2 POSITION 41 LOW
            "   òl Lisans No :      " LINE 3 POSITION 41 LOW.
      *     "Bîlge Lisans No :      " LINE 4 POSITION 41 LOW.
       H2.
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY
            "              Branü           òülem   KlÅp Kod            
      -"                     "
              LINE 5 POSITION 1 REVERSE CONTROL CONTROL-VALUE
            " Tarih        Kod / Adç       TÅrÅ     / Adç          Aáçkl
      -"ama                  "
              LINE 6 POSITION 1 REVERSE CONTROL CONTROL-VALUE
           IF DEMO = 1 DISPLAY "DEMO PROGRAM" LINE 6 POSITION 67 REVERSE
              CONTROL CONTROL-VALUE.
******************
           MOVE 0 TO SW.
       H1.
           MOVE 0 TO NEY AAAA SW YO.
           MOVE SPACES TO S-SIRA-NO1 S-SIRA-NO.
       KARAR.
           IF SW = 52 OR SW = 27 GO MENU.
      *    PERFORM SAYFA.
           IF SW = 10 MOVE S-SIRA-NO1 TO S-SIRA-NO MOVE 3 TO NEY
              GO SIRA-NO.
           IF SW = 68 ADD 1 TO J          PERFORM SAYFA.
           IF SW = 67 SUBTRACT 1 FROM J   PERFORM SAYFA.
           IF SW = 9 GO SIRA-NO.
           IF SW = 8 GO SIRA-NO.
           IF SW = 3 GO HS.
       SIRA-GIR.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.     MOVE 0 TO AAAA.
           DISPLAY
           "<F8> Soyad Sçralç Sporcu, <F9> Ad Sçralç Sporcu, <F10> Kod S
      -"çralç Sporcu Liste"   LINE 25 POSITION 1 LOW
      *    "<F6> KulÅp Listesi ,<Pg Down> Sonraki Sporcu,<Pg Up>Bir
      *"înceki Kayçt"  LINE 25 POSITION 1 LOW
           IF SW = 10 MOVE S-SIRA-NO1 TO S-SIRA-NO MOVE 4 TO NEY
              GO SIRA-NO.
           ACCEPT S-SIRA-NO1 LINE 1 POSITION 19 PROMPT NO BEEP
                  update LOW ON EXCEPTION SW GO KARAR.
           MOVE S-SIRA-NO1 TO S-SIRA-NO ISLEM-NO ISLEM-NO1.
           IF S-SIRA-NO = SPACES GO SSS.
       HB3.
           IF DEMO = 0 GO HB31.
           IF DEMO = 1 AND ( S-SIRA-NO = 1 OR S-SIRA-NO = 2 OR
                     S-SIRA-NO = 3) NEXT SENTENCE
                    ELSE
             GO SIRA-GIR.
       HB31.
           OPEN INPUT SIC-LIS.
       HB4.
           MOVE IL-KOD  TO IL-NO.
           READ SIC-LIS RECORD KEY SIC-LIS-KEY INVALID KEY CLOSE SIC-LIS
                MOVE SPACES TO S-AD S-SOY KLUP-KOD CINSIYET
                MOVE 0 TO AA GO SSS.
           DISPLAY S-SIRA-NO LINE 1 POSITION 19 LOW
                        S-AD LINE 2 POSITION 19 LOW
                       S-SOY LINE 3 POSITION 19 LOW
                    CINSIYET LINE 4 POSITION 19 LOW
                   DOGUM-YER LINE 1 POSITION 55 LOW

                    BABA-ADI LINE 1 POSITION 69 LOW
                   DOGUM-GUN LINE 2 POSITION 61 LOW
                    DOGUM-AY LINE 2 POSITION 64 LOW 
                   DOGUM-YIL LINE 2 POSITION 67 LOW
                     GSGM-NO LINE 3 POSITION 61 LOW.
      *           BOLGE-NO LINE 4 POSITION 61 LOW.
           MOVE CINSIYET TO L-CINS.
      *    ACCEPT L-CINS LINE 20 UPDATE.
           CLOSE SIC-LIS.

           MOVE KLUP-KOD TO KLUP-NO KLUP-KOD2.

      *    PERFORM KLUP THRU KLUP1.
      *    DISPLAY KLUP-KOD LINE 4 POSITION 19 LOW
      *            KLUP-ADI LINE 4 POSITION 38 LOW.
       HB4A.
           IF DEMO = 0 GO SSS3.
           IF DEMO = 1 AND ( S-SIRA-NO1 = 1 OR S-SIRA-NO1 = 2 OR
                     S-SIRA-NO1 = 3)   NEXT SENTENCE
                         ELSE
             GO SIRA-GIR.
       SSS3.
           GO ACIL.
       SSS.
           IF SW = 10 MOVE 5 TO NEY GO SIRA-NO.
           DISPLAY
            "<F10> Alfabetik Sporcu Liste, <Pg Down> Sonraki Sporcu,<Pg
      -"Up> ônceki Sporcu   " LINE 25 POSITION 1 REVERSE.
           ACCEPT S-AD LINE 2 POSITION 19 PROMPT NO BEEP ON
                  EXCEPTION SW GO SIRA-GIR.
      *    IF S-AD EQUAL SPACES GO H1.
           MOVE S-AD TO ADI.           MOVE 1 TO K.
           PERFORM BUYUK 15 TIMES.
           MOVE ADI TO S-AD.
           DISPLAY S-AD LINE 2 POSITION 19.
           IF DEMO = 0 GO SS1.
           IF DEMO = 1 AND ( S-SIRA-NO1 = 1 OR S-SIRA-NO1 = 2 OR
                     S-SIRA-NO1 = 3)    NEXT SENTENCE
                       ELSE
              GO SIRA-GIR.
       SS1.
           DISPLAY
            "<F10> Soyad Sçralç Personel Liste, <Pg Down> Sonraki Kayçt,
      -" <Pg Up> ônceki Kayçt " LINE 25 POSITION 1 REVERSE.
           ACCEPT S-SOY LINE 3 POSITION 19 PROMPT NO BEEP ON
                  EXCEPTION SW GO SSS.

           IF S-SOY EQUAL SPACES GO SSS.
           MOVE S-SOY TO ADI.       MOVE 1   TO K.
           PERFORM BUYUK 18 TIMES.  MOVE ADI TO S-SOY.
           DISPLAY S-SOY LINE 3 POSITION 19.
           IF S-SIRA-NO = SPACES GO SSS.
           IF AA = 0   NEXT SENTENCE   ELSE   GO SICIL-AC.

       CINS.
           DISPLAY
            "                                                           
      -"                      " LINE 25 POSITION 1 REVERSE.
           ACCEPT CINSIYET LINE 4 POSITION 19 PROMPT NO BEEP ON
                  EXCEPTION SW GO SSS.
           IF CINSIYET = 0 GO CINS.
           IF CINSIYET = "E" OR "e" or "b" or "B" OR "K" OR "k" 
                 NEXT SENTENCE   ELSE    GO CINS.
           IF AA = 0  PERFORM KAYIT1  GO HH1.

       SICIL-AC.
           OPEN INPUT SIC-LIS.
           START SIC-LIS KEY EQUAL S-ADSOY INVALID KEY
             DISPLAY "  Aranan Kiüi Bulunamadç .  ENTER ' a Basçnçz. "
                 LINE 24 POSITION 28 LOW BLINK
                   ACCEPT CEV LINE 24 POSITION 60
                   CLOSE SIC-LIS
                   GO H1.
       SSS1.
           READ SIC-LIS NEXT AT END GO HATA-S.
           MOVE S-SIRA-NO TO ISLEM-NO S-SIRA-NO1 ISLEM-NO1.
           DISPLAY ISLEM-NO LINE 1 POSITION 19.
           MOVE CINSIYET TO L-CINS.
           CLOSE SIC-LIS.

       HH1.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
       KARA.
           IF SW = 27 OR SW = 52 GO SIRA-GIR.
           IF SW = 10 GO KLUP-LISTE.
           IF SW = 9  GO KLUP-LISTE.
           IF SW = 53 MOVE 0 TO SW PERFORM KLUP THRU KLUP1 GO H51.
      *    PERFORM SAYFA.
       H5.
      *    MOVE 0 TO AAAA 
      *    IF SW = 7 GO KLUP-LISTE.
      *    IF SW = 53 MOVE 0 TO SW GO H51.
      *    PERFORM SAYFA.
      *    DISPLAY " " LINE 22 ERASE EOS
      *     "         KulÅp Kod Giriniz     " LINE 23 POSITION 25
      *      REVERSE
      *    " <F6> Sçralç KulÅp Listesi ,<Pg Down> Bir sonraki Kayçt ,<Pg
      *" Up>Bir înceki Kayçt"  LINE 25 POSITION 1 REVERSE.
      *    MOVE SPACES TO KLUP-ADI.
      *    ACCEPT KLUP-KOD LINE 4 POSITION 19 NO BEEP PROMPT UPDATE
      *       LOW ON EXCEPTION SW GO KARA.
       H51.
      *    MOVE KLUP-KOD TO KLUP-NO KLUP-KOD2
      *    PERFORM KLUP THRU KLUP1.
           IF AA = 1 PERFORM KAYIT1 GO ACIL.
       LISANS-DIZI.
           MOVE 0 TO JJJJ.

***********************************************************************

       ACIL.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 7 ERASE EOS CONTROL CONTROL-VALUE.

           INITIALIZE DIZ-AD-SOY.       INITIALIZE TARIH-Z.
           OPEN INPUT LISANS.
           MOVE 1 TO I-SAYAC J SON-SAYAC I.
           IF HA = "35" CLOSE LISANS OPEN OUTPUT LISANS
                        CLOSE LISANS OPEN I-O    LISANS
              DISPLAY SPACE SIZE 79 LINE 25 POSITION 1   GO AK.

           START LISANS KEY NOT LESS THAN ISLEM-NO INVALID KEY
                   MOVE VER-GUN TO D-O-GUN(1)
                   MOVE VER-AY  TO D-O-AY(1)
                   MOVE VER-YIL TO D-O-YIL(1)
             DISPLAY "  " LINE 7 ERASE EOS CONTROL CONTROL-VALUE
                 " YENò KAYIT " LINE 25 POSITION 30 REVERSE
                 MOVE 0 TO AA      CLOSE LISANS
             GO AK.

           MOVE BAS-SATIR TO SATIR.
           COMPUTE SAT4 = SATIR + 1.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
       S-OKU2.
           READ LISANS NEXT AT END  GO DEVAM.
           MOVE 1 TO AA.
      *    DISPLAY I LINE 12 POSITION 1 LOW.
           IF I > 200  GO DD2.
           IF ISLEM-NO = S-SIRA-NO1  NEXT  SENTENCE  ELSE  GO DD2.
       I-OKU.
           MOVE I-SAYAC         TO I.
           MOVE VER-GUN         TO Z-O-GUN(I)       D-O-GUN(I)
           MOVE VER-AY          TO Z-O-AY(I)        D-O-AY(I)
           MOVE VER-YIL         TO D-O-YIL(I)       Z-O-YIL(I)
           MOVE BRANS33         TO D-BRANS33(I)     Z-BRANS(I)
           MOVE I               TO SON-SAYAC.
      *    MOVE NEREDEN-VERILDI TO D-NEREDEN(I)
           MOVE ACIKLAMA       TO D-ACIKLAMA(I)
           MOVE ISLEM           TO D-ISLEM(I)
           MOVE KLUP-KOD2       TO D-KLUP-KOD2(I) KLUP-KOD KLUP-NO.
           PERFORM KLUP THRU KLUP1.
           MOVE KLUP-ADI TO DIZ-KLUP(I).

           DISPLAY DIZ-KLUP(I) LINE 4 POSITION 55 LOW.
           MOVE    BRANS33 TO BRANS-NO.
           PERFORM BRANS THRU BRANS1.
           MOVE BRANS-ADI TO BRANS-ADI1 DIZ-BRANS(I).
*************
           GO S-OKU2.
       DEVAM.
       DD2.
           CLOSE LISANS.
      *    MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
      *    MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *    DISPLAY " " LINE 7 ERASE EOS CONTROL CONTROL-VALUE.

       SON2.
           ADD 1 TO SATIR.
           IF D-O-YIL(J) = 0 OR J > 200
              DISPLAY SPACES SIZE 38 LINE SATIR POSITION 40 GO AK.
           DISPLAY Z-O-GUN(J) LINE SATIR POSITION 1  LOW
      *              CONTROL CONTROL-VALUE
                          "/" LINE SATIR POSITION 3  LOW
                    Z-O-AY(J) LINE SATIR POSITION 4  LOW
                          "/" LINE SATIR POSITION 6  LOW
                   D-O-YIL(J) LINE SATIR POSITION 7  LOW
                   Z-BRANS(J) LINE SATIR POSITION 12 LOW
                 DIZ-BRANS(J) LINE SATIR POSITION 17 LOW
      *            D-ISLEM(J) LINE SATIR POSITION 30 LOW
               D-KLUP-KOD2(J) LINE SATIR POSITION 38 LOW
               D-ACIKLAMA(J) LINE SATIR POSITION 52 LOW.
      *          D-NEREDEN(J) LINE SATIR POSITION 67 LOW.
           PERFORM YON.  
           ADD 1 TO J.
       SIRA1.
           IF SATIR > 22 MOVE 4 TO SATIR   GO AK.
           GO SON2.

       AK.
           MOVE J TO S-SON.            SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J L.            MOVE 18 TO SON SONZ.
           COMPUTE SON-1  = SON  - 1.  COMPUTE SONZ-1 = SONZ - 1.
           MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.   MOVE 0 TO SATIR.

       Z3.
      *    DISPLAY " " LINE 25 ERASE EOS
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           IF L > 7 MOVE J TO J-1 MOVE 1 TO L ADD 1 TO K J.
           COMPUTE SATIR = K + BAS-SATIR.
           MOVE SAYFA1 TO Z-SAYFA1.
           DISPLAY J LINE 24 POSITION 1 REVERSE
                CONTROL CONTROL-VALUE
           DISPLAY SATIR LINE 24 POSITION 10 REVERSE
           DISPLAY K LINE 24 POSITION 17 LOW.
           GO 1 2 3 4 5 6 7 DEPENDING L.

****************
       1.
           DISPLAY DIZ-KLUP(J) LINE 4 POSITION 55 LOW.
           MOVE 0 TO SW.           MOVE 1 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
           ACCEPT D-O-GUN(J) LINE SATIR POSITION 1 UPDATE NO BEEP 
               REVERSE ON EXCEPTION SW
                MOVE D-O-GUN(J) TO Z-O-GUN(J)
                DISPLAY Z-O-GUN(J) LINE SATIR POSITION 1 LOW
                    CONTROL CONTROL-VALUE
                  GO YON.
           MOVE D-O-GUN(J) TO Z-O-GUN(J) 
           DISPLAY Z-O-GUN(J) LINE SATIR POSITION 1 
              LOW CONTROL CONTROL-VALUE.

       2.
           DISPLAY DIZ-KLUP(J) LINE 4 POSITION 55 LOW.
           MOVE 0 TO SW.           MOVE 2 TO L.
           ACCEPT D-O-AY(J) LINE SATIR POSITION 4 UPDATE NO BEEP 
                  REVERSE ON EXCEPTION SW
                MOVE D-O-AY(J) TO Z-O-AY(J)
                DISPLAY Z-O-AY(J) LINE SATIR POSITION 4  
                    LOW CONTROL CONTROL-VALUE      GO YON.
           MOVE D-O-AY(J) TO Z-O-AY(J) 
           DISPLAY Z-O-AY(J) LINE SATIR POSITION 4 LOW 
             CONTROL CONTROL-VALUE.
       3.
          DISPLAY "                                           "
                  LINE 25 POSITION 1 low.
           DISPLAY DIZ-KLUP(J) LINE 4 POSITION 55 LOW.
           IF AA = 0  MOVE T-YIL TO D-O-YIL(J).
           MOVE 0 TO SW.           MOVE 3 TO L.
      *    MOVE T-YIL TO D-O-YIL(J).
           ACCEPT D-O-YIL(J) LINE SATIR POSITION 7 UPDATE NO BEEP
              REVERSE ON EXCEPTION SW
              MOVE D-O-YIL(J) TO Z-O-YIL(J)
              DISPLAY Z-O-YIL(J) LINE SATIR POSITION 7
              LOW CONTROL CONTROL-VALUE GO YON.
           MOVE D-O-YIL(J) TO Z-O-YIL(J).
           DISPLAY Z-O-YIL(J) LINE SATIR POSITION 7
              LOW  CONTROL CONTROL-VALUE.
       4.
           DISPLAY "<F9> Alfabe Branü Liste, <F10> Branü Liste " 
             LINE 25 POSITION 1 
           DISPLAY DIZ-KLUP(J) LINE 4 POSITION 55 LOW.
           MOVE 0 TO SW.           MOVE 4 TO L.
           ACCEPT D-BRANS33(J) LINE SATIR POSITION 12 UPDATE NO BEEP
                  REVERSE ON   EXCEPTION SW
               MOVE D-BRANS33(J) TO BRANS-NO Z-BRANS(J) BRANS33
               DISPLAY Z-BRANS(J) LINE SATIR POSITION 12
                       LOW CONTROL CONTROL-VALUE
               PERFORM BRANS THRU BRANS1
               MOVE BRANS-ADI TO DIZ-BRANS(J)
               DISPLAY DIZ-BRANS(J) LINE SATIR POSITION 17
               GO YON.
           MOVE D-BRANS33(J) TO BRANS-NO Z-BRANS(J) BRANS33.
           DISPLAY Z-BRANS(J) LINE SATIR POSITION 12
                   LOW CONTROL CONTROL-VALUE.
           PERFORM BRANS THRU BRANS1.
           MOVE BRANS-ADI TO DIZ-BRANS(J).
           DISPLAY DIZ-BRANS(J) LINE SATIR POSITION 17.
       5.
           DISPLAY "Vize,  Tescil,  tRansfer,  Gelen,  gòden   "
                   LINE 25 POSITION 1 low
           DISPLAY DIZ-KLUP(J) LINE 4 POSITION 55 LOW.
      *    COMPUTE SATIR2 = SATIR + 1.     COMPUTE SATIR3 = SATIR + 2.
      *    COMPUTE SATIR4 = SATIR + 3.     COMPUTE SATIR5 = SATIR + 4.
      *    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
      *    MOVE COLOR-NAME(8) TO BACKGROUND-COLOR.
      *    DISPLAY "Vize    " LINE SATIR POSITION 33 reverse
      *                     CONTROL CONTROL-VALUE
      *            "Tescil  " LINE SATIR2 POSITION 33 reverse
      *                     CONTROL CONTROL-VALUE
      *            "tRansfer" LINE SATIR3 POSITION 33 reverse
      *                     CONTROL CONTROL-VALUE
      *            "gElen   " LINE SATIR4 POSITION 33 reverse
      *                     CONTROL CONTROL-VALUE
      *            "gòden   " LINE SATIR5 POSITION 33 reverse
      *                     CONTROL CONTROL-VALUE
           MOVE 0 TO SW.        MOVE 5 TO L.
           ACCEPT D-ISLEM(J) LINE SATIR POSITION 30 UPDATE NO BEEP
                  REVERSE ON EXCEPTION SW
               MOVE COLOR-NAME(8) TO FOREGROUND-COLOR
             DISPLAY D-ISLEM(J) LINE SATIR POSITION 30 LOW
                                     CONTROL CONTROL-VALUE
      *      PERFORM ISLEM-TUR
      *      PERFORM ISLEM-TUR2
             DISPLAY D-KLUP-KOD2(J) LINE SATIR POSITION 38 LOW
                               CONTROL CONTROL-VALUE
             GO YON.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           PERFORM ISLEM-TUR
      *    PERFORM ISLEM-TUR2
           DISPLAY D-KLUP-KOD2(J) LINE SATIR POSITION 38 LOW
                   CONTROL CONTROL-VALUE.
      *    DISPLAY D-ISLEM(J) LINE SATIR POSITION 30 LOW
      *                        CONTROL CONTROL-VALUE.
       6.
           DISPLAY DIZ-KLUP(J) LINE 4 POSITION 55 LOW
                                    CONTROL CONTROL-VALUE.
           MOVE 0 TO SW.           MOVE 6 TO L.
           DISPLAY 
              "<F9> Alfabe KulÅp Liste, <F10> KulÅp Liste " 
                LINE 25 POSITION 1 
           ACCEPT D-KLUP-KOD2(J) LINE SATIR POSITION 38 UPDATE NO BEEP
              CONTROL CONTROL-VALUE REVERSE ON EXCEPTION SW  
              MOVE D-KLUP-KOD2(J) TO KLUP-KOD KLUP-NO KLUP-KOD2
              PERFORM KLUP THRU KLUP1   MOVE KLUP-ADI TO DIZ-KLUP(J)
              DISPLAY DIZ-KLUP(J) LINE 4   POSITION 55 LOW
                   D-KLUP-KOD2(J) LINE SATIR POSITION 38 LOW
                                CONTROL CONTROL-VALUE
                   GO YON.
           MOVE D-KLUP-KOD2(J) TO KLUP-KOD KLUP-NO KLUP-KOD2
           PERFORM KLUP THRU KLUP1.
           MOVE KLUP-ADI TO DIZ-KLUP(J)
           DISPLAY DIZ-KLUP(J) LINE 4    POSITION 55 LOW
                D-KLUP-KOD2(J) LINE SATIR POSITION 38 LOW
                     CONTROL CONTROL-VALUE.
       7.
           DISPLAY DIZ-KLUP(J) LINE 4 POSITION 55 LOW.
           MOVE 0 TO SW.           MOVE 7 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
           DISPLAY 
             "                                           " 
                 LINE 25 POSITION 1 low
           ACCEPT D-ACIKLAMA(J) LINE SATIR POSITION 52 UPDATE NO BEEP 
                  REVERSE ON EXCEPTION SW
              DISPLAY D-ACIKLAMA(J) LINE SATIR POSITION 52 LOW 
                    CONTROL CONTROL-VALUE
                   MOVE 0 TO Z      GO YON.
           DISPLAY D-ACIKLAMA(J) LINE SATIR POSITION 52 LOW
                 CONTROL CONTROL-VALUE.
           GO KAYIT.
      *8.
      *    DISPLAY DIZ-KLUP(J) LINE 4 POSITION 55 LOW.
      *    MOVE 0 TO SW.           MOVE 8 TO L.                                
      *    DISPLAY " <F1> Kayçt " LINE 25 POSITION 1 REVERSE low.
      *    ACCEPT D-NEREDEN(J) LINE SATIR POSITION 67 UPDATE NO BEEP
      *       REVERSE  ON EXCEPTION SW
      *       DISPLAY D-NEREDEN(J) LINE SATIR POSITION 67 LOW
      *               CONTROL CONTROL-VALUE
      *         MOVE 0 TO Z   GO YON.
      *       DISPLAY D-NEREDEN(J) LINE SATIR POSITION 67 LOW
      *             CONTROL CONTROL-VALUE.
      *       MOVE 0 TO SW MOVE J TO JJ Z.
      *       MOVE 1 TO L. 
      *       GO KAYIT.

       YON.

           IF D-ISLEM(J) = "V" OR D-ISLEM(J) = "v"
              DISPLAY "Vize    " LINE SATIR POSITION 30 LOW
                                      CONTROL CONTROL-VALUE.

           IF D-ISLEM(J) = "T" OR D-ISLEM(J) = "t"
              DISPLAY "Tescil  " LINE SATIR POSITION 30 LOW
                                      CONTROL CONTROL-VALUE.

           IF D-ISLEM(J) = "R" OR D-ISLEM(J) = "r"
              DISPLAY "Transf  " LINE SATIR POSITION 30 LOW
                                      CONTROL CONTROL-VALUE.

           IF D-ISLEM(J) = "e" OR D-ISLEM(J) = "E"
              DISPLAY "Gelen   " LINE SATIR POSITION 30 LOW
                                 CONTROL CONTROL-VALUE.

           IF D-ISLEM(J) = "i" OR D-ISLEM(J) = "ò"
              DISPLAY "gòden   " LINE SATIR POSITION 30 LOW
                                 CONTROL CONTROL-VALUE.

       YON1.
           DISPLAY DIZ-KLUP(J) LINE 4 POSITION 55 LOW.
      *     COMPUTE SAT11  = SATIR + 1
           DISPLAY SW LINE 24 POSITION 78 REVERSE.
      *     52(14)  Yukarç,   53(22) Aüaßç
           IF SW = 1  GO KAYIT.
           IF SW = 2  GO YAZICI.
      *    IF SW = 3  GO SICIL-OKU.
      *    IF SW = 4  GO SOZ-YAZ.
           IF SW = 27 OR SW = 0 MOVE 0 TO SW GO SSS.
           IF SW = 67 GO YUK-PEC3.
           IF SW = 68 GO AS-PEC3.
           IF SW = 10 AND L = 4 GO BRANS-LISTE.
           IF SW = 9  AND L = 4 MOVE SPACES TO BRANS-ADI GO BRANS-LISTE.
           IF SW = 10 AND L = 6 GO KLUP-LISTE.
           IF SW = 9  AND L = 6 MOVE SPACES TO KLUP-ADI GO KLUP-LISTE.
           DISPLAY "         " LINE 1 POSITION 70 LOW

           IF SW = 52 AND SATIR = 7 AND J NOT = 1 
                      MOVE BAS-SATIR TO SATIR
                      SUBTRACT 1 FROM J GIVING T      MOVE T TO J
                      PERFORM SON22 17 TIMES           MOVE T TO J
                      GO Z3.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 AND SATIR = 23
              MOVE BAS-SATIR TO SATIR          SUBTRACT 16 FROM J
              PERFORM SON-2 17 TIMES
              GO Z3.
           IF SW = 13 AND SATIR = 23 AND L = 8
              MOVE BAS-SATIR TO SATIR 
              SUBTRACT 15 FROM J
              PERFORM SON-2 16 TIMES
      *        MOVE 1 TO L
              GO Z3.

           IF SW = 53 GO ASAGI2.
           IF SW = 13
              COMPUTE J3 = J + 1
              ADD 1 TO L       GO Z3.
           IF SW = 56 ADD 1 TO L GO Z3.
           IF SW = 65 AND L = 1  MOVE 5 TO L GO Z3.
           IF SW = 57 SUBTRACT 1 FROM L GO Z3.
           GO 1.
       ASAGI2.
           IF K > SON-1 MOVE SON TO K  ELSE  ADD 1 TO K J.
           GO Z3.
       YUKARI2.
           IF K < 2 MOVE 1 TO K        ELSE  SUBTRACT 1 FROM K J.
           GO Z3.
       YUK-PEC3.
           IF J < 20
              MOVE BAS-SATIR TO SATIR N   MOVE 1 TO T J
              PERFORM SON2 SATIR-SAYISI TIMES 
              MOVE T TO J MOVE 1 TO N K
              GO Z3.
           MOVE BAS-SATIR TO SATIR N
           SUBTRACT SATIR-SAYISI FROM J GIVING T       MOVE T TO J
           PERFORM SON2 SATIR-SAYISI TIMES 
           MOVE T TO J  MOVE 1 TO N K
           GO Z3.
       AS-PEC3.
           COMPUTE S-SON = J + 16
           MOVE BAS-SATIR TO SATIR.     MOVE J TO T  MOVE S-SON TO J
      *    COMPUTE J = SATIR-SAYISI - J
           PERFORM SON2 SATIR-SAYISI TIMES
           ADD SATIR-SAYISI TO T
           MOVE 0 TO SW.    MOVE T TO J
           GO Z3.

       KONTROL.
           PERFORM HD32 THRU HD33.      PERFORM ACIL THRU HD33.

       KONT.
           ADD 1 TO I.
       KAYIT.
      *     DISPLAY SPACE LINE 24  ERASE EOS
      *        ".................................." LINE 24 POSITION 45
      *        ": Kayçt Edecekmisiniz (E/H) ?  E :" LINE 25 POSITION 45.
      *    ACCEPT CEV LINE 25 POSITION 76 NO BEEP ON EXCEPTION SW GO H1.
      *    IF CEV = "h" OR CEV = "H" GO HD33.
      *    IF SW = 13 OR CEV = "E" OR CEV = "e" GO HD32.
      *    GO KAYIT.
       HD32.
           DISPLAY
      * SPACE LINE 25 ERASE EOS
             "  KAYIT YAPILIYOR..  " LINE 25 POSITION 25 BLINK BEEP
                reverse.
           MOVE 1 TO AA. 
           OPEN I-O LISANS.
           MOVE S-SIRA-NO1 TO ISLEM-NO ISLEM-NO1.
           MOVE J TO I-SAYAC.
       HD321.
           IF D-O-YIL(I-SAYAC) = 0 GO HD33.
       HDD.
           MOVE D-O-GUN(I-SAYAC)         TO VER-GUN
           MOVE D-O-AY(I-SAYAC)          TO VER-AY    
           MOVE D-O-YIL(I-SAYAC)         TO VER-YIL    
           MOVE D-BRANS33(I-SAYAC)       TO BRANS33
      *     MOVE D-NEREDEN(I-SAYAC)       TO NEREDEN-VERILDI.
           MOVE D-ACIKLAMA(I-SAYAC)     TO ACIKLAMA.
           MOVE D-KLUP-KOD2(I-SAYAC)     TO KLUP-KOD2.
           MOVE D-ISLEM(I-SAYAC)         TO ISLEM.
           IF D-ISLEM(I-SAYAC) = "1  "   MOVE "V" TO ISLEM.
           IF D-ISLEM(I-SAYAC) = "2  "   MOVE "T" TO ISLEM.
           IF D-ISLEM(I-SAYAC) = "3  "   MOVE "R" TO ISLEM.
           MOVE CINSIYET                 TO L-CINS.
      *    ACCEPT  L-CINS  LINE  22  UPDATE  REVERSE.
           WRITE LISANS-KAYIT INVALID KEY REWRITE LISANS-KAYIT.
           IF SON-SAYAC > I-SAYAC   ADD 1 TO I-SAYAC    GO HDD.
           ADD 1 TO I-SAYAC.
       HD33.
           CLOSE LISANS.
       HD34.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
             "<F1> Kayçt , <F2> Yazçcç " LINE 25 POSITION 1 REVERSE low.
           IF K > SON-1 MOVE SON TO K  ELSE  ADD 1 TO K J.
           GO Z3.
       IZ-TOP.
           ADD 1 TO I.
       SON-2.
           ADD 1 TO SATIR J.
           DISPLAY SPACES SIZE 79 LINE SATIR POSITION 1
              Z-O-GUN(J) LINE SATIR POSITION 1 LOW CONTROL CONTROL-VALUE
                     "/" LINE SATIR POSITION 3 LOW
               Z-O-AY(J) LINE SATIR POSITION 4 LOW
                     "/" LINE SATIR POSITION 6 LOW
              Z-O-YIL(J) LINE SATIR POSITION 7 LOW
              Z-BRANS(J) LINE SATIR POSITION 12 LOW
              D-ISLEM(J) LINE SATIR POSITION 30 LOW
            D-KLUP-KOD2(J) LINE SATIR POSITION 38 LOW
             D-ACIKLAMA(J) LINE SATIR POSITION 52 LOW.
      *            D-NEREDEN(J) LINE SATIR POSITION 67 LOW.
           PERFORM YON.  

       SON22.
           ADD 1 TO SATIR.
      *    IF D-O-YIL(J) = 0 OR J > 200
      *       DISPLAY SPACES SIZE 38 LINE SATIR POSITION 40 GO AK.
           DISPLAY Z-O-GUN(J) LINE SATIR POSITION 1  LOW
      *              CONTROL CONTROL-VALUE
                          "/" LINE SATIR POSITION 3  LOW
                    Z-O-AY(J) LINE SATIR POSITION 4  LOW
                          "/" LINE SATIR POSITION 6  LOW
                   Z-O-YIL(J) LINE SATIR POSITION 7  LOW
                   Z-BRANS(J) LINE SATIR POSITION 12 LOW
                 DIZ-BRANS(J) LINE SATIR POSITION 17 LOW
      *            D-ISLEM(J) LINE SATIR POSITION 30 LOW
               D-KLUP-KOD2(J) LINE SATIR POSITION 38 LOW
               D-ACIKLAMA(J) LINE SATIR POSITION 52 LOW.
      *          D-NEREDEN(J) LINE SATIR POSITION 67 LOW.
           PERFORM YON.  
           ADD 1 TO J.


       ISLEM-TUR.
           DISPLAY "           " LINE SATIR  POSITION 30 low
                                CONTROL CONTROL-VALUE
                   "          " LINE SATIR2 POSITION 33
                                CONTROL CONTROL-VALUE
                   "          " LINE SATIR3 POSITION 33
                                CONTROL CONTROL-VALUE.
           IF D-ISLEM(J) = "V" OR D-ISLEM(J) = "v"
              DISPLAY "Vize    " LINE SATIR POSITION 30 LOW
                                 CONTROL CONTROL-VALUE.
           IF D-ISLEM(J) = "T" OR D-ISLEM(J) = "t"
              DISPLAY "Tescil  " LINE SATIR POSITION 30 LOW
                                 CONTROL CONTROL-VALUE.
           IF D-ISLEM(J) = "R" OR D-ISLEM(J) = "r"
              DISPLAY "Transf  " LINE SATIR POSITION 30 LOW
                                 CONTROL CONTROL-VALUE.
           IF D-ISLEM(J) = "e" OR D-ISLEM(J) = "E"
              DISPLAY "Gelen   " LINE SATIR POSITION 30 LOW
                                 CONTROL CONTROL-VALUE.
           IF D-ISLEM(J) = "i" OR D-ISLEM(J) = "ò"
              DISPLAY "gòden   " LINE SATIR POSITION 30 LOW
                                 CONTROL CONTROL-VALUE.

       ISLEM-TUR2.
           IF D-ISLEM(J) = "g" OR D-ISLEM(J) = "V" OR D-ISLEM(J) = "v"
              or D-ISLEM(J) = "G" OR D-ISLEM(J) = "T"
              OR D-ISLEM(J) = "t" OR D-ISLEM(J) = "i"
              OR D-ISLEM(J) = "R" OR D-ISLEM(J) = "r"
              OR D-ISLEM(J) = "ò"
              OR D-ISLEM(J) = "   "
                 GO 6
                    ELSE
                 GO 5.

       KAYIT1.
           OPEN I-O SIC-LIS.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           MOVE IL-KOD  TO IL-NO IL-KLUP-NO.
           WRITE SIC-LIS-KAYIT INVALID KEY REWRITE SIC-LIS-KAYIT.
           CLOSE SIC-LIS.

***********************************************************************
      *
      *     BRANS SIRALAMA
      *
       BRANS-LISTE.
      *     DISPLAY " " LINE 24 ERASE EOS.
           INITIALIZE ASAYI2.
           MOVE J TO JJJJJ.    MOVE K TO KKKKK.
           MOVE 2 TO SAT.      MOVE 0 TO J GEL .
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY  "Br.Kod   Branü Adç              "
               LINE 2 POSITION 48 REVERSE CONTROL CONTROL-VALUE
           OPEN INPUT BRANS.
           if sw = 9 
              MOVE 1 TO K   MOVE BRANS-NO TO BRANS-ADI
              MOVE 2 TO SAT MOVE 0 TO J    MOVE 0 TO BRANS-NO
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START BRANS KEY NOT LESS THAN BRANS-ADI INVALID KEY
              GO HATA.
           if sw = 10
              MOVE 1 TO K     MOVE 0 TO BRANS-NO
              MOVE 2 TO SAT   MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START BRANS KEY NOT LESS THAN BRANS-NO INVALID KEY 
              GO HATA.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
       F-OKU2.
           READ BRANS NEXT AT END   MOVE 1 TO J   CLOSE BRANS GO FON2.
           MOVE BRANS-ADI TO ADI-K
      *    IF AAA(1) NOT = KARSILAS(1)  MOVE 1 TO J CLOSE BRANS GO FON2.
           ADD 1 TO J.
           MOVE BRANS-NO TO SAYI11(J).  MOVE BRANS-ADI TO DIZ-BRANS(J).
           GO F-OKU2.
       FON2.
           ADD 1 TO SAT.
           IF SAYI11(J) = 0  DISPLAY SPACES
                 SIZE 30 LINE SAT POSITION 48.
           MOVE SAYI11(J) TO DEG2(J)
           DISPLAY "≥      " LINE SAT POSITION 48 LOW 
                 CONTROL CONTROL-VALUE
                     DEG2(J) LINE SAT POSITION 49 LOW
                   CONTROL CONTROL-VALUE
                         " " LINE SAT POSITION 53 LOW
                 CONTROL CONTROL-VALUE
                DIZ-BRANS(J) LINE SAT POSITION 54 LOW
                 CONTROL CONTROL-VALUE
              "              " LINE SAT POSITION 67 LOW
                 CONTROL CONTROL-VALUE
           ADD 1 TO J.
        GIRA1.
           IF SAT > 23
             DISPLAY  "Yîn Tuülarç.Kullan.,<Enter>_Seáme"
                 LINE 25 POSITION 48 REVERSE LOW   MOVE 3 TO SAT
                GO FAK.
           IF SAYI11(J) = 0
              ADD 1 TO SAT
              DISPLAY "≥                                "
                   LINE SAT POSITION 48 LOW
              ADD 1 TO SAT
              DISPLAY "Yîn Tuülarç.Kullan.,<Enter>_Seáme"
                 LINE SAT POSITION 48 REVERSE LOW MOVE 3 TO SAT
                  GO FAK.
           GO FON2.
        FAK.
           SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J.             MOVE 22 TO SON SONZ.
           COMPUTE SON-1  = SON - 1.           
           COMPUTE SONZ-1 = SONZ - 1. MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1. MOVE 0 TO K1.
       F3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE K1 = J + 2.
       F12.
           MOVE 0 TO SW.
           ACCEPT SAYI11(J) LINE K1 POSITION 49 UPDATE  REVERSE
              NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE SAYI11(J) TO DEG2(J) BRANS-NO1
             DISPLAY DEG2(J) LINE K1 POSITION 49 LOW 
                   CONTROL CONTROL-VALUE 
              GO FAAA2.

           MOVE 6 TO SATI.   MOVE 0 TO TT.
           PERFORM TEMIZ3
           MOVE SAYI11(J)    TO BRANS-NO1 BRANS33 D-BRANS33(JJJJJ)
                              Z-BRANS(JJJJJ).
           MOVE DIZ-BRANS(J) TO BRANS-ADI BRANS-ADI1.
           MOVE JJJJJ TO J.     MOVE KKKKK TO K.
           IF BB = 1
              MOVE COLOR-NAME(8) TO FOREGROUND-COLOR
              DISPLAY BRANS-NO1 LINE 14 POSITION 35 LOW
                  CONTROL CONTROL-VALUE       CIZ LINE 22 POSITION 1
              GO GH11.
           DISPLAY Z-BRANS(JJJJJ) LINE SATIR POSITION 12
                   LOW CONTROL CONTROL-VALUE.
           DISPLAY BRANS-ADI1 LINE SATIR POSITION 17 LOW.
           MOVE 0 TO SW.
           GO Z3.
       FAAA2.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27    MOVE 6 TO SATI    MOVE 0 TO TT
              PERFORM TEMIZ3
              MOVE 0 TO SW
              MOVE JJJJJ TO J          MOVE KKKKK TO K
              MOVE 0 TO SW
              GO 4.
           DISPLAY DEG2(J) LINE K1 POSITION 49 LOW.
           IF SW = 53 AND SAYI11(J) = SPACES GO F3.
           IF SW = 13 AND SAYI11(J) = SPACES MOVE 2 TO SATI
      *        ACCEPT CEV LINE 21 POSITION 42
              MOVE JJJJJ TO J     MOVE 0 TO SW
              GO Z3.
           IF SW = 67 GO FYUK-PEC2.
           IF SW = 68 GO FAS-PEC2.
           IF SW = 52 GO FYUKARI2.
           IF SW = 53 GO FASAGI2.
***************
       FYUK-PEC2.
           IF JJJ < 23 GO F3.
           IF JJJ > 22 AND JJJ < 45
              MOVE 1 TO J MOVE 2 TO SAT MOVE 1 TO K
              PERFORM FON2 22 TIMES
              MOVE 1 TO J MOVE 22 TO JJJ MOVE 1 TO K MOVE 0 TO K1 
              GO F3.
           IF JJJ > 43 AND JJJ < 67
              MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM FON2 22 TIMES  
              MOVE 23 TO J MOVE 1 TO K MOVE 44 TO JJJ MOVE 0 TO K1 
              GO F3.
           IF JJJ > 64 AND JJJ < 89  
            MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM FON2 22 TIMES  
            MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 GO F3.
           IF JJJ > 85 AND JJJ < 111 
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM FON2 22 TIMES  
            MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 GO F3.
           IF JJJ > 106 AND JJJ < 133
              MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM FON2 22 TIMES
              MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1
              GO F3.
           IF JJJ > 127 AND JJJ < 155 
              MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM FON2 22 TIMES  
              MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ MOVE 0 TO K1
              GO F3.
           IF JJJ > 148 AND JJJ < 177 
              MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM FON2 22 TIMES  
              MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ MOVE 0 TO K1
              GO F3.
           IF JJJ > 169 AND JJJ < 199
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM FON2 UNTIL J = 176 OR SAYI11(J) = SPACES
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ MOVE 0 TO K1
             GO F3.
           IF JJJ > 190 AND JJJ < 221
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM FON2 UNTIL J = 198 OR SAYI11(J) = SPACES
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ MOVE 0 TO K1
             GO F3.
           IF JJJ > 211 AND JJJ < 243
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM FON2 UNTIL J = 210 OR SAYI11(J) = SPACES
            MOVE 199 TO J MOVE 1 TO K MOVE 210 TO JJJ MOVE 0 TO K1
             GO F3.
           GO F3.
       FAS-PEC2.
           IF JJJ < 22 GO F3.
           IF JJJ > 21 AND JJJ < 44 
              MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM FON2 22 TIMES  
              MOVE 23 TO J MOVE 44 TO JJJ MOVE 1 TO K MOVE 0 TO K1 
            GO F3.
           IF JJJ > 43 AND JJJ < 66  
              MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM FON2 22 TIMES  
              MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1
             GO F3.
           IF JJJ > 65 AND JJJ < 88  
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM FON2 22 TIMES  
             MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 GO F3.
           IF JJJ > 87 AND JJJ < 110 
            MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM FON2 22 TIMES  
            MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1 GO F3.
           IF JJJ > 109 AND JJJ < 132 
            MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM FON2 22 TIMES  
            MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ GO F3.
           IF JJJ > 131 AND JJJ < 154 
            MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM FON2 22 TIMES  
            MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ GO F3.
           IF JJJ > 153 AND JJJ < 176 
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM FON2 22 TIMES  
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ GO F3.
           IF JJJ > 175 AND JJJ < 198 
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM FON2 22 TIMES  
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ GO F3.
           IF JJJ > 197 AND JJJ < 220 
              MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1
              PERFORM FON2 UNTIL J > 220 OR SAYI11(J) = SPACES
              MOVE 199 TO J MOVE 1 TO K MOVE 220 TO JJJ GO F3.
           GO F3.
       FASAGI2.
           IF K > SON-1 MOVE SON TO K       ELSE
                        ADD 1 TO K J.
           GO F3.
       FYUKARI2.
           IF K < 2 MOVE 1 TO K              ELSE
                    SUBTRACT 1 FROM K J.
           GO F3.
       FYUKARI.
           MOVE J TO J2.           ADD 22 TO J2
           IF SAYI11(J2) = 0 GO F12.

      *
      *              KLUP SIRALAMA
      *

       KLUP-LISTE.
      *    DISPLAY " " LINE 24 ERASE EOS.
           MOVE J TO JJJJJ.         MOVE K TO KKKKK
           MOVE 2 TO SAT.           MOVE 0 TO J GEL 
           INITIALIZE  KLUP-DIZI.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY " KlÅpKod   KulÅp Adç                     "
               LINE 2 POSITION 40 REVERSE CONTROL CONTROL-VALUE
           OPEN INPUT KLUP.
           if sw = 9 
              MOVE 2 TO SAT      MOVE 0 TO J     MOVE 1 TO K
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START KLUP KEY NOT LESS THAN KLUP-ADI INVALID KEY GO HATA.
           if sw = 10
              MOVE 1 TO K     MOVE KLUP-KOD2 TO KLUP-NO
              MOVE 2 TO SAT   MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START KLUP KEY NOT LESS THAN KLUP-KEY INVALID KEY GO HATA.
       G-OKU2.
           READ KLUP NEXT AT END MOVE 1 TO J CLOSE KLUP GO GON2.
      *    DISPLAY KLUP-ADI LINE 1 POSITION 1 LOW
           MOVE KLUP-ADI TO ADI-K
      *    IF AAA(1) NOT = KARSILAS(1) MOVE 1 TO J CLOSE KLUP GO GON2.
           ADD 1 TO J.
           MOVE KLUP-NO    TO DEG-F(J).
      *    MOVE EN-BUY-GOS TO DIZ-BUY(J).
           MOVE klup-renk  TO DIZ-RENK(J) 
           MOVE KLUP-ADI   TO DIZ-KLUP(J).
           GO G-OKU2.
       GON2.
           ADD 1 TO SAT.
           IF DEG-F(J) = SPACES DISPLAY SPACES 
                        SIZE 38 LINE SAT POSITION 40.
           DISPLAY
                  "≥      " LINE SAT POSITION 40 LOW
                  CONTROL CONTROL-VALUE
                  DEG-F(J) LINE SAT POSITION 41 LOW
                      CONTROL CONTROL-VALUE
                  DIZ-RENK(J) LINE SAT POSITION 68 LOW
                      CONTROL CONTROL-VALUE
                  " " LINE SAT POSITION 51 
                  DIZ-KLUP(J) LINE SAT POSITION 52 LOW
                      CONTROL CONTROL-VALUE
           ADD 1 TO J.
        GIRA1.
           IF SAT > 23
             DISPLAY "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
                 LINE 25 POSITION 40 REVERSE LOW MOVE 3 TO SAT
               GO GAK.
      *        ELSE
           IF DEG-F(J) = SPACES 
             ADD 1 TO SAT
             DISPLAY "≥                                        "
                    LINE SAT POSITION 40 LOW 
             ADD 1 TO SAT
             DISPLAY
                "Yîn ve Page Tuülar. Kullan.,<Enter>_Seáme"
                    LINE SAT POSITION 40 REVERSE LOW MOVE 3 TO SAT
             GO GAK.
           GO GON2.
        GAK.
           SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J.                MOVE 22 TO SON SONZ.
           COMPUTE SON-1 = SON - 1.           
           COMPUTE SONZ-1 = SONZ - 1.    MOVE 70 TO DON DONZ
           COMPUTE DON-1 = DON - 1.
           COMPUTE DONZ-1 = DONZ - 1.    MOVE 0 TO K1.
       G3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE K1 = J + 2.
      *    DISPLAY JJJ LINE 25 POSITION 2 LOW.
       G12.
      *    DISPLAY J LINE 15 POSITION 1 LOW.
      *    DISPLAY DEG-F(J) LINE 16 POSITION 1 LOW.
      *    DISPLAY SW LINE 17 POSITION 1 LOW.
      *    DISPLAY K  LINE 18 POSITION 1 LOW.
           MOVE 0 TO SW.
           ACCEPT DEG-F(J) LINE K1 POSITION 41 UPDATE  REVERSE
                  LOW NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
               DISPLAY DEG-F(J) LINE K1 POSITION 41 LOW
              GO GAAA2.
           PERFORM TEMIZ3.

           MOVE 6 TO SATI.  MOVE 0 TO TT  .
      *     IF AAAA = 1 DISPLAY KLUP-ADI LINE 11 POSITION 32 LOW GO YON.
      *    ACCEPT KLUP-ADI LINE SATIR POSITION 48 LOW
           MOVE DEG-F(J) TO KLUP-NO KLUP-NO1 KLUP-KOD2
                D-KLUP-KOD2(JJJJJ).
           MOVE DIZ-KLUP(J) TO KLUP-ADI
           MOVE JJJJJ TO J.           MOVE KKKKK TO K
           DISPLAY DIZ-KLUP(J)    LINE 24 POSITION 55 LOW
                   D-KLUP-KOD2(J) LINE SATIR POSITION 38
                      LOW CONTROL CONTROL-VALUE.
           MOVE 0 TO SW.
           GO Z3.
       GAAA2.
      *    DISPLAY JJJ LINE 14 POSITION 6 LOW.
      *    DISPLAY J LINE 15 POSITION 6 LOW.
      *    DISPLAY DEG-F(J) LINE 16 POSITION 6 LOW.
      *    DISPLAY SW LINE 17 POSITION 6 LOW.
      *    DISPLAY K  LINE 18 POSITION 6 LOW.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF AAAA = 1 AND SW = 27 MOVE 6 TO SATI  MOVE 0 TO TT
              PERFORM TEMIZ3
              MOVE 0 TO SW 
      *       DISPLAY BRANS-ADI1 LINE 12 POSITION 32 LOW
      *       DISPLAY KLUP-ADI LINE 11 POSITION 34 LOW
              MOVE KKKKK TO K
              MOVE JJJJJ TO J GO YON.
           IF SW = 27 MOVE 6 TO SATI MOVE 0 TO TT
              PERFORM TEMIZ3
              MOVE 0 TO SW
              MOVE KKKKK TO K  MOVE JJJJJ TO J GO Z3.
           IF SW = 53 AND DEG-F(J) = SPACES GO G3.
           IF SW = 52 GO GYUKARI2.
           IF SW = 53 GO GASAGI2.
           IF SW = 13 AND DEG-F(J) = SPACES MOVE 2 TO SATI
      *        ACCEPT CEV LINE 21 POSITION 42 
              MOVE 0 TO SW GO KARA.
           IF SW = 67 GO GYUK-PEC2.
           IF SW = 68 GO GAS-PEC2.
**************
       GYUK-PEC2.
           IF JJJ < 23 GO G3.
           IF JJJ > 22 AND JJJ < 45
            MOVE 1 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM GON2 22 TIMES
            MOVE 1 TO J MOVE 22 TO JJJ MOVE 1 TO K MOVE 0 TO K1 
            GO G3.
           IF JJJ > 43 AND JJJ < 67
            MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM GON2 22 TIMES  
            MOVE 23 TO J MOVE 1 TO K MOVE 44 TO JJJ MOVE 0 TO K1 
            GO G3.
           IF JJJ > 64 AND JJJ < 89  
            MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *     DISPLAY " PAGE UP 2" LINE 25 POSITION 10 
            PERFORM GON2 22 TIMES  
      *     PERFORM GON2 UNTIL J = 67 OR DEG-F(J) = SPACES
            MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 GO G3.
           IF JJJ > 85 AND JJJ < 111 
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM GON2 22 TIMES  
      *     PERFORM GON2 UNTIL J = 89 OR DEG-F(J) = SPACES
            MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 GO G3.
           IF JJJ > 106 AND JJJ < 133
            MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM GON2 22 TIMES
            MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1 GO G3.
           IF JJJ > 127 AND JJJ < 155 
            MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM GON2 22 TIMES  
            MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ MOVE 0 TO K1
             GO G3.
           IF JJJ > 148 AND JJJ < 177 
            MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM GON2 22 TIMES  
            MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ MOVE 0 TO K1
             GO G3.
           IF JJJ > 169 AND JJJ < 199
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM GON2 UNTIL J = 176 OR DEG-F(J) = SPACES
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ MOVE 0 TO K1
             GO G3.
           IF JJJ > 190 AND JJJ < 221
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM GON2 UNTIL J = 198 OR DEG-F(J) = SPACES
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ MOVE 0 TO K1
             GO G3.
           IF JJJ > 211 AND JJJ < 243
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM GON2 UNTIL J = 210 OR DEG-F(J) = SPACES
            MOVE 199 TO J MOVE 1 TO K MOVE 210 TO JJJ MOVE 0 TO K1
             GO G3.
           GO G3.
       GAS-PEC2.
           IF JJJ < 22 GO G3.
           IF JJJ > 21 AND JJJ < 44 
            MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM GON2 22 TIMES  
      *     PERFORM GON2 UNTIL J > 44 OR DEG-F(J) = SPACES
            MOVE 23 TO J MOVE 44 TO JJJ MOVE 1 TO K MOVE 0 TO K1 
            GO G3.
           IF JJJ > 43 AND JJJ < 66  
            MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
      *      PERFORM GON2 UNTIL J > 66 OR DEG-F(J) = SPACES
            PERFORM GON2 22 TIMES  
             MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 
             GO G3.
           IF JJJ > 65 AND JJJ < 88  
            MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM GON2 22 TIMES  
             MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 GO G3.
           IF JJJ > 87 AND JJJ < 110 
            MOVE 89 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM GON2 22 TIMES  
            MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1 GO G3.
           IF JJJ > 109 AND JJJ < 132 
            MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM GON2 22 TIMES  
            MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ GO G3.
           IF JJJ > 131 AND JJJ < 154 
            MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM GON2 22 TIMES  
            MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ GO G3.
           IF JJJ > 153 AND JJJ < 176 
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM GON2 22 TIMES  
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ GO G3.
           IF JJJ > 175 AND JJJ < 198 
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM GON2 22 TIMES  
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ GO G3.
           IF JJJ > 197 AND JJJ < 220 
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM GON2 UNTIL J > 220 OR DEG-F(J) = SPACES
            MOVE 199 TO J MOVE 1 TO K MOVE 220 TO JJJ GO G3.
           GO G3.
       GASAGI2.
           IF K > SON-1 MOVE SON TO K       ELSE
                  ADD 1 TO K J.
           GO G3.
       GYUKARI2.
           IF K < 2 MOVE 1 TO K              ELSE
                    SUBTRACT 1 FROM K J.
           GO G3.
       GYUKARI.
           MOVE J TO J2.           ADD 22 TO J2
           IF DEG-F(J2) = SPACES GO G12.

      *
      *              SIRA NO SIRALAMA
      *

       SIRA-NO.
           IF NEY = 4 AND S-AD  = SPACES MOVE "A" TO S-AD.
           IF NEY = 5 AND S-SOY = SPACES MOVE "A" TO S-SOY.
      *     DISPLAY " " LINE 24 ERASE EOS.
           MOVE 2 TO SAT.             MOVE 0 TO J GEL .
           MOVE SPACES TO DIZ-AD-SOY.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY " B.Kod         Adç           Soyadç                "
                    LINE 2 POSITION 30 REVERSE CONTROL CONTROL-VALUE.
           OPEN INPUT SIC-LIS.
           IF SW = 9
              START SIC-LIS KEY NOT LESS THAN S-AD  INVALID KEY GO HATA.
           IF SW = 8
              START SIC-LIS KEY NOT LESS THAN S-SOY INVALID KEY GO HATA.
           IF NEY = 4
              MOVE 1 TO K            MOVE S-AD TO ADI
              PERFORM BUYUK 15 TIMES
              DISPLAY ADI LINE 9 POSITION 27 LOW
              MOVE ADI TO S-AD       MOVE 2 TO SAT MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START SIC-LIS KEY NOT LESS THAN S-AD INVALID KEY GO HATA.
           IF NEY = 5
              MOVE 1 TO K
              MOVE S-SOY TO ADI
              PERFORM BUYUK 18 TIMES
              DISPLAY ADI LINE 10 POSITION 27 LOW
              MOVE ADI TO S-SOY
              MOVE 2 TO SAT  MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START SIC-LIS KEY NOT LESS THAN S-SOY INVALID KEY GO HATA.
           IF NEY = 3
              START SIC-LIS KEY NOT LESS THAN SIC-LIS-KEY INVALID KEY
              GO HATA.
       S-OKU3.
           READ SIC-LIS NEXT AT END MOVE 1 TO J CLOSE SIC-LIS GO SON3.
           IF NEY = 4 MOVE S-AD TO ADI-K
              IF AAA(1) NOT = KARSILAS(1)  MOVE 1 TO J CLOSE SIC-LIS
                 GO SON3.
           IF NEY = 5 MOVE S-SOY TO ADI-K
              IF AAA(1) NOT = KARSILAS(1)  MOVE 1 TO J CLOSE SIC-LIS
                 GO SON3.
           ADD 1 TO J.
           MOVE S-SIRA-NO TO DEG1(J).
           MOVE S-SOY     TO DIZ-SOY(J).
           MOVE S-AD      TO DIZ-AD(J).
           GO S-OKU3.
       SON3.
           ADD 1 TO SAT.
           IF DEG1(J) = SPACES
                DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
      *    MOVE SAYI1(J) TO DEG1(J)
           DISPLAY
              "≤      " LINE SAT POSITION 30 LOW CONTROL CONTROL-VALUE
             DEG1(J)    LINE SAT POSITION 32 LOW CONTROL CONTROL-VALUE
             DIZ-SOY(J) LINE SAT POSITION 59 LOW CONTROL CONTROL-VALUE
             "      "   LINE SAT POSITION 75
             DIZ-AD(J)  LINE SAT POSITION 44 LOW CONTROL CONTROL-VALUE
             " "        LINE SAT POSITION 58 
           ADD 1 TO J.
        SIRA1.
           IF SAT > 23
             DISPLAY
               " Yîn ve Page Tuülarçnç Kullan,  <Enter>_ Seáme     "
                LINE 25 POSITION 30 REVERSE MOVE 3 TO SAT GO AK2.
           IF DEG1(J) = SPACES   ADD 1 TO SAT
              DISPLAY "≤                                        "
                 LINE SAT POSITION 30 LOW ADD 1 TO SAT
              DISPLAY
               " Yîn ve Page Tuülarçnç Kullan,  <Enter>_ Seáme     "
                 LINE SAT POSITION 30 REVERSE LOW MOVE 3 TO SAT
              GO AK2.
           GO SON3.
        AK2.
           SUBTRACT 1 FROM J GIVING JJJ.
           MOVE 1 TO K J.                MOVE 22 TO SON SONZ.
           COMPUTE SON-1  = SON  - 1.
           COMPUTE SONZ-1 = SONZ - 1.    MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.    MOVE 0 TO K1.
       Z4.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE K1 = J + 2.
      *    DISPLAY JJJ LINE 25 POSITION 2 LOW.
       12.
           MOVE 0 TO SW.
           ACCEPT DEG1(J) LINE K1 POSITION 32 UPDATE REVERSE
                  NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
                  MOVE DEG1(J) TO S-SIRA-NO
                  DISPLAY DEG1(J) LINE K1 POSITION 32 LOW
                   CONTROL CONTROL-VALUE
      *           PERFORM TEMIZ3
                  GO AAA2.

           MOVE DEG1(J) TO S-SIRA-NO S-SIRA-NO1 Z-SIRA-NO ISLEM-NO.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           PERFORM TEMIZ3
           MOVE 6 TO SATI.        MOVE 0 TO TT
      *     PERFORM SAG-TARAF 17 TIMES   PERFORM H2.
           GO HB3.
       AAA2.
      *    DISPLAY SW LINE 25 POSITION 1 LOW.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27 
              MOVE COLOR-NAME(7) TO BACKGROUND-COLOR
              MOVE 6 TO SATI   MOVE 0 TO TT
              PERFORM TEMIZ3
      *        PERFORM SAG-TARAF 17 TIMES PERFORM H2
              MOVE 0 TO SW
              GO KARAR.
           IF SW = 53 AND DEG1(J) = SPACES GO Z4.
           IF SW = 13 AND DEG1(J) = SPACES MOVE 2 TO SATI
                      MOVE 0 TO SW GO KARAR.
           IF SW = 67 GO YUK-PEC2.
           IF SW = 68 GO AS-PEC2.
           IF SW = 52 GO YUKARI3.
           IF SW = 53 GO ASAGI3.
           IF SW = 13 MOVE 2 TO SATI
              MOVE DEG1(J) TO S-SIRA-NO S-SIRA-NO1 Z-SIRA-NO ISLEM-NO
              GO HH1.
       YUK-PEC2.
           IF JJJ < 23 GO Z4.
           IF JJJ > 22 AND JJJ < 45
              MOVE 1 TO J MOVE 2 TO SAT MOVE 1 TO K
              PERFORM SON3 22 TIMES
              MOVE 1 TO J MOVE 22 TO JJJ MOVE 1 TO K MOVE 0 TO K1 
              GO Z4.
           IF JJJ > 43 AND JJJ < 67
              MOVE 23 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM SON3 22 TIMES  
              MOVE 23 TO J MOVE 1 TO K MOVE 44 TO JJJ MOVE 0 TO K1 
              GO Z4.
           IF JJJ > 64 AND JJJ < 89
              MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM SON3 22 TIMES  
             MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 GO Z4.
           IF JJJ > 85 AND JJJ < 111 
              MOVE 67 TO J MOVE 2 TO SAT MOVE 1 TO K 
              PERFORM SON3 22 TIMES  
              MOVE 67 TO J    MOVE 1 TO K 
              MOVE 88 TO JJJ  MOVE 0 TO K1 GO Z4.
           IF JJJ > 106 AND JJJ < 133
              MOVE 89 TO J  MOVE 2 TO SAT  MOVE 1 TO K 
              PERFORM SON3 22 TIMES
              MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ
              MOVE 0 TO K1 GO Z4.
           IF JJJ > 127 AND JJJ < 155 
             MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K 
             PERFORM SON3 22 TIMES  
             MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ MOVE 0 TO K1
             GO Z4.
           IF JJJ > 148 AND JJJ < 177 
            MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM SON3 22 TIMES  
            MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ MOVE 0 TO K1
             GO Z4.
           IF JJJ > 169 AND JJJ < 199
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM SON3 UNTIL J = 176 OR DEG1(J) = SPACES
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ MOVE 0 TO K1
             GO Z4.
           IF JJJ > 190 AND JJJ < 221
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM SON3 UNTIL J = 198 OR DEG1(J) = SPACES
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ MOVE 0 TO K1
             GO Z4.
           IF JJJ > 211 AND JJJ < 243
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K
            PERFORM SON3 UNTIL J = 210 OR DEG1(J) = SPACES
            MOVE 199 TO J MOVE 1 TO K MOVE 210 TO JJJ MOVE 0 TO K1
             GO Z4.
           GO Z4.
       AS-PEC2.
           IF JJJ < 22 GO Z4.
           IF JJJ > 21 AND JJJ < 44 
              MOVE 23 TO J   MOVE 2 TO SAT   MOVE 1 TO K 
              PERFORM SON3 22 TIMES  
              MOVE 23 TO J   MOVE 44 TO JJJ   MOVE 1 TO K   MOVE 0 TO K1 
              GO Z4.
           IF JJJ > 43 AND JJJ < 66  
            MOVE 45 TO J MOVE 2 TO SAT MOVE 1 TO K 
            PERFORM SON3 22 TIMES  
             MOVE 45 TO J MOVE 1 TO K MOVE 66 TO JJJ MOVE 0 TO K1 
             GO Z4.
           IF JJJ > 65 AND JJJ < 88  
             MOVE 67 TO J    MOVE 2 TO SAT    MOVE 1 TO K 
             PERFORM SON3 22 TIMES  
             MOVE 67 TO J MOVE 1 TO K MOVE 88 TO JJJ MOVE 0 TO K1 GO Z4.
           IF JJJ > 87 AND JJJ < 110 
              MOVE 89 TO J   MOVE 2 TO SAT    MOVE 1 TO K 
            PERFORM SON3 22 TIMES  
            MOVE 89 TO J MOVE 1 TO K MOVE 110 TO JJJ MOVE 0 TO K1 GO Z4.
           IF JJJ > 109 AND JJJ < 132 
            MOVE 111 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM SON3 22 TIMES  
            MOVE 111 TO J MOVE 1 TO K MOVE 132 TO JJJ GO Z4.
           IF JJJ > 131 AND JJJ < 154 
            MOVE 133 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM SON3 22 TIMES  
            MOVE 133 TO J MOVE 1 TO K MOVE 154 TO JJJ GO Z4.
           IF JJJ > 153 AND JJJ < 176 
            MOVE 155 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM SON3 22 TIMES  
            MOVE 155 TO J MOVE 1 TO K MOVE 176 TO JJJ GO Z4.
           IF JJJ > 175 AND JJJ < 198 
            MOVE 177 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM SON3 22 TIMES  
            MOVE 177 TO J MOVE 1 TO K MOVE 198 TO JJJ GO Z4.
           IF JJJ > 197 AND JJJ < 220 
            MOVE 199 TO J MOVE 2 TO SAT MOVE 1 TO K MOVE 0 TO K1 
            PERFORM SON3 UNTIL J > 220 OR DEG1(J) = SPACES
            MOVE 199 TO J MOVE 1 TO K MOVE 220 TO JJJ GO Z4.
           GO Z4.
       ASAGI3.
           IF K > SON-1 MOVE SON TO K  ELSE       ADD 1 TO K J.
           GO Z4.
       YUKARI3.
           IF K < 2 MOVE 1 TO K     ELSE       SUBTRACT 1 FROM K J.
           GO Z4.
      *YUKARI.
      *    MOVE J TO J2.
      *    ADD 22 TO J2
      *    IF DEG1(J2) = SPACES GO 12.
       SAG-TARAF.
           ADD 1 TO SATI TT.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY 
              "                                                   "
               LINE SATI POSITION 30.
 
           DISPLAY D-ISLEM(TT) LINE SATI POSITION 30 LOW
                                    CONTROL CONTROL-VALUE
               D-KLUP-KOD2(TT) LINE SATI POSITION 38 LOW
               D-ACIKLAMA(TT) LINE SATI POSITION 52 LOW.
      *          D-NEREDEN(TT) LINE SATI POSITION 67 LOW.
       SAG-TARAF1.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY "                                 "
               LINE SATI POSITION 48.
           ADD 1 TO SATI. 

       TEMIZ3.
           DISPLAY  
             "                                                   "
                  LINE 2 POSITION 30
             "                                                   "
                  LINE 3 POSITION 30
             "      Doßum Yer :      " LINE 1 POSITION 41 LOW
             "    Doßum Tarih :      " LINE 2 POSITION 41 LOW
             "   òl Lisans No :      " LINE 3 POSITION 41 LOW
             "                                                   "
                  LINE 4 POSITION 30
                  DOGUM-YER LINE 1 POSITION 61 LOW
                DOGUM-GUN LINE 2 POSITION 61 LOW 
                DOGUM-AY  LINE 2 POSITION 64 LOW 
                DOGUM-YIL LINE 2 POSITION 67 LOW
                  GSGM-NO LINE 3 POSITION 61 LOW.
           MOVE 6 TO SATI.        MOVE 0 TO TT
           PERFORM SAG-TARAF 17 TIMES
           PERFORM H2.

      *    PERFORM KLUP  THRU KLUP1.
      *
      *          KAYIT    S i L M E
      *
       HS.
           DISPLAY SPACE LINE 22 ERASE EOS CIZ LINE 23 POSITION 1
            "   SiLME DURUMUNDASINIZ !  BiLGiSAYAR NO GiRiNiZ.  "
              LINE 24 POSITION 14 REVERSE.
       HSA.
           ACCEPT S-SIRA-NO1 LINE 8 POSITION 19 PROMPT NO BEEP ON
            EXCEPTION YO GO K1.
       HS1.
      *     DISPLAY SPACE LINE 23 ERASE EOS.
           MOVE S-SIRA-NO1 TO ISLEM-NO S-SIRA-NO.
           OPEN INPUT SIC-LIS.
       HS2.
           MOVE IL-KOD  TO IL-NO.
           READ SIC-LIS RECORD KEY SIC-LIS-KEY INVALID KEY GO HATA-S.
           DISPLAY S-AD  LINE 9  POSITION 19
                   S-SOY LINE 10 POSITION 19.
           GO HS6.
       HS3.
           ACCEPT S-AD LINE 9 POSITION 19 PROMPT NO BEEP
              ON EXCEPTION YO GO K.
           IF S-AD EQUAL SPACES GO HSA.
           MOVE S-AD TO ADI.         MOVE 1 TO K.
           PERFORM BUYUK 15 TIMES.   MOVE ADI TO S-AD.
           DISPLAY S-AD LINE 9 POSITION 19.
       HS4.
           ACCEPT S-SOY LINE 10 POSITION 19 PROMPT  NO BEEP ON
            EXCEPTION YO GO K.
           IF S-SOY EQUAL SPACES GO HS3.
           MOVE S-SOY TO ADI.       MOVE 1 TO K.
           PERFORM BUYUK 18 TIMES.
           MOVE ADI TO S-SOY.
           DISPLAY ADI LINE 10 POSITION 19.
           OPEN INPUT SIC-LIS.
           START SIC-LIS KEY EQUAL S-ADSOY INVALID KEY
            DISPLAY " ARANAN KòûòNiN PERSONEL BiLGiSiNi GiRiNiZ. "
             LINE 24 POSITION 28
            ACCEPT CEV LINE 24 POSITION 60 CLOSE SIC-LIS GO K.
       HS5.
           READ SIC-LIS NEXT AT END GO HATA-S.
           MOVE S-SIRA-NO TO ISLEM-NO S-SIRA-NO1.
           DISPLAY ISLEM-NO LINE 1 POSITION 19.
       HS6.
           CLOSE SIC-LIS.
           OPEN I-O LISANS .
       HS7.
           READ LISANS RECORD KEY LISANS-KEY INVALID KEY GO SIL1.
       HS24.
           DISPLAY SPACE  LINE 23 ERASE EOS
             "  S_ Silme , <ENTER>_ Vazgeáme    < >"
             LINE 24 POSITION 27 REVERSE.
           ACCEPT CEV LINE 24 POSITION 62 PROMPT NO BEEP
              ON EXCEPTION YO
            CLOSE LISANS         GO K1.
           IF CEV = "S" OR CEV  = "s"   NEXT SENTENCE
                 ELSE
             CLOSE LISANS
             DISPLAY SPACE LINE 23 ERASE EOS
               " Kayçt Silinmedi  * *  Baüka Kayçt Varsa (E/e) Giriniz"
                 LINE 24 POSITION 14
              GO HS25.
       HS241.
           DELETE LISANS INVALID KEY GO SIL1.
       SIL1.
           CLOSE LISANS.
           OPEN I-O SIC-LIS.
           MOVE IL-KOD  TO IL-NO.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           READ SIC-LIS RECORD KEY SIC-LIS-KEY INVALID KEY GO HATA-S.
           DELETE SIC-LIS INVALID KEY GO HATA.
           CLOSE SIC-LIS.
       DDD.
           DISPLAY SPACE LINE 23 ERASE EOS
             "** Kayçt Silindi ** Silinecek Kayçt Varsa (E/e) Giriniz"
                 LINE 24 POSITION 14 REVERSE.
       HS25.
           ACCEPT CEV LINE 24 POSITION 70 PROMPT.
           IF CEV = "E" OR CEV = "e" GO HS.
           GO K1.

      *    
      *                  Y A Z I C I 
      *
       YAZICI.
           DISPLAY CIZ LINE 1 POSITION 1 ERASE
             "                                          " 
             LINE 2 POSITION 1 REVERSE    
           "                             YAZICI DôKöMö " LINE 2 POSITION
              39 REVERSE CIZ LINE 3 POSITION 1
           "     Tarih (GÅn/Ay/Yçl):   /  /     " 
               LINE 13 POSITION 25 LOW
           "YAZICI ya 132'lik Kaßçt Yerleütiriniz ."
               LINE 20 POSITION 15 REVERSE LOW
                CIZ LINE 23 POSITION 1.
       P1.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 23 ERASE EOS CONTROL CONTROL-VALUE
           ACCEPT LISANS-GUN LINE 13 POSITION 50 UPDATE LOW NO BEEP
                  ON EXCEPTION SW GO K1. 
           IF LISANS-GUN < 1 OR LISANS-GUN > 31 GO P1. 
       P11.
           DISPLAY " " LINE 23 ERASE EOS.
           ACCEPT LISANS-AY LINE 13 POSITION 53 UPDATE LOW NO BEEP
                  ON EXCEPTION SW GO P1. 
           IF LISANS-AY < 1 OR LISANS-AY > 12 GO P1. 
       P2.
           ACCEPT LISANS-YIL LINE 13 POSITION 56 UPDATE LOW NO BEEP
              PROMPT ON EXCEPTION SW GO P11. 

       YAZMA.
           DISPLAY " " LINE 23 ERASE EOS
            "  YAZICI HAZIRSA <ENTER>'A DOKUNUN  ,<Esc>_ Vazgecme  "
            LINE 23 POSITION 18 REVERSE LOW BLINK.
           ACCEPT CEV LINE 23 POSITION 76 PROMPT ON EXCEPTION SW GO P2. 
       DOSYA-AC.
           OPEN INPUT LISANS.  
           MOVE 1 TO BRANS33 .
           IF HA = "35" DISPLAY 
            "  KAYIT BULUNAMADI !!... <ENTER>'A DOKUNUN     ' "
               LINE 21 POSITION 19 REVERSE 
               LOW BLINK CONTROL CONTROL-VALUE 
               CLOSE LISANS
               ACCEPT CEV LINE 21 POSITION 66 
             DISPLAY "                                                 "
             LINE 21 POSITION 19 
             GO K1.
           START LISANS KEY NOT LESS THAN LISANS-KEY INVALID KEY GO
              LISANS-OKU.
           READ LISANS NEXT AT END GO LISANS-OKU.
       LISANS-OKU.
           MOVE BRANS33 TO BRANS4.
           CLOSE LISANS.
           OPEN INPUT SIC-LIS LISANS.
           START LISANS KEY NOT LESS THAN LISANS-KEY 
                 INVALID KEY GO HATA.
           DISPLAY "Bilg.No : " LINE 15 POSITION 2.
           OPEN OUTPUT PRIN.
           MOVE AYLAR(LISANS-AY) TO Z-AYAD.
       BASLIK-YAZ.
           PERFORM BRANS.
           MOVE BRANS-ADI TO Z-BRANS-ADI.
           DISPLAY SPACES LINE 23 ERASE EOS
            "  **   YAZICIDAN  DôKöM  ALINIYOR  **   "
              LINE 24 POSITION 23 LOW BLINK.
           WRITE DOKUM FROM BAS1.       WRITE DOKUM FROM BAS2.
       P6.
           READ LISANS NEXT AT END GO SAYFA-TOP.
       P3.
           IF BRANS33 NOT = BRANS4
              COMPUTE SAY = 64 - SAY          PERFORM SAYFA-TOP
              WRITE DOKUM FROM BOS AFTER SAY
              PERFORM BASLIK-YAZ             
           MOVE BRANS33 TO BRANS4.
           MOVE ISLEM-NO TO S-SIRA-NO Z-SIRA-NO  D-SIRA-NO.
           DISPLAY Z-SIRA-NO LINE 15 POSITION 12.
           MOVE IL-KOD  TO IL-NO.
           READ SIC-LIS RECORD KEY SIC-LIS-KEY INVALID KEY
                DISPLAY "*** PERSONEL BULUNAMADI ***"  LINE 24 
                POSITION 15 REVERSE
      *         PERFORM HATA
                GO P6.
           ADD 1 TO SAY1.
       HESAP.
           MOVE SAY1  TO Z-SIRA-NO1.    MOVE S-AD       TO Z-AD.
           MOVE S-SOY TO Z-SOY.        
       NET-AL.
       P7A.
           WRITE DOKUM FROM SATIR1.        WRITE DOKUM FROM BOS.
           ADD 2 TO SAY.
       P8.
           IF SAY > 62
              WRITE DOKUM FROM BOS AFTER 3
              PERFORM BASLIK-YAZ    GO P6.
           GO P6.
       SAYFA-TOP.
           IF SAY > 62 WRITE DOKUM FROM BOS AFTER 8.
      *    DISPLAY Z-EKLISANS-TUT LINE 15 POSITION 32.
       GEN-TOP.
           IF SAY > 62 WRITE DOKUM FROM BOS AFTER 8.
       GEN-YAZ. 
           CLOSE PRIN SIC-LIS LISANS.
           DISPLAY SPACES  LINE 23 ERASE EOS
            "   **    D ô K ö M    B i T T i   **   "
              LINE 25 POSITION 23 REVERSE LOW BLINK.
           ACCEPT CEV LINE 25 POSITION 78
             PROMPT ON EXCEPTION SW GO K1.
           GO K1.

      *
      *             LòSANS òûLEM TARòH TAKòBò
      *

       KLUP-DAG.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY 
            " SòCòL LòSANS                            "
              LINE 1 POSITION 1 REVERSE  ERASE CONTROL CONTROL-VALUE
           "                      KLöP DA¶ILIMI DôKöMö " LINE 1 POSITION
               39 REVERSE 
            MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY
            "     Tarih (GÅn/Ay/Yçl):   /  /     " LINE 13 POSITION 10
                LOW CONTROL CONTROL-VALUE
            "         Branü Kod/Adç :" LINE 14 POSITION 10 LOW
                CIZ LINE 22 POSITION 1.
       G1.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 23 ERASE EOS
                   CONTROL CONTROL-VALUE
           ACCEPT LISANS-GUN LINE 13 POSITION 35 UPDATE LOW NO BEEP
                  ON EXCEPTION SW GO K1.
           IF LISANS-GUN < 1 OR LISANS-GUN > 31 GO G1.
       G11.
           DISPLAY " " LINE 23 ERASE EOS.
           ACCEPT LISANS-AY LINE 13 POSITION 38 UPDATE LOW NO BEEP
                  ON EXCEPTION SW GO G1.
           IF LISANS-AY < 1 OR LISANS-AY > 12 GO G11.
       G2.
           IF SW = 7 MOVE 1 TO BB GO BRANS-LISTE.
           ACCEPT LISANS-YIL LINE 13 POSITION 41 UPDATE LOW NO BEEP
                  PROMPT ON EXCEPTION SW GO G11.
       GH1.
           DISPLAY " " LINE 23 ERASE EOS
              "<F7> Branü Listesi " LINE 25 reverse.
           ACCEPT BRANS33 LINE 14 POSITION 35 UPDATE LOW NO BEEP
                  ON EXCEPTION SW GO G2. 
           IF BRANS33 = 0 GO GH1.
           PERFORM BRANS THRU BRANS1.
       gh11.
           DISPLAY BRANS-ADI LINE 14 POSITION 40 LOW.
       GYAZMA.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 23 ERASE EOS
                  CONTROL CONTROL-VALUE
           DISPLAY "<F1> Ekran, <F2> Yazçcç " LINE 25 POSITION 1 
                  REVERSE LOW.
           ACCEPT CEV LINE 25 POSITION 40 REVERSE PROMPT NO BEEP ON
              EXCEPTION SW GO GH1. 
           GO GYAZMA.
       GYAZMA1.
           DISPLAY " " LINE 23 ERASE EOS
            " YAZICI ya 80'lik Kaßçt Yerleütiriniz . "
              LINE 20 POSITION 1 REVERSE LOW
            "  YAZICI HAZIRSA <ENTER>'A DOKUNUN , <Esc>_ Vazgeáme  "
              LINE 23 POSITION 18 REVERSE LOW BLINK.
           ACCEPT CEV LINE 23 POSITION 76 PROMPT ON EXCEPTION SW GO GH1. 
       DOSYA-AC1.
           OPEN INPUT SIC-LIS LISANS. 
           START LISANS KEY NOT LESS THAN LISANS-KEY
                     INVALID KEY GO HATA.
           MOVE BRANS33 TO BRANS4.
           DISPLAY "Bilg.No : " LINE 15 POSITION 2.
           OPEN OUTPUT PRIN.    MOVE AYLAR(LISANS-AY) TO Z-AYAD1.
           MOVE LISANS-GUN TO Z-GUN1  MOVE LISANS-YIL TO Z-YIL1.
       BASLIK-YAZ1.
      *     PERFORM BRANS THRU BRANS1.
           MOVE BRANS-ADI TO Z-BRANS-ADI1.
           DISPLAY SPACES LINE 23 ERASE EOS
            "  **   YAZICIDAN  DôKöM  ALINIYOR  **   "
              LINE 24 POSITION 23 LOW BLINK.
           WRITE DOKUM FROM BAS11.       WRITE DOKUM FROM BAS21.
           WRITE DOKUM FROM BAS31.       WRITE DOKUM FROM BAS61.
           WRITE DOKUM FROM BAS41.       WRITE DOKUM FROM BAS51.
           WRITE DOKUM FROM BAS61.       MOVE 7 TO SAY.
       G6.
           READ LISANS NEXT AT END GO G-BITTI.
       G7.
           IF BRANS33 NOT = BRANS4 GO G-BITTI.
           MOVE BRANS33 TO BRANS4
           MOVE ISLEM-NO TO S-SIRA-NO Z-SIRA-NO1.
           DISPLAY Z-SIRA-NO1 LINE 15 POSITION 12.
           MOVE IL-KOD  TO IL-NO.
           READ SIC-LIS RECORD KEY SIC-LIS-KEY INVALID KEY
                DISPLAY "*** PERSONEL BULUNAMADI ***"  LINE 13 
                POSITION 15 CLOSE LISANS PRIN PERFORM HATA.
           ADD 1 TO SAY1.
      *    MOVE SAY1       TO Z-SIRA-NO11.   MOVE S-AD   TO Z-AD1.
      *    MOVE S-SOY      TO Z-SOY1.    
           WRITE DOKUM FROM SATIR2.          WRITE DOKUM FROM BOS.
           ADD 2 TO SAY.
       G8.
           IF SAY > 62 WRITE DOKUM FROM BOS AFTER 3
                       PERFORM BASLIK-YAZ     GO G6.
           GO G6.
       G-BITTI.
           CLOSE PRIN SIC-LIS LISANS.
           DISPLAY SPACES  LINE 23 ERASE EOS
            "   **    D ô K ö M    B i T T i   **   "
              LINE 25 POSITION 23 REVERSE LOW BLINK.
           ACCEPT CEV LINE 25 POSITION 78 PROMPT ON EXCEPTION SW GO K1.
           GO KLUP-DAG.

       KLUP.
           OPEN INPUT KLUP.
           READ KLUP RECORD KEY KLUP-KEY INVALID KEY 
                CLOSE KLUP GO KLUP1.
           CLOSE KLUP.
       KLUP1.

       BRANS.
           MOVE SPACES TO BRANS-ADI.
           OPEN INPUT BRANS.
           READ BRANS RECORD KEY BRANS-NO INVALID KEY
                MOVE SPACES TO BRANS-ADI
             GO BRANS1.
       BRANS1.
           CLOSE BRANS.

       SAYFA.
           IF J = 0 MOVE 1 TO J.
           MOVE DEG1(J) TO S-SIRA-NO1 S-SIRA-NO.
           PERFORM SIC-LIS-OKU THRU SIC-LIS-OKU2.

       SIC-LIS-OKU.
           OPEN INPUT SIC-LIS.
           MOVE IL-KOD  TO IL-NO.
           READ SIC-LIS RECORD KEY SIC-LIS-KEY INVALID KEY
                DISPLAY "            " LINE 9  POSITION 27 LOW
                        "            " LINE 10 POSITION 27 LOW
                GO SIC-LIS-OKU2.
               DISPLAY S-AD LINE 2 POSITION 19 LOW
                      S-SOY LINE 3 POSITION 19 LOW
                   CINSIYET LINE 4 POSITION 19 LOW
                  DOGUM-YER LINE 1 POSITION 55 LOW
                   BABA-ADI LINE 1 POSITION 69 LOW
                  DOGUM-GUN LINE 2 POSITION 61 LOW
                   DOGUM-AY LINE 2 POSITION 64 LOW
                  DOGUM-YIL LINE 2 POSITION 67 LOW
                    GSGM-NO LINE 3 POSITION 61 LOW.

       SIC-LIS-OKU2.
           DISPLAY Z-SIRA-NO LINE 8 POSITION 28 LOW.
           CLOSE SIC-LIS.
      *    PERFORM ACIL THRU AK.

       SIC.  
           MOVE KLUP-KOD TO KLUP-NO KLUP-KOD2
           PERFORM KLUP THRU KLUP1.
           DISPLAY KLUP-KOD LINE 11 POSITION 27 LOW
                   KLUP-ADI LINE 11 POSITION 34 LOW.
 
       BUYUK.
          COPY "BUYUK.CBL".

       HATA.
           DISPLAY SPACE  LINE 23 ERASE EOS.
           IF HA = "91" DISPLAY "YAPISAL BOZUKLUK VAR"
            LINE 24 POSITION 10 REVERSE.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
            LINE 24 POSITION 10 REVERSE. 
           IF HA = "24" DISPLAY "DiSK FULL"
            LINE 24 POSITION 18 REVERSE.
       HATA-I.
           PERFORM HATA.
           IF HA = "23" DISPLAY
            "LISANS.DAT DOSYASINDA KAYIT BULUNAMADI" 
            LINE 24 POSITION 10 REVERSE.
           DISPLAY "ENTER' A DOKUNUN" LINE 24 POSITION 55 REVERSE.
           ACCEPT CEV LINE 24 POSITION 75.
           CLOSE LISANS.
       HATA-S.
           PERFORM HATA.
           IF HA = "23" DISPLAY "PERSONEL BiLGi KAYDI BULUNAMADI" 
            LINE 24 POSITION 10 REVERSE BLINK.
           DISPLAY "BiLGiSiNi GiRiNiZ" LINE 24 POSITION 55 REVERSE.
           ACCEPT CEV LINE 24 POSITION 75.
           CLOSE SIC-LIS GO K1.
       HATA-V.
           PERFORM HATA.
           IF HA = "23" DISPLAY "VERGò MATRAH KAYDI BULUNAMADI" 
            LINE 24 POSITION 10 REVERSE BLINK.
           DISPLAY "BiLGiSiNi GiRiNiZ" LINE 24 POSITION 55 REVERSE.
           ACCEPT CEV LINE 24 POSITION 75.
      *     CLOSE VERGIMAT GO K1.
       MENU.
           EXIT PROGRAM.
       END PROGRAM.