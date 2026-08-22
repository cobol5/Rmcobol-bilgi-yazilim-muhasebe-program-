      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.   MUH-FISLERI.
       AUTHOR.     HASAN TURAN.
       DATE-WRITTEN.  11/12/2001.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. PLEXUS-P75.
       OBJECT-COMPUTER. PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BILGI ASSIGN TO RANDOM "BILGI.DAT"
                  ORGANIZATION INDEXED          ACCESS MODE DYNAMIC
                  RECORD KEY BILGI-NO           FILE STATUS HA.
           COPY "SABIT1.CBL".
           COPY "BASLIK1.CBL".
      *    COPY "MAL-NO1.CBL".
           COPY "HES-NO2.CBL".
           COPY "CESIT1.CBL".
           COPY "SON1.CBL".
           COPY "FIS1.CBL".
           COPY "FISYAZ1.CBL".
      *    COPY "DEMIR1.CBL".
           COPY "GIDER1.CBL".
           SELECT ENDLESS ASSIGN TO RANDOM END-SON
                  ORGANIZATION LINE SEQUENTIAL
                  FILE STATUS HA.
           SELECT DEVIR-AYN ASSIGN TO RANDOM DEVIR-AYN-DAT
                  ORGANIZATION INDEXED       ACCESS MODE DYNAMIC
                  RECORD KEY DEVIR-AYN-NO    FILE STATUS HA.
      *    COPY "END1.CBL".
           SELECT BANK-NO ASSIGN TO RANDOM "BANK-NO.DAT"
                  ORGANIZATION INDEXED      ACCESS MODE DYNAMIC
                  RECORD KEY BANKA-NO
                  ALTERNATE RECORD KEY BANKA-ADI WITH DUPLICATES
                  FILE STATUS HA.
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-BANKNO.CBL".
       COPY "FD-END.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-FIS.CBL".
       COPY "FDFISYAZ.CBL".
       COPY "FD-GIDER.CBL".
      *COPY "FD-DEMIR.CBL".
       COPY "FD-SON.CBL".
      *COPY "FD-MALNO.CBL".
       COPY "FD-HESNO.CBL".
       COPY "FD-CESIT.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-DV-AYN.CBL".
       COPY "FD-SABIT.CBL".

       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM PIC X(140).

       WORKING-STORAGE SECTION.
       1 END-SON.
         2               PIC X(5) VALUE "AYNI1".
         2               PIC X(4) VALUE ".DAT".
       1 SON-DAT.
         2               PIC X(3) VALUE "SON".
         2 SON-YIL       PIC 9999.
         2               PIC X(4) VALUE ".DAT".

       1 DEVIR-AYN-DAT.
         2               PIC XXXX VALUE "DEVR".
         2 DEVIR-YIL     PIC 9999.
         2 NOKTA         PIC X    VALUE ".".
         2 DAT-1         PIC XXX  VALUE "DAT".

       1 FIS-DAT.
          2              PIC XXX VALUE "FIS".
          2 T-YIL3       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".

       1 FIS-BAK.
          2              PIC XXXX VALUE "GELY".
          2 T-YIL33      PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".
           
       1 SEC2.
         2 Z-EKSIK      PIC ZZZZZ.ZZ      OCCURS 15 TIMES.
       1 DATA-YIL       PIC XXXX.

       1 ZSEC1.
         2 DEG3         PIC ZZZZZZ,ZZZZZZ OCCURS 15  TIMES.
         2 Y-DEG4       PIC Z(3)          OCCURS 15  TIMES.
         2 DEG4A        PIC X(30)         OCCURS 260 TIMES.
         2 DEG5         PIC X(6)          OCCURS 15  TIMES.
         2 Z-ALT        PIC Z(3)          OCCURS 15  TIMES.
         2 DEG6         PIC X(8)          OCCURS 15  TIMES.

       1 ESEC.
         2 HESS-NO      PIC X(17)         OCCURS 1200 TIMES.
         2 DIZ-ADI      PIC X(24)         OCCURS 1200 TIMES.
      *  2 Z-KDV-ORAN3  PIC ZZ.Z          OCCURS 200  TIMES.
         2 KDV-DAHIL3   PIC X             OCCURS 200  TIMES.
      *  2 BIR-FIYAT    PIC ZZZZZZ        OCCURS 200  TIMES.
       1 E-TARIH.
         2 ZZ-GUN       PIC ZZ               OCCURS 19 TIMES.
         2 ZZ-AY        PIC ZZ               OCCURS 19 TIMES.
         2 ZZ-YIL       PIC ZZZZ             OCCURS 19 TIMES.
         2 O-GUN        PIC 99               OCCURS 15 TIMES.
         2 O-AY         PIC 99               OCCURS 15 TIMES.
         2 O-YIL        PIC 9999             OCCURS 15 TIMES.
         2 ZO-GUN       PIC ZZ               OCCURS 15 TIMES.
         2 ZO-AY        PIC ZZ               OCCURS 15 TIMES.
         2 ZO-YIL       PIC ZZZZ             OCCURS 15 TIMES.
         2 Z-SIL        PIC Z(5).Z           OCCURS 15 TIMES.
         2 Z-BORC       PIC ZZZZ,ZZZ,ZZZZZZ  OCCURS 260 TIMES.
         2 Z-ALACAK     PIC ZZZZ,ZZZ,ZZZZZZ  OCCURS 260 TIMES.
         2 Y-SAYAC      PIC 999              OCCURS 260 TIMES.
      *  2 KDV-ORAN1    PIC 99V9             OCCURS 19 TIMES.
      *  2 Z-KDV-ORAN1  PIC ZZ.Z             OCCURS 19 TIMES.
         2 KDV-MIKTAR   PIC 9(12)            OCCURS 19 TIMES.
         2 Z-KDV-MIKTAR PIC ZZZZ,ZZZ,ZZZ     OCCURS 19 TIMES.

       1 ASAYI.
         2 BORC1          PIC 9(15)      OCCURS 260 TIMES.
         2 ACIKLAMA       PIC X(30)      OCCURS 260 TIMES.
         2 BORC           PIC 9(14)      OCCURS 260 TIMES.
         2 ALACAK         PIC 9(14)      OCCURS 260 TIMES.
         2 HESAPNO        PIC X(18)      OCCURS 260 TIMES.
         2 HESAPNOA       PIC X(5)       OCCURS 260 TIMES.
         2 SAYI3          PIC 9(3)       OCCURS 2   TIMES.

       77 SSS             PIC 9.
       77 K2              PIC 999.
       77 BB              PIC 99.
       77 LALE            PIC 9.
       77 HES-KOD-ANA2    PIC X(4).
       77 SON-SAYAC       PIC 999.
         
       77 CIZ11           PIC X(134) VALUE ALL "ƒ".
       77 ZZ-BORC         PIC ZZZZZZZZZ,ZZZZZZ.
       77 ZZ-ALACAK       PIC ZZZZZZZZZ,ZZZZZZ.
       77 ZZ-KDV-MIKTAR   PIC ZZZZZZ,ZZZZZZ.
       77 Z-NAKLI-TUTAR   PIC ZZZZZ,ZZZ,ZZZ.
       77 NAKLI-TUTAR1    PIC 9(14).
       77 BORC5         PIC 9(16).
       77 ALACAK5       PIC 9(18).
       77 T-BORC          PIC 9(14).
       77 T-ALACAK        PIC 9(18).
       77 TALACAK        PIC 9(14).
       77 TBORC1         PIC 9(14).

       77 KDV-ORAN2       PIC 99V9.
       77 Z-KDV-ORAN2     PIC ZZ.Z.
       77 KDV-MATRAH      PIC 9(14).
       77 KDV-TUTAR       PIC 9(14).
       77 T-AY2           PIC 9(2).
       77 SATIR-SAY       PIC 9(5).
       77 ALINAN          PIC 9(8)V99.
       77 T-ALINAN        PIC 9(15).
       77 T-MALIYET       PIC 9(15).
       77 HESAP-KOD5       PIC X.
       77 FARK            PIC S9(13).
       77 GELEN           PIC 9(14).
       77 CIKAN           PIC 9(14).
       77 Z-GELEN         PIC ZZZZZZZ,ZZZ,ZZZ,ZZZ.
       77 Z-CIKAN         PIC ZZZZZZZ,ZZZ,ZZZ,ZZZ.
       77 Z-FARK          PIC -------,---,---,ZZZ.
       77 EKSIK-TUT       PIC 9(13).
       77 YER-NO1         PIC 9999.
       77 AMB             PIC 9999.
       77 J                PIC 9999.
       77 JJ               PIC 9999.
       77 JJ2              PIC 9999.
       77 JJJ            PIC 9999.
       77 J1               PIC 9999.
       77 GEL              PIC 9999.
       77 SAF              PIC 9999.
       77 SAF2            PIC 9999.
       77 YOK             PIC 9.
       77 MM              PIC 9999.
       77 B               PIC 9999.
       77 B1             PIC 9999.
       77 S              PIC 9999.
       77 T              PIC 9999.
       77 J2             PIC 9999.
       77 K4             PIC 9999.
       77 SW             PIC 99.
       77 SWW            PIC 99.
       77 HESAP-NO2      PIC XXXXXXX.
       77 HESAP3         PIC 9999.
       77 HESAP-ADI1     PIC X(17).
       77 HESAP4         PIC 9999.
       77 Z-HESAP-ADI2   PIC X(5).
       77 ADA            PIC 99.
       77 SATI           PIC 999.
       77 NEY            PIC 99.
       77 S-SON          PIC 9999.
       77 SONZ           PIC 999.
       77 SONA           PIC 999.
       77 SON-1          PIC 999.
       77 DON            PIC 999.
       77 DON-1          PIC 999.
       77 SONN           PIC 9999.
       77 D              PIC 999.

       77 SONZ-1               PIC 999.
       77 DONZ                 PIC 999.
       77 DONZ-1               PIC 999.
       77 ZGID-FIS-CILT        PIC ZZZ.
       77 ZGID-FIS-YAPRAK1     PIC ZZZ.
       77 YY-KHESAPNO          PIC 9(3).
       77 SIL1                 PIC Z(15).
       77 SIL2                 PIC Z(14).
       77 SIL3                 PIC Z(14).
       77 SIL4                 PIC Z(5).
       77 SIL5                 PIC ZZ.
       77 I             PIC 999.
       77 K             PIC 999.
       77 K-SIL         PIC 999.
       77 KK            PIC 999.
       77 KK1           PIC 999.
       77 K3            PIC 999.
       77 E-RED-NO1     PIC 999.
       77 NOKTA         PIC X VALUE ".".
       77 HATA-PRINT    PIC XX.

       1 SAY1.
          2 P           PIC 9 OCCURS 18 TIMES.

       1  ADI.
          2 AAA         PIC X OCCURS 25 TIMES.

       1 ADI-K.
          2 KARSILAS    PIC X OCCURS 25 TIMES.

       77 SAYI         PIC 9(18).
       77 H            PIC XX.
       77 Z-I          PIC ZZZ.
       77 N            PIC 9999.
       77 N1           PIC 999.
       1 YAZI.
      *  2 PIC X(26)     VALUE " Yukarçda cinsleri yazçlç ".
         2 YAZ           PIC X OCCURS 120 TIMES.

       1 NAKIT-SATIR27.
      *  2 PIC X(17)     VALUE " Yukarçda yazçlç ".
         2 PARA-YAZ      PIC X(90).

       1 HARF-YAZ1.
         2 HARF-YAZ-A    PIC X(80).

       1 HARF-YAZ2.
         2 HARF-YAZ-B    PIC X(80).

       1 HESAP-NO4.
         2 YA-HESAPNO      PIC 99.
         2 A-HESAPNO       PIC 99.
         2 A-SAYI5         PIC 9(4).

       77 Z-MALZ-KOD     PIC X(7).
       77 Z-BANKA-ADI    PIC X(7).
       77 Z-FASIL        PIC ZZ.
       77 Z-MADDE        PIC ZZZZ.
       77 A              PIC 99.
       77 AA             PIC 9.
       77 AA2            PIC 9.
       77 AAAA           PIC 9.
       1 BOS             PIC X VALUE " ".
       77 DATE-1         PIC X(6).

       1 TARIH1 REDEFINES DATE-1.
          2 T1-YIL        PIC 9(2).
          2 T-AY          PIC 9(2).
          2 T-GUN         PIC 9(2).

       1 T-YIL1.
          2 TX-YIL1      PIC 9(2).
          2 TX-YIL2      PIC 9(2).

       77 T-AY1       PIC 9(2).
       77 T-GUN1      PIC 9(2).
       77 TT-YIL       PIC 9(4).
       77 T-YIL        PIC 9(4).
       77 T-YIL2       PIC 9(4).
       77 AY1          PIC 9(2).
       77 GUN1         PIC 9(2).
       77 SAT          PIC 999.
       77 CEV          PIC X    VALUE "±".
       77 L            PIC 99.
       77 LL           PIC 999.
       77 L1           PIC 99.
       77 K1           PIC 99.
       77 YO           PIC 99.
       77 HA           PIC XX.
       77 CILT1        PIC 999.
       77 YAPRAK1      PIC 9(6).
       77 SIF          PIC XXXX.
       77 TEMIZ        PIC X(13).
       77 SAY          PIC 99.
       77 KON-SAYI3    PIC 9(13).
       77 AL           PIC X.
       77 CIZ          PIC X(80)  VALUE ALL "ƒ".
       77 CIZ1         PIC X(121) VALUE ALL "ƒ".

       1 BAS1.
         2 PIC XXx     VALUE " ".
         2 Z-BASLIK1   PIC X(42).
         2 PIC X(42)   VALUE ALL " ".
         2 PIC X(14)   VALUE "      Fiü No :".
         2 PIC X       VALUE "".
         2 Z-YAPRAK    PIC Z(6).

       1 Z-TARIH.
         2 PIC X(63)   VALUE ALL " ".
         2 PIC X(15)   VALUE "   Yevmiye No :".
         2 Z-YEV-NO    PIC  X(7).
         2 PIC X(5)   VALUE ALL " ".
         2 Z-SISTEM.
           3 PIC X(10)   VALUE "   Tarih :".
           3 PIC X       VALUE "".
           3 Z-GUN     PIC  Z(2).
           3 PIC X     VALUE "/".
           3 Z-AY      PIC  Z(2).
           3 PIC X     VALUE "/".
           3 Z-YIL     PIC  Z(4).

       1 BAS51.
         2 PIC X(37)   VALUE ALL " ".
         2 PIC X       VALUE "".
         2 PIC X(24)   VALUE " ACILIû Fòûò ".
       1 BAS52.
         2 PIC X(37)   VALUE ALL " ".
         2 PIC X       VALUE "".
         2 PIC X(24)   VALUE " MAHSUP Fòûò ".
       1 BAS53.
         2 PIC X(37)   VALUE ALL " ".
         2 PIC X       VALUE "".
         2 PIC X(24)   VALUE " TEDòYE Fòûò ".
       1 BAS54.
         2 PIC X(37)   VALUE ALL " ".
         2 PIC X       VALUE "".
         2 PIC X(24)   VALUE " TAHSòL Fòûò ".
       1 BAS55.
         2 PIC X(37)   VALUE ALL " ".
         2 PIC X       VALUE "".
         2 PIC X(24)   VALUE " KAPANIû Fòûò ".

       1 BAS6.
        2 PIC X(62) VALUE
       "⁄ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒ".
        2 PIC X(62) VALUE
        "ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¬ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒø".

       1 BAS9.
        2 PIC X(62) VALUE
       "¿ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒ".
        2 PIC X(62) VALUE
         "ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ¡ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒŸ".

       1 BAS7.
        2 PIC X(62) VALUE
       "≥ Hesap           ≥  Hesap                         ≥          ".
        2 PIC X(62) VALUE
        "                    ≥                 ≥                    ≥".

       1 BAS8.
        2 PIC X(62) VALUE
       "≥ Kod             ≥  Adç                           ≥  Aáçklama".
        2 PIC X(62) VALUE
        "                    ≥          Borá   ≥           Alacak   ≥".

       1 SATIR.
         2 Z-HESAP-KOD-H.
           3 Z-HES-KOD-ANA   PIC X(4).                                   HES-KOD
           3 Z-HES-KOD-YAN   PIC X(3).                                   HES-KOD
           3 Z-HES-KOD-ALT   PIC X(4).                                   HES-KOD
           3 Z-HES-KOD-ALT1   PIC X(3).                                  HES-KOD
           3 Z-HES-KOD-ALT2   PIC X(4).                                  HES-KOD
         2 PIC X           VALUE " ".
         2 Z-HESAP-ADI     PIC X(33).
         2 Z-ACIKLA        PIC X(26)B.
         2 Z-BORC2         PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.
         2 Z-ALACAK2       PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.

       1 AS.
         2 Z-ACIKLAMA      PIC X(19).
         2 PIC X           VALUE " ".
         2 Z-CESIT-ADI1    PIC X(7).
         2 SAT4-1          PIC Z(3).
         2 X-BIRIM         PIC BX(6).
         2 PIC X           VALUE " ".
         2 Z-GUN2          PIC ZZ.
         2 PIC X           VALUE ".".
         2 Z-AY2           PIC ZZ.
         2 PIC X           VALUE ".".
          2 Z-YIL2          PIC ZZZZ.
         2 Z-EVRAK-NO      PIC BX(9).

       1 NAKLI-SATIR.
         2 PIC X(27)         VALUE "             Nakli YekÅn : ".
         2 NAK-MIKTAR        PIC ZZZZ,ZZZ.ZZ.
         2 PIC X(16)         VALUE " ".
         2 NAK-TUTAR         PIC ZZZZZ,ZZZ,ZZZ,ZZZ.

       1 BAS14.
         2 Z-TESLIMAT        PIC BX(11).
         2 Z-KISA-AD         PIC BX(17).
         2 Z-BANKA-HESAP-NO  PIC X(15).

       1 BAS16.
         2 X-AMIR3      PIC X(25).
         2 X-AMIR4      PIC X(25).
         2 X-AMIR2      PIC X(25).
         2 X-AMIR1      PIC X(25).
         2 X-AMIR0      PIC X(25).

       1 BAS17.
      *  2 PIC X(14)    VALUE ALL " ".
         2 MUH-SEF      PIC X(25).
         2 AYN-MEM      PIC X(25).
         2 SUB-MUD      PIC X(25).
         2 IL-MUD       PIC X(25).
         2 X-ITA-AMIR   PIC X(25).

       1 A-BAS16.
         2 PIC X(14)   VALUE ALL " ".
         2 A-AMIR3     PIC X(28).
         2 A-AMIR2     PIC X(29).
         2 A-AMIR1     PIC X(27).

       1 A-BAS17.
         2 PIC X(14)   VALUE ALL " ".
         2 A-MUH-SEF   PIC X(28).
         2 A-SUB-MUD   PIC X(29).
         2 A-IL-MUD    PIC X(27).

       77 YEV-NO1   PIC  X(7).
       COPY "RENK.CBL".
       77 EXPANDED-STATUS  PIC X(4).
       77 EX               PIC X(11) VALUE "BAKIM1.EXE".
       77 LG-CILT          PIC 99.
       77 LG-YAPRAK        PIC 999.
       77 F-CINS2          PIC 99.
       LINKAGE SECTION.
       77 FF-CINS          PIC 99.
       77 DEMO             PIC 99.
       PROCEDURE DIVISION  USING FF-CINS DEMO.
      *PROCEDURE DIVISION.
       DECLARATIVES.
       YO1 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON FIS  PRIN SON
              ENDLESS AMIR GIDER BANK-NO HES-NO YER BILGI DEVIR-AYN 
             FISYAZ.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           ACCEPT DATE-1 FROM DATE.
           MOVE 20 TO TX-YIL1.          MOVE T1-YIL TO TX-YIL2.
           MOVE T-YIL1  TO Z-YIL T-YIL2 T-YIL3 
           MOVE T-GUN   TO Z-GUN GUN-B.
           MOVE 1  TO K L YAPRAK1       MOVE T-AY TO T-AY2 AY-B Z-AY.
           INITIALIZE   ASAYI ESEC  ZSEC1 E-TARIH.
           MOVE 0      TO K3 SAF SAF2.

           OPEN INPUT BASLIK.
           MOVE 1 TO BAS-KEY.
           READ BASLIK RECORD KEY BAS-KEY INVALID KEY GO RENK-1.
       AA.
           MOVE BASLIK1 TO Z-BASLIK1.
      *    MOVE BASLIK2 TO Z-BASLIK2 .
       RENK-1.
           CLOSE BASLIK.

       AMIR-YAZ.
           OPEN INPUT AMIR.
           PERFORM DOSYA-KONTROL-A.       MOVE 1 TO AMIR-KEY.
           READ AMIR RECORD KEY AMIR-KEY.
           CLOSE AMIR.
           
           OPEN INPUT ENDLESS.        MOVE 1 TO KEY1.
           IF DEMO = 1  DISPLAY "   DEMO PROGRAM.       Bilgi Yazçlçm. "
              LINE 15 POSITION 20 REVERSE BLINK
                 ACCEPT CEV LINE 25 POSITION 55
                 MOVE 1 TO DEMO    CLOSE ENDLESS    go GIT.
           MOVE 0 TO DEMO.
           READ ENDLESS NEXT AT END  GO AA2.
       AA2.
           CLOSE ENDLESS.
           MOVE FF-CINS TO F-CINS2.
      *    IF LG-CILT = 1 AND LG-YAPRAK = 1 GO GIT     ELSE   GO SON.
       GIT.

           OPEN INPUT BILGI.
           IF HA = "35"  GO KKK1.
       BIL-OKU.
           READ BILGI NEXT AT END GO KKK1.  
           GO BIL-OKU.
       KKK1.
           CLOSE BILGI.
           MOVE CAL-YIL TO T-YIL T-YIL3 SON-YIL
           MOVE CAL-AY  TO  AY-B 

           OPEN INPUT SON.
           IF HA = "35"  CLOSE SON   OPEN OUTPUT SON
                         CLOSE SON   OPEN I-O    SON.
           CLOSE SON.

      *    ACCEPT YAZ-DOSYA LINE 1 UPDATE.
       ZEMIN.
           IF NUSHA = 0   MOVE 1 TO NUSHA.
      *    IF GENEL-CALIS = "E"   MOVE CAL-YIL TO T-YIL.

           MOVE SPACES  TO CONTROL-VALUE.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
      *----------------------------------------------------------------
           DISPLAY
            " Fiü No :                  
      -" GÅn/Ay :   /     " LINE 1 POSITION 1 ERASE LOW CONTROL
                  CONTROL-VALUE
            "    Yçl :                                               Yîv
      -"miye No :      " LINE 2 POSITION 1  LOW
                   T-YIL LINE 2 POSITION 11 LOW.
       EKRAN-1.
       CIZ2.
           DISPLAY FF-CINS  LINE 1 POSITION 51
           IF FF-CINS = 1    MOVE COLOR-NAME(2) TO FOREGROUND-COLOR
              DISPLAY "    AÄILIû Fòûò     " LINE 1 POSITION 27
                REVERSE CONTROL CONTROL-VALUE.
           IF FF-CINS = 2    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR
              DISPLAY "    MAHSUP Fòûò     " LINE 1 POSITION 27
                REVERSE CONTROL CONTROL-VALUE.
           IF FF-CINS = 3    MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              DISPLAY "    TEDòYE Fòûò     " LINE 1 POSITION 27
                REVERSE CONTROL CONTROL-VALUE.
           IF FF-CINS = 4    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR
              DISPLAY "    TAHSòL Fòûò     " LINE 1 POSITION 27
                REVERSE CONTROL CONTROL-VALUE.
           IF FF-CINS = 5    MOVE COLOR-NAME(6) TO FOREGROUND-COLOR
              DISPLAY "    KAPANIû Fòûò    " LINE 1 POSITION 27
                REVERSE CONTROL CONTROL-VALUE.
           PERFORM BASLIKZ.
       GEL-FIS.
           MOVE 0 TO YO.         
           IF SINIR-AY NOT = 0  AND  T-AY2 > SINIR-AY
              AND   SINIR-YIL NOT = 0  AND   SINIR-YIL < T-YIL
            DISPLAY
              " Fiü Sçnçr uyumu yok. Programcçnçza Baüvurunuz. H.T. "
                  LINE 15 POSITION 10 REVERSE BLINK
              ACCEPT CEV LINE 25 POSITION 55     GO SON.
           OPEN INPUT FIS.
           IF HA = "35" 
             DISPLAY SPACES LINE 23 ERASE EOS
                " ADòSYON KAYDI BULUNAMADI ...  ENTER a Dokunun... " 
                  LINE 23 POSITION 15 REVERSE   CLOSE FIS
                     ACCEPT CEV LINE 24 POSITION 75     GO EK-DOK.
           IF HA = "39"
              DISPLAY HA LINE 15 POSITION 2 REVERSE BLINK
            " Fòû DOSYASI YAPISI DE¶òûTòRòLDò. FòûLERò YENòDEN GòRòNòZ.
      -" <ENTER> Devam  " LINE 15 POSITION 5 REVERSE BLINK
              CLOSE FIS
              ACCEPT HA LINE 25 POSITION 55 UPDATE REVERSE
              OPEN OUTPUT FIS    CLOSE FIS
              GO YAPRAK1.

           IF HA = "00" OR = "35"     NEXT SENTENCE     ELSE
              DISPLAY HA LINE 15 POSITION 2 REVERSE BLINK
            "hatasç.  FIS2002.DAT  DOSYASINDA HATA VARR. Dosyayç sil.(FI
      -"S2002.IDX  de.)" LINE 15 POSITION 5 REVERSE BLINK
               CLOSE FIS
              ACCEPT HA LINE 25 POSITION 55 UPDATE REVERSE      GO SON.
       
           IF HA = "35" CLOSE FIS OPEN OUTPUT FIS
                        CLOSE FIS OPEN I-O    FIS
                        CLOSE FIS             GO YAPRAK.
           PERFORM DOSYA-KONTROL.
           MOVE 1 TO  YAPRAK L SAYAC SAT.   MOVE FF-CINS TO F-CINS.
           MOVE T-YIL TO YIL-B.
      *    DISPLAY CAL-YIL LINE 1 POSITION 72 REVERSE.
           START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY
                 DISPLAY "     MAKBUZ GòRòûò YAPILMAMIû.    "
                             LINE 24 POSITION 25 LOW    CLOSE FIS
                 MOVE 0 TO  YAPRAK              GO YAPRAK1.
       OKU-FIS.
           READ FIS NEXT AT END  GO FIS.
           IF T-YIL NOT = YIL-B  GO FIS.
      *    DISPLAY HESAP-KOD LINE 3 POSITION 1 LOW
      *    ACCEPT FIS-KEY LINE 4 POSITION 1 UPDATE REVERSE NO BEEP
           IF F-CINS = FF-CINS    NEXT SENTENCE   ELSE   GO OKU-FIS.
           MOVE YAPRAK TO YAPRAK1.       ADD 1 TO YAPRAK1.
           GO OKU-FIS.
       FIS.
           CLOSE FIS.
       YAPRAK.
           IF YO = 27 OR 52 GO SON.
           IF YAPRAK1 > 1 AND DEMO = 1
              DISPLAY " DEMO PROGRAM     Bilgi Yazçlçm.   "
                  LINE 4 POSITION 25 REVERSE      GO YAPRAK1.
           IF YO = 53 OR 4  GO YIL1.
           IF YO = 1  OR 21 GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW  GO TABLO-TOPLAM.
           IF YO = 5  MOVE 0 TO YO   GO YED-FIS.
           PERFORM SAYFA.
       YAPRAK1.
      *     IF CILT1 = 0  GO CILT1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 24 ERASE EOs
            "      Fiü No Giriniz ....  "      LINE 24 POSITION 25 LOW
                 BLINK CONTROL CONTROL-VALUE
            "<Page Up> ônceki Fiü, <Page Down> Sonraki Fiü, <F5> Fiü Yed
      -"ekle " LINE 25 POSITION 2 LOW
           ACCEPT YAPRAK1 LINE 1 POSITION 11 UPDATE REVERSE NO BEEP
                  PROMPT ON EXCEPTION YO     MOVE YAPRAK1 TO Z-YAPRAK
                  DISPLAY Z-YAPRAK LINE 1 POSITION 11 LOW   GO YAPRAK.
           MOVE YAPRAK1 TO Z-YAPRAK YAPRAK.
           DISPLAY Z-YAPRAK LINE 1 POSITION 11 LOW.
           IF YAPRAK1 > 1 AND DEMO = 1
              DISPLAY " DEMO PROGRAM     Bilgi Yazçlçm.   "
                  LINE 4 POSITION 25 REVERSE      GO YAPRAK1.
       YIL.
           IF YO = 27 OR 52 OR 3 MOVE 0 TO YO GO YAPRAK1.
           IF YO = 53 OR 22 OR 4 MOVE 0 TO YO  GO AC.
           IF YO = 26 GO YAPRAK1.
           IF YO = 1  OR 21  GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW  GO TABLO-TOPLAM.
           IF YO = 5  MOVE 0 TO YO   GO YED-FIS.
           PERFORM SAYFA.
       YIL1.
           IF CILT1 > 0  AND  YAPRAK1 > 1 AND  DEMO = 1
              DISPLAY " DEMO PROGRAM   Bilgi Yazçlçm.  0312 230 23 32"
                  LINE 4 POSITION 25 REVERSE  GO YAPRAK1.
           IF YAPRAK1 = 0 OR YAPRAK1 > 200    GO YAPRAK1.
           MOVE 0 TO YO.
           DISPLAY " " LINE 24 ERASE EOS
            "     Yçl Giriniz ....     " LINE 24 POSITION 35 REVERSE
            "<Page Up> ônceki Fiü, <Page Down> Sonraki Fiü, <F5> Fiü Yed
      -"ekle " LINE 25 POSITION 2 LOW
           ACCEPT T-YIL LINE 2 POSITION 11 NO BEEP UPDATE REVERSE
                  CONVERT ON EXCEPTION YO
                  DISPLAY T-YIL LINE 2 POSITION 11 LOW        GO YIL.
           DISPLAY T-YIL LINE 2 POSITION 11 LOW.
           INITIALIZE   ASAYI  ESEC  ZSEC1  E-TARIH.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS  "      " LINE 8 ERASE EOS
           "ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ
      -"ƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒƒ" LINE 21 POSITION 1 LOW
            CONTROL CONTROL-VALUE
      *     "Aáçklama:"     LINE 22 POSITION 1 LOW CONTROL CONTROL-VALUE
           MOVE T-YIL  TO YIL-B
      *    DISPLAY YIL LINE 2 POSITION 11 LOW.
           MOVE ZEROES  TO SAY1
      *    DISPLAY T-YIL LINE 1 POSITION 72 REVERSE.
           MOVE 0 TO K J.
           IF T-YIL = 0 GO YIL1.
       AC.
           INITIALIZE ASAYI E-TARIH        MOVE 0 TO HESAP-KOD
           MOVE YAPRAK1 TO YAPRAK
           MOVE T-YIL   TO Z-YIL YIL-B T-YIL3.
           MOVE F-CINS2 TO F-CINS.         MOVE 0 TO SAYAC

           OPEN INPUT FIS.
           IF HA = "35"   CLOSE FIS   GO GUN.
           PERFORM DOSYA-KONTROL.
           START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY
                 INITIALIZE E-TARIH ASAYI      CLOSE FIS   GO ACIL2.
           MOVE 1 TO KK K AA SAT    MOVE 0 TO K1 SAYI KK1 .
       ACIL.
      *    IF SAYAC = 14  GO ACIL2.
      *    ADD 1 TO SAYAC
           READ FIS NEXT AT END  GO ACIL2.
 
           IF YAPRAK = YAPRAK1  AND  F-CINS = F-CINS2
                          NEXT SENTENCE   ELSE      GO ACIL2.
 
           MOVE SAYAC TO Y-SAYAC(KK) SON-SAYAC
           PERFORM GORUNTU.      ADD 1 TO KK.
           MOVE AY-B TO Z-AY T-AY.    MOVE GUN-B TO T-GUN Z-GUN.
           MOVE YEV-NO TO Z-YEV-NO.
      *    ACCEPT FIS-KEY LINE 19 UPDATE REVERSE NO BEEP.
       ACIL1.
           GO ACIL.
       ACIL2. 
           CLOSE FIS.
           MOVE 1 TO K L KK             PERFORM  GORUNTUZ 18 TIMES.
           MOVE YAPRAK1  TO Z-YAPRAK    MOVE 0 TO MM
           DISPLAY  Z-GUN LINE 1  POSITION 70 LOW
                     Z-AY LINE 1  POSITION 73 LOW
                 Z-YEV-NO LINE 2  POSITION 70 LOW.
           MOVE 1 TO AA.

       ACIK.
           DISPLAY " " LINE 25 ERASE EOS
            " F1_ Kayçt, F2_ Fiü Yaz
      -"            "  LINE 25 POSITION 1 REVERSE
            MOVE 1 TO AA.
       GUN.
           IF YAPRAK1 > 10 AND DEMO = 1   PERFORM DEMO.
           IF YO = 27 GO YAPRAK1.
           IF YO = 52 OR 3   GO YIL1.
           IF YO = 1  OR 21  GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW  GO TABLO-TOPLAM.
           IF YO = 5  MOVE 0 TO YO   GO YED-FIS.
           IF YO = 53 OR 4 GO TARIH1.
           IF YO = 26 GO YAPRAK1.
       GUN1.
      *    PERFORM SAYFA.
           MOVE 0 TO YO.
           DISPLAY " " LINE 24 ERASE EOs
             "   GÅn Giriniz ....   "  LINE 24 POSITION 28 REVERSE
           IF MM = 0 DISPLAY
            "F1_Kayçt, F2_Fiü Yaz, <F5> Fiü Yedekle
      -"               "  LINE 25 POSITION 1 REVERSE
                    ELSE
              DISPLAY  " "  LINE 25 ERASE EOS.
           ACCEPT T-GUN LINE 1 POSITION 70 UPDATE NO BEEP REVERSE
              ON EXCEPTION YO MOVE 1 TO K   MOVE T-GUN TO Z-GUN 
                 DISPLAY Z-GUN LINE 1 POSITION 70 LOW       GO GUN.
           MOVE T-GUN TO Z-GUN GUN-B.
           DISPLAY Z-GUN LINE 1 POSITION 70 LOW.
       TARIH.
           IF YAPRAK1 > 10 AND DEMO = 1 PERFORM DEMO.
           IF YO = 27 OR 52 OR 17 OR 3 GO GUN1.
           IF YO = 1  OR 21  GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW  GO TABLO-TOPLAM.
           IF YO = 5  MOVE 0 TO YO   GO YED-FIS.
      *    IF YO = 4  GO E-RED.
      *    IF YO = 5  GO RAPOR.
           IF YO = 26 GO YAPRAK1.
           IF YO = 53 OR 22 OR 4  GO YOV1.
      *     PERFORM SAYFA.
       TARIH1.
           IF YAPRAK1 > 10 AND DEMO = 1 PERFORM DEMO.
           MOVE T-GUN TO Z-GUN.
           IF T-GUN < 1 OR T-GUN > 31   OR  T-GUN = 0  GO GUN1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " "  LINE 24 ERASE EOS
            "    Ay Giriniz ....  " LINE 24 POSITION 30 REVERSE
              CONTROL CONTROL-VALUE.
           IF MM = 0   DISPLAY
            "F1_Kayçt, F2_ Fiü Yaz, <F5> Fiü Yedekle
      -"                "  LINE 25 POSITION 1 REVERSE
                  ELSE
                DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT T-AY LINE 1 POSITION 73 UPDATE NO BEEP REVERSE
                ON EXCEPTION YO           MOVE T-AY TO AY-B Z-AY
              DISPLAY Z-AY LINE 1 POSITION 73 LOW       GO TARIH.
           MOVE T-AY TO AY-B Z-AY 
           DISPLAY Z-AY LINE 1 POSITION 73 LOW.

       YOV.
           IF YO = 27 OR 52  OR 17 OR 3 GO TARIH1.
           IF YO = 1  OR 21  GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW  GO TABLO-TOPLAM.
      *    IF YO = 4  GO E-RED.
      *    IF YO = 5  GO RAPOR.
           IF YO = 26 GO YAPRAK1.
           IF YO = 53 OR 22 OR 4  GO SONLAMA.
      *    PERFORM SAYFA.
       YOV1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " "  LINE 24 ERASE EOS
            "   Yîvmiye No Giriniz ....  " LINE 24 POSITION 30 REVERSE
              CONTROL CONTROL-VALUE.
           IF MM = 0 DISPLAY
            "F1_Kayçt, F2_ Fiü Yaz
      -"                "  LINE 25 POSITION 1 REVERSE
               ELSE
            DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT YEV-NO1 LINE 2 POSITION 70 UPDATE NO BEEP REVERSE
                ON EXCEPTION YO
              MOVE YEV-NO1 TO Z-YEV-NO
              DISPLAY Z-YEV-NO LINE 2 POSITION 70 LOW     GO YOV.
           MOVE YEV-NO1 TO Z-YEV-NO
           DISPLAY Z-YEV-NO LINE 2 POSITION 70 LOW.

       SONLAMA.
           IF AA = 0   DISPLAY " " LINE 25 ERASE EOS
                     " F1_ Kayçt " LINE 25 POSITION 1 LOW
                  ELSE
             DISPLAY " " LINE 25 ERASE EOS
              "F1_Kayçt, F2_Fiü Yaz      " LINE 25 POSITION 1
               REVERSE.
           MOVE 1 TO K L.      MOVE 0 TO K1.
        SONLA.
           MOVE KK TO S-SON.
      *   SUBTRACT 1 FROM K GIVING JJJ.
           MOVE 1 TO K J L.
           MOVE 18 TO SONA SONZ.
           COMPUTE SON-1  = SONA - 1.
           COMPUTE SONZ-1 = SONZ - 1.       MOVE 70 TO DON DONZ.
           COMPUTE DON-1  = DON  - 1.       COMPUTE DONZ-1 = DONZ - 1.
       Z1.
           IF YAPRAK1 > 1 AND DEMO = 1
              DISPLAY " DEMO PROGRAM-Bilgi Yazçlçm. "
                  LINE 4 POSITION 25 REVERSE           GO YAPRAK1.
           IF SAF = 1 DISPLAY
            " F1_ Kayçt, F2_ Fiü Yaz     "
               LINE 25 POSITION 1 REVERSE.  
      *     " F1_ Son, F2_ Fiü Yaz, F6_NakliYekÅn" LINE 25 POSITION 1 REVERSE
      *       ELSE 
      *     DISPLAY
      *     " F1_Kayçt, F7_SatçrSil, Shift+F5_KDV Ekle, Shift+F6_KDV Äçk,  
      *"Shift+F7_Kdv YÅkle   " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = J + 4.
      *    IF L < 13  PERFORM BAK.
           MOVE 0 TO ADA.        MOVE 1 TO S.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           IF L = 5  AND K = 0   GO TARIH1.
      *     IF L = 1  AND K = 15  AND (YO = 13 OR 19)  GO ACIKLA.
      *     IF L = 5  AND K = 15  GO ACIKLA.
      *     IF K = 15 AND L = 1   MOVE 1 TO K L.
           DISPLAY K   LINE 23 POSITION 1  REVERSE
           DISPLAY Y-SAYAC(K) LINE 23 POSITION 6 LOW.
           DISPLAY J   LINE 24 POSITION 74 LOW.
           DISPLAY K1  LINE 24 POSITION 79 LOW.
           DISPLAY DEG4A(K)    LINE 2  POSITION 21 .
           MOVE 0 TO YO
           GO 1 2 3 4 5 DEPENDING L.

       1.
           MOVE 1 TO L         MOVE AY-B TO Z-AY .
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY " "  LINE 24 ERASE EOS
           "'Hesap Kod'unu XXX XX XXX XX XX Formunda Yaz.  F9_AlfabetikH
      -"esapPlan " LINE 24 POSITION 1  REVERSE
           "F1_Kayçt, F2_Yaz, F5_HesapRapor, F10_ HesapPlan, ònsert_ öst
      -"tenKopya " LINE 25 POSITION 1 REVERSE
           MOVE 0 TO YOK.
           ACCEPT HESAPNO(K) LINE K1 POSITION 1 UPDATE REVERSE
                PROMPT NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
                  DISPLAY HESAPNO(K) LINE K1 POSITION 1 LOW
                  MOVE HESAPNO(K) TO HESAP-KOD HESAP-NO HESAP-KOD5
      *           MOVE ALACAK(K)  TO Z-ALACAK(K) 
      *           DISPLAY Z-ALACAK(K) LINE K1 POSITION 21 LOW
                   PERFORM HESAP THRU HESAP1           GO AAA.
           MOVE HESAPNO(K) TO HESAP-KOD HESAP-NO HESAP-KOD5.
           DISPLAY HESAPNO(K) LINE K1 POSITION 1 LOW
           PERFORM HESAP THRU HESAP1
           IF YOK = 1  GO HESAP-AC.
           GO SAGA.
       2.
      *************       MALZEME  ADI           ***************
      *    DISPLAY Z-CESIT-ADI2(K) LINE 4 POSITION 58 LOW
      *    DISPLAY DEG4A(K)  LINE 4 POSITION 12 LOW.
           MOVE 0 TO ADA.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 24 ERASE EOS
             "  Harfi Belirtip Hesap Kod Arama.          "
                LINE 24 POSITION 1 REVERSE CONTROL CONTROL-VALUE
             "F10_Alfabetik HesapPlan(òlk Harfi Belirt)"
                LINE 24 POSITION 39 REVERSE
             "F1_Kayçt, F2_Yaz, F5_HesapRapor, ònsert_ östtenKopya" 
              LINE 25 POSITION 10 REVERSE
           ACCEPT HESAPNOA(K) LINE K1 POSITION 17 UPDATE REVERSE 
                  NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
                  DISPLAY HESAPNOA(K) LINE K1 POSITION 17 
                  MOVE 4 TO ADA   GO AAA.
           DISPLAY HESAPNOA(K) LINE K1 POSITION 17 .
           GO SAGA.
       3.
      ************    ALINDI¶I  YER   ***********
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY " "  LINE 24 ERASE EOS
            "F1_Kayçt, F2_Yaz, F5_HesapRapor, ònsert_ östtenKopya" 
            LINE 25 POSITION 10 REVERSE
           ACCEPT ACIKLAMA(K) LINE K1 POSITION 22 UPDATE REVERSE
             PROMPT NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
             DISPLAY ACIKLAMA(K) LINE K1 POSITION 22 LOW    GO AAA.
           DISPLAY ACIKLAMA(K) LINE K1 POSITION 22 LOW
           GO SAGA.
       4.
      *******************    BORÄ TUTAR           **************
      *    MOVE 0 TO YO.
      *    DISPLAY Z-CESIT-ADI2(K) LINE 4 POSITION 58 LOW
      *    DISPLAY DEG4A(K)  LINE 4 POSITION 6 LOW
           DISPLAY " " LINE 24 ERASE EOS
             "F1_Kayçt, F2_Yaz, F5_HesapRapor, ònsert_ östtenKopya" 
              LINE 25 POSITION 10 REVERSE
           ACCEPT BORC(K) LINE K1 POSITION 52 REVERSE UPDATE
              PROMPT  NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
                MOVE BORC(K) TO Z-BORC(K)
      *          PERFORM KONTROL
      *          PERFORM TABLO-TOPLAM
                DISPLAY Z-BORC(K) LINE K1 POSITION 51 LOW    GO AAA.
           MOVE BORC(K) TO Z-BORC(K)
      *     PERFORM KONTROL 
      *     PERFORM TABLO-TOPLAM
      *     MOVE K2 TO K
            DISPLAY Z-BORC(K)  LINE K1 POSITION 51 LOW.
      *    IF KDV-DAHIL = "E" OR "e" OR " " AND ALACAK(K)  = 0
      *       COMPUTE KDV-MIKTAR(K) ROUNDED = BORC(K)
      *         / (100 + KDV-ORAN1(K) ) * KDV-ORAN1(K)
      *       COMPUTE ALACAK(K) = BORC(K) - KDV-MIKTAR(K).
      *    IF KDV-DAHIL = "h" OR "H" AND ALACAK(K) = 0
      *       COMPUTE ALACAK(K) = BORC(K)
      *       COMPUTE KDV-MIKTAR(K) ROUNDED = BORC(K)
      *         / (100 - KDV-ORAN1(K)) * KDV-ORAN1(K)
      *       COMPUTE BORC(K) = ALACAK(K) + KDV-MIKTAR(K).
      *    MOVE KDV-MIKTAR(K) TO Z-KDV-MIKTAR(K)
      *    DISPLAY Z-KDV-MIKTAR(K) LINE K1 POSITION 39 LOW.
      *    MOVE BORC(K) TO Z-BORC(K)
      *    DISPLAY Z-BORC(K)  LINE K1 POSITION 51 LOW.
      *    COMPUTE SAYI3(K) = BORC(K) * ALACAK(K)
           GO SAGA.
       5.
      ****************       ALACAK             **************
      *    DISPLAY Z-CESIT-ADI2(K) LINE 4 POSITION 58 LOW
      *    DISPLAY DEG4A(K)  LINE 4 POSITION 11 LOW
           MOVE 5 TO L
           DISPLAY " " LINE 24 ERASE EOS
             "F1_Kayçt, F2_Yaz, F5_HesapRapor, ònsert_ östtenKopya" 
              LINE 25 POSITION 10 REVERSE
           ACCEPT ALACAK(K) LINE K1 POSITION 67 UPDATE REVERSE
               PROMPT NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
                MOVE ALACAK(K) TO Z-ALACAK(K)
      *         PERFORM TABLO-TOPLAM    MOVE K2 TO K
                DISPLAY Z-ALACAK(K) LINE K1 POSITION 66 LOW   GO AAA.
           MOVE ALACAK(K) TO Z-ALACAK(K).
           DISPLAY Z-ALACAK(K) LINE K1 POSITION 66 LOW.
           GO SAGA.
       AAA.
           IF YAPRAK1 > 10   AND   DEMO = 1   PERFORM DEMO.
      *    ACCEPT YO LINE 25 POSITION 1 REVERSE UPDATE.
           IF YO = 27  GO GUN1.
           IF YO = 9   AND  L = 1    GO HESAP-LISTE.
           IF YO = 10  AND  L = 1    GO HESAP-LISTE.
           IF YO = 10  AND  ADA = 4  GO HESAP-LISTE.
           IF YO = 5  GO RAPOR.
           IF YO = 54  AND K NOT GREATER THAN 28 AND K > 1
              GO ISIM-KOPYA.
           IF YO = 1   GO TABLO-TOPLAM.
           IF YO = 17  AND K = 1   AND  L = 1  GO TARIH1.
           IF YO = 52  AND K1 = 5  AND  K NOT = 1        MOVE 4 TO K1
              SUBTRACT 1 FROM K GIVING T   MOVE T TO K
              PERFORM GORZ 18 TIMES        MOVE T TO K   GO Z1.
           IF YO = 52   GO YUKARI.
           IF YO = 53 AND K1 = 22  MOVE 4 TO K1
              SUBTRACT 17 FROM K   PERFORM GORUNTUZ2 18 TIMES   GO Z1.
           IF YO = 53  GO ASAGI.
           IF YO = 8   GO SILME.
           IF YO = 13  OR 19 OR 4  GO SAGA.
           IF YO = 17  OR 3  GO SOLA.
           IF YO = 30  GO KDV-EKLE.
           IF YO = 31  GO KDV-CIKAR.
           IF YO = 32  GO KDV-UST.
           IF YO = 33  GO KDV-CIK.
           IF YO = 67  GO YUK-PEC.
           IF YO = 68  GO AS-PEC.
      *    IF YO = 2   GO YAZICI.
           IF YO = 2   MOVE 2 TO SWW   GO TABLO-TOPLAM.
      *    IF YO = 74  AND L = 1  PERFORM BINDE-DOKUZ1  GO Z1.
      *    IF YO = 10  AND LL = 100  GO YER-LISTE.
      *    IF YO = 9   AND LL = 100  GO YER-LISTE.
           IF YO = 11  GO KAYIT-11.
      *    IF YO = 4   GO E-RED.
           IF YOK = 1  GO HESAP-AC.
           IF YO = 52  AND K = 1 AND L = 1  GO YIL1.
           GO Z1.
       EN-SOL.
           MOVE 1 TO L.         GO Z1.
       YUK-PEC.
           IF K < 19               MOVE 4 TO K1 N  MOVE 1 TO T K
              PERFORM GORZ 18 TIMES   MOVE T TO K  MOVE 1 TO N J  GO Z1.
           MOVE 4 TO K1 N
           SUBTRACT 18 FROM K GIVING T           MOVE T TO K
           PERFORM GORZ 18 TIMES
           MOVE T TO K        MOVE 1 TO N J      GO Z1.
       AS-PEC.
           MOVE 4 TO K1.     MOVE K TO T      MOVE S-SON TO K
           PERFORM GORZ 18 TIMES
           ADD 18 TO T       MOVE 0 TO SW YO.  MOVE T TO K
           GO Z1.
       GORZ.
           ADD 1 TO K1
           DISPLAY HESAPNO(K) LINE K1 POSITION 1  LOW
                        CONTROL CONTROL-VALUE
                  HESAPNOA(K) LINE K1 POSITION 17
                       "    " LINE K1 POSITION 39 LOW
                  Z-ALACAK(K) LINE K1 POSITION 66 LOW
                    Z-BORC(K) LINE K1 POSITION 51 LOW
                  ACIKLAMA(K) LINE K1 POSITION 22 LOW.
           ADD 1 TO K.          MOVE K TO S-SON.
       GORUNTUZ2.
           ADD 1 TO K K1
           DISPLAY HESAPNO(K) LINE K1 POSITION 1  LOW
                      CONTROL CONTROL-VALUE
                  HESAPNOA(K) LINE K1 POSITION 17
                       "    " LINE K1 POSITION 39 LOW
                  Z-ALACAK(K) LINE K1 POSITION 66 LOW
                    Z-BORC(K) LINE K1 POSITION 51 LOW
                  ACIKLAMA(K) LINE K1 POSITION 22 LOW.
       ASAGI.
           IF J > SON-1   MOVE SONA TO J   ELSE   ADD 1 TO K J.
           GO Z1.

       YUKARI.
           IF J < 2       MOVE 1 TO J      ELSE   SUBTRACT 1 FROM K J.
           GO Z1.
       SAGA.
      *    IF L > 19   MOVE 1 TO KK
      *       PERFORM GORUNTUZ 18 TIMES       PERFORM BASLIKZ.
      *          GO Z1.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           IF L > 4 AND K1 < 22    MOVE 1 TO L   ADD 1 TO K J
                    ELSE   ADD 1 TO L.
           GO Z1.

       SOLA.
           IF L = 1  AND K = 1  GO GUN1.
           IF L = 1 AND  K > 1  MOVE 5 TO L  SUBTRACT 1 FROM K J
                        ELSE                 SUBTRACT 1 FROM L.
           GO Z1.

       ISIM-KOPYA.
           IF L = 1  AND  YO = 54 AND K > 1     COMPUTE K3 = K - 1 
              MOVE HESAPNO(K3) TO HESAPNO(K) HESAP-KOD       GO Z1.
           IF L = 2 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE HESAPNOA(K3) TO HESAPNOA(K)               GO Z1.
           IF L = 3 AND YO = 54 AND K > 1       COMPUTE K3 = K - 1
              MOVE ACIKLAMA(K3) TO ACIKLAMA(K)  GO Z1.
           IF  L = 4 AND  YO = 54 AND K > 1       COMPUTE K3 = K - 1         
              MOVE BORC(K3) TO BORC(K)            GO Z1.
           IF L = 5 AND  YO = 54 AND K > 1
              COMPUTE K3 = K - 1   MOVE ALACAK(K3) TO ALACAK(K)  GO Z1.
           MOVE 0 TO YO.
           go z1.
       GORUNTU.
           MOVE KBORC1    TO Z-BORC(KK)   BORC(KK).
           MOVE KALACAK   TO Z-ALACAK(KK) ALACAK(KK).
           MOVE HESAP-KOD TO HESAPNO(KK)  HESAP-NO.
           MOVE YEV-NO    TO YEV-NO1
           MOVE ACIKLA    TO ACIKLAMA(KK)
           PERFORM K-HESAP THRU K-HESAP1.
       GORUNTUZ.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           COMPUTE KK1 = KK + 4.
              DISPLAY HESAPNO(KK) LINE KK1 POSITION 1 LOW
                            CONTROL CONTROL-VALUE
                     HESAPNOA(KK) LINE KK1 POSITION 17
                           "    " LINE KK1 POSITION 39 LOW
                     Z-ALACAK(KK) LINE KK1 POSITION 66 LOW
                       Z-BORC(KK) LINE KK1 POSITION 51 LOW
                     ACIKLAMA(KK) LINE KK1 POSITION 22 LOW.
           ADD 1 TO KK.

       GORUNTU1.
           IF KBORC1 NOT = 0   OR   KK = 19   GO GORUNTU.
 
       GOR-ACIKLA.
           COMPUTE KK1 = KK + 4.   
           DISPLAY ACIKLAMA(KK) LINE KK1 POSITION 21 LOW 
           ADD 1 TO KK.

       SIL1.
           IF KBORC1 NOT = 0  GO SIL.
           MOVE 1 TO KK.
           PERFORM GORUNTU THRU GORUNTUZ  18 TIMES.
       HESAP.
           MOVE HESAPNO(K) TO HESAP-NO
      *    MOVE ALT(K)     TO Y-HESAP-NO
      *     IF YO = 27  GO YAPRAK1.
           IF HESAPNO(K) = SPACES
             MOVE "                 " TO HESAPNOA(K)
                DEG4A(K)  HESAP-ADI  Z-HESAP-ADI   GO HESAP1.

           OPEN INPUT HES-NO.
           IF HA = "35"   DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "  Hesap Planç Yok. Tançmlayçnçz !!!.  <ENTER> òleri "
              LINE 15 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
               ACCEPT CEV LINE 5 POSITION 12
               CLOSE HES-NO          go HESAP1.

           READ HES-NO RECORD KEY HESA-NO INVALID KEY
                INITIALIZE HESAP-ADI-A Z-HESAP-ADI HESAPNOA(K)
                     DEG4A(K) HESAP-ADI   MOVE 1 TO YOK
                CLOSE HES-NO   GO HESAP1.
           MOVE HESAP-ADI-A TO Z-HESAP-ADI  HESAPNOA(K)
           MOVE HESAP-ADI   TO DEG4A(K).
           CLOSE HES-NO.

       HESAP1.
      *    DISPLAY Z-HESAP-ADI1(K) LINE 2 POSITION 32 LOW.
           DISPLAY HESAPNOA(K)    LINE K1 POSITION 17 .
      *    ACCEPT HESAP-KAYIT     LINE 4  POSITION 9  LOW
      *    DISPLAY DEG4A(K)       LINE 2  POSITION 21 .
      *    DISPLAY Z-KDV-ORAN1(K) LINE 4  POSITION 45 LOW.
       HESAP13.

       HESAP-AC.
      *    IF YO = 27  GO YAPRAK1.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE 0 TO YOK
           DISPLAY " " SIZE 80 LINE 25 POSITION 1    
             " Tançmsçz Hesap Kod Tançmlayçnçz !!!.  <ENTER> òleri "
            LINE 25 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE.
           ACCEPT HESAP-ADI LINE K1 POSITION 17 PROMPT UPDATE
                  REVERSE NO BEEP ON EXCEPTION YO
                  DISPLAY HESAP-ADI LINE K1 POSITION 17 LOW
                  MOVE HESAP-ADI TO HESAP-ADI-A HESAPNOA(K)   GO SAGA.
           DISPLAY HESAP-ADI LINE K1 POSITION 17 LOW.
           MOVE HESAP-ADI TO HESAP-ADI-A HESAPNOA(K)
           IF HESAP-ADI = "      "  GO SAGA.
      *BIRIM-G.
      *    DISPLAY " " SIZE 80 LINE 25 POSITION 1    
      *     " Hesap Kod KDV Orançnç Yazçnçz !.  <ENTER> òleri "
      *       LINE 25 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
      *    ACCEPT KDV-ORAN2 LINE 4 POSITION 45 PROMPT UPDATE
      *           REVERSE NO BEEP ON EXCEPTION YO
      *      MOVE  KDV-ORAN2 TO  Z-KDV-ORAN2 KDV-ORAN
      *      DISPLAY Z-KDV-ORAN2 LINE 4 POSITION 45 LOW
      *           GO HESAP-AC.
      *    MOVE  KDV-ORAN2 TO  Z-KDV-ORAN2 KDV-ORAN KDV-ORAN1(K)
      *    DISPLAY Z-KDV-ORAN2 LINE 4 POSITION 45 LOW.
      *    IF KDV-ORAN = "      " GO SAGA.

      *BIRIM-G1.
      *    DISPLAY " " SIZE 80 LINE 25 POSITION 1
      *      "          KDV Dahil mi ?   <ENTER> Kayçt "
      *        LINE 25 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
      *    ACCEPT KDV-DAHIL LINE 4 POSITION 53 PROMPT UPDATE
      *           REVERSE NO BEEP ON EXCEPTION YO
      *           DISPLAY KDV-DAHIL LINE 4 POSITION 53 LOW
      *           GO HESAP-AC.
      *    DISPLAY KDV-DAHIL LINE 4 POSITION 53 LOW.*

           OPEN I-O HES-NO.
           MOVE HESAPNO(K) TO HESAP-NO.
           REWRITE HESAP-KAYIT INVALID KEY WRITE HESAP-KAYIT.
           CLOSE HES-NO.
           GO SAGA.

       YED-FIS.
           CALL "YED-FIS".    CANCEL "YED-FIS" GO ZEMIN.

       K-HESAP.
      *    MOVE ALT(KK) TO Y-HESAP-NO
      *    IF HESAP-KOD = 0
      *       MOVE "        " TO Z-HESAP-ADI DEG4A(KK) Z-HESAP-ADI2 
      *                HESAP-ADI
      *        GO K-HESAP1.

           OPEN INPUT HES-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY
                MOVE SPACES TO HESAP-ADI-A Z-HESAP-ADI
                DEG4A(KK) HESAP-ADI   CLOSE HES-NO   GO K-HESAP1.
           MOVE HESAP-ADI   TO DEG4A(KK).
           MOVE HESAP-ADI-A TO Z-HESAP-ADI HESAPNOA(KK)
           CLOSE HES-NO.

       K-HESAP1.
      *     DISPLAY Z-HESAP-ADI1(KK) LINE K1 POSITION 11 LOW.
      *     DISPLAY DEG4A(KK)        LINE 4  POSITION 11 LOW.
      *    DISPLAY HESAP-KOD LINE K1 POSITION 6 LOW.

       YER.
      *     MOVE SAYI5(K) TO YER-NO.
      *    IF KSAYI5 = 0 MOVE "      " TO Z-CESIT-ADI(K) GO YER1.

           OPEN INPUT YER.
           READ YER RECORD KEY YER-NO INVALID KEY
      *          MOVE SPACES TO YER-ADI Z-CESIT-ADI(K) 
                CLOSE YER GO YER1.
      *    MOVE YER-ADI  TO Z-CESIT-ADI(K)
      *    MOVE YER-ADI2 TO Z-CESIT-ADI2(K).
           CLOSE YER.

       YER1.
      *    DISPLAY Z-CESIT-ADI(K)  LINE K1 POSITION 75 LOW.
      *    DISPLAY Z-CESIT-ADI2(K) LINE 4 POSITION 68 LOW.
      *    DISPLAY HESAP-KOD   LINE K1 POSITION 6 LOW.

       K-CESIT.
      *     MOVE SAYI5(KK) TO YER-NO.
      *    IF KSAYI5 = 0 MOVE "      " TO Z-CESIT-ADI(K)
      *       GO K-CESIT1.
           OPEN INPUT YER.
           READ YER RECORD KEY YER-NO INVALID KEY
      *          MOVE SPACES TO YER-ADI Z-CESIT-ADI(KK) CLOSE YER
                GO K-CESIT1.
      *    MOVE YER-ADI  TO Z-CESIT-ADI(KK)
      *    MOVE YER-ADI2 TO Z-CESIT-ADI2(KK).
           CLOSE YER.
       K-CESIT1.
      *    DISPLAY Z-CESIT-ADI2(KK) LINE 4 POSITION 68 LOW.

       BANKA.
           MOVE HESAP-KOD TO BANKA-NO.
           IF HESAP-KOD = 0 MOVE "      " TO Z-BANKA-ADI  GO BANKA1.
           OPEN INPUT BANK-NO.
           READ BANK-NO RECORD KEY BANKA-NO INVALID KEY
                MOVE SPACES TO BANKA-ADI Z-BANKA-ADI CLOSE BANK-NO
                GO BANKA1.
           CLOSE BANK-NO.
       BANKA1.

       TABLO-TOPLAM.
           MOVE 1 TO K2.            INITIALIZE BORC5 ALACAK5
           PERFORM ALT-TOPLAM UNTIL BORC(K2) = 0 AND ALACAK(K2) = 0
                OR K2 > 250.
           MOVE BORC5 TO ZZ-BORC.  MOVE ALACAK5 TO ZZ-ALACAK.
           DISPLAY ZZ-BORC  LINE 23 POSITION 48 REVERSE
                  ZZ-ALACAK LINE 23 POSITION 65 REVERSE.
       ACIKLA.
           MOVE 0 TO YO.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      *    DISPLAY " " SIZE 80 LINE 24 POSITION 1    
      *      "    Fiü ile ilgili aáçklama yazçnçz.. "
      *    ACCEPT GEL-ACIKLA LINE 22 POSITION 10 UPDATE PROMPT
      *           NO BEEP LOW ON EXCEPTION YO MOVE 1 TO K
      *           DISPLAY "  " SIZE 70 LINE 25 POSITION 10
      *       GO TESLIMAT.

       KAYIT-11.
           DISPLAY " " LINE 24 ERASE EOS
             "  Fiü Kayçt EDòLòYOR  ....... "
               LINE 25 POSITION 25 REVERSE BLINK beep
             "  Fiü Kayçt EDòLòYOR  ....... "
               LINE 25 POSITION 25 REVERSE BLINK beep.
       KAYIT-1.
           IF CAL-AY NOT = T-AY          DISPLAY " " LINE 24 ERASE EOS
             " Fiü Tarihi ile Äalçüçlan Ay/Yçl Farklç !!! "
                LINE 24 POSITION 18  REVERSE BLINK
            "Kayçt Etmek iáin <E> ye, Vazgeámek iáin ENTER a Dokunun."
                LINE 25 POSITION 10 REVERSE BLINK
                  ACCEPT CEV LINE 25 POSITION 79
               IF CEV = "E" OR "e"   next sentence
                    ELSE    MOVE 1 TO L            GO SONLAMA.
       KAYIT.
           IF YAPRAK1 > 1  AND  DEMO = 1
              DISPLAY " DEMO PROGRAM - Bilgi Yazçlçm. "
                 LINE 4 POSITION 25 REVERSE           GO YAPRAK1.
           MOVE YAPRAK1 TO YAPRAK   MOVE T-YIL TO YIL-B    MOVE 1 TO K2.
           IF YAPRAK = 0 OR T-YIL = 0   DISPLAY " " LINE 25 ERASE EOS
                "  Fiü No ve Yçl Bilgilerini Kontrol ediniz  !!..
      -"ENTER a Dokunun. " LINE 25 POSITION 1 REVERSE BLINK
             ACCEPT CEV LINE 25 POSITION 79  MOVE 1 TO K2 L  GO YAPRAK1.

           IF (BORC5 = 0 OR ALACAK5 = 0) and HESAPNO(1) = SPACES
            DISPLAY " " LINE 25 ERASE EOS
            "Kod ve Tutar eksik. Kayçt Etmek iáin <E> ye, Vazgeámek iáin
      -" ENTER a Dokunun" LINE 25 POSITION 1 REVERSE BLINK
             ACCEPT CEV LINE 25 POSITION 79
             IF CEV = "E" OR "e"  next sentence  ELSE  MOVE 1 TO L
                GO SONLAMA.

           IF BORC5 NOT = ALACAK5
            DISPLAY " " LINE 25 ERASE EOS
            "Borá ve Alacak Toplamlarç eüit deßil.Kayçt iáin <E> ye, Vaz
      -"geámek iáin ENTER" LINE 25 POSITION 1 REVERSE BLINK
             ACCEPT CEV LINE 25 POSITION 79
             IF CEV = "E" OR "e"   next sentence    ELSE
                  MOVE 1 TO L   GO SONLAMA.
           MOVE YAPRAK1 TO YAPRAK D-YAPRAK  H-YAPRAK
           MOVE T-YIL   TO T-YIL3
           OPEN I-O FIS.
           IF HA = "35" CLOSE FIS OPEN OUTPUT FIS
                        CLOSE FIS OPEN I-O    FIS.
           MOVE YEV-NO1 TO YEV-NO.
           MOVE 1 TO K2    MOVE 0 TO D.
       KAY2.
      *    IF BORC(K2) NOT = 0  OR  ALACAK(K2) NOT = 0    PERFORM KAY
      *                ELSE    GO KAY3.
      *     ACCEPT HESAPNO(K2) LINE K1 POSITION 1 UPDATE REVERSE
           IF HESAPNO(K2) NOT = SPACES    PERFORM KAY  ELSE    GO KAY3.
           GO KAY2.
       KAY3.
           CLOSE FIS.
       DEMIR-BAS.
           MOVE 1 TO K2 D-SAYAC.
       DDD.
           DISPLAY " " LINE 24 ERASE EOS
            " Fiü  KAYIT EDòLDò  !!!... " LINE 24 POSITION 31 REVERSE
            BLINK.
       KAYIT2.
           MOVE T-YIL TO SON-YIL
           OPEN I-O SON.
           IF F-CINS2 = 1  MOVE YAPRAK TO AC-YAPRAK.
           IF F-CINS2 = 2  MOVE YAPRAK TO MAH-YAPRAK.
           IF F-CINS2 = 3  MOVE YAPRAK TO TED-YAPRAK.
           IF F-CINS2 = 4  MOVE YAPRAK TO TAH-YAPRAK.
           IF F-CINS2 = 5  MOVE YAPRAK TO KAP-YAPRAK.
           MOVE F-CINS2  TO SON-CINS
           MOVE 1 TO SON-NO.
           WRITE SON-KAYIT INVALID KEY REWRITE SON-KAYIT.
           CLOSE SON.

      *    ACCEPT TED-YAPRAK LINE 15 POSITION 2 UPDATE REVERSE
           IF YO = 27  GO BASA-GIT.
           IF SWW = 2  GO YAZICI.
           IF YO = 2   GO YAZICI.
      *    IF YO = 6   MOVE 0 TO YO
      *       MOVE SAYI3(15) TO NAKLI-TUTAR1      GO BASA-GIT.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
           "F2_ Fiü Yaz
      -"                 ≥ ≥" LINE 25 POSITION 1 REVERSE CONTROL
             CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 79 low ON EXCEPTION YO GO KAYIT2.
       BASA-GIT.
      *    MOVE 1 TO K2 KK K.
      *    PERFORM SIL 18 TIMES
      *    MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *    GO GEL-FIS.
           GO Z1.
       KAY.
           MOVE T-AY    TO AY-B   AY-F
           MOVE T-GUN   TO GUN-B  GUN-F
           MOVE YEV-NO1 TO YEV-NO
           MOVE HESAPNO(K2)   TO HESAP-KOD  HESAP-KOD-H
           MOVE BORC(K2)      TO KBORC1.
           MOVE ALACAK(K2)    TO KALACAK.
           MOVE ACIKLAMA(K2)  TO ACIKLA
           MOVE F-CINS2       TO F-CINS H-CINS.
           MOVE K2 TO SAYAC
      *    DISPLAY BORC(15)  LINE 1 POSITION 1 REVERSE
      *    DISPLAY KBORC1  LINE 6 POSITION 1 REVERSE
      *    ACCEPT FIS-KEY LINE 7 POSITION 1 REVERSE UPDATE NO BEEP
           WRITE FIS-KAY INVALID KEY REWRITE FIS-KAY.
           ADD 1 TO K2.

       ALT-TOPLAM.
           ADD BORC(K2) TO BORC5    ADD ALACAK(K2) TO ALACAK5.
           ADD 1 TO K2.
      *
      *                Y  A  Z  I  C  I
      *
       YAZICI.
           MOVE 0 TO AMB YO.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 23 ERASE EOS
           "Fiü Kopya Sayç :        Yazçcç Hazçrsa <ENTER>' a Dokunun.."
              LINE 25 POSITION 2 REVERSE BLINK CONTROL CONTROL-VALUE.
           ACCEPT NUSHA LINE 25 POSITION 18 UPDATE reverse
              ON EXCEPTION YO   DISPLAY " " LINE 25 ERASE EOS
              MOVE 1 TO  L     GO SONLAMA.
           DISPLAY " " LINE 25 ERASE EOS
           OPEN OUTPUT PRIN.
       TES-YAZ2.
      *    MOVE 1 TO K.      MOVE 0 TO BORC(15) ALACAK(15) SAYI3(15).
      *    PERFORM ALT-TOPLAM 18 TIMES.
           MOVE 0 TO SATIR-SAY T-ALACAK T-BORC.
           MOVE 1 TO K LALE SAYAC
           OPEN OUTPUT FISYAZ        CLOSE FISYAZ FIS.
           OPEN INPUT FIS.           OPEN I-O FISYAZ.
           INITIALIZE HESAP-SIRA
           MOVE YAPRAK1 TO YAPRAK    MOVE F-CINS2 TO F-CINS.
           START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY
                 INITIALIZE E-TARIH ASAYI    CLOSE FIS   GO ACIL2.
       S-AKTAR.
           MOVE SPACES TO HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
           READ FIS NEXT AT END  GO S-YAZ.
      *    DISPLAY HES-KOD-ANA  LINE 6 REVERSE
      *    DISPLAY YAPRAK LINE 7 REVERSE
      *    ACCEPT H-CINS LINE 8 UPDATE REVERSE NO BEEP
           IF LALE = 1   MOVE HES-KOD-ANA TO HES-KOD-ANA2.
           IF YAPRAK = YAPRAK1  AND  F-CINS = F-CINS2
                 NEXT SENTENCE    ELSE   GO S-YAZ.
           MOVE HES-KOD-ANA TO HESAP-NO Z-HESAP-KOD-H YHES-KOD-ANA
           PERFORM AHESAP THRU AHESAP1.
           MOVE ACIKLA TO Z-ACIKLA YACIKLA
           IF HESAP-KOD-ALT NOT = SPACES AND HES-KOD-YAN NOT = SPACES
              MOVE SPACES TO YACIKLA.
           READ FISYAZ RECORD KEY HESAP-SIRA-YAZ INVALID KEY
             MOVE KBORC1      TO Z-BORC2   YKBORC1
             MOVE KALACAK     TO Z-ALACAK2 YKALACAK
             WRITE FIS-KAY-YAZ    GO FF.
           ADD KBORC1 TO YKBORC1        ADD KALACAK TO YKALACAK
           REWRITE FIS-KAY-YAZ INVALID KEY  WRITE FIS-KAY-YAZ.
       FF.
           ADD KBORC1 TO T-BORC.         ADD KALACAK  TO T-ALACAK.

      *    DISPLAY F-CINS   LINE 11  REVERSE
      *    DISPLAY YKBORC1  LINE 12  REVERSE
      *           YKALACAK  LINE 13  REVERSE
      *    ACCEPT HESAP-SIRA-YAZ LINE 14 UPDATE REVERSE NO BEEP

           MOVE ACIKLA TO Z-ACIKLA YACIKLA
           IF HESAP-KOD-ALT NOT = SPACES  MOVE SPACES TO YACIKLA.
           IF HES-KOD-YAN NOT = SPACES     MOVE SPACES TO HES-KOD-ALT
              MOVE HESAP-KOD-YAN TO Z-HES-KOD-YAN  YHES-KOD-YAN
              MOVE HESAP-ANA-YAN TO HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
              PERFORM AHESAP THRU AHESAP1
              MOVE SPACES TO YACIKLA         PERFORM F2 THRU FF2.

           IF HESAP-KOD-ALT NOT = SPACES
              MOVE HESAP-ALT TO HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
              PERFORM AHESAP THRU AHESAP1
              MOVE ACIKLA TO Z-ACIKLA YACIKLA
              MOVE KBORC1  TO YKBORC1        MOVE KALACAK TO YKALACAK
      *       WRITE FIS-KAY-YAZ INVALID KEY  REWRITE FIS-KAY-YAZ.
              WRITE FIS-KAY-YAZ.

           IF HESAP-KOD-ALT1 NOT = SPACES
              MOVE HESAP-ALT1 TO HESAP-NO Z-HESAP-KOD-H  YHESAP-KOD
              PERFORM AHESAP THRU AHESAP1
      *        MOVE ACIKLA TO Z-ACIKLA YACIKLA
      *       WRITE FIS-KAY-YAZ INVALID KEY REWRITE FIS-KAY-YAZ.
              WRITE FIS-KAY-YAZ.
           IF HESAP-KOD-ALT2 NOT = SPACES
              MOVE HESAP-ALT2 TO HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
              PERFORM AHESAP THRU AHESAP1
      *       MOVE ACIKLA TO Z-ACIKLA YACIKLA
      *       WRITE FIS-KAY-YAZ INVALID KEY REWRITE FIS-KAY-YAZ.
              WRITE FIS-KAY-YAZ.
           MOVE SPACES TO HESAP-KOD-H Z-ACIKLA YACIKLA
           ADD 1 TO LALE.
           GO S-AKTAR.
       S-YAZ.
           CLOSE FIS FISYAZ.

       KOPYA-YAZ.
           PERFORM TES-YAZ THRU TOPLAM-SATIRI-YAZIM  NUSHA TIMES.
           GO AMB-VARMI.

       TES-YAZ.
           MOVE YAPRAK1 TO Z-YAPRAK.
      *    MOVE AY-B    TO Z-AY.      MOVE GUN-B TO Z-GUN .
           MOVE YEV-NO1 TO Z-YEV-NO
           WRITE DOKUM FROM BAS1.     WRITE DOKUM FROM Z-TARIH.          
           IF F-CINS2 = 1  WRITE DOKUM FROM BAS51.
           IF F-CINS2 = 2  WRITE DOKUM FROM BAS52.
           IF F-CINS2 = 3  WRITE DOKUM FROM BAS53.
           IF F-CINS2 = 4  WRITE DOKUM FROM BAS54.
           IF F-CINS2 = 5  WRITE DOKUM FROM BAS55.
           WRITE DOKUM FROM BAS6.           WRITE DOKUM FROM BAS7.
           WRITE DOKUM FROM BAS8.           WRITE DOKUM FROM BAS9.
           ADD 7 TO SATIR-SAY.
      *    ACCEPT BAS8 LINE 15 POSITION 1 UPDATE reverse
      *       ON EXCEPTION YO   DISPLAY " " LINE 25 ERASE EOS.
       F-YAZ.
           OPEN INPUT FISYAZ.
           MOVE HES-KOD-ANA2 TO HESAP-NO.

           PERFORM SATIR-AKTAR THRU SATIR-YAZ.

       TOPLAM-SATIRI-YAZIM.
           MOVE SPACES   TO SATIR.
           MOVE T-BORC   TO Z-BORC2       MOVE T-ALACAK TO Z-ALACAK2
           MOVE "                TOPLAM : " TO Z-ACIKLA.
           MOVE 1 TO J.      MOVE 0 TO I.
           INITIALIZE  BAS16 BAS17.
           WRITE DOKUM FROM CIZ1.   WRITE DOKUM FROM SATIR.
           WRITE DOKUM FROM CIZ1. 
*******************
           MOVE T-BORC TO SAYI        MOVE SAYI   TO SAY1.
           MOVE SPACES TO YAZI 
           PERFORM HARF-YAZ THRU YAZIM-SON2.
****************

           WRITE DOKUM FROM YAZI.
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM BAS17.  WRITE DOKUM FROM BAS16.
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
           ADD 12 TO SATIR-SAY
           COMPUTE BB = 65 - SATIR-SAY.
           PERFORM BOS BB TIMES.
       AMB-VARMI.
           DISPLAY " " LINE 24 ERASE EOS
             "  DôKöM BòTTò  !  " LINE 25 POSITION 25 REVERSE BLINK.
           ACCEPT CEV LINE 25 POSITION 75
           DISPLAY " " LINE 24 ERASE EOS       MOVE 0 TO YO
           CLOSE PRIN
           GO SONLAMA.

       SATIR-AKTAR.
           READ FISYAZ NEXT AT END  GO SATIR-YAZ.
      *    DISPLAY HESAP-NO    LINE 17 REVERSE
      *    ADD  YKBORC1    TO TBORC1
           ADD  YKALACAK   TO TALACAK
           MOVE YACIKLA    TO Z-ACIKLA.
           MOVE YHESAP-KOD TO HESAP-NO  Z-HESAP-KOD-H
           PERFORM AHESAP THRU AHESAP1
           IF Z-HESAP-KOD-H = SPACES   GO SATIR-AKTAR.
           MOVE YKBORC1      TO Z-BORC2 
           MOVE YKALACAK     TO Z-ALACAK2
           WRITE DOKUM FROM SATIR.      ADD 1  TO SATIR-SAY
           GO SATIR-AKTAR.
       SATIR-YAZ.
           CLOSE FISYAZ.
       SATIR-YAZ2.
           PERFORM SATIR-AKTAR.
           ADD BORC(K) TO BORC(15)    ADD ALACAK(K) TO ALACAK(15)
           ADD 1 TO K.

       F2.
           READ FISYAZ RECORD KEY HESAP-SIRA-YAZ INVALID KEY
             MOVE KBORC1      TO Z-BORC2   YKBORC1
             MOVE KALACAK     TO Z-ALACAK2 YKALACAK
             WRITE FIS-KAY-YAZ   GO FF2.
           ADD KBORC1   TO  YKBORC1
           ADD KALACAK  TO  YKALACAK
           REWRITE FIS-KAY-YAZ INVALID KEY  WRITE FIS-KAY-YAZ.
       FF2.

       AHESAP.
           OPEN INPUT HES-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY
                MOVE SPACES TO Z-HESAP-ADI   GO AHESAP1.
           MOVE HESAP-ADI   TO Z-HESAP-ADI.
       AHESAP1.
           CLOSE HES-NO.

       KONTROL.
           COMPUTE KON-SAYI3 = BORC(K) * ALACAK(K).
           MOVE KON-SAYI3 TO SAYI3(K) DEG3(K).
       KONTROL2.
      *    IF BORC(K) < KON-BORC1 DISPLAY
      *       " H A T A (Toplamç DÅzelt) " LINE 4 POSITION 30 BLINK 
      *       REVERSE
      *      MOVE KON-BORC1 TO BORC(K) KBORC1
      *        ELSE  DISPLAY
      *         "                          " LINE 4 POSITION 30.

       BOS.
           WRITE DOKUM FROM BOS.

       KONTROL3.
           MOVE SAYI3(K) TO DEG3(K).
           IF BORC(K) = 0    
              COMPUTE BORC(K) = ALACAK(K) + SAYI3(K)
              MOVE BORC(K) TO Z-BORC(K)
              DISPLAY Z-BORC(K) LINE K1 POSITION 51 LOW.
           IF SAYI3(K) NOT = 0 AND BORC(K) NOT = 0 AND ALACAK(K) = 0  
              COMPUTE ALACAK(K) = BORC(K) - SAYI3(K)
              MOVE ALACAK(K) TO Z-ALACAK(K)   MOVE SAYI3(K) TO DEG3(K)
              DISPLAY Z-ALACAK(K) LINE K1 POSITION 66 LOW
              DEG3(K) LINE K1 POSITION 24 LOW.

      *    IF SAYI3(K) = 0 AND YO = 25
      *      MOVE 0 TO SAYI3(K) DEG3(K)
      *      DISPLAY DEG3(K) LINE K1 POSITION 34 LOW.
      *       NEXT SENTENCE
      *       ELSE

            IF SAYI3(K) = 0 AND BORC(K) NOT = 0 
              COMPUTE SAYI3(K) = BORC(K) - ALACAK(K)
              MOVE SAYI3(K) TO DEG3(K)
              DISPLAY DEG3(K) LINE K1 POSITION 24 LOW
              END-IF.
           IF ALACAK(K) NOT = 0 AND BORC(K) NOT = 0 AND SAYI3(K) = 0
              COMPUTE SAYI3(K) = BORC(K) - ALACAK(K)
              MOVE SAYI3(K) TO DEG3(K)
              DISPLAY DEG3(K) LINE K1 POSITION 24 LOW.
           IF ALACAK(K) NOT = 0 AND BORC(K) NOT = 0
                     AND SAYI3(K) NOT = 0
              COMPUTE BORC(K) = ALACAK(K) + SAYI3(K)
              COMPUTE SAYI3(K) = BORC(K) - ALACAK(K)
              MOVE BORC(K) TO Z-BORC(K)
      *       MOVE SAYI3(K) TO DEG3(K) KSAYI3
              DISPLAY Z-BORC(K) LINE K1 POSITION 51  LOW
              DISPLAY DEG3(K) LINE K1 POSITION 24 LOW
      *        COMPUTE ALACAK(K) = BORC(K) - SAYI3(K)
              MOVE ALACAK(K) TO Z-ALACAK(K)    
              DISPLAY Z-ALACAK(K) LINE K1 POSITION 66 LOW.
       KONTROL4.
           IF ALACAK(K) NOT = 0 AND BORC(K) NOT = 0 AND SAYI3(K) NOT = 0  
              COMPUTE BORC(K) = ALACAK(K) + SAYI3(K)
              MOVE BORC(K) TO Z-BORC(K)
              DISPLAY Z-BORC(K) LINE K1 POSITION 1 LOW.
           IF ALACAK(K) NOT = 0 AND BORC(K) NOT = 0
                    AND SAYI3(K) NOT = 0  
              COMPUTE BORC(K) = ALACAK(K) + SAYI3(K)
              COMPUTE SAYI3(K) = BORC(K) - ALACAK(K)
              MOVE BORC(K) TO Z-BORC(K)
      *       MOVE SAYI3(K) TO DEG3(K) KSAYI3
              DISPLAY Z-BORC(K) LINE K1 POSITION 1  LOW
              DISPLAY DEG3(K) LINE K1 POSITION 24 LOW
      *        COMPUTE ALACAK(K) = BORC(K) - SAYI3(K)
              MOVE ALACAK(K) TO Z-ALACAK(K)    
              DISPLAY Z-ALACAK(K) LINE K1 POSITION 66 LOW.
      *      ELSE
      *       COMPUTE ALACAK(K) = BORC(K) - SAYI3(K)
      *       MOVE ALACAK(K) TO Z-ALACAK(K)
      *       DISPLAY Z-ALACAK(K) LINE K1 POSITION 66 LOW.

      *
      *    KAYIT    S i L M E
      *

       SILME.
           MOVE 0 TO YO SW.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
            "        <S> Satçr Silme , <ENTER>_ Vazgeáme    < >    "
               LINE 25 POSITION 26 BLINK LOW CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 74 PROMPT ON EXCEPTION YO GO AAA.
           OPEN I-O FIS.
           MOVE YAPRAK1 TO YAPRAK      MOVE Y-SAYAC(K)  TO SAYAC.
           MOVE F-CINS2  TO F-CINS.
           READ FIS RECORD KEY FIS-KEY INVALID KEY  CLOSE FIS  GO ZEMIN.
       SILX.
           DELETE FIS INVALID KEY  GO KAY6.
           ADD 1 TO SAYAC
           GO SILX.
       KAY6.
           CLOSE FIS. 

           OPEN I-O FIS.
           COMPUTE K4 = K + 1.
       S-KAY.
           COMPUTE K = K4 - 1           MOVE K TO SAYAC
           IF K4 > SON-SAYAC   GO S-KAY2.
      *     DISPLAY K4 LINE 14 POSITION 1 REVERSE
      *     ACCEPT  K  LINE 15 POSITION 1 REVERSE UPDATE NO BEEP
           MOVE YEV-NO1      TO YEV-NO.
           MOVE F-CINS2      TO F-CINS   H-CINS.
           MOVE BORC(K4)     TO KBORC1   BORC(K)   Z-BORC(K).
           MOVE ALACAK(K4)   TO KALACAK  ALACAK(K) Z-ALACAK(K).
           MOVE HESAPNO(K4)  TO HESAP-KOD HESAP-KOD-H HESAPNO(K)
           MOVE ACIKLAMA(K4) TO ACIKLA   ACIKLAMA(K).
           WRITE FIS-KAY
      *          INVALID KEY WRITE FIS-KAY.
           ADD 1 TO K4
           GO S-KAY.

      *    ACCEPT HESAP-SIRA LINE 10 POSITION 1 REVERSE UPDATE NO BEEP
      *    IF Y-SAYAC(K) = 0  MOVE K TO SAYAC  ELSE
      *                       MOVE Y-SAYAC(K) TO SAYAC.
       S-KAY2.
           CLOSE FIS. 

           INITIALIZE BORC(K4) Z-BORC(K4) ALACAK(K4) Z-ALACAK(K4) 
              HESAPNO(K4) HESAPNO(K4) ACIKLAMA(K4)  ACIKLAMA(K4).


      *    OPEN I-O FIS.
      *    MOVE YAPRAK1   TO YAPRAK
      *    MOVE SON-SAYAC TO SAYAC.
      *    MOVE F-CINS2   TO F-CINS.
      *    READ FIS RECORD KEY FIS-KEY INVALID KEY  CLOSE FIS  GO ZEMIN.
      *SILX2.
      *    DELETE FIS INVALID KEY CLOSE FIS PERFORM HATA-I GO ZEMIN.
      *    DISPLAY SON-SAYAC LINE 14 POSITION 1 REVERSE 
      *    ACCEPT  SAYAC LINE 15 POSITION 1 REVERSE UPDATE NO BEEP
      *    CLOSE FIS. 
           PERFORM AC THRU ACIL2.
           GO SONLAMA.
 
      *
      *                   HESAP  PLANI  LòSTESò     
      *

       HESAP-LISTE.
           MOVE J TO JJ        INITIALIZE ESEC  ZSEC1 J.
           DISPLAY " " LINE 24 ERASE EOS.
           MOVE 2 TO SAT.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY " HesapKod         Hesap Adç               "
              LINE 2 POSITION 39 REVERSE CONTROL CONTROL-VALUE.
           OPEN INPUT HES-NO.
           IF HA = "35"   DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "  Hesap Planç Yok. Tançmlayçnçz !!!.  <ENTER> òleri "
              LINE 15 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
                   ACCEPT CEV LINE 5 POSITION 12  CLOSE HES-NO  go son.
           if YO = 10 
      * AND  ADA = 0
             MOVE HESAPNO(K) TO HESAP-NO
             MOVE 4 TO N1    MOVE 1 TO N    MOVE 2 TO SAT    MOVE 0 TO J
             MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
             START HES-NO KEY NOT LESS THAN HESAP-NO INVALID KEY
                   CLOSE HES-NO
                   PERFORM HATA-I             PERFORM SAG-TARAF
                   MOVE 0 TO SW               GO SONLA.
           IF YO = 9         MOVE 1 TO N
              MOVE HESAPNOA(K) TO HESAP-ADI  ADI
              MOVE 2 TO SAT MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY 
                    CLOSE HES-NO
                    PERFORM HATA-I             PERFORM SAG-TARAF
                    MOVE 0 TO SW YO            GO SONLA.
           IF ADA = 4
              MOVE 1 TO N    MOVE HESAPNOA(K) TO HESAP-ADI ADI
              MOVE 2 TO SAT  MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
                    CLOSE HES-NO
      *             ACCEPT CEV LINE 25 POSITION 80 LOW
                    PERFORM HATA-I          PERFORM SAG-TARAF
                    MOVE 0 TO SW YO         GO SONLA.
       F-OKU2.
           READ HES-NO NEXT AT END  MOVE 0 TO J  MOVE 2 TO SAT
                CLOSE HES-NO   GO FON2.
           IF HESAP-NO = SPACES  OR  HESAP-NO = "00000"  GO F-OKU2.
           MOVE HESAP-ADI TO ADI-K
      *     IF ADA = 4 AND AAA(1) NOT = KARSILAS(1)   MOVE 0 TO J
      *           MOVE 2 TO SAT   CLOSE HES-NO   GO FON2.
           ADD 1 TO J.
           IF J > 1199   CLOSE HES-NO    MOVE 0 TO J   MOVE 2 TO SAT
              GO FON2.
           MOVE HESAP-NO TO HESS-NO(J)   MOVE HESAP-ADI TO DIZ-ADI(J).
           GO F-OKU2.
       FON2.
           ADD 1 TO SAT J.
           IF HESS-NO(J) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥                                         "
                 LINE SAT POSITION 39 LOW
                    HESS-NO(J) LINE SAT POSITION 40 LOW
                    DIZ-ADI(J) LINE SAT POSITION 57 LOW.
        GIRA1.
           IF SAT > 23
              DISPLAY "Yîn Tuü Kullan.,     <Enter>_Seá          "
                LINE 25 POSITION 39 REVERSE   MOVE 3 TO SAT    GO FAK.
           IF HESS-NO(J) = 0                   ADD 1 TO SAT
              DISPLAY "≥                                        "
                 LINE SAT POSITION 39 low      ADD 1 TO SAT
              DISPLAY "Yîn Tuü.Kullan,     <Enter> Seá          "
                LINE SAT POSITION 39 REVERSE   MOVE 3 TO SAT   GO FAK.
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
      *    DISPLAY J  LINE 15 POSITION 1 LOW.
      *    DISPLAY SW LINE 17 POSITION 1 LOW.
           MOVE 0 TO SW YO
           DISPLAY DIZ-ADI(J) LINE N1 POSITION 57 REVERSE
              CONTROL CONTROL-VALUE 
           ACCEPT HESS-NO(J)  LINE N1 POSITION 40 UPDATE REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
              DISPLAY HESS-NO(J) LINE N1 POSITION 40 LOW
              DISPLAY DIZ-ADI(J) LINE N1 POSITION 57 LOW  GO FAAA2.
           MOVE 2 TO SATI.
           MOVE HESS-NO(J) TO HESAP-NO2 HESAP3 HESAPNO(K) HESAP-KOD

           MOVE DIZ-ADI(J) TO HESAP-ADI HESAP-ADI1 Z-HESAP-ADI
                              Z-HESAP-ADI2 DEG4A(K) HESAPNOA(K)
      *    MOVE Z-KDV-ORAN3(K) TO Z-KDV-ORAN1(K)
           PERFORM SAG-TARAF
      *    DISPLAY HESAP-NO2  LINE K1 POSITION 1 LOW
      *    DISPLAY YH-NO(J)   LINE K1 POSITION 7 LOW
           DISPLAY HESAPNO(K) LINE K1 POSITION 1 LOW
           DISPLAY Z-HESAP-ADI2 LINE K1 POSITION 17 LOW
           MOVE 0 TO SW YO      MOVE JJ TO J
           DISPLAY
            " GÅn/Ay : __/     " LINE 1 POSITION 60 LOW CONTROL
                  CONTROL-VALUE
            "    Yçl :                                               Yîv
      -"miye No :      " LINE 2 POSITION 1  LOW
                   T-YIL LINE 2 POSITION 11 LOW
                   Z-GUN LINE 1 POSITION 70 LOW
                    Z-AY LINE 1 POSITION 73 LOW
                  YEV-NO LINE 2 POSITION 70 LOW.
           GO Z1.

       FAAA2.

      * 52(14) Yukarç, 53(22) Aüaßç

           IF AAAA = 1 AND SW = 27   MOVE 2 TO SATI
              PERFORM SAG-TARAF MOVE 0 TO SW            GO SAGA.
      *       DISPLAY HESAP-ADI LINE K1 POSITION 58 LOW
           IF SW = 27  MOVE 2 TO SATI
              PERFORM SAG-TARAF  MOVE 0 TO SW YO
      *       DISPLAY HESAP-ADI1 LINE K1 POSITION 58 LOW
              MOVE JJ TO J       MOVE 0 TO SW YO        GO SAGA.
           IF SW = 53 AND HESS-NO(J) = SPACES   GO F3.
           IF SW = 13 AND HESS-NO(J) = SPACES   MOVE 2 TO SATI
      *        ACCEPT CEV LINE 21 POSITION 42
              MOVE 0 TO SW YO   GO SAGA.
           IF SW = 67  GO FYUK-PEC2.
           IF SW = 68  GO FAS-PEC2.

           IF SW = 52 AND N1 = 3 AND J NOT = 1 MOVE 2 TO SAT
              SUBTRACT 1 FROM J GIVING T       MOVE T TO J
              PERFORM YUK 22 TIMES             MOVE T TO J    GO F3.
           IF SW = 52  GO FYUKARI2.
           IF SW = 53  AND  N1 = 24  MOVE 2 TO SAT
              SUBTRACT 21 FROM J     PERFORM FON2 22 TIMES    GO F3.
           IF SW = 53  GO FASAGI2.
           IF SW = 13  MOVE 2 TO SATI          PERFORM SAG-TARAF
              MOVE HESS-NO(J) TO HESAP-NO2 HESAP-NO
              DISPLAY HESAP-NO2 LINE K1 POSITION 1  LOW
                      HESAP-ADI LINE K1 POSITION 17    GO SAGA.
           GO F12.
**************
       FYUK-PEC2.
           IF J < 23            MOVE 2 TO SAT N   MOVE 1 TO T J
              PERFORM YUK 22 TIMES
              MOVE T TO J       MOVE 1 TO N         GO F3.
           MOVE 2 TO SAT N
           SUBTRACT 22 FROM J GIVING T       MOVE T TO J
           PERFORM YUK 22 TIMES
           MOVE T TO J  MOVE 1 TO N          GO F3.

       FAS-PEC2.
           MOVE 2 TO SAT.     MOVE J TO T      MOVE S-SON TO J 
           PERFORM YUK 22 TIMES
           ADD 22 TO T
           MOVE 0 TO SW YO.  MOVE T TO J       GO F3.

       FASAGI2.
           IF N > SON-1   MOVE SONA TO N       ELSE
                          ADD 1 TO N J.
           GO F3.
       FYUKARI2.
           IF N < 2       MOVE 1 TO N             ELSE
                          SUBTRACT 1 FROM N J.
           GO F3.
       FYUKARI.
           MOVE J TO J2.    ADD 22 TO J2
           IF HESS-NO(J2) = SPACES GO F12.
       YUK.
           ADD 1 TO SAT.
           IF HESS-NO(J) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥                                         "
                    LINE SAT POSITION 39 LOW
                    HESS-NO(J) LINE SAT POSITION 40 LOW
                    DIZ-ADI(J) LINE SAT POSITION 57 LOW.
           ADD 1 TO J.      MOVE J TO S-SON.

       SAG-TARAF.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY 
            "                                          " LINE 2 POSITION
                39 CONTROL CONTROL-VALUE
            "                                          " LINE 3 POSITION
                39 
            "                                          " LINE 4 POSITION
                39 
            "                                          " LINE 5 POSITION
                39
            "                                          " LINE 22
                POSITION 39
           PERFORM CIZ2.            MOVE 1 TO T
           MOVE 5 TO SATI.          PERFORM SAG-TARAF1 17 TIMES.
           MOVE 22 TO SATI.         PERFORM SAG-TARAF2 3  TIMES.
           IF AA = 0  DISPLAY " " LINE 25 ERASE EOS
                         " F1_ Son      "  LINE 25 POSITION 1 LOW
                         ELSE
             DISPLAY " " LINE 25 ERASE EOS
                " F1_ Son, F2_ Fiü Yaz, F7_ Satçr Silme "
                  LINE 25 POSITION 1 REVERSE.
       SAG-TARAF1.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE BORC(T) TO Z-BORC(T).
           DISPLAY "                                          "
                             LINE SATI POSITION 39
      *             DEG4A(T) LINE SATI POSITION 17
                   Z-BORC(T) LINE SATI POSITION 51 LOW
                 Z-ALACAK(T) LINE SATI POSITION 66 LOW
                 ACIKLAMA(T) LINE SATI POSITION 22 LOW.
           ADD 1 TO SATI T.
       SAG-TARAF2.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY "                                          "
                      LINE SATI POSITION 39.
           ADD 1 TO SATI. 

       HARF-YAZ.
           MOVE "Y" TO YAZ(J).           ADD 1 TO J.
           MOVE "a" TO YAZ(J).           ADD 1 TO J.
           MOVE "l" TO YAZ(J).           ADD 1 TO J.
           MOVE "n" TO YAZ(J).           ADD 1 TO J.
           MOVE "ç" TO YAZ(J).           ADD 1 TO J.
           MOVE "z" TO YAZ(J).           ADD 1 TO J.
           MOVE "*" TO YAZ(J).           ADD 1 TO J.
       HARF.
      *    ADD 1 TO J.
       K-ISLE.
           ADD 1 TO I.
           IF P(I) = 0 GO K-ISLE2.
           IF P(I) = 1 GO K-ISLE1.
       K-ISLEA.
           IF P(I) = 2 PERFORM IKI.
           IF P(I) = 3 PERFORM UC.
           IF P(I) = 4 PERFORM DORT.
           IF P(I) = 5 PERFORM BES.
           IF P(I) = 6 PERFORM ALTI.
           IF P(I) = 7 PERFORM YEDI.
           IF P(I) = 8 PERFORM SEKIZ.
           IF P(I) = 9 PERFORM DOKUZ.
       K-ISLE1.
           PERFORM YUZ.     
       K-ISLE2.
           ADD 1 TO I.
           IF P(I) = 0 GO K-ISLE3.
       K-ISLE20.
           IF P(I) = 1 PERFORM ONN.
           IF P(I) = 2 PERFORM YIRMI.
           IF P(I) = 3 PERFORM OTUZ.
           IF P(I) = 4 PERFORM KIRK.
           IF P(I) = 5 PERFORM ELLI.
           IF P(I) = 6 PERFORM ALTMIS.
           IF P(I) = 7 PERFORM YETMIS.
           IF P(I) = 8 PERFORM SEKSEN.
           IF P(I) = 9 PERFORM DOKSAN.
       K-ISLE3.
           ADD 1 TO I.
           IF P(I) = 0 GO K-ISLE4.
           IF P(I) = 1 PERFORM BIR GO K-ISLE4A.
           PERFORM ISLEA.
       K-ISLE4.
           IF P(1) = 0 AND P(2) = 0 AND P(3) = 0 GO T-ISLE.
       K-ISLE4A.
           PERFORM KANTRILYON.
       T-ISLE.
           ADD 1 TO I.
           IF P(I) = 0 GO T-ISLE2.
           IF P(I) = 1 GO T-ISLE1.
       T-ISLEA.
           IF P(I) = 2 PERFORM IKI.
           IF P(I) = 3 PERFORM UC.
           IF P(I) = 4 PERFORM DORT.
           IF P(I) = 5 PERFORM BES.
           IF P(I) = 6 PERFORM ALTI.
           IF P(I) = 7 PERFORM YEDI.
           IF P(I) = 8 PERFORM SEKIZ.
           IF P(I) = 9 PERFORM DOKUZ.
       T-ISLE1.
           PERFORM YUZ.
       T-ISLE2.
           ADD 1 TO I.
           IF P(I) = 0 GO T-ISLE3.
       T-ISLE20.
           IF P(I) = 1 PERFORM ONN.
           IF P(I) = 2 PERFORM YIRMI.
           IF P(I) = 3 PERFORM OTUZ.
           IF P(I) = 4 PERFORM KIRK.
           IF P(I) = 5 DISPLAY "GEL 1 " LINE 10 PERFORM ELLI.
           IF P(I) = 6 PERFORM ALTMIS.
           IF P(I) = 7 PERFORM YETMIS.
           IF P(I) = 8 PERFORM SEKSEN.
           IF P(I) = 9 PERFORM DOKSAN.
       T-ISLE3.
           ADD 1 TO I.
           IF P(I) = 0 GO T-ISLE4.
           IF P(I) = 1 PERFORM BIR GO T-ISLE4A.
           PERFORM ISLEA.
       T-ISLE4.
           IF P(4) = 0 AND P(5) = 0 AND P(6) = 0 GO M-ISLE.
       T-ISLE4A.
           PERFORM TRILYON.
       M-ISLE.
           ADD 1 TO I.
           IF P(I) = 0 GO M-ISLE2.
           IF P(I) = 1 GO M-ISLE1.
       M-ISLEA.
           IF P(I) = 2 PERFORM IKI.
           IF P(I) = 3 PERFORM UC.
           IF P(I) = 4 PERFORM DORT.
           IF P(I) = 5 PERFORM BES.
           IF P(I) = 6 PERFORM ALTI.
           IF P(I) = 7 PERFORM YEDI.
           IF P(I) = 8 PERFORM SEKIZ.
           IF P(I) = 9 PERFORM DOKUZ.
       M-ISLE1.
           PERFORM YUZ.     
       M-ISLE2.
           ADD 1 TO I.
           IF P(I) = 0 GO M-ISLE3.
       M-ISLE20.
           IF P(I) = 1 PERFORM ONN.
           IF P(I) = 2 PERFORM YIRMI.
           IF P(I) = 3 PERFORM OTUZ.
           IF P(I) = 4 PERFORM KIRK.
           IF P(I) = 5 PERFORM ELLI.
           IF P(I) = 6 PERFORM ALTMIS.
           IF P(I) = 7 PERFORM YETMIS.
           IF P(I) = 8 PERFORM SEKSEN.
           IF P(I) = 9 PERFORM DOKSAN.
       M-ISLE3.
           ADD 1 TO I.
           IF P(I) = 0 GO M-ISLE4.
           IF P(I) = 1 PERFORM BIR GO M-ISLE4A.
           PERFORM ISLEA.
       M-ISLE4.
           IF P(7) = 0 AND P(8) = 0 AND P(9) = 0 GO ISLE.
       M-ISLE4A.
           PERFORM MILYAR.
       ISLE.
           ADD 1 TO I.
           IF P(I) = 0 GO ISLE2.
           IF P(I) = 1 GO ISLE1.
       ISLEA.
           IF P(I) = 2 PERFORM IKI.
           IF P(I) = 3 PERFORM UC.
           IF P(I) = 4 PERFORM DORT.
           IF P(I) = 5 PERFORM BES.
           IF P(I) = 6 PERFORM ALTI.
           IF P(I) = 7 PERFORM YEDI.
           IF P(I) = 8 PERFORM SEKIZ.
           IF P(I) = 9 PERFORM DOKUZ.
       ISLE1.
           PERFORM YUZ.     
       ISLE2.
           ADD 1 TO I.
           IF P(I) = 0 GO ISLE3.
       ISLE20.
           IF P(I) = 1 PERFORM ONN.
           IF P(I) = 2 PERFORM YIRMI.
           IF P(I) = 3 PERFORM OTUZ.
           IF P(I) = 4 PERFORM KIRK.
           IF P(I) = 5 PERFORM ELLI.
           IF P(I) = 6 PERFORM ALTMIS.
           IF P(I) = 7 PERFORM YETMIS.
           IF P(I) = 8 PERFORM SEKSEN.
           IF P(I) = 9 PERFORM DOKSAN.
       ISLE3.
           ADD 1 TO I.
           IF P(I) = 0 GO ISLE4.
           IF P(I) = 1 PERFORM BIR GO ISLE4A.
           PERFORM ISLEA.
       ISLE4.
           IF P(10) = 0 AND P(11) = 0 AND P(12) = 0 GO ISLE5.
       ISLE4A.
           PERFORM MILYON.

       ISLE5.
           ADD 1 TO I.
           IF P(I) = 0 GO ISLE7.
           IF P(I) = 1 GO ISLE6.
           PERFORM ISLEA.
       ISLE6.
           PERFORM YUZ.
       ISLE7.
           ADD 1 TO I.
           IF P(I) = 0 GO ISLE8.
           PERFORM ISLE20.
       ISLE8.
           ADD 1 TO I.
           IF P(I) = 0 GO ISLE9.
           IF P(I) = 1 PERFORM BIR GO ISLE9A.
           PERFORM ISLEA.
       ISLE9.
           IF P(13) = 0 AND P(14) = 0 AND P(15) = 0 GO ISLE10.
       ISLE9A.
      *    IF ( P(12) = 0 ) AND ( P(10) NOT = 0 OR P(11) NOT = 0 )
      *       PERFORM BIR.
           PERFORM BIN.
       ISLE10.
           ADD 1 TO I.
           IF P(I) = 0 GO ISLE12.
           IF P(I) = 1 GO ISLE11.
           PERFORM ISLEA.
       ISLE11.
           PERFORM YUZ.
       ISLE12.
           ADD 1 TO I.
           IF P(I) = 0 GO ISLE13.
           PERFORM ISLE20.
       ISLE13.
           ADD 1 TO I.
           IF P(I) = 0 GO ISLE-SON.
           IF P(I) = 1 PERFORM BIR GO ISLE-SON.
           PERFORM ISLEA.
       ISLE-SON.
           MOVE "*" TO YAZ (J).          ADD 1 TO J.
      *    MOVE "L" TO YAZ (J).          ADD 1 TO J.
      *    MOVE "i" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "r" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "a" TO YAZ (J)           ADD 1 TO J.
       ISLE-SON1.
           GO YAZIM-SON2.
       BIR.
           MOVE "B" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" TO YAZ(J).           ADD 1 TO J.
       IKI.
           MOVE "ò" TO YAZ(J).           ADD 1 TO J.
           MOVE "k" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
       UC.
           MOVE "ö" TO YAZ(J).           ADD 1 TO J.
           MOVE "á" TO YAZ(J).           ADD 1 TO J.
       DORT.
           MOVE "D" TO YAZ(J).           ADD 1 TO J.
           MOVE "î" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" TO YAZ(J).           ADD 1 TO J.
           MOVE "t" TO YAZ(J).           ADD 1 TO J.
       BES.
           MOVE "B" TO YAZ(J).           ADD 1 TO J.
           MOVE "e" TO YAZ(J).           ADD 1 TO J.
           MOVE "ü" TO YAZ(J).           ADD 1 TO J.
       ALTI.
           MOVE "A" TO YAZ(J).           ADD 1 TO J.
           MOVE "l" TO YAZ(J).           ADD 1 TO J.
           MOVE "t" TO YAZ(J).           ADD 1 TO J.
           MOVE "ç" TO YAZ(J).           ADD 1 TO J.
       YEDI.
           MOVE "Y" TO YAZ(J).           ADD 1 TO J.
           MOVE "e" TO YAZ(J).           ADD 1 TO J.
           MOVE "d" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
       SEKIZ.
           MOVE "S" TO YAZ(J).           ADD 1 TO J.
           MOVE "e" TO YAZ(J).           ADD 1 TO J.
           MOVE "k" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "z" TO YAZ(J).           ADD 1 TO J.
       DOKUZ.
           MOVE "D" TO YAZ(J).           ADD 1 TO J.
           MOVE "o" TO YAZ(J).           ADD 1 TO J.
           MOVE "k" TO YAZ(J).           ADD 1 TO J.
           MOVE "u" TO YAZ(J).           ADD 1 TO J.
           MOVE "z" TO YAZ(J).           ADD 1 TO J.
       ONN.
           MOVE "O" TO YAZ(J).           ADD 1 TO J.
           MOVE "n" TO YAZ(J).           ADD 1 TO J.
       YIRMI.
           MOVE "Y" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" TO YAZ(J).           ADD 1 TO J.
           MOVE "m" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
       OTUZ.
           MOVE "O" TO YAZ(J).           ADD 1 TO J.
           MOVE "t" TO YAZ(J).           ADD 1 TO J.
           MOVE "u" TO YAZ(J).           ADD 1 TO J.
           MOVE "z" TO YAZ(J).           ADD 1 TO J.
       KIRK.
           MOVE "K" TO YAZ(J).           ADD 1 TO J.
           MOVE "ç" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" TO YAZ(J).           ADD 1 TO J.
           MOVE "k" TO YAZ(J).           ADD 1 TO J.
       ELLI.
           MOVE "E" TO YAZ(J).           ADD 1 TO J.
           MOVE "l" TO YAZ(J).           ADD 1 TO J.
           MOVE "l" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
       ALTMIS.
           MOVE "A" TO YAZ(J).           ADD 1 TO J.
           MOVE "l" TO YAZ(J).           ADD 1 TO J.
           MOVE "t" TO YAZ(J).           ADD 1 TO J.
           MOVE "m" TO YAZ(J).           ADD 1 TO J.
           MOVE "ç" TO YAZ(J).           ADD 1 TO J.
           MOVE "ü" TO YAZ(J).           ADD 1 TO J.
       YETMIS.
           MOVE "Y" TO YAZ(J).           ADD 1 TO J.
           MOVE "e" TO YAZ(J).           ADD 1 TO J.
           MOVE "t" TO YAZ(J).           ADD 1 TO J.
           MOVE "m" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "ü" TO YAZ(J).           ADD 1 TO J.
       SEKSEN.
           MOVE "S" TO YAZ(J).           ADD 1 TO J.
           MOVE "e" TO YAZ(J).           ADD 1 TO J.
           MOVE "k" TO YAZ(J).           ADD 1 TO J.
           MOVE "s" TO YAZ(J).           ADD 1 TO J.
           MOVE "e" TO YAZ(J).           ADD 1 TO J.
           MOVE "n" TO YAZ(J).           ADD 1 TO J.
       DOKSAN.
           MOVE "D" TO YAZ(J).           ADD 1 TO J.
           MOVE "o" TO YAZ(J).           ADD 1 TO J.
           MOVE "k" TO YAZ(J).           ADD 1 TO J.
           MOVE "s" TO YAZ(J).           ADD 1 TO J.
           MOVE "a" TO YAZ(J).           ADD 1 TO J.
           MOVE "n" TO YAZ(J).           ADD 1 TO J.
       YUZ.
           MOVE "Y" TO YAZ(J).           ADD 1 TO J.
           MOVE "Å" TO YAZ(J).           ADD 1 TO J.
           MOVE "z" TO YAZ(J).           ADD 1 TO J.
       BIN.
           MOVE "B" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "n" TO YAZ(J).           ADD 1 TO J.
       MILYON.
           MOVE "M" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "l" TO YAZ(J).           ADD 1 TO J.
           MOVE "y" TO YAZ(J).           ADD 1 TO J.
           MOVE "o" TO YAZ(J).           ADD 1 TO J.
           MOVE "n" TO YAZ(J).           ADD 1 TO J.
       MILYAR.
           MOVE "M" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "l" TO YAZ(J).           ADD 1 TO J.
           MOVE "y" TO YAZ(J).           ADD 1 TO J.
           MOVE "a" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" TO YAZ(J).           ADD 1 TO J.
       TRILYON.
           MOVE "T" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "l" TO YAZ(J).           ADD 1 TO J.
           MOVE "y" TO YAZ(J).           ADD 1 TO J.
           MOVE "o" TO YAZ(J).           ADD 1 TO J.
           MOVE "n" TO YAZ(J).           ADD 1 TO J.
       KANTRILYON.
           MOVE "K" TO YAZ(J).           ADD 1 TO J.
           MOVE "a" TO YAZ(J).           ADD 1 TO J.
           MOVE "n" TO YAZ(J).           ADD 1 TO J.
           MOVE "t" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "l" TO YAZ(J).           ADD 1 TO J.
           MOVE "y" TO YAZ(J).           ADD 1 TO J.
           MOVE "o" TO YAZ(J).           ADD 1 TO J.
           MOVE "n" TO YAZ(J).           ADD 1 TO J.
       YAZIM-SON2.
      *    MOVE YAZI TO YAZI2.
      *    DISPLAY YAZI2 LINE 23 POSITION 2. 
      *TAHAKKUK.
           MOVE "T" to YAZ(J).           ADD 1 TO J.
           MOVE "L" TO YAZ (J).          ADD 1 TO J.
           MOVE "." TO YAZ(J).           ADD 1 TO J.
           MOVE "d" TO YAZ(J).           ADD 1 TO J.
           MOVE "i" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" TO YAZ(J).           ADD 1 TO J.
           MOVE "." TO YAZ (J).          ADD 1 TO J.
      *    MOVE "a" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "l" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "z" TO YAZ (J).          ADD 1 TO J.
      *    MOVE "e" TO YAZ (J).          ADD 1 TO J.
      *    MOVE "m" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "e" TO YAZ(J).           ADD 1 TO J.
      *    MOVE " " TO YAZ(J).           ADD 1 TO J.
      *    MOVE "a" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "l" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "ç" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "n" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "a" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "r" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "a" TO YAZ(J).           ADD 1 TO J.
      *    MOVE "k" TO YAZ(J).           ADD 1 TO J.
      *    MOVE " " TO YAZ(J).           ADD 1 TO J.

       DAMGA-RESMI.
      *     COMPUTE SAYI3(K)  = BORC(K) * 6 / 1000 / 1000.
      *     COMPUTE SAYI3(K)  = SAYI3(K) * 1000.
      *     COMPUTE ALACAK(K) = BORC(K) - SAYI3(K).
      *     MOVE SAYIYAT(K) KALACAK
      *     MOVE SAYI3(K) TO DEG3(K) KSAYI3
      *     MOVE 3 TO L.
      *     DISPLAY Z-ALACAK(K) LINE K1 POSITION 22 LOW
      *     DISPLAY DEG3(K) LINE K1 POSITION 24 LOW.
       DOSYA-KONTROL.
           IF HA = "9("
           DISPLAY SPACES LINE 23 ERASE EOS
             "GEL2003.DAT òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI" 
                LINE 22 POSITION 15 REVERSE BLINK
             "KOMUT SATIRINA BAKIM GEL2002.DAT' yaz <ENTER>'a Dokun"
                LINE 23 POSITION 12 REVERSE
             "veya Genel Bakçm iáin C:\SBORDRO>BAKIM1 yaz ENTER a Dokun"
                LINE 24 POSITION 10 REVERSE
            "Äçkmak iáin <ENTER> veya <Ctrl>+<Break> tuülarçnç kullançn"
                LINE 25 POSITION 15 REVERSE BLINK
             ACCEPT CEV LINE 25 POSITION 78      CLOSE FIS    GO SON.
       DOSYA-KONTROL-A.
            IF HA = "9("
            DISPLAY SPACES LINE 23 ERASE EOS
             "AMIR.DAT òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI" 
               LINE 23 POSITION 15 REVERSE BLINK
            "KOMUT SATIRINA Äçkçp 'BAKIM AMIR.DAT' yaz <ENTER>'a Dokun"
               LINE 24 POSITION 12 REVERSE
           "veya Genel Bakçm iáin C:\SBORDRO>BAKIM1 yaz ENTER a Dokun"
              LINE 25 POSITION 12 REVERSE
              ACCEPT CEV LINE 25 POSITION 78    CLOSE AMIR  GO SON.
       KOPYA.
           IF L = 1 MOVE BORC(K) TO BORC(K3)   ADD 1 TO K.
           IF L = 2 MOVE ALACAK(K) TO ALACAK(K3) ADD 1 TO K.
           IF L = 3 MOVE SAYI3(K) TO SAYI3(K3)   ADD 1 TO K.

       SAYFA.
           IF YO = 15 OR 67 AND YAPRAK1 > 0
              MOVE 0 TO YO SAYAC KK1    SUBTRACT 1 FROM YAPRAK1
              MOVE YAPRAK1 TO Z-YAPRAK YAPRAK
              MOVE T-YIL   TO TT-YIL Z-YIL
              PERFORM AC-X THRU AC2
      * UNTIL KK > 18
              MOVE YAPRAK1 TO Z-YAPRAK
              DISPLAY Z-YAPRAK LINE 1 POSITION 11 LOW
                         YIL-B LINE 2 POSITION 11 LOW
                         Z-GUN LINE 1 POSITION 70 LOW
                          Z-AY LINE 1 POSITION 73 LOW
                      Z-YEV-NO LINE 2 POSITION 70 LOW
              COMPUTE K-SIL = 19 - KK
              MOVE 2 TO SAF2         PERFORM SIL K-SIL TIMES.
      
           IF YO = 23 OR 68
              MOVE 0 TO YO SAYAC KK1      ADD 1 TO YAPRAK1
              MOVE YAPRAK1 TO Z-YAPRAK YAPRAK
              MOVE T-YIL TO YIL-B Z-YIL
              PERFORM AC-X THRU AC2
      * 18 TIMES
              DISPLAY Z-YAPRAK LINE 1 POSITION 11 LOW
              DISPLAY YIL-B LINE 2 POSITION 11 LOW
                    Z-GUN LINE 1 POSITION 70 LOW
                     Z-AY LINE 1 POSITION 73 LOW
                 Z-YEV-NO LINE 2 POSITION 70 LOW 
              MOVE 2 TO SAF2
              COMPUTE K-SIL = 19 - KK 
              PERFORM SIL K-SIL TIMES.

       AC-X.
           MOVE 1 TO KK.
           OPEN INPUT FIS.
           MOVE F-CINS2 TO F-CINS
           START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY  GO AC2.

       ACC.
           IF KK > 18 GO AC2.
           READ FIS NEXT AT END  GO AC2.
           IF YAPRAK = YAPRAK1 AND F-CINS = F-CINS2
              NEXT SENTENCE   ELSE      GO AC2.
           MOVE SAYAC   TO Y-SAYAC(KK)
           MOVE YAPRAK  TO Z-YAPRAK 
           MOVE GUN-B   TO Z-GUN  T-GUN 
           MOVE AY-B    TO Z-AY   T-AY
           MOVE YEV-NO  TO Z-YEV-NO
      *    DISPLAY AY-B LINE 5 POSITION 1 REVERSE
      *    DISPLAY GUN-B LINE 5 POSITION 10 REVERSE
      *    ACCEPT YAPRAK1 LINE 6 UPDATE REVERSE
           PERFORM GORUNTU THRU GORUNTUZ.
           GO ACC.
       AC2.
           CLOSE FIS.

      *AC-X.
      *    IF CILT = CILT1 AND YAPRAK = YAPRAK1 AND F-CINS = 1
      *       NEXT SENTENCE   ELSE
      *       GO AC1.
      *    IF T-YIL NOT = YIL-B  GO AC2.
      *    MOVE T-YIL TO YIL-B
      *    IF HA = "35"  CLOSE FIS  GO GUN.
      *    PERFORM DOSYA-KONTROL.
      *    MOVE F-CINS2 TO F-CINS.      ADD 1 TO SAYAC
      *    READ FIS RECORD KEY FIS-KEY INVALID KEY   GO AC2.
      *    MOVE SAYAC          TO Y-SAYAC(KK)
      *    PERFORM GORUNTU THRU GORUNTUZ
      *    IF KK > 18   GO AC2.
      *    GO AC-X.
      *AC2.
      *    CLOSE FIS.
*****************
***************
       SIL. 
           COMPUTE K1 = KK + 4.
      *    ACCEPT K1 LINE 25 POSITION 1 UPDATE REVERSE.
           DISPLAY SPACES SIZE 80 LINE K1 POSITION 1.
           ADD 1 TO KK.

       KONT.      
       GELME.
           GO SONLAMA.
       HATA.
           DISPLAY SPACE LINE 25 ERASE EOS.
           IF HA = "9+" DISPLAY "YAPISAL BOZUKLUK VAR"
                LINE 25 POSITION 10 REVERSE.
           IF HA = "22" DISPLAY "BU BiLGi DAHA ôNCE GiRiLDi"
                LINE 25 POSITION 10 REVERSE. 
           IF HA = "24" DISPLAY "DiSK FULL" LINE 25 POSITION 18 REVERSE.
       HATA-I.
           PERFORM HATA.
           IF HA = "9(" DISPLAY
             "GEL2001.DAT òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI" 
              LINE 22 POSITION 15 REVERSE BLINK
            "KOMUT SATIRINA BAKIM GEL2001.DAT' yaz <ENTER>'a Dokun"
             LINE 23 POSITION 12 REVERSE
             ACCEPT CEV LINE 24 POSITION 75             GO SON.
           IF HA = "23" DISPLAY " KAYIT BULUNAMADI" 
                 LINE 25 POSITION 10 REVERSE.
           DISPLAY "ENTER' A DOKUNUN" LINE 25 POSITION 55 REVERSE.
           ACCEPT CEV LINE 25 POSITION 75.
       HHHH.
           GO ZEMIN.

       RAPOR.
           OPEN INPUT FIS.
           MOVE 0 TO YAPRAK  GUN-B AY-B GELEN CIKAN
           MOVE HESAPNO(K) TO HESAP-KOD HESAP-NO
      *    MOVE CAL-YIL TO YIL-B YIL-A.
           START FIS KEY NOT LESS THAN TARIH-F INVALID KEY
              DISPLAY SPACES LINE 24 ERASE EOS
                "  MAKBUZ KAYDI BULUNAMADI.  "
                    LINE 22 POSITION 25 BLINK REVERSE
              CLOSE FIS    ACCEPT CEV     GO R-BITTI.
       R-OKU.
           READ FIS NEXT AT END   GO R-BITTI.
           IF HESAP-NO NOT = HESAP-KOD GO R-BITTI.
           ADD KBORC1   TO GELEN.     ADD KALACAK TO CIKAN.
           GO R-OKU.
       R-BITTI.
           COMPUTE FARK = GELEN - CIKAN.
           MOVE GELEN TO Z-GELEN.    MOVE CIKAN TO Z-CIKAN.
           MOVE FARK  TO Z-FARK. 
           DISPLAY Z-GELEN LINE 23 POSITION 3 LOW.
           DISPLAY Z-CIKAN LINE 23 POSITION 25 LOW.
           MOVE COLOR-NAME(6) TO BACKGROUND-COLOR.
      *     CONTROL CONTROL-VALUE
           DISPLAY "Bakiye="  LINE 23 POSITION 45 REVERSE 
            CONTROL CONTROL-VALUE
           DISPLAY Z-FARK  LINE 23 POSITION 52 REVERSE 
            CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           CLOSE FIS.
           GO Z1.

       KDV-EKLE.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
             NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO   GO Z1.

           IF ALACAK(K) = 0 NEXT SENTENCE ELSE GO Z1.
           COMPUTE JJ2 = K - 1.
           MOVE 1 TO J1        MOVE 0 TO KDV-MATRAH.
           PERFORM ALT-TOPLAM2 JJ2 TIMES.
           COMPUTE KDV-TUTAR = KDV-MATRAH * KDV1 / 100.
           MOVE 1 TO BORC(K) Z-BORC(K) BORC(K).
           MOVE KDV-TUTAR TO ALACAK(K) Z-ALACAK(K)
           MOVE "KDV     " TO HESAPNO(K) HESAP-KOD HESAP-NO.
           DISPLAY HESAPNO(K) LINE K1 POSITION 1 LOW
           DISPLAY Z-ALACAK(K) LINE K1 POSITION 66 LOW
           GO Z1.
       ALT-TOPLAM2.
           COMPUTE SAYI3(J1) = BORC(J1) * ALACAK(J1).
           ADD SAYI3(J1) TO KDV-MATRAH.
           ADD 1 TO J1.

       KDV-UST.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
           IF ALACAK(K) NOT = 0   NEXT  SENTENCE   ELSE   GO Z1.
           COMPUTE ALACAK(K) ROUNDED = ALACAK(K) * KDV1 / 100 +
                 ALACAK(K).
           MOVE ALACAK(K) TO Z-ALACAK(K)
           DISPLAY Z-ALACAK(K) LINE K1 POSITION 66 LOW
           GO Z1.
       KDV-CIK.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
           IF ALACAK(K) NOT = 0   NEXT  SENTENCE   ELSE   GO Z1.
           COMPUTE ALACAK(K) =  ALACAK(K) - (ALACAK(K) * KDV1 /
               (100 + KDV1)).
           MOVE ALACAK(K) TO Z-ALACAK(K)
           DISPLAY Z-ALACAK(K) LINE K1 POSITION 66 LOW
           GO Z1.

       ALT-TOPLAM4.
           COMPUTE SAYI3(J1) = BORC(J1) * ALACAK(J1).
           ADD SAYI3(J1) TO KDV-MATRAH.
           ADD 1 TO J1.

       KDV-CIKAR.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
           IF ALACAK(K) = 0   NEXT SENTENCE   ELSE   GO Z1.
           COMPUTE JJ2 = K - 1.
           MOVE 1 TO J1        MOVE 0 TO KDV-MATRAH.
           PERFORM ALT-TOPLAM3 JJ2 TIMES.
           COMPUTE KDV-TUTAR = KDV-MATRAH / (100 + KDV1) * KDV1.
           MOVE 1 TO BORC(K) Z-BORC(K) BORC(K).
           MOVE KDV-TUTAR   TO ALACAK(K) Z-ALACAK(K)
           MOVE "KDV     "  TO HESAPNO(K) HESAP-KOD HESAP-NO.
      *    DISPLAY HESAPNO(K)       LINE K1 POSITION 1  LOW
      *    DISPLAY Z-ALACAK(K) LINE K1 POSITION 21 LOW
           MOVE 0 TO YO.
           GO Z1.
       ALT-TOPLAM3.
           COMPUTE SAYI3(J1) = BORC(J1) * ALACAK(J1).
           ADD SAYI3(J1) TO KDV-MATRAH.
           COMPUTE ALACAK(J1) = ALACAK(J1) / (100 + KDV1) * 100.
           MOVE ALACAK(J1) TO Z-ALACAK(J1)
           COMPUTE K1 = J1 + 4.
           DISPLAY Z-ALACAK(J1) LINE K1 POSITION 26 LOW
           ADD 1 TO J1.

       BAK.
           DISPLAY        DEG4A(K) LINE 2  POSITION 11 LOW
                        HESAPNO(K) LINE K1 POSITION 1  LOW
                       HESAPNOA(K) LINE K1 POSITION 17
                         Z-BORC(K) LINE K1 POSITION 51 LOW
                       Z-ALACAK(K) LINE K1 POSITION 66 LOW
                       ACIKLAMA(K) LINE K1 POSITION 22 LOW.
       BASLIKZ.
      *    IF F-CINS2 = 1
      *     MOVE COLOR-NAME(4) TO FOREGROUND-COLOR
           DISPLAY
           " Hesap         ≥Hesap≥                            ≥
      -"     ≥              " LINE 3 POSITION 1 REVERSE CONTROL
              CONTROL-VALUE
           "  Kod          ≥ ARA ≥   Aáçklama                 ≥   Borá
      -"     ≥   Alacak     " LINE 4 POSITION 1 REVERSE CONTROL
              CONTROL-VALUE.
       DEMO.
           DISPLAY "   DEMO PROGRAM         Bilgi Yazçlçm. "
                 LINE 15 POSITION 20 REVERSE BLINK
                 ACCEPT CEV LINE 15 POSITION 60 UPDATE REVERSE BLINK.
           IF (YAPRAK1 > 10 AND CILT1 > 0) GO YAPRAK1.

       CILT1.
           MOVE 0 TO YO.
           DISPLAY " " LINE 24 ERASE EOS
             "                             " LINE 23 POSITION 21 low
             "  Cilt No Giriniz ... " LINE 24 POSITION 30 REVERSE
             "Eski Fiülere ulaümak iáin FiüNo ve Yçl Belirtiniz"
                 LINE 25 POSITION 20 LOW.
      *     ACCEPT CILT1 LINE 1 POSITION 15 UPDATE REVERSE NO BEEP
      *          ON EXCEPTION YO
      *     MOVE CILT1 TO Z-CILT
      *          DISPLAY Z-CILT LINE 1 POSITION 15 LOW
      *        GO CILT.
           IF YO = 27 OR YO = 14 GO SON.
      *     MOVE CILT1 TO Z-CILT .
      *     DISPLAY Z-CILT LINE 1 POSITION 15 LOW.

       SON.
           EXIT PROGRAM.  