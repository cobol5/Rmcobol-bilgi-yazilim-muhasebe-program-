      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.     BOYA-X.
       AUTHOR.         HASAN TURAN.
       DATE-WRITTEN.    1/11/2002.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. PLEXUS-P75.
       OBJECT-COMPUTER. PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
      *    $SET IDXFORMAT"4".
           COPY "SICIL1.CBL".
           SELECT BILGI ASSIGN TO RANDOM "BILGI.DAT"
                  ORGANIZATION INDEXED          ACCESS MODE DYNAMIC
                  RECORD KEY BILGI-NO           FILE STATUS HA.
           COPY "CARI1.CBL".
           COPY "SABIT1.CBL".
           COPY "STOK2.CBL".
           COPY "BASLIK1.CBL".
      *    COPY "MAL-NO1.CBL".
           COPY "HES-NO2.CBL".
           COPY "GARSON1.CBL".
           COPY "CESIT1.CBL".
           COPY "SON1.CBL".
                $SET IDXFORMAT"4".
           COPY "BOYA1.CBL".
           COPY "FISYAZ1.CBL".
           COPY "GIDER1.CBL".
           SELECT ENDLESS ASSIGN TO RANDOM END-SON
                  ORGANIZATION LINE SEQUENTIAL     FILE STATUS HA.
           SELECT DEVIR-AYN ASSIGN TO RANDOM DEVIR-AYN-DAT
                  ORGANIZATION INDEXED       ACCESS MODE DYNAMIC
                  RECORD KEY DEVIR-AYN-NO    FILE STATUS HA.
           SELECT BANK-NO ASSIGN TO RANDOM "BANK-NO.DAT"
                  ORGANIZATION INDEXED      ACCESS MODE DYNAMIC
                  RECORD KEY BANKA-NO
                  ALTERNATE RECORD KEY BANKA-ADI WITH DUPLICATES
                  FILE STATUS HA.
           SELECT PRIN ASSIGN TO PRINT YAZ-DOSYA FILE STATUS HATA-PRINT.
       DATA DIVISION.
       FILE SECTION.
       COPY "FD-SICIL.CBL".
       COPY "FD-GARSON.CBL".
       COPY "FD-BANKNO.CBL".
       COPY "FD-END.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-BOYA.CBL".
       COPY "FDFISYAZ.CBL".
       COPY "FD-GIDER.CBL".
      *COPY "FD-DEMIR.CBL".
       COPY "FD-SON.CBL".
       COPY "FD-STOK2.CBL".
      *COPY "FD-MALNO.CBL".
       COPY "FD-HESNO.CBL".
       COPY "FD-CESIT.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-DV-AYN.CBL".
       COPY "FD-CARI.CBL".
       COPY "FD-SABIT.CBL".
       FD PRIN LABEL RECORD STANDARD DATA RECORD DOKUM.
       1 DOKUM PIC X(160).
       WORKING-STORAGE SECTION.
       77 BASLA-YIL    PIC 9999.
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

       1 BOYA-DAT.
          2              PIC XXXXXX VALUE "BOYAMA".
      *    2 T-YIL3       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".

       1 CARI-DAT.
          2              PIC XXXX VALUE "CARI".
          2 T-YIL4       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".

       1 STOK-DAT.
          2              PIC XXXX VALUE "BOHA".
          2 T-YIL5       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".

       1 FIS-BAK.
         2              PIC XXXX VALUE "GELY".
         2 T-YIL33      PIC 9(4).
         2 PIC X(4)     VALUE ".DAT".
           
       1 DATA-YIL       PIC XXXX.
       1 D-ADI.
         2 DIZ-ADI      PIC X(12)       OCCURS  200 TIMES.

       1 E-GAR.
         2 GARSON-ADI   PIC X(14)       OCCURS  200 TIMES.

       1 ESEC.
         2 HESS-NO      PIC X(12)       OCCURS  100 TIMES.
         2 DIZ-SOY      PIC X(12)       OCCURS  200 TIMES.
         2 DIZ-AD       PIC X(15)       OCCURS  200 TIMES.
         2 DIZ-DOG-YER  PIC X(8)        OCCURS    2 TIMES.
         2 DIZ-DOG-YIL  PIC ZZZZ        OCCURS    2 TIMES.
         2 Z-FIYAT      PIC ZZZZZZ      OCCURS  200 TIMES.
         2 Z-FIYAT2     PIC ZZZZZZ      OCCURS  200 TIMES.
         2 Z-FIYAT3     PIC ZZZZZZ      OCCURS  200 TIMES.

       1 E-TARIH.
      *  2 INDIR-VAR    PIC X                OCCURS 200 TIMES.
         2 KDV-DAH      PIC X                OCCURS 200 TIMES.
         2 KDV-DAH2     PIC X                OCCURS 200 TIMES.
         2 DEG1         PIC X(9)             OCCURS 200 TIMES.
         2 Z-KDVLI      PIC ZZZZ,ZZZ,ZZZZZZ  OCCURS  70 TIMES.
         2 Z-KDVSIZ     PIC ZZZZ,ZZZ,ZZZZZZ  OCCURS  70 TIMES.
         2 Y-SAYAC      PIC 999              OCCURS 200 TIMES.
         2 D-FIYAT      PIC 9(14)            OCCURS  70 TIMES.
         2 D-FIYAT2     PIC 9(14)            OCCURS  70 TIMES.
         2 D-FIYAT3     PIC 9(14)            OCCURS  70 TIMES.
         2 D-FIYAT4     PIC 9(14)            OCCURS  70 TIMES.
         2 MIKTAR       PIC 999999V9         OCCURS 200 TIMES.
         2 Z-OKS        PIC ZZZZZ,ZZZ        OCCURS  60 TIMES.
      *  2 KDV-ORAN1    PIC 99V9             OCCURS  60 TIMES.
      *  2 KDV-ORAN3    PIC 99V9             OCCURS  60 TIMES.
      *  2 ZKDV-ORAN3   PIC ZZ.Z             OCCURS  60 TIMES.
         2 ZK-KDVLI     PIC ZZZZ,ZZZ,ZZZZZZ  OCCURS  60 TIMES.
         2 D-O-GUN      PIC 99               OCCURS 200 TIMES.
         2 D-O-YIL      PIC 9999             OCCURS 200 TIMES.
         2 D-O-AY       PIC 99               OCCURS 200 TIMES.

       1 ASAYI.
         2 GARSON-KOD1  PIC X(10)       OCCURS  70  TIMES.
         2 KDVLI1         PIC 9(15)      OCCURS 70  TIMES.
         2 ACIKLAMA       PIC X(20)      OCCURS 70  TIMES.
         2 K-KDVLI        PIC 9(14)      OCCURS 70  TIMES.
         2 KDVLI          PIC 9(14)      OCCURS 70  TIMES.
         2 KDVSIZ         PIC 9(14)      OCCURS 70  TIMES.
         2 HESAPNO        PIC X(10)      OCCURS 200 TIMES.
         2 HESAPNOA       PIC X(10)      OCCURS 200 TIMES.
         2 SAYI3          PIC 9(3)       OCCURS 2   TIMES.
         2 Z-O-GUN        PIC ZZ         OCCURS 200 TIMES.
         2 Z-O-AY         PIC ZZ         OCCURS 200 TIMES.
         2 Z-O-YIL        PIC ZZZZ       OCCURS 200 TIMES.
         2 Z-MIKTAR     PIC ZZZZZZ.Z         OCCURS 200 TIMES.
         2 OKS          PIC 9(9)             OCCURS  60 TIMES.

       1 ASAYI2.
         2 SAYI1          PIC X(12)      OCCURS 1200 TIMES.
         2 SAYI2          PIC 9(12)      OCCURS 1200 TIMES.

       1 S-SIRA.
         2 S-SIRA1        PIC 9(5).
         2 S-SIRA2        PIC 9(8).
       77 S-SIRA3        PIC 9(5).
       77 SIFRE2         PIC XX.
       77 S-SIRA-NO1     PIC X(13).
       77 Y-CARI-NO1     PIC 99999.
       77 KISI1          PIC 999.
       77 VAR            PIC 9.
       77 PESIN          PIC X.

       1 C-ACIKLA.
         2 C-ACIKLA1     PIC X(11).
         2 C-ACIKLA2     PIC X(12).

       77 SSS             PIC 9.
       77 KOL3            PIC 99.
       77 MASA-NO1        PIC 999.
       77 Z-MASA-NO       PIC ZZZ.
       77 K2              PIC 999.
       77 KJ              PIC 999.
       77 M               PIC 999.
       77 BB              PIC 99.
       77 SATIR-SAYISI    PIC 99999.
       77 SATIR-SAY1      PIC 99999.
       77 SATIR-SAY-1      PIC 99999.
       77 NUSHA           PIC 99.
       77 LALE            PIC 9.
       77 H-FIYAT1        PIC 9(16).
       77 H-FIYAT2        PIC 9(16).
       77 H-FIYAT3        PIC 9(16).
       77 FAT             PIC X.
       77 GARSON-NO1      PIC X(12).
       77 HES-KOD-ANA2    PIC X(4).
       77 SON-SAYAC       PIC 999.
       77 CIZ11           PIC X(134) VALUE ALL "ƒ".
       77 ZZ-KDVLI        PIC ZZZZZZZZZ,ZZZZZZ.
       77 ZZ-KDVSIZ       PIC ZZZZZZZZZ,ZZZZZZ.
       77 ZZ-OKS   PIC ZZZZZZ,ZZZZZZ.
       77 T-OKS    PIC 9(15).
       77 Z-NAKLI-TUTAR   PIC ZZZZZ,ZZZ,ZZZ.
       77 NAKLI-TUTAR1    PIC 9(14).
       77 T-TUTAR         PIC 9(14).
       77 KDVLI5          PIC 9(16).
       77 KDVSIZ5         PIC 9(18).
       77 T-KDVLI         PIC 9(14).
       77 T-KDVSIZ        PIC 9(18).
       77 TKDVSIZ         PIC 9(14).
       77 TKDVLI1         PIC 9(14).

       77 KDV-ORAN2       PIC 99V9.
       77 Z-KDV-ORAN2     PIC ZZ.Z.
       77 KDV-MATRAH      PIC 9(14).
       77 KDV-TUTAR       PIC 9(14).
       77 T-AY2           PIC 9(2).
       77 SATIR-SAY       PIC 9(5).
       77 ALINAN          PIC 9(8)V99.
       77 T-ALINAN        PIC 9(15).
       77 T-MALIYET       PIC 9(15).
       77 ISLEM-KOD5      PIC X.
       77 T-MIKTAR        PIC S9(13).
       77 GELEN           PIC 9(14).
      *77 CIKAN           PIC 9(14).
       77 Z-GELEN         PIC ZZZZZZZ,ZZZ,ZZZ,ZZZ.
       77 Z-CIKAN         PIC ZZZZZZZ,ZZZ,ZZZ,ZZZ.
       77 Z-FARK          PIC ZZZZZZ.ZZ.
       77 EKSIK-TUT       PIC 9(13).
       77 YER-NO1         PIC 9999.
       77 AMB             PIC 9999.
       77 J                PIC 99999.
       77 JJ               PIC 99999.
       77 JJ2              PIC 99999.
       77 JJJ              PIC 99999.
       77 J1               PIC 9999.
       77 JS               PIC 9999.
       77 GEL              PIC 9999.
       77 SAF              PIC 9999.
       77 SAF2             PIC 9999.
       77 YOK              PIC 9.
       77 MM               PIC 9999.
       77 B                PIC 9999.
       77 B1             PIC 9999.
       77 S              PIC 99999.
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
       77 SON5           PIC 999.
       77 SONZ           PIC 999.
       77 SONA           PIC 999.
       77 SON-1          PIC 999.
       77 DON            PIC 999.
       77 DON-1          PIC 999.
       77 SONN           PIC 9999.
       77 D              PIC 999.
       1 E-SATIR.
         2 Z-GUN1           PIC ZZ.
         2 PIC X            VALUE ".".
         2 Z-AY1            PIC ZZ.
         2 PIC X            VALUE ".".
         2 Z-YIL3           PIC ZZZZ.
         2 E-ISLEM          PIC BX(15).
         2 E-ACIKLA         PIC BX(12).
         2 Z-YAPRAK1        PIC ZZZZ.
         2 Z-KKDVLI1        PIC ZZZZZZ.
      *  2 Z-ALACAK         PIC ZZZZZ,ZZZ,ZZZ.
      *  2 Z-BAKIYE1        PIC ZZZZZZ,ZZZ,ZZZ.
      *   2 BAKIYE-TUR       PIC BX.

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
       77 SIL5           PIC ZZ.
       77 I              PIC 999.
       77 K              PIC 999.
       77 K-SIL          PIC 999.
       77 KKK            PIC 999.
       77 KK3            PIC 999.
       77 KK             PIC 999.
       77 KK1            PIC 999.
       77 K3             PIC 999.
       77 E-RED-NO1      PIC 999.
       77 NOKTA          PIC X VALUE ".".
       77 HATA-PRINT     PIC XX.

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

       1 NAKIT-SATIR27.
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
       1  BOS            PIC X VALUE " ".
       1 STOK-SAYAC.
          2 T-AY3          PIC 9(2).
          2 T-GUN3         PIC 9(2).
          2 T-SAAT        PIC 9(2).
          2 T-DAK         PIC 9(2).

       77 DATE-1         PIC X(6).

       1 TARIH1 REDEFINES DATE-1.
          2 T1-YIL        PIC 9(2).
          2 T-AY          PIC 9(2).
          2 T-GUN         PIC 9(2).

       77 TIME-1         PIC X(6).
       1 ZAMAN1 REDEFINES TIME-1.
          2 SAAT1         PIC 9(2).
          2 DAKIKA1       PIC 9(2).
          2 SANIYE        PIC 9(2).

       1 T-YIL1.
          2 TX-YIL1      PIC 9(2).
          2 TX-YIL2      PIC 9(2).

       77 T-AY1        PIC 9(2).
       77 T-GUN1       PIC 9(2).
       77 TT-YIL       PIC 9(4).
       77 T-YIL        PIC 9(4).
       77 T-YIL2       PIC 9(4).
       77 AY1          PIC 9(2).
       77 GUN1         PIC 9(2).
       77 SAT          PIC 999.
       77 CEV          PIC X   VALUE "±".
       77 L            PIC 99.
       77 LL           PIC 999.
       77 L1           PIC 99.
       77 K1           PIC 99.
       77 G1           PIC 99.
       77 G            PIC 99.
       77 G2           PIC 999.
       77 YO           PIC 99.
       77 HA           PIC XX.
       77 CILT1        PIC 999.
       77 YAPRAK1      PIC 9(6).
       77 SIF          PIC XXXX.
       77 TEMIZ        PIC X(13).
       77 SAY          PIC 99.
      *77 KON-SAYI3    PIC 9(13).
       77 GEN-TOPLAM   PIC 9(13).
       77 AL           PIC X.
       77 CIZ          PIC X(80) VALUE ALL "ƒ".

       1 BAS1.
         2 PIC X(4)    VALUE  "".
         2 Z-YAPRAK    PIC Z(6).

       1 BAS2.
         2 PIC X(6)    VALUE  " ".
         2 Z-SICIL-ADI PIC X(12).
         2 Z-SICIL-SOY PIC X(14).

       1 BAS3.
         2 PIC X(6)    VALUE  " ".
         2 Z-ADRES     PIC X(20).

       1 BAS4.
         2 PIC X(6)    VALUE  " ".
         2 Z-ADRES2    PIC X(55).
         2 Z-SISTEM.
           3 PIC X(37)  VALUE "          ".
      *    3 PIC X      VALUE "".
           3 Z-GUN      PIC  Z(2).
           3 PIC X      VALUE "/".
           3 Z-AY       PIC  Z(2).
           3 PIC X      VALUE "/".
           3 Z-YIL      PIC  Z(4).

       1 Z-TARIH.
         2 PIC X(63)   VALUE ALL " ".
         2 PIC X(15)   VALUE "               ".
         2 PIC X(5)    VALUE ALL " ".

       1 CIZ1.
         2 PIC X(100)   VALUE ALL " ".
         2 PIC X(18)   VALUE ALL "*".

       1 BAS5.
      *   2 PIC X       VALUE "".
         2 PIC XXx     VALUE " ".
         2 PIC X(6)   VALUE ALL " ".
         2 Z-VER-DAI   PIC X(46).

       1 BAS51.
         2 PIC X       VALUE "".
         2 PIC X(24)   VALUE " FATURA ".
         2 PIC XXx     VALUE " ".
         2 Z-BASLIK1   PIC X(42).
         2 Z-YEV-NO    PIC  X(7).

       1 ZAS.
         3 Z-HES-KOD-ALT   PIC X(4).                                  
         3 Z-HES-KOD-ALT1   PIC X(3).                                 
         3 Z-HES-KOD-ALT2   PIC X(4).                                 

       1 SATIR.
         2 PIC X(5)        VALUE " ".
         2 Z-HESAP-KOD-H   PIC X(3).                                   
         2 PIC X           VALUE " ".
         2 Z-HESAP-ADI     PIC X(33).
         2 Z-ACIKLA        PIC X(25)B.
         2 Z-ADET          PIC ZZZZZ.ZZ.
         2 Z-KDVLI2        PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.
         2 ZT-KDVLI        PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.

       1 TOP-SATIR.
         2 PIC X(97)      VALUE " ".
         2 Z-TOP-MIKTAR   PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.

       1 KDV-SATIR.
         2 PIC X(97)      VALUE " ".
         2 Z-OKS4  PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.

       1 GENEL-SATIR.
         2 PIC X(97)      VALUE " ".
         2 Z-GENEL-TOPLAM PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.

       1 YAZI.
         2 YAZ            PIC X OCCURS 120 TIMES.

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
********************
       1 ABAS1.
         2 PIC X(4)     VALUE  "".
         2 AZ-YAPRAK    PIC Z(6).
         2 PIC X(16)    VALUE  " ".
         2 AZ-MASA      PIC Z(3).
       1 ABAS2.
         2 PIC X(6)      VALUE  " ".
         2 AZ-SICIL-ADI  PIC X(12).
         2 AZ-SICIL-SOY  PIC X(14).
       1 ABAS3.
         2 PIC X(6)      VALUE  " ".
         2 AZ-ADRES      PIC X(40).
       1 ABAS4.
         2 PIC X(36)      VALUE  " ".
         2 AZ-ADRES2     PIC X(15).
         2 AZ-SISTEM.
           3 PIC X(3)    VALUE " ".
           3 AZ-GUN      PIC  Z(2).
           3 PIC X       VALUE ".".
           3 AZ-AY       PIC  Z(2).
           3 PIC X       VALUE ".".
           3 AZ-YIL      PIC  Z(4).

       1 ASATIR.
         2 PIC X(2)         VALUE " ".
         2 ZZ-HESAP-KOD-H   PIC X(3).
         2 PIC X            VALUE " ".
         2 ZZ-HESAP-ADI     PIC X(30).
      *  2 ZZ-ACIKLA        PIC X(25)B.
         2 ZZ-ADET          PIC ZZZZ.Z.
      *  2 ZZ-KDVLI2        PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.
      *  2 ZZT-KDVLI        PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.
*******************
       1 HBAS1.
         2 PIC X(4)     VALUE  "".
         2 PIC X(13)    VALUE  " ".
         2 HZ-YAPRAK    PIC Z(6).
         2 PIC X(10)    VALUE  " ".
         2 HZ-MASA      PIC Z(6).
         2 PIC X(13)    VALUE  " ".
         2 HZ-KISI      PIC Z(3).
         2 PIC X(10)    VALUE  " ".
         2 HZ-GARSON    PIC X(16).

       1 HBAS4.
         2 PIC X        VALUE  "".
         2 PIC X(56)     VALUE " ".
         2 HZ-ADRES2     PIC X(15).
         2 HZ-SISTEM.
           3 PIC X(3)    VALUE " ".
      *    3 PIC X       VALUE "".
           3 HZ-GUN      PIC  Z(2).
           3 PIC X       VALUE "/".
           3 HZ-AY       PIC  Z(2).
           3 PIC X       VALUE "/".
           3 HZ-YIL      PIC  Z(4).
       1 HBAS5.
         2 PIC X(68)      VALUE  " ".
         2 H-SAAT.
           3 PIC X(3)    VALUE " ".
           3 HZ-SAAT     PIC  99.
           3 PIC X       VALUE ":".
           3 HZ-DAKIKA   PIC  99.
         2 H-SAAT2.
           3 PIC X(3)    VALUE " - ".
           3 HZ-SAAT2    PIC  99.
           3 PIC X       VALUE ":".
           3 HZ-DAKIKA2  PIC  99.

       1 HSATIR.
         2 PIC X(2)         VALUE " ".
         2 HZ-HESAP-KOD-H   PIC X(3).
         2 PIC X            VALUE " ".
         2 HZ-HESAP-ADI     PIC X(32).
      *  2 HZ-ACIKLA        PIC X(25)B.
         2 HZ-ADET          PIC ZZZZZ.Z.
         2 HZ-KDVLI2        PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.
         2 HZT-KDVLI        PIC ZZZZZZ,zZZ,ZZZ,ZZZZZZ.
       1 HGENEL-SATIR.
         2 PIC X(68)      VALUE " ".
         2 HZ-GENEL-TOPLAM PIC ZZZZ,zZZ,ZZZ,ZZZZZZ.
*******************

       COPY "RENK.CBL".
       77 EXPANDED-STATUS  PIC X(4).
       77 EX               PIC X(11) VALUE "BAKIM1.EXE".
       77 LG-CILT          PIC 99.
       77 BAS-SATIR        PIC 999.
       77 BAS-SATIR1       PIC 999.
       77 LG-YAPRAK        PIC 999.
       77 F-CINS2          PIC 99.
       77 FF-CINS          PIC 99.
      *LINKAGE SECTION.
       77 DEMO             PIC 99.
       PROCEDURE DIVISION .
       DECLARATIVES.
       YO1 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON BOYA SICIL  PRIN SON 
             ENDLESS AMIR GIDER BANK-NO HES-NO YER BILGI DEVIR-AYN CARI
             STOK.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           ACCEPT DATE-1 FROM DATE.     ACCEPT TIME-1 FROM TIME.
      *    MOVE SAAT1 TO HZ-SAAT     MOVE DAKIKA1 TO HZ-DAKIKA
      *    ACCEPT TIME-1 LINE 2  POSITION 1 UPDATE REVERSE
           MOVE 20 TO TX-YIL1.     MOVE T1-YIL TO TX-YIL2.
           MOVE T-YIL1 TO Z-YIL T-YIL2  T-YIL4 T-YIL5 AZ-YIL
                HZ-YIL T-YIL
           MOVE T-GUN  TO Z-GUN GUN-B  AZ-GUN HZ-GUN.
           MOVE T-AY   TO T-AY2 AY-B   Z-AY   AZ-AY HZ-AY.
           MOVE 1 TO K L YAPRAK1
           INITIALIZE ASAYI ESEC  E-TARIH FAT K3 SAF SAF2.
           MOVE 3 TO BAS-SATIR.    COMPUTE BAS-SATIR1 =  BAS-SATIR + 1.
           MOVE 21 TO SATIR-SAYISI COMPUTE SATIR-SAY1 = SATIR-SAYISI + 1
           COMPUTE SATIR-SAY-1 = SATIR-SAYISI - 1
           MOVE 0 TO S.

           OPEN INPUT BASLIK.
           MOVE 1 TO BAS-KEY.
           READ BASLIK RECORD KEY BAS-KEY INVALID KEY GO RENK-1.
       AA.
           MOVE BASLIK1 TO Z-BASLIK1.
       RENK-1.
           CLOSE BASLIK.

       AMIR-YAZ.
           OPEN INPUT AMIR.
           PERFORM DOSYA-KONTROL-A.       MOVE 1 TO AMIR-KEY.
           READ AMIR RECORD KEY AMIR-KEY.
           CLOSE AMIR.
           
           OPEN INPUT ENDLESS.      MOVE 1 TO KEY1.
           IF DEMO = 1  DISPLAY "   DEMO PROGRAM.       Bilgi Yazçlçm. "
              LINE 15 POSITION 20 REVERSE BLINK
                 ACCEPT CEV LINE 25 POSITION 55
                 MOVE 1 TO DEMO    CLOSE ENDLESS    go GIT.
           MOVE 0 TO DEMO.
           READ ENDLESS NEXT AT END  GO AA2.
       AA2.
           CLOSE ENDLESS.

       GIT.
           OPEN INPUT BILGI.
           IF HA = "35"  GO KKK2.
       BIL-OKU.
           READ BILGI NEXT AT END  GO KKK1.  
           GO BIL-OKU.
       KKK1.
           MOVE CAL-YIL TO T-YIL  T-YIL4 T-YIL5  SON-YIL
           MOVE CAL-AY  TO AY-B.
       KKK2.
           CLOSE BILGI.

           OPEN INPUT CARI.
           IF HA = "35" CLOSE CARI OPEN OUTPUT CARI
                        CLOSE CARI OPEN I-O    CARI.
           CLOSE CARI.

           OPEN INPUT STOK.
           IF HA = "35" CLOSE STOK OPEN OUTPUT STOK
                        CLOSE STOK OPEN I-O    STOK.
           CLOSE STOK.

           OPEN INPUT SON.
           IF HA = "35"  CLOSE SON   OPEN OUTPUT SON
                         CLOSE SON   OPEN I-O    SON.
           CLOSE SON.

       ZEMIN.
           IF NUSHA = 0    MOVE 1 TO NUSHA.
      *    IF GENEL-CALIS = "E"    MOVE CAL-YIL TO T-YIL.
           MOVE SPACES  TO CONTROL-VALUE.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
      *----------------------------------------------------------------
           DISPLAY " " LINE 1 ERASE LOW CONTROL CONTROL-VALUE
            "MÅüteriKod:                   ûifre: "
              LINE 1 POSITION 1 low CONTROL CONTROL-VALUE
            "      Adç :                  Soyad:"
              LINE 2 POSITION 1 low CONTROL CONTROL-VALUE
      *     "iülemi Yapan :                                 Uzman Kod :"
      **          LINE 3 POSITION 1 low CONTROL CONTROL-VALUE
      *     "         Not : " LINE 4 POSITION 1 low CONTROL
      *       CONTROL-VALUE
               T-YIL LINE 1 POSITION 77 REVERSE
           MOVE SAAT  TO HZ-SAAT   MOVE DAKIKA TO HZ-DAKIKA 
           DISPLAY HZ-SAAT  LINE 1 POSITION 68 LOW
                   ":"      LINE 1 POSITION 70 LOW
                  HZ-DAKIKA LINE 1 POSITION 71 LOW
           PERFORM BASLIKZ.
       GEL-FIS.
           MOVE 0 TO YO.
           IF SINIR-AY NOT = 0  AND  T-AY2 > SINIR-AY
             AND  SINIR-YIL NOT = 0  AND   SINIR-YIL < T-YIL
            DISPLAY
              " BOYAMA Sçnçr uyumu yok. Programcçnçza Baüvurunuz. H.T. "
                  LINE 15 POSITION 10 REVERSE BLINK
                 ACCEPT CEV LINE 25 POSITION 55     GO SON.

           OPEN INPUT BOYA.
           IF HA = "39"   DISPLAY HA LINE 15 POSITION 2 REVERSE BLINK
            " Fòû DOSYASI YAPISI DE¶òûTòRòLDò. FòûLERò YENòDEN GòRòNòZ.
      -" <ENTER> Devam  " LINE 15 POSITION 5 REVERSE BLINK    CLOSE BOYA
              ACCEPT HA LINE 25 POSITION 55 UPDATE REVERSE
              OPEN OUTPUT BOYA    CLOSE BOYA     GO YAPRAK1.
           IF HA = "00" OR = "35"     NEXT SENTENCE     ELSE
              DISPLAY HA LINE 15 POSITION 2 REVERSE BLINK
            "hatasç.  BOYAMA.DAT  DOSYASINDA HATA VARR. Dosyayç sil.(FI
      -"S2003.IDX  de.)" LINE 15 POSITION 5 REVERSE BLINK  CLOSE BOYA
              ACCEPT HA LINE 25 POSITION 55 UPDATE REVERSE    GO SON.
           IF HA = "35" CLOSE BOYA OPEN OUTPUT BOYA
                      CLOSE BOYA OPEN I-O    BOYA CLOSE BOYA  GO YAPRAK.
           CLOSE BOYA.

           MOVE 1 TO  L BSAYAC SAT.           MOVE T-YIL TO YIL-B.
       MUSTE-OKU.
           OPEN INPUT SICIL.  MOVE 0 TO J
           IF HA = "35"   DISPLAY SPACES LINE 24 ERASE EOS
            "MöûTERò BòLGòSò HENöZ YOK ! BòLGò GòRòûò YAPINIZ"
                  LINE 24 POSITION 20 REVERSE  CLOSE SICIL  GO YAPRAK.
       S-OKU2.
           READ SICIL NEXT AT END  MOVE 1 TO J  CLOSE SICIL  GO YAPRAK.
           IF S-SIRA-NO = SPACES GO S-OKU2.
           ADD 1 TO J.
           MOVE S-SIRA-NO TO SAYI1(J).
           MOVE O-SIRA    TO SAYI2(J).
      *     ACCEPT SAYI1(J) LINE 4 POSITION 1 UPDATE NO BEEP REVERSE.
           GO S-OKU2.
       YAPRAK.
           CLOSE SICIL.
           IF S-SIRA-NO1 > 3 AND DEMO = 1
              DISPLAY " DEMO PROGRAM     Bilgi Yazçlçm.   "
                  LINE 4 POSITION 25 REVERSE      GO YAPRAK1.
           INITIALIZE FAT  S-AD.
       YAPRAKA.
           IF YO = 27 OR 52  GO SON.
           IF YO = 53 OR 4   MOVE 0 TO YO   GO AC.
      *    IF YO = 1  OR 21  GO TABLO-TOPLAM.
      *    IF YO = 2   MOVE 2 TO SWW   GO TABLO-TOPLAM.
      *    IF YO = 7   MOVE 7 TO SWW   GO TABLO-TOPLAM.
      *    IF YO = 5   MOVE 0 TO YO    GO YED-FIS.
      *    IF YO = 8   MOVE 8 TO SWW   MOVE 0 TO YO
      *                PERFORM MUS-RAPOR THRU BIT.
      *    IF YO = 6   MOVE "F" TO FAT  MOVE 6 TO SWW  MOVE 0 TO YO
      *       GO YAZICI.
      *    IF YO = 10 OR 8 OR 9  MOVE 0 TO YO    GO SIRA-NO.
           DISPLAY "   " LINE 1 POSITION 23 LOW
           INITIALIZE Z-MASA-NO AZ-MASA  HZ-MASA HZ-KISI HZ-GARSON.
      *    IF YO = 67 OR 68   PERFORM SAYFA.
       YAPRAK1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           INITIALIZE  MASA-NO1 KISI1
           DISPLAY " " LINE 25 ERASE EOs.
           ACCEPT SIFRE2  LINE 1 POSITION 39 UPDATE OFF REVERSE NO BEEP
              CONTROL CONTROL-VALUE PROMPT ON EXCEPTION YO
              MOVE YAPRAK1 TO Z-YAPRAK AZ-YAPRAK HZ-YAPRAK GO YAPRAKA.
       AC.
           MOVE 0 TO Z-MASA-NO AZ-MASA HZ-MASA
           IF SIFRE2 = "B2" NEXT SENTENCE ELSE GO YAPRAK1.
           DISPLAY "MÅüteriKod:                             "
              LINE 1 POSITION 1 low CONTROL CONTROL-VALUE
      *    MOVE YAPRAK1 TO Z-YAPRAK YAPRAK AZ-YAPRAK  HZ-YAPRAK.
      *    DISPLAY Z-YAPRAK LINE 1 POSITION 15 REVERSE
      *            CONTROL CONTROL-VALUE
           IF S-SIRA-NO1 > 3 AND DEMO = 1
              DISPLAY "  DEMO PROGRAM     Bilgi Yazçlçm. "
                 LINE 4 POSITION 25 REVERSE      GO YAPRAK1.
           INITIALIZE  E-TARIH ISLEM-KOD BSAYAC E-GAR
           MOVE T-YIL TO Z-YIL YIL-B  T-YIL4 T-YIL5  HZ-YIL AZ-YIL.
           MOVE 0 TO VAR KDVLI5  ZZ-KDVLI.

           MOVE KDVLI5 TO ZZ-KDVLI
      *    DISPLAY ZZ-KDVLI  LINE 24 POSITION 48 REVERSE
           MOVE YAPRAK1 TO Z-YAPRAK HZ-YAPRAK AZ-YAPRAK  MOVE 0 TO MM.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    DISPLAY AZ-MASA LINE 1 POSITION 21 LOW 
      *           CONTROL CONTROL-VALUE
      *            HZ-KISI LINE 1 POSITION 33 LOW 
      *           CONTROL CONTROL-VALUE
      **           HZ-GARSON LINE 1 POSITION 46 LOW
      *           CONTROL CONTROL-VALUE
           PERFORM BASLIKZ.
           IF VAR = 1   PERFORM SICIL-OKUX  GO SONLAMA.
       YIL.
      *    DISPLAY Z-YAPRAK LINE 1 POSITION 5 REVERSE
      *           CONTROL CONTROL-VALUE
           IF YO = 27 OR 52 OR 3  MOVE 0 TO YO  GO YAPRAK1.
           IF YO = 53 OR 22 OR 4  MOVE 0 TO YO  GO KISI1.
           IF YO = 26 GO YAPRAK1.
           IF YO = 1  OR 21   GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW   GO TABLO-TOPLAM.
           IF YO = 8  MOVE 8 TO SWW   MOVE 0 TO YO
              PERFORM MUS-RAPOR THRU BIT.
           IF YO = 5  MOVE 0 TO YO     GO YED-FIS.
           IF YO = 7  MOVE 7 TO SWW    GO TABLO-TOPLAM.
      *    IF YO = 6  MOVE "F" TO FAT  MOVE 6 TO SWW  MOVE 0 TO YO 
      *       GO YAZICI.
           IF YO = 67 OR 68   PERFORM SAYFA.
       YIL1.
           IF YAPRAK1 > 3  AND  DEMO = 1
              DISPLAY " DEMO PROGRAM   Bilgi Yazçlçm.  0312 230 23 32"
                  LINE 4 POSITION 25 REVERSE   GO YAPRAK1.
           IF YAPRAK1 = 0    GO YAPRAK1.
           MOVE 0 TO YO.
           DISPLAY " " LINE 25 ERASE EOS
      *      "     Yçl Giriniz ....     " LINE 24 POSITION 35 REVERSE
            "F2_ òülemiYaz,  <PageUp>ôncekiMÅüteri " 
               LINE 25 POSITION 1 LOW
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
 
      *    IF VAR = 0 DISPLAY "                    " LINE 1 POSITION 54
      *      CONTROL CONTROL-VALUE.
      *    ACCEPT MASA-NO1 LINE 1 POSITION 21 NO BEEP UPDATE REVERSE
      *    ACCEPT T-YIL   LINE 2 POSITION 11 NO BEEP UPDATE REVERSE
      *       CONTROL CONTROL-VALUE   CONVERT ON EXCEPTION YO
      *       MOVE MASA-NO1 TO Z-MASA-NO AZ-MASA  HZ-MASA  MASA-NO
      *        DISPLAY Z-MASA-NO LINE 1 POSITION 21 LOW 
      *      GO YIL.
      *    MOVE MASA-NO1 TO Z-MASA-NO AZ-MASA  HZ-MASA MASA-NO.
      *    DISPLAY Z-MASA-NO LINE 1 POSITION 21 LOW.
       GUN.
           IF DEMO = 1 PERFORM DEMO.
           IF YO = 27  GO YAPRAK1.
           IF YO = 52  OR 3 OR 17   MOVE 0 TO YO  GO YAPRAK1.
           IF YO = 1   OR 21           GO TABLO-TOPLAM.
           IF YO = 2   MOVE 2 TO SWW  GO TABLO-TOPLAM.
           IF YO = 5   MOVE 0 TO YO   GO YED-FIS.
      *    IF YO = 6   MOVE "F" TO FAT   MOVE 6 TO SWW  MOVE 0 TO YO
      *       GO YAZICI.
           IF YO = 8    MOVE 8 TO SWW  MOVE 0 TO YO
              PERFORM MUS-RAPOR THRU BIT.
           IF YO = 7   MOVE 7 TO SWW      GO TABLO-TOPLAM.
           IF YO = 53 OR 4  MOVE 0 TO YO  GO TARIH1.
           IF YO = 26  GO YAPRAK1.
       GUN1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOs
           IF MM = 0   DISPLAY
            "F1_Kayçt,F2_òülemiYaz,F5_Yedekle "
               LINE 25 POSITION 1 REVERSE
                ELSE     DISPLAY " " LINE 25 ERASE EOS.
      *    ACCEPT T-GUN LINE 1 POSITION 35  UPDATE NO BEEP REVERSE
      *        CONTROL CONTROL-VALUE  ON EXCEPTION YO
      *        MOVE 1 TO K   MOVE T-GUN TO Z-GUN   GO GUN.
       TARIH.
           MOVE T-GUN TO Z-GUN GUN-B AZ-GUN HZ-GUN .
      *     DISPLAY Z-GUN LINE 2 POSITION 9 LOW.
           IF YAPRAK1 > 2 AND DEMO = 1   PERFORM DEMO.
           IF YO = 27 OR 52 OR 17 OR 3   MOVE 0 TO YO   GO GUN1.
           IF YO = 1  OR 21  GO TABLO-TOPLAM.
           IF YO = 2   MOVE 2 TO SWW   GO TABLO-TOPLAM.
           IF YO = 5   MOVE 0 TO YO    GO YED-FIS.
      *    IF YO = 6   MOVE "F" TO FAT   MOVE 6 TO SWW  MOVE 0 TO YO
      *       GO YAZICI.
           IF YO = 8    MOVE 8 TO SWW  MOVE 0 TO YO
               PERFORM MUS-RAPOR THRU BIT.
           IF YO = 26  GO YAPRAK1.
           IF YO = 53  OR 22 OR 4    MOVE 0 TO YO   GO S-KOD.
       TARIH1.
           IF YAPRAK1 > 2 AND DEMO = 1   PERFORM DEMO.
           MOVE T-GUN TO Z-GUN.
           IF T-GUN < 1 OR T-GUN > 31   OR  T-GUN = 0  GO GUN1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    DISPLAY " "  LINE 24 ERASE EOS
      *     "    Ay Giriniz ....  " LINE 24 POSITION 30 REVERSE
      *       CONTROL CONTROL-VALUE.
           IF MM = 0   DISPLAY
            "F1_Kayçt, F2_òülemiYaz
      -"                   "  LINE 25 POSITION 1 REVERSE
                  ELSE     DISPLAY " " LINE 25 ERASE EOS.
      *    ACCEPT T-AY LINE 1 POSITION 38 UPDATE NO BEEP REVERSE
      *           CONTROL CONTROL-VALUE   ON EXCEPTION YO
      *           MOVE T-AY TO AY-B Z-AY AZ-AY  GO TARIH.
      *    MOVE T-AY TO AY-B Z-AY AZ-AY HZ-AY.
       KISI.
           IF YO = 27 OR 52 OR 3  MOVE 0 TO YO  GO YIL1.
           IF YO = 53 OR 22 OR 4  MOVE 0 TO YO  GO S-KOD.
           IF YO = 26  GO YAPRAK1.
           IF YO = 1  OR 21   GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW   GO TABLO-TOPLAM.
           IF YO = 5  MOVE 0 TO YO    GO YED-FIS.
           IF YO = 7  MOVE 7 TO SWW   GO TABLO-TOPLAM.
      *    IF YO = 6  MOVE "F" TO FAT  MOVE 6 TO SWW  MOVE 0 TO YO 
      *       GO YAZICI.
      *    IF YO = 67 OR 68   PERFORM SAYFA.
       KISI1.
           MOVE 0 TO YO.
           DISPLAY " " LINE 25 ERASE EOS
            "F2_ òülemiYaz
      -"                 " LINE 25 POSITION 2 LOW
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.

      *    ACCEPT KISI1 LINE 1 POSITION 33 NO BEEP UPDATE REVERSE
      *       CONTROL CONTROL-VALUE CONVERT ON EXCEPTION YO
      *       MOVE KISI1 TO HZ-KISI KISI
      *       DISPLAY HZ-KISI LINE 1 POSITION 33 LOW   GO KISI.
      *    MOVE KISI1 TO HZ-KISI KISI.
       S-KOD.
       S-KOD2.
           IF YO = 68   ADD 1 TO S   PERFORM SAYFA
             DISPLAY " " LINE BAS-SATIR1 ERASE EOS
               PERFORM  ACIN THRU ACIL2.
      *      ACCEPT S LINE 11 POSITION 1 UPDATE NO BEEP REVERSE.
      *         MOVE SAYI1(S) TO S-SIRA-NO1 S-SIRA-NO Y-CARI-NO.
           IF YO = 67  SUBTRACT 1 FROM S   PERFORM SAYFA
               DISPLAY " " LINE BAS-SATIR1 ERASE EOS
               PERFORM  ACIN THRU ACIL2.
      *       MOVE SAYI1(S) TO S-SIRA-NO1 S-SIRA-NO Y-CARI-NO.
           IF YO = 27 OR 52 OR 17 OR 3 MOVE 0 TO YO  GO SON.
           IF YO = 6    MOVE 6 TO SWW  MOVE 0 TO YO  GO S-KAYI.
           IF YO = 10 OR 8 OR 9    GO SIRA-NO.
      *    IF YO = 8    MOVE 8 TO SWW  MOVE 0 TO YO
      *       PERFORM MUS-RAPOR THRU BIT.
           IF YO = 26   GO YAPRAK1.
           IF YO = 53   OR 22 OR 4    MOVE 0 TO YO  GO SICIL-OKU.
       S-KOD1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
           IF MM = 0   DISPLAY
           "<F8>SoyadPersonelListe, <F9> Ad PersonelListe, <F10> MÅüteri
      -" Liste        "  LINE 25 POSITION 1 REVERSE
                  ELSE      DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT S-SIRA-NO1 LINE 1 POSITION 12 UPDATE NO BEEP REVERSE
               CONTROL CONTROL-VALUE ON EXCEPTION YO
               MOVE S-SIRA-NO1 TO S-SIRA-NO  GO S-KOD2.
       SICIL-OKU.
           MOVE S-SIRA-NO1 TO S-SIRA-NO Z-YEV-NO.
           IF S-SIRA-NO1 = SPACES  INITIALIZE S-AD S-SOY GO ad-GIR1.
           OPEN INPUT SICIL.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
                   LINE 25 POSITION 1 REVERSE BLINK
              "C:\KUAFOR>BAKIM SICIL.DAT YAZIN ve Enter."
                   LINE 25 POSITION 40 REVERSE BLINK
              ACCEPT HA LINE 25 POSITION 78 UPDATE LOW.
           IF HA = "35"  GO SOY1.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY   CLOSE SICIL
                INITIALIZE S-AD S-SOY     GO AD-GIR1.
           CLOSE SICIL.
           INITIALIZE ASAYI
           DISPLAY S-AD LINE 2 POSITION 12 LOW CONTROL CONTROL-VALUE
                  S-SOY LINE 2 POSITION 36 LOW CONTROL CONTROL-VALUE.
           GO ACIN.
       SICIL-TANIT.
       ACIK.
           DISPLAY " " LINE 25 ERASE EOS
            "
      -"            " LINE 25 POSITION 1 REVERSE         MOVE 1 TO AA.
       AD-GIR.
           IF S-SIRA-NO1 > 3 AND DEMO = 1
              DISPLAY "  DEMO PROGRAM     Bilgi Yazçlçm. "
                 LINE 4 POSITION 25 REVERSE      GO YAPRAK1.
           IF YO = 27 OR 52 OR 17 OR 3  GO S-KOD1.
           IF YO = 1  OR 21          GO TABLO-TOPLAM.
           IF YO = 6    MOVE 6 TO SWW    GO S-KAYI.
           IF YO = 8 MOVE 8 TO SWW MOVE 0 TO YO
             PERFORM MUS-RAPOR THRU  BIT.
           IF YO = 26  GO YAPRAK1.
           IF YO = 53 OR 22 OR 4     GO SOY-GIR1.
       AD-GIR1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           IF MM = 0   DISPLAY
            "F1_Kayçt
      -"                "  LINE 25 POSITION 1 REVERSE
                  ELSE     DISPLAY " " LINE 25 ERASE EOS.
              DISPLAY "  MÅüteri Adç Yazçnçz .."
                  LINE 25 POSITION 55 REVERSE
           ACCEPT S-AD LINE 2 POSITION 12 UPDATE NO BEEP REVERSE
               CONTROL CONTROL-VALUE ON EXCEPTION YO  GO AD-GIR.
       SOY-GIR.
           IF YO = 27 OR 52 OR 17 OR 3  GO AD-GIR1.
           IF YO = 1  OR 21   GO TABLO-TOPLAM.
           IF YO = 6    MOVE 6 TO SWW  GO S-KAYI.
           IF YO = 8    MOVE 8 TO SWW  MOVE 0 TO YO
               PERFORM MUS-RAPOR THRU BIT.
      *    IF YO = 5  MOVE 0 TO YO   GO YED-FIS.
      *    IF YO = 4  GO E-RED.
      *    IF YO = 5  GO RAPOR.
           IF YO = 26 GO YAPRAK1.
           IF YO = 53 OR 22 OR 4  GO SOY-GIR2.
       SOY-GIR1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           IF MM = 0   DISPLAY
            "
      -"                "  LINE 25 POSITION 1 REVERSE
                  ELSE     DISPLAY " " LINE 25 ERASE EOS.
            DISPLAY "  MÅüteri Soyadç Yazçnçz .....   "
                    LINE 25 POSITION 51 REVERSE
           ACCEPT S-SOY LINE 2 POSITION 36 UPDATE NO BEEP REVERSE
               CONTROL CONTROL-VALUE ON EXCEPTION YO  GO SOY-GIR.
       SOY-GIR2.
           IF S-SIRA-NO1 = SPACES  NEXT SENTENCE  ELSE  GO ADRESS.
           OPEN INPUT SICIL.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAP."
                   LINE 25 POSITION 1 REVERSE BLINK
               "C:\KUAFERA>BAKIM SICIL.DAT YAZIN ve Enter."
                   LINE 25 POSITION 38 REVERSE BLINK
                ACCEPT HA LINE 25 POSITION 78 UPDATE LOW.
           IF HA = "35"  GO SOY1.
      *    MOVE S-SIRA-NO1 TO S-SIRA-NO Z-YEV-NO.
           READ SICIL RECORD KEY S-ADSOY INVALID KEY   CLOSE SICIL
                INITIALIZE S-AD S-SOY    GO AD-GIR1.
           DISPLAY S-SIRA-NO LINE 1 POSITION 12 REVERSE
                   CONTROL CONTROL-VALUE
           MOVE S-SIRA-NO TO S-SIRA-NO1
           CLOSE SICIL.

       ACIN.
           OPEN INPUT BOYA.
           IF HA = "35"   CLOSE BOYA   GO GUN.
           INITIALIZE E-TARIH ESEC BOYA-KEY  ASAYI
           PERFORM DOSYA-KONTROL.
           MOVE O-SIRA    TO CARI-KOD
           MOVE 1 TO KK K AA SAT    MOVE 0 TO K1 SAYI KK1 VAR.
           START BOYA KEY NOT LESS THAN BOYA-KEY INVALID KEY
               INITIALIZE E-TARIH       CLOSE BOYA   GO ACIL2.
       ACIL.
           READ BOYA NEXT AT END  GO ACIL2.
      *     DISPLAY F-CINS LINE 24  REVERSE
      *     ACCEPT YAPRAK  LINE 25 UPDATE REVERSE
           IF CARI-KOD = O-SIRA      NEXT SENTENCE  ELSE  GO ACIL2.
           MOVE BSAYAC TO Y-SAYAC(KK) SON-SAYAC
           PERFORM GORUNTU.
           ADD 1 TO KK.
           MOVE SAAT  TO HZ-SAAT    MOVE DAKIKA TO HZ-DAKIKA
           MOVE AY-B  TO Z-AY T-AY1  AZ-AY HZ-AY .
           MOVE GUN-B      TO T-GUN1 Z-GUN  AZ-GUN HZ-GUN .
           MOVE CARI-KOD   TO O-SIRA
           MOVE MASA-NO    TO MASA-NO1 AZ-MASA  HZ-MASA .
           MOVE KISI       TO HZ-KISI KISI1 
           MOVE 1 TO VAR.
       ACIL1.
           GO ACIL.
       ACIL2.
           CLOSE BOYA.
           MOVE 1 TO KK
           PERFORM GORUNTUZ SATIR-SAYISI TIMES.

      *    OPEN INPUT SICIL.
      *    IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAPINIZ"
      *            LINE 22 POSITION 8 REVERSE BLINK
      *       "C:\KUAFOR>BAKIM SICIL.DAT YAZIN ve Enter."
      *            LINE 23 POSITION 8 REVERSE BLINK
      *       ACCEPT HA LINE 23 POSITION 78 UPDATE LOW.
      *    IF HA = "35"  GO SOY1.
      *    MOVE S-SIRA-NO1 TO S-SIRA-NO Z-YEV-NO.
      *    READ SICIL RECORD KEY S-ADSOY INVALID KEY   CLOSE SICIL
      *     INITIALIZE S-AD S-SOY    GO AD-GIR1.
      *    DISPLAY S-SIRA-NO LINE 1 POSITION 12 REVERSE
      *        CONTROL CONTROL-VALUE
      *    MOVE S-SIRA-NO TO S-SIRA-NO1 CARI-KOD
      *    CLOSE SICIL.
       ADRESS.
           IF YAPRAK1 > 2 AND DEMO = 1   PERFORM DEMO.
           IF YO = 27 OR 52 OR 17 OR 3  GO S-KOD1.
           IF YO = 1  OR 21   GO TABLO-TOPLAM.
           IF YO = 10  GO GARSON-NO.
      *     IF YO = 6  MOVE 6 TO SWW  GO S-KAYI.
           IF YO = 8  MOVE 8 TO SWW  MOVE 0 TO YO
               PERFORM MUS-RAPOR THRU BIT.
      *    IF YO = 5  MOVE 0 TO YO   GO YED-FIS.
      *    IF YO = 4  GO E-RED.
      *    IF YO = 5  GO RAPOR.
           IF YO = 26 GO YAPRAK1.
           IF YO = 53 OR 22 OR 4  GO S-KAYI.
       ADRESS1.
           IF YAPRAK1 > 2 AND DEMO = 1  PERFORM DEMO.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           IF MM = 0   DISPLAY
            "F1_Kayçt
      -"                "  LINE 25 POSITION 1 REVERSE
                  ELSE     DISPLAY " " LINE 25 ERASE EOS.
      *    ACCEPT GARSON-NO1 LINE 3 POSITION 12 UPDATE NO BEEP REVERSE
      *        CONTROL CONTROL-VALUE ON EXCEPTION YO  GO ADRESS.
       S-KAYI.
      *    MOVE GARSON-NO1 TO G-SIRA-NO
      *    PERFORM GARSON-OKU.
      *    DISPLAY G-AD LINE 3 POSITION 30 reverse CONTROL
      *        CONTROL-VALUE.
      *    OPEN I-O SICIL.
      *    MOVE S-SIRA-NO1 TO S-SIRA-NO.
      *    WRITE SICIL-KAYIT INVALID KEY REWRITE SICIL-KAYIT.
      *    CLOSE SICIL.

       SONLAMA.
           IF AA = 0   DISPLAY " " LINE 25 ERASE EOS
                     " F1_ Kayçt " LINE 25 POSITION 1 LOW      ELSE
                DISPLAY " " LINE 25 ERASE EOS
              "F1_Kayçt,  " LINE 25 POSITION 1 REVERSE.
           MOVE 1 TO K L.      MOVE 0 TO K1.
       SONLA.
           MOVE KK TO S-SON.               MOVE 1 TO K JS L.
           MOVE SATIR-SAYISI TO SONA SONZ  COMPUTE SON-1  = SONA - 1.
           COMPUTE SONZ-1 = SONZ - 1.      MOVE 70 TO DON DONZ.
           COMPUTE DON-1  = DON  - 1.      COMPUTE DONZ-1 = DONZ - 1.
       Z1.
           IF YAPRAK1 > 2 AND DEMO = 1
              DISPLAY " DEMO PROGRAM-Bilgi Yazçlçm. "
                 LINE 4 POSITION 25 REVERSE      GO YAPRAK1.
      *     INITIALIZE FAT
           IF SAF = 1  DISPLAY " F1_ Kayçt " LINE 25 POSITION 1 REVERSE.
      *     " F1_ Son, F2_ Fatura Yaz, F6_NakliYekÅn" LINE 25 POSITION 1
      *       REVERSE ELSE
      *     DISPLAY
      *     " F1_Kayçt, F7_SatçrSil, Shift+F5_KDV Ekle, Shift+F6_KDV Äçk,  
      *"Shift+F7_Kdv YÅkle   " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = JS + BAS-SATIR.
      *    IF L < 13  PERFORM BAK.
           MOVE 0 TO ADA.        MOVE 1 TO S.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
      *     IF L = 1  AND K = 0   GO TARIH1.
      *    IF L = 1  AND K = 15  AND (YO = 13 OR 19)  GO ACIKLA.
      *    IF L = 5  AND K = 15  GO ACIKLA.
      *    IF K = 15 AND L = 1   MOVE 1 TO K L.
           DISPLAY K1  LINE 25 POSITION 77  REVERSE
           DISPLAY K   LINE 25 POSITION 74  REVERSE
      *    DISPLAY YO  LINE 25 POSITION 77 LOW.
      *    DISPLAY L   LINE 25 POSITION 68 LOW.
      *    DISPLAY K1  LINE 25 POSITION 79 LOW.
      *    DISPLAY U-ADI(K)    LINE 2  POSITION 21 REVERSE.
           MOVE 0 TO YO SWW 
           GO 1 2 3 4 5 6 7 8 9 DEPENDING L.

       1.
           MOVE 0 TO YO.               MOVE 1 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
           "<F1>Kayçt, <PageDown> SonrakiSayfa, <F6> BelleßeAl, <Shift><
      -"F6> BelleßiKopyala " LINE 25 POSITION 1  REVERSE .
           IF D-O-GUN(K) = 0  MOVE T-GUN TO D-O-GUN(K).
           ACCEPT D-O-GUN(K) LINE K1 POSITION 1 UPDATE NO BEEP 
                  CONTROL CONTROL-VALUE REVERSE  ON EXCEPTION YO
                  MOVE D-O-GUN(K) TO Z-O-GUN(K)
                  DISPLAY Z-O-GUN(K) LINE K1 POSITION 1 LOW   GO AAA.
           MOVE D-O-GUN(K) TO Z-O-GUN(K) 
           DISPLAY Z-O-GUN(K) LINE K1 POSITION 1 LOW.
           GO SAGA.
      *    IF DEMO = 0 GO 2.
      *     IF DEMO = 1 AND (G-SIRA-NO1 = 1 OR 2 OR 3) NEXT SENTENCE
      *              ELSE     GO H1.
       2.
           MOVE 0 TO YO.                 MOVE 2 TO L.
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            "<F1> Kayçt, <ònsert> Tekrarla, <F6> BelleßeAl, <Shift><F6> 
      -"BelleßiKopyala  " LINE 25 POSITION 1 REVERSE .
           IF D-O-AY(K) = 0    MOVE T-AY TO D-O-AY(K).
           ACCEPT D-O-AY(K) LINE K1 POSITION 4 UPDATE NO BEEP
             REVERSE ON EXCEPTION YO    MOVE D-O-AY(K) TO Z-O-AY(K)
             DISPLAY Z-O-AY(K) LINE K1 POSITION 4 LOW   GO AAA.
           MOVE D-O-AY(K) TO Z-O-AY(K)
           DISPLAY Z-O-AY(K) LINE K1 POSITION 4 LOW.
           GO SAGA.
       3.
           MOVE 0 TO YO.          MOVE 3 TO L.
           IF D-O-YIL(K) = 0 MOVE T-YIL TO D-O-YIL(K).
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
            "<F1> Kayçt, <ònsert> Tekrarla, <F6> BelleßeAl, <Shift><F6> 
      -"BelleßiKopyala  " LINE 25 POSITION 1 REVERSE .
           ACCEPT D-O-YIL(K) LINE K1 POSITION 7 UPDATE NO BEEP 
              REVERSE  ON EXCEPTION YO  MOVE D-O-YIL(K) TO Z-O-YIL(K)
              DISPLAY Z-O-YIL(K) LINE K1 POSITION 7  LOW    GO AAA.
           MOVE D-O-YIL(K) TO Z-O-YIL(K).
           DISPLAY Z-O-YIL(K) LINE K1 POSITION 7  LOW.
           GO SAGA.
       4.
           MOVE 4 TO L         MOVE AY-B TO Z-AY.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE 0 TO YOK.         PERFORM BASLIKZ.
           DISPLAY GARSON-ADI(K) LINE 2 POSITION 67 LOW 
             " " LINE 25 ERASE EOS
           "F10_òülem, F9_Alfabeòülem, <F6> BelleßeAl, <Shift><F6> Belle
      -"ßiKopyala  " LINE 25 POSITION 1 REVERSE
           DISPLAY SPACE SIZE 79 LINE 25 POSITION 1
           ACCEPT HESAPNO(K) LINE K1 POSITION 12 UPDATE REVERSE
                PROMPT NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
                DISPLAY HESAPNO(K) LINE K1 POSITION 12 LOW
                MOVE HESAPNO(K) TO ISLEM-KOD HESAP-NO ISLEM-KOD5
              PERFORM HESAP THRU HESAP1       GO AAA.
           MOVE HESAPNO(K) TO ISLEM-KOD HESAP-NO ISLEM-KOD5.
           DISPLAY HESAPNO(K) LINE K1 POSITION 12 LOW
           PERFORM HESAP THRU HESAP1
           IF YOK = 1   MOVE 0 TO YO   GO HESAP-AC.
           GO SAGA.
       5.
      *     IF KDVLI(K) = 0 MOVE D-FIYAT(K) TO KDVLI(K).
      *************       MALZEME  ADI           ***************
      *    DISPLAY Z-CESIT-ADI2(K) LINE 4 POSITION 58 LOW
      *    DISPLAY U-ADI(K) LINE 4 POSITION 12 LOW.
           MOVE 5 TO L         
           IF YOK = 1  PERFORM MAL-TANIT    MOVE SPACES TO HESAP-ADI1
               MOVE 0 TO YO  GO HESAP-AC.
           MOVE 0 TO ADA.   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
             "  Harfi Belirtip òülem Kod Arama.          "
                LINE 25 POSITION 1 REVERSE CONTROL CONTROL-VALUE
            "F10_Alfabetik òülem Liste(òlk Harfi Belirt)"
                LINE 25 POSITION 37 REVERSE
      *     "F1_Kayçt, F2_Yaz, ònsert_ östtenKopya"
      *         LINE 25 POSITION 1 REVERSE
           ACCEPT HESAPNOA(K) LINE K1 POSITION 22 UPDATE REVERSE
                  NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
             DISPLAY HESAPNOA(K) LINE K1 POSITION 22   MOVE 4 TO ADA
             GO AAA.
           DISPLAY HESAPNOA(K) LINE K1 POSITION 22.
           GO SAGA.
       6.
      *           OKS VolÅm             *
           DISPLAY " "  LINE 25 ERASE EOS
           "ònsert_östtenKopya,<PageDown>Sonraki, <F6>BelleßeAl, <Shift>
      -"<F6>BelleßiKopyala"  LINE 25 POSITION 1 REVERSE.
           MOVE 6 TO L
           ACCEPT OKS(K) LINE K1 POSITION 31  UPDATE REVERSE
              NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
              MOVE OKS(K) TO Z-OKS(K)
              DISPLAY Z-OKS(K) LINE K1 POSITION 31  LOW  GO AAA.
       7.
           MOVE 0 TO ADA.      MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE 7 TO L         
           DISPLAY " " LINE 25 ERASE EOS
      *      "  Harfi Belirtip òülem Kod Arama.       "
      *       LINE 25 POSITION 1 REVERSE CONTROL CONTROL-VALUE
      *      "F10_Alfabetik òülem Plan(òlk Harfi Belirt)"
      *       LINE 25 POSITION 39 REVERSE
      *      "F1_Kayçt, F2_Yaz, F5_ òülem Rapor, ònsert_ östtenKopya"
      *         LINE 25 POSITION 10 REVERSE
           "F1_Kayçt          MòKTAR ONDALIKLI YAZILABòLòR    1.25 gibi
      -"  " LINE 25 POSITION 1 REVERSE
           ACCEPT MIKTAR(K) LINE K1 POSITION 41 UPDATE REVERSE
                  NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
             MOVE MIKTAR(K) TO Z-MIKTAR(K)  MOVE 4 TO ADA
             DISPLAY Z-MIKTAR(K) LINE K1 POSITION 41 low  GO AAA.
           MOVE MIKTAR(K) TO Z-MIKTAR(K)
           DISPLAY Z-MIKTAR(K) LINE K1 POSITION 41 low     GO SAGA.
       8.
           DISPLAY " " LINE 25 ERASE EOS
           "<F9> AlfabePersonel, <F10> PersonelListe, <F6>BelleßeAl, <Sh
      -"ift><F6>BelleßiKopyala" LINE 25 POSITION 1 LOW
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY GARSON-ADI(K) LINE 2 POSITION 67 LOW.
           PERFORM BASLIKZ.      MOVE 8 TO L
           ACCEPT GARSON-KOD1(K) LINE K1 POSITION 50 NO BEEP UPDATE
             REVERSE CONTROL CONTROL-VALUE CONVERT ON EXCEPTION YO
             MOVE GARSON-KOD1(K) TO G-SIRA-NO
             PERFORM GARSON-OKU     MOVE G-AD TO GARSON-ADI(K)
             DISPLAY GARSON-ADI(K)  LINE 2 POSITION 67 LOW.
             DISPLAY GARSON-KOD1(K) LINE K1 POSITION 50 LOW
             MOVE GARSON-KOD1(K) TO HZ-GARSON         GO AAA.
           MOVE GARSON-KOD1(K) TO G-SIRA-NO         PERFORM GARSON-OKU.
           MOVE G-AD TO GARSON-ADI(K).
           DISPLAY GARSON-KOD1(K) LINE K1 POSITION 50 LOW.
           DISPLAY GARSON-ADI(K) LINE 2 POSITION 67 LOW.
           GO SAGA.
       9.
      ************    AÄIKLAMA   ***********
           MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
           DISPLAY " "  LINE 25 ERASE EOS
            "<F1>_Kayçt, <ònsert> östtenKopya, <PageDown> SonrakiSayfa, 
      -"<PageUp>ônceki " LINE 25 POSITION 1 REVERSE
      *    MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE 9 TO L         
      *    MOVE 1 TO G        COMPUTE G2 = 1 + BAS-SATIR.
      *    PERFORM 2-EKRAN SATIR-SAYISI TIMES
           ACCEPT ACIKLAMA(K) LINE K1 POSITION 61  UPDATE REVERSE
              PROMPT NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
      *       MOVE BAS-SATIR TO G2    
      *       MOVE 1 TO G       COMPUTE G2 = 1 + BAS-SATIR.
      *       PERFORM 1-EKRAN SATIR-SAYISI TIMES
      *       MOVE 0 TO YO YO
              DISPLAY ACIKLAMA(K) LINE K1 POSITION 61  LOW    GO AAA.
      *    ADD SATIR-SAYISI  TO T    MOVE T TO K
      *    MOVE 0 TO YO YO.
           DISPLAY ACIKLAMA(K) LINE K1 POSITION 61 LOW.
           GO SAGA.
       AAA.
           IF YO = 8    MOVE 8 TO SWW  MOVE 0 TO YO
               PERFORM MUS-RAPOR THRU BIT.
           PERFORM TABLO-TOPLAM
           DISPLAY GARSON-ADI(K) LINE 2 POSITION 67 LOW.
           IF YAPRAK1 > 2   AND   DEMO = 1   PERFORM DEMO.
      *    ACCEPT YO LINE 25 POSITION 1 REVERSE UPDATE.
           IF YO = 27  MOVE 0 TO YO GO S-KOD1.
           IF (YO = 10 OR 9) AND  L = 4    GO HESAP-LISTE.
           IF (YO = 10 OR 9) AND  L = 8    GO GARSON-NO.
           IF YO = 10  AND  ADA = 4  GO HESAP-LISTE.
           IF YO = 5   GO RAPOR.
           IF YO = 54  AND K  NOT GREATER THAN 28  AND  K > 1
              GO ISIM-KOPYA.
           IF YOK = 1  PERFORM MAL-TANIT   MOVE 0 TO YO  GO HESAP-AC.
           IF YO = 1   MOVE SAAT1 TO SAAT  MOVE DAKIKA1 TO DAKIKA
              GO TABLO-TOPLAM.
      *    IF (YO = 17 OR 3 OR 52) AND K = 1 AND  L = 1  GO TARIH1.
           IF YO = 52  AND  K1 = BAS-SATIR1  AND  K NOT = 1
            MOVE BAS-SATIR TO K1 SUBTRACT 1 FROM K GIVING T  MOVE T TO K
            PERFORM GORZ SATIR-SAYISI TIMES    MOVE T TO K   GO Z1.

           IF YO = 52   GO YUKARI.
           IF YO = 53 AND K1 > 23   MOVE BAS-SATIR TO K1
              SUBTRACT SATIR-SAY-1 FROM K 
              PERFORM GORUNTUZ2 SATIR-SAYISI TIMES        GO Z1.
           IF YO = 13 AND K1 = 25 AND L = 7
              MOVE BAS-SATIR TO K1    SUBTRACT SATIR-SAY1 FROM K
              PERFORM GORUNTUZ2 SATIR-SAYISI TIMES   MOVE 1 TO L  GO Z3.
           IF YO = 53  GO ASAGI.
      *    IF YO = 8   GO SILME.
           IF YO = 7   MOVE 7 TO SWW    GO TABLO-TOPLAM.
           IF YO = 13  OR 56 OR 19 OR 4    ADD 1 TO L  GO Z1.
           IF YO = 17  OR 57 OR 3       SUBTRACT 1 FROM L  GO Z1.
           IF YO = 30  GO KDV-EKLE.
           IF YO = 31  GO KDV-CIKAR.
           IF YO = 32  GO KDV-UST.
           IF YO = 33  GO KDV-CIK.
           IF YO = 67  GO YUK-PEC.
           IF YO = 68  GO AS-PEC.
           IF YO = 2   MOVE 2 TO SWW    MOVE SAAT1 TO SAAT 
              MOVE DAKIKA1 TO DAKIKA    GO TABLO-TOPLAM.
      *    IF YO = 74  AND L = 1  PERFORM BINDE-DOKUZ1  GO Z1.
      *    IF YO = 10  AND LL = 100  GO YER-LISTE.
      *    IF YO = 9   AND LL = 100  GO YER-LISTE.
           IF YO = 11  GO KAYIT-11.
           IF YO = 6   MOVE "K" TO FAT   MOVE 0 TO YO  MOVE K TO KK3
               PERFORM BAK2.
           IF YO = 16  GO SAT-KOPYA.
           IF YOK = 1  MOVE 0 TO YO   GO HESAP-AC.
      *     IF YO = 52  AND K = 1 AND L = 1  GO YIL1.
           GO Z1.
       EN-SOL.
           MOVE 1 TO L.         GO Z1.
       YUK-PEC.
           IF K < 23     MOVE BAS-SATIR TO K1 N   MOVE 1 TO T K
              PERFORM GORZ SATIR-SAYISI TIMES   MOVE T TO K
              MOVE 1 TO N JS     GO Z1.
           MOVE BAS-SATIR  TO K1 N
           SUBTRACT SATIR-SAYISI  FROM K GIVING T     MOVE T TO K
           PERFORM GORZ SATIR-SAYISI  TIMES
           MOVE T TO K        MOVE 1 TO N JS    GO Z1.
       AS-PEC.
           MOVE BAS-SATIR TO K1.     MOVE K TO T       MOVE S-SON TO K
           PERFORM GORZ SATIR-SAYISI TIMES
           ADD SATIR-SAYISI  TO T    MOVE 0 TO SW YO.  MOVE T TO K
           GO Z1.
       GORZ.
           ADD 1 TO K1
           DISPLAY Z-O-GUN(K) LINE K1 POSITION 1  LOW
                    Z-O-AY(K) LINE K1 POSITION 4  LOW
                   Z-O-YIL(K) LINE K1 POSITION 7  LOW
                   HESAPNO(K) LINE K1 POSITION 12 LOW
                        CONTROL CONTROL-VALUE
                  HESAPNOA(K) LINE K1 POSITION 22 LOW
                  Z-MIKTAR(K) LINE K1 POSITION 41 LOW
               GARSON-KOD1(K) LINE K1 POSITION 50 LOW
                     Z-OKS(K) LINE K1 POSITION 31 LOW
                  ACIKLAMA(K) LINE K1 POSITION 61 LOW.
           ADD 1 TO K.          MOVE K TO S-SON.
       GORUNTUZ2.
           ADD 1 TO K K1
           DISPLAY Z-O-GUN(K) LINE K1 POSITION 1  LOW
                    Z-O-AY(K) LINE K1 POSITION 4  LOW
                   Z-O-YIL(K) LINE K1 POSITION 7  LOW
                   HESAPNO(K) LINE K1 POSITION 12 LOW
                      CONTROL CONTROL-VALUE
                  HESAPNOA(K) LINE K1 POSITION 22 LOW
                     Z-OKS(K) LINE K1 POSITION 31 LOW
                  Z-MIKTAR(K) LINE K1 POSITION 41 LOW
               GARSON-KOD1(K) LINE K1 POSITION 50 LOW 
                  ACIKLAMA(K) LINE K1 POSITION 61 LOW.

       1-EKRAN.
           DISPLAY
      *            HESAPNO(K) LINE K1 POSITION 1  LOW
      *                  CONTROL CONTROL-VALUE
      *           HESAPNOA(K) LINE K1 POSITION 25 LOW
                  Z-MIKTAR(K) LINE K1 POSITION 41 LOW
                  ZK-KDVLI(G) LINE G2 POSITION 51 LOW
               GARSON-KOD1(G) LINE G2 POSITION 50 LOW.
           ADD 1 TO G G2.
      *    MOVE K TO S-SON.

       2-EKRAN.
           DISPLAY  ACIKLAMA(G) LINE G2 POSITION 61 LOW.
           ADD 1 TO G G2.
       ASAGI.
           IF JS > SON-1   MOVE SONA TO JS   ELSE   ADD 1 TO K JS.
           GO Z1.
       YUKARI.
           IF JS < 2       MOVE 1 TO JS    ELSE   SUBTRACT 1 FROM K JS.
           GO Z1.
       SAGA.
      *    IF L > 19   MOVE 1 TO KK
      *       PERFORM GORUNTUZ 18 TIMES       PERFORM BASLIKZ.
      *          GO Z1.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           IF L > 8 AND K1 < 22    MOVE 1 TO L   ADD 1 TO K JS
                    ELSE   ADD 1 TO L.
           GO Z1.
       SOLA.
           IF L = 7   PERFORM BASLIKZ    SUBTRACT 1 FROM L
              MOVE COLOR-NAME(8) TO FOREGROUND-COLOR
              MOVE 1 TO G       COMPUTE G2 = 1 + BAS-SATIR.
              PERFORM 1-EKRAN SATIR-SAYISI TIMES   GO Z1.
           IF L = 1  AND K = 1  GO GUN1.
           IF L = 1 AND  K > 1  MOVE 6 TO L  SUBTRACT 1 FROM K JS
                        ELSE                 SUBTRACT 1 FROM L.
           GO Z1.

       ISIM-KOPYA.
           IF L = 1 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE D-O-GUN(K3) TO D-O-GUN(K) Z-O-GUN(K)   GO Z1.
           IF L = 2 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE D-O-AY(K3) TO D-O-AY(K) Z-O-AY(K)      GO Z1.
           IF L = 3 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE D-O-YIL(K3) TO D-O-YIL(K) Z-O-YIL(K)   GO Z1.
           IF L = 4  AND  YO = 54 AND K > 1     COMPUTE K3 = K - 1
              MOVE HESAPNO(K3) TO HESAPNO(K) ISLEM-KOD  GO Z1.
           IF L = 5 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE HESAPNOA(K3) TO HESAPNOA(K)  GO Z1.
           IF L = 6 AND YO = 54 AND K > 1       COMPUTE K3 = K - 1
              MOVE MIKTAR(K3) TO MIKTAR(K)      GO Z1.
           IF L = 7 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1         
              MOVE OKS(K3) TO OKS(K)  Z-OKS(K)  GO Z1.

           IF L = 8 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE GARSON-KOD1(K3) TO GARSON-KOD1(K)   GO Z1.
           IF L = 9 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE ACIKLAMA(K3) TO ACIKLAMA(K)        GO Z1.
           MOVE 0 TO YO.
           GO Z1.

       SAT-KOPYA.
      *     ACCEPT KK3 LINE 1 POSITION 77 UPDATE REVERSE.
              MOVE D-O-GUN(KK3)     TO D-O-GUN(K) Z-O-GUN(K)   
              MOVE D-O-AY(KK3)      TO D-O-AY(K) Z-O-AY(K)      
              MOVE D-O-YIL(KK3)     TO D-O-YIL(K) Z-O-YIL(K)   
              MOVE HESAPNO(KK3)     TO HESAPNO(K) ISLEM-KOD
              MOVE HESAPNOA(KK3)    TO HESAPNOA(K)  
              MOVE MIKTAR(KK3)      TO MIKTAR(K) Z-MIKTAR(K)      
              MOVE OKS(KK3)         TO OKS(K)  Z-OKS(K)  
              MOVE GARSON-KOD1(KK3) TO GARSON-KOD1(K) 
              MOVE ACIKLAMA(KK3)    TO ACIKLAMA(K).
            MOVE 0 TO YO.
            PERFORM BAK.
            GO Z1.
       GORUNTU.
      *    MOVE KKDVLI1   TO Z-KDVLI(KK)  KDVLI(KK).
      *    MOVE KKDVSIZ   TO Z-KDVSIZ(KK) KDVSIZ(KK).
      *    MOVE KOKS      TO Z-OKS(KK) OKS(KK).
           MOVE GUN-B     TO Z-O-GUN(KK)   D-O-GUN(KK)
           MOVE AY-B      TO Z-O-AY(KK)    D-O-AY(KK)
           MOVE YIL-B     TO Z-O-YIL(KK)   D-O-YIL(KK)      
           MOVE MMIKTAR     TO MIKTAR(KK)    Z-MIKTAR(KK).
      *    MOVE KDV-DAHI    TO KDV-DAH(KK)
           MOVE KOKS TO OKS(KK) 
           MOVE ISLEM-KOD   TO HESAPNO(KK)  HESAP-NO.
           PERFORM K-HESAP THRU K-HESAP1.
           MOVE HESAP-ADI TO HESAPNOA(KK)
      *    MOVE KDV-ORAN  TO KDV-ORAN1(KK)
      *    DISPLAY YIL-B  LINE 4 POSITION 22 REVERSE
      *    ACCEPT  AY-B   LINE 5 POSITION 22 UPDATE REVERSE.
           MOVE S-SIRA-NO   TO S-SIRA-NO1
      *    MOVE KISI        TO KISI1.
           MOVE GARSON-KOD  TO GARSON-KOD1(KK) G-SIRA-NO
           PERFORM GARSON-OKU.
           MOVE G-AD TO GARSON-ADI(KK).        PERFORM HES4.
           ADD K-KDVLI(KK) TO KDVLI5.
      *    MOVE MASA-NO TO MASA-NO1
      *    PERFORM GARSON-OKU MOVE G-AD TO HZ-GARSON
           MOVE ACIKLA  TO ACIKLAMA(KK).
      *    COMPUTE K-KDVLI(KK) = KDVLI(KK) * MIKTAR(KK).
      *    MOVE K-KDVLI(KK) TO ZK-KDVLI(KK).
       GORUNTUZ.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           COMPUTE KK1 = KK + BAS-SATIR.
           DISPLAY
            " 
      -"                 "  LINE KK1 POSITION 3  LOW
                Z-O-GUN(KK) LINE KK1 POSITION 1  LOW
                     "."    LINE KK1 POSITION 3  LOW
                 Z-O-AY(KK) LINE KK1 POSITION 4  LOW
                     "."    LINE KK1 POSITION 6  LOW
                Z-O-YIL(KK) LINE KK1 POSITION 7  LOW
                HESAPNO(KK) LINE KK1 POSITION 12 LOW
                            CONTROL CONTROL-VALUE
               HESAPNOA(KK) LINE KK1 POSITION 22 LOW
                  Z-OKS(KK) LINE KK1 POSITION 31 LOW  
               Z-MIKTAR(KK) LINE KK1 POSITION 41 LOW
            GARSON-KOD1(KK) LINE KK1 POSITION 50 LOW 
               ACIKLAMA(KK) LINE KK1 POSITION 61 LOW.
      *                  K1 LINE KK1 POSITION 78 LOW.
           ADD 1 TO KK.
       GORUNTU1.
           IF KKDVLI1 NOT = 0   OR   KK = 19   GO GORUNTU.
       GOR-ACIKLA.
           COMPUTE KK1 = KK + 4.              ADD 1 TO KK.
       HES4.
      *   IF KDV-DAH(KK) = "E" OR "e"
      *     COMPUTE OKS(KK) ROUNDED = KDVLI(KK) * MIKTAR(KK)
      *         / (100 + KDV-ORAN1(KK) ) * KDV-ORAN1(KK)
      *     COMPUTE KDVSIZ(KK) = KDVLI(KK) * MIKTAR(KK) - OKS(KK)
      *     COMPUTE K-KDVLI(KK) = KDVLI(KK) * MIKTAR(KK)
      *               ELSE
      *     MOVE KDVLI(KK) TO KDVSIZ(KK)
      *     COMPUTE OKS(KK) ROUNDED = KDVLI(KK) * MIKTAR(KK)
      *          / 100 * KDV-ORAN1(KK)
      *     COMPUTE K-KDVLI(KK) = KDVLI(KK) * MIKTAR(KK) +
      *         OKS(KK).
      *      DISPLAY MIKTAR(KK) LINE 1 POSITION 22 REVERSE
      *          OKS(KK) LINE 2 POSITION 22 REVERSE
      *               KDVLI(KK) LINE 3 POSITION 22 REVERSE
      *           KDV-ORAN1(KK) LINE 4 POSITION 22 REVERSE
      *      ACCEPT K-KDVLI(KK) LINE 5 POSITION 22 UPDATE REVERSE.
           MOVE OKS(KK) TO Z-OKS(KK)
           MOVE KDVLI(KK)      TO Z-KDVLI(KK) KDVLI1(KK)
           MOVE K-KDVLI(KK)    TO ZK-KDVLI(KK).

       GARSON-OKU.
           OPEN INPUT GARSON
           READ GARSON RECORD KEY G-SIRA-NO INVALID KEY
                 INITIALIZE G-AD  HZ-GARSON.
           CLOSE GARSON.
      *    DISPLAY G-AD LINE 3 POSITION 56 reverse CONTROL
      *         CONTROL-VALUE.

       SIL1.
           IF KKDVLI1 NOT = 0  GO SIL.
           MOVE 1 TO KK.
           PERFORM GORUNTU THRU GORUNTUZ SATIR-SAYISI TIMES.
       HESAP.
           MOVE HESAPNO(K) TO HESAP-NO
           IF HESAPNO(K) = SPACES
            MOVE "                " TO HESAPNOA(K) HESAP-ADI Z-HESAP-ADI
            GO HESAP1.
           OPEN INPUT HES-NO.
           IF HA = "35"   DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "   òülem Planç Yok. Tançmlayçnçz !!!.  <ENTER> òleri "
              LINE 15 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
              ACCEPT CEV LINE 5 POSITION 12  CLOSE HES-NO     GO HESAP1.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY
            INITIALIZE HESAP-ADI Z-HESAP-ADI HESAPNOA(K)
               HESAP-ADI    MOVE 1 TO YOK    CLOSE HES-NO    GO HESAP1.
           MOVE HESAP-ADI TO Z-HESAP-ADI HESAPNOA(K)
           MOVE KDV-DAHIL TO KDV-DAH(K)
      *    MOVE KDV-ORAN  TO KDV-ORAN1(K)
           CLOSE HES-NO.
       HESAP1.
           DISPLAY HESAPNOA(K) LINE K1 POSITION 22 .
       HESAP13.


       HESAP-AC.
           PERFORM MAL-TANIT.
           DISPLAY HESAPNO(K) LINE 15 POSITION 29 LOW
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE 0 TO YOK.
       H-ADI.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO U-FIYAT.
           IF YO = 14 OR 52  MOVE 0 TO YO  GO BIRIM-G.
           IF YO = 1         MOVE 0 TO YO  GO H-KAY.
           IF YO = 27        MOVE 0 TO YO
              MOVE COLOR-NAME (7) TO backGROUND-COLOR
              MOVE COLOR-NAME (8) TO FOREGROUND-COLOR     MOVE 9 TO KK
              PERFORM GORUNTUZ 10 TIMES  MOVE 1  TO L  GO 1.
           DISPLAY " " SIZE 80 LINE 25 POSITION 1
             " Tançmsçz BOYA Kod Tançmlayçnçz !!!.  <ENTER> òleri "
                   LINE 25 POSITION 15 reverse
      *      BLINK CONTROL CONTROL-VALUE.
           ACCEPT HESAP-ADI LINE 16 POSITION 29 PROMPT UPDATE
                  REVERSE NO BEEP ON EXCEPTION YO
                  DISPLAY HESAP-ADI LINE 16 POSITION 29 LOW
                  MOVE HESAP-ADI TO HESAP-ADI-A HESAPNOA(K)
                  MOVE COLOR-NAME (7) TO backGROUND-COLOR
                  MOVE COLOR-NAME (8) TO FOREGROUND-COLOR   GO H-ADI.
           DISPLAY HESAP-ADI LINE 16 POSITION 29 LOW.
           MOVE HESAP-ADI TO HESAP-ADI-A HESAPNOA(K).
      *    IF HESAP-ADI = "      " GO SAGA.

       U-FIYAT.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO U-FIYAT1.
           IF YO = 14 OR 52  MOVE 0 TO YO  GO HESAP-AC.
           IF YO = 1   MOVE 0 TO YO  GO H-KAY.
           IF YO = 27  MOVE 0 TO YO  GO H-ADI.
           DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "     òülem 1.Fiyat Yazçnçz !.     <ENTER> òleri "
              LINE 25 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
           ACCEPT H-FIYAT1 LINE 17 POSITION 29 PROMPT UPDATE
                  REVERSE NO BEEP ON EXCEPTION YO
             MOVE H-FIYAT1 TO  H-FIYAT   GO U-FIYAT.
           MOVE H-FIYAT1 TO H-FIYAT.
       U-FIYAT1.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO BIRIM-G.
           IF YO = 14 OR 52  MOVE 0 TO YO  GO HESAP-AC.
           IF YO = 1   MOVE 0 TO YO  GO H-KAY.
           IF YO = 27  MOVE 0 TO YO  GO H-ADI.
           DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "     òülem 2.Fiyat 2 Yazçnçz !.     <ENTER> òleri "
              LINE 25 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
           ACCEPT H-FIYAT2 LINE 18 POSITION 29 PROMPT UPDATE
                  REVERSE NO BEEP ON EXCEPTION YO
             MOVE H-FIYAT2 TO  FIYAT2   GO U-FIYAT1.
           MOVE H-FIYAT2 TO FIYAT2 .
       U-FIYAT2.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO BIRIM-G.
           IF YO = 14 OR 52  MOVE 0 TO YO  GO U-FIYAT1.
           IF YO = 1   MOVE 0 TO YO  GO H-KAY.
           IF YO = 27  MOVE 0 TO YO  GO H-ADI.
           DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "     òülem 3.Fiyat Yazçnçz !.     <ENTER> òleri "
              LINE 25 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
           ACCEPT H-FIYAT3 LINE 19 POSITION 29 PROMPT UPDATE
                  REVERSE NO BEEP ON EXCEPTION YO
             MOVE H-FIYAT3 TO  FIYAT3   GO U-FIYAT2.
           MOVE H-FIYAT3 TO FIYAT3.
       BIRIM-G.
           IF YO = 27 MOVE 0 TO YO  GO H-ADI.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO BIRIM-G1.
           IF YO = 14 OR 52  MOVE 0 TO YO  GO U-FIYAT2.
           IF YO = 1   MOVE 0 TO YO  GO H-KAY.
           DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "  òülem Kod KDV Orançnç Yazçnçz !.  <ENTER> òleri "
              LINE 25 POSITION 15 reverse  CONTROL CONTROL-VALUE
           ACCEPT KDV-ORAN2 LINE 20 POSITION 29 PROMPT UPDATE
                  REVERSE NO BEEP ON EXCEPTION YO
      *      MOVE KDV-ORAN2 TO  Z-KDV-ORAN2 KDV-ORAN KDV-ORAN1(K)
             DISPLAY Z-KDV-ORAN2 LINE 20 POSITION 29 LOW  GO BIRIM-G.
      *    MOVE  KDV-ORAN2 TO  Z-KDV-ORAN2 KDV-ORAN KDV-ORAN1(K)
           DISPLAY Z-KDV-ORAN2 LINE 20 POSITION 29 LOW.
      *     MOVE KDV-ORAN TO KDV-ORAN1(K)
      *    IF KDV-ORAN = "      " GO SAGA.
       BIRIM-G1.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO H-KAY.
           IF YO = 14 OR 52  MOVE 0 TO YO  GO BIRIM-G.
           IF YO = 1   MOVE 0 TO YO  GO H-KAY.
           IF YO = 27  MOVE 0 TO YO  GO H-ADI.
           DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "          KDV Dahil mi ?   <ENTER> Kayçt "
              LINE 25 POSITION 15 reverse CONTROL CONTROL-VALUE
           ACCEPT KDV-DAHIL LINE 21 POSITION 29 PROMPT UPDATE
                  REVERSE NO BEEP ON EXCEPTION YO
               DISPLAY KDV-DAHIL LINE 21 POSITION 29 LOW  GO BIRIM-G1.
           DISPLAY KDV-DAHIL LINE 21 POSITION 29 LOW. 
       H-KAY.
           IF HESAP-ADI NOT = SPACES  NEXT SENTENCE  ELSE  GO H-ADI.

           OPEN I-O HES-NO.
           MOVE HESAPNO(K) TO HESAP-NO.
           REWRITE HESAP-KAYIT INVALID KEY WRITE HESAP-KAYIT.
           CLOSE HES-NO.

           MOVE COLOR-NAME (7) TO backGROUND-COLOR
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR
           PERFORM TEMIZ.
           MOVE 11 TO KK  PERFORM GORUNTUZ 8 TIMES
           MOVE 1 TO L.          GO 1.
       MAL-TANIT.
           MOVE COLOR-NAME (5) TO backGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY
           "                                                           
      -" " LINE 14 POSITION 10 CONTROL CONTROL-VALUE
           "        Boya Kod : 
      -" " LINE 15 POSITION 10 CONTROL CONTROL-VALUE
           "        Boya Adç :
      -" " LINE 16 POSITION 10 CONTROL CONTROL-VALUE
           "       1. Fiyatç :
      -" " LINE 17 POSITION 10 CONTROL CONTROL-VALUE
           "       2. Fiyatç :
      -" " LINE 18 POSITION 10 CONTROL CONTROL-VALUE
           "       3. Fiyatç :
      -" " LINE 19 POSITION 10 CONTROL CONTROL-VALUE
           "        KDV Oran :
      -" " LINE 20 POSITION 10  CONTROL CONTROL-VALUE
           "       KDV Dahil :
      -" " LINE 21 POSITION 10  CONTROL CONTROL-VALUE
           "       
      -" " LINE 22 POSITION 10  CONTROL CONTROL-VALUE
           "  F1_ Kayçt , Esc_ Äçkçü
      -" " LINE 23 POSITION 10 CONTROL CONTROL-VALUE.
      *    DISPLAY ANA-KOD(K) LINE 15 POSITION 28 
      *    DISPLAY Z-ALT(K) LINE 16 POSITION 28.
           MOVE SPACES TO YER-ADI2 YER-ADI.
       TEMIZ.
           DISPLAY
      *     "                                             "
      *        LINE 2 POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 3  POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 4  POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 5  POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 6 POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 7  POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 8  POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 9  POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 10 POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 11 POSITION 34 CONTROL CONTROL-VALUE
      *     "                                             "
      *        LINE 12 POSITION 34 CONTROL CONTROL-VALUE
            "                                             "
               LINE 13 POSITION 10 CONTROL CONTROL-VALUE
            "                                             "
               LINE 14 POSITION 10 CONTROL CONTROL-VALUE
            "                                             "
               LINE 15 POSITION 10 CONTROL CONTROL-VALUE
            "                                             "
               LINE 16 POSITION 10 CONTROL CONTROL-VALUE
            "                                             "
               LINE 17 POSITION 10 CONTROL CONTROL-VALUE
            "                                             "
               LINE 18 POSITION 10  CONTROL CONTROL-VALUE
            "                                             "
               LINE 19 POSITION 10  CONTROL CONTROL-VALUE
            "                                             "
               LINE 20 POSITION 10  CONTROL CONTROL-VALUE
            "                                             
      -"              "
               LINE 21 POSITION 10 CONTROL CONTROL-VALUE 
            "                                              
      -"              "
               LINE 22 POSITION 10  CONTROL CONTROL-VALUE
            "                                              
      -"              "
               LINE 23 POSITION 10  CONTROL CONTROL-VALUE.

      *     "                                             "
      *          LINE 24 POSITION 34 CONTROL CONTROL-VALUE.

       YED-FIS.
           CALL "YED-FIS".    CANCEL "YED-FIS"  GO ZEMIN.

       K-HESAP.
           OPEN INPUT HES-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY
                MOVE SPACES TO HESAP-ADI-A Z-HESAP-ADI  HESAP-ADI.
           CLOSE HES-NO.

       K-HESAP1.
      *    DISPLAY Z-HESAP-ADI1(KK) LINE K1 POSITION 11 LOW.
      *    DISPLAY U-ADI(KK)        LINE 4  POSITION 11 LOW.
      *    DISPLAY ISLEM-KOD LINE K1 POSITION 6 LOW.

       YER.
           OPEN INPUT YER.
           READ YER RECORD KEY YER-NO INVALID KEY    CLOSE YER GO YER1.
      *    MOVE YER-ADI  TO Z-CESIT-ADI(K)
      *    MOVE YER-ADI2 TO Z-CESIT-ADI2(K).
           CLOSE YER.

       YER1.
      *    DISPLAY Z-CESIT-ADI(K)  LINE K1 POSITION 75 LOW.
      *    DISPLAY Z-CESIT-ADI2(K) LINE 4 POSITION 68 LOW.
      *    DISPLAY ISLEM-KOD   LINE K1 POSITION 6 LOW.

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
           MOVE ISLEM-KOD TO BANKA-NO.
           IF ISLEM-KOD = 0 MOVE "      " TO Z-BANKA-ADI  GO BANKA1.
           OPEN INPUT BANK-NO.
           READ BANK-NO RECORD KEY BANKA-NO INVALID KEY CLOSE BANK-NO
             MOVE SPACES TO BANKA-ADI Z-BANKA-ADI    GO BANKA1.
           CLOSE BANK-NO.
       BANKA1.

       ALT-TOPLAM.
           ADD K-KDVLI(KJ) TO KDVLI5    ADD OKS(KJ) TO KDVSIZ5.
      *    ADD MIKTAR(KJ)  TO TMIKTAR
           ADD 1 TO KJ.
       TABLO-TOPLAM.
      *    MOVE 1 TO KJ.            INITIALIZE KDVLI5 KDVSIZ5
      *    PERFORM ALT-TOPLAM UNTIL KDVLI(KJ) = 0 AND KDVSIZ(KJ) = 0
      *         OR KJ > 250.
      *    MOVE KDVLI5 TO ZZ-KDVLI.  MOVE KDVSIZ5 TO ZZ-KDVSIZ.
      *    DISPLAY ZZ-KDVLI  LINE 24 POSITION 48 REVERSE
      *            ZZ-KDVSIZ LINE 24 POSITION 65 REVERSE.
       SAAT-TOPLAM.
           ACCEPT TIME-1 FROM TIME
           MOVE SAAT1 TO SAAT2     MOVE DAKIKA1 TO DAKIKA2
           MOVE SAAT2 TO HZ-SAAT2  MOVE DAKIKA2 TO HZ-DAKIKA2
       ACIKLA.
           MOVE 0 TO YO.     MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      *    DISPLAY " " SIZE 80 LINE 24 POSITION 1    
      *      "    Fatura ile ilgili aáçklama yazçnçz.. "
      *    ACCEPT GEL-ACIKLA LINE 22 POSITION 10 UPDATE PROMPT
      *           NO BEEP LOW ON EXCEPTION YO MOVE 1 TO K
      *           DISPLAY "  " SIZE 70 LINE 25 POSITION 10
      *       GO TESLIMAT.
       KAYIT-11.
           DISPLAY " " LINE 25 ERASE EOS
            "   Kayçt EDòLòYOR  ....... " LINE 25 POSITION 10 REVERSE
             BLINK beep
            "   Kayçt EDòLòYOR  ....... " LINE 25 POSITION 45 REVERSE
             BLINK beep.
       KAYIT-1.
      *    IF CAL-AY NOT = T-AY        DISPLAY " " LINE 25 ERASE EOS
      *       "Evrak Tarihi, Äalçüçlan Ay/Yçl Farklç!.."
      *          LINE 25 POSITION 1   REVERSE BLINK
      *       " Kayçt iáin <E> ye, Vazgeámek iáin ENTER "
      *          LINE 25 POSITION 38 REVERSE BLINK
      *       ACCEPT CEV LINE 25 POSITION 80
      *       IF CEV = "E" OR "e"  next sentence  ELSE  MOVE 1 TO L
      *          GO SONLAMA.
       KAYIT.
           IF YAPRAK1 > 2  AND  DEMO = 1
              DISPLAY " DEMO PROGRAM - Bilgi Yazçlçm. "
                 LINE 4 POSITION 25 REVERSE           GO YAPRAK1.
              MOVE T-YIL TO YIL-B    MOVE 1 TO K2.
      *    IF T-YIL = 0   DISPLAY " " LINE 25 ERASE EOS
      *         "Evrak No ve Yçl Bilgilerini Kontrol ediniz  !!..  ENTER
      *"'a Dokunun. " LINE 25 POSITION 1 REVERSE BLINK
      *      ACCEPT CEV LINE 25 POSITION 79  MOVE 1 TO K2 L  GO YAPRAK1.

           IF (KDVLI5 = 0 OR KDVSIZ5 = 0) and HESAPNO(1) = SPACES
            DISPLAY " " LINE 25 ERASE EOS
            "Kod ve Tutar eksik. Kayçt Etmek iáin <E> ye, Vazgeámek iáin
      -" ENTER a Dokunun" LINE 25 POSITION 1 REVERSE BLINK
            ACCEPT CEV LINE 25 POSITION 79
            IF CEV = "E" OR "e"  next sentence  ELSE  MOVE 1 TO L
               GO SONLAMA.
           MOVE T-YIL TO T-YIL4 T-YIL5 
           OPEN I-O BOYA.
           IF HA = "35" CLOSE BOYA OPEN OUTPUT BOYA
                        CLOSE BOYA OPEN I-O    BOYA.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           MOVE K TO K2    MOVE 0 TO D.
           ACCEPT TIME-1 FROM TIME
           MOVE SAAT1 TO T-SAAT     MOVE DAKIKA1 TO T-DAK.
       KAY2.
      *    IF HESAPNO(K2) NOT = SPACES    PERFORM KAY  ELSE    GO KAY3.
       KAY.
      *    MOVE T-AY            TO AY-B      AY-F  M-AY
      *    MOVE T-GUN           TO GUN-B     GUN-F
           MOVE O-SIRA          TO CARI-KOD
           MOVE HESAPNO(K2)     TO ISLEM-KOD ISLEM-KOD-H
           MOVE KDVLI(K2)       TO KKDVLI1.
           MOVE KDV-DAH(K2)     TO KDV-DAHI
      *    MOVE KDV-ORAN1(K2)   TO KKDV-ORAN
           MOVE KDVSIZ(K2)      TO KKDVSIZ.
           MOVE MIKTAR(K2)      TO MMIKTAR
           MOVE OKS(K2)         TO KOKS
           MOVE GARSON-KOD1(K2) TO GARSON-KOD
           MOVE D-O-GUN(K2)     TO GUN-B  GUN-F  M-GUN  E-GUN
           MOVE D-O-AY(K2)      TO AY-B   AY-F   M-AY   E-AY 
           MOVE D-O-YIL(K2)     TO YIL-B  E-YIL
           MOVE ACIKLAMA(K2)    TO ACIKLA
      *    MOVE F-CINS2         TO F-CINS
           MOVE K2 TO BSAYAC S-SAYAC
      *     IF FAT = "F"    MOVE 2 TO H-CINS.
      *    DISPLAY KDVLI(15)  LINE 1 POSITION 1 REVERSE
      *    DISPLAY KKDVLI1  LINE 6 POSITION 1 REVERSE
      *    ACCEPT BOYA-KEY LINE 7 POSITION 1 REVERSE UPDATE NO BEEP
           WRITE BOYA-KAY INVALID KEY REWRITE BOYA-KAY.
      *    IF PESIN = "E" OR "e"  PERFORM STOK-ENTEGRE.
      *     ADD 1 TO K2.
           CLOSE BOYA.

       STOK-ENTEGRE.
           OPEN I-O STOK.
           MOVE T-GUN1     TO S-GUN  T-GUN3
           MOVE T-AY1      TO S-AY   T-AY3
           MOVE T-YIL5     TO S-YIL
      *    ACCEPT S-YIL LINE 25 POSITION 1 REVERSE UPDATE NO BEEP
           MOVE ISLEM-KOD  TO Y-STOK-NO.

      *    MOVE STOK-SAYAC   TO S-SAYAC.
      *    MOVE ACIKLAMA(K2) TO S-ACIKLAMA

           MOVE S-AD     TO C-ACIKLA1    MOVE S-SOY TO C-ACIKLA2.
           MOVE C-ACIKLA TO S-ACIKLAMA
           COMPUTE S-SAYAC = O-SIRA + 10000 + K2

           MOVE MMIKTAR      TO CIKAN.
      *    MOVE D-FIYAT(S-SAYAC)   TO SFIYAT.
      *    MOVE D-ADET(S-SAYAC)    TO SADET.
      *      READ STOK INVALID KEY  ADD 10000 TO S-SAYAC
           WRITE STOK-KAYIT INVALID KEY   REWRITE STOK-KAYIT.
      *    ACCEPT STOK-KAYIT LINE 17 POSITION 1 REVERSE UPDATE NO BEEP
           ADD 1 TO T-DAK.
      *    ACCEPT S-SAYAC LINE 24 UPDATE.
           CLOSE STOK.
           GO AAA.

       DEMIR-BAS.
           MOVE 1 TO K2 D-SAYAC.
       DDD.
       KAYIT2.
           IF SWW = 6  MOVE 0 TO SWW  GO YAZICI.
           IF SWW = 2  MOVE 0 TO SWW  GO AYAZICI.
           IF SWW = 7  MOVE 0 TO SWW  GO HYAZICI.

       KAYIT22.
      *    ACCEPT TED-YAPRAK LINE 15 POSITION 2 UPDATE REVERSE
           IF YO = 27  GO BASA-GIT.
           IF SWW = 2  GO AYAZICI.
           IF YO = 2   GO AYAZICI.
           IF YO = 7   GO HYAZICI.
      *    IF YO = 6   MOVE "F" TO FAT   MOVE 6 TO SWW   MOVE 0 TO YO
      *       GO YAZICI.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
            "  KAYIT EDòLDò  !!!... " LINE 25 POSITION 31 REVERSE BEEP
            "  KAYIT EDòLDò  !!!... Enter" LINE 25 POSITION 31 REVERSE
             BEEP.
           ACCEPT CEV LINE 25 POSITION 79 low ON EXCEPTION YO
                GO KAYIT22.
       BASA-GIT.
           MOVE 1 TO K2 KK K JS
           GO Z1.

      *
      *             FATURA   Y  A  Z  I  C  I
      *
       YAZICI.
           MOVE 0 TO AMB YO.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
            "       Yazçcç Hazçrsa <ENTER>' a Basçn ..      "
                LINE 25 POSITION 2 REVERSE CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 62 UPDATE reverse
              ON EXCEPTION YO   DISPLAY " " LINE 25 ERASE EOS
                 MOVE 1 TO  L   GO SONLAMA.
           DISPLAY " " LINE 25 ERASE EOS.

           OPEN OUTPUT PRIN.
       TES-YAZ2.
      *    MOVE 1 TO K.      MOVE 0 TO KDVLI(15) KDVSIZ(15) SAYI3(15).
      *    PERFORM ALT-TOPLAM 18 TIMES.
           INITIALIZE HESAP-SIRA   SATIR-SAY T-KDVSIZ T-KDVLI.
           MOVE 1 TO K LALE BSAYAC.
       SICIL-OKUX.
           OPEN INPUT SICIL.
      *    MOVE CARI-KOD TO S-SIRA-NO
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY
                INITIALIZE S-AD S-SOY.
           CLOSE SICIL.
           DISPLAY S-SIRA-NO LINE 2 POSITION 12 REVERSE
               CONTROL CONTROL-VALUE
                 S-AD LINE 2 POSITION 12 LOW CONTROL CONTROL-VALUE 
                S-SOY LINE 2 POSITION 36 LOW CONTROL CONTROL-VALUE.

      *    OPEN INPUT BOYA.
      *    MOVE YAPRAK1 TO YAPRAK    MOVE F-CINS2 TO F-CINS.
      *    START BOYA KEY NOT LESS THAN BOYA-KEY INVALID KEY
      *          INITIALIZE E-TARIH ASAYI    CLOSE BOYA   GO ACIL2.
       S-AKTAR.
           MOVE SPACES TO HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
                          ISLEM-KOD-H Z-ACIKLA YACIKLA.
      *    READ BOYA NEXT AT END  GO S-YAZ.
      *    DISPLAY HES-KOD-ANA  LINE 6 REVERSE
      *    DISPLAY YAPRAK LINE 7 REVERSE
      *    ACCEPT H-CINS LINE 8 UPDATE REVERSE NO BEEP
      *    IF LALE = 1   MOVE HES-KOD-ANA TO HES-KOD-ANA2.
      *    IF YAPRAK = YAPRAK1  AND  F-CINS = F-CINS2
      *          NEXT SENTENCE    ELSE   GO S-YAZ.
      *    DISPLAY F-CINS   LINE 11  REVERSE
      *    DISPLAY YKKDVLI1  LINE 30  REVERSE
      *           YKKDVSIZ  LINE 26  REVERSE
      *    ACCEPT HESAP-SIRA-YAZ LINE 14 UPDATE REVERSE NO BEEP
       S-YAZ.
      *     CLOSE BOYA.

       KOPYA-YAZ.
           PERFORM TES-YAZ THRU TOPLAM-SATIRI-YAZIM NUSHA TIMES.
           GO AMB-VARMI.
       TES-YAZ.
      *    MOVE YAPRAK1 TO Z-YAPRAK.
           MOVE S-SIRA-NO1 TO Z-YEV-NO
           MOVE S-AD    TO Z-SICIL-ADI   MOVE S-SOY      TO Z-SICIL-SOY
           MOVE ADRES1  TO Z-ADRES       MOVE ADRES2     TO Z-ADRES2
           MOVE VER-DAI TO Z-VER-DAI
      *    WRITE DOKUM FROM BOS    WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM BOS    WRITE DOKUM FROM BOS 
           WRITE DOKUM FROM BOS    WRITE DOKUM FROM BOS 
           WRITE DOKUM FROM BOS    WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM BAS1   WRITE DOKUM FROM BOS
           WRITE DOKUM FROM BOS    WRITE DOKUM FROM BOS
           WRITE DOKUM FROM BAS2   WRITE DOKUM FROM BAS3.
           WRITE DOKUM FROM BAS4   WRITE DOKUM FROM BAS5.
      *    IF F-CINS2 = 1   WRITE DOKUM FROM BAS51.
      *    IF F-CINS2 = 2   WRITE DOKUM FROM BAS52.
           WRITE DOKUM FROM BOS   WRITE DOKUM FROM BOS
           WRITE DOKUM FROM BOS   WRITE DOKUM FROM BOS
           ADD 16 TO SATIR-SAY.
      *    ACCEPT BAS8 LINE 15 POSITION 1 UPDATE reverse
       F-YAZ.
           MOVE HES-KOD-ANA2 TO HESAP-NO.
           MOVE 0 TO M  T-OKS.
           PERFORM SATIR-AKTAR THRU SATIR-YAZ.
       TOPLAM-SATIRI-YAZIM.
           MOVE SPACES   TO SATIR.
           MOVE T-KDVLI      TO Z-TOP-MIKTAR
           MOVE T-OKS TO Z-OKS4
           MOVE "                TOPLAM : " TO Z-ACIKLA.
           MOVE 1 TO J.          INITIALIZE  BAS16 BAS17 I
           COMPUTE GEN-TOPLAM = T-KDVLI + T-OKS
           MOVE GEN-TOPLAM TO Z-GENEL-TOPLAM
           WRITE DOKUM FROM CIZ1.

           COMPUTE BB = 22 - SATIR-SAY.   PERFORM BOS BB TIMES.
      *    ACCEPT GENEL-SATIR LINE 15 POSITION 1 UPDATE reverse
      *    WRITE DOKUM FROM CIZ1.
           WRITE DOKUM FROM TOP-SATIR.      WRITE DOKUM FROM KDV-SATIR.
           WRITE DOKUM FROM GENEL-SATIR.
      *    WRITE DOKUM FROM CIZ1. 
*******************
           MOVE GEN-TOPLAM TO SAYI        MOVE SAYI   TO SAY1.
           MOVE SPACES TO YAZI 
      *    PERFORM HARF-YAZ THRU YAZIM-SON2.
****************
           WRITE DOKUM FROM YAZI.
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
      *    WRITE DOKUM FROM BAS17.  WRITE DOKUM FROM BAS16.
      *    WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
      *    ADD 12 TO SATIR-SAY
      *    COMPUTE BB = 58 - SATIR-SAY.   PERFORM BOS BB TIMES.
       AMB-VARMI.
           DISPLAY " " LINE 25 ERASE EOS
            "  FATURA YAZICI DôKöMö BòTTò  ! Enter'a Basçnçz. "
            LINE 25 POSITION 25   REVERSE.
           CLOSE PRIN 
           ACCEPT CEV LINE 25 POSITION 54
           DISPLAY " " LINE 25 ERASE EOS    MOVE 0 TO YO  GO ZEMIN.

       SATIR-AKTAR.
           ADD 1 TO M
           IF HESAPNO(M) = SPACES   GO SATIR-YAZ.
           MOVE YACIKLA     TO Z-ACIKLA.
           MOVE HESAPNO(M)  TO HESAP-NO  Z-HESAP-KOD-H
           PERFORM K-HESAP  THRU K-HESAP1
           MOVE KDVLI(M)   TO Z-KDVLI2   MOVE MIKTAR(M) TO Z-ADET
           MOVE K-KDVLI(M) TO ZT-KDVLI
      *    IF KDV-DAH(M) = "E" OR "e"
      *     COMPUTE OKS(M) ROUNDED = KDVLI(M) * MIKTAR(M)
      *         / (100 + KDV-ORAN1(M) ) * KDV-ORAN1(M)
      *     COMPUTE KDVSIZ(M) = KDVLI(M) * MIKTAR(M) - OKS(M)
      *     COMPUTE K-KDVLI(M) = KDVLI(M) * MIKTAR(M)
      *      DISPLAY MIKTAR(M) LINE 1 POSITION 22 REVERSE
      *          OKS(M) LINE 2 POSITION 22 REVERSE
      *               KDVLI(M) LINE 3 POSITION 22 REVERSE
      *           KDV-ORAN1(M) LINE 4 POSITION 22 REVERSE
      *      ACCEPT K-KDVLI(M) LINE 5 POSITION 22 UPDATE REVERSE 
      *               ELSE
      *     MOVE KDVLI(M) TO KDVSIZ(M)
      *     COMPUTE OKS(M) ROUNDED = KDVLI(M) * MIKTAR(M)
      *          / 100 * KDV-ORAN1(M)
      *     COMPUTE K-KDVLI(M) = KDVLI(M) * MIKTAR(M) +
      *         OKS(M).
           ADD   KDVSIZ(M)     TO T-KDVLI
           ADD   OKS(M) TO T-OKS
           WRITE DOKUM FROM SATIR.      ADD 1 TO SATIR-SAY
           GO SATIR-AKTAR.
       SATIR-YAZ.

      *
      *                Y  A  Z  I  C  I
      *
       AYAZICI.
           MOVE 0 TO AMB YO.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
            "          Yazçcç Hazçrsa <ENTER>' a Basçn ..        "
              LINE 25 POSITION 2 REVERSE BLINK CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 52 UPDATE reverse
              ON EXCEPTION YO   DISPLAY " " LINE 25 ERASE EOS
              MOVE 1 TO  L     GO SONLAMA.
           DISPLAY " " LINE 25 ERASE EOS
           OPEN OUTPUT PRIN.
       ATES-YAZ2.
      *    MOVE 1 TO K.      MOVE 0 TO KDVLI(15) KDVSIZ(15) SAYI3(15).
      *    PERFORM ALT-TOPLAM 18 TIMES.
           INITIALIZE HESAP-SIRA SATIR-SAY T-KDVSIZ T-KDVLI.
           MOVE 1 TO K LALE BSAYAC.

      *    OPEN INPUT BOYA.
      *     MOVE YAPRAK1 TO YAPRAK    MOVE F-CINS2 TO F-CINS.
      *    START BOYA KEY NOT LESS THAN BOYA-KEY INVALID KEY
      *          INITIALIZE E-TARIH ASAYI    CLOSE BOYA   GO ACIL2.
       AS-AKTAR.
           INITIALIZE HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
                          ISLEM-KOD-H Z-ACIKLA YACIKLA.
      *    READ BOYA NEXT AT END  GO S-YAZ.
      *    DISPLAY HES-KOD-ANA  LINE 6 REVERSE
      *    DISPLAY YAPRAK LINE 7 REVERSE
      *    ACCEPT H-CINS LINE 8 UPDATE REVERSE NO BEEP
      *    IF LALE = 1   MOVE HES-KOD-ANA TO HES-KOD-ANA2.
      *    IF YAPRAK = YAPRAK1  AND  F-CINS = F-CINS2
      *          NEXT SENTENCE    ELSE   GO S-YAZ.
      *    DISPLAY F-CINS   LINE 11  REVERSE
      *    DISPLAY YKKDVLI1  LINE 30  REVERSE
      *           YKKDVSIZ  LINE 26  REVERSE
      *    ACCEPT HESAP-SIRA-YAZ LINE 14 UPDATE REVERSE NO BEEP
       AS-YAZ.
      *     CLOSE BOYA.

       AKOPYA-YAZ2.
      *     PERFORM TES-YAZ THRU TOPLAM-SATIRI-YAZIM NUSHA TIMES.
      *     GO AMB-VARMI2.
       TES-YAZ2.
      *     MOVE YAPRAK1 TO Z-YAPRAK.
           MOVE S-SIRA-NO1 TO Z-YEV-NO
           MOVE S-AD   TO Z-SICIL-ADI
      *    MOVE S-SOY  TO Z-SICIL-SOY
           MOVE ADRES1 TO Z-ADRES     MOVE ADRES2 TO Z-ADRES2
      *    WRITE DOKUM FROM BOS WRITE DOKUM FROM BOS.
      *    WRITE DOKUM FROM BOS WRITE DOKUM FROM BOS
      *    WRITE DOKUM FROM BOS WRITE DOKUM FROM BOS
      *    WRITE DOKUM FROM BOS    WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM ABAS1. WRITE DOKUM FROM BOS
           WRITE DOKUM FROM BOS    WRITE DOKUM FROM BOS
           WRITE DOKUM FROM ABAS2.
           WRITE DOKUM FROM ABAS3.     WRITE DOKUM FROM ABAS4.
      *    IF F-CINS2 = 1  WRITE DOKUM FROM BAS51.
      *    IF F-CINS2 = 2  WRITE DOKUM FROM BAS52.
           WRITE DOKUM FROM BOS.  WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM BOS   WRITE DOKUM FROM BOS 
           WRITE DOKUM FROM BOS   ADD 16 TO SATIR-SAY.
      *    ACCEPT BAS8 LINE 15 POSITION 1 UPDATE reverse
       F-YAZ2.
           MOVE HES-KOD-ANA2 TO HESAP-NO.
           INITIALIZE  M  T-OKS T-KDVLI
           PERFORM ASATIR-AKTAR THRU ASATIR-YAZ.
       TOPLAM-SATIRI-YAZIM2.
           MOVE SPACES   TO SATIR.
           MOVE T-KDVLI      TO Z-TOP-MIKTAR
           MOVE T-OKS TO Z-OKS4
           MOVE "                TOPLAM : " TO Z-ACIKLA.
           MOVE 1 TO J.          INITIALIZE  BAS16 BAS17 I
           COMPUTE GEN-TOPLAM = T-KDVLI + T-OKS
           MOVE GEN-TOPLAM TO Z-GENEL-TOPLAM
      *     WRITE DOKUM FROM CIZ1.
           COMPUTE BB = 22 - SATIR-SAY.   PERFORM BOS BB TIMES.
*******************
           MOVE GEN-TOPLAM TO SAYI        MOVE SAYI TO SAY1.
           MOVE SPACES TO YAZI 
      *     PERFORM HARF-YAZ THRU YAZIM-SON2.
           WRITE DOKUM FROM YAZI.
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
       AMB-VARMI2.
           DISPLAY " " LINE 25 ERASE EOS
            "    YAZICI DôKöMö BòTTò  ! " LINE 25 POSITION 25 REVERSE.
            CLOSE PRIN
           ACCEPT CEV LINE 25 POSITION 54
           DISPLAY " " LINE 25 ERASE EOS MOVE 0 TO YO SW SWW GO SONLAMA.
       ASATIR-AKTAR.
           ADD 1 TO M
           IF HESAPNO(M) = SPACES   GO ASATIR-YAZ.
           MOVE YACIKLA     TO Z-ACIKLA.
           MOVE HESAPNO(M)  TO HESAP-NO  Z-HESAP-KOD-H
           PERFORM K-HESAP  THRU K-HESAP1
           MOVE KDVLI(M)   TO Z-KDVLI2    MOVE MIKTAR(M) TO ZZ-ADET
           MOVE K-KDVLI(M) TO ZT-KDVLI

           ADD   K-KDVLI(M)    TO T-KDVLI
           ADD   OKS(M) TO T-OKS
           WRITE DOKUM FROM ASATIR.      ADD 1 TO SATIR-SAY
           GO ASATIR-AKTAR.
       ASATIR-YAZ.

**************
      *
      *        HESAP YAZ
      *
       HYAZICI.
           MOVE 0 TO AMB YO.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
            "Hesap iáin Yazçcç Hazçrsa <ENTER>' a Basçn ..     "
               LINE 25 POSITION 22 REVERSE CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 70 UPDATE reverse
              ON EXCEPTION YO   DISPLAY " " LINE 25 ERASE EOS
                MOVE 1 TO  L    GO SONLAMA.
           DISPLAY " " LINE 25 ERASE EOS
           OPEN OUTPUT PRIN.
       HTES-YAZ2.
      *    MOVE 1 TO K.  MOVE 0 TO KDVLI(15) KDVSIZ(15) SAYI3(15).
      *    PERFORM ALT-TOPLAM 18 TIMES.
           INITIALIZE HESAP-SIRA SATIR-SAY T-KDVSIZ T-KDVLI.
           MOVE 1 TO K LALE BSAYAC.
      *    OPEN INPUT BOYA.
      *     MOVE YAPRAK1 TO YAPRAK
      *     HZ-YAPRAK AZ-YAPRAK
      *     MOVE F-CINS2 TO F-CINS.
      *    START BOYA KEY NOT LESS THAN BOYA-KEY INVALID KEY
      *          INITIALIZE E-TARIH ASAYI    CLOSE BOYA   GO ACIL2.
       HS-AKTAR.
           MOVE SPACES TO HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
                          ISLEM-KOD-H Z-ACIKLA YACIKLA.
      *     READ BOYA NEXT AT END  GO S-YAZ.
      *    DISPLAY HES-KOD-ANA  LINE 6 REVERSE
      *    DISPLAY YAPRAK LINE 7 REVERSE
      *    ACCEPT H-CINS LINE 8 UPDATE REVERSE NO BEEP
      *    IF LALE = 1   MOVE HES-KOD-ANA TO HES-KOD-ANA2.
      *    IF YAPRAK = YAPRAK1  AND  F-CINS = F-CINS2
      *          NEXT SENTENCE    ELSE   GO S-YAZ.
      *    DISPLAY F-CINS   LINE 11  REVERSE
      *    DISPLAY YKKDVLI1  LINE 30  REVERSE
      *           YKKDVSIZ  LINE 26  REVERSE
      *    ACCEPT HESAP-SIRA-YAZ LINE 14 UPDATE REVERSE NO BEEP
       HS-YAZ.
      *     CLOSE BOYA.

       HKOPYA-YAZ2.
      *     PERFORM TES-YAZ THRU TOPLAM-SATIRI-YAZIM NUSHA TIMES.
      *     GO AMB-VARMI2.
       HES-YAZ2.
           MOVE YAPRAK1 TO Z-YAPRAK.   MOVE S-SIRA-NO1 TO Z-YEV-NO
           MOVE S-AD    TO Z-SICIL-ADI
           MOVE ADRES1  TO Z-ADRES     MOVE ADRES2 TO Z-ADRES2
           ACCEPT TIME-1 FROM TIME
           MOVE SAAT1 TO SAAT2     MOVE DAKIKA1 TO DAKIKA2
           MOVE SAAT2 TO HZ-SAAT2  MOVE DAKIKA2 TO HZ-DAKIKA2
           MOVE SAAT  TO HZ-SAAT   MOVE DAKIKA  TO HZ-DAKIKA 
           MOVE G-AD  TO HZ-GARSON.
           WRITE DOKUM FROM BOS    WRITE DOKUM FROM BOS
           WRITE DOKUM FROM HBAS4. WRITE DOKUM FROM HBAS5.
           WRITE DOKUM FROM BOS    WRITE DOKUM FROM HBAS1.
           WRITE DOKUM FROM BOS    WRITE DOKUM FROM BOS 
           ADD 8 TO SATIR-SAY.
      *    ACCEPT BAS8 LINE 15 POSITION 1 UPDATE reverse
       H-YAZ2.
           MOVE HES-KOD-ANA2 TO HESAP-NO.
           INITIALIZE  M  T-OKS T-KDVLI
           PERFORM HSATIR-AKTAR THRU HSATIR-YAZ.
       TOPLAM-SATIRI-YAZIMH.
           INITIALIZE SATIR.
           MOVE T-KDVLI      TO Z-TOP-MIKTAR
           MOVE T-OKS TO Z-OKS4 
           MOVE "                TOPLAM : " TO Z-ACIKLA.
           MOVE 1 TO J.          INITIALIZE  BAS16 BAS17 I
           COMPUTE GEN-TOPLAM = T-KDVLI
      *    COMPUTE GEN-TOPLAM = T-KDVLI + T-OKS
           MOVE GEN-TOPLAM TO HZ-GENEL-TOPLAM
           COMPUTE BB = 19 - SATIR-SAY.   PERFORM BOS BB TIMES.
      *    ACCEPT GENEL-SATIR LINE 15 POSITION 1 UPDATE reverse
           WRITE DOKUM FROM HGENEL-SATIR.
      *    WRITE DOKUM FROM CIZ1.
*******************
           MOVE GEN-TOPLAM TO SAYI  MOVE SAYI TO SAY1.
           MOVE SPACES TO YAZI
****************
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
       AMB-VARMIH.
           CLOSE PRIN .
           DISPLAY " " LINE 25 ERASE EOS
            " HESAP YAZICI DôKöMö BòTTò ! " LINE 25 POSITION 25 REVERSE.
           ACCEPT CEV LINE 25 POSITION 54
           DISPLAY " " LINE 25 ERASE EOS       MOVE 0 TO YO SW SWW
                    GO SONLAMA.

       HSATIR-AKTAR.
           ADD 1 TO M
           IF HESAPNO(M) = SPACES   GO HSATIR-YAZ.
           MOVE YACIKLA     TO Z-ACIKLA.
           MOVE HESAPNO(M)  TO HESAP-NO  Z-HESAP-KOD-H
           PERFORM K-HESAP  THRU K-HESAP1
           MOVE KDVLI(M)      TO HZ-KDVLI2   MOVE MIKTAR(M) TO HZ-ADET
           MOVE K-KDVLI(M)    TO HZT-KDVLI
           ADD  K-KDVLI(M)    TO T-KDVLI 
           ADD  OKS(M) TO T-OKS
           WRITE DOKUM FROM HSATIR.    ADD 1 TO SATIR-SAY
           GO HSATIR-AKTAR.
       HSATIR-YAZ.
*************
       SATIR-YAZ2.
           PERFORM SATIR-AKTAR.
           ADD KDVLI(K) TO KDVLI(15)    ADD KDVSIZ(K) TO KDVSIZ(15)
           ADD 1 TO K.

       F2.
      *    READ BOYAYAZ RECORD KEY  HESAP-SIRA-YAZ  INVALID KEY
      *      MOVE KKDVLI1      TO Z-KDVLI2   YKKDVLI1
      *      MOVE KKDVSIZ     TO Z-KDVSIZ2 YKKDVSIZ
               WRITE FIS-KAY-YAZ   GO FF2.
      *    ADD KKDVLI1  TO  YKKDVLI1
      *    ADD KKDVSIZ  TO  YKKDVSIZ
           REWRITE FIS-KAY-YAZ INVALID KEY  WRITE FIS-KAY-YAZ.
       FF2.

       KONTROL.
      *    COMPUTE KON-SAYI3 = KDVLI(K) * KDVSIZ(K).
       KONTROL2.
      *    IF KDVLI(K) < KON-KDVLI1 DISPLAY
      *       " H A T A (Toplamç DÅzelt) " LINE 4 POSITION 30 BLINK 
      *       REVERSE
      *      MOVE KON-KDVLI1 TO KDVLI(K) KKDVLI1
      *        ELSE  DISPLAY
      *         "                          " LINE 4 POSITION 30.
       BOS.
           WRITE DOKUM FROM BOS.

       KONTROL3.
           IF KDVLI(K) = 0
              COMPUTE KDVLI(K) = KDVSIZ(K) + SAYI3(K)
              MOVE KDVLI(K) TO Z-KDVLI(K)
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 51 LOW.
           IF SAYI3(K) NOT = 0 AND KDVLI(K) NOT = 0 AND KDVSIZ(K) = 0
              COMPUTE KDVSIZ(K) = KDVLI(K) - SAYI3(K)
      *        MOVE KDVSIZ(K) TO Z-KDVSIZ(K)   MOVE SAYI3(K) TO DEG3(K)
              DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69 LOW.

      *    IF SAYI3(K) = 0 AND YO = 25
      *      MOVE 0 TO SAYI3(K) DEG3(K)
      *      DISPLAY DEG3(K) LINE K1 POSITION 34 LOW.
      *       NEXT SENTENCE
      *       ELSE

            IF SAYI3(K) = 0 AND KDVLI(K) NOT = 0 
              COMPUTE SAYI3(K) = KDVLI(K) - KDVSIZ(K)      END-IF.
           IF KDVSIZ(K) NOT = 0 AND KDVLI(K) NOT = 0 AND SAYI3(K) = 0
              COMPUTE SAYI3(K) = KDVLI(K) - KDVSIZ(K)
      *       MOVE SAYI3(K) TO DEG3(K)
      *       DISPLAY DEG3(K) LINE K1 POSITION 24 LOW.
           IF KDVSIZ(K) NOT = 0 AND KDVLI(K) NOT = 0
                     AND SAYI3(K) NOT = 0
              COMPUTE KDVLI(K) = KDVSIZ(K) + SAYI3(K)
              COMPUTE SAYI3(K) = KDVLI(K) - KDVSIZ(K)
              MOVE KDVLI(K) TO Z-KDVLI(K)
      *       MOVE SAYI3(K) TO DEG3(K) KSAYI3
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 51  LOW
      *       DISPLAY DEG3(K) LINE K1 POSITION 24 LOW
      *        COMPUTE KDVSIZ(K) = KDVLI(K) - SAYI3(K)
              MOVE KDVSIZ(K) TO Z-KDVSIZ(K)    
              DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW.
       KONTROL4.
           IF KDVSIZ(K) NOT = 0 AND KDVLI(K) NOT = 0
                  AND SAYI3(K) NOT = 0  
              COMPUTE KDVLI(K) = KDVSIZ(K) + SAYI3(K)
              MOVE KDVLI(K) TO Z-KDVLI(K)
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 1 LOW.
           IF KDVSIZ(K) NOT = 0 AND KDVLI(K) NOT = 0
                    AND SAYI3(K) NOT = 0  
              COMPUTE KDVLI(K) = KDVSIZ(K) + SAYI3(K)
              COMPUTE SAYI3(K) = KDVLI(K) - KDVSIZ(K)
              MOVE KDVLI(K) TO Z-KDVLI(K)
      *       MOVE SAYI3(K) TO DEG3(K) KSAYI3
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 1  LOW
      *       DISPLAY DEG3(K) LINE K1 POSITION 24 LOW
      *        COMPUTE KDVSIZ(K) = KDVLI(K) - SAYI3(K)
              MOVE KDVSIZ(K) TO Z-KDVSIZ(K)    
              DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW.
      *      ELSE
      *       COMPUTE KDVSIZ(K) = KDVLI(K) - SAYI3(K)
      *       MOVE KDVSIZ(K) TO Z-KDVSIZ(K)
      *       DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW.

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
      *    OPEN I-O BOYA.
      *    MOVE YAPRAK1 TO YAPRAK    
           MOVE Y-SAYAC(K)  TO BSAYAC.
      *    MOVE F-CINS2  TO F-CINS.
      *    READ BOYA RECORD KEY BOYA-KEY INVALID KEY  CLOSE BOYA  GO ZEMIN.
       SILX.
      *    DELETE BOYA INVALID KEY  GO KAY6.
           ADD 1 TO BSAYAC.
           GO SILX.
       KAY6.
      *    CLOSE BOYA. 

      *    OPEN I-O BOYA.
           COMPUTE K4 = K + 1.
       S-KAY.
           COMPUTE K = K4 - 1           MOVE K TO BSAYAC
           IF K4 > SON-SAYAC   GO S-KAY2.
      *     DISPLAY K4 LINE 14 POSITION 1 REVERSE
      *     ACCEPT  K  LINE 15 POSITION 1 REVERSE UPDATE NO BEEP
           MOVE S-SIRA-NO1   TO S-SIRA-NO.
      *    MOVE F-CINS2      TO F-CINS   
           MOVE KDVLI(K4)    TO KKDVLI1   KDVLI(K)   Z-KDVLI(K).
           MOVE KDVSIZ(K4)   TO KKDVSIZ  KDVSIZ(K) Z-KDVSIZ(K).
           MOVE HESAPNO(K4)  TO ISLEM-KOD ISLEM-KOD-H HESAPNO(K)
      *    MOVE ACIKLAMA(K4) TO ACIKLA   ACIKLAMA(K).
           WRITE BOYA-KAY
      *          INVALID KEY WRITE BOYA-KAY.
           ADD 1 TO K4
           GO S-KAY.

      *    ACCEPT HESAP-SIRA LINE 10 POSITION 1 REVERSE UPDATE NO BEEP
      *    IF Y-SAYAC(K) = 0  MOVE K TO BSAYAC  ELSE
      *                       MOVE Y-SAYAC(K) TO BSAYAC.
       S-KAY2.
      *    CLOSE BOYA. 

           INITIALIZE KDVLI(K4) Z-KDVLI(K4) KDVSIZ(K4) Z-KDVSIZ(K4) 
              HESAPNO(K4) HESAPNO(K4) ACIKLAMA(K4)  ACIKLAMA(K4).

      *    OPEN I-O BOYA.
      *    MOVE YAPRAK1   TO YAPRAK
      *    MOVE SON-SAYAC TO BSAYAC.
      *    MOVE F-CINS2   TO F-CINS.
      *    READ BOYA RECORD KEY BOYA-KEY INVALID KEY  CLOSE BOYA  GO ZEMIN.
      *SILX2.
      *    DELETE BOYA INVALID KEY CLOSE BOYA PERFORM HATA-I GO ZEMIN.
      *    DISPLAY SON-SAYAC LINE 14 POSITION 1 REVERSE 
      *    ACCEPT  BSAYAC LINE 15 POSITION 1 REVERSE UPDATE NO BEEP
      *    CLOSE BOYA. 
           PERFORM AC THRU ACIL2.
           GO SONLAMA.
 
      *
      *                   HESAP  PLANI  LòSTESò     
      *
       HESAP-LISTE.
           MOVE J TO JJ        INITIALIZE J D-ADI.
           DISPLAY " " LINE 25 ERASE EOS.       MOVE 2 TO SAT.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY
            " Boya Kod     Boya Adç              Fiyat        KDV  Dhl"
               LINE 2 POSITION 24 REVERSE CONTROL CONTROL-VALUE.
           OPEN INPUT HES-NO.
           IF HA = "35"   DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "   òülem Planç Yok. Tançmlayçnçz !!!.  <ENTER> òleri "
              LINE 15 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
                 ACCEPT CEV LINE 5 POSITION 12  CLOSE HES-NO  GO SON.
           if YO = 10        MOVE HESAPNO(K) TO HESAP-NO
             MOVE 4 TO N1    MOVE 1 TO N    MOVE 2 TO SAT    MOVE 0 TO J
             MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
             START HES-NO KEY NOT LESS THAN HESAP-NO INVALID KEY
               CLOSE HES-NO    PERFORM HATA-I   PERFORM SAG-TARAF
               MOVE 0 TO SW    GO SONLA.
           IF YO = 9  MOVE 1 TO N   MOVE HESAPNOA(K) TO HESAP-ADI ADI
              MOVE 2 TO SAT  MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY 
               CLOSE HES-NO  PERFORM HATA-I    PERFORM SAG-TARAF
               MOVE 0 TO SW YO            GO SONLA.
           IF ADA = 4       MOVE HESAPNOA(K) TO HESAP-ADI ADI
              MOVE 1 TO N   MOVE 2 TO SAT       MOVE 0 TO J
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
                CLOSE HES-NO  PERFORM HATA-I    PERFORM SAG-TARAF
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
           MOVE kdv-DAHIL TO KDV-DAH2(J)
      *    MOVE KDV-ORAN  TO KDV-ORAN3(J) ZKDV-ORAN3(J)
           DIVIDE H-FIYAT BY 1000000 GIVING Z-FIYAT(J).
           DIVIDE FIYAT2  BY 1000000 GIVING Z-FIYAT2(J).
           DIVIDE FIYAT3  BY 1000000 GIVING Z-FIYAT3(J).
           GO F-OKU2.
       FON2.
           ADD 1 TO SAT J.
           IF HESS-NO(J) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY 
            "≥                                                        "
                     LINE SAT POSITION 24 LOW
                     HESS-NO(J) LINE SAT POSITION 25 LOW
                     DIZ-ADI(J) LINE SAT POSITION 38 LOW 
                     Z-FIYAT(J) LINE SAT POSITION 52 LOW 
                    Z-FIYAT2(J) LINE SAT POSITION 59 LOW 
                    Z-FIYAT3(J) LINE SAT POSITION 66 LOW 
                    KDV-DAH2(J) LINE SAT POSITION 80 LOW.
        GIRA1.
           IF SAT > 23              DISPLAY 
            "Yîn ve Page Tuü.Kullan,     <Enter> Seá                  "
                LINE 25 POSITION 39 REVERSE   MOVE 3 TO SAT    GO FAK.
           IF HESS-NO(J) = 0        ADD 1 TO SAT    DISPLAY
            "≥                                                        "
             LINE SAT POSITION 24 low      ADD 1 TO SAT      DISPLAY
            "Yîn ve Page Tuü.Kullan,     <Enter> Seá                  "
             LINE SAT POSITION 24 REVERSE   MOVE 3 TO SAT    GO FAK.
           GO FON2.
        FAK.
           MOVE J TO S-SON  ADD 1 TO S-SON  SUBTRACT 1 FROM J GIVING JJJ
           MOVE 1 TO N J    MOVE 22 TO SONA SONZ.
           COMPUTE SON-1  = SONA - 1.
           COMPUTE SONZ-1 = SONZ - 1.    MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.    MOVE 0 TO N1.
       F3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE N1 = N + 2.
       F12.
           MOVE 0 TO SW YO
           DISPLAY DIZ-ADI(J) LINE N1 POSITION 38 REVERSE
              CONTROL CONTROL-VALUE 
            Z-FIYAT(J) LINE N1 POSITION 52 REVERSE CONTROL CONTROL-VALUE
           Z-FIYAT2(J) LINE N1 POSITION 59 REVERSE CONTROL CONTROL-VALUE
           Z-FIYAT3(J) LINE N1 POSITION 66 REVERSE CONTROL CONTROL-VALUE
      *    ZKDV-ORAN3(J) LINE N1 POSITION 74 REVERSE CONTROL
      *        CONTROL-VALUE
           KDV-DAH2(J) LINE N1 POSITION 80 REVERSE CONTROL CONTROL-VALUE
           ACCEPT HESS-NO(J) LINE N1 POSITION 25 UPDATE REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
             DISPLAY HESS-NO(J) LINE N1 POSITION 25 LOW
                     DIZ-ADI(J) LINE N1 POSITION 38 LOW
                     Z-FIYAT(J) LINE N1 POSITION 52 LOW
                    Z-FIYAT2(J) LINE N1 POSITION 59 LOW 
                    Z-FIYAT3(J) LINE N1 POSITION 66 LOW 
      *           ZKDV-ORAN3(J) LINE N1 POSITION 74 LOW
                    KDV-DAH2(J) LINE N1 POSITION 80 LOW  GO FAAA2.
           MOVE KDV-DAH2(J) TO KDV-DAH(K)
           MOVE HESS-NO(J) TO HESAP-NO2 HESAP3 HESAPNO(K) ISLEM-KOD
           MOVE DIZ-ADI(J) TO HESAP-ADI HESAP-ADI1 Z-HESAP-ADI
                Z-HESAP-ADI2   HESAPNOA(K)
      *    MOVE KDV-ORAN3(J) TO KDV-ORAN1(K)
           MOVE 2 TO SATI.            PERFORM SAG-TARAF
      *    accept HESAP-NO2   LINE K1 POSITION 1 LOW UPDATE
      *    DISPLAY YH-NO(J)   LINE K1 POSITION 7 LOW
           DISPLAY HESAPNO(K) LINE K1 POSITION 12 LOW
           DISPLAY HESAPNOA(K) LINE K1 POSITION 22.
           MOVE 0 TO SW YO      MOVE JJ TO J
           GO Z1.

       FAAA2.
      *          52(14) Yukarç, 53(22) Aüaßç
           IF AAAA = 1 AND SW = 27   MOVE 2 TO SATI
              PERFORM SAG-TARAF      MOVE 0 TO SW       GO SAGA.
      *       DISPLAY HESAP-ADI LINE K1 POSITION 58 LOW
           IF SW = 27  MOVE 2 TO SATI PERFORM SAG-TARAF MOVE 0 TO SW YO
              MOVE JJ TO J       MOVE 0 TO SW YO        GO SAGA.
           IF SW = 53 AND HESS-NO(J) = SPACES   GO F3.
           IF SW = 13 AND HESS-NO(J) = SPACES   MOVE 2 TO SATI
              MOVE 0 TO SW YO   GO SAGA.
           IF SW = 67  GO FYUK-PEC2.
           IF SW = 68  GO FAS-PEC2.
           IF SW = 52 AND N1 = 3 AND J NOT = 1 MOVE 2 TO SAT
              SUBTRACT 1 FROM J GIVING T       MOVE T TO J
              PERFORM YUK 22 TIMES             MOVE T TO J    GO F3.
           IF SW = 52  GO FYUKARI2.
           IF SW = 53  AND  N1 = 24  MOVE 2 TO SAT
            SUBTRACT SATIR-SAYISI FROM J   PERFORM FON2 22 TIMES  GO F3.
           IF SW = 53  GO FASAGI2.
           IF SW = 13  MOVE 2 TO SATI          PERFORM SAG-TARAF
              MOVE HESS-NO(J) TO HESAP-NO2 HESAP-NO
              DISPLAY HESAP-NO2 LINE K1 POSITION 1 LOW
                      HESAP-ADI LINE K1 POSITION 25    GO SAGA.
           GO F12.
**************
       FYUK-PEC2.
           IF J < 23                MOVE 2 TO SAT N   MOVE 1 TO T J
              PERFORM YUK 22 TIMES  MOVE T TO J  MOVE 1 TO N  GO F3.
           MOVE 2 TO SAT N   SUBTRACT 22 FROM J GIVING T    MOVE T TO J
           PERFORM YUK 22 TIMES  MOVE T TO J  MOVE 1 TO N       GO F3.
       FAS-PEC2.
           MOVE 2 TO SAT   MOVE J TO T       MOVE S-SON TO J 
           PERFORM YUK 22 TIMES
           ADD 22 TO T     MOVE 0 TO SW YO   MOVE T TO J       GO F3.
       FASAGI2.
           IF N > SON-1   MOVE SONA TO N   ELSE    ADD 1 TO N J.
           GO F3.
       FYUKARI2.
           IF N < 2       MOVE 1 TO N      ELSE    SUBTRACT 1 FROM N J.
           GO F3.
       FYUKARI.
           MOVE J TO J2.       ADD 22 TO J2
           IF HESS-NO(J2) = SPACES   GO F12.
       YUK.
           ADD 1 TO SAT.
           IF HESS-NO(J) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥                                         "
                        LINE SAT POSITION 29 LOW
             HESS-NO(J) LINE SAT POSITION 30 LOW
             DIZ-ADI(J) LINE SAT POSITION 43 LOW.
           ADD 1 TO J.      MOVE J TO S-SON.
      *
      *  SIRA NO SIRALAMA
      *
       SIRA-NO.
           IF NEY = 4  AND  S-AD = SPACES     MOVE "A" TO S-AD.
           DISPLAY " " LINE 25 ERASE EOS.
           MOVE 2 TO SAT.      MOVE 0 TO J GEL.
      *    INITIALIZE  ZSEC.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY "CariKod   Adç                                 "
               LINE 2 POSITION 35 REVERSE CONTROL CONTROL-VALUE
           OPEN INPUT SICIL.
           IF YO = 9 MOVE 1 TO KKK     MOVE S-SIRA-NO1 TO S-AD
              START SICIL KEY NOT LESS THAN S-AD INVALID KEY
                    CLOSE SICIL  PERFORM HATA   GO ZEMIN.
           IF YO = 8   MOVE 1 TO KKK   MOVE  S-SIRA-NO1 TO S-SOY
               START SICIL KEY NOT LESS THAN S-SOY INVALID KEY
                     CLOSE SICIL   PERFORM HATA   GO ZEMIN.
           IF YO = 10  MOVE 0 TO S-SIRA-NO 
              START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY
                    CLOSE SICIL   PERFORM HATA   GO ZEMIN.
           MOVE 0 TO YO.
       SI-OKU2.
           READ SICIL NEXT AT END   MOVE 0 TO J   CLOSE SICIL   GO SON2.
      *    IF NEY = 4 MOVE S-AD TO ADI-K
      *       IF AAA(1) NOT = KARSILAS(1) MOVE 1 TO J CLOSE SICIL
      *                  GO SON2.
      *    IF NEY = 5 MOVE S-SOY TO ADI-K
      *       IF AAA(1) NOT = KARSILAS(1) MOVE 1 TO J CLOSE SICIL
      *                 GO SON2.
           IF S-AD = SPACES GO SI-OKU2.
           ADD 1 TO J.
           IF J > 2600   CLOSE SICIL  MOVE 0 TO J   GO SON2.
           MOVE S-SIRA-NO TO DEG1(J).
           MOVE S-SOY     TO DIZ-SOY(J).  MOVE S-AD TO DIZ-ADI(J).
           GO SI-OKU2.
       SON2.
           ADD 1 TO SAT J.
           IF DEG1(J) = SPACES
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY
            "≤                                             "
                        LINE SAT POSITION 35 LOW CONTROL CONTROL-VALUE
                DEG1(J) LINE SAT POSITION 36 LOW CONTROL CONTROL-VALUE
             DIZ-ADI(J) LINE SAT POSITION 45 LOW CONTROL CONTROL-VALUE 
             DIZ-SOY(J) LINE SAT POSITION 58 LOW CONTROL CONTROL-VALUE.
       SIRA1.
           IF SAT > 23           DISPLAY
            " Yîn ve Page Tuülarçnç Kullançn,<Enter>_ Seá "
                 LINE 25 POSITION 35 REVERSE
                  CONTROL CONTROL-VALUE MOVE 3 TO SAT     GO AK.

           IF DEG1(J) = 0    ADD 1 TO SAT           DISPLAY
             "≤                                            "
                LINE SAT POSITION 35 LOW CONTROL CONTROL-VALUE
                 ADD 1 TO SAT
             DISPLAY " Yîn ve Page Tuülarçnç Kullançn,<Enter>_ Seá "
                LINE SAT POSITION 35 REVERSE CONTROL CONTROL-VALUE
                 MOVE 3 TO SAT    GO AK.
           GO SON2.
        AK.
           MOVE J TO S-SON.     ADD 1 TO S-SON.
           SUBTRACT 1 FROM J GIVING JJJ SSS.
           MOVE 1 TO KKK J.            MOVE 22 TO SON5 SONZ.
           COMPUTE SON-1  = SON5 - 1.
           COMPUTE SONZ-1 = SONZ - 1.  MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.  MOVE 0 TO K1.
       Z3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE K1 = KKK + 2.
       12.
           IF J < 1  MOVE 1 TO J  GO Z3.
           MOVE 0 TO SW.
           DISPLAY
            DIZ-ADI(J) LINE K1 POSITION 45 REVERSE CONTROL CONTROL-VALUE
           ACCEPT DEG1(J) LINE K1 POSITION 36 UPDATE REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
             MOVE DEG1(J) TO S-SIRA-NO S-SIRA-NO1
             DISPLAY DEG1(J) LINE K1 POSITION 36 LOW
             DIZ-ADI(J) LINE K1 POSITION 45 low CONTROL CONTROL-VALUE
             GO AAA2.
           PERFORM SAG-TARAF          PERFORM BASLIKZ.
      *     MOVE 1 TO KK    PERFORM GORUNTUZ SATIR-SAYISI TIMES
           MOVE DEG1(J) TO S-SIRA-NO S-SIRA-NO1
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY
            S-SIRA-NO1 LINE 1 POSITION 12 LOW CONTROL CONTROL-VALUE
      *           S-AD LINE 1 POSITION 35 LOW CONTROL CONTROL-VALUE
      *        VER-DAI LINE 2 POSITION 14 LOW CONTROL CONTROL-VALUE
      *         ADRES1 LINE 2 POSITION 48 LOW CONTROL CONTROL-VALUE.
           GO SICIL-OKU.
       AAA2.
      *      52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27  PERFORM SAG-TARAF  MOVE 0 TO SW  GO S-KOD.
      *    IF SW = 53 AND DEG1(J) = 0  GO Z3.
           IF SW = 13  AND DEG1(J) = 0  MOVE 0 TO SW     GO ZEMIN.
           IF SW = 67  GO YUK-PEC2.
           IF SW = 68  GO AS-PEC2.
           IF SW = 52  AND K1 = 3 AND J NOT = 1  MOVE 2 TO SAT
              SUBTRACT 1 FROM J GIVING T         MOVE T TO J
              PERFORM YUK3 22 TIMES     MOVE T TO J     GO Z3.
      *    IF SW = 52 AND DEG1(J) = SPACES GO Z3.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 AND K1 = 24  MOVE 2 TO SAT
             SUBTRACT SATIR-SAYISI FROM J  PERFORM SON2 22 TIMES  GO Z3.
           IF SW = 53    GO ASAGI2.
           IF SW = 13    PERFORM SAG-TARAF
              MOVE S-SIRA-NO TO YAPRAK1 Z-YAPRAK 
              DISPLAY Z-YAPRAK  LINE 4 POSITION 22 LOW  GO SICIL-OKU.
       YUK-PEC2.
           IF J < 23 MOVE 2 TO SAT KKK MOVE 1 TO T J
            PERFORM YUK3 22 TIMES   MOVE T TO J    MOVE 1 TO KKK  GO Z3.
           MOVE 2 TO SAT KKK   SUBTRACT 22 FROM J GIVING T   MOVE T TO J
           PERFORM YUK3 22 TIMES  MOVE T TO J   MOVE 1 TO KKK     GO Z3.
       AS-PEC2.
           MOVE 2 TO SAT.         MOVE J TO T      MOVE S-SON TO J 
           PERFORM YUK3 22 TIMES  ADD 22 TO T      MOVE 0 TO SW.
           MOVE T TO J            GO Z3.
       YUK3.
           ADD 1 TO SAT.
           IF DEG1(J) = SPACES 
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY "≤ " LINE SAT POSITION 35 LOW CONTROL CONTROL-VALUE 
                DEG1(J) LINE SAT POSITION 36 LOW CONTROL CONTROL-VALUE
             DIZ-ADI(J) LINE SAT POSITION 45 CONTROL CONTROL-VALUE
             DIZ-SOY(J) LINE SAT POSITION 58 LOW CONTROL CONTROL-VALUE.
           ADD 1 TO J.        MOVE J TO S-SON.
       ASAGI2.
           IF KKK > SON-1 MOVE SON5 TO KKK    ELSE      ADD 1 TO KKK J.
           GO Z3.
       YUKARI2.
           IF KKK < 2  MOVE 1 TO KKK   ELSE   SUBTRACT 1 FROM KKK J.
           GO Z3.

      *
      *    GARSON SIRALAMA
      *
       GARSON-NO.
           IF NEY = 4 AND S-AD  = SPACES   MOVE "A" TO S-AD.
           DISPLAY " " LINE 25 ERASE EOS. INITIALIZE D-ADI
           MOVE 2 TO SAT.      MOVE 0 TO J GEL SW YO.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY    "Personel  Adç                       "
              LINE 2 POSITION 45 REVERSE CONTROL CONTROL-VALUE    
           OPEN INPUT GARSON.
           IF NEY = 4 OR SW = 9
              MOVE 1 TO KKK   MOVE G-AD TO ADI     INITIALIZE G-SIRA-NO
              START GARSON KEY NOT LESS THAN G-AD INVALID KEY
                    CLOSE GARSON  PERFORM HATA    GO ZEMIN.
      *     IF NEY = 5             MOVE 1 TO KKK
      *        MOVE S-SOY TO ADI   PERFORM BUYUK 18 TIMES
      *        MOVE ADI TO S-SOY   MOVE 2 TO SAT   MOVE 0 TO J
      *       MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
      *        START GARSON KEY NOT LESS THAN S-SOY INVALID KEY
      *              CLOSE GARSON   PERFORM HATA   GO ZEMIN.
           IF NEY = 3
              START GARSON KEY NOT LESS THAN G-SIRA-NO INVALID KEY
                    CLOSE GARSON   PERFORM HATA   GO ZEMIN.
       GI-OKU2.
           READ GARSON NEXT AT END   MOVE 0 TO J  CLOSE GARSON GO GON2.
           ADD 1 TO J.
           IF J > 2600  CLOSE GARSON MOVE 0 TO J  GO GON2.
           MOVE G-SIRA-NO  TO DEG1(J)     MOVE G-AD  TO DIZ-ADI(J).
           GO GI-OKU2.
       GON2.
           ADD 1 TO SAT J.
           IF DEG1(J) = SPACES
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY  "≤                                   "
                        LINE SAT POSITION 45 LOW CONTROL CONTROL-VALUE
                DEG1(J) LINE SAT POSITION 46 LOW CONTROL CONTROL-VALUE
             DIZ-ADI(J) LINE SAT POSITION 55 LOW CONTROL CONTROL-VALUE.
       GIRA1.
           IF SAT > 23  DISPLAY  "Yîn ve Page Tuü.Kullan, <Enter> Seá "
              LINE 25 POSITION 45 REVERSE  CONTROL CONTROL-VALUE 
                MOVE 3 TO SAT     GO GK.
           IF DEG1(J) = 0    ADD 1 TO SAT
              DISPLAY  "≤                                   "
                LINE SAT POSITION 45 LOW CONTROL CONTROL-VALUE
                 ADD  1 TO SAT
              DISPLAY  "Yîn ve Page Tuü.Kullan, <Enter> Seá "
                LINE SAT POSITION 45 REVERSE CONTROL CONTROL-VALUE
                 MOVE 3 TO SAT    GO AK.
           GO GON2.
        GK.
           MOVE J TO S-SON.     ADD 1 TO S-SON.
           SUBTRACT 1 FROM J GIVING JJJ SSS.
           MOVE 1 TO KKK J .     MOVE 22 TO SON5 SONZ.
           COMPUTE SON-1  = SON5 - 1.
           COMPUTE SONZ-1 = SONZ - 1.  MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.  MOVE 0 TO G1.
       G3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE G1 = KKK + 2.
       G2.
           IF J < 1  MOVE 1 TO J  GO G3.
           MOVE 0 TO SW.
           DISPLAY
            DIZ-ADI(J) LINE G1 POSITION 55 REVERSE CONTROL CONTROL-VALUE
           ACCEPT DEG1(J) LINE G1 POSITION 46 UPDATE REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
            DISPLAY DEG1(J) LINE G1 POSITION 46 LOW
                 DIZ-ADI(J) LINE G1 POSITION 55 CONTROL CONTROL-VALUE
                 GO GAA2.
           DISPLAY "                                            " LINE 2
               POSITION 45 LOW
           MOVE 2 TO SATI  PERFORM SAG-TARAF       MOVE 0 TO SW YO
           MOVE DEG1(J)    TO GARSON-NO1 G-SIRA-NO GARSON-KOD1(K)
           MOVE DIZ-ADI(J) TO G-AD  HZ-GARSON.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    DISPLAY G-SIRA-NO LINE 3 POSITION 15 REVERSE CONTROL
      *       CONTROL-VALUE
           GO 8.
       GAA2.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27  PERFORM SAG-TARAF  MOVE 0 TO SW  GO 6.
           IF SW = 53 AND DEG1(J) = 0  GO G3.
           IF SW = 13  AND DEG1(J) = 0  MOVE 0 TO SW     GO ZEMIN.
           IF SW = 67  GO YUK-PECG.
           IF SW = 68  GO AS-PECG.
           IF SW = 52  AND G1 = 3 AND J NOT = 1  MOVE 2 TO SAT
              SUBTRACT 1 FROM J GIVING T         MOVE T TO J
              PERFORM YUK3 22 TIMES     MOVE T TO J     GO G3.
           IF SW = 52 GO YUKARIG.
           IF SW = 53 AND G1 = 24  MOVE 2 TO SAT
             SUBTRACT SATIR-SAYISI FROM J  PERFORM SON2 22 TIMES  GO G3.
           IF SW = 53   GO ASAGIG.
           IF SW = 13   PERFORM SAG-TARAF.
       YUK-PECG.
           IF J < 23   MOVE 2 TO SAT KKK    MOVE 1 TO T J
            PERFORM YUK3 22 TIMES   MOVE T TO J   MOVE 1 TO KKK   GO G3.
           MOVE 2 TO SAT KKK   SUBTRACT 22 FROM J GIVING T  MOVE T TO J
           PERFORM YUKG 22 TIMES  MOVE T TO J   MOVE 1 TO KKK     GO G3.
       AS-PECG.
           MOVE 2 TO SAT.       MOVE J TO T      MOVE S-SON TO J 
           PERFORM YUK3 22 TIMES
           ADD 22 TO T  MOVE 0 TO SW.   MOVE T TO J       GO G3.
       YUKG.
           ADD 1 TO SAT.
           IF DEG1(J) = SPACES 
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY "≤ " LINE SAT POSITION 25 LOW CONTROL CONTROL-VALUE 
                DEG1(J) LINE SAT POSITION 46 LOW CONTROL CONTROL-VALUE
             DIZ-ADI(J) LINE SAT POSITION 55 LOW CONTROL CONTROL-VALUE
      *      DIZ-SOY(J) LINE SAT POSITION 47 LOW CONTROL CONTROL-VALUE
      *       CONTROL-VALUE
           ADD 1 TO J.        MOVE J TO S-SON.
       ASAGIG.
           IF KKK > SON-1 MOVE SON5 TO KKK  ELSE  ADD 1 TO KKK J.
           GO G3.
       YUKARIG.
           IF KKK < 2     MOVE 1 TO KKK     ELSE  SUBTRACT 1 FROM KKK J.
           GO G3.

***********************
       SAG-TARAF.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY
            "                                                         "
              LINE 2 POSITION 24 CONTROL CONTROL-VALUE
            "                                                         "
      *     LINE 3 POSITION 24 CONTROL CONTROL-VALUE
      *     "                                                         "
      *     LINE 4 POSITION 24 CONTROL CONTROL-VALUE
             "MÅüteriKod:                  "
              LINE 1 POSITION 1 low CONTROL CONTROL-VALUE
             "      Adç :                  Soyad:  "
              LINE 2 POSITION 1 low CONTROL CONTROL-VALUE
      *     "Adres        :                                            "
      *           LINE 3 POSITION 1 low CONTROL CONTROL-VALUE
      *     "               " LINE 4 POSITION 1 low CONTROL
      *       CONTROL-VALUE

           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE ADRES1 TO Z-ADRES
           DISPLAY GARSON-ADI(K) LINE 2 POSITION 67 LOW
                    CONTROL CONTROL-VALUE
            S-SIRA-NO1 LINE 1 POSITION 12 LOW CONTROL CONTROL-VALUE
                  S-AD LINE 2 POSITION 12 LOW CONTROL CONTROL-VALUE
                 S-SOY LINE 2 POSITION 36 LOW CONTROL CONTROL-VALUE
               Z-ADRES LINE 2 POSITION 44 LOW CONTROL CONTROL-VALUE

      *           T-YIL LINE 1 POSITION 77 REVERSE
      *           Z-GUN LINE 1 POSITION 35 LOW
      *            Z-AY LINE 1 POSITION 38 LOW
      *            G-AD LINE 3 POSITION 67 reverse CONTROL CONTROL-VALUE
      *         HZ-SAAT LINE 1 POSITION 68 LOW
      *             ":" LINE 1 POSITION 70 LOW
      *       HZ-DAKIKA LINE 1 POSITION 71 LOW

           MOVE 1 TO T     MOVE BAS-SATIR TO SATI.
           PERFORM SAG-TARAF1 SATIR-SAYISI TIMES.
           IF AA = 0   DISPLAY " " LINE 25 ERASE EOS
                 " F1_ Son      "  LINE 25 POSITION 1 LOW         ELSE
             DISPLAY " " LINE 25 ERASE EOS
               " F1_ Son, F7_ Satçr Silme "
                    LINE 25 POSITION 1 REVERSE.
           PERFORM BASLIKZ.
       SAG-TARAF1.
           ADD 1 TO SATI.     MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE KDVLI(T) TO Z-KDVLI(T).
           DISPLAY 
            "                                                         "
                                 LINE SATI POSITION 24
                     HESAPNOA(T) LINE SATI POSITION 22 
                     Z-MIKTAR(T) LINE SATI POSITION 41 LOW
                        Z-OKS(T) LINE SATI POSITION 31 LOW
                  GARSON-KOD1(T) LINE SATI POSITION 50 LOW
                     ACIKLAMA(T) LINE SATI POSITION 61 LOW.
           ADD 1 TO T.
       SAG-TARAF2.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY 
            "                                                         "
                      LINE SATI POSITION 24.
           ADD 1 TO SATI. 

       DAMGA-RESMI.
      *     COMPUTE SAYI3(K)  = KDVLI(K) * 6 / 1000 / 1000.
      *     COMPUTE SAYI3(K)  = SAYI3(K) * 1000.
      *     COMPUTE KDVSIZ(K) = KDVLI(K) - SAYI3(K).
      *     MOVE SAYIYAT(K) KKDVSIZ
      *     MOVE SAYI3(K) TO DEG3(K) KSAYI3
      *     MOVE 3 TO L.
      *     DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 22 LOW
      *     DISPLAY DEG3(K) LINE K1 POSITION 24 LOW.
       DOSYA-KONTROL.
           IF HA = "9("
           DISPLAY SPACES LINE 23 ERASE EOS
             "BOYAMA.DAT òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI" 
                LINE 23 POSITION 15 REVERSE BLINK
             "KOMUT SATIRINA BAKIM BOYAMA.DAT' yaz <ENTER>'a Dokun"
                LINE 24 POSITION 12 REVERSE
             "veya Genel Bakçm iáin C:\KUAFOR>BAKIM1 yaz ENTER a Dokun"
                LINE 25 POSITION 10 REVERSE
             ACCEPT CEV LINE 25 POSITION 78      CLOSE BOYA    GO SON.
       DOSYA-KONTROL-A.
            IF HA = "9("      DISPLAY SPACES LINE 23 ERASE EOS
             "AMIR.DAT òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI" 
               LINE 23 POSITION 15 REVERSE BLINK
             "KOMUT SATIRINA Äçkçp 'BAKIM AMIR.DAT' yaz <ENTER>'a Dokun"
               LINE 24 POSITION 12 REVERSE
            "veya Genel Bakçm iáin C:\SBORDRO>BAKIM1 yaz ENTER a Dokun "
              LINE 25 POSITION 12 REVERSE
              ACCEPT CEV LINE 25 POSITION 78    CLOSE AMIR  GO SON.
       KOPYA.
           IF L = 1  MOVE KDVLI(K)  TO KDVLI(K3)   ADD 1 TO K.
           IF L = 2  MOVE KDVSIZ(K) TO KDVSIZ(K3)  ADD 1 TO K.
           IF L = 3  MOVE SAYI3(K)  TO SAYI3(K3)   ADD 1 TO K.

       SAYFA.
           IF S = 0  MOVE 1 TO S.
           IF SAYI2(S) = 0   MOVE 1 TO S.
      *     DISPLAY SAYI1(S) LINE 1  POSITION 12 LOW
      *          DIZ-TEL(S) LINE 12 POSITION KOL3 LOW
           MOVE SAYI2(S) TO O-SIRA
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY O-SIRA.
           CLOSE SICIL.
           MOVE S-SIRA-NO TO S-SIRA-NO1
           MOVE ADRES1  TO Z-ADRES
           DISPLAY
            S-SIRA-NO LINE 1 POSITION 12 REVERSE CONTROL CONTROL-VALUE
                 S-AD LINE 2 POSITION 12 LOW CONTROL CONTROL-VALUE
                S-SOY LINE 2 POSITION 36 LOW CONTROL CONTROL-VALUE
              Z-ADRES LINE 2 POSITION 44 LOW CONTROL CONTROL-VALUE.
       AC-X.
           MOVE 1 TO KK.
           OPEN INPUT BOYA.       
           START BOYA KEY NOT LESS THAN BOYA-KEY INVALID KEY  GO AC2.
       ACC.
           IF KK > SATIR-SAYISI  GO AC2.
           READ BOYA NEXT AT END  GO AC2.
      *    IF YAPRAK = YAPRAK1 AND F-CINS = F-CINS2
      *       NEXT SENTENCE   ELSE      GO AC2.
           MOVE BSAYAC     TO Y-SAYAC(KK)
      *    MOVE YAPRAK    TO Z-YAPRAK
           MOVE GUN-B     TO Z-GUN  AZ-GUN  HZ-GUN T-GUN1
           MOVE AY-B      TO AZ-AY  HZ-AY   Z-AY   T-AY1
           MOVE S-SIRA-NO TO Z-YEV-NO
           MOVE MASA-NO   TO Z-MASA-NO AZ-MASA  HZ-MASA
           MOVE KISI      TO HZ-KISI
           MOVE CARI-KOD  TO O-SIRA   
      *     PERFORM GARSON-OKU.     MOVE G-AD TO HZ-GARSON.
      *    DISPLAY AY-B LINE 5 POSITION 1 REVERSE
      *    DISPLAY GUN-B LINE 5 POSITION 10 REVERSE
      *    ACCEPT YAPRAK1 LINE 6 UPDATE REVERSE
           PERFORM GORUNTU  THRU  GORUNTUZ.
           GO ACC.
       AC2.
           CLOSE BOYA.

       SIL. 
           COMPUTE K1 = KK + BAS-SATIR.
           DISPLAY SPACES SIZE 80 LINE K1 POSITION 1.    ADD 1 TO KK.

       KONT.      
       GARSON-OKU2.
           OPEN INPUT GARSON
           MOVE GARSON-KOD1(K) TO G-SIRA-NO GARSON-KOD
           READ GARSON RECORD KEY G-SIRA-NO INVALID KEY  INITIALIZE G-AD
              DISPLAY "  Personel Adç Yazçnçz .....   "
                       LINE 25 POSITION 21 REVERSE.
           CLOSE GARSON.
           DISPLAY G-AD LINE 2 POSITION 26 reverse CONTROL CONTROL-VALUE
           MOVE G-AD TO GARSON-ADI(K).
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
             "BOYAMA.DAT òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI" 
              LINE 22 POSITION 15 REVERSE BLINK
            "KOMUT SATIRINA BAKIM BOYAMA.DAT' yaz <ENTER>'a Dokun"
              LINE 23 POSITION 12 REVERSE
              ACCEPT CEV LINE 24 POSITION 75     GO SON.
           IF HA = "23" DISPLAY " KAYIT BULUNAMADI" 
                 LINE 25 POSITION 10 REVERSE.
           DISPLAY "ENTER' A DOKUNUN" LINE 25 POSITION 55 REVERSE.
           ACCEPT CEV LINE 25 POSITION 75.
       HHHH.
           GO ZEMIN.

       RAPOR.
           OPEN INPUT BOYA.
           MOVE 0 TO   GUN-B AY-B GELEN CIKAN T-MIKTAR
           MOVE HESAPNO(K) TO ISLEM-KOD HESAP-NO
      *    MOVE CAL-YIL TO YIL-B YIL-A.
           START BOYA KEY NOT LESS THAN TARIH-F INVALID KEY
              DISPLAY SPACES LINE 25 ERASE EOS
            "MAKBUZ KAYDI BULUNAMADI." LINE 25 POSITION 25 BLINK REVERSE
              CLOSE BOYA    ACCEPT CEV    GO R-BITTI.
       R-OKU.
           READ BOYA NEXT AT END   GO R-BITTI.
           IF HESAP-NO NOT = ISLEM-KOD  GO R-BITTI.
           COMPUTE GELEN = KKDVLI1 * MMIKTAR.
           ADD GELEN TO T-TUTAR.      ADD KKDVSIZ TO CIKAN.
           ADD MMIKTAR TO T-MIKTAR.
           GO R-OKU.
       R-BITTI.
           MOVE CIKAN TO Z-CIKAN.
           MOVE T-MIKTAR TO ZZ-OKS.
      *    COMPUTE T-TUTAR = GELEN * T-MIKTAR.
           MOVE T-TUTAR  TO Z-GELEN.
           DISPLAY SPACES LINE 25 ERASE EOS
           DISPLAY Z-GELEN LINE 24 POSITION 51 LOW.
      *    DISPLAY Z-CIKAN LINE 25 POSITION 65 LOW.
           MOVE COLOR-NAME(6) TO BACKGROUND-COLOR.
           DISPLAY ZZ-OKS  LINE 24 POSITION 26 REVERSE
                   CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           CLOSE BOYA.
           GO Z1.

       MUS-RAPOR.
           OPEN INPUT BOYA.
           MOVE BASLA-YIL TO YIL-B.      MOVE 0 TO  GUN-B AY-B.
           INITIALIZE TARIH-F ISLEM-KOD
      *    MOVE GUN1 TO GUN-B     MOVE AY1 TO  AY-B.
           MOVE  O-SIRA    TO CARI-KOD
           START BOYA KEY NOT LESS THAN CARI-KOD INVALID KEY
               DISPLAY SPACES LINE 23 ERASE EOS
            "  Fòû KAYDI BULUNAMADI. " LINE 22 POSITION 25 BLINK REVERSE
               CLOSE BOYA    ACCEPT CEV    GO BITTI.
       E1.
      *    IF ISLEM-KOD NOT = SPACES      MOVE 0 TO TT-BAKIYE
      *    MOVE ISLEM-KOD TO HESAP-NO3    ELSE      GO E-P6.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY CAL-YIL LINE 1 POSITION 77 REVERSE
      *              S-AD  LINE 1 POSITION 1  REVERSE
      *              S-SOY LINE 1 POSITION 15 REVERSE
           MOVE COLOR-NAME(3) TO FOREGROUND-COLOR.
           DISPLAY "  Tarih   ≥ Boya         ≥ òülemYapan≥     ≥     "
                  LINE 3 POSITION 32 reverse
           MOVE 4 TO SAT.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
       E-P6.
           READ BOYA NEXT AT END   ADD 1 TO M   GO BITTI.
      *    accept TARIH-B  LINE 24 UPDATE REVERSE NO BEEP.
           IF BASLA-YIL > YIL-B   GO E-P6.
      *    IF YIL1 < YIL-B        GO E-P6.
      *    DISPLAY HESAP-NO3 LINE 11 REVERSE
      *    ACCEPT ISLEM-KOD LINE 12 UPDATE REVERSE NO BEEP.
      *    IF YIL-B NOT = YIL1  GO E-P6.
      *     ADD 1 TO K.
           IF CARI-KOD NOT = O-SIRA     GO BITTI.
      *    MOVE GUN-B TO GUN-A      MOVE AY-B TO AY-A.
      *    MOVE YIL-B TO YIL-A.
      *    IF TARIH-A > TARIH2  GO E-P6.
       E-DIZI.
      *    IF ISLEM-KOD NOT = HESAP-NO3     PERFORM E7
      *       MOVE ISLEM-KOD TO HESAP-NO
      *       PERFORM HESAP THRU HESAP1     PERFORM E1
      *       MOVE 0 TO TT-ALACAK T-ALACAK TT-BAKIYE TT-BORC.
           MOVE ISLEM-KOD TO HESAP-NO.    PERFORM K-HESAP THRU K-HESAP1.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       E-SATIR.
           MOVE YIL-B TO Z-YIL3
           MOVE GUN-B TO Z-GUN1      MOVE AY-B  TO Z-AY1
      *    MOVE MMIKTAR   TO Z-ALACAK
      *    ADD  MMIKTAR   TO T-ALACAK
      *    ADD  KKDVLI1   TO T-BORC
           COMPUTE KKDVLI1  = KKDVLI1 / 1000000
           MOVE KKDVLI1   TO Z-KKDVLI1.
           MOVE GARSON-KOD TO G-SIRA-NO
           PERFORM GARSON-OKU       MOVE G-AD TO E-ACIKLA.
           MOVE HESAP-ADI TO E-ISLEM.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.
           DISPLAY E-SATIR LINE SAT POSITION 32 CONTROL
                   CONTROL-VALUE REVERSE
           ADD 1 TO SAT.
           IF SAT > 23   PERFORM E7   GO E-P6     ELSE     GO E-P6.
       E7.
           DISPLAY SPACE LINE 25 ERASE EOS 
      *    PERFORM BITTI.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE 3 TO SAT.
           DISPLAY   " <ENTER> DîkÅme Devam "
                 LINE 25 POSITION 57 REVERSE CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 80 PROMPT NO BEEP
                  ON EXCEPTION SW  CLOSE BOYA HES-NO  GO BITTI.
      *     DISPLAY " " LINE 3 ERASE EOS.
       E8.
           GO E1.
       BITTI.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    MOVE TT-BAKIYE TO ZM-BAKIYE
      *    MOVE TT-BORC   TO ZM-BORC
      *    MOVE TT-ALACAK TO ZZ-ALACAK.
      *    IF TT-BAKIYE > 0  MOVE "B" TO BAKIYE-TUR   ELSE
      *             MOVE "A" TO BAKIYE-TUR.
      *    DISPLAY ZM-BORC LINE 24 POSITION 34 REVERSE CONTROL 
      *       CONTROL-VALUE
      *          ZM-BAKIYE LINE 24 POSITION 63 REVERSE CONTROL
      *       CONTROL-VALUE 
      *          ZZ-ALACAK LINE 24 POSITION 50 REVERSE CONTROL
      *       CONTROL-VALUE 
      *          BAKIYE-TUR LINE 24 POSITION 79 REVERSE CONTROL
      *       CONTROL-VALUE.
           CLOSE BOYA.
       BIT.
      *    MOVE TTT-BAKIYE  TO ZTTT-BAKIYE.
      *    MOVE TTT-BORC    TO ZTTT-BORC.
      *    MOVE TTT-ALACAK  TO ZZ-ALACAK.
      *    IF TTT-BAKIYE > 0  MOVE "B" TO BAKIYE-TUR   ELSE
      *             MOVE "A" TO BAKIYE-TUR.
      *    DISPLAY ZTTT-BORC LINE 25 POSITION 30 REVERSE CONTROL
      *        CONTROL-VALUE
      *          ZTTT-BAKIYE LINE 25 POSITION 63 REVERSE CONTROL
      *        CONTROL-VALUE
      *            ZZ-ALACAK LINE 25 POSITION 50 REVERSE CONTROL 
      *        CONTROL-VALUE
      *          BAKIYE-TUR LINE 25 POSITION 79 REVERSE CONTROL
      *       CONTROL-VALUE 
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS 
            " BiTTi      Enter' Basçnçz.                      "
               LINE 25 POSITION 34 CONTROL CONTROL-VALUE REVERSE
           ACCEPT CEV LINE 25 POSITION 79.
           PERFORM SAG-TARAF.

       KDV-EKLE.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
             NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO   GO Z1.

           IF KDVSIZ(K) = 0 NEXT SENTENCE ELSE GO Z1.
           COMPUTE JJ2 = K - 1.
           MOVE 1 TO J1        MOVE 0 TO KDV-MATRAH.
           PERFORM ALT-TOPLAM2 JJ2 TIMES.
           COMPUTE KDV-TUTAR = KDV-MATRAH * KDV1 / 100.
           MOVE 1 TO KDVLI(K) Z-KDVLI(K).
           MOVE KDV-TUTAR TO KDVSIZ(K) Z-KDVSIZ(K)
           MOVE "KDV     " TO HESAPNO(K) ISLEM-KOD HESAP-NO.
           DISPLAY HESAPNO(K) LINE K1 POSITION 12 LOW
      *    DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW
           GO Z1.
       ALT-TOPLAM2.
           COMPUTE SAYI3(J1) = KDVLI(J1) * KDVSIZ(J1).
           ADD SAYI3(J1) TO KDV-MATRAH.    ADD 1 TO J1.

       KDV-UST.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
           IF KDVSIZ(K) NOT = 0   NEXT  SENTENCE   ELSE   GO Z1.
           COMPUTE KDVSIZ(K) ROUNDED = KDVSIZ(K) * KDV1 / 100 +
                 KDVSIZ(K).
           MOVE KDVSIZ(K) TO Z-KDVSIZ(K)
      *    DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW
           GO Z1.
       KDV-CIK.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
           IF KDVSIZ(K) NOT = 0   NEXT  SENTENCE   ELSE   GO Z1.
           COMPUTE KDVSIZ(K) =  KDVSIZ(K) - (KDVSIZ(K) * KDV1 /
               (100 + KDV1)).
           MOVE KDVSIZ(K) TO Z-KDVSIZ(K)
      *    DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW
           GO Z1.

       ALT-TOPLAM4.
           COMPUTE SAYI3(J1) = KDVLI(J1) * KDVSIZ(J1).
           ADD SAYI3(J1) TO KDV-MATRAH.       ADD 1 TO J1.

       KDV-CIKAR.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
           IF KDVSIZ(K) = 0   NEXT SENTENCE   ELSE   GO Z1.
           COMPUTE JJ2 = K - 1.
           MOVE 1 TO J1        MOVE 0 TO KDV-MATRAH.
           PERFORM ALT-TOPLAM3 JJ2 TIMES.
           COMPUTE KDV-TUTAR = KDV-MATRAH / (100 + KDV1) * KDV1.
           MOVE 1 TO KDVLI(K) Z-KDVLI(K) KDVLI(K).
           MOVE KDV-TUTAR   TO KDVSIZ(K) Z-KDVSIZ(K)
           MOVE "KDV     "  TO HESAPNO(K) ISLEM-KOD HESAP-NO.
      *    DISPLAY HESAPNO(K)       LINE K1 POSITION 1  LOW
      *    DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 21 LOW
           MOVE 0 TO YO.
           GO Z1.
       ALT-TOPLAM3.
           COMPUTE SAYI3(J1) = KDVLI(J1) * KDVSIZ(J1).
           ADD SAYI3(J1) TO KDV-MATRAH.
           COMPUTE KDVSIZ(J1) = KDVSIZ(J1) / (100 + KDV1) * 100.
           MOVE KDVSIZ(J1) TO Z-KDVSIZ(J1)
           COMPUTE K1 = J1 + BAS-SATIR.
      *    COMPUTE K1 = J1 + 4.
      *    DISPLAY Z-KDVSIZ(J1) LINE K1 POSITION 54 LOW
           ADD 1 TO J1.

       BAK.
           DISPLAY
                Z-O-GUN(K) LINE K1 POSITION 1  LOW
                 Z-O-AY(K) LINE K1 POSITION 4  LOW
                Z-O-YIL(K) LINE K1 POSITION 7  LOW
                HESAPNO(K) LINE K1 POSITION 12 LOW
               HESAPNOA(K) LINE K1 POSITION 22 LOW
                  Z-OKS(K) LINE K1 POSITION 31 LOW 
               Z-MIKTAR(K) LINE K1 POSITION 41 LOW
            GARSON-KOD1(K) LINE K1 POSITION 50 LOW 
               ACIKLAMA(K) LINE K1 POSITION 61 LOW.
       BAK2.
           MOVE COLOR-NAME(5) TO FOREGROUND-COLOR
           DISPLAY
                Z-O-GUN(K) LINE K1 POSITION 1  REVERSE
               CONTROL CONTROL-VALUE 
                 Z-O-AY(K) LINE K1 POSITION 4  REVERSE
               CONTROL CONTROL-VALUE 
                Z-O-YIL(K) LINE K1 POSITION 7  REVERSE
               CONTROL CONTROL-VALUE 
                HESAPNO(K) LINE K1 POSITION 12 REVERSE
               CONTROL CONTROL-VALUE 
               HESAPNOA(K) LINE K1 POSITION 22 REVERSE
               CONTROL CONTROL-VALUE 
                  Z-OKS(K) LINE K1 POSITION 31 REVERSE 
               CONTROL CONTROL-VALUE 
               Z-MIKTAR(K) LINE K1 POSITION 41 REVERSE
               CONTROL CONTROL-VALUE 
            GARSON-KOD1(K) LINE K1 POSITION 50 REVERSE 
               CONTROL CONTROL-VALUE 
               ACIKLAMA(K) LINE K1 POSITION 61 REVERSE
               CONTROL CONTROL-VALUE .
       BASLIKZ.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
           DISPLAY
           "   Tarih  ≥Boya Kod ≥Boya Adç≥OKS.VolÅm≥ Miktar ≥òülem Yapan
      -"≥ Sonuá             " LINE 3 POSITION 1 REVERSE CONTROL
              CONTROL-VALUE.
       DEMO.
           DISPLAY "   DEMO PROGRAM         Bilgi Yazçlçm. "
               LINE 15 POSITION 20 REVERSE BLINK
                 ACCEPT CEV LINE 15 POSITION 60 UPDATE REVERSE BLINK.
           IF YAPRAK1 > 4   GO YAPRAK1.
       CILT1.
           MOVE 0 TO YO.
           DISPLAY " " LINE 25 ERASE EOS
      *     ACCEPT CILT1 LINE 1 POSITION 15 UPDATE REVERSE NO BEEP
      *          ON EXCEPTION YO
      *     MOVE CILT1 TO Z-CILT
      *          DISPLAY Z-CILT LINE 1 POSITION 15 LOW
      *        GO CILT.
           IF YO = 27 OR 14   GO SON.
      *     MOVE CILT1 TO Z-CILT .
      *     DISPLAY Z-CILT LINE 1 POSITION 15 LOW.
       SOY1.
           IF YAPRAK1 > 2  AND  DEMO = 1 PERFORM DEMO.
           IF YO = 27 OR 52 OR 17 OR 3  GO S-KOD1.
           IF YO = 1  OR 21  GO TABLO-TOPLAM.
           IF YO = 6  MOVE 6 TO SWW  GO S-KAYI.
      *    IF YO = 5  MOVE 0 TO YO   GO YED-FIS.
      *    IF YO = 4  GO E-RED.
      *    IF YO = 5  GO RAPOR.
           IF YO = 26 GO YAPRAK1.
           IF YO = 53 OR 22 OR 4  GO ADRESS1.
       SOY2.
           DISPLAY "  MÅüteri Soyadç Yazçnçz .....   "
                           LINE 25 POSITION 21 REVERSE
           ACCEPT S-SOY LINE 2 POSITION 36 UPDATE NO BEEP REVERSE
               CONTROL CONTROL-VALUE ON EXCEPTION YO    GO SOY1.
           GO ADRESS1.
       BUYUK.
           COPY "BUYUK.CBL".
       SON.
           EXIT PROGRAM.