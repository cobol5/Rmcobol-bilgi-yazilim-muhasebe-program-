      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.     FATURA-GIRIS.
       AUTHOR.         HASAN TURAN.
       DATE-WRITTEN.    1/11/2002.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   PLEXUS-P75.
       OBJECT-COMPUTER.   PLEXUS-P75.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           COPY "SICIL1.CBL".
           SELECT BILGI ASSIGN TO RANDOM "BILGI.DAT"
                  ORGANIZATION INDEXED    ACCESS MODE DYNAMIC
                  RECORD KEY BILGI-NO     FILE STATUS HA.
                $SET IDXFORMAT"4".
           COPY "CARI1.CBL".
           COPY "SABIT1.CBL".
                $SET IDXFORMAT"4".
           COPY "STOK1.CBL".
           COPY "BASLIK1.CBL".
      *    COPY "MAL-NO1.CBL".
           COPY "HES-NO1.CBL".
           COPY "GARSON1.CBL".
           COPY "CESIT1.CBL".
           COPY "SON1.CBL".
                $SET IDXFORMAT"4".
           COPY "FIS1.CBL".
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
       COPY "FD-FIS.CBL".
       COPY "FDFISYAZ.CBL".
       COPY "FD-GIDER.CBL".
      *COPY "FD-DEMIR.CBL".
       COPY "FD-SON.CBL".
       COPY "FD-STOK.CBL".
      *COPY "FD-MALNO.CBL".
       COPY "FD-HES2.CBL".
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

       1 FIS-DAT.
          2              PIC XXXX VALUE "FATU".
          2 T-YIL3       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".

       1 CARI-DAT.
          2              PIC XXXX VALUE "CARI".
          2 T-YIL4       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".

       1 STOK-DAT.
          2              PIC XXXX VALUE "STOK".
          2 T-YIL5       PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".

       1 FIS-BAK.
          2              PIC XXXX VALUE "GELY".
          2 T-YIL33      PIC 9(4).
          2 PIC X(4)     VALUE ".DAT".
           
       1 DATA-YIL       PIC XXXX.
       1 D-ADI.
         2 DIZ-ADI      PIC X(35)       OCCURS 1200 TIMES.
       1 D-ADI2.
         2 DIZ-ADI2     PIC X(25)       OCCURS 100  TIMES.

       1 E-GAR.
         2 GARSON-KOD1  PIC X(5)        OCCURS 100  TIMES.
         2 GARSON-ADI   PIC X(17)       OCCURS 100  TIMES.
         2 GARSON-ADI2  PIC X(11)       OCCURS 100  TIMES.

       1 ESEC.
         2 HESS-NO      PIC X(14)       OCCURS 1200 TIMES.
         2 DIZ-SOY      PIC X(8)        OCCURS 400  TIMES.
         2 Z-FIYAT      PIC ZZZZZZ.ZZ   OCCURS 1200 TIMES.
         2 Z-FIYAT2     PIC ZZZZZZ.Z    OCCURS 1200 TIMES.
         2 Z-FIYAT3     PIC ZZZZZZ.Z    OCCURS 1200 TIMES.
         2 Z-FIYAT4     PIC ZZZZZZ.Z    OCCURS 1200 TIMES.
         2 KDV-DAH2     PIC X           OCCURS 200  TIMES.
         2 KDV-ORAN3    PIC 99V9        OCCURS 1200 TIMES.
         2 ZKDV-ORAN3   PIC ZZ          OCCURS 1200 TIMES.
         2 ZO-SIRA      PIC ZZZ         OCCURS 400  TIMES.

       1 E-TARIH.
         2 INDIR-VAR    PIC X                OCCURS 200  TIMES.
         2 KDV-DAH      PIC X                OCCURS 200  TIMES.
         2 DEG1         PIC X(15)            OCCURS 1997 TIMES.
         2 Z-KDVLI      PIC ZZZ,ZZZ,ZZZ.ZZ   OCCURS  70 TIMES.
         2 Z-KDVSIZ     PIC ZZZZ,ZZZ,ZZZ.ZZ  OCCURS  70 TIMES.
         2 Y-SAYAC      PIC 999              OCCURS  70 TIMES.
         2 D-FIYAT      PIC 9(10)V99         OCCURS  70 TIMES.
         2 D-FIYAT2     PIC 9(10)V99         OCCURS  70 TIMES.
         2 D-FIYAT3     PIC 9(10)V99         OCCURS  70 TIMES.
         2 D-FIYAT4     PIC 9(10)V99         OCCURS  70 TIMES.
         2 MIKTAR       PIC 99999V999        OCCURS  60 TIMES.
         2 Z-MIKTAR     PIC ZZZZZ.ZZZ        OCCURS  60 TIMES.
         2 KDV-MIKTAR   PIC 9(10)V99         OCCURS  60 TIMES.
         2 Z-KDV-MIKTAR PIC ZZZZZ,ZZZ.ZZ     OCCURS  60 TIMES.
         2 KDV-ORAN1    PIC 99V9             OCCURS  60 TIMES.
         2 ZB-TUTAR     PIC ZZZ,ZZZ,ZZZ.ZZ   OCCURS  60 TIMES.
       1 F-YAP.
         2 F-YAPRAK     PIC 9(6)             OCCURS 500 TIMES.
         2 ZD-YAPRAK    PIC Z(6)             OCCURS 500 TIMES.
       1 ASAYI.
         2 KDVLI1         PIC 9(11)V99   OCCURS 70 TIMES.
         2 ACIKLAMA       PIC X(20)      OCCURS 70 TIMES.
         2 STUTAR         PIC 9(11)V99   OCCURS 70 TIMES.
         2 BIRIMF         PIC 9(11)V99   OCCURS 70 TIMES.
         2 B-TUTAR        PIC 9(11)V99   OCCURS 70 TIMES.
         2 HESAPNO        PIC X(16)      OCCURS 70 TIMES.
         2 HESAPNOA       PIC X(5)       OCCURS 70 TIMES.
         2 SAYI3          PIC 9(3)       OCCURS 2  TIMES.
        1 IPTALX.
         2 IPTAL1         PIC X          OCCURS 70 TIMES.

       1 S-SIRA.
         2 S-SIRA1       PIC 9(5).
         2 S-SIRA2       PIC 9(8).
       77 OO-SIRA        PIC X(13).
       77 TOP-ESIT       PIC 9(11)V99.
       77 R              PIC 9.
       77 KAT            PIC 999.
       77 S-SIRA3        PIC 9(5).
       77 S-SIRA-NO1     PIC X(13).
       77 S-SIRA-NO2     PIC X(13).
       77 IPTAL-ACIKLA    PIC X(8).
       77 Y-CARI-NO1     PIC 99999.
       77 ODEME-TUTAR    PIC 9(14)V99.
       77 Z-ODEME-TUTAR  PIC ZZZZZZZ,ZZZ.ZZ.
       77 TS-TUTAR       PIC 9(14)V99.
       77 TS-TUTAR2      PIC 9(14)V99.
       77 Z-ODEME        PIC ZZZ,ZZZ,ZZZ.ZZ.
       77 KISI1          PIC 999.
       77 VAR            PIC 9.
       77 OD-TUR         PIC X.
       1 C-ACIKLA.
         2 C-ACIKLA1     PIC Z(6).
         2 C-ACIKLA2     PIC X(20).
       77 SSS             PIC 9.
       77 MASA-NO1        PIC 999.
       77 Z-MASA-NO       PIC ZZZ.
       77 K2              PIC 999.
       77 KJ              PIC 999.
       77 M               PIC 999.
       77 BB              PIC 99.
       77 NUSHA           PIC 99.
       77 LALE            PIC 9.
       77 O-SIRA2         PIC 9(12).
       77 H-FIYAT1        PIC 9(14)V99.
       77 H-FIYAT2        PIC 9(14)V99.
       77 H-FIYAT3        PIC 9(14)V99.
       77 FAT             PIC X.
       77 S-AD1           PIC X(50).
       77 S-SOY1          PIC X(16).
       77 HES-KOD-ANA2    PIC X(4).
       77 SON-SAYAC       PIC 999.
       77 I-SAYAC2        PIC 9(6).
       77 CIZ11           PIC X(134) VALUE ALL "ƒ".
       77 IND-YUZDE       PIC 99.
       77 Z-IND-YUZDE     PIC ZZ.
       77 IND-TUTAR       PIC 9(14)V99.
       77 IND-TUT1        PIC 9(14)V99.
       77 Z-INDIRIM       PIC ZZZ.Z.
       77 Z-IND-TUTAR     PIC ZZZZZZZ,ZZZ.ZZ.
       77 ZBT-TUTAR       PIC ZZZZZZZZZ,ZZZ.ZZ.
       77 ZZ-KDVSIZ       PIC ZZZZZZZZZ,ZZZ.ZZ.
       77 ZZ-KDV-MIKTAR   PIC ZZZ,ZZZ,ZZZ.ZZ.
       77 T-KDV-MIKTAR    PIC 9(14)V99.
       77 Z-NAKLI-TUTAR   PIC ZZZZZZ,ZZZ.ZZ.
       77 NAKLI-TUTAR1    PIC 9(14)V99.
       77 T-TUTAR         PIC 9(15)V99.
       77 TB-TUTAR        PIC 9(15)V99.
       77 TB-TUTAR2       PIC 9(15)V99.
       77 TB-TUTAR3       PIC 9(15)V99.
       77 T-KDV           PIC 9(15)V99.
       77 T-KDVLI         PIC 9(15)V99.
       77 T-KDVSIZ        PIC 9(15)V99.
       77 TKDVSIZ         PIC 9(14)V99.
       77 TKDVLI1         PIC 9(14)V99.

       77 KDV-ORAN2       PIC 99V9.
       77 Z-KDV-ORAN2     PIC ZZ.Z.
       77 KDV-MATRAH      PIC 9(14)V99.
       77 KDV-TUTAR       PIC 9(14)V99.
       77 TK              PIC 9(4).
       77 T-AY2           PIC 9(2).
       77 SATIR-SAY2      PIC 9(5).
       77 SATIR-SAY       PIC 9(5).
       77 SATIR-SAY1      PIC 99999.
       77 SATIR-SAY-1     PIC 99999.
       77 SATIR-SAYISI    PIC 99999.
       77 ALINAN          PIC 9(8)V99.
       77 T-ALINAN        PIC 9(14)V99.
       77 T-MALIYET       PIC 9(14)V99.
       77 HESAP-KOD5      PIC X.
       77 T-MIKTAR        PIC S9(13)V999.
       77 GELEN           PIC 9(14)V99.
       77 Z-GELEN         PIC ZZZZ,ZZZ,ZZZ,ZZZ.ZZ.
       77 Z-CIKAN         PIC ZZZZ,ZZZ,ZZZ,ZZZ.ZZ.
       77 Z-FARK          PIC ZZZZZZ.ZZ.
       77 EKSIK-TUT       PIC 9(13)V99.
       77 YER-NO1         PIC 9999.
       77 AMB             PIC 9999.
       77 J               PIC 9999.
       77 JJ              PIC 9999.
       77 JJ2             PIC 9999.
       77 JJJ             PIC 9999.
       77 J1              PIC 9999.
       77 JS              PIC 9999.
       77 JK              PIC 9999.
       77 GEL             PIC 9999.
       77 SAF             PIC 9999.
       77 SAF2            PIC 9999.
       77 YOK             PIC 9.
       77 MM              PIC 9999.
       77 B               PIC 9999.
       77 B1             PIC 9999.
       77 S              PIC 9999.
       77 C              PIC 9999.
       77 CC             PIC 9999.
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
       1  E-SATIR.
         2 Z-GUN1           PIC ZZ.
         2 PIC X            VALUE ".".
         2 Z-AY1            PIC ZZ.
         2 PIC X            VALUE ".".
         2 Z-YIL3           PIC ZZZZ.
         2 E-ISLEM          PIC BX(13).
         2 E-ACIKLA         PIC BX(11).
         2 Z-YAPRAK1        PIC ZZZZZZ.
         2 Z-MIKTAR2        PIC ZZZZZZ.ZZZ.
         2 Z-KKDVLI1        PIC ZZZZZZZ.ZZ.
      *  2 Z-ALACAK         PIC ZZZZZ,ZZZ,ZZZ.
      *  2 Z-BAKIYE1        PIC ZZZZZZ,ZZZ,ZZZ.
      *  2 BAKIYE-TUR       PIC BX.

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
       77 KK             PIC 999.
       77 KK1            PIC 999.
       77 K3             PIC 999.
       77 E-RED-NO1      PIC 999.
       77 NOKTA          PIC X VALUE ".".
       77 HATA-PRINT     PIC XX.
       1 ADI.
         2 AAA         PIC X OCCURS 55 TIMES.
       1 ADI-K.
         2 KARSILAS    PIC X OCCURS 25 TIMES.
       1 SAY1.
         2 P           PIC 9 OCCURS 15 TIMES.
       1 SAY2.
         2 P2          PIC 9 OCCURS 2  TIMES.
       77 SAYI         PIC 9(15)V99.
        1 SAYI-C.
          2 SAYI-A        PIC 9(15).
          2 SAYI-B        PIC 99.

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
          2 T-AY3         PIC 9(2).
          2 T-GUN3        PIC 9(2).
          2 T-SAAT        PIC 9(2).
          2 T-DAK         PIC 9(2).

       77 DAY-1          PIC 9(3).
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

       77 GUN-11       PIC 9(3).
       77 T-AY1        PIC 9(2).
       77 T-GUN1       PIC 9(2).
       77 TT-YIL       PIC 9(4).
       77 T-YIL        PIC 9(4).
       77 T-YIL2       PIC 9(4).
       77 AY1          PIC 9(2).
       77 GUN1         PIC 9(2).
       77 SAT          PIC 999.
       77 CEV          PIC X  VALUE "±".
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
       77 YAPRAK2      PIC 9(6).
       77 SIF          PIC XXXX.
       77 TEMIZ        PIC X(13).
       77 SAY          PIC 99.
       77 GEN-TOPLAM   PIC 9(15)V99.
       77 AL           PIC X.
       77 CIZ          PIC X(80) VALUE ALL "ƒ".
       77 ZTS-TUTAR    PIC ZZZZ,ZZZ,ZZZ,ZZZ.ZZ.

       1 BAS1.
         2 PIC X     VALUE "".
       1 BAS2.
         2 PIC X     VALUE "".
         2 PIC X(6)    VALUE  " ".
         2 Z-SICIL-ADI  PIC X(50).
         2 Z-SICIL-SOY  PIC X(10).
         2 PIC X(4)     VALUE "".
         2 Z-YAPRAK     PIC Z(6).

       1 BAS3.
         2 PIC X(16)    VALUE  " ".
         2 Z-ADRES      PIC X(60).

       1 BAS4.
         2 PIC X(22)     VALUE  " ".
         2 Z-ADRES2      PIC X(65).
         2 Z-SISTEM.
           3 PIC X(37)   VALUE "          ".
           3 Z-GUN       PIC Z(2).
           3 PIC X       VALUE "/".
           3 Z-AY        PIC Z(2).
           3 PIC X       VALUE "/".
           3 Z-YIL       PIC Z(4).
       1 BAS4D.
         2 PIC X(91) VALUE  " ".
         2 ZD-SISTEM.
           3 PIC X(33)   VALUE "          ".
      *    3 PIC X       VALUE "".
           3 ZD-GUN      PIC  Z(2).
           3 PIC X       VALUE "/".
           3 ZD-AY       PIC  Z(2).
           3 PIC X       VALUE "/".
           3 ZD-YIL      PIC  Z(4).

       1 H-SAAT.
         2             PIC  X(124) VALUE  " ".
         2 HZ-SAAT     PIC  99.
         2 PIC X       VALUE ":".
         2 HZ-DAKIKA   PIC   99.

       1 Z-TARIH.
         2 PIC X(5)    VALUE ALL " ".

       1 CIZ1.
         2 PIC X(114)   VALUE ALL " ".
         2 PIC X(18)    VALUE ALL "*".

       1 BAS5.
      *  2 PIC X       VALUE "".
         2 PIC XXx     VALUE " ".
         2 PIC X(14)   VALUE ALL " ".
         2 Z-VER-DAI   PIC X(46).

       1 BAS51.
         2 PIC X       VALUE "".
         2 PIC X(24)   VALUE " FATURA ".
         2 PIC XXx     VALUE " ".
         2 Z-BASLIK1   PIC  X(42).
         2 Z-YEV-NO    PIC  X(7).

       1 ZAS.
         3 Z-HES-KOD-ALT    PIC X(4).                                  
         3 Z-HES-KOD-ALT1   PIC X(3).                                 
         3 Z-HES-KOD-ALT2   PIC X(4).

       1 RF2.
         2 Z-HESAP-KOD-H   PIC X(7).
       1 SATIR.
         2 PIC X(16)       VALUE " ".
         2 Z-HESAP-ADI     PIC X(35).
         2 Z-ACIKLAMA      PIC X(21).
         2 Z-ADET          PIC ZZZZZZZZZZZZ.ZZ.
         2 Z-BIRIM         PIC X(6).
         2 Z-KDVLI2        PIC ZZZZ,zZZ,ZZZ,ZZZ.ZZ.
         2 ZT-KDVLI        PIC ZZZZZ,zZZ,ZZZ,ZZZ.ZZ.

       1 Z-ACIKLA        PIC X(30).

       1 TOP-SATIR.
         2 PIC X(95)       VALUE " ".
         2 PIC X(13)       VALUE "    Toplam : ".
         2 Z-TOP-MIKTAR    PIC ZZZZZZ,zZZ,ZZZ,ZZZ.ZZ.

       1 IND-SATIR.
         2 PIC X(98)       VALUE " ".
         2 PIC X(10)       VALUE "òndirim : ".
         2 Z-IND-MIKTAR    PIC ZZZZZZ,zZZ,ZZZ,ZZZ.ZZ.

       1 TOP-SATIR2.
         2 PIC X(95)       VALUE " ".
         2 PIC X(13)       VALUE "Ara Toplam : ".
         2 Z-TOP-MIKTAR2   PIC ZZZZZZ,zZZ,ZZZ,ZZZ.ZZ.

       1 KDV-SATIR.
         2 PIC X(100)      VALUE " ".
         2 A-DAHIL         PIC X(7).
         2 PIC X           VALUE " ".
         2 Z-KDV-MIKTAR4   PIC ZZZZZZ,zZZ,ZZZ,ZZZ.ZZ.

       1 GENEL-SATIR.
         2 PIC X(108)      VALUE " ".
         2 Z-GENEL-TOPLAM  PIC ZZZZZZ,zZZ,ZZZ,ZZZ.ZZ.

       1 YAZI.
         2 PIC X(10)       VALUE " ".
         2 YAZ             PIC X OCCURS 120 TIMES.

       1 AS.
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
         2 NAK-TUTAR         PIC ZZ,ZZZ,ZZZ,ZZZ.ZZ.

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
         2 PIC X(4)      VALUE  "".
         2 AZ-YAPRAK     PIC Z(6).
         2 PIC X(16)     VALUE  " ".
         2 AZ-MASA       PIC Z(3).
       1 ABAS2.
         2 PIC X(6)      VALUE  " ".
         2 AZ-SICIL-ADI  PIC X(12).
         2 AZ-SICIL-SOY  PIC X(14).
       1 ABAS3.
         2 PIC X(6)      VALUE  " ".
         2 AZ-ADRES      PIC X(40).
       1 ABAS4.
         2 PIC X(36)     VALUE " ".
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
*******************
       1 HBAS1.
         2 PIC X(4)     VALUE "".
         2 PIC X(13)    VALUE " ".
         2 HZ-YAPRAK    PIC Z(6).
         2 PIC X(10)    VALUE " ".
         2 HZ-MASA      PIC Z(6).
         2 PIC X(13)    VALUE " ".
         2 HZ-KISI      PIC Z(3).
         2 PIC X(10)    VALUE " ".
         2 HZ-GARSON    PIC X(16).

       1 HBAS4.
         2 PIC X         VALUE "".
         2 PIC X(56)     VALUE " ".
         2 HZ-ADRES2     PIC X(15).
         2 HZ-SISTEM.
           3 PIC X(3)    VALUE " ".
           3 HZ-GUN      PIC Z(2).
           3 PIC X       VALUE "/".
           3 HZ-AY       PIC Z(2).
           3 PIC X       VALUE "/".
           3 HZ-YIL      PIC Z(4).

       1 HBAS5.
         2 PIC X(68)     VALUE " ".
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
         2 HZ-ADET          PIC ZZZZZ.Z.
         2 HZ-KDVLI2        PIC ZZZZZZ,zZZ,ZZZ,ZZZ.ZZ.
         2 HZT-KDVLI        PIC ZZZZZZ,zZZ,ZZZ,ZZZ.ZZ.

       1 HGENEL-SATIR.
         2 PIC X(68)        VALUE " ".
         2 HZ-GENEL-TOPLAM  PIC ZZZZ,zZZ,ZZZ,ZZZ.ZZ.

*******************
       COPY "RENK.CBL".
       77 EXPANDED-STATUS  PIC X(4).
       77 EX               PIC X(11) VALUE "BAKIM1.EXE".
       77 LG-CILT          PIC 99.
       77 BAS-SATIR        PIC 999.
       77 BAS-SATIR1       PIC 999.
       77 LG-YAPRAK        PIC 999.
       77 F-CINS2          PIC 99.
       77 VER-DAI1        PIC X(29).
       LINKAGE SECTION.
       77 FF-CINS          PIC 99.
       77 DEMO             PIC 99.
       PROCEDURE DIVISION USING FF-CINS DEMO.
       DECLARATIVES.
       YO1 SECTION 49.
           USE AFTER STANDARD ERROR PROCEDURE ON FIS SICIL PRIN SON
               ENDLESS AMIR GIDER BANK-NO HES-NO YER BILGI DEVIR-AYN
               CARI STOK.
       YO2.
           EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           ACCEPT DATE-1 FROM DATE.  ACCEPT TIME-1 FROM TIME.
           ACCEPT DAY-1 FROM DAY.    MOVE DAY-1   TO GUN-11
           MOVE 20 TO TX-YIL1.       MOVE T1-YIL TO TX-YIL2.
           MOVE T-YIL1 TO Z-YIL T-YIL2 T-YIL3 T-YIL4 T-YIL5 AZ-YIL
                HZ-YIL T-YIL ZD-YIL
           MOVE T-GUN TO Z-GUN ZD-GUN GUN-B  AZ-GUN HZ-GUN.
           MOVE T-AY  TO T-AY2 AY-B ZD-AY Z-AY AZ-AY HZ-AY.
           MOVE 1 TO K L YAPRAK1
           INITIALIZE ASAYI ESEC E-TARIH FAT K3 SAF SAF2.
           MOVE 6  TO BAS-SATIR.   COMPUTE BAS-SATIR1 = BAS-SATIR + 1.
           MOVE 17 TO SATIR-SAYISI.
           COMPUTE SATIR-SAY-1 = SATIR-SAYISI - 1.
           COMPUTE SATIR-SAY2  = SATIR-SAY-1 + BAS-SATIR
           COMPUTE SATIR-SAY1  = SATIR-SAYISI + 1

           OPEN INPUT BASLIK.
           IF HA = "35" GO RENK-1.
           MOVE 1 TO BAS-KEY.
           READ BASLIK RECORD KEY BAS-KEY INVALID KEY GO RENK-1.
       AA.
           MOVE BASLIK1 TO Z-BASLIK1.
       RENK-1.
           CLOSE BASLIK.

       AMIR-YAZ.
           OPEN INPUT AMIR.
           IF HA = "35"  GO ABIL2.
           PERFORM DOSYA-KONTROL-A.       MOVE 1 TO AMIR-KEY.
           READ AMIR RECORD KEY AMIR-KEY.
       ABIL2.
           CLOSE AMIR.
           
           OPEN INPUT ENDLESS.      MOVE 1 TO KEY1.
           IF HA = "35" GO AA2.
           IF DEMO = 1  DISPLAY "   DEMO PROGRAM.       Bilgi Yazçlçm. "
            LINE 4 POSITION 20 REVERSE BLINK ACCEPT CEV LINE 25 POSITION
             55    MOVE 1 TO DEMO    CLOSE ENDLESS    go GIT.
           MOVE 0 TO DEMO.
           READ ENDLESS NEXT AT END  GO AA2.
       AA2.
           CLOSE ENDLESS.
           MOVE FF-CINS TO F-CINS2.

       GIT.
           OPEN INPUT BILGI.
           IF HA = "35"  GO KKK1.
       BIL-OKU.
           READ BILGI NEXT AT END  GO KKK1.  
           GO BIL-OKU.
       KKK1.
           CLOSE BILGI.
           IF CAL-YIL = 0  MOVE T-YIL1 TO CAL-YIL.
           MOVE CAL-YIL TO T-YIL T-YIL3 T-YIL4 T-YIL5  SON-YIL
           MOVE CAL-AY  TO AY-B.

           OPEN INPUT CARI.
           IF HA = "35" CLOSE CARI  OPEN OUTPUT CARI
                        CLOSE CARI  OPEN I-O    CARI.
           CLOSE CARI.

           OPEN INPUT STOK.
           IF HA = "35" CLOSE STOK  OPEN OUTPUT STOK
                        CLOSE STOK  OPEN I-O    STOK.
           CLOSE STOK.

           OPEN INPUT SON.
           IF HA = "35"  CLOSE SON   OPEN OUTPUT SON
                         CLOSE SON   OPEN I-O    SON.
           CLOSE SON.

       ZEMIN.
           IF NUSHA = 0 MOVE 1 TO NUSHA.
           MOVE SPACES  TO CONTROL-VALUE.
           SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
      *----------------------------------------------------------------
           DISPLAY " " LINE 1 ERASE LOW CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           DISPLAY "    No :        KdvDahil:    GÅn/Ay:   / "
              LINE 1 POSITION 1 LOW CONTROL CONTROL-VALUE
            "CariKod:                  Adç:               "
              LINE 2 POSITION 1 low CONTROL CONTROL-VALUE
             " Adres : " LINE 3 POSITION 1  low CONTROL CONTROL-VALUE
             "V.D.-No: " LINE 4 POSITION 1  low CONTROL CONTROL-VALUE
      *     "KDVDahil: " LINE 1 POSITION 17 low CONTROL CONTROL-VALUE
            "òndirim :" LINE 5 POSITION 28 low CONTROL CONTROL-VALUE
             "ôdenen: " LINE 5 POSITION 58 low CONTROL CONTROL-VALUE
                  T-YIL LINE 1 POSITION 77 REVERSE
           PERFORM ALT-YAZ
           MOVE SAAT TO HZ-SAAT   MOVE DAKIKA TO HZ-DAKIKA 
           DISPLAY HZ-SAAT LINE 1 POSITION 68 LOW
                       ":" LINE 1 POSITION 70 LOW
                 HZ-DAKIKA LINE 1 POSITION 71 LOW
           IF FF-CINS = 1    MOVE COLOR-NAME(2) TO FOREGROUND-COLOR
              DISPLAY " Satçü Fatura " LINE 1 POSITION 53
                REVERSE CONTROL CONTROL-VALUE.
           IF FF-CINS = 2    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR
              DISPLAY " Alçü Fatura " LINE 1 POSITION 53
                REVERSE CONTROL CONTROL-VALUE.
           PERFORM BASLIKZ.
       GEL-FIS.
           MOVE 0 TO YO.
           IF SINIR-AY NOT = 0  AND  T-AY2 > SINIR-AY
              AND  SINIR-YIL NOT = 0   AND   SINIR-YIL < T-YIL
            DISPLAY
              " Fatura Sçnçr uyumu yok. Programcçnçza Baüvurunuz. H.T. "
                  LINE 15 POSITION 10 REVERSE BLINK
                   ACCEPT CEV LINE 25 POSITION 55     GO SON.
           OPEN INPUT FIS.
           IF HA = "39"   DISPLAY HA LINE 15 POSITION 2 REVERSE BLINK
            " Fòû DOSYASI YAPISI DE¶òûTòRòLDò. FòûLERò YENòDEN GòRòNòZ.
      -" <ENTER> Devam  " LINE 15 POSITION 5 REVERSE BLINK    CLOSE FIS
              ACCEPT HA LINE 25 POSITION 55 UPDATE REVERSE
              OPEN OUTPUT FIS    CLOSE FIS     GO YAPRAK1.

           IF HA = "00" OR = "35"     NEXT SENTENCE     ELSE
              DISPLAY HA LINE 15 POSITION 2 REVERSE BLINK
            "hatasç. FATU2005.DAT  DOSYASINDA HATA VARR. Dosyayç sil.(FA
      -"TU2005.IDX  de.)" LINE 15 POSITION 5 REVERSE BLINK     CLOSE FIS
            ACCEPT HA LINE 25 POSITION 55 UPDATE REVERSE   GO SON.
           IF HA = "35" CLOSE FIS OPEN OUTPUT FIS
                        CLOSE FIS OPEN I-O    FIS  CLOSE FIS  GO YAPRAK.
           PERFORM DOSYA-KONTROL.
           MOVE 1 TO YAPRAK L SAYAC SAT.  MOVE FF-CINS TO F-CINS.
           MOVE T-YIL TO YIL-B.           MOVE SPACES TO KDV-DAHI
           START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY  CLOSE FIS
             DISPLAY "     MAKBUZ GòRòûò YAPILMAMIû.    "
               LINE 25 POSITION 25 LOW   MOVE 0 TO YAPRAK SAYAC
               MOVE SPACES TO KDV-DAHI     GO YAPRAK1.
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
           INITIALIZE FAT S-AD S-SOY     ZBT-TUTAR
           IF YO = 27 OR 52  GO SON.
           IF YO = 53 OR 4   MOVE 0 TO YO   GO AC.
           IF YO = 1  OR 21  GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW   GO TABLO-TOPLAM.
           IF YO = 7  MOVE 7 TO SWW   GO FATURA-LISTE.
           IF YO = 5  MOVE 8 TO SWW   MOVE 0 TO YO
                      PERFORM MUS-RAPOR THRU BIT.
           IF YO = 6  MOVE "F" TO FAT  MOVE 6 TO SWW  MOVE 0 TO YO
              GO YAZICI.
           IF YO = 10 OR 9 OR 8     GO SIRA-NO.
      *    DISPLAY "   " LINE 1 POSITION 20 LOW
           INITIALIZE Z-MASA-NO AZ-MASA HZ-MASA HZ-KISI HZ-GARSON
           IF YO = 67 OR 68   PERFORM SAYFA THRU SAYFA2.
       YAPRAK1.
           MOVE SAAT TO HZ-SAAT   MOVE DAKIKA TO HZ-DAKIKA
           DISPLAY HZ-SAAT LINE 1 POSITION 68 LOW
                       ":" LINE 1 POSITION 70 LOW
                 HZ-DAKIKA LINE 1 POSITION 71 LOW
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           INITIALIZE MASA-NO1 KISI1 YO
           DISPLAY " " LINE 25 ERASE EOs
           "<PageUp>ôncekiFatura,<PgDn>Sonraki,<F6>FaturaYaz,<F7>FaturaL
      -"iste, F5_CariTakip  " LINE 25 POSITION 1 LOW
      *    ACCEPT DEMO LINE 25 POSITION 1 UPDATE REVERSE NO BEEP
           ACCEPT YAPRAK1 LINE 1 POSITION 9 UPDATE REVERSE NO BEEP
              CONTROL CONTROL-VALUE PROMPT ON EXCEPTION YO
              MOVE YAPRAK1 TO Z-YAPRAK AZ-YAPRAK HZ-YAPRAK   GO YAPRAK.
       AC.
           DISPLAY " " LINE BAS-SATIR1 ERASE EOs
           MOVE 0 TO Z-MASA-NO AZ-MASA HZ-MASA
           MOVE YAPRAK1 TO Z-YAPRAK YAPRAK AZ-YAPRAK  HZ-YAPRAK.
           IF DEMO = 0  GO ACA.
           IF (YAPRAK1 = 1 OR 2 OR 3) AND DEMO = 1
               DISPLAY "  DEMO PROGRAM     Bilgi Yazçlçm. "
            LINE 4 POSITION 25 REVERSE  GO ACA
             NEXT SENTENCE  ELSE  GO YAPRAK1.
       ACA.
           INITIALIZE ASAYI E-TARIH HESAP-KOD SAYAC E-GAR VAR T-KDV
             TB-TUTAR TS-TUTAR CARI-INDIRIM IND-TUTAR  Z-IND-TUTAR
             CARI-TAKSIT  ODEME-TUTAR Z-ODEME-TUTAR KDV-DAHI KDV-DAH3
           MOVE T-YIL TO Z-YIL YIL-B T-YIL3 T-YIL4 T-YIL5 HZ-YIL AZ-YIL
           MOVE F-CINS2 TO F-CINS.
           OPEN INPUT FIS.
           IF HA = "35"   CLOSE FIS   GO GUN.
           PERFORM DOSYA-KONTROL.
           START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY
               INITIALIZE E-TARIH ASAYI      CLOSE FIS   GO KDVE.
           MOVE 1 TO  K AA SAT    MOVE 0 TO K1 SAYI KK1 VAR KK.
       ACIL.
           MOVE 0 TO IND-YUZDE
           READ FIS NEXT AT END  GO ACIL2.
      *    DISPLAY SAYAC  LINE 23 REVERSE
      *    DISPLAY F-CINS LINE 24 REVERSE
      *    ACCEPT YAPRAK  LINE 25 UPDATE REVERSE
           IF YAPRAK = YAPRAK1  AND  F-CINS = F-CINS2   NEXT SENTENCE
              ELSE   GO ACIL2.
           MOVE SAAT     TO HZ-SAAT  MOVE DAKIKA TO HZ-DAKIKA
           MOVE AY-B     TO Z-AY     T-AY  AZ-AY   HZ-AY.
           MOVE GUN-B    TO T-GUN    Z-GUN AZ-GUN  HZ-GUN.
           MOVE CARI-KOD TO S-SIRA-NO OO-SIRA
           MOVE MASA-NO  TO MASA-NO1  AZ-MASA HZ-MASA.
           MOVE KISI  TO HZ-KISI KISI1
           MOVE GUN-1 TO GUN-11  MOVE 1 TO VAR.
           MOVE F-IND-YUZDE TO IND-YUZDE Z-IND-YUZDE.
      *    MOVE F-IND-YUZDE TO IND-YUZDE
           PERFORM GORUNTU.     MOVE SAYAC TO SON-SAYAC
           IF KK < SATIR-SAY1   PERFORM GORUNTUZ.
       ACIL1.
           GO ACIL.
       ACIL2. 
           CLOSE FIS.

           IF VAR = 1    NEXT  SENTENCE  ELSE  GO KDV1.
       
           OPEN INPUT SICIL       INITIALIZE S-AD S-SOY S-AD1
           MOVE OO-SIRA TO S-SIRA-NO
           READ SICIL RECORD KEY S-SIRA-NO
           CLOSE SICIL
           MOVE S-AD TO S-AD1.

           MOVE 0 TO CARI-TAKSIT CARI-INDIRIM
           MOVE S-SIRA-NO TO Y-CARI-NO   MOVE FF-CINS TO CA-CINS
           COMPUTE I-SAYAC2 =  YAPRAK1 + 10000
           MOVE I-SAYAC2  TO I-SAYAC   
           OPEN INPUT CARI
           READ CARI RECORD KEY CARI-NO
           CLOSE CARI.
           MOVE CARI-INDIRIM TO IND-TUTAR  Z-IND-TUTAR
           MOVE CARI-TAKSIT  TO ODEME-TUTAR Z-ODEME-TUTAR
      *    ACCEPT CARI-TAKSIT LINE 4 POSITION 1 REVERSE UPDATE
      *    MOVE INDIRIM TO Z-INDIRIM
           MOVE S-SIRA-NO TO S-SIRA-NO1
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY
                 YIL-B LINE 1 POSITION 77 REVERSE CONTROL CONTROL-VALUE
                 Z-GUN LINE 1 POSITION 38 REVERSE CONTROL CONTROL-VALUE
                  Z-AY LINE 1 POSITION 41 REVERSE CONTROL CONTROL-VALUE
             S-SIRA-NO LINE 2 POSITION 9  REVERSE CONTROL CONTROL-VALUE
                  S-AD LINE 2 POSITION 31 REVERSE CONTROL CONTROL-VALUE
      *          S-SOY LINE 2 POSITION 58 REVERSE CONTROL CONTROL-VALUE
                ADRES1 LINE 3 POSITION 9  LOW CONTROL CONTROL-VALUE
               VER-DAI LINE 4 POSITION 9  LOW CONTROL CONTROL-VALUE
     *     Z-IND-YUZDE LINE 5 POSITION 37 LOW CONTROL CONTROL-VALUE
           Z-IND-TUTAR LINE 5 POSITION 37 LOW CONTROL CONTROL-VALUE
           Z-ODEME-TUTAR LINE 5 POSITION 66 LOW CONTROL CONTROL-VALUE
              KDV-DAH3 LINE 1 POSITION 27 REVERSE CONTROL CONTROL-VALUE.
           PERFORM TABLO-TOPLAM
      *    PERFORM IND-HESAP THRU IND-HESAP2
           MOVE YAPRAK1 TO Z-YAPRAK HZ-YAPRAK AZ-YAPRAK   MOVE 0 TO MM.
      *    DISPLAY S-SIRA-NO LINE 4 POSITION 68 LOW CONTROL CONTROL-VALUE 
      *    DISPLAY AZ-MASA LINE 1 POSITION 21 LOW CONTROL CONTROL-VALUE
      *            HZ-KISI LINE 1 POSITION 33 LOW CONTROL CONTROL-VALUE
      *          HZ-GARSON LINE 1 POSITION 46 LOW CONTROL CONTROL-VALUE
           PERFORM BASLIKZ.
           GO SONLAMA.
           DISPLAY " " LINE 25 ERASE EOS
      *      "     Yçl Giriniz ....     " LINE 24 POSITION 35 REVERSE
            "F2_ AdisyonYaz, F6_ FaturaYaz, F7_HesapYaz, <PageUp>ôncekiF
      -"atura, F5_CariTakip" LINE 25 POSITION 1 LOW
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
 
       KDVE.
           IF YAPRAK1 > 2 AND DEMO = 1   PERFORM DEMO.
           IF YO = 27 MOVE 0 TO YO  GO YAPRAK1.
           IF YO = 52 OR 17 OR 3  MOVE 0 TO YO  GO YAPRAK1.
      *    IF YO = 1  OR 21   GO TABLO-TOPLAM.
      *    IF YO = 6   MOVE 6 TO SWW   GO S-KAYI.
           IF YO = 5   MOVE 8 TO SWW   MOVE 0 TO YO
               PERFORM MUS-RAPOR THRU BIT.
           IF YO = 26  GO YAPRAK1.
           IF YO = 53 OR 22 OR 4  MOVE 0 TO YO    GO GUN1.
       KDV1.
           IF YAPRAK1 > 2 AND DEMO = 1    PERFORM DEMO.
           MOVE 0 TO YO.    MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           PERFORM ALT-YAZ.

           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    IF MM = 0   DISPLAY
      *     "F1_Kayçt, F6_ Fatura Yaz,
      *"                "  LINE 25 POSITION 1 REVERSE
      *           ELSE     DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT KDV-DAH3 LINE 1 POSITION 27 UPDATE NO BEEP REVERSE
               CONTROL CONTROL-VALUE ON EXCEPTION YO   GO KDVE.
       GUN.
           IF DEMO = 1  PERFORM DEMO.
           IF YO = 27  GO YAPRAK1.
           IF YO = 52  OR 3 OR 17     MOVE 0 TO YO  GO KDV1.
           IF YO = 1   OR 21          GO TABLO-TOPLAM.
           IF YO = 2   MOVE 2 TO SWW  GO TABLO-TOPLAM.
      *    IF YO = 5   MOVE 0 TO YO   GO YED-FIS.
           IF YO = 6 MOVE "F" TO FAT MOVE 6 TO SWW MOVE 0 TO YO
              GO YAZICI.
           IF YO = 5    MOVE 8 TO SWW  MOVE 0 TO YO
              PERFORM MUS-RAPOR THRU BIT.
           IF YO = 7   MOVE 7 TO SWW      GO TABLO-TOPLAM.
           IF YO = 53 OR 4  MOVE 0 TO YO  GO TARIH1.
           IF YO = 26  GO YAPRAK1.
       GUN1.
           IF KDV-DAH3 = " " MOVE "H" TO  KDV-DAH3
              DISPLAY KDV-DAH3 LINE 1 POSITION 27  REVERSE.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOs
           IF MM = 0   DISPLAY
            "F1_Kayçt,F2_AdisyonYaz, F6_FaturaYaz, <F7>HesapYaz, F5_Cari
      -"Takip" LINE 25 POSITION 1 REVERSE ELSE
               DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT T-GUN LINE 1 POSITION 38  UPDATE NO BEEP REVERSE
              CONTROL CONTROL-VALUE  ON EXCEPTION YO
               MOVE 1 TO K   MOVE T-GUN TO Z-GUN  GO GUN.
       TARIH.
           MOVE T-GUN TO Z-GUN GUN-B AZ-GUN HZ-GUN.
      *    DISPLAY Z-GUN LINE 2 POSITION 9 LOW.
           IF YO = 27 MOVE 0 TO YO   GO  YAPRAK1.
           IF YO = 52 OR 17 OR 3   MOVE 0 TO YO   GO GUN1.
           IF YO = 1  OR 21  GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW   GO TABLO-TOPLAM.
      *    IF YO = 5  MOVE 0 TO YO    GO YED-FIS.
           IF YO = 6  MOVE "F" TO FAT   MOVE 6 TO SWW  MOVE 0 TO YO
              GO YAZICI.
           IF YO = 5  MOVE 8 TO SWW  MOVE 0 TO YO
              PERFORM MUS-RAPOR THRU BIT.
           IF YO = 26  GO YAPRAK1.
           IF YO = 53  OR 22 OR 4    MOVE 0 TO YO   GO S-KOD.
       TARIH1.
           MOVE T-GUN TO Z-GUN.
           IF T-GUN < 1 OR T-GUN > 31   OR  T-GUN = 0  GO GUN1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    DISPLAY " "  LINE 25 ERASE EOS
      *     "    Ay Giriniz ....  " LINE 24 POSITION 30 REVERSE
      *       CONTROL CONTROL-VALUE.
           IF MM = 0   DISPLAY
            "F1_Kayçt, F2_AdisyonYaz, F6_ Fatura Yaz, F5_CariTakip "
              LINE 25 POSITION 1 REVERSE
                  ELSE     DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT T-AY LINE 1 POSITION 41 UPDATE NO BEEP REVERSE
                  CONTROL CONTROL-VALUE   ON EXCEPTION YO
                  MOVE T-AY TO AY-B Z-AY AZ-AY  GO TARIH.
       KISI.
           IF YO = 27 OR 52 OR 3  MOVE 0 TO YO  GO KDV1.
           IF YO = 53 OR 22 OR 4  MOVE 0 TO YO  GO S-KOD.
           IF YO = 26  GO YAPRAK1.
           IF YO = 1  OR 21   GO TABLO-TOPLAM.
           IF YO = 2  MOVE 2 TO SWW   GO TABLO-TOPLAM.
           IF YO = 5  MOVE 0 TO YO    GO YED-FIS.
           IF YO = 7  MOVE 7 TO SWW   GO TABLO-TOPLAM.
           IF YO = 6  MOVE "F" TO FAT  MOVE 6 TO SWW  MOVE 0 TO YO 
              GO YAZICI.
      *    IF YO = 67 OR 68   PERFORM SAYFA.
       KISI1.
           MOVE 0 TO YO.
           DISPLAY " " LINE 25 ERASE EOS
            "F2_ AdisyonYaz, F6_ FaturaYaz, F7_ HesapYaz
      -"                 " LINE 25 POSITION 2 LOW
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    ACCEPT KISI1 LINE 1 POSITION 33 NO BEEP UPDATE REVERSE
      *       CONTROL CONTROL-VALUE CONVERT ON EXCEPTION YO
      *       MOVE KISI1 TO HZ-KISI KISI
      *       DISPLAY HZ-KISI LINE 1 POSITION 33 LOW   GO KISI.
      *    MOVE KISI1 TO HZ-KISI KISI.
       S-KOD.
           MOVE T-AY TO AY-B Z-AY AZ-AY HZ-AY.
       S-KOD2.
           IF YO = 27 OR 52 OR 17 OR 3  MOVE 0 TO YO  GO TARIH1.
           IF YO = 6 MOVE 6 TO SWW  MOVE 0 TO YO  GO S-KAYI.
           IF YO = 5 MOVE 8 TO SWW  MOVE 0 TO YO
              PERFORM MUS-RAPOR THRU BIT.
           IF YO = 26  GO YAPRAK1.
           IF YO = 53  OR 22 OR 4  MOVE 0 TO YO  GO SICIL-OKU.
           IF YO = 10 OR 9 OR 8    MOVE 1 TO K  MOVE S-SIRA-NO1 to ADI
              PERFORM BUYUK 13 TIMES  MOVE ADI TO S-SIRA-NO1 S-SIRA-NO
              DISPLAY S-SIRA-NO1 LINE 2 POSITION 9 REVERSE
              CONTROL CONTROL-VALUE    GO SIRA-NO.
       S-KOD1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
           IF MM = 0  DISPLAY
            "F1_Kayçt, F6_ Fatura Yaz, F10_Cari Liste,F9_AdCari, F8_Soya
      -"dCari F5_CariTakip  "    LINE 25 POSITION 1 REVERSE
                 ELSE     DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT S-SIRA-NO1 LINE 2 POSITION 9 UPDATE NO BEEP REVERSE
                CONTROL CONTROL-VALUE ON EXCEPTION YO
                MOVE S-SIRA-NO1 TO  S-SIRA-NO  GO S-KOD2.
           MOVE S-SIRA-NO1 TO S-SIRA-NO Z-YEV-NO.
       SICIL-OKU.
           MOVE 1 TO K.     MOVE S-SIRA-NO1 to ADI.
           PERFORM BUYUK 13 TIMES.
           MOVE ADI TO S-SIRA-NO1 S-SIRA-NO.
           DISPLAY S-SIRA-NO1 LINE 2 POSITION 9 REVERSE
                 CONTROL CONTROL-VALUE.

           OPEN INPUT SICIL.
           IF HA = "9(" DISPLAY " DOSYA BOZUK BAKIM YAPINIZ. "
                   LINE 25 POSITION 8 REVERSE BLINK
              "C:\FMUHASE>BAKIM SICIL.DAT YAZIN ve Enter."
                   LINE 25 POSITION 8 REVERSE BLINK
              ACCEPT HA LINE 25 POSITION 78 UPDATE LOW.

           IF HA = "35"  GO SOY1.
           MOVE S-SIRA-NO1 TO S-SIRA-NO Z-YEV-NO.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY  CLOSE SICIL
               INITIALIZE S-AD S-SOY   GO O-SICIL.
           CLOSE SICIL.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY S-AD LINE 2 POSITION 31 LOW CONTROL CONTROL-VALUE
                 ADRES1 LINE 3 POSITION 9  LOW CONTROL CONTROL-VALUE
                VER-DAI LINE 4 POSITION 9  LOW CONTROL CONTROL-VALUE
           MOVE S-AD TO S-AD1  MOVE VER-DAI TO VER-DAI1
           GO SONLAMA.
       SICIL-TANIT.
       ACIK.
           DISPLAY " " LINE 25 ERASE EOS
            " F1_ Kayçt, F6_ Fatura Yaz, F5_CariTakip
      -"            " LINE 25 POSITION 1 REVERSE     MOVE 1 TO AA.
       O-SICIL.
      *     MOVE 1 TO S-SIRA-NO.     OPEN INPUT SICIL.
      *     START SICIL KEY NOT LESS THAN O-SIRA INVALID KEY  GO O-S.
      * O-SICIL1.
      *     READ SICIL NEXT AT END  GO O-S.
      *     GO O-SICIL1.
       O-S.
      *     ADD 1 TO O-SIRA MOVE O-SIRA TO O-SIRA2 INITIALIZE SICIL-KAYIT
      *     CLOSE SICIL.
       AD-GIR.
           IF YAPRAK1 > 2 AND DEMO = 1  PERFORM DEMO.
           IF YO = 27 OR 52 OR 17 OR 3  GO S-KOD1.
           IF YO = 10 OR 9 OR 8      GO SIRA-NO.
           IF YO = 10 OR 9 OR 8  MOVE 1 TO K MOVE  S-AD1 to ADI
              PERFORM BUYUK 50 TIMES MOVE ADI TO  S-AD1
              DISPLAY  S-AD1 LINE 2 POSITION 31 REVERSE
               CONTROL CONTROL-VALUE           GO SIRA-NO.
           IF YO = 1  OR 21          GO TABLO-TOPLAM.
           IF YO = 6  MOVE 6 TO SWW  GO S-KAYI.
           IF YO = 5  MOVE 5 TO SWW  MOVE 0 TO YO
              PERFORM MUS-RAPOR THRU BIT.
           IF YO = 30  MOVE 0 TO YO  PERFORM INDIR.
           IF YO = 26 GO YAPRAK1.
           IF YO = 53 OR 22 OR 4     GO ADRESS1.
       AD-GIR1.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE 4 TO NEY
           IF MM = 0   DISPLAY
            "F1_Kayçt, F6_ Fatura Yaz, F10_Cari Liste,F9_AdCari, F8_Soya
      -"dCari F5_CariTakip  "    LINE 25 POSITION 1 REVERSE
                 ELSE     DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT S-AD1 LINE 2 POSITION 31 UPDATE NO BEEP REVERSE
               CONTROL CONTROL-VALUE ON EXCEPTION YO  GO AD-GIR.
           MOVE S-AD1 TO S-AD.
      *SOY-GIR.
      *    IF YO = 27 OR 52 OR 17 OR 3  GO AD-GIR1.
      *    IF YO = 1  OR 21   GO TABLO-TOPLAM.
      *    IF YO = 10 OR 9 OR 8      GO SIRA-NO.
      *    IF YO = 6  MOVE 6 TO SWW  GO S-KAYI.
      *    IF YO = 5  MOVE 8 TO SWW MOVE 0 TO YO PERFORM MUS-RAPOR THRU BIT.
      *    IF YO = 5  MOVE 0 TO YO   GO YED-FIS.
      *    IF YO = 4  GO E-RED.
      *    IF YO = 5  GO RAPOR.
      *    IF YO = 30 MOVE 0 TO YO  PERFORM INDIR.
      *    IF YO = 26 GO YAPRAK1.
      *    IF YO = 53 OR 22 OR 4  GO SOY-GIR2.
      *SOY-GIR1.
      *    MOVE S-AD1 TO S-AD.
      *    MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    IF MM = 0   DISPLAY
      *     "F1_Kayçt, F6_ Fatura Yaz, F10_Cari Liste,F9_AdCari, F8_Soya
      *"dCari F5_CariTakip  "    LINE 25 POSITION 1 REVERSE
      *          ELSE     DISPLAY " " LINE 25 ERASE EOS.
      *     DISPLAY "  Cari Soyadç Yazçnçz .....   "
      *             LINE 24 POSITION 51 REVERSE
      *    ACCEPT S-SOY1 LINE 2 POSITION 58 UPDATE NO BEEP REVERSE
      *        CONTROL CONTROL-VALUE ON EXCEPTION YO  GO SOY-GIR.
      *    MOVE S-SOY1 TO S-SOY.

       SOY-GIR2.
           IF S-SIRA-NO1 = SPACES  NEXT SENTENCE  ELSE  GO ADRESS.
           OPEN INPUT SICIL.
           IF HA = "9(" DISPLAY "DOSYA BOZUK BAKIM YAP."
                   LINE 25 POSITION 1 REVERSE BLINK
                ACCEPT HA LINE 25 POSITION 78 UPDATE LOW.
           IF HA = "35"  GO SOY1.
           READ SICIL RECORD KEY S-ADSOY INVALID KEY   CLOSE SICIL
                GO AD-GIR1.
           DISPLAY S-SIRA-NO LINE 2 POSITION 9 REVERSE
                   CONTROL CONTROL-VALUE
           MOVE S-SIRA-NO TO S-SIRA-NO1   MOVE VER-DAI TO VER-DAI1
           CLOSE SICIL.
           GO KDVE.
       ADRESS.
           IF YAPRAK1 > 2 AND DEMO = 1   PERFORM DEMO.
           IF YO = 27 OR 17 GO S-KOD1.
           IF YO = 52 OR 17 OR 3  GO AD-GIR1.
           IF YO = 1  OR 21   GO TABLO-TOPLAM.
      *    IF YO = 6   MOVE 6 TO SWW  GO S-KAYI.
      *    IF YO = 5   MOVE 8 TO SWW  MOVE 0 TO YO
      *    PERFORM MUS-RAPOR THRU BIT.
           IF YO = 26  GO YAPRAK1.
           IF YO = 52  GO AD-GIR1.
           IF YO = 53  OR 22 OR 4  GO V-DAI1.
       ADRESS1.
           MOVE 1 TO K.       MOVE S-AD1 TO ADI.
           PERFORM BUYUK 50 TIMES.
           MOVE ADI TO S-AD1 S-AD.
           DISPLAY S-AD1 LINE 2 POSITION 31 REVERSE
                 CONTROL CONTROL-VALUE.

      *     MOVE S-AD1 TO S-AD.
           IF YAPRAK1 > 2 AND DEMO = 1  PERFORM DEMO.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    IF MM = 0   DISPLAY "F1_Kayçt, F6_ Fatura Yaz,
      *"                " LINE 25 POSITION 1 REVERSE
      *           ELSE    DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT ADRES1 LINE 3 POSITION 9 UPDATE NO BEEP REVERSE
                 CONTROL CONTROL-VALUE ON EXCEPTION YO GO ADRESS.
       V-DAI.
           IF YAPRAK1 > 2 AND DEMO = 1   PERFORM DEMO.
           IF YO = 27 OR 17 GO S-KOD1.
           IF YO = 1  OR 21   GO TABLO-TOPLAM.
           IF YO = 26  GO YAPRAK1.
           IF YO = 52  GO ADRESS1.
           IF YO = 53  OR 22 OR 4  GO S-KAYI.
       V-DAI1.
           MOVE S-AD1 TO S-AD.
           IF YAPRAK1 > 2 AND DEMO = 1  PERFORM DEMO.
           MOVE 0 TO YO.    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    IF MM = 0   DISPLAY "F1_Kayçt, F6_ Fatura Yaz,
      *"                " LINE 25 POSITION 1 REVERSE
      *           ELSE    DISPLAY " " LINE 25 ERASE EOS.
           ACCEPT VER-DAI1 LINE 4 POSITION 9 UPDATE NO BEEP REVERSE
                 CONTROL CONTROL-VALUE ON EXCEPTION YO GO V-DAI.
       S-KAYI.
      *     MOVE S-SOY1 TO S-SOY.
           MOVE VER-DAI1 TO VER-DAI
           OPEN I-O SICIL.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
        
      *     MOVE O-SIRA2    TO O-SIRA.
      *    READ SICIL RECORD KEY S-SIRA-NO INVALID KEY   CLOSE SICIL
      *        INITIALIZE S-AD S-SOY     GO KDVE.
           WRITE SICIL-KAYIT INVALID KEY REWRITE SICIL-KAYIT.
           CLOSE SICIL.
       INDI.
           IF YAPRAK1 > 2 AND DEMO = 1  PERFORM DEMO.
           IF YO = 27 OR 52 OR 17 OR 3  MOVE 0 TO YO  GO V-DAI1.
           IF YO = 5   MOVE 8 TO SWW    MOVE 0 TO YO
               PERFORM MUS-RAPOR THRU BIT.
           IF YO = 26  GO YAPRAK1.
           IF YO = 53 OR 22 OR 4  MOVE 0 TO YO  GO SONLAMA.
      *    DISPLAY " "  LINE 3 POSITION 80 LOW.
           ACCEPT IND-TUTAR LINE 5 POSITION 37 REVERSE UPDATE NO BEEP
                  CONTROL CONTROL-VALUE ON EXCEPTION YO  GO INDI.
       SONLAMA.
           PERFORM TABLO-TOPLAM.      MOVE IND-TUTAR TO Z-IND-TUTAR.
           DISPLAY Z-IND-TUTAR LINE 5 POSITION 37 LOW CONTROL
                   CONTROL-VALUE.
           IF AA = 0   DISPLAY " " LINE 25 ERASE EOS
                     " F1_ Kayçt " LINE 25 POSITION 1 LOW   ELSE
             DISPLAY " " LINE 25 ERASE EOS
              "F1_Kayçt,  " LINE 25 POSITION 1 REVERSE.
           MOVE 1 TO K L.   MOVE 0 TO K1.
       SONLA.
           MOVE KK TO S-SON.    MOVE 1 TO K JS L.
           MOVE SATIR-SAYISI TO SONA SONZ.
           COMPUTE SON-1  = SONA - 1.
           COMPUTE SONZ-1 = SONZ - 1.       MOVE 70 TO DON DONZ.
           COMPUTE DON-1  = DON  - 1.       COMPUTE DONZ-1 = DONZ - 1.
       Z1.
           IF YAPRAK1 > 2 AND DEMO = 1
              DISPLAY " DEMO PROGRAM-Bilgi Yazçlçm. "
               LINE 4 POSITION 25 REVERSE      GO YAPRAK1.
           INITIALIZE FAT
           IF SAF = 1  DISPLAY " F1_ Kayçt " LINE 25 POSITION 1 REVERSE.
      *     " F1_ Son, F2_ Fatura Yaz, F6_NakliYekÅn" LINE 25 POSITION 1
      *       REVERSE ELSE     DISPLAY
      *     " F1_Kayçt, F7_SatçrSil, Shift+F5_KDV Ekle, Shift+F6_KDV Äçk,  
      *"Shift+F7_Kdv YÅkle   " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = JS + BAS-SATIR.
      *    IF L < 13  PERFORM BAK.
           MOVE 0 TO ADA.        MOVE 1 TO S.
      *    MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           IF L = 1  AND K = 0   GO TARIH1.
      *    IF L = 1  AND K = 15  AND (YO = 13 OR 19)  GO ACIKLA.
      *    IF L = 5  AND K = 15  GO ACIKLA.
      *    IF K = 15 AND L = 1   MOVE 1 TO K L.
      *    DISPLAY K          LINE 4 POSITION 7 REVERSE
      *    DISPLAY Y-SAYAC(K) LINE 4 POSITION 1 LOW.
      *    DISPLAY L  LINE 23 POSITION  8 LOW.
      *    DISPLAY K1 LINE 25 POSITION 79 LOW.
      *    DISPLAY U-ADI(K)  LINE 2 POSITION 21 REVERSE.
           MOVE 0 TO YO SWW
           GO 1 2 3 4 5 6 7 DEPENDING L.
       1.
           MOVE 1 TO L     MOVE AY-B TO Z-AY.
           MOVE 0 TO YOK.  PERFORM BASLIKZ.   PERFORM ALT-YAZ
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY GARSON-ADI(K) LINE 3 POSITION 64 LOW
            " " LINE 25 ERASE EOS
           "F1_Kayçt, F10_örÅn,F8_StokTakip, F6_FaturaYaz, F5_CariTakip,
      -" Ctrl+F2_òndirim" LINE 25 POSITION 1 REVERSE
           ACCEPT HESAPNO(K) LINE K1 POSITION 1 UPDATE REVERSE
             PROMPT NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
             DISPLAY HESAPNO(K) LINE K1 POSITION 1 LOW
             MOVE HESAPNO(K) TO HESAP-KOD HESAP-NO HESAP-KOD5
      *      MOVE B-TUTAR(K) TO Z-KDVSIZ(K) DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 21 LOW
            PERFORM HESAP THRU HESAP1    MOVE KDV-ORAN TO KDV-ORAN1(K)
            MOVE IND-VAR TO INDIR-VAR(K) MOVE H-FIYAT TO D-FIYAT(K)
            MOVE FIYAT2 TO D-FIYAT2(K)   MOVE FIYAT3  TO D-FIYAT3(K)
            MOVE FIYAT4 TO D-FIYAT4(K)   MOVE KDV-DAHIL TO KDV-DAH(K)
            GO AAA.

           MOVE HESAPNO(K) TO HESAP-KOD HESAP-NO HESAP-KOD5.
           DISPLAY HESAPNO(K) LINE K1 POSITION 1 LOW
           PERFORM HESAP THRU HESAP1     MOVE KDV-ORAN TO KDV-ORAN1(K)
           MOVE KDV-DAHIL TO KDV-DAH(K)  MOVE IND-VAR  TO INDIR-VAR(K)
           MOVE H-FIYAT   TO D-FIYAT(K)  MOVE FIYAT2   TO D-FIYAT2(K)
           MOVE FIYAT3    TO D-FIYAT3(K) MOVE FIYAT4   TO D-FIYAT4(K)
           DISPLAY DIZ-ADI2(K) LINE 5 POSITION 1 REVERSE
           IF YOK = 1     MOVE 0 TO YO   GO HESAP-AC.
           GO SAGA.
       2.
      *     IF BIRIMF(K) = 0    MOVE D-FIYAT(K) TO BIRIMF(K).
      *************       MALZEME  ADI           ***************
      *    DISPLAY Z-CESIT-ADI2(K) LINE 4 POSITION 58 LOW
      *    DISPLAY U-ADI(K) LINE 4 POSITION 12 LOW.
           IF YOK = 1  PERFORM MAL-TANIT   INITIALIZE HESAP-ADI1 YO
              GO HESAP-AC.
           MOVE 2 TO L 
           MOVE 0 TO ADA.   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
             "  Harfi Belirtip  örÅn Adç Arama.          "
             LINE 25 POSITION 1 REVERSE CONTROL CONTROL-VALUE
            "F10_Alfabetik  örÅn Liste(òlk Harfi Belirt), F8_StokTakip "
             LINE 25 POSITION 37 REVERSE
      *      "F1_Kayçt, F2_Yaz, F5_  örÅn Stok Rapor, ònsert_ östtenKopya"
      *       LINE 25 POSITION 1 REVERSE
           ACCEPT HESAPNOA(K) LINE K1 POSITION 10 UPDATE REVERSE
             NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO MOVE 4 TO ADA
           DISPLAY HESAPNOA(K) LINE K1 POSITION 10   GO AAA.
           DISPLAY HESAPNOA(K) LINE K1 POSITION 10.
           GO SAGA.
       3.
           MOVE 0 TO ADA.      MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
      *      "  Harfi Belirtip  örÅn Kod Arama.       "
      *        LINE 25 POSITION 1 REVERSE CONTROL CONTROL-VALUE
      *      "F10_Alfabetik  örÅn Plan(òlk Harfi Belirt)"
      *        LINE 25 POSITION 39 REVERSE
      *      "F1_Kayçt, F2_Yaz, F5_  örÅn Rapor, ònsert_ östtenKopya"
      *         LINE 25 POSITION 10 REVERSE
           "F1_Kayçt, F2_Ad.Yaz, F5_CariRapor, F8_StokTakip, F7_HesapYaz 
      -",F6_ Fatura Yaz  " LINE 25 POSITION 1 REVERSE
           ACCEPT MIKTAR(K) LINE K1 POSITION 16 UPDATE REVERSE
                  NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
             MOVE MIKTAR(K) TO Z-MIKTAR(K)  MOVE 4 TO ADA
             DISPLAY Z-MIKTAR(K) LINE K1 POSITION 16 low  GO AAA.
           MOVE MIKTAR(K) TO Z-MIKTAR(K)
           DISPLAY Z-MIKTAR(K) LINE K1 POSITION 16 low    GO SAGA.
       4.
      *******************    öRöN FòYATI           **************
           DISPLAY " " LINE 25 ERASE EOS
           "F1_Kayçt, F2_Ad.Yaz, F5_CariTakip, F8_StokTakip, F7_HesapYaz
      -", F6_ Fatura Yaz  " LINE 25 POSITION 1 REVERSE
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
      *    DISPLAY TUR(K) LINE K1 POSITION 11 LOW.
      *    IF BIRIMF(K) = 0   MOVE D-FIYAT(K) TO BIRIMF(K).
           ACCEPT BIRIMF(K) LINE K1 POSITION 25 REVERSE UPDATE
              NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
              MOVE BIRIMF(K) TO Z-KDVLI(K) KDVLI1(K)
              PERFORM F-YAZ22    PERFORM HES
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 25 LOW    GO AAA.
           MOVE BIRIMF(K) TO Z-KDVLI(K) KDVLI1(K).
       F-YAZ22.
          IF BIRIMF(K) = .1  MOVE D-FIYAT(K)  TO BIRIMF(K) Z-KDVLI(K).
          IF BIRIMF(K) = .2  MOVE D-FIYAT2(K) TO BIRIMF(K) Z-KDVLI(K).
          IF BIRIMF(K) = .3  MOVE D-FIYAT3(K) TO BIRIMF(K) Z-KDVLI(K).
          IF BIRIMF(K) = .4  MOVE D-FIYAT4(K) TO BIRIMF(K) Z-KDVLI(K).
       HES.
          IF FF-CINS = 1  MOVE TS-TUTAR TO BORCLANMA.
          IF FF-CINS = 2  MOVE TS-TUTAR TO ODEME-MIKTAR.
          COMPUTE B-TUTAR(K)  ROUNDED = BIRIMF(K) * MIKTAR(K)
          IF (KDV-DAH3 = "E" OR "e")
             COMPUTE KDV-MIKTAR(K) ROUNDED = BIRIMF(K) * MIKTAR(K)
                  / (100 + KDV-ORAN1(K) ) * KDV-ORAN1(K)
             COMPUTE STUTAR(K) ROUNDED = BIRIMF(K) * MIKTAR(K).

          IF (KDV-DAH3 = "H" OR "h" OR " ")
             COMPUTE KDV-MIKTAR(K) ROUNDED = BIRIMF(K) * MIKTAR(K)
              / 100 * KDV-ORAN1(K)
             COMPUTE STUTAR(K) ROUNDED = BIRIMF(K) * MIKTAR(K)
                + KDV-MIKTAR(K).
      *    DISPLAY KDV-ORAN1(K)  LINE 16 POSITION 1 UPDATE REVERSE
      *    DISPLAY KDV-DAH3  LINE 16 POSITION 1 UPDATE REVERSE
      *    ACCEPT KDV-MIKTAR(K) LINE 17 POSITION 1 UPDATE REVERSE
           MOVE KDV-MIKTAR(K) TO Z-KDV-MIKTAR(K)
           MOVE BIRIMF(K)     TO Z-KDVLI(K) KDVLI1(K)
           MOVE B-TUTAR(K)    TO ZB-TUTAR(K)
           DISPLAY Z-KDVLI(K)  LINE K1 POSITION 25 LOW.
           DISPLAY ZB-TUTAR(K) LINE K1 POSITION 40 LOW.
           PERFORM TABLO-TOPLAM.
      *    PERFORM IND-HESAP THRU IND-HESAP2.
      *    DISPLAY Z-KDV-MIKTAR(K) LINE K1 POSITION 69 LOW.
       HES2.
           GO SAGA.
       5.
      ****************      TOPLAM TUTAR              **************
           DISPLAY " "  LINE 25 ERASE EOS
            "F1_Kayçt, F2_Adisyon Yaz, ònsert_ östtenKopya "
                     LINE 25 POSITION 1 REVERSE.
      *", Shift+F5_ òndirimOranç " LINE 25 POSITION 1 REVERSE.
      *     DISPLAY GARSON-ADI(K) LINE 4 POSITION 63 LOW.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE 5 TO L
           ACCEPT B-TUTAR(K) LINE K1 POSITION 40 UPDATE REVERSE
                NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
                MOVE B-TUTAR(K) TO ZB-TUTAR(K)
                DISPLAY ZB-TUTAR(K) LINE K1 POSITION 40 LOW  GO AAA.
           MOVE B-TUTAR(K) TO ZB-TUTAR(K)
           DISPLAY ZB-TUTAR(K) LINE K1 POSITION 40 LOW
           IF BIRIMF(K)  = 0
              COMPUTE BIRIMF(K) ROUNDED = B-TUTAR(K) / MIKTAR(K)
              MOVE BIRIMF(K) TO Z-KDVLI(K) KDVLI1(K)
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 25 LOW.
      *   IF ( KDV-DAH3 = "E" OR "e" )
      *      COMPUTE KDV-MIKTAR(K) ROUNDED = BIRIMF(K) * MIKTAR(K)
      *           / (100 + KDV-ORAN1(K) ) * KDV-ORAN1(K)
      *      COMPUTE STUTAR(K)  ROUNDED = BIRIMF(K) * MIKTAR(K).
      *    IF (KDV-DAH3 = "H" OR "h" OR " ")
      *      COMPUTE KDV-MIKTAR(K) ROUNDED = BIRIMF(K) * MIKTAR(K)
      *       / 100 * KDV-ORAN1(K)
      *      COMPUTE STUTAR(K) rounded = BIRIMF(K) * MIKTAR(K) +
      *              KDV-MIKTAR(K).
           PERFORM TABLO-TOPLAM  GO SAGA.
       6.
      ************    AÄIKLAMA   ***********
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY " "  LINE 25 ERASE EOS
      * "≥ Aáçklama           " LINE  5 POSITION 60 REVERSE CONTROL CONTROL-VALUE
              "F1_Kayçt, F2_Yaz, F5_ CariTakip , ònsert_ östtenKopya"
             LINE 25 POSITION 10 REVERSE   L LINE 25 POSITION 78 REVERSE
      *     MOVE 1 TO G        COMPUTE G2 = 1 + BAS-SATIR.
      *     PERFORM 2-EKRAN SATIR-SAYISI TIMES
           MOVE 6 TO L
           ACCEPT ACIKLAMA(K) LINE K1 POSITION 56 UPDATE REVERSE
              PROMPT NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
      *     MOVE BAS-SATIR TO G2 MOVE 1 TO G  COMPUTE G2 = 1 + BAS-SATIR
      *       PERFORM 1-EKRAN SATIR-SAYISI TIMES   MOVE 0 TO SW YO
              DISPLAY ACIKLAMA(K) LINE K1 POSITION 56 LOW
      *        ACCEPT YO LINE 25 POSITION 78 REVERSE UPDATE LOW
                 GO AAA.
      *    ADD SATIR-SAYISI TO T    MOVE T TO K   MOVE 0 TO SW YO.
      *    DISPLAY ACIKLAMA(K) LINE K1 POSITION 56 LOW.
      *    MOVE BAS-SATIR TO G2  MOVE 1 TO G  COMPUTE G2 = 1 + BAS-SATIR
      *    PERFORM 1-EKRAN SATIR-SAYISI TIMES   MOVE 0 TO SW YO
      *    PERFORM BASLIKZ.
           GO SAGA.
       7.
           DISPLAY " " LINE 25 ERASE EOS
             "F1_Kayçt, F2_Fatura Yaz, ònsert_östSatçrKopya"
                 LINE 25 POSITION 1 REVERSE.
           ACCEPT IPTAL1(K) LINE K1 POSITION 77 UPDATE REVERSE
              NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
              DISPLAY IPTAL1(K) LINE K1 POSITION 77  LOW  GO AAA.
       8.
           DISPLAY " " LINE 25 ERASE EOS
            "F2_ AdisyonYaz, F6_ FaturaYaz, F7_ HesapYaz, <F10> Personel
      -" Liste,<F9>AlfaPersonel " LINE 25 POSITION 1 REVERSE
           DISPLAY GARSON-ADI(K) LINE 3 POSITION 64 LOW.
      *    PERFORM BASLIKZ.
           PERFORM ALT-YAZ        
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE 7 TO L
           ACCEPT GARSON-KOD1(K) LINE K1 POSITION 76 NO BEEP UPDATE
             REVERSE CONTROL CONTROL-VALUE CONVERT ON EXCEPTION YO
             MOVE GARSON-KOD1(K) TO G-SIRA-NO
             PERFORM GARSON-OKU     MOVE G-AD TO GARSON-ADI(K)
             DISPLAY GARSON-ADI(K)  LINE 3 POSITION 64 LOW.
             DISPLAY GARSON-KOD1(K) LINE K1 POSITION 76 LOW
             MOVE GARSON-KOD1(K) TO HZ-GARSON       GO AAA.
           MOVE GARSON-KOD1(K) TO G-SIRA-NO       PERFORM GARSON-OKU.
           MOVE G-AD TO GARSON-ADI(K).
           DISPLAY GARSON-KOD1(K) LINE K1 POSITION 76 LOW.
           DISPLAY GARSON-ADI(K) LINE 3 POSITION 64 LOW.
           GO SAGA.
       9.
           DISPLAY " " LINE 25 ERASE EOS
             "F1_Kayçt, F2_Fatura Yaz, ònsert_östSatçrKopya"
                 LINE 25 POSITION 1 REVERSE.
           ACCEPT KDV-MIKTAR(K) LINE K1 POSITION 69 UPDATE REVERSE
              NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO
              MOVE KDV-MIKTAR(K) TO Z-KDV-MIKTAR(K)
              DISPLAY Z-KDV-MIKTAR(K) LINE K1 POSITION 69  LOW  GO AAA.
       AAA.
           IF YO = 9   AND  L = 1
                  GO HESAP-LISTE.
           IF YO = 5 MOVE 8 TO SWW   MOVE 0 TO YO
                     PERFORM MUS-RAPOR THRU BIT.
           PERFORM TABLO-TOPLAM
           DISPLAY DIZ-ADI2(K) LINE 5 POSITION 1 REVERSE
      *    DISPLAY GARSON-ADI(K) LINE 3 POSITION 64 LOW.
      *    IF (YAPRAK1 = 1 OR 2 OR 3) AND DEMO = 1  PERFORM DEMO.
      *    ACCEPT YO LINE 25 POSITION 1 REVERSE UPDATE.
           IF YO = 27 MOVE 0 TO YO  GO S-KOD1.
           IF YO = 21 MOVE "òòòòòòòòòòòòòòòòòòòòòòòòòòòòòòòòò" TO IPTALX
             DISPLAY " FATURA òPTAL EDòLDò  !!!... "
                LINE 21 POSITION 3 REVERSE BEEP
             DISPLAY " FATURA òPTAL EDòLDò  !!!... "
                LINE 22 POSITION 3 REVERSE BEEP   GO KAYIT.
           IF YO = 22  MOVE 0 TO YO  GO TOP-ESIT.
           IF YO = 10  AND (L = 1 OR 2) GO HESAP-LISTE.
           IF (YO = 10 OR 9)  AND  L = 7  GO GARSON-NO.
           IF YO = 5   GO RAPOR.
           IF YO = 8   GO STOK-RAPOR.
           IF YO = 54  AND K NOT GREATER THAN 28  AND  K > 1
              GO ISIM-KOPYA.
           IF YOK = 1  PERFORM MAL-TANIT  MOVE 0 TO YO  GO HESAP-AC.
           IF YO = 1   MOVE SAAT1 TO SAAT MOVE DAKIKA1 TO DAKIKA
              GO TABLO-TOPLAM.
      *    IF (YO = 17 OR 3 OR 52) AND K = 1 AND  L = 1  GO TARIH1.
           IF YO = 52 AND K = 1  MOVE 0 TO YO   GO INDI.
           IF YO = 52  AND K1 =  BAS-SATIR1  AND  K NOT = 1
            MOVE BAS-SATIR TO K1 SUBTRACT 1 FROM K GIVING T  MOVE T TO K
            PERFORM GORZ SATIR-SAYISI TIMES  MOVE T TO K  GO Z1.
           IF YO = 52 GO YUKARI.
           IF YO = 53 AND K1 > SATIR-SAY2  MOVE BAS-SATIR TO K1
              SUBTRACT SATIR-SAY-1 FROM K
              PERFORM GORUNTUZ2 SATIR-SAYISI TIMES      GO Z1.
      *    IF (YO = 13 OR 4) AND K1 = 23 AND L = 7
      *    IF (YO = 13 OR 4) AND L = 7 MOVE BAS-SATIR TO K1 SUBTRACT 20 FROM K
      *       PERFORM GORUNTUZ2 SATIR-SAYISI TIMES   MOVE 1 TO L  GO Z1.
           IF YO = 53  GO ASAGI.
           IF YO = 8   GO SILME.
           IF YO = 7   MOVE 7 TO SWW      GO TABLO-TOPLAM.
           IF YO = 13 OR 56 OR 19 OR 4    ADD 1 TO L  GO Z1.
      *    IF YO = 3 AND L = 7 DISPLAY L LINE 22 POSITION 1 REVERSE
      *      ACCEPT YO LINE 25 POSITION 1 REVERSE UPDATE
      *      PERFORM BASLIKZ SUBTRACT 1 FROM L MOVE COLOR-NAME(8) TO FOREGROUND-COLOR
      *      MOVE 1 TO G       COMPUTE G2 = 1 + BAS-SATIR.
      *     PERFORM 1-EKRAN SATIR-SAYISI TIMES  PERFORM GORUNTUZ 14 TIMES GO Z1.
           IF YO = 17  OR 57 OR 3      SUBTRACT 1 FROM L  GO Z1.
           IF YO = 23  MOVE 0 TO YO PERFORM INDIR.
      *    IF YO = 30  GO KDV-EKLE.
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
           IF YO = 6   MOVE "F" TO FAT   MOVE 6 TO SWW   MOVE 0 TO YO
              GO YAZICI.
           IF YOK = 1  MOVE 0 TO YO   GO HESAP-AC.
      *    IF YO = 52  AND K = 1 AND L = 1  GO YIL1.
           GO Z1.
       EN-SOL.
           MOVE 1 TO L.         GO Z1.
       YUK-PEC.
           IF K < 23     MOVE BAS-SATIR TO K1 N   MOVE 1 TO T K
              PERFORM GORZ SATIR-SAYISI TIMES   MOVE T TO K
              MOVE 1 TO N JS  GO Z1.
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
           DISPLAY HESAPNO(K) LINE K1 POSITION 1  LOW
                        CONTROL CONTROL-VALUE
                  HESAPNOA(K) LINE K1 POSITION 10 LOW
                  Z-MIKTAR(K) LINE K1 POSITION 16 LOW
     **           Z-KDVSIZ(K) LINE K1 POSITION 40 LOW
                   Z-KDVLI(K) LINE K1 POSITION 25 LOW
                  ZB-TUTAR(K) LINE K1 POSITION 40 LOW
                  ACIKLAMA(K) LINE K1 POSITION 56 LOW
                    IPTAL1(K) LINE K1 POSITION 77 LOW
      *       Z-KDV-MIKTAR(K) LINE K1 POSITION 69 LOW
      *           ACIKLAMA(K) LINE K1 POSITION 69 LOW.
           ADD 1 TO K.          MOVE K TO S-SON.
       GORUNTUZ2.
           ADD 1 TO K K1
           DISPLAY HESAPNO(K) LINE K1 POSITION 1  LOW
                      CONTROL CONTROL-VALUE
                  HESAPNOA(K) LINE K1 POSITION 10 LOW
                  Z-MIKTAR(K) LINE K1 POSITION 16 LOW
      *           Z-KDVSIZ(K) LINE K1 POSITION 54 LOW
                   Z-KDVLI(K) LINE K1 POSITION 25 LOW
                  ZB-TUTAR(K) LINE K1 POSITION 40 LOW
                  ACIKLAMA(K) LINE K1 POSITION 56 LOW
                    IPTAL1(K) LINE K1 POSITION 77 LOW.
           IF IPTAL1(K) = "ò" OR "i" or "I" display
              " òPTAL EDòLDò. " LINE K1 POSITION 56 REVERSE.

       1-EKRAN.
           DISPLAY
      *            HESAPNO(K) LINE K1 POSITION 1  LOW   CONTROL CONTROL-VALUE
      *           HESAPNOA(K) LINE K1 POSITION 10 LOW
      *           Z-MIKTAR(K) LINE K1 POSITION 16 LOW
      *            Z-KDVLI(G) LINE G2 POSITION 25 LOW
                  ZB-TUTAR(G) LINE G2 POSITION 40 LOW
               GARSON-KOD1(G) LINE G2 POSITION 76 LOW.
           ADD 1 TO G G2.
      *    MOVE K TO S-SON.

       2-EKRAN.
           DISPLAY  ACIKLAMA(G) LINE G2 POSITION 56 LOW.
           ADD 1 TO G G2.
       ASAGI.
           IF JS > SON-1   MOVE SONA TO JS   ELSE   ADD 1 TO K JS.
           DISPLAY DIZ-ADI2(K) LINE 5 POSITION 1 REVERSE
           GO Z1.
       YUKARI.
           IF JS < 2       MOVE 1 TO JS    ELSE   SUBTRACT 1 FROM K JS.
           DISPLAY DIZ-ADI2(K) LINE 5 POSITION 1 REVERSE
           GO Z1.
       SAGA.
      *    IF L > 19   MOVE 1 TO KK  PERFORM GORUNTUZ 18 TIMES       PERFORM BASLIKZ.   GO Z1.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           IF L > 6 AND K1 < 22    MOVE 1 TO L   ADD 1 TO K JS
                    ELSE   ADD 1 TO L.
           GO Z1.

       SOLA.
           IF L = 7  PERFORM BASLIKZ   SUBTRACT 1 FROM L
              MOVE COLOR-NAME(8) TO FOREGROUND-COLOR
              MOVE 1 TO G   COMPUTE G2 = 1 + BAS-SATIR.
           PERFORM 1-EKRAN SATIR-SAYISI TIMES    GO Z1.
           IF L = 1 AND K = 1  GO GUN1.
           IF L = 1 AND K > 1  MOVE 6 TO L  SUBTRACT 1 FROM K JS
                        ELSE                SUBTRACT 1 FROM L.
           GO Z1.

       ISIM-KOPYA.
           IF L = 1  AND  YO = 54 AND K > 1     COMPUTE K3 = K - 1 
              MOVE HESAPNO(K3) TO HESAPNO(K) HESAP-KOD  GO Z1.
           IF L = 2 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE HESAPNOA(K3) TO HESAPNOA(K)  GO Z1.
           IF L = 3 AND YO = 54 AND K > 1       COMPUTE K3 = K - 1
              MOVE MIKTAR(K3) TO MIKTAR(K)      GO Z1.
           IF L = 4 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE BIRIMF(K3) TO BIRIMF(K)        GO Z1.
           IF L = 5 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE B-TUTAR(K3) TO B-TUTAR(K)    GO Z1.
           IF L = 6 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE ACIKLAMA(K3) TO ACIKLAMA(K)   GO Z1.
           IF L = 7 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE GARSON-KOD1(K3) TO GARSON-KOD1(K)   GO Z1.
           IF L = 8 AND  YO = 54 AND K > 1      COMPUTE K3 = K - 1
              MOVE KDV-MIKTAR(K3) TO KDV-MIKTAR(K)   GO Z1.
           MOVE 0 TO YO.
           GO Z1.
       GORUNTU.
           ADD 1 TO KK.     MOVE KKDVLI1 TO Z-KDVLI(KK) BIRIMF(KK).
           MOVE KKDVSIZ     TO Z-KDVSIZ(KK) B-TUTAR(KK).
           MOVE KKDV-MIKTAR TO Z-KDV-MIKTAR(KK) KDV-MIKTAR(KK).
           MOVE MMIKTAR     TO MIKTAR(KK) Z-MIKTAR(KK).
           MOVE KKDV-ORAN   TO KDV-ORAN1(KK)
           MOVE KDV-DAHI    TO KDV-DAH3
           MOVE HESAP-KOD   TO HESAPNO(KK) HESAP-NO.
           MOVE SAYAC       TO Y-SAYAC(KK)
           MOVE ACIKLA      TO ACIKLAMA(KK)
           PERFORM K-HESAP THRU K-HESAP1.
           MOVE HESAP-ADI  TO DIZ-ADI2(KK)
           MOVE IND-VAR TO INDIR-VAR(KK)  MOVE HESAP-ADI TO HESAPNOA(KK)
           MOVE KDV-ORAN   TO KDV-ORAN1(KK)
           MOVE S-SIRA-NO  TO S-SIRA-NO1   MOVE KISI TO KISI1.
           MOVE GARSON-KOD TO GARSON-KOD1(KK) G-SIRA-NO
           MOVE IPTAL TO IPTAL1(KK)
      *    PERFORM GARSON-OKU.
           MOVE G-AD TO GARSON-ADI2(KK) GARSON-ADI(KK)
           MOVE TUTAR  TO B-TUTAR(KK) ZB-TUTAR(KK)
           ADD B-TUTAR(KK) TO TB-TUTAR.  ADD KDV-MIKTAR(KK) TO T-KDV.
           IF (KDV-DAH3 = "E" OR "e")
              COMPUTE STUTAR(KK)  ROUNDED = BIRIMF(KK) * MIKTAR(KK)
              ADD STUTAR(KK) TO TS-TUTAR.
           IF (KDV-DAH3 = "H" OR "h" or " ")
             COMPUTE STUTAR(KK)  ROUNDED = BIRIMF(KK)*MIKTAR(KK)
               + KDV-MIKTAR(KK)
             ADD STUTAR(KK) TO TS-TUTAR.
      *    DISPLAY KDV-ORAN1(KK) LINE 4 POSITION 1 REVERSE
      *    DISPLAY KDV-DAH3 LINE 5 POSITION 1 REVERSE
      *    DISPLAY STUTAR(KK) LINE 6 POSITION 1 REVERSE
      *    DISPLAY MIKTAR(KK) LINE 7 POSITION 1 REVERSE
      *    ACCEPT  B-TUTAR(KK) LINE 8 POSITION 1 UPDATE REVERSE.
      *    MOVE MASA-NO TO MASA-NO1
      *    PERFORM GARSON-OKU MOVE G-AD TO HZ-GARSON MOVE ACIKLA TO ACIKLAMA(KK)
      *    COMPUTE B-TUTAR(KK) = BIRIMF(KK) * MIKTAR(KK).
      *    MOVE B-TUTAR(KK) TO ZB-TUTAR(KK).
       GORUNTUZ.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           COMPUTE KK1 = KK + BAS-SATIR.
           DISPLAY
            " 
      -"                "  LINE KK1 POSITION 3 LOW
               HESAPNO(KK) LINE KK1 POSITION 1 LOW CONTROL CONTROL-VALUE
              HESAPNOA(KK) LINE KK1 POSITION 10 LOW
              Z-MIKTAR(KK) LINE KK1 POSITION 16 LOW
      *       Z-KDVSIZ(KK) LINE KK1 POSITION 54 LOW
               Z-KDVLI(KK) LINE KK1 POSITION 25 LOW
              ZB-TUTAR(KK) LINE KK1 POSITION 40 LOW 
              ACIKLAMA(KK) LINE KK1 POSITION 56 LOW 
                IPTAL1(KK) LINE KK1 POSITION 77 LOW.
           IF IPTAL1(KK) = "ò" OR "i" or "I" display
              " òPTAL EDòLDò. " LINE KK1 POSITION 56 REVERSE.
      *     GARSON-KOD1(KK) LINE KK1 POSITION 76 LOW.
      *     GARSON-ADI2(KK) LINE KK1 POSITION 70 LOW.
      *         KDV-DAH(KK) LINE KK1 POSITION 79 LOW.
      *     Z-KDV-MIKTAR(KK) LINE KK1 POSITION 69 LOW.
       GORUNTU1.
           IF KKDVLI1 NOT = 0   OR   KK = 19   GO GORUNTU.
       GOR-ACIKLA.
           COMPUTE KK1 = KK + 4.              ADD 1 TO KK.
       HES4.
      *    IF KDV-DAH3 = "E" OR "e"
      *     COMPUTE KDV-MIKTAR(KK) ROUNDED = BIRIMF(KK) * MIKTAR(KK)
      *         / (100 + KDV-ORAN1(KK) ) * KDV-ORAN1(KK)
      *     COMPUTE B-TUTAR(KK)=BIRIMF(KK) * MIKTAR(KK) - KDV-MIKTAR(KK)
      *      COMPUTE B-TUTAR(KK) = BIRIMF(KK) * MIKTAR(KK)
      *               ELSE
      *     COMPUTE B-TUTAR(KK) = BIRIMF(KK) * MIKTAR(KK)
      *     COMPUTE KDV-MIKTAR(KK) ROUNDED = BIRIMF(KK) * MIKTAR(KK)
      *          / 100 * KDV-ORAN1(KK)
      *     COMPUTE B-TUTAR(KK) = BIRIMF(KK) * MIKTAR(KK) +
      *         KDV-MIKTAR(KK).

           COMPUTE B-TUTAR(KK)  ROUNDED = BIRIMF(KK)*MIKTAR(KK).
           IF (KDV-DAH3 = "E" OR "e" OR " ")
             COMPUTE KDV-MIKTAR(KK) ROUNDED = BIRIMF(KK) * MIKTAR(KK)
              / (100 + KDV-ORAN1(KK) ) * KDV-ORAN1(KK)
      *    - KDV-MIKTAR(KK)
             COMPUTE STUTAR(KK)  ROUNDED = BIRIMF(KK) *MIKTAR(KK)
                   ELSE
             COMPUTE KDV-MIKTAR(KK) ROUNDED = BIRIMF(KK) * MIKTAR(KK)
                / 100 * KDV-ORAN1(KK)
             COMPUTE STUTAR(KK) ROUNDED =BIRIMF(KK)*MIKTAR(KK) +
                   KDV-MIKTAR(KK).

      *      DISPLAY MIKTAR(KK) LINE 1 POSITION 22 REVERSE
      *          KDV-MIKTAR(KK) LINE 2 POSITION 22 REVERSE
      *               BIRIMF(KK) LINE 3 POSITION 22 REVERSE
      *           KDV-ORAN1(KK) LINE 4 POSITION 22 REVERSE
      *      ACCEPT B-TUTAR(KK) LINE 5 POSITION 22 UPDATE REVERSE.
           MOVE KDV-MIKTAR(KK) TO Z-KDV-MIKTAR(KK)
           MOVE BIRIMF(KK)     TO Z-KDVLI(KK) KDVLI1(KK)
           MOVE B-TUTAR(KK)    TO ZB-TUTAR(KK).

       GARSON-OKU.
           OPEN INPUT GARSON
           READ GARSON RECORD KEY G-SIRA-NO INVALID KEY
                 INITIALIZE G-AD  HZ-GARSON.
           CLOSE GARSON.
           MOVE G-AD TO GARSON-ADI2(K).
      *    DISPLAY G-AD LINE 4 POSITION 56 reverse CONTROL
      *         CONTROL-VALUE.

       SIL1.
           IF KKDVLI1 NOT = 0  GO SIL.
           MOVE 0 TO KK.
           PERFORM GORUNTU THRU GORUNTUZ SATIR-SAYISI TIMES.
       HESAP.
           MOVE HESAPNO(K) TO HESAP-NO
           IF HESAPNO(K) = SPACES
            MOVE "                " TO HESAPNOA(K) HESAP-ADI Z-HESAP-ADI
             GO HESAP1.
           OPEN INPUT HES-NO.
           IF HA = "35"   DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "    örÅn Planç Yok. Tançmlayçnçz !!!.  <ENTER> òleri "
              LINE 15 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
              ACCEPT CEV LINE 5 POSITION 12  CLOSE HES-NO     GO HESAP1.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY
            INITIALIZE HESAP-ADI Z-HESAP-ADI HESAPNOA(K)
               HESAP-ADI    MOVE 1 TO YOK    CLOSE HES-NO    GO HESAP1.
           MOVE HESAP-ADI TO Z-HESAP-ADI HESAPNOA(K) DIZ-ADI2(K)
           MOVE KDV-DAHIL TO KDV-DAH(K)    MOVE KDV-ORAN TO KDV-ORAN1(K)
           CLOSE HES-NO.
       HESAP1.
           DISPLAY HESAPNOA(K)  LINE K1 POSITION 10 .
       HESAP13.

       HESAP-AC.
           MOVE 0 TO H-FIYAT1  H-FIYAT2 H-FIYAT3    PERFORM MAL-TANIT.
           DISPLAY HESAPNO(K) LINE 15 POSITION 29 LOW
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE 0 TO YOK.
       H-ADI.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO U-FIYAT.
           IF YO = 14 OR 52  MOVE 0 TO YO  GO BIRIM-G.
           IF YO = 1         MOVE 0 TO YO  GO H-KAY.
           IF YO = 27        MOVE 0 TO YO  MOVE BAS-SATIR TO KK
              MOVE COLOR-NAME (7) TO backGROUND-COLOR
              MOVE COLOR-NAME (8) TO FOREGROUND-COLOR
              PERFORM TEMIZ
              PERFORM GORUNTUZ SATIR-SAYISI TIMES
      *        PERFORM GORUNTUZ VARYING KK FROM 10 BY 1 UNTIL KK = 21
              MOVE 1  TO L  GO 1.

           DISPLAY " " SIZE 80 LINE 25 POSITION 1
             " Tançmsçz   örÅn Kod Tançmlayçnçz !!!.  <ENTER> òleri "
                   LINE 25 POSITION 15 reverse.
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
             "      örÅn 1.Fiyat Yazçnçz !.     <ENTER> òleri "
              LINE 25 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
           ACCEPT H-FIYAT1 LINE 17 POSITION 29 PROMPT UPDATE
                  REVERSE NO BEEP ON EXCEPTION YO
             MOVE H-FIYAT1 TO  H-FIYAT   GO U-FIYAT.
           MOVE H-FIYAT1 TO H-FIYAT.
       U-FIYAT1.
           IF YO = 22 OR 53  MOVE 0 TO YO  GO BIRIM-G.
           IF YO = 14 OR 52  MOVE 0 TO YO  GO U-FIYAT.
           IF YO = 1   MOVE 0 TO YO  GO H-KAY.
           IF YO = 27  MOVE 0 TO YO  GO H-ADI.
           DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "      örÅn 2.Fiyat 2 Yazçnçz !.     <ENTER> òleri "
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
             "      örÅn 3.Fiyat Yazçnçz !.     <ENTER> òleri "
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
             "   örÅn Kod KDV Orançnç Yazçnçz !.  <ENTER> òleri "
              LINE 25 POSITION 15 reverse  CONTROL CONTROL-VALUE
           ACCEPT KDV-ORAN2 LINE 20 POSITION 29 PROMPT UPDATE
                  REVERSE NO BEEP ON EXCEPTION YO
             MOVE KDV-ORAN2 TO  Z-KDV-ORAN2 KDV-ORAN KDV-ORAN1(K)
             DISPLAY Z-KDV-ORAN2 LINE 20 POSITION 29 LOW  GO BIRIM-G.
           MOVE  KDV-ORAN2 TO  Z-KDV-ORAN2 KDV-ORAN KDV-ORAN1(K)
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
           PERFORM TEMIZ
           PERFORM GORUNTUZ VARYING KK FROM 10 BY 1 UNTIL KK = 21
           MOVE 1 TO L.          GO 1.
       MAL-TANIT .
           MOVE COLOR-NAME (5) TO backGROUND-COLOR.
           MOVE COLOR-NAME (7) TO FOREGROUND-COLOR.
           DISPLAY
           "                                                           
      -" " LINE 14 POSITION 10 CONTROL CONTROL-VALUE
           "        örÅn Kod : 
      -" " LINE 15 POSITION 10 CONTROL CONTROL-VALUE
           "        örÅn Adç :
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
            "                                             
      -"    " LINE 13 POSITION 10 CONTROL CONTROL-VALUE
            "                                                          
      -"      " LINE 14 POSITION 10 CONTROL CONTROL-VALUE
            "                                                           
      -"      " LINE 15 POSITION 10 CONTROL CONTROL-VALUE
            "                                                          
      -"    "
               LINE 16 POSITION 10 CONTROL CONTROL-VALUE
            "                                                          
      -"    " LINE 17 POSITION 10 CONTROL CONTROL-VALUE
            "                                                          
      -"    " LINE 18 POSITION 10 CONTROL CONTROL-VALUE
            "                                                          
      -"    " LINE 19 POSITION 10 CONTROL CONTROL-VALUE
            "                                                          
      -"    " LINE 20 POSITION 10 CONTROL CONTROL-VALUE
            "                                                          
      -"    " LINE 21 POSITION 10 CONTROL CONTROL-VALUE 
            "                                                          
      -"    " LINE 22 POSITION 10 CONTROL CONTROL-VALUE 
            "                                                          
      -"    " LINE 23 POSITION 10 CONTROL CONTROL-VALUE.

       YED-FIS.
           CALL "YED-FIS".    CANCEL "YED-FIS"  GO ZEMIN.

       K-HESAP.
           OPEN INPUT HES-NO.
           READ HES-NO RECORD KEY HESA-NO INVALID KEY
                MOVE SPACES TO HESAP-ADI-A Z-HESAP-ADI  HESAP-ADI.
           CLOSE HES-NO.
           MOVE HESAP-ADI TO Z-HESAP-ADI .

       K-HESAP1.
      *    DISPLAY Z-HESAP-ADI1(KK) LINE K1 POSITION 11 LOW.
      *    DISPLAY U-ADI(KK)        LINE 4  POSITION 11 LOW.
      *    DISPLAY HESAP-KOD LINE K1 POSITION 6 LOW.

       YER.
           OPEN INPUT YER.
           READ YER RECORD KEY YER-NO INVALID KEY    CLOSE YER GO YER1.
      *    MOVE YER-ADI  TO Z-CESIT-ADI(K)
      *    MOVE YER-ADI2 TO Z-CESIT-ADI2(K).
           CLOSE YER.

       YER1.
      *    DISPLAY Z-CESIT-ADI(K)  LINE K1 POSITION 75 LOW.
      *    DISPLAY Z-CESIT-ADI2(K) LINE 4 POSITION 68 LOW.
      *    DISPLAY HESAP-KOD   LINE K1 POSITION 6 LOW.

       K-CESIT.
      *     MOVE SAYI5(KK) TO YER-NO.
      *    IF KSAYI5 = 0 MOVE "      " TO Z-CESIT-ADI(K)   GO K-CESIT1.
           OPEN INPUT YER.
           READ YER RECORD KEY YER-NO INVALID KEY       GO K-CESIT1.
      *    MOVE YER-ADI  TO Z-CESIT-ADI(KK)
      *    MOVE YER-ADI2 TO Z-CESIT-ADI2(KK).
           CLOSE YER.
       K-CESIT1.
      *    DISPLAY Z-CESIT-ADI2(KK) LINE 4 POSITION 68 LOW.

       BANKA.
           MOVE HESAP-KOD TO BANKA-NO.
           IF HESAP-KOD = 0 MOVE "      " TO Z-BANKA-ADI  GO BANKA1.
           OPEN INPUT BANK-NO.
           READ BANK-NO RECORD KEY BANKA-NO INVALID KEY   CLOSE BANK-NO
             MOVE SPACES TO BANKA-ADI Z-BANKA-ADI    GO BANKA1.
           CLOSE BANK-NO.
       BANKA1.

       ALT-TOPLAM.
           ADD B-TUTAR(KJ) TO TB-TUTAR   ADD KDV-MIKTAR(KJ) TO T-KDV.
           ADD STUTAR(KJ) TO TS-TUTAR    ADD 1 TO KJ.
       TABLO-TOPLAM.
           MOVE 1 TO KJ.      INITIALIZE TB-TUTAR T-KDV TS-TUTAR
           PERFORM ALT-TOPLAM UNTIL BIRIMF(KJ) = 0 AND B-TUTAR(KJ) = 0
                OR KJ > 250.
           PERFORM IND-HESAP THRU IND-HESAP2.

       SAAT-TOPLAM.
           ACCEPT TIME-1 FROM TIME
           MOVE SAAT1 TO SAAT2     MOVE DAKIKA1 TO DAKIKA2
           MOVE SAAT2 TO HZ-SAAT2  MOVE DAKIKA2 TO HZ-DAKIKA2
       ACIKLA.
      *    DISPLAY " " SIZE 80 LINE 24 POSITION 1    
      *      "    Fatura ile ilgili aáçklama yazçnçz.. "
      *    ACCEPT GEL-ACIKLA LINE 22 POSITION 10 UPDATE PROMPT
      *           NO BEEP LOW ON EXCEPTION YO MOVE 1 TO K
      *           DISPLAY "  " SIZE 70 LINE 25 POSITION 10  GO TESLIMAT.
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
      *     IF CEV = "E" OR "e"  next sentence  ELSE  MOVE 1 TO L GO SONLAMA.
       KAYIT.
           MOVE 0 TO YO.     MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           IF YAPRAK1 > 2  AND  DEMO = 1
              DISPLAY " DEMO PROGRAM - Bilgi Yazçlçm. "
                 LINE 4 POSITION 25 REVERSE           GO YAPRAK1.
           MOVE YAPRAK1 TO YAPRAK   MOVE T-YIL TO YIL-B    MOVE 1 TO K2.
           IF YAPRAK = spaces    DISPLAY " " LINE 25 ERASE EOS
                "Fatura No Bilgilerini Kontrol ediniz  !!..  ENTER
      -"'a Dokunun. " LINE 25 POSITION 1 REVERSE BLINK
             ACCEPT CEV LINE 25 POSITION 79  MOVE 1 TO K2 L  GO YAPRAK1.

           IF (TB-TUTAR = 0 OR T-KDV = 0) and HESAPNO(1) = SPACES
            DISPLAY " " LINE 25 ERASE EOS
            " örÅn Kod ve Tutar eksik. Kayçt Etmek iáin <E>, Vazgeámek i
      -"áin ENTER a Dokunun" LINE 25 POSITION 1 REVERSE BLINK
             ACCEPT CEV LINE 25 POSITION 79
            IF CEV = "E" OR "e"  next sentence  ELSE  MOVE 1 TO L
                GO SONLAMA.

           MOVE YAPRAK1 TO YAPRAK D-YAPRAK  H-YAPRAK
           MOVE T-YIL   TO T-YIL3 T-YIL4 T-YIL5 
           OPEN I-O FIS.
           IF HA = "35" CLOSE FIS OPEN OUTPUT FIS
                        CLOSE FIS OPEN I-O    FIS.
           MOVE S-SIRA-NO1 TO S-SIRA-NO.
           MOVE 1 TO K2    MOVE 0 TO D.
           ACCEPT TIME-1 FROM TIME
           MOVE SAAT1 TO T-SAAT     MOVE DAKIKA1 TO T-DAK.
       KAY2.
           IF HESAPNO(K2) NOT = SPACES   PERFORM KAY  ELSE   GO KAY3.
           GO KAY2.
       KAY3.
           CLOSE FIS.

           OPEN I-O CARI.
           MOVE S-SIRA-NO  TO Y-CARI-NO       MOVE F-CINS2 TO CA-CINS
           COMPUTE I-SAYAC2 = YAPRAK1 + 10000
           MOVE I-SAYAC2  TO I-SAYAC     MOVE T-GUN TO O-GUN
           MOVE T-AY      TO O-AY        MOVE T-YIL TO O-YIL
           IF FF-CINS = 1  MOVE TS-TUTAR TO BORCLANMA.
           IF FF-CINS = 2  MOVE TS-TUTAR TO ODEME-MIKTAR.
           MOVE YAPRAK1 TO C-ACIKLA1     MOVE IND-TUTAR TO CARI-INDIRIM
           IF FF-CINS = 1  MOVE " Nolu Satçü Fatura " TO C-ACIKLA2.
           IF FF-CINS = 2  MOVE " Nolu Alçü Fatura  " TO C-ACIKLA2.
           MOVE " "    TO IS-TUR.
           MOVE C-ACIKLA  TO C-ACIKLAMA  MOVE 1 TO ADET.
           WRITE CARI-KAYIT INVALID KEY REWRITE CARI-KAYIT.
           CLOSE CARI.

       DEMIR-BAS.
           MOVE 1 TO K2 D-SAYAC.
       DDD.
           DISPLAY " IRSALòYE  KAYIT EDòLDò  !!!... "
                LINE 23 POSITION 3 REVERSE BEEP
            "  KAYIT EDòLDò  !!!... " LINE 25 POSITION 31 REVERSE BEEP.
       KAYIT2.
           MOVE T-YIL TO SON-YIL
           IF SWW = 6  MOVE 0 TO SWW  GO YAZICI.
           IF SWW = 2  MOVE 0 TO SWW  GO AYAZICI.
           IF SWW = 7  MOVE 0 TO SWW  GO HYAZICI.
       CARI-KAYIT.
           DISPLAY
           "<N>Nakit, <K>KrKartç, <T>Taksit, <C>Äek, <S>Senet, <Esc>Ente
      -"greYok, <D>Dißer ≥ ≥" LINE 25 POSITION 1 REVERSE
              CONTROL CONTROL-VALUE.
           ACCEPT OD-TUR LINE 25 POSITION 79 low ON EXCEPTION YO
               MOVE 0 TO YO   GO KAYIT22.
           IF OD-TUR = "T" OR "t"  GO TAKSIT.
           IF FF-CINS = 1   MOVE TS-TUTAR TO ODEME-MIKTAR.
      *    IF (OD-TUR = "E" OR "e" OR "N" OR "n" OR "K" OR "k") AND
           IF FF-CINS = 2   MOVE TS-TUTAR TO BORCLANMA.

       CARI-KAYIT2.
           DISPLAY " " SIZE 80 LINE 24 POSITION 1
           OPEN I-O CARI.         MOVE S-SIRA-NO TO Y-CARI-NO
           COMPUTE I-SAYAC2 =  YAPRAK1 + 10000
           MOVE I-SAYAC2  TO I-SAYAC     MOVE T-GUN   TO O-GUN
           MOVE T-AY      TO O-AY        MOVE T-YIL   TO O-YIL
           MOVE OD-TUR    TO IS-TUR.     MOVE YAPRAK1 TO C-ACIKLA1
           IF FF-CINS = 1 MOVE " Nolu Satçü Fatura " TO C-ACIKLA2.
           IF FF-CINS = 2 MOVE " Nolu Alçü Fatura  " TO C-ACIKLA2.
           MOVE C-ACIKLA TO C-ACIKLAMA   MOVE 1 TO ADET.
           MOVE F-CINS2  TO CA-CINS      MOVE ODEME-TUTAR TO CARI-TAKSIT
           MOVE IPTAL1(1) TO CARI-IPTAL
           WRITE CARI-KAYIT INVALID KEY REWRITE CARI-KAYIT.
           CLOSE CARI.
           PERFORM IND-HESAP.       PERFORM IND-HESAP2.
      *    OPEN I-O CARI.      *    MOVE S-SIRA-NO TO Y-CARI-NO
      *    COMPUTE I-SAYAC2 =  YAPRAK1 + 10000
      *    MOVE I-SAYAC2  TO I-SAYAC     MOVE T-GUN TO O-GUN 
      *    MOVE T-AY      TO O-AY        MOVE T-YIL TO O-YIL 
      *    IF FF-CINS = 1  MOVE TB-TUTAR TO BORCLANMA.
      *    IF FF-CINS = 2  MOVE TB-TUTAR TO ODEME-MIKTAR.
      *    MOVE YAPRAK1 TO C-ACIKLA1 
      *    IF FF-CINS = 1  MOVE " Nolu Satçü Fatura " TO C-ACIKLA2.
      *    IF FF-CINS = 2  MOVE " Nolu Alçü Fatura  " TO C-ACIKLA2.
      *    MOVE OD-TUR TO IS-TUR.
      *    MOVE C-ACIKLA        TO C-ACIKLAMA  MOVE 1 TO ADET.
      *    WRITE CARI-KAYIT INVALID KEY REWRITE CARI-KAYIT.
      *    CLOSE CARI.

       KAYIT22.
      *    ACCEPT TED-YAPRAK LINE 15 POSITION 2 UPDATE REVERSE
           IF YO = 27  GO ZEMIN.
           IF SWW = 2  GO AYAZICI.
           IF YO = 2   GO AYAZICI.
           IF YO = 7   GO HYAZICI.
           IF YO = 6   MOVE "F" TO FAT   MOVE 6 TO SWW   MOVE 0 TO YO
              GO YAZICI.
           DISPLAY " " LINE 24 ERASE EOS
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           PERFORM IND-HESAP2
           DISPLAY
           "F2_ Adisyon Yaz, F7_ Hesap Yaz, F6_ Fatura Yaz, Enter_ Yeni
      -"Fatura           ≥ ≥" LINE 25 POSITION 1 REVERSE CONTROL
             CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 79 ON EXCEPTION YO  GO KAYIT22.
       BASA-GIT.
           MOVE 1 TO K2 KK K JS
           GO ZEMIN.
       KAY.
           MOVE T-AY TO AY-B AY-F M-AY   MOVE T-GUN TO GUN-B GUN-F M-GUN
           MOVE S-SIRA-NO1      TO S-SIRA-NO CARI-KOD
           MOVE HESAPNO(K2)     TO HESAP-KOD HESAP-KOD-H
           MOVE BIRIMF(K2)      TO KKDVLI1.
           MOVE KDV-ORAN1(K2)   TO KKDV-ORAN
           MOVE MIKTAR(K2)      TO MMIKTAR
           MOVE B-TUTAR(K2)     TO KKDVSIZ.
           MOVE B-TUTAR(K2)     TO TUTAR
           MOVE KDV-MIKTAR(K2)  TO KKDV-MIKTAR
           MOVE GARSON-KOD1(K2) TO GARSON-KOD
           MOVE GUN-11 TO GUN-1  MOVE IND-YUZDE TO F-IND-YUZDE.
           MOVE IND-TUTAR TO INDIRIM-TUT
           MOVE ACIKLAMA(K2) TO ACIKLA    MOVE IPTAL1(K2) TO IPTAL
           MOVE F-CINS2 TO F-CINS         MOVE KDV-DAH3 TO KDV-DAHI
           IF Y-SAYAC(K2) = 0   MOVE K2 TO SAYAC     ELSE
                                MOVE Y-SAYAC(K2) TO SAYAC.
           IF FAT = "F"    MOVE 2 TO H-CINS.
           WRITE FIS-KAY INVALID KEY  REWRITE FIS-KAY.
           PERFORM STOK-ENTEGRE.      ADD 1 TO K2.

       STOK-ENTEGRE.
           OPEN I-O STOK.
           MOVE T-GUN TO S-GUN T-GUN3    MOVE T-AY TO S-AY T-AY3
           MOVE T-YIL TO S-YIL           MOVE F-CINS2  TO ST-CINS
           MOVE IPTAL1(1) TO STOK-IPTAL  MOVE HESAPNO(K2) TO Y-STOK-NO.
           COMPUTE S-SAYAC = YAPRAK1 + 10000  MOVE YAPRAK1 TO C-ACIKLA1
           IF FF-CINS = 1  MOVE " Nolu Satçü Fatura " TO C-ACIKLA2.
           IF FF-CINS = 2  MOVE " Nolu Alçü Fatura  " TO C-ACIKLA2.
           MOVE C-ACIKLA TO C-ACIKLAMA  S-ACIKLAMA  MOVE 1 TO ADET.
           IF FF-CINS = 1  MOVE MMIKTAR TO CIKAN.
           IF FF-CINS = 2  MOVE MMIKTAR TO GIREN.
           MOVE BIRIMF(K2) TO SFIYAT
           REWRITE STOK-KAYIT INVALID KEY WRITE STOK-KAYIT.
      *    ACCEPT STOK-KAYIT LINE 17 POSITION 1 REVERSE UPDATE NO BEEP
           ADD 1 TO T-DAK
      *    ACCEPT S-SAYAC LINE 24 UPDATE.
           CLOSE STOK.

       TAKSIT.
           IF YO = 53  MOVE 0 TO YO  GO TAKSIT1.
      *    IF YO = 52  MOVE 0 TO YO  GO CARI-KAYIT.
           IF YO = 27 OR 52  MOVE 0 TO YO  GO CARI-KAYIT.
           DISPLAY " " LINE 23 ERASE EOS
            "                                   " LINE 23 POSITION 42
             REVERSE CONTROL CONTROL-VALUE
            " ôdeme Tutarç :                    " LINE 24 POSITION 42
             REVERSE CONTROL CONTROL-VALUE
            "   ôdeme TÅrÅ : _ (N/K/C/S)        " LINE 25 POSITION 42 
            REVERSE CONTROL CONTROL-VALUE
            ZTS-TUTAR LINE 24  POSITION 10 REVERSE CONTROL CONTROL-VALUE 
           ACCEPT ODEME-TUTAR LINE 24 POSITION 58 low  UPDATE ON
                  EXCEPTION YO  GO TAKSIT.

       TAKSIT1.
           MOVE ODEME-TUTAR TO Z-ODEME CARI-TAKSIT.
           IF FF-CINS = 1   MOVE ODEME-TUTAR TO ODEME-MIKTAR.
           IF FF-CINS = 2   MOVE ODEME-TUTAR TO BORCLANMA.
           DISPLAY Z-ODEME LINE 24 POSITION 58 low
           IF YO = 53 OR 27  MOVE 0 TO YO  GO CARI-KAYIT2.
           IF YO = 52  MOVE 0 TO YO  GO TAKSIT.
           ACCEPT IS-TUR LINE 25 POSITION 58 low UPDATE ON
                  EXCEPTION YO   GO TAKSIT1.
           GO CARI-KAYIT2.


      *
      *             FATURA   Y  A  Z  I  C  I
      *
       YAZICI.
           MOVE 0 TO AMB YO.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
             "    Fatura iáin Yazçcç Hazçrsa <ENTER>' a Basçn ..      "
                  LINE 25 POSITION 2 REVERSE CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 62 UPDATE reverse
              ON EXCEPTION YO   DISPLAY " " LINE 25 ERASE EOS
                 MOVE 1 TO  L   GO SONLAMA.
           DISPLAY " " LINE 25 ERASE EOS.

           OPEN OUTPUT PRIN.
       TES-YAZ2.
      *    MOVE 1 TO K.      MOVE 0 TO BIRIMF(15) B-TUTAR(15) SAYI3(15).
      *    PERFORM ALT-TOPLAM 18 TIMES.
           INITIALIZE HESAP-SIRA   SATIR-SAY T-KDVSIZ T-KDVLI.
           MOVE 1 TO K LALE SAYAC.
           ACCEPT TIME-1 FROM TIME.
           MOVE SAAT1 TO HZ-SAAT     MOVE DAKIKA1 TO HZ-DAKIKA.
       SICIL-OKUX.
           OPEN INPUT SICIL.
           READ SICIL RECORD KEY S-SIRA-NO INVALID KEY
                INITIALIZE S-AD S-SOY.
           CLOSE SICIL.
       SICIL-OKUX1.
           DISPLAY S-SIRA-NO LINE 2 POSITION 9 REVERSE
               CONTROL CONTROL-VALUE
                 S-AD LINE 2 POSITION 31 LOW CONTROL CONTROL-VALUE 
      *          S-SOY LINE 2 POSITION 58 LOW CONTROL CONTROL-VALUE.

      *    OPEN INPUT FIS.
           MOVE YAPRAK1 TO YAPRAK    MOVE F-CINS2 TO F-CINS.
      *    START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY
      *          INITIALIZE E-TARIH ASAYI    CLOSE FIS   GO ACIL2.
       S-AKTAR.
           MOVE SPACES TO HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
                          HESAP-KOD-H Z-ACIKLA YACIKLA.
      *    READ FIS NEXT AT END  GO S-YAZ.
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
      *     CLOSE FIS.

       KOPYA-YAZ.
           PERFORM TES-YAZ THRU TOPLAM-SATIRI-YAZIM NUSHA TIMES.
           GO AMB-VARMI.
       TES-YAZ.
           MOVE YAPRAK1 TO Z-YAPRAK.     MOVE S-SIRA-NO1 TO Z-YEV-NO
           MOVE S-AD    TO Z-SICIL-ADI   MOVE S-SOY      TO Z-SICIL-SOY
           MOVE ADRES1  TO Z-ADRES       MOVE ADRES2     TO Z-ADRES2
           MOVE VER-DAI TO Z-VER-DAI     PERFORM BOS U-BOS1 TIMES.
           WRITE DOKUM FROM BAS2    WRITE DOKUM FROM BAS3.
           WRITE DOKUM FROM BAS4    WRITE DOKUM FROM H-SAAT
           WRITE DOKUM FROM BAS4D   ADD 5 TO SATIR-SAY

           PERFORM BOS U-BOS2 TIMES.
           WRITE DOKUM FROM BAS5.
      *    IF F-CINS2 = 1   WRITE DOKUM FROM BAS51.
      *    IF F-CINS2 = 2   WRITE DOKUM FROM BAS52.
           PERFORM BOS U-BOS3 TIMES.
       F-YAZ.
           MOVE HES-KOD-ANA2 TO HESAP-NO.
           MOVE 0 TO M T-KDV-MIKTAR.
           PERFORM SATIR-AKTAR THRU SATIR-YAZ.
       TOPLAM-SATIRI-YAZIM.
           MOVE SPACES TO SATIR.
           MOVE IND-TUTAR TO Z-IND-MIKTAR
           COMPUTE TB-TUTAR2 = TB-TUTAR - IND-TUTAR.
           MOVE TB-TUTAR TO Z-TOP-MIKTAR
           MOVE TB-TUTAR2 TO Z-TOP-MIKTAR2

           MOVE T-KDV TO Z-KDV-MIKTAR4
           MOVE "                TOPLAM : " TO Z-ACIKLA.
           MOVE 1 TO J.          INITIALIZE BAS16 BAS17 I
      *    IF KDV-DAH3 = "E"   MOVE T-KDVLI TO GEN-TOPLAM  ELSE 
      *      COMPUTE GEN-TOPLAM = T-KDVLI + T-KDV-MIKTAR.
           MOVE TS-TUTAR TO Z-GENEL-TOPLAM GEN-TOPLAM
           WRITE DOKUM FROM CIZ1.     ADD 1 TO SATIR-SAY
           MOVE SAT-SAY TO KAT.
           IF IND-TUTAR NOT = 0 COMPUTE KAT = SAT-SAY - 4 .
      *    IF IND-TUTAR NOT = 0 AND BOYUT = "O" OR "o" MOVE 32 TO KAT.
      *    IF IND-TUTAR NOT = 0 AND BOYUT = "K" OR "k" or " " MOVE 18 TO KAT.
      *    IF BOYUT = "A" OR "a"   COMPUTE BB = KAT - SATIR-SAY.
      *    IF BOYUT = "K" OR "k"   COMPUTE BB = KAT - SATIR-SAY.
           COMPUTE BB = KAT - SATIR-SAY.   PERFORM BOS BB TIMES.
      *    ACCEPT SAT-SAY LINE 15 POSITION 1 UPDATE reverse
      *    WRITE DOKUM FROM CIZ1.
           MOVE "     " to A-DAHIL.

           IF KDV-DAH3 = "E" or "e"  MOVE "Dahil" to A-DAHIL.
           IF IND-TUTAR NOT = 0     WRITE DOKUM FROM TOP-SATIR
              WRITE DOKUM FROM BOS  WRITE DOKUM FROM IND-SATIR
              WRITE DOKUM FROM BOS.
           MOVE GEN-TOPLAM TO SAYI
           MOVE SAYI TO SAYI-C  MOVE SAYI-A TO SAY1 MOVE SAYI-B TO SAY2.
           MOVE SPACES TO YAZI  PERFORM HARF-YAZ THRU YAZIM-SON2.

           WRITE DOKUM FROM TOP-SATIR2.     WRITE DOKUM FROM YAZI.
           WRITE DOKUM FROM KDV-SATIR.      WRITE DOKUM FROM BOS
           WRITE DOKUM FROM GENEL-SATIR.
****************
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
           WRITE DOKUM FROM BOS.    WRITE DOKUM FROM BOS.
       AMB-VARMI.
           CLOSE PRIN 
           DISPLAY " " LINE 25 ERASE EOS
             "  FATURA YAZICI DôKöMö BòTTò  ! Enter'a Basçnçz. "
                LINE 25 POSITION 25   REVERSE.
           ACCEPT CEV LINE 25 POSITION 54
           DISPLAY " " LINE 25 ERASE EOS    MOVE 0 TO YO  GO ZEMIN.

       SATIR-AKTAR.
           ADD 1 TO M
           IF HESAPNO(M) = SPACES   GO SATIR-YAZ.
           MOVE ACIKLAMA(K) TO Z-ACIKLAMA.
           MOVE HESAPNO(M)  TO HESAP-NO  Z-HESAP-KOD-H
           PERFORM K-HESAP  THRU K-HESAP1
           MOVE BIRIMF(M)   TO Z-KDVLI2      MOVE MIKTAR(M) TO Z-ADET
           MOVE B-TUTAR(M)  TO ZT-KDVLI
           COMPUTE B-TUTAR(M)  ROUNDED = BIRIMF(M) * MIKTAR(M)

      *    IF (KDV-DAH3 = "E" OR "e" OR " ")
      *       COMPUTE KDV-MIKTAR(M) ROUNDED = BIRIMF(M) * MIKTAR(M)
      *           / (100 + KDV-ORAN1(M) ) * KDV-ORAN1(M) * - KDV-MIKTAR(M)
      *       MOVE B-TUTAR(M) TO STUTAR(M)    ELSE
      *       COMPUTE KDV-MIKTAR(M) ROUNDED = BIRIMF(M) * MIKTAR(M)
      *         / 100 * KDV-ORAN1(M)
      *       COMPUTE STUTAR(M) = BIRIMF(M) * MIKTAR(M) + KDV-MIKTAR(M).

      *    IF KDV-DAH3 = "E" OR "e"
      *     COMPUTE KDV-MIKTAR(M) ROUNDED = BIRIMF(M) * MIKTAR(M)
      *         / (100 + KDV-ORAN1(M) ) * KDV-ORAN1(M)
      *     COMPUTE B-TUTAR(M) = BIRIMF(M) * MIKTAR(M) - KDV-MIKTAR(M)
      *     COMPUTE STUTAR(M) = BIRIMF(M) * MIKTAR(M)
      *      DISPLAY MIKTAR(M) LINE 1 POSITION 22 REVERSE
      *          KDV-MIKTAR(M) LINE 2 POSITION 22 REVERSE
      *              BIRIMF(M) LINE 3 POSITION 22 REVERSE
      *           KDV-ORAN1(M) LINE 4 POSITION 22 REVERSE
      *      ACCEPT STUTAR(M) LINE 5 POSITION 22 UPDATE REVERSE  ELSE
      *     MOVE BIRIMF(M) TO B-TUTAR(M)
      *     COMPUTE KDV-MIKTAR(M) ROUNDED = BIRIMF(M) * MIKTAR(M)
      *          / 100 * KDV-ORAN1(M)
      *     COMPUTE STUTAR(M) = BIRIMF(M) * MIKTAR(M) +
      *         KDV-MIKTAR(M).
      *    ADD B-TUTAR(M)    TO T-KDVLI
      *    ADD KDV-MIKTAR(M) TO T-KDV-MIKTAR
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
      *    MOVE 1 TO K.      MOVE 0 TO BIRIMF(15) B-TUTAR(15) SAYI3(15).
      *    PERFORM ALT-TOPLAM 18 TIMES.
           INITIALIZE HESAP-SIRA SATIR-SAY T-KDVSIZ T-KDVLI.
           MOVE 1 TO K LALE SAYAC

      *    OPEN INPUT FIS.
           MOVE YAPRAK1 TO YAPRAK    MOVE F-CINS2 TO F-CINS.
      *    START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY
      *          INITIALIZE E-TARIH ASAYI    CLOSE FIS   GO ACIL2.
       AS-AKTAR.
           INITIALIZE HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
                          HESAP-KOD-H Z-ACIKLA YACIKLA.
      *    READ FIS NEXT AT END  GO S-YAZ.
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
      *     CLOSE FIS.

       AKOPYA-YAZ2.
      *     PERFORM TES-YAZ THRU TOPLAM-SATIRI-YAZIM NUSHA TIMES.
      *     GO AMB-VARMI2.
       TES-YAZ2.
           MOVE YAPRAK1 TO Z-YAPRAK.   MOVE S-SIRA-NO1 TO Z-YEV-NO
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
           INITIALIZE  M  T-KDV-MIKTAR T-KDVLI.
           PERFORM ASATIR-AKTAR THRU ASATIR-YAZ.
       TOPLAM-SATIRI-YAZIM2.
           MOVE SPACES   TO SATIR.
           MOVE T-KDVLI      TO Z-TOP-MIKTAR
           MOVE T-KDV-MIKTAR TO Z-KDV-MIKTAR4
           MOVE "                TOPLAM : " TO Z-ACIKLA.
           MOVE 1 TO J.          INITIALIZE  BAS16 BAS17 I
           COMPUTE GEN-TOPLAM = T-KDVLI + T-KDV-MIKTAR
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
           MOVE BIRIMF(M)   TO Z-KDVLI2    MOVE MIKTAR(M) TO ZZ-ADET
           MOVE STUTAR(M) TO ZT-KDVLI

           ADD   STUTAR(M)    TO T-KDVLI
           ADD   KDV-MIKTAR(M) TO T-KDV-MIKTAR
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
      *    MOVE 1 TO K.  MOVE 0 TO BIRIMF(15) B-TUTAR(15) SAYI3(15).
      *    PERFORM ALT-TOPLAM 18 TIMES.
           INITIALIZE HESAP-SIRA SATIR-SAY T-KDVSIZ T-KDVLI.
           MOVE 1 TO K LALE SAYAC
      *    OPEN INPUT FIS.
           MOVE YAPRAK1 TO YAPRAK  HZ-YAPRAK AZ-YAPRAK
           MOVE F-CINS2 TO F-CINS.
      *    START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY
      *          INITIALIZE E-TARIH ASAYI    CLOSE FIS   GO ACIL2.
       HS-AKTAR.
           MOVE SPACES TO HESAP-NO Z-HESAP-KOD-H YHESAP-KOD
                          HESAP-KOD-H Z-ACIKLA YACIKLA.
      *     READ FIS NEXT AT END  GO S-YAZ.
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
      *     CLOSE FIS.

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
           INITIALIZE  M  T-KDV-MIKTAR T-KDVLI
           PERFORM HSATIR-AKTAR THRU HSATIR-YAZ.
       TOPLAM-SATIRI-YAZIMH.
           INITIALIZE SATIR.
           MOVE T-KDVLI      TO Z-TOP-MIKTAR
           MOVE T-KDV-MIKTAR TO Z-KDV-MIKTAR4 
           MOVE "                TOPLAM : " TO Z-ACIKLA.
           MOVE 1 TO J.          INITIALIZE  BAS16 BAS17 I
           COMPUTE GEN-TOPLAM = T-KDVLI
      *    COMPUTE GEN-TOPLAM = T-KDVLI + T-KDV-MIKTAR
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
           MOVE BIRIMF(M)    TO HZ-KDVLI2   MOVE MIKTAR(M) TO HZ-ADET
           MOVE STUTAR(M)    TO HZT-KDVLI
           ADD  STUTAR(M)    TO T-KDVLI 
           ADD  KDV-MIKTAR(M) TO T-KDV-MIKTAR
           WRITE DOKUM FROM HSATIR.    ADD 1 TO SATIR-SAY
           GO HSATIR-AKTAR.
       HSATIR-YAZ.
*************
       SATIR-YAZ2.
           PERFORM SATIR-AKTAR.
           ADD BIRIMF(K) TO BIRIMF(15)    ADD B-TUTAR(K) TO B-TUTAR(15)
           ADD 1 TO K.

       F2.
           READ FISYAZ RECORD KEY  HESAP-SIRA-YAZ  INVALID KEY
      *      MOVE KKDVLI1     TO Z-KDVLI2  YKKDVLI1
      *      MOVE KKDVSIZ     TO Z-KDVSIZ2 YKKDVSIZ
               WRITE FIS-KAY-YAZ   GO FF2.
      *    ADD KKDVLI1  TO  YKKDVLI1    ADD KKDVSIZ  TO  YKKDVSIZ
           REWRITE FIS-KAY-YAZ INVALID KEY  WRITE FIS-KAY-YAZ.
       FF2.

       KONTROL.
      *    COMPUTE KON-SAYI3 = BIRIMF(K) * B-TUTAR(K).
       KONTROL2.
      *    IF BIRIMF(K) < KON-KDVLI1 DISPLAY
      *     " H A T A (Toplamç DÅzelt) " LINE 4 POSITION 30 BLINK REVERSE
      *      MOVE KON-KDVLI1 TO BIRIMF(K) KKDVLI1      ELSE  DISPLAY
      *         "                          " LINE 4 POSITION 30.
       BOS.
           WRITE DOKUM FROM BOS.        ADD 1 TO SATIR-SAY.

       KONTROL3.
           IF BIRIMF(K) = 0 
              COMPUTE BIRIMF(K) ROUNDED = B-TUTAR(K) + SAYI3(K)
              MOVE BIRIMF(K) TO Z-KDVLI(K)
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 51 LOW.
           IF SAYI3(K) NOT = 0 AND BIRIMF(K) NOT = 0 AND B-TUTAR(K) = 0  
              COMPUTE B-TUTAR(K) = BIRIMF(K) - SAYI3(K)
      *       MOVE B-TUTAR(K) TO Z-KDVSIZ(K)   MOVE SAYI3(K) TO DEG3(K)
              DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW.
           IF SAYI3(K) = 0 AND BIRIMF(K) NOT = 0 
              COMPUTE SAYI3(K) ROUNDED = BIRIMF(K) - B-TUTAR(K)  END-IF.
           IF B-TUTAR(K) NOT = 0 AND BIRIMF(K) NOT = 0 AND SAYI3(K) = 0
              COMPUTE SAYI3(K) = BIRIMF(K) - B-TUTAR(K).
           IF B-TUTAR(K) NOT = 0 AND BIRIMF(K) NOT = 0
                     AND SAYI3(K) NOT = 0
              COMPUTE BIRIMF(K) ROUNDED = B-TUTAR(K) + SAYI3(K)
              COMPUTE SAYI3(K) = BIRIMF(K) - B-TUTAR(K)
              MOVE BIRIMF(K) TO Z-KDVLI(K)
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 51  LOW
              MOVE B-TUTAR(K) TO Z-KDVSIZ(K)    
              DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW.
       KONTROL4.
           IF B-TUTAR(K) NOT = 0 AND BIRIMF(K) NOT = 0
                  AND SAYI3(K) NOT = 0  
              COMPUTE BIRIMF(K) = B-TUTAR(K) + SAYI3(K)
              MOVE BIRIMF(K) TO Z-KDVLI(K)
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 1 LOW.
           IF B-TUTAR(K) NOT = 0 AND BIRIMF(K) NOT = 0
                    AND SAYI3(K) NOT = 0  
              COMPUTE BIRIMF(K) ROUNDED = B-TUTAR(K) + SAYI3(K)
              COMPUTE SAYI3(K) = BIRIMF(K) - B-TUTAR(K)
              MOVE BIRIMF(K) TO Z-KDVLI(K)
      *       MOVE SAYI3(K) TO DEG3(K) KSAYI3
              DISPLAY Z-KDVLI(K) LINE K1 POSITION 1  LOW
      *       DISPLAY DEG3(K) LINE K1 POSITION 24 LOW
      *       COMPUTE B-TUTAR(K) = BIRIMF(K) - SAYI3(K)
              MOVE B-TUTAR(K) TO Z-KDVSIZ(K)    
              DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW.

      *
      *    KAYIT    S i L M E
      *

       SILME.
           MOVE 0 TO YO SW.
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS
             "        <S> Satçr Silme , <ENTER>_ Vazgeáme    < >    "
               LINE 25 POSITION 26 BLINK LOW CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 74 PROMPT ON EXCEPTION YO GO Z1.
           IF CEV = "S" OR "s"  NEXT SENTENCE  ELSE  GO Z1.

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
      *    PERFORM AC THRU ACIL2.    GO SONLAMA.

           OPEN I-O FIS.
           COMPUTE K4 = K + 1.
       S-KAY.
           COMPUTE K = K4 - 1           MOVE K TO SAYAC
           IF K4 > SON-SAYAC   GO S-KAY2.
      *     DISPLAY K4 LINE 14 POSITION 1 REVERSE
      *     ACCEPT  K  LINE 15 POSITION 1 REVERSE UPDATE NO BEEP
           MOVE S-SIRA-NO1   TO S-SIRA-NO.
           MOVE F-CINS2      TO F-CINS   
           MOVE BIRIMF(K4)   TO KKDVLI1   BIRIMF(K) Z-KDVLI(K).
           MOVE B-TUTAR(K4)  TO KKDVSIZ  B-TUTAR(K) Z-KDVSIZ(K).
           MOVE HESAPNO(K4)  TO HESAP-KOD HESAP-KOD-H HESAPNO(K)
           MOVE ACIKLAMA(K4) TO ACIKLA   ACIKLAMA(K).
           WRITE FIS-KAY
      *          INVALID KEY WRITE FIS-KAY.
           ADD 1 TO K4
           GO S-KAY.

       S-KAY2.
           CLOSE FIS. 
           INITIALIZE BIRIMF(K4) Z-KDVLI(K4) B-TUTAR(K4) Z-KDVSIZ(K4) 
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
      *                  öRöN - òûLEM  PLANI  LòSTESò     
      *
       HESAP-LISTE.
           MOVE J TO JJ     MOVE 0 TO C CC JK N
           DISPLAY " " LINE 25 ERASE EOS.       MOVE 2 TO SAT.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY
            " örÅnKod          örÅn Adç                Fiyat1   Fiyat2  
      -"Fiyat3  Fiyat4  KDV"
               LINE 2 POSITION 3 REVERSE CONTROL CONTROL-VALUE.
           OPEN INPUT HES-NO.
           IF HA = "35"   DISPLAY " " SIZE 80 LINE 25 POSITION 1
             "    örÅn Planç Yok. Tançmlayçnçz !!!.  <ENTER> òleri "
             LINE 15 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
                 ACCEPT CEV LINE 5 POSITION 12  CLOSE HES-NO  GO SON.
           INITIALIZE C D-ADI ESEC HESAP-NO HESAP-ADI SW 
           IF YO = 9   MOVE 1 TO N      INITIALIZE HESAP-ADI 
              MOVE 2 TO SAT  MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
               CLOSE HES-NO  PERFORM HATA-I    PERFORM SAG-TARAF
                           GO SONLA.
           IF L = 1 AND YO = 10 MOVE 4 TO N1 MOVE 1 TO N  MOVE 2 TO SAT
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START HES-NO KEY NOT LESS THAN HESAP-NO INVALID KEY
              CLOSE HES-NO    PERFORM HATA-I   PERFORM SAG-TARAF
              GO SONLA.
           IF L = 2 AND YO = 10    MOVE 1 TO N   MOVE 2 TO SAT
              MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
              START HES-NO KEY NOT LESS THAN HESAP-ADI INVALID KEY
              CLOSE HES-NO  PERFORM HATA-I    PERFORM SAG-TARAF
              GO SONLA.
       F-OKU2.
           READ HES-NO NEXT AT END  MOVE 0 TO CC  MOVE 2 TO SAT
                CLOSE HES-NO   GO FON2.
           IF HESAP-NO = SPACES  OR  HESAP-NO = "00000"  GO F-OKU2.
      *    MOVE HESAP-ADI TO ADI-K
      *    IF ADA = 4 AND AAA(1) NOT = KARSILAS(1)   MOVE 0 TO CC
      *           MOVE 2 TO SAT   CLOSE HES-NO   GO FON2.
           ADD 1 TO CC.
           IF CC > 1199 CLOSE HES-NO MOVE 0 TO CC MOVE 2 TO SAT GO FON2.
           MOVE HESAP-NO TO HESS-NO(CC)  MOVE HESAP-ADI TO DIZ-ADI(CC)
           MOVE KDV-ORAN TO KDV-ORAN3(CC) ZKDV-ORAN3(CC)
           DIVIDE H-FIYAT BY 1 GIVING Z-FIYAT(CC).
           DIVIDE FIYAT2  BY 1 GIVING Z-FIYAT2(CC).
           DIVIDE FIYAT3  BY 1 GIVING Z-FIYAT3(CC).
           DIVIDE FIYAT4  BY 1 GIVING Z-FIYAT4(CC).
           GO F-OKU2.
       FON2.
           ADD 1 TO CC.
           IF CC > 1199    ADD 1 TO SAT   DISPLAY
            "≥
      -"                   " LINE SAT POSITION 3 low  ADD 1 TO SAT
            DISPLAY
            "Yîn ve Page Tuülarçnç Kullan ,     <Enter> Seá
      -"                   "
              LINE SAT POSITION 3 REVERSE   MOVE 3 TO SAT    GO FAK.

           IF HESS-NO(CC) = SPACES     ADD 1 TO SAT   DISPLAY
            "≥                                                        
      -"                   " LINE SAT POSITION 3 low  ADD 1 TO SAT
            DISPLAY
            "Yîn ve Page Tuülarçnç Kullan ,     <Enter> Seá
      -"                   "
              LINE SAT POSITION 3 REVERSE   MOVE 3 TO SAT    GO FAK.

      *    DISPLAY CC LINE 14 POSITION 1  REVERSE
      *    DISPLAY HESAPNO(K) LINE 15 POSITION 1  REVERSE
      *    ACCEPT HESS-NO(CC) LINE 16 POSITION 1 UPDATE REVERSE
           IF HESAPNO(K) NOT GREATER THAN HESS-NO(CC)
              NEXT SENTENCE  ELSE  MOVE CC TO JK  GO FON2.
      *    IF N = 1 AND HESAPNO(K) NOT GREATER THAN DIZ-ADI(CC)
      *       NEXT SENTENCE  ELSE  MOVE CC TO JK  GO FON2.
           ADD 1 TO SAT.
           IF HESS-NO(CC) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY
            "≥
      -"                   " LINE SAT POSITION 3 LOW
                     HESS-NO(CC) LINE SAT POSITION 4  LOW
                     DIZ-ADI(CC) LINE SAT POSITION 21 LOW
                     Z-FIYAT(CC) LINE SAT POSITION 43 LOW
                    Z-FIYAT2(CC) LINE SAT POSITION 51 LOW
                    Z-FIYAT3(CC) LINE SAT POSITION 59 LOW
                    Z-FIYAT4(CC) LINE SAT POSITION 69 LOW
                  ZKDV-ORAN3(CC) LINE SAT POSITION 79 LOW.
        GIRA1.
           IF SAT > 23              DISPLAY
            "Yîn ve Page Tuülarçnç Kullan ,     <Enter> Seá  
      -"                   "
                LINE 25 POSITION 3 REVERSE   MOVE 3 TO SAT    GO FAK.

           IF HESS-NO(CC) = SPACES     ADD 1 TO SAT    DISPLAY
            "≥
      -"                   " LINE SAT POSITION 3 low  ADD 1 TO SAT
            DISPLAY
            "Yîn ve Page Tuülarçnç Kullan ,     <Enter> Seá  
      -"                   "
              LINE SAT POSITION 3 REVERSE   MOVE 3 TO SAT    GO FAK.
           GO FON2.
       FAK.
           MOVE CC TO S-SON ADD 1 TO S-SON SUBTRACT 1 FROM CC GIVING JJJ
           MOVE 1 TO N   COMPUTE JK = JK + 1
           MOVE JK TO CC  MOVE 22 TO SONA SONZ  COMPUTE SON-1 = SONA - 1
           COMPUTE SONZ-1 = SONZ - 1.  MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.  MOVE 0 TO N1.
       F3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.   COMPUTE N1 = N + 2.
       F12.
           MOVE 0 TO SW YO
           DISPLAY DIZ-ADI(CC) LINE N1 POSITION 21 REVERSE
              CONTROL CONTROL-VALUE 
            Z-FIYAT(CC) LINE N1 POSITION 43 REVERSE CONTROL
             CONTROL-VALUE
           Z-FIYAT2(CC) LINE N1 POSITION 51 REVERSE CONTROL
             CONTROL-VALUE
           Z-FIYAT3(CC) LINE N1 POSITION 59 REVERSE CONTROL
             CONTROL-VALUE
           Z-FIYAT4(CC) LINE N1 POSITION 69 REVERSE CONTROL
             CONTROL-VALUE
            ZKDV-ORAN3(CC) LINE N1 POSITION 79 REVERSE CONTROL
              CONTROL-VALUE
           ACCEPT HESS-NO(CC) LINE N1 POSITION 4 UPDATE REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
             DISPLAY HESS-NO(CC) LINE N1 POSITION 4  LOW
                     DIZ-ADI(CC) LINE N1 POSITION 21 LOW 
                     Z-FIYAT(CC) LINE N1 POSITION 43 LOW 
                    Z-FIYAT2(CC) LINE N1 POSITION 51 LOW 
                    Z-FIYAT3(CC) LINE N1 POSITION 59 LOW 
                    Z-FIYAT4(CC) LINE N1 POSITION 69 LOW 
                  ZKDV-ORAN3(CC) LINE N1 POSITION 79 LOW  GO FAAA2.
           MOVE HESS-NO(CC)  TO HESAP-NO2 HESAP3 HESAPNO(K) HESAP-KOD
           MOVE DIZ-ADI(CC)  TO HESAP-ADI HESAP-ADI1 Z-HESAP-ADI
                Z-HESAP-ADI2 HESAPNOA(K)  DIZ-ADI2(K).
           MOVE KDV-ORAN3(CC) TO KDV-ORAN1(K)
           MOVE 2 TO SATI.            PERFORM SAG-TARAF
      *    accept HESAP-NO2   LINE K1 POSITION 1 LOW UPDATE
      *    DISPLAY YH-NO(CC)   LINE K1 POSITION 7 LOW
           DISPLAY HESAPNO(K) LINE K1 POSITION 1 LOW
           DISPLAY Z-HESAP-ADI2 LINE K1 POSITION 10 LOW
                Z-IND-TUTAR LINE 5 POSITION 37 LOW CONTROL CONTROL-VALUE
              Z-ODEME-TUTAR LINE 5 POSITION 66 LOW CONTROL CONTROL-VALUE
           MOVE 0 TO SW YO      MOVE JJ TO CC       GO Z1.
       FAAA2.
           IF CC > 1175   GO F12.
      *          52(14) Yukarç, 53(22) Aüaßç
           IF AAAA = 1 AND SW = 27   MOVE 2 TO SATI
              PERFORM SAG-TARAF      MOVE 0 TO SW       GO SAGA.
           IF SW = 27  MOVE 2 TO SATI PERFORM SAG-TARAF MOVE 0 TO SW YO
              MOVE JJ TO CC       MOVE 0 TO SW YO        GO SAGA.
           IF SW = 53 AND HESS-NO(CC) = SPACES   GO F3.
           IF SW = 13 AND HESS-NO(CC) = SPACES   MOVE 2 TO SATI
              MOVE 0 TO SW YO   GO SAGA.
           IF SW = 67 AND CC < 1170  GO FYUK-PEC2.
           IF SW = 68 AND CC < 1170  GO FAS-PEC2.
           IF SW = 52 AND N1 = 3 AND CC NOT = 1  MOVE 2 TO SAT
              SUBTRACT 1 FROM CC GIVING T        MOVE T TO CC
              PERFORM YUK 22 TIMES              MOVE T TO CC    GO F3.
           IF SW = 52      GO FYUKARI2.
           IF SW = 53  AND  N1 = 24  MOVE 2 TO SAT
      *     SUBTRACT saTIR-SAYISI FROM CC PERFORM FON2 22 TIMES  GO F3.
            SUBTRACT 21 FROM CC   PERFORM YUK2 22 TIMES  GO F3.
           IF SW = 53          GO FASAGI2.
           IF SW = 13  MOVE 2 TO SATI          PERFORM SAG-TARAF
              MOVE HESS-NO(CC) TO HESAP-NO2 HESAP-NO
              DISPLAY HESAP-NO2 LINE K1 POSITION 1 LOW
                      HESAP-ADI LINE K1 POSITION 10    GO SAGA.
           GO F12.
**************
       FYUK-PEC2.
           IF CC < 23                MOVE 2 TO SAT N  MOVE 1 TO T CC
              PERFORM YUK 22 TIMES  MOVE T TO CC  MOVE 1 TO N  GO F3.
           MOVE 2 TO SAT N   SUBTRACT 22 FROM CC GIVING T  MOVE T TO CC
           PERFORM YUK 22 TIMES  MOVE T TO CC  MOVE 1 TO N    GO F3.
       FAS-PEC2.
           MOVE 2 TO SAT   MOVE CC TO T       MOVE S-SON TO CC 
           PERFORM YUK 22 TIMES
           ADD 22 TO T     MOVE 0 TO SW YO   MOVE T TO CC      GO F3.
       FASAGI2.
           IF N > SON-1   MOVE SONA TO N   ELSE    ADD 1 TO N CC.
           GO F3.
       FYUKARI2.
           IF N < 2       MOVE 1 TO N      ELSE    SUBTRACT 1 FROM N CC.
           GO F3.
       FYUKARI.
           MOVE CC TO J2.       ADD 22 TO J2
           IF HESS-NO(J2) = SPACES   GO F12.
       YUK.
           ADD 1 TO SAT.
           IF HESS-NO(CC) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥                                                  "
                        LINE SAT POSITION 3 LOW
                     HESS-NO(CC) LINE SAT POSITION 4 LOW
                     DIZ-ADI(CC) LINE SAT POSITION 21 LOW 
                     Z-FIYAT(CC) LINE SAT POSITION 43 LOW 
                    Z-FIYAT2(CC) LINE SAT POSITION 51 LOW 
                    Z-FIYAT3(CC) LINE SAT POSITION 59 LOW 
                    Z-FIYAT4(CC) LINE SAT POSITION 69 LOW 
                  ZKDV-ORAN3(CC) LINE SAT POSITION 79 LOW 
           ADD 1 TO CC.      MOVE CC TO S-SON.
       YUK2.
           ADD 1 TO CC.
      *    IF HESAPNO(K) < HESS-NO(CC)  NEXT SENTENCE
      *       ELSE  MOVE CC TO JK GO FON2.
           ADD 1 TO SAT.
           IF HESS-NO(CC) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥                                                  "
                        LINE SAT POSITION 3 LOW
                     HESS-NO(CC) LINE SAT POSITION 4 LOW
                     DIZ-ADI(CC) LINE SAT POSITION 21 LOW 
                     Z-FIYAT(CC) LINE SAT POSITION 43 LOW 
                    Z-FIYAT2(CC) LINE SAT POSITION 51 LOW 
                    Z-FIYAT3(CC) LINE SAT POSITION 59 LOW 
                    Z-FIYAT4(CC) LINE SAT POSITION 69 LOW 
                  ZKDV-ORAN3(CC) LINE SAT POSITION 79 LOW .
      *
      *                 FATURA  LòSTESò     
      *
       FATURA-LISTE.
           MOVE J TO JJ     INITIALIZE J D-ADI ESEC T-TUTAR R F-YAP JK
           DISPLAY " " LINE 25 ERASE EOS.       MOVE 2 TO SAT.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY
            "FaturaNo     Cari Ad            Soyad-Firma  
      -"Tutar         "
               LINE 2 POSITION 8 REVERSE CONTROL CONTROL-VALUE.
           OPEN INPUT FIS.
           IF HA = "35"   DISPLAY " " SIZE 80 LINE 25 POSITION 1
            "    örÅn Planç Yok. Tançmlayçnçz !!!.  <ENTER> òleri "
            LINE 15 POSITION 15 reverse BLINK CONTROL CONTROL-VALUE
              ACCEPT CEV LINE 5 POSITION 12  CLOSE HES-NO  GO SON.
           MOVE 1 TO YAPRAK YAPRAK2 L SAYAC SAT MOVE FF-CINS TO F-CINS
           MOVE T-YIL TO YIL-B            MOVE SPACES TO KDV-DAHI
           START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY  CLOSE FIS
            DISPLAY "  FATURA GòRòûò YAPILMAMIû.    " LINE 25
            POSITION 25 LOW  INITIALIZE YAPRAK SAYAC KDV-DAHI SW
             GO SONLA.
           MOVE 0 TO SW YO.
       FAT-OKU2.
           READ FIS NEXT AT END   GO FFON22.
           IF F-CINS = FF-CINS    NEXT SENTENCE   ELSE   GO FAT-OKU2.
      *    DISPLAY J LINE 3 POSITION 1  REVERSE 
      *    ACCEPT FIS-KEY LINE 4 POSITION 1 UPDATE REVERSE NO BEEP
           IF YAPRAK NOT = YAPRAK2      ADD 1 TO J
              COMPUTE T-TUTAR = T-TUTAR - IND-TUT1
              DIVIDE T-TUTAR BY 1 GIVING Z-FIYAT(J)  MOVE 0 TO T-TUTAR
              MOVE S-SIRA-NO2 TO S-SIRA-NO   PERFORM SICIL-OKUX
              MOVE YAPRAK2 TO F-YAPRAK(J) ZD-YAPRAK(J)
              MOVE S-AD TO DIZ-ADI(J)   MOVE IPTAL-ACIKLA TO DIZ-SOY(J)
              INITIALIZE R IPTAL-ACIKLA.
           MOVE INDIRIM-TUT TO IND-TUT1  MOVE 1 TO R
           MOVE CARI-KOD TO S-SIRA-NO2   MOVE F-CINS TO FF-CINS
           ADD TUTAR TO T-TUTAR          MOVE YAPRAK TO YAPRAK2
      *     DIVIDE T-TUTAR BY 1 GIVING Z-FIYAT(J) 
      *     MOVE S-SIRA-NO2 TO S-SIRA-NO   PERFORM SICIL-OKUX
      *     MOVE YAPRAK2 TO F-YAPRAK(J)  
            IF IPTAL = "ò" OR "i" MOVE "òPTAL" TO IPTAL-ACIKLA.
      *     MOVE S-SOY TO DIZ-SOY(J)
           GO FAT-OKU2.
       FFON22.
           IF R = 1   MOVE 2 TO SAT    ADD 1 TO J
              COMPUTE T-TUTAR = T-TUTAR - IND-TUT1
              DIVIDE T-TUTAR BY 1 GIVING Z-FIYAT(J)
              MOVE S-SIRA-NO2 TO S-SIRA-NO  PERFORM SICIL-OKUX
              MOVE YAPRAK2 TO F-YAPRAK(J) ZD-YAPRAK(J)
              MOVE S-AD TO DIZ-ADI(J)    MOVE S-SOY TO DIZ-SOY(J).
           MOVE 0 TO J.
       FFON2.
           ADD 1 TO SAT J.
           IF F-YAPRAK(J) = SPACES
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY
            "≥                                                   
      -"           " LINE SAT POSITION 8 LOW
                ZD-YAPRAK(J) LINE SAT POSITION 9  LOW
                  DIZ-ADI(J) LINE SAT POSITION 21 LOW
                  Z-FIYAT(J) LINE SAT POSITION 62 LOW 
                  DIZ-SOY(J) LINE SAT POSITION 76 LOW.
        FFIRA1.
           IF SAT > 23              DISPLAY
            "Yîn ve Page Tuülarçnç Kullan ,     <Enter> Seá  
      -"        " LINE 25 POSITION 8 REVERSE   MOVE 3 TO SAT    GO FFAK.
           IF F-YAPRAK(J) = 0        ADD 1 TO SAT    DISPLAY
            "≥                                                        
      -"        " LINE SAT POSITION 8 low     ADD 1 TO SAT      DISPLAY
            "Yîn ve Page Tuülarçnç Kullan ,     <Enter> Seá  
      -"        " LINE SAT POSITION 8 REVERSE   MOVE 3 TO SAT  GO FFAK.
           GO FFON2.
        FFAK.
           MOVE J TO S-SON  ADD 1 TO S-SON  SUBTRACT 1 FROM J GIVING JJJ
           MOVE 1 TO N J    MOVE 22 TO SONA SONZ.
           COMPUTE SON-1  = SONA - 1  COMPUTE SONZ-1 = SONZ - 1.
           MOVE 70 TO DON DONZ        COMPUTE DON-1  = DON  - 1
           COMPUTE DONZ-1 = DONZ - 1. MOVE 0 TO N1.
       FF3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.   COMPUTE N1 = N + 2.
       FF12.
           MOVE 0 TO SW YO
           DISPLAY DIZ-ADI(J) LINE N1 POSITION 21 REVERSE CONTROL
              CONTROL-VALUE
           ZD-YAPRAK(J) LINE N1 POSITION 9 REVERSE CONTROL CONTROL-VALUE
      *     DIZ-SOY(J) LINE N1 POSITION 40 REVERSE CONTROL CONTROL-VALUE
           Z-FIYAT(J) LINE N1 POSITION 62 REVERSE CONTROL CONTROL-VALUE
           ACCEPT F-YAPRAK(J) LINE N1 POSITION 9 UPDATE REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
             DISPLAY ZD-YAPRAK(J) LINE N1 POSITION 9 LOW
                       DIZ-ADI(J) LINE N1 POSITION 21 LOW
                       Z-FIYAT(J) LINE N1 POSITION 62 LOW
                       DIZ-SOY(J) LINE N1 POSITION 76 LOW  GO FFAAA2.
           MOVE F-YAPRAK(J) TO YAPRAK1 Z-YAPRAK
           DISPLAY Z-YAPRAK LINE 1 POSITION 9 LOW
           MOVE 2 TO SATI PERFORM SAG-TARAF MOVE 0 TO SW YO MOVE JJ TO J
           GO AC.

       FFAAA2.
      *          52(14) Yukarç, 53(22) Aüaßç
           IF AAAA = 1 AND SW = 27   MOVE 2 TO SATI     MOVE 0 TO SW
                    PERFORM ZEMIN   GO YAPRAK1.
           IF SW = 27  MOVE 2 TO SATI PERFORM SAG-TARAF MOVE 0 TO SW YO
              MOVE JJ TO J  MOVE 0 TO SW YO   PERFORM ZEMIN   GO YAPRAK1.
           IF SW = 53 AND F-YAPRAK(J) = 0  GO FF3.
           IF SW = 13 AND F-YAPRAK(J) = 0  MOVE 2 TO SATI
              MOVE 0 TO SW YO  MOVE F-YAPRAK(J)  TO YAPRAK1  GO AC.
           IF SW = 67  GO FFYUK-PEC2.
           IF SW = 68  GO FFAS-PEC2.
           IF SW = 52 AND N1 = 3 AND J NOT = 1  MOVE 2 TO SAT
              SUBTRACT 1 FROM J GIVING T        MOVE T TO J
              PERFORM FYUK 22 TIMES              MOVE T TO J    GO FF3.
           IF SW = 52   GO FFYUKARI2.
           IF SW = 53  AND  N1 = 24  MOVE 2 TO SAT
      *     SUBTRACT saTIR-SAYISI FROM J   PERFORM FFON2 22 TIMES  GO F3.
            SUBTRACT 21 FROM J   PERFORM FFON2 22 TIMES  GO FF3.
           IF SW = 53  GO FFASAGI2.
           IF SW = 13  MOVE 2 TO SATI          PERFORM SAG-TARAF
              MOVE F-YAPRAK(J)  TO YAPRAK1    GO AC.
           GO FF12.
**************
       FFYUK-PEC2.
           IF J < 23                MOVE 2 TO SAT N   MOVE 1 TO T J
              PERFORM FYUK 22 TIMES  MOVE T TO J  MOVE 1 TO N  GO FF3.
           MOVE 2 TO SAT N   SUBTRACT 22 FROM J GIVING T    MOVE T TO J
           PERFORM FYUK 22 TIMES  MOVE T TO J  MOVE 1 TO N       GO FF3.
       FFAS-PEC2.
           MOVE 2 TO SAT   MOVE J TO T       MOVE S-SON TO J 
           PERFORM FYUK 22 TIMES
           ADD 22 TO T     MOVE 0 TO SW YO   MOVE T TO J       GO FF3.
       FFASAGI2.
           IF N > SON-1   MOVE SONA TO N   ELSE    ADD 1 TO N J.
           GO FF3.
       FFYUKARI2.
           IF N < 2       MOVE 1 TO N      ELSE    SUBTRACT 1 FROM N J.
           GO FF3.
       FFYUKARI.
           MOVE J TO J2.       ADD 22 TO J2
           IF HESS-NO(J2) = SPACES   GO FF12.
       FYUK.
           ADD 1 TO SAT.
           IF F-YAPRAK(J) = 0
              DISPLAY SPACES SIZE 25 LINE SAT POSITION 56.
           DISPLAY "≥                                                  "
                        LINE SAT POSITION 8 LOW
               ZD-YAPRAK(J) LINE SAT POSITION 9 LOW
                 DIZ-ADI(J) LINE SAT POSITION 21 LOW 
                 Z-FIYAT(J) LINE SAT POSITION 62 LOW 
                 DIZ-SOY(J) LINE SAT POSITION 76 LOW.
           ADD 1 TO J.      MOVE J TO S-SON.

      *
      *    CARò SIRALAMA
      *
       SIRA-NO.
      *     IF NEY = 4  AND  S-AD = SPACES     MOVE "A" TO S-AD.
           DISPLAY " " LINE 25 ERASE EOS.
           MOVE 2 TO SAT  MOVE 0 TO J GEL JK
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY
            " CariKod  Adç                                           "
               LINE 2 POSITION 25 REVERSE CONTROL CONTROL-VALUE
           OPEN INPUT SICIL.
           IF YO = 10  INITIALIZE S-SIRA-NO
              START SICIL KEY NOT LESS THAN S-SIRA-NO INVALID KEY
                    CLOSE SICIL   PERFORM HATA   GO ZEMIN.
           IF YO = 9  MOVE 1 TO KKK   MOVE S-AD TO ADI
              MOVE 2 TO SAT      INITIALIZE S-AD J
              START SICIL KEY NOT LESS THAN S-AD INVALID KEY
                    CLOSE SICIL  PERFORM HATA   GO ZEMIN.
           IF YO = 8     MOVE 1 TO KKK   INITIALIZE S-SOY
               START SICIL KEY NOT LESS THAN S-SOY INVALID KEY
                     CLOSE SICIL   PERFORM HATA   GO ZEMIN.
       SI-OKU2.
           READ SICIL NEXT AT END   MOVE 0 TO J   CLOSE SICIL   GO SON2.
      *    IF NEY = 4 MOVE S-AD TO ADI-K
      *     IF AAA(1) NOT = KARSILAS(1) MOVE 1 TO J CLOSE SICIL GO SON2.
      *    IF NEY = 5 MOVE S-SOY TO ADI-K
      *     IF AAA(1) NOT = KARSILAS(1) MOVE 1 TO J CLOSE SICIL GO SON2.
           IF S-AD = SPACES   GO SI-OKU2.
           ADD 1 TO J.
           IF J >  400   CLOSE SICIL   MOVE 0 TO J   GO SON2.
           MOVE S-SIRA-NO TO DEG1(J).  MOVE S-AD TO DIZ-ADI(J).
           GO SI-OKU2.
       SON2.
           ADD 1 TO J.
      *    DISPLAY J LINE 15 POSITION 4 REVERSE.
           IF DEG1(J) = SPACES  ADD 1 TO SAT           DISPLAY
             "≤                                                     "
                LINE SAT POSITION 25 LOW CONTROL CONTROL-VALUE
                 ADD 1 TO SAT
             DISPLAY
            " Yîn ve Page Tuülarçnç Kullançn,  <Enter>_ Seá         "
                LINE SAT POSITION 25 REVERSE CONTROL CONTROL-VALUE
                 MOVE 3 TO SAT    GO AK.

           IF J > 400          DISPLAY
            " Yîn ve Page Tuülarçnç Kullançn,  <Enter>_ Seá         "
                 LINE 25 POSITION 25 REVERSE
                  CONTROL CONTROL-VALUE MOVE 3 TO SAT     GO AK.
           IF S-SIRA-NO1 NOT GREATER THAN DEG1(J)
      *       DISPLAY S-SIRA-NO1 LINE 16 POSITION 1  REVERSE
      *       ACCEPT DEG1(J) LINE 17 POSITION 1 UPDATE REVERSE
              NEXT SENTENCE  ELSE  MOVE J TO JK  GO SON2.
      *    IF S-AD1 NOT GREATER THAN DIZ-ADI(J)  NEXT SENTENCE
      *       ELSE  MOVE J TO JK  GO SON2.
           ADD 1 TO SAT.
           IF DEG1(J) = SPACES
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY
            "≤                                                       "
                        LINE SAT POSITION 25 LOW CONTROL CONTROL-VALUE
                DEG1(J) LINE SAT POSITION 26 LOW CONTROL CONTROL-VALUE
             DIZ-ADI(J) LINE SAT POSITION 41 LOW CONTROL CONTROL-VALUE.
       SIRA1.
           IF SAT > 23           DISPLAY
            " Yîn ve Page Tuülarçnç Kullançn,  <Enter>_ Seá         "
                 LINE 25 POSITION 25 REVERSE
                  CONTROL CONTROL-VALUE MOVE 3 TO SAT     GO AK.
           IF DEG1(J) = 0    ADD 1 TO SAT           DISPLAY
             "≤                                                     "
                LINE SAT POSITION 25 LOW CONTROL CONTROL-VALUE
                 ADD 1 TO SAT
             DISPLAY
            " Yîn ve Page Tuülarçnç Kullançn,  <Enter>_ Seá         "
                LINE SAT POSITION 25 REVERSE CONTROL CONTROL-VALUE
                 MOVE 3 TO SAT    GO AK.
           GO SON2.
        AK.
           MOVE J TO S-SON.     ADD 1 TO S-SON.
           SUBTRACT 1 FROM J GIVING JJJ SSS.
           MOVE 1 TO N         COMPUTE JK = JK + 1      MOVE JK TO J.
           MOVE 1 TO KKK .             MOVE 22 TO SON5 SONZ.
           COMPUTE SON-1  = SON5 - 1.
           COMPUTE SONZ-1 = SONZ - 1.  MOVE 70 TO DON DONZ
           COMPUTE DON-1  = DON  - 1.
           COMPUTE DONZ-1 = DONZ - 1.  MOVE 0 TO K1.
       Z3.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           COMPUTE K1 = KKK + 2.
       12.
           IF J < 1  MOVE 1 TO J  GO Z3.
           MOVE 0 TO SW.    DISPLAY
            DIZ-ADI(J) LINE K1 POSITION 41 REVERSE CONTROL CONTROL-VALUE
           ACCEPT DEG1(J) LINE K1 POSITION 26 UPDATE REVERSE
               NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION SW
             MOVE DEG1(J) TO S-SIRA-NO S-SIRA-NO1
             DISPLAY DEG1(J) LINE K1 POSITION 26 LOW
             DIZ-ADI(J) LINE K1 POSITION 41 low CONTROL CONTROL-VALUE
             GO AAA2.
           PERFORM SAG-TARAF          PERFORM BASLIKZ.
      *    MOVE 1 TO KK    PERFORM GORUNTUZ SATIR-SAYISI TIMES
           MOVE DEG1(J) TO S-SIRA-NO S-SIRA-NO1
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY
            S-SIRA-NO1 LINE 2 POSITION 9 LOW CONTROL CONTROL-VALUE
      *           S-AD LINE 1 POSITION 35 LOW CONTROL CONTROL-VALUE
      *        VER-DAI LINE 2 POSITION 14 LOW CONTROL CONTROL-VALUE
      *         ADRES1 LINE 2 POSITION 48 LOW CONTROL CONTROL-VALUE.
           MOVE 0 TO YO 
           GO SICIL-OKU.
       AAA2.
      *      52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27  PERFORM SAG-TARAFF  MOVE 0 TO SW YO
              INITIALIZE S-SIRA-NO1  GO S-KOD.
           IF SW = 53 AND DEG1(J) = SPACES GO 12.
           IF SW = 13 AND DEG1(J) = 0  MOVE 0 TO SW     GO ZEMIN.
           IF SW = 67 GO YUK-PEC2.
           IF SW = 68 GO AS-PEC2.
           IF SW = 52 AND K1 = 3 AND J NOT = 1  MOVE 2 TO SAT
              SUBTRACT 1 FROM J GIVING T         MOVE T TO J
              PERFORM YUK3 22 TIMES     MOVE T TO J     GO Z3.
      *    IF SW = 52 AND DEG1(J) = SPACES GO Z3.
           IF SW = 52 GO YUKARI2.
           IF SW = 53 AND K1 = 24  MOVE 2 TO SAT
             SUBTRACT SATIR-SAYISI FROM J PERFORM YUK22 22 TIMES  GO Z3.
           IF SW = 53 GO ASAGI2.
           IF SW = 13 PERFORM SAG-TARAF
              MOVE S-SIRA-NO TO YAPRAK1 Z-YAPRAK 
              DISPLAY Z-YAPRAK LINE 1 POSITION 9 LOW  GO SICIL-OKU.
       YUK-PEC2.
           IF J < 23  MOVE 2 TO SAT KKK  MOVE 1 TO T J
            PERFORM YUK3 22 TIMES   MOVE T TO J   MOVE 1 TO KKK  GO Z3.
           MOVE 2 TO SAT KKK   SUBTRACT 22 FROM J GIVING T  MOVE T TO J
           PERFORM YUK3 22 TIMES  MOVE T TO J   MOVE 1 TO KKK    GO Z3.
       AS-PEC2.
           MOVE 2 TO SAT.         MOVE J TO T      MOVE S-SON TO J 
           PERFORM YUK3 22 TIMES  ADD 22 TO T      MOVE 0 TO SW.
           MOVE T TO J            GO Z3.
       YUK3.
           ADD 1 TO SAT.
           IF DEG1(J) = SPACES
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY "≤ " LINE SAT POSITION 25 LOW CONTROL CONTROL-VALUE
                DEG1(J) LINE SAT POSITION 26 LOW CONTROL CONTROL-VALUE
             DIZ-ADI(J) LINE SAT POSITION 41 LOW CONTROL CONTROL-VALUE.
           ADD 1 TO J.  MOVE J TO S-SON.
       YUK22.
           ADD 1 TO J SAT.
           IF DEG1(J) = SPACES
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY "≤ " LINE SAT POSITION 25 LOW CONTROL CONTROL-VALUE
                DEG1(J) LINE SAT POSITION 26 LOW CONTROL CONTROL-VALUE
             DIZ-ADI(J) LINE SAT POSITION 41 LOW CONTROL CONTROL-VALUE.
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
           DISPLAY " " LINE 25 ERASE EOS. INITIALIZE D-ADI J GEL SW
           MOVE 2 TO SAT.    
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY "Personel  Adç                       "
              LINE 2 POSITION 45 REVERSE CONTROL CONTROL-VALUE
           OPEN INPUT GARSON.
           IF YO = 9   MOVE 1 TO KKK     INITIALIZE G-SIRA-NO G-AD
              START GARSON KEY NOT LESS THAN G-AD INVALID KEY
                    CLOSE GARSON   PERFORM HATA   GO ZEMIN.
           IF YO = 10  INITIALIZE G-SIRA-NO G-AD
              START GARSON KEY NOT LESS THAN G-SIRA-NO INVALID KEY
                    CLOSE GARSON   PERFORM HATA   GO ZEMIN.
       GI-OKU2.
           READ GARSON NEXT AT END   MOVE 0 TO J  CLOSE GARSON GO GON2.
           ADD 1 TO J.
           IF J >  100  CLOSE GARSON  MOVE 0 TO J  GO GON2.
           MOVE G-SIRA-NO  TO DEG1(J)   MOVE G-AD  TO DIZ-ADI(J).
           GO GI-OKU2.
       GON2.
           ADD 1 TO SAT J.
           IF DEG1(J) = SPACES
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY     "≤                                   "
                        LINE SAT POSITION 45 LOW CONTROL CONTROL-VALUE
                DEG1(J) LINE SAT POSITION 46 LOW CONTROL CONTROL-VALUE
             DIZ-ADI(J) LINE SAT POSITION 55 LOW CONTROL CONTROL-VALUE.
       GIRA1.
           IF SAT > 23 DISPLAY  "Yîn ve Page Tuü.Kullan, <Enter> Seá "
                 LINE 25 POSITION 45 REVERSE
                CONTROL CONTROL-VALUE MOVE 3 TO SAT     GO GK.
           IF DEG1(J) = 0    ADD 1 TO SAT
              DISPLAY  "≤                                   "
                LINE SAT POSITION 45 LOW CONTROL CONTROL-VALUE
                 ADD 1 TO SAT
              DISPLAY  "Yîn ve Page Tuü.Kullan, <Enter> Seá "
                LINE SAT POSITION 45 REVERSE CONTROL CONTROL-VALUE
                  MOVE 3 TO SAT    GO AK.
           GO GON2.
        GK.
           MOVE J TO S-SON.     ADD 1 TO S-SON.
           SUBTRACT 1 FROM J GIVING JJJ SSS.
           MOVE 1 TO KKK J .    MOVE 22 TO SON5 SONZ.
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
      *         MOVE DEG1(J) TO G-SIRA-NO GARSON-KOD1(K)
            DISPLAY DEG1(J) LINE G1 POSITION 46 LOW
            DIZ-ADI(J) LINE G1 POSITION 55 CONTROL CONTROL-VALUE
            GO GAA2.
           DISPLAY "                                            " LINE 2
                   POSITION 45 LOW
           MOVE 2 TO SATI.     PERFORM SAG-TARAF     MOVE 0 TO SW YO
           MOVE DEG1(J)    TO G-SIRA-NO GARSON-KOD1(K)
           MOVE DIZ-ADI(J) TO GARSON-ADI(K) G-AD  HZ-GARSON.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY GARSON-KOD1(K) LINE K1 POSITION 76 REVERSE CONTROL
                   CONTROL-VALUE
           MOVE 7 TO L       PERFORM IND-HESAP2
           GO 7.
       GAA2.
      * 52(14) Yukarç, 53(22) Aüaßç
           IF SW = 27 PERFORM SAG-TARAF  MOVE 0 TO SW  GO 6.
           IF SW = 53 AND DEG1(J) = 0  GO G3.
           IF SW = 13 AND DEG1(J) = 0  MOVE 0 TO SW     GO ZEMIN.
           IF SW = 67 GO YUK-PECG.
           IF SW = 68 GO AS-PECG.
           IF SW = 52 AND G1 = 3 AND J NOT = 1  MOVE 2 TO SAT
              SUBTRACT 1 FROM J GIVING T         MOVE T TO J
              PERFORM YUK3 22 TIMES     MOVE T TO J     GO G3.
      *    IF SW = 52 AND DEG1(J) = SPACES GO G3.
           IF SW = 52 GO YUKARIG.
           IF SW = 53 AND G1 = 24  MOVE 2 TO SAT
             SUBTRACT SATIR-SAYISI FROM J  PERFORM SON2 22 TIMES  GO G3.
           IF SW = 53 GO ASAGIG.
           IF SW = 13 PERFORM SAG-TARAF.
       YUK-PECG.
           IF J < 23   MOVE 2 TO SAT KKK    MOVE 1 TO T J
            PERFORM YUK3 22 TIMES   MOVE T TO J   MOVE 1 TO KKK   GO G3.
           MOVE 2 TO SAT KKK   SUBTRACT 22 FROM J GIVING T  MOVE T TO J
           PERFORM YUKG 22 TIMES  MOVE T TO J   MOVE 1 TO KKK     GO G3.
       AS-PECG.
           MOVE 2 TO SAT.  MOVE J TO T  MOVE S-SON TO J 
           PERFORM YUK3 22 TIMES  ADD 22 TO T
           MOVE 0 TO SW.   MOVE T TO J          GO G3.

       YUKG.
           ADD 1 TO SAT.
           IF DEG1(J) = SPACES 
              DISPLAY SPACES SIZE 38 LINE SAT POSITION 40.
           DISPLAY "≤ " LINE SAT POSITION 25 LOW CONTROL CONTROL-VALUE 
                DEG1(J) LINE SAT POSITION 46 LOW CONTROL CONTROL-VALUE
             DIZ-ADI(J) LINE SAT POSITION 55 LOW CONTROL CONTROL-VALUE
           ADD 1 TO J.        MOVE J TO S-SON.

       ASAGIG.
           IF KKK > SON-1 MOVE SON5 TO KKK  ELSE  ADD 1 TO KKK J.
           GO G3.
       YUKARIG.
           IF KKK < 2     MOVE 1 TO KKK     ELSE  SUBTRACT 1 FROM KKK J.
           GO G3.

***********************
       SAG-TARAFF.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY
            "                                                          
      -"     " LINE 2 POSITION 8 CONTROL CONTROL-VALUE
            "                                                          
      -"     " LINE 3 POSITION 8 CONTROL CONTROL-VALUE
            "                                                           
      -"    " LINE 4 POSITION 3 CONTROL CONTROL-VALUE
            "                                                           
      -"            " LINE 5 POSITION 3 CONTROL CONTROL-VALUE
            "CariKod:                  Adç:  "
             LINE 2 POSITION 1 low CONTROL CONTROL-VALUE
            "KDVDahil: " LINE 1 POSITION 17 low CONTROL CONTROL-VALUE
            "òndirim :                                            "
              LINE 5 POSITION 28 low CONTROL CONTROL-VALUE
             "ôdenen: " LINE 5 POSITION 58 low CONTROL CONTROL-VALUE
             " Adres : " LINE 3 POSITION 1 low CONTROL CONTROL-VALUE
             "V.D.-No: " LINE 4 POSITION 1 low CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY
      * GARSON-ADI(K)  LINE 3 POSITION 63 LOW    CONTROL CONTROL-VALUE
      *       S-SIRA-NO1 LINE 2 POSITION 9 LOW CONTROL CONTROL-VALUE
      *        S-AD LINE 2 POSITION 31 LOW CONTROL CONTROL-VALUE
      *        S-SOY LINE 2 POSITION 58 LOW CONTROL CONTROL-VALUE
      *      ADRES1 LINE 3 POSITION 9  LOW CONTROL CONTROL-VALUE
                   T-YIL LINE 1 POSITION 77 REVERSE
                   Z-GUN LINE 1 POSITION 38 LOW CONTROL CONTROL-VALUE
                    Z-AY LINE 1 POSITION 41 LOW CONTROL CONTROL-VALUE
      *             G-AD LINE 3 POSITION 63 reverse CONTROL CONTROL-VALUE
                HZ-SAAT LINE 1 POSITION 68 LOW
                    ":" LINE 1 POSITION 70 LOW
              HZ-DAKIKA LINE 1 POSITION 71 LOW

           MOVE 1 TO T     MOVE BAS-SATIR TO SATI.
           PERFORM SAG-TARAF1 SATIR-SAY1 TIMES.
           IF AA = 0   DISPLAY " " LINE 25 ERASE EOS
                 " F1_ Son      "  LINE 25 POSITION 1 LOW         ELSE
             DISPLAY " " LINE 25 ERASE EOS
               " F1_ Son, F2_ Fatura Yaz, F7_ Satçr Silme "
                    LINE 25 POSITION 1 REVERSE.
      *     perform IND-HESAP2.
         PERFORM BASLIKZ.
       SAG-TARAF.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY
            "                                                          
      -"     " LINE 2 POSITION 8 CONTROL CONTROL-VALUE
            "                                                          
      -"     " LINE 3 POSITION 8 CONTROL CONTROL-VALUE
            "                                                           
      -"    " LINE 4 POSITION 3 CONTROL CONTROL-VALUE
            "                                                           
      -"            " LINE 5 POSITION 3 CONTROL CONTROL-VALUE
            "CariKod:                  Adç:  "
             LINE 2 POSITION 1 low CONTROL CONTROL-VALUE
            "KDVDahil: " LINE 1 POSITION 17 low CONTROL CONTROL-VALUE
             "òndirim :                "
              LINE 5 POSITION 28 low CONTROL CONTROL-VALUE
              "ôdenen: " LINE 5 POSITION 58 low CONTROL CONTROL-VALUE
             " Adres : " LINE 3 POSITION 1  low CONTROL CONTROL-VALUE
             "V.D.-No: " LINE 4 POSITION 1  low CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY
      * GARSON-ADI(K)  LINE 3 POSITION 63 LOW    CONTROL CONTROL-VALUE
              S-SIRA-NO1 LINE 2 POSITION 9 LOW CONTROL CONTROL-VALUE
               S-AD LINE 2 POSITION 31 LOW CONTROL CONTROL-VALUE
      *        S-SOY LINE 2 POSITION 58 LOW CONTROL CONTROL-VALUE
             ADRES1 LINE 3 POSITION 9  LOW CONTROL CONTROL-VALUE
            VER-DAI LINE 4 POSITION 9  LOW CONTROL CONTROL-VALUE
                   T-YIL LINE 1 POSITION 77 REVERSE
                   Z-GUN LINE 1 POSITION 38 LOW CONTROL CONTROL-VALUE
                    Z-AY LINE 1 POSITION 41 LOW CONTROL CONTROL-VALUE
      *             G-AD LINE 3 POSITION 63 reverse CONTROL CONTROL-VALUE
                HZ-SAAT LINE 1 POSITION 68 LOW
                    ":" LINE 1 POSITION 70 LOW
              HZ-DAKIKA LINE 1 POSITION 71 LOW

           MOVE 1 TO T     MOVE BAS-SATIR TO SATI.
           PERFORM SAG-TARAF1 SATIR-SAY1 TIMES.
           IF AA = 0   DISPLAY " " LINE 25 ERASE EOS
                 " F1_ Son      "  LINE 25 POSITION 1 LOW         ELSE
             DISPLAY " " LINE 25 ERASE EOS
               " F1_ Son, F2_ Fatura Yaz, F7_ Satçr Silme "
                    LINE 25 POSITION 1 REVERSE.
           perform IND-HESAP2.         PERFORM BASLIKZ.
       SAG-TARAF1.
           ADD 1 TO SATI.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE BIRIMF(T) TO Z-KDVLI(T).
           DISPLAY 
            "                                                         
      -"     "  LINE SATI POSITION 3
                      HESAPNO(T) LINE SATI POSITION 1  LOW
                     HESAPNOA(T) LINE SATI POSITION 10 LOW
                     Z-MIKTAR(T) LINE SATI POSITION 16 LOW
                      Z-KDVLI(T) LINE SATI POSITION 25 LOW
                     ZB-TUTAR(T) LINE SATI POSITION 40 LOW 
                     ACIKLAMA(T) LINE SATI POSITION 56 LOW
                  GARSON-KOD1(T) LINE SATI POSITION 76 LOW
           ADD 1 TO T.
       SAG-TARAF2.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY 
            "                                                           
      -"   "    LINE SATI POSITION 3.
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

       T-ISLE.
           ADD 1 TO I.
           IF P(I) = 0  GO T-ISLE2.
           IF P(I) = 1  GO T-ISLE1.
       T-ISLEA.
           IF P(I) = 2  PERFORM IKI.
           IF P(I) = 3  PERFORM UC.
           IF P(I) = 4  PERFORM DORT.
           IF P(I) = 5  PERFORM BES.
           IF P(I) = 6  PERFORM ALTI.
           IF P(I) = 7  PERFORM YEDI.
           IF P(I) = 8  PERFORM SEKIZ.
           IF P(I) = 9  PERFORM DOKUZ.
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
           IF P(I) = 5 PERFORM ELLI.
           IF P(I) = 6 PERFORM ALTMIS.
           IF P(I) = 7 PERFORM YETMIS.
           IF P(I) = 8 PERFORM SEKSEN.
           IF P(I) = 9 PERFORM DOKSAN.
       T-ISLE3.
           ADD 1 TO I.
           IF P(I) = 0  GO T-ISLE4.
           IF P(I) = 1  PERFORM BIR GO T-ISLE4A.
           PERFORM ISLEA.
       T-ISLE4.
           IF P(1) = 0 AND P(2) = 0 AND P(3) = 0 GO M-ISLE.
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
           IF P(I) = 1  PERFORM ONN.
           IF P(I) = 2  PERFORM YIRMI.
           IF P(I) = 3  PERFORM OTUZ.
           IF P(I) = 4  PERFORM KIRK.
           IF P(I) = 5  PERFORM ELLI.
           IF P(I) = 6  PERFORM ALTMIS.
           IF P(I) = 7  PERFORM YETMIS.
           IF P(I) = 8  PERFORM SEKSEN.
           IF P(I) = 9  PERFORM DOKSAN.
       M-ISLE3.
           ADD 1 TO I.
           IF P(I) = 0 GO M-ISLE4.
           IF P(I) = 1 PERFORM BIR GO M-ISLE4A.
           PERFORM ISLEA.
       M-ISLE4.
           IF P(4) = 0 AND P(5) = 0 AND P(6) = 0 GO ISLE.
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
           IF P(I) = 1 PERFORM BIR  GO ISLE4A.
           PERFORM ISLEA.
       ISLE4.
           IF P(7) = 0 AND P(8) = 0 AND P(9) = 0 GO ISLE5.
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
      * 11. Eleman
           ADD 1 TO I.
           IF P(I) = 0  GO ISLE8.
           PERFORM ISLE20.

       ISLE8.
      *    12. eleman
           ADD 1 TO I.
           IF P(I) = 0  GO ISLE9.
           IF P(I) = 1  GO ISLE9A.
      *    IF P(I) = 1  PERFORM BIR  GO ISLE9A.
           PERFORM ISLEA.
      *    PERFORM BIN.
       ISLE9.
           IF P(10) = 0 AND P(11) = 0 AND P(12) = 0  GO ISLE10.
       ISLE9A.
           IF ( P(10) NOT = 0 OR P(11) NOT = 0 ) AND P(12) = 1
                PERFORM BIR.
           PERFORM BIN.
       ISLE10.
           ADD 1 TO I.
           IF P(I) = 0  GO ISLE12.
           IF P(I) = 1  GO ISLE11.
           PERFORM ISLEA.
       ISLE11.
           PERFORM YUZ.
       ISLE12.
           ADD 1 TO I.
           IF P(I) = 0  GO ISLE13.
           PERFORM ISLE20.
       ISLE13.
           ADD 1 TO I.
           IF P(I) = 0  GO ISLE-SON.
           IF P(I) = 1  PERFORM BIR  GO ISLE-SON.
           PERFORM ISLEA.
       ISLE-SON.
           MOVE " " TO YAZ (J) .           ADD 1 TO J.
           MOVE "Y" TO YAZ (J) .           ADD 1 TO J.
           MOVE "T" TO YAZ (J) .           ADD 1 TO J.
           MOVE "L" TO YAZ(J) .            ADD 1 TO J.
           MOVE "." TO YAZ(J) .            ADD 1 TO J.
           MOVE " " TO YAZ(J) .           ADD 1 TO J.
       ISLE-SON1.
******************

       KISLE2.
           MOVE 1 TO I.
           IF P2(I) = 0  GO KISLE3.
       KISLE20.
           IF P2(I) = 1  PERFORM ONN.
           IF P2(I) = 2  PERFORM YIRMI.
           IF P2(I) = 3  PERFORM OTUZ.
           IF P2(I) = 4  PERFORM KIRK.
           IF P2(I) = 5  PERFORM ELLI.
           IF P2(I) = 6  PERFORM ALTMIS.
           IF P2(I) = 7  PERFORM YETMIS.
           IF P2(I) = 8  PERFORM SEKSEN.
           IF P2(I) = 9  PERFORM DOKSAN.
       KISLE3.
           ADD 1 TO I.
           IF P2(1) = 0  AND P2(2) = 0 PERFORM BITIR GO TAH-SON2.
           IF P2(I) = 0  GO KISLE4.
           IF P2(I) = 1  PERFORM BIR.
           IF P2(I) = 2  PERFORM IKI.
           IF P2(I) = 3  PERFORM UC.
           IF P2(I) = 4  PERFORM DORT.
           IF P2(I) = 5  PERFORM BES.
           IF P2(I) = 6  PERFORM ALTI.
           IF P2(I) = 7  PERFORM YEDI.
           IF P2(I) = 8  PERFORM SEKIZ.
           IF P2(I) = 9  PERFORM DOKUZ.
       KISLE4.
           MOVE " " TO YAZ(J).           ADD 1 TO J.
           MOVE "Y" TO YAZ(J).           ADD 1 TO J.
           MOVE "." TO YAZ(J).           ADD 1 TO J.
           MOVE "K" TO YAZ(J).           ADD 1 TO J.
           MOVE "u" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" TO YAZ(J).           ADD 1 TO J.
           MOVE "u" TO YAZ(J).           ADD 1 TO J.
           MOVE "ü" TO YAZ(J).           ADD 1 TO J.
           MOVE "'" TO YAZ(J).           ADD 1 TO J.
           MOVE "d" TO YAZ(J).           ADD 1 TO J.
           MOVE "u" TO YAZ(J).           ADD 1 TO J.
           MOVE "r" to YAZ(J).           ADD 1 TO J.
           MOVE "." to YAZ(J).           ADD 1 TO J.
      *    MOVE "." TO YAZ(J).            ADD 1 TO J.
      *    IF P(7) = 0 AND P(8) = 0 AND P(9) = 0  GO KISLE5.
       TAH-SON2.

*****************
       ISLE-SON2.
           GO YAZIM-SON2.
       BIR.
           MOVE "B" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "r" TO YAZ(J) .           ADD 1 TO J.
       IKI.
           MOVE "ò" TO YAZ(J) .           ADD 1 TO J.
           MOVE "k" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
       UC.
           MOVE "ö" TO YAZ(J) .           ADD 1 TO J.
           MOVE "á" TO YAZ(J) .           ADD 1 TO J.
       DORT.
           MOVE "D" TO YAZ(J) .           ADD 1 TO J.
           MOVE "î" TO YAZ(J) .           ADD 1 TO J.
           MOVE "r" TO YAZ(J) .           ADD 1 TO J.
           MOVE "t" TO YAZ(J) .           ADD 1 TO J.
       BES.
           MOVE "B" TO YAZ(J) .           ADD 1 TO J.
           MOVE "e" TO YAZ(J) .           ADD 1 TO J.
           MOVE "ü" TO YAZ(J) .           ADD 1 TO J.
       ALTI.
           MOVE "A" TO YAZ(J) .           ADD 1 TO J.
           MOVE "l" TO YAZ(J) .           ADD 1 TO J.
           MOVE "t" TO YAZ(J) .           ADD 1 TO J.
           MOVE "ç" TO YAZ(J) .           ADD 1 TO J.
       YEDI.
           MOVE "Y" TO YAZ(J) .           ADD 1 TO J.
           MOVE "e" TO YAZ(J) .           ADD 1 TO J.
           MOVE "d" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
      
       SEKIZ.
           MOVE "S" TO YAZ(J) .           ADD 1 TO J.
           MOVE "e" TO YAZ(J) .           ADD 1 TO J.
           MOVE "k" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "z" TO YAZ(J) .           ADD 1 TO J.
            
       DOKUZ.
           MOVE "D" TO YAZ(J) .           ADD 1 TO J.
           MOVE "o" TO YAZ(J) .           ADD 1 TO J.
           MOVE "k" TO YAZ(J) .           ADD 1 TO J.
           MOVE "u" TO YAZ(J) .           ADD 1 TO J.
           MOVE "z" TO YAZ(J) .           ADD 1 TO J.
       ONN.
           MOVE "O" TO YAZ(J) .           ADD 1 TO J.
           MOVE "n" TO YAZ(J) .           ADD 1 TO J.
       YIRMI.
           MOVE "Y" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "r" TO YAZ(J) .           ADD 1 TO J.
           MOVE "m" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
       OTUZ.
           MOVE "O" TO YAZ(J) .           ADD 1 TO J.
           MOVE "t" TO YAZ(J) .           ADD 1 TO J.
           MOVE "u" TO YAZ(J) .           ADD 1 TO J.
           MOVE "z" TO YAZ(J) .           ADD 1 TO J.

       KIRK.
           MOVE "K" TO YAZ(J) .           ADD 1 TO J.
           MOVE "ç" TO YAZ(J) .           ADD 1 TO J.
           MOVE "r" TO YAZ(J) .           ADD 1 TO J.
           MOVE "k" TO YAZ(J) .           ADD 1 TO J.
           
       ELLI.
           MOVE "E" TO YAZ(J) .           ADD 1 TO J.
           MOVE "l" TO YAZ(J) .           ADD 1 TO J.
           MOVE "l" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
       ALTMIS.
           MOVE "A" TO YAZ(J) .           ADD 1 TO J.
           MOVE "l" TO YAZ(J) .           ADD 1 TO J.
           MOVE "t" TO YAZ(J) .           ADD 1 TO J.
           MOVE "m" TO YAZ(J) .           ADD 1 TO J.
           MOVE "ç" TO YAZ(J) .           ADD 1 TO J.
           MOVE "ü" TO YAZ(J) .           ADD 1 TO J.
       YETMIS.
           MOVE "Y" TO YAZ(J) .           ADD 1 TO J.
           MOVE "e" TO YAZ(J) .           ADD 1 TO J.
           MOVE "t" TO YAZ(J) .           ADD 1 TO J.
           MOVE "m" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "ü" TO YAZ(J) .           ADD 1 TO J.
       SEKSEN.
           MOVE "S" TO YAZ(J) .           ADD 1 TO J.
           MOVE "e" TO YAZ(J) .           ADD 1 TO J.
           MOVE "k" TO YAZ(J) .           ADD 1 TO J.
           MOVE "s" TO YAZ(J) .           ADD 1 TO J.
           MOVE "e" TO YAZ(J) .           ADD 1 TO J.
           MOVE "n" TO YAZ(J) .           ADD 1 TO J.
       DOKSAN.
           MOVE "D" TO YAZ(J) .           ADD 1 TO J.
           MOVE "o" TO YAZ(J) .           ADD 1 TO J.
           MOVE "k" TO YAZ(J) .           ADD 1 TO J.
           MOVE "s" TO YAZ(J) .           ADD 1 TO J.
           MOVE "a" TO YAZ(J) .           ADD 1 TO J.
           MOVE "n" TO YAZ(J) .           ADD 1 TO J.
       YUZ.
           MOVE "Y" TO YAZ(J) .           ADD 1 TO J.
           MOVE "Å" TO YAZ(J) .           ADD 1 TO J.
           MOVE "z" TO YAZ(J) .           ADD 1 TO J.

       BIN.
           MOVE "B" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "n" TO YAZ(J) .           ADD 1 TO J.
       MILYON.
           MOVE "M" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "l" TO YAZ(J) .           ADD 1 TO J.
           MOVE "y" TO YAZ(J) .           ADD 1 TO J.
           MOVE "o" TO YAZ(J) .           ADD 1 TO J.
           MOVE "n" TO YAZ(J) .           ADD 1 TO J.
       MILYAR.
           MOVE "M" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "l" TO YAZ(J) .           ADD 1 TO J.
           MOVE "y" TO YAZ(J) .           ADD 1 TO J.
           MOVE "a" TO YAZ(J) .           ADD 1 TO J.
           MOVE "r" TO YAZ(J) .           ADD 1 TO J.
       TRILYON.
           MOVE "T" TO YAZ(J) .           ADD 1 TO J.
           MOVE "r" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "l" TO YAZ(J) .           ADD 1 TO J.
           MOVE "y" TO YAZ(J) .           ADD 1 TO J.
           MOVE "o" TO YAZ(J) .           ADD 1 TO J.
           MOVE "n" TO YAZ(J) .           ADD 1 TO J.
       KANTRILYON.
           MOVE "K" TO YAZ(J) .           ADD 1 TO J.
           MOVE "a" TO YAZ(J) .           ADD 1 TO J.
           MOVE "n" TO YAZ(J) .           ADD 1 TO J.
           MOVE "t" TO YAZ(J) .           ADD 1 TO J.
           MOVE "r" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "l" TO YAZ(J) .           ADD 1 TO J.
           MOVE "y" TO YAZ(J) .           ADD 1 TO J.
           MOVE "o" TO YAZ(J) .           ADD 1 TO J.
           MOVE "n" TO YAZ(J) .           ADD 1 TO J.
       YAZIM-SON2.
       BITIR.
           MOVE "'" TO YAZ(J) .           ADD 1 TO J.
           MOVE "d" TO YAZ(J) .           ADD 1 TO J.
           MOVE "i" TO YAZ(J) .           ADD 1 TO J.
           MOVE "r" to YAZ(J).           ADD 1 TO J.
           MOVE "." to YAZ(J).           ADD 1 TO J.
      *    MOVE YAZI TO YAZI2.
      *    DISPLAY YAZI2 LINE 23 POSITION 2. 
      *TAHAKKUK.
      *    MOVE "T" to YAZ(J).           ADD 1 TO J.
      *    MOVE "L" TO YAZ (J).          ADD 1 TO J.
      *    MOVE "." TO YAZ(J).           ADD 1 TO J.

       DAMGA-RESMI.
      *     COMPUTE SAYI3(K)  = BIRIMF(K) * 6 / 1000 / 1000.
      *     COMPUTE SAYI3(K)  = SAYI3(K) * 1000.
      *     COMPUTE B-TUTAR(K) = BIRIMF(K) - SAYI3(K).
      *     MOVE SAYIYAT(K) KKDVSIZ
      *     MOVE SAYI3(K) TO DEG3(K) KSAYI3
      *     MOVE 3 TO L.
      *     DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 22 LOW
      *     DISPLAY DEG3(K) LINE K1 POSITION 24 LOW.
       DOSYA-KONTROL.
           IF HA = "9("   DISPLAY SPACES LINE 25 ERASE EOS
             "FATU2005.DAT òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI" 
                LINE 22 POSITION 15 REVERSE BLINK
             "KOMUT SATIRINA BAKIM GEL2003.DAT' yaz <ENTER>'a Dokun"
                LINE 23 POSITION 12 REVERSE
             "veya Genel Bakçm iáin C:\FMUHASE>BAKIM1 yaz ENTER a Dokun"
                LINE 24 POSITION 10 REVERSE
            "Äçkmak iáin <ENTER> veya <Ctrl>+<Break> tuülarçnç kullançn"
                LINE 25 POSITION 15 REVERSE BLINK
             ACCEPT CEV LINE 25 POSITION 78      CLOSE FIS    GO SON.
       DOSYA-KONTROL-A.
            IF HA = "9("      DISPLAY SPACES LINE 25 ERASE EOS
             "AMIR.DAT òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI" 
               LINE 25 POSITION 15 REVERSE BLINK
             "KOMUT SATIRINA Äçkçp 'BAKIM AMIR.DAT' yaz <ENTER>'a Dokun"
               LINE 24 POSITION 12 REVERSE
            "veya Genel Bakçm iáin C:\FMUHASE>BAKIM1 yaz ENTER a Dokun "
              LINE 25 POSITION 12 REVERSE
              ACCEPT CEV LINE 25 POSITION 78    CLOSE AMIR  GO SON.
       KOPYA.
           IF L = 1  MOVE BIRIMF(K)  TO BIRIMF(K3)   ADD 1 TO K.
           IF L = 2  MOVE B-TUTAR(K) TO B-TUTAR(K3)  ADD 1 TO K.
           IF L = 3  MOVE SAYI3(K)   TO SAYI3(K3)    ADD 1 TO K.

       SAYFA.
           DISPLAY " " LINE BAS-SATIR1 ERASE EOS
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR
           MOVE 0 TO SAYAC KK1 TB-TUTAR ZBT-TUTAR T-KDV TS-TUTAR
           IF YO = 15 OR 67 AND YAPRAK1 > 0    SUBTRACT 1 FROM YAPRAK1.
           IF YO = 23 OR 68  ADD 1 TO YAPRAK1.
           MOVE 0 TO YO      MOVE T-YIL TO YIL-B Z-YIL HZ-YIL AZ-YIL.
           MOVE YAPRAK1 TO Z-YAPRAK YAPRAK
           PERFORM AC-X THRU AC2
           IF TK = 0 PERFORM ZEMIN  GO SAYFA2.
           MOVE F-IND-YUZDE TO IND-YUZDE
           OPEN INPUT SICIL    INITIALIZE S-AD S-SOY S-AD1
           READ SICIL RECORD KEY S-SIRA-NO
           CLOSE SICIL.
           MOVE S-AD TO S-AD1.
           MOVE VER-DAI TO VER-DAI1

           MOVE 0 TO CARI-TAKSIT CARI-INDIRIM
           MOVE S-SIRA-NO TO Y-CARI-NO   MOVE FF-CINS TO CA-CINS
           COMPUTE I-SAYAC2 = YAPRAK1 + 10000
           MOVE I-SAYAC2 TO I-SAYAC

           OPEN INPUT CARI
           READ CARI RECORD KEY CARI-NO
           CLOSE CARI.

           MOVE CARI-INDIRIM TO IND-TUTAR Z-IND-TUTAR
           MOVE CARI-TAKSIT  TO ODEME-TUTAR Z-ODEME-TUTAR
      *    DISPLAY IND-TUTAR LINE 23 REVERSE
      *    DISPLAY CARI-KOD  LINE 24 REVERSE
      *    ACCEPT KDV-DAH3 LINE 25 UPDATE REVERSE
      *    IF (KDV-DAH3 = "E" OR "e" OR " ") AND IND-TUTAR NOT = 0
      *       COMPUTE TB-TUTAR = TB-TUTAR - IND-TUTAR
      *       COMPUTE T-KDV = TB-TUTAR / (100 + KDV1) * KDV1
      *       MOVE TB-TUTAR TO TS-TUTAR.*
      *    IF (KDV-DAH3 = "H" OR "h") AND IND-TUTAR NOT = 0
      *       COMPUTE TB-TUTAR = TB-TUTAR - IND-TUTAR
      *       COMPUTE T-KDV = TB-TUTAR / 100 * KDV1
      *       COMPUTE TS-TUTAR = TB-TUTAR + T-KDV.
           perform TABLO-TOPLAM
      *    perform IND-HESAP    perform IND-HESAP2.
      *    ACCEPT KK1 LINE 9 UPDATE REVERSE.
           MOVE 2 TO SAF2.   MOVE IND-YUZDE TO Z-INDIRIM
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR
           DISPLAY Z-YAPRAK LINE 1 POSITION 9 LOW CONTROL CONTROL-VALUE
              YIL-B LINE 1 POSITION 77 REVERSE CONTROL CONTROL-VALUE
              Z-GUN LINE 1 POSITION 38 LOW CONTROL CONTROL-VALUE
               Z-AY LINE 1 POSITION 41 LOW CONTROL CONTROL-VALUE
      *       AZ-MASA LINE 1 POSITION 21 LOW CONTROL CONTROL-VALUE
      *       HZ-KISI LINE 1 POSITION 33 LOW CONTROL CONTROL-VALUE
      *     HZ-GARSON LINE 2 POSITION 26 LOW CONTROL CONTROL-VALUE
            S-SIRA-NO LINE 2 POSITION 9  REVERSE CONTROL CONTROL-VALUE
                 S-AD LINE 2 POSITION 31 REVERSE CONTROL CONTROL-VALUE
      *         S-SOY LINE 2 POSITION 58 REVERSE CONTROL CONTROL-VALUE
               ADRES1 LINE 3 POSITION 9  LOW CONTROL CONTROL-VALUE
              VER-DAI LINE 4 POSITION 9  LOW CONTROL CONTROL-VALUE
      *     Z-INDIRIM LINE 3 POSITION 75 LOW CONTROL CONTROL-VALUE 
      *     Z-IND-YUZDE LINE 5 POSITION 37 LOW CONTROL CONTROL-VALUE
            Z-IND-TUTAR LINE 5 POSITION 37 LOW CONTROL CONTROL-VALUE
            Z-ODEME-TUTAR LINE 5 POSITION 66 LOW CONTROL CONTROL-VALUE
             KDV-DAH3 LINE 1 POSITION 27 REVERSE CONTROL CONTROL-VALUE.
       SAYFA2.

       AC-X.
           MOVE 0 TO KK TK.
           OPEN INPUT FIS.        MOVE FF-CINS TO F-CINS
           START FIS KEY NOT LESS THAN FIS-KEY INVALID KEY  GO AC2.
       ACC.
      *    IF KK > SATIR-SAY-1   GO AC2.
           READ FIS NEXT AT END  GO AC2.
           IF YAPRAK = YAPRAK1  AND  F-CINS = F-CINS2
               NEXT SENTENCE   ELSE      GO AC2.
           ADD 1 TO TK
           MOVE F-IND-YUZDE TO IND-YUZDE Z-IND-YUZDE.
           MOVE YAPRAK    TO Z-YAPRAK
           MOVE GUN-B     TO Z-GUN AZ-GUN HZ-GUN T-GUN
           MOVE AY-B      TO AZ-AY HZ-AY  Z-AY   T-AY
           MOVE S-SIRA-NO TO Z-YEV-NO
           MOVE MASA-NO   TO Z-MASA-NO AZ-MASA HZ-MASA
           MOVE KISI      TO HZ-KISI   MOVE CARI-KOD TO S-SIRA-NO
           PERFORM GORUNTU.
           IF KK < SATIR-SAY1     PERFORM GORUNTUZ.
           GO ACC.
       AC2.
           CLOSE FIS.

       SIL. 
           COMPUTE K1 = KK + BAS-SATIR + 1.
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
             "GEL2005.DAT òSòMLò DATA DOSYASI BOZUK, BAKIM YAPILMALI" 
              LINE 22 POSITION 15 REVERSE BLINK
            "KOMUT SATIRINA BAKIM GEL2003.DAT' yaz <ENTER>'a Dokun"
              LINE 25 POSITION 12 REVERSE
             ACCEPT CEV LINE 24 POSITION 75     GO SON.
           IF HA = "23" DISPLAY " KAYIT BULUNAMADI" 
                 LINE 25 POSITION 10 REVERSE.
           DISPLAY "ENTER' A DOKUNUN" LINE 25 POSITION 55 REVERSE.
           ACCEPT CEV LINE 25 POSITION 75.
       HHHH.
           GO ZEMIN.

       RAPOR.
           OPEN INPUT FIS.
           MOVE 0 TO YAPRAK  GUN-B AY-B GELEN CIKAN T-MIKTAR
           MOVE HESAPNO(K) TO HESAP-KOD HESAP-NO
      *    MOVE CAL-YIL TO YIL-B YIL-A.
           START FIS KEY NOT LESS THAN TARIH-F INVALID KEY
              DISPLAY SPACES LINE 25 ERASE EOS
            "MAKBUZ KAYDI BULUNAMADI." LINE 25 POSITION 25 BLINK REVERSE
              CLOSE FIS    ACCEPT CEV    GO R-BITTI.
       R-OKU.
           READ FIS NEXT AT END   GO R-BITTI.
           IF HESAP-NO NOT = HESAP-KOD  GO R-BITTI.
           COMPUTE GELEN = KKDVLI1 * MMIKTAR.
           ADD GELEN TO T-TUTAR.      ADD KKDVSIZ TO CIKAN.
           ADD MMIKTAR TO T-MIKTAR.
           GO R-OKU.
       R-BITTI.
           MOVE CIKAN TO Z-CIKAN.
           MOVE T-MIKTAR TO ZZ-KDV-MIKTAR.
      *    COMPUTE T-TUTAR = GELEN * T-MIKTAR.
           MOVE T-TUTAR  TO Z-GELEN.
           DISPLAY SPACES LINE 25 ERASE EOS
           DISPLAY Z-GELEN LINE 24 POSITION 51 LOW.
      *    DISPLAY Z-CIKAN LINE 25 POSITION 65 LOW.
           MOVE COLOR-NAME(6) TO BACKGROUND-COLOR.
           DISPLAY ZZ-KDV-MIKTAR  LINE 24 POSITION 16 REVERSE
                   CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           CLOSE FIS.
           GO Z1.

       STOK-RAPOR.
           OPEN INPUT FIS.    MOVE BASLA-YIL TO YIL-B
           INITIALIZE TARIH-F HESAP-KOD YAPRAK GUN-B AY-B HESAP-SIRA
           START FIS KEY NOT LESS THAN HESAP-SIRA INVALID KEY
             DISPLAY SPACES LINE 25 ERASE EOS
             "  Fòû KAYDI BULUNAMADI. " LINE 22 POSITION 25 BLINK
               REVERSE    CLOSE FIS    ACCEPT CEV    GO SBITTI.
       SE1.
      *    IF HESAP-KOD NOT = SPACES      MOVE 0 TO TT-BAKIYE
      *    MOVE HESAP-KOD TO HESAP-NO3    ELSE      GO E-P6.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY CAL-YIL LINE 1 POSITION 77 REVERSE
           MOVE COLOR-NAME(3) TO FOREGROUND-COLOR.
           DISPLAY
            "  Tarih   ≥  Cari Ad                 ≥Fat.No≥ Miktar ≥ Tuta
      -"r   " LINE 3 POSITION 19 reverse
           MOVE 4 TO SAT.   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
       SE-P6.
           READ FIS NEXT AT END   ADD 1 TO M   GO SBITTI.
      *    accept TARIH-B  LINE 24 UPDATE REVERSE NO BEEP.
           IF BASLA-YIL > YIL-B  GO SE-P6.
      *    DISPLAY HESAP-NO3 LINE 11 REVERSE
      *    ACCEPT HESAP-KOD LINE 12 UPDATE REVERSE NO BEEP.
           IF HESAPNO(K) NOT = HESAP-KOD     GO SE-P6.
       SE-DIZI.
      *    IF HESAP-KOD NOT = HESAP-NO3 PERFORM E7 MOVE HESAP-KOD TO HESAP-NO
      *       PERFORM HESAP THRU HESAP1 PERFORM E1
      *       MOVE 0 TO TT-ALACAK T-ALACAK TT-BAKIYE TT-BORC.
      *    MOVE HESAP-KOD TO HESAP-NO.    PERFORM K-HESAP THRU K-HESAP1.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       SE-SATIR.
           MOVE YAPRAK TO Z-YAPRAK1    MOVE YIL-B TO Z-YIL3
           MOVE GUN-B  TO Z-GUN1       MOVE AY-B  TO Z-AY1
           MOVE KKDVLI1   TO Z-KKDVLI1 MOVE  S-SIRA-NO1 TO S-SIRA-NO

           OPEN INPUT SICIL       INITIALIZE S-AD S-SOY
           READ SICIL RECORD KEY S-SIRA-NO
           CLOSE SICIL

           MOVE S-AD TO E-ISLEM.
      *    MOVE S-SOY TO E-ACIKLA
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.
           MOVE MMIKTAR TO Z-MIKTAR2

           DISPLAY E-SATIR LINE SAT POSITION 19 CONTROL
                   CONTROL-VALUE REVERSE
           ADD 1 TO SAT.
           IF SAT > 23   PERFORM E7   GO SE-P6      ELSE    GO SE-P6.
       SE7.
           DISPLAY SPACE LINE 25 ERASE EOS
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.     MOVE 3 TO SAT.
           DISPLAY   " <ENTER> DîkÅme Devam "
                 LINE 25 POSITION 57 REVERSE CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 80 PROMPT NO BEEP
                  ON EXCEPTION SW  CLOSE FIS HES-NO  GO SBITTI.
       SE8.
           GO SE1.

       SBITTI.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           CLOSE FIS.
       SBIT.
      *    MOVE TTT-BAKIYE  TO ZTTT-BAKIYE  MOVE TTT-BORC TO ZTTT-BORC.
      *    MOVE TTT-ALACAK  TO ZZ-ALACAK.
      *    IF TTT-BAKIYE > 0  MOVE "B" TO BAKIYE-TUR ELSE MOVE "A" TO BAKIYE-TUR.
      *    DISPLAY ZTTT-BORC LINE 25 POSITION 30 REVERSE CONTROL
      *        CONTROL-VALUE
      *     ZTTT-BAKIYE LINE 25 POSITION 63 REVERSE CONTROL CONTROL-VALUE
      *      ZZ-ALACAK LINE 25 POSITION 50 REVERSE CONTROL CONTROL-VALUE
      *     BAKIYE-TUR LINE 25 POSITION 79 REVERSE CONTROL CONTROL-VALUE 
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS 
            " BiTTi      Enter' Basçnçz.                               "
               LINE 25 POSITION 19 CONTROL CONTROL-VALUE REVERSE
           ACCEPT CEV LINE 25 POSITION 79.
           PERFORM SAG-TARAF.
           GO Z1.

       MUS-RAPOR.
           OPEN INPUT FIS.    MOVE BASLA-YIL TO YIL-B
           INITIALIZE TARIH-F HESAP-KOD YAPRAK GUN-B AY-B.
           MOVE S-SIRA-NO TO CARI-KOD
           START FIS KEY NOT LESS THAN CARI-KOD INVALID KEY
                 DISPLAY SPACES LINE 25 ERASE EOS
            "  Fòû KAYDI BULUNAMADI. " LINE 22 POSITION 25 BLINK REVERSE
                 CLOSE FIS    ACCEPT CEV    GO BITTI.
       E1.
      *    IF HESAP-KOD NOT = SPACES      MOVE 0 TO TT-BAKIYE
      *    MOVE HESAP-KOD TO HESAP-NO3    ELSE      GO E-P6.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           DISPLAY CAL-YIL LINE 1 POSITION 77 REVERSE
           MOVE COLOR-NAME(3) TO FOREGROUND-COLOR.
           DISPLAY
           "  Tarih   ≥  örÅn        ≥òülemiYapan≥FatNo≥ Miktar ≥  Tutar
      -" "  LINE 3 POSITION 19 reverse
           MOVE 4 TO SAT.   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
       E-P6.
           READ FIS NEXT AT END   ADD 1 TO M   GO BITTI.
      *    accept TARIH-B  LINE 24 UPDATE REVERSE NO BEEP.
           IF BASLA-YIL > YIL-B   GO E-P6.
      *    DISPLAY HESAP-NO3 LINE 11 REVERSE
      *    ACCEPT HESAP-KOD LINE 12 UPDATE REVERSE NO BEEP.
           IF CARI-KOD NOT = S-SIRA-NO     GO BITTI.
      *    MOVE GUN-B TO GUN-A   MOVE AY-B TO AY-A.
      *    MOVE YIL-B TO YIL-A.
      *    IF TARIH-A > TARIH2 GO E-P6.
       E-DIZI.
      *    IF HESAP-KOD NOT = HESAP-NO3     PERFORM E7
      *     MOVE HESAP-KOD TO HESAP-NO PERFORM HESAP THRU HESAP1 PERFORM E1
      *     MOVE 0 TO TT-ALACAK T-ALACAK TT-BAKIYE TT-BORC.
           MOVE HESAP-KOD TO HESAP-NO.    PERFORM K-HESAP THRU K-HESAP1.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
       E-SATIR.
           MOVE YAPRAK TO Z-YAPRAK1   MOVE YIL-B TO Z-YIL3
           MOVE GUN-B  TO Z-GUN1      MOVE AY-B  TO Z-AY1
      *    MOVE MMIKTAR TO Z-ALACAK   ADD  MMIKTAR   TO T-ALACAK
      *    ADD  KKDVLI1 TO T-BORC  COMPUTE KKDVLI1  = KKDVLI1 / 1000000
           MOVE KKDVLI1 TO Z-KKDVLI1.   MOVE GARSON-KOD TO G-SIRA-NO
           MOVE G-AD TO E-ACIKLA.       MOVE HESAP-ADI TO E-ISLEM.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.
           DISPLAY E-SATIR LINE SAT POSITION 19 CONTROL
                   CONTROL-VALUE REVERSE
           ADD 1 TO SAT.
           IF SAT > 23   PERFORM E7   GO E-P6      ELSE    GO E-P6.
       E7.
           DISPLAY SPACE LINE 25 ERASE EOS
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.     MOVE 3 TO SAT.
           DISPLAY   " <ENTER> DîkÅme Devam "
                 LINE 25 POSITION 57 REVERSE CONTROL CONTROL-VALUE.
           ACCEPT CEV LINE 25 POSITION 80 PROMPT NO BEEP
                  ON EXCEPTION SW  CLOSE FIS HES-NO  GO BITTI.
       E8.
           GO E1.
       BITTI.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    MOVE TT-BAKIYE TO ZM-BAKIYE  MOVE TT-BORC TO ZM-BORC
      *    MOVE TT-ALACAK TO ZZ-ALACAK.
      *    IF TT-BAKIYE > 0 MOVE "B" TO BAKIYE-TUR ELSE MOVE "A" TO BAKIYE-TUR.
      *    DISPLAY ZM-BORC LINE 24 POSITION 34 REVERSE CONTROL 
      *       CONTROL-VALUE
      *      ZM-BAKIYE LINE 24 POSITION 63 REVERSE CONTROL CONTROL-VALUE 
      *      ZZ-ALACAK LINE 24 POSITION 50 REVERSE CONTROL CONTROL-VALUE 
      *     BAKIYE-TUR LINE 24 POSITION 79 REVERSE CONTROL CONTROL-VALUE.
           CLOSE FIS.
       BIT.
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME(3) TO BACKGROUND-COLOR.
           DISPLAY " " LINE 25 ERASE EOS 
            " BiTTi      Enter' Basçnçz.                               "
               LINE 25 POSITION 19 CONTROL CONTROL-VALUE REVERSE
           ACCEPT CEV LINE 25 POSITION 79.
           PERFORM SAG-TARAF.

       KDV-EKLE.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
             NO BEEP CONTROL CONTROL-VALUE ON EXCEPTION YO   GO Z1.
           IF B-TUTAR(K) = 0  NEXT SENTENCE  ELSE  GO Z1.
           COMPUTE JJ2 = K - 1  MOVE 1 TO J1    MOVE 0 TO KDV-MATRAH.
           PERFORM ALT-TOPLAM2 JJ2 TIMES.
           COMPUTE KDV-TUTAR = KDV-MATRAH * KDV1 / 100.
           MOVE 1 TO BIRIMF(K) Z-KDVLI(K).
           MOVE KDV-TUTAR TO B-TUTAR(K) Z-KDVSIZ(K)
           MOVE "KDV     " TO HESAPNO(K) HESAP-KOD HESAP-NO.
           DISPLAY HESAPNO(K)  LINE K1 POSITION 1 LOW
           GO Z1.
       ALT-TOPLAM2.
           COMPUTE SAYI3(J1) ROUNDED = BIRIMF(J1) * B-TUTAR(J1).
           ADD SAYI3(J1) TO KDV-MATRAH.    ADD 1 TO J1.
       KDV-UST.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
           IF B-TUTAR(K) NOT = 0   NEXT  SENTENCE   ELSE   GO Z1.
           COMPUTE B-TUTAR(K) ROUNDED = B-TUTAR(K) * KDV1 / 100 +
                 B-TUTAR(K).
           MOVE B-TUTAR(K) TO Z-KDVSIZ(K)
      *    DISPLAY Z-KDVSIZ(K) LINE K1 POSITION 69  LOW
           GO Z1.
       KDV-CIK.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
           IF B-TUTAR(K) NOT = 0   NEXT  SENTENCE   ELSE   GO Z1.
           COMPUTE B-TUTAR(K) =  B-TUTAR(K) - ( B-TUTAR(K) * KDV1 /
               (100 + KDV1) ).
           MOVE B-TUTAR(K) TO Z-KDVSIZ(K)
           GO Z1.
       ALT-TOPLAM4.
           COMPUTE SAYI3(J1) ROUNDED = BIRIMF(J1) * B-TUTAR(J1).
           ADD SAYI3(J1) TO KDV-MATRAH.
           ADD 1 TO J1.
       KDV-CIKAR.
           ACCEPT KDV1 LINE K1 POSITION 21 REVERSE UPDATE
           IF B-TUTAR(K) = 0   NEXT SENTENCE   ELSE   GO Z1.
           COMPUTE JJ2 = K - 1  MOVE 1 TO J1   MOVE 0 TO KDV-MATRAH.
           PERFORM ALT-TOPLAM3 JJ2 TIMES.
           COMPUTE KDV-TUTAR = KDV-MATRAH / (100 + KDV1) * KDV1.
           MOVE 1 TO BIRIMF(K) Z-KDVLI(K) BIRIMF(K).
           MOVE KDV-TUTAR   TO B-TUTAR(K) Z-KDVSIZ(K)
           MOVE "KDV     "  TO HESAPNO(K) HESAP-KOD HESAP-NO.
           MOVE 0 TO YO.
           GO Z1.
       ALT-TOPLAM3.
           COMPUTE SAYI3(J1)  ROUNDED = BIRIMF(J1) * B-TUTAR(J1).
           ADD SAYI3(J1) TO KDV-MATRAH.
           COMPUTE B-TUTAR(J1) = B-TUTAR(J1) / (100 + KDV1) * 100.
           MOVE B-TUTAR(J1) TO Z-KDVSIZ(J1)
           COMPUTE K1 = J1 + BAS-SATIR.         ADD 1 TO J1.
       INDIR.
           DISPLAY
            "òndirim : __ " LINE 3 POSITION 65 low CONTROL CONTROL-VALUE
           ACCEPT IND-YUZDE LINE 3 POSITION 75 REVERSE UPDATE NO BEEP
                  CONTROL CONTROL-VALUE ON EXCEPTION YO  GO Z1.
           PERFORM IND-HESAP THRU IND-HESAP2.
           MOVE IND-TUTAR TO Z-IND-TUTAR.
           DISPLAY Z-IND-TUTAR LINE 5 POSITION 37 LOW CONTROL
                  CONTROL-VALUE.
           GO Z1.
      *    MOVE STUTAR(K) TO ZS-TUTAR   DISPLAY ZK-KDVLI(K) LINE K1 POSITION 40 LOW.
       IND-HESAP.
           IF IND-YUZDE NOT = 0
            COMPUTE IND-TUTAR ROUNDED = TB-TUTAR / 100 * IND-YUZDE.

           IF (KDV-DAH3 = "E" OR "e")
              COMPUTE TB-TUTAR3 = TB-TUTAR - IND-TUTAR
              COMPUTE T-KDV = TB-TUTAR3 / ( 100 + KDV1 ) * KDV1
              MOVE TB-TUTAR3 TO TS-TUTAR.
           IF (KDV-DAH3 = "H" OR "h" OR " ")
              COMPUTE TB-TUTAR3 = TB-TUTAR - IND-TUTAR
              COMPUTE T-KDV = TB-TUTAR3 / 100 * KDV1
              COMPUTE TS-TUTAR = TB-TUTAR3 + T-KDV.
        IND-HESAP2.
           MOVE TB-TUTAR3 TO ZBT-TUTAR  MOVE T-KDV TO ZZ-KDV-MIKTAR
           MOVE TS-TUTAR TO ZTS-TUTAR
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY
             "Genel:" LINE 24 POSITION 56 low CONTROL CONTROL-VALUE
                  "KDV:" LINE 24 POSITION 5 low CONTROL CONTROL-VALUE
               "Toplam:" LINE 24 POSITION 31 low CONTROL CONTROL-VALUE
           MOVE COLOR-NAME(4) TO FOREGROUND-COLOR
           DISPLAY ZTS-TUTAR LINE 24 POSITION 62 REVERSE
               CONTROL CONTROL-VALUE
            ZZ-KDV-MIKTAR LINE 24 POSITION 10 REVERSE
               CONTROL CONTROL-VALUE
            ZBT-TUTAR LINE 24 POSITION 38 REVERSE CONTROL CONTROL-VALUE.

       TOP-ESIT.
           IF YO = 27 OR 52 OR 17 OR 3  MOVE 0 TO YO  GO Z1.
           IF YO = 53 OR 22 OR 4  MOVE 0 TO YO  GO SONLAMA.
           DISPLAY " Toplamç Belirt : " LINE 23 POSITION 22 REVERSE.
           ACCEPT TOP-ESIT LINE 23 POSITION 40 REVERSE UPDATE NO BEEP
                  CONTROL CONTROL-VALUE ON EXCEPTION YO  GO Z1.
           COMPUTE IND-TUTAR = TB-TUTAR - TOP-ESIT.
           MOVE IND-TUTAR TO Z-IND-TUTAR.
           DISPLAY Z-IND-TUTAR LINE 5 POSITION 37 LOW CONTROL
                  CONTROL-VALUE.
           PERFORM IND-HESAP THRU IND-HESAP2.
           DISPLAY "                                   "
               LINE 23 POSITION 39.
           GO Z1.
       BAK.
           DISPLAY HESAPNO(K) LINE K1 POSITION 1  LOW
                  HESAPNOA(K) LINE K1 POSITION 10 LOW
                  Z-MIKTAR(K) LINE K1 POSITION 16 LOW
                   Z-KDVLI(K) LINE K1 POSITION 25 LOW.
       BASLIKZ.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR
           DISPLAY
           " örÅnKod≥ö.ADI≥Miktar   ≥   Fiyatç    ≥      Tutar    ≥ Aáçk
      -"lama         ≥òptal " LINE 6 POSITION 1 REVERSE CONTROL
             CONTROL-VALUE.
       ALT-YAZ.
           MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
           DISPLAY
              "Genel:" LINE 24 POSITION 56 low CONTROL CONTROL-VALUE
                "KDV:" LINE 24 POSITION 5  low CONTROL CONTROL-VALUE
             "Toplam:" LINE 24 POSITION 31 low CONTROL CONTROL-VALUE.
       DEMO.
           DISPLAY "   DEMO PROGRAM         Bilgi Yazçlçm. "
               LINE 4 POSITION 25 REVERSE BLINK
              ACCEPT CEV LINE 15 POSITION 60 UPDATE REVERSE BLINK.
           IF YAPRAK1 > 3  GO YAPRAK1.
       CILT1.
           MOVE 0 TO YO. DISPLAY " " LINE 25 ERASE EOS
      *    ACCEPT CILT1 LINE 1 POSITION 15 UPDATE REVERSE NO BEEP ON EXCEPTION YO
      *    MOVE CILT1 TO Z-CILT DISPLAY Z-CILT LINE 1 POSITION 15 LOW GO CILT.
           IF YO = 27 OR 14   GO SON.
       SOY1.
           IF YAPRAK1 > 2  AND  DEMO = 1   PERFORM DEMO.
           IF YO = 27 OR 52 OR 17 OR 3  GO S-KOD1.
           IF YO = 1  OR 21  GO TABLO-TOPLAM.
           IF YO = 6  MOVE 6 TO SWW  GO S-KAYI.
           IF YO = 26  GO YAPRAK1.
           IF YO = 53 OR 22 OR 4  GO ADRESS1.
       SOY2.
           DISPLAY "          Soyad  Yazçnçz .....   "
                    LINE 25 POSITION 21 REVERSE
           ACCEPT S-SOY  LINE 2 POSITION 58 UPDATE NO BEEP REVERSE
               CONTROL CONTROL-VALUE ON EXCEPTION YO    GO SOY1.
           GO ADRESS1.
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
       SON.
           EXIT PROGRAM.  