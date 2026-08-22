       FD GIDER LABEL RECORD STANDARD DATA RECORD GIDER-KAY.
       1  GIDER-KAY.
          2 G-TARIH.
             3 G-YIL           PIC 9999.
             3 G-AY            PIC 99.
             3 G-GUN           PIC 99.
          2 GIDER-KEY.
             3 G-YIL-A         PIC 9999.
             3 G-CILT          PIC 999.
             3 G-YAPRAK        PIC 999.
          2 G-TARIH-B.
             3 G-BANKA-KOD     PIC 999.
             3 G-YIL-B         PIC 9999.
             3 G-AY-B          PIC 99.
             3 G-GUN-B         PIC 99.

          2 GID-ACIKLA         PIC X(30).
          2 CEK-NO2            PIC X(10).
          2 CEK-NO3            PIC X(10).
          2 YEDEK-X1           PIC X(10).

          2 EM-GID-RED         PIC 9(3).
          2 AVAN-NO            PIC 9(3).
          2 YEDEK-EM-GID-NO    PIC X(4).
          2 GASAYI1.
            3 GSAYI1    PIC 9(13) OCCURS 13 TIMES.
          2 GBSAYI1.
            3 GSAYI2    PIC 9(13) OCCURS 13 TIMES.
          2 GCSAYI1.
            3 GSAYI3    PIC 9(13) OCCURS 13 TIMES.
          2 GHESAP-NO1.
            3 GSAYI4    PIC 9(6)  OCCURS 13 TIMES.
          2 GDSAYI1.
            3 GSAYI5    PIC 9     OCCURS 13 TIMES.
          2 GID-ALAN.
            3 GSAYI6    PIC X(12) OCCURS 13 TIMES.
          2 GID-YAN-HESAP.
            3 YY-GSAYI4 PIC 9(3)  OCCURS 13 TIMES.
          2 CEK-NO           PIC X(11).
          2 GI-DEKONT-NO     PIC X(11).
      *   2 E-RED-NO         PIC 9(11).
          2 YEDEK12          PIC X(11).
          2 G-FIS.
            3 GEL-CILT       PIC 999.
            3 GEL-YAPRAK     PIC 9(3).
            3 GEL-YAPRAK2    PIC 9(3).