       FD DEVIR-AYN LABEL RECORD STANDARD DATA RECORD DEVIR-AYN-KAYIT.
       1  DEVIR-AYN-KAYIT.
         2 DEVIR-AYN-NO.
           3 D-CILT          PIC 999.
           3 D-YAPRAK        PIC 9999.
           3 D-CINS          PIC 9.
           3 D-SAYAC         PIC 99.
         2 D-TARIH-B.
           3 D-MALZ-KOD1.
             4 D-MALZ-KOD    PIC X(10).                                  MAL-KOD
             4 D-ALT-HESAP   PIC 9(7).                                   MAL-KOD
           3 D-AY-B          PIC 99.
           3 D-GUN-B         PIC 99.
         2 D-DEM-NO2.
           3 D-DEM-NO          PIC X(20).
         2 D-GEL-ACIKLA      PIC X(70).
         2 D-YER             PIC X(6).
         2 D-AMBAR-C         PIC XX.
         2 D-DEMIR-C         PIC XX.
         2 D-FARK            PIC S9(14)V99.
         2 D-EVRAK-TARIH.
           3 D-GUN           PIC 99.
           3 D-AY            PIC 99.
           3 D-YIL           PIC 9999.
         2 D-BIRIM-FIYAT      PIC 9(12).
         2 DE-CILT          PIC 999.
         2 DE-YAPRAK        PIC 9999.
         2 DE-YIL           PIC 9999.
         2 YEDEK5              PIC X(60).