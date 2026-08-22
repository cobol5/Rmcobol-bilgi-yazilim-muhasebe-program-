       FD FIS LABEL RECORD STANDARD DATA RECORD FIS-KAY.
       1  FIS-KAY.
          2 FIS-KEY.
            3 F-CINS     PIC 9.
            3 YAPRAK     PIC 999999.
            3 SAYAC      PIC 999.
          2 TARIH-F.
            3 HESAP-KOD.
              5 HESAP-ALT2.
                6 HESAP-ALT1.
                  7 HESAP-ALT.
                      9 HESAP-ANA-YAN.
                        10 HESAP-KOD-ANA    PIC X(4).
                        10 HESAP-KOD-YAN    PIC X(3).
                    8 HESAP-KOD-ALT      PIC X(4).
                  7 HESAP-KOD-ALT1    PIC X(3).
                6 HESAP-KOD-ALT2    PIC X(4).
            3 TARIH-B.
              4 YIL-B           PIC 9999.
              4 AY-B            PIC 99.
              4 GUN-B           PIC 99.
          2 HESAP-SIRA.
              4 AY-F            PIC 99.
              4 GUN-F           PIC 99.
              4 H-YAPRAK        PIC 99.
            3 H-CINS            PIC 9.
            3 HESAP-KOD-H.
              4 HES-KOD-ANA   PIC X(4).             
              4 HES-KOD-YAN   PIC X(3).             
              4 HES-KOD-ALT   PIC X(4).             
              4 HES-KOD-ALT1  PIC X(3).             
              4 HES-KOD-ALT2  PIC X(4).             
              4 YEDEK66       PIC X(4).
           2 KKDVLI1           PIC 9(12)V99.                            BirimFiyat
           2 KKDVSIZ           PIC 9(12)V99.
           2 KKDV-MIKTAR       PIC 9(12)V99.
           2 TUTAR             PIC 9(12)V99.
           2 KKDV-ORAN         PIC 99V99.
           2 KDV-DAHI          PIC X.
           2 INDIRIM-TUT       PIC 9(11)V99.
           2 YEDEK2A           PIC X(19).
           2 GARSON-KOD        PIC X(10).
           2 GUN-1             PIC 9(3).
           2 YEDEK4A           PIC X(28).
           2 CARI-KOD          PIC X(13).
           2 MMIKTAR           PIC 9999999999V999.
           2 MYEDEK            PIC X(13).
           2 IPTAL             PIC X.
           2 FAT-NOO.
             3 FAT-NO            PIC 999999.
             3 F-SAYAC           PIC 99.
           2 MAS-NOO.
             3 M-AY              PIC 99.
             3 M-GUN             PIC 99.
             3 SAAT              PIC 99.
             3 DAKIKA            PIC 99.
             3 MASA-NO           PIC 999999.
           2 YEDEK6            PIC X(18).
           2 F-IND-YUZDE     PIC 9(2)V9.
           2 E-SAAT.
             3 SAAT2             PIC 99.
             3 DAKIKA2           PIC 99.
           2 EVRAK-TARIH.
             3 EV-YIL          PIC 9999.
             3 EV-AY           PIC 99.
             3 EV-GUN          PIC 99.
           2 EV-NO             PIC X(11).
           2 F-CIN             PIC 9.
           2 KISI              PIC 999.
           2 ACIKLA            PIC X(20).
           2 YEDEK1A           PIC X(15).