       FD BOYA LABEL RECORD STANDARD DATA RECORD BOYA-KAY.
       1  BOYA-KAY.
          2 BOYA-KEY.
            3 CARI-KOD   PIC 9(12).
            3 BSAYAC      PIC 999.
          2 TARIH-F.
            3 ISLEM-KOD      PIC X(12).
            3 TARIH-B.
              4 YIL-B           PIC 9999.
              4 AY-B            PIC 99.
              4 GUN-B           PIC 99.
          2 HESAP-SIRA.
              4 AY-F            PIC 99.
              4 GUN-F           PIC 99.
              4 H-YAPRAK        PIC 99.
            3 H-CINS            PIC 9.
            3 ISLEM-KOD-H    PIC 9(12).
           2 KKDVLI1           PIC 9(12)V99.                                   
           2 KKDVSIZ           PIC 9(12)V99.                                        
           2 KOKS              PIC 9(12)V99.                                        
           2 KKDV-ORAN         PIC 99V99.
           2 KDV-DAHI          PIC X.
           2 YEDEK2A           PIC X(12).
           2 GARSON-KOD        PIC X(10).
           2 YEDEK4A           PIC X(40).
           2 MMIKTAR           PIC 9999999999V999.
           2 MYEDEK            PIC X(4).
           2 FAT-NOO.
             3 FAT-NO            PIC 999999.
             3 F-SAYAC           PIC 99.

           2 MAS-NOO.
             3 M-AY              PIC 99.
             3 M-GUN             PIC 99.
             3 SAAT              PIC 99.
             3 DAKIKA            PIC 99.
             3 MASA-NO           PIC 999999.

           2 YEDEK6            PIC X(8).
           2 AY-BB             PIC 9(2).
           2 GUN-BB            PIC 9(2).
           2 E-SAAT.
             3 SAAT2             PIC 99.
             3 DAKIKA2           PIC 99.
           2 EVRAK-TARIH.
             3 E-YIL          PIC 9999.
             3 E-AY           PIC 99.
             3 E-GUN          PIC 99.
           2 EV-NO             PIC X(11).
           2 F-CIN             PIC 9.
           2 KISI              PIC 999.
           2 ACIKLA            PIC X(20).
           2 YEDEK1A           PIC X(20).