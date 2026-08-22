       FD SICIL LABEL RECORD STANDARD DATA RECORD SICIL-KAYIT.
       1 SICIL-KAYIT.
         2 S-SIRA-NO           PIC X(13).
         2 O-SIRA              PIC 9(12).
         2 S-ADSOY.
            3 S-AD                PIC X(14).
            3 S-SOY               PIC X(16).
          2 BABA-ADI            PIC X(14).
          2 DOGUM-YER           PIC X(14).
          2 DOGUM-TARIH.
            3 DOGUM-AY            PIC 99.
            3 DOGUM-GUN           PIC 99.
            3 DOGUM-YIL           PIC 9999.
          2 ADRES1              PIC X(35).
          2 ADRES2              PIC X(35).
          2 TEL                 PIC X(36).
          2 TEMINAT-MIK         PIC 9(15)V99.
          2 DIGER               PIC X(25).
          2 BORCU               PIC 9(17).

          2 EV-TARIH.
             3 EV-AY             PIC 99.
             3 EV-GUN            PIC 99.
             3 EV-YIL            PIC 9999.
          2 YEDEK2              PIC 9(14).
          2 MESLEK              PIC X(20).
          2 BANKA-HES-NO        PIC X(40).
          2 TIC-UNVAN           PIC X(30).
          2 DEVIR-BORC          PIC 9(14)V99.
          2 YEDEK-KOD           PIC 9(15).
          2 E-MAIL              PIC X(35).
          2 VER-DAI             PIC X(35).
          2 NOTLAR              PIC X(30).
          2 C-CINSI             PIC 9.
          2 INDIRIM             PIC 99V9.
          2 C-TEL               PIC X(24).
          2 I-TEL               PIC X(24).
          2 YEDEK-I             PIC X(100).
