       FD SSICIL LABEL RECORD STANDARD DATA RECORD SSICIL-KAYIT.
       1 SSICIL-KAYIT.
         2 SS-SIRA-NO           PIC X(13).
         2 SO-SIRA              PIC 9(12).
         2 SS-ADSOY.
            3 SS-AD                PIC X(14).
            3 SS-SOY               PIC X(16).
          2 SBABA-ADI            PIC X(14).
          2 SDOGUM-YER           PIC X(14).
          2 SDOGUM-TARIH.
            3 SDOGUM-TAR.
              4 SDOGUM-AY            PIC 99.
              4 SDOGUM-GUN           PIC 99.
            3 SDOGUM-YIL           PIC 9999.
          2 SADRES1              PIC X(35).
          2 SADRES2              PIC X(35).
          2 STEL                 PIC X(36).
          2 STEMINAT-MIK         PIC 9(16)V99.
          2 SDIGER               PIC X(25).
          2 SBORCU               PIC 9(17).

          2 SEV-TARIH.
            3 SEV-TAR.
               4 SEV-AY             PIC 99.
               4 SEV-GUN            PIC 99.
             3 SEV-YIL            PIC 9999.
          2 SYEDEK2              PIC 9(14).
          2 SMESLEK              PIC X(20).
          2 SBANKA-HES-NO        PIC X(40).
          2 STIC-UNVAN           PIC X(30).
          2 SDEVIR-BORC          PIC 9(14)V99.
          2 SYEDEK-KOD           PIC 9(14)V99.
          2 SE-MAIL              PIC X(35).
          2 SVER-DAI             PIC X(35).
          2 SNOTLAR              PIC X(30).
          2 SC-CINSI             PIC 9.
          2 SINDIRIM             PIC 99V9.
          2 SC-TEL               PIC X(24).
          2 SI-TEL               PIC X(24).
          2 SYEDEK-I             PIC X(100).
