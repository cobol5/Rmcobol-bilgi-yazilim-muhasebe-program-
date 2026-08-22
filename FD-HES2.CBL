       FD HES-NO LABEL RECORD STANDARD DATA RECORD HESAP-KAYIT.
       01 HESAP-KAYIT.
          2 HESA-NO.
            3 HESAP-NO      PIC X(22).
          2 HESAP-ADI       PIC X(40).
          2 HESAP-ADI-A     PIC X(9).
          2 KDV-ORAN        PIC 99V9.
          2 KDV-DAHIL       PIC X.
          2 GIR-CIK         PIC X.
          2 H-ACIKLAMA      PIC X(40).
          2 H-FIYAT         PIC 9(15)V99.
          2 FIYAT2          PIC 9(15)V99.
          2 FIYAT3          PIC 9(15)V99.
          2 FIYAT4          PIC 9(15)V99.
          2 FIYAT5          PIC 9(15)V99.
          2 URETICI         PIC X(32).
          2 IND-VAR         PIC X.
          2 URUN            PIC X.
          2 BIRIMI          PIC X(8).
          2 PRIM-VAR        PIC X.
          2 YEDEK-B         PIC X(31).
          2 YEDEK-C         PIC X(62).