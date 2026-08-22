       identification division.
       program-id. sicil.
       environment division.
       input-output section.
       file-control.
      *     select yazici  assign to printer.
       data division.
       file section.
      * fd yazici  label record omitted.
      * 01 yazici-satiri  	pic x(132).
       working-storage section.
       77 secenek       pic 99.
       77 sorgu         pic x.
       77 tus		pic 99.
       77 tus-1         pic x.
       77 cev  		pic x.

       77 cizgi60		pic x(80) value all "-".
       77 cizgi80		pic x(80) value all "-".
       77 bos-cizgi		pic x(80) value all " ".
       77 cizgi125		pic x(125) value all "-".
       01 yer			pic x.
       01 konum			pic x.
       01 konum1		pic x.
       01 tarih.
	  02 yil PIC 99.
	  02 ay  PIC 99.
	  02 gun PIC 99.
       01 answer	 pic x.
	  88 evet	     value 'E' 'e'.
	  88 hayir	     value 'H' 'h'.

      * epikriz raporlari 1
       77  islem	  pic 99 comp-0 value 0.
       77  stat 	  pic 99 comp-0.
       77  stat-1	  pic 99999 value 0.
       77  key-no-1	  pic 99 comp-0 value 0.
       77  key-no-2	  pic 99 comp-0 value 1.

      * epikriz raporlari 1
       01  param-dos.
		02 param-dos-01 pic x(6) value 'ssicil'.
		02 param-dos-02 pic x(4) value '.dat'.
       77  rec-len-1      pic 999 comp-0 value 234.
       77  pos-bl-1       pic x(128) value spaces.
       01 gmud-no-yed pic 9(10).
       01 adisoyadiyed	  pic x(30).

       01 scl-kayit.
	    02 adisoyadi	pic x(30).
	    02 gmud-no   	pic 9(10).
	    02 bolge-no         pic 9(10).
            02 kulup-no         pic 9(10).
	    02 baba-adi  	pic x(15).
	    02 ana-adi          pic x(15).
	    02 dogum-yeri       pic x(15).
            02 dog-tarihi.
		03 dog-gun    pic 99.
		03 dog-ay     pic 99.
		03 dog-yil    pic 99.
	    02 nufus-bilgi.
		03 mah-koy	pic x(15).
		03 kayit-yeri   pic x(15).
		03 cilt-no      pic x(8).
		03 hane-no      pic x(5).
		03 sayfa-no     pic x(6).
            02 pas-tarihi.
		03 pas-gun    pic 99.
		03 pas-ay     pic 99.
		03 pas-yil    pic 99.
	    02 kulup-tarihi.
		03 kulup-gun    pic 99.
		03 kulup-ay     pic 99.
		03 kulup-yil    pic 99.
	    02 il-tarihi.
		03 il-gun    pic 99.
		03 il-ay     pic 99.
		03 il-yil    pic 99.
            02 bos-alan1     pic x(50).
	    02 gen-tarihi.
		03 gen-gun    pic 99.
		03 gen-ay     pic 99.
		03 gen-yil    pic 99.
      * lisans takibi
       77  islem2	  pic 99 comp-0 value 0.
       77  stat2 	  pic 99 comp-0.
       77  stat-12	  pic 99999 value 0.
       77  key-no-12	  pic 99 comp-0 value 0.
       77  key-no-22	  pic 99 comp-0 value 1.
       01  param-dos2.
		02 param-dos-012 pic x(6) value 'lisans'.
		02 param-dos-022 pic x(4) value '.dat'.
       77  rec-len-12      pic 999 comp-0 value 249.
       77  pos-bl-12       pic x(128) value spaces.

       01 lisans-kayit.
            02 lisans-key.
               03 lgmud-no       pic 9(10).
               03 lisans-tarih.
                  04 lis-gun     pic 99.
                  04 lis-ay      pic 99.
                  04 lis-yil     pic 99.
	    02 bolgesi        pic x(25).
            02 kulup          pic x(25).
	    02 dusunce        pic x(20).
            02 spor-dali.
               03 lisans1     pic x(10).
               03 lisans2     pic x(10).
               03 lisans3     pic x(10).
               03 lisans4     pic x(10).
               03 lisans5     pic x(10).
            02 doktor-adi     pic x(25).
            02 diploma-no     pic x(10).
            02 bos-alan2      pic x(50).
            02 lisans-no      pic 9(10).
            02 donem1         pic 9(4).
            02 donem2         pic 9(4).

       screen section.
       01 cls.
	   02 blank screen.
       01 bosalt.
	   02 blank screen.
       01 menu-ekrani.
	   02 blank screen.
	   02 line 01 column 22 "GENCLIK SPOR SPORCU TAKIP PROGRAMI"
		reverse-video underline background-color 6 highlight .
	   02 line 03 column 22 "ÉÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ»".
	   02 line 04 column 22 "º      Program   Menusu         º".
	   02 line 05 column 22 "º                               º".
	   02 line 06 column 22 "º   F1.....Sicil Bilgisi        º".
	   02 line 07 column 22 "º                               º".
	   02 line 08 column 22 "º   F2.....Lisans Takibi        º".
	   02 line 09 column 22 "º                               º".
	   02 line 10 column 22 "º   F3.....Raporlar             º".
	   02 line 11 column 22 "º                               º".
	   02 line 12 column 22 "º   Esc....€kŸ                º".
	   02 line 13 column 22 "º                               º".
	   02 line 14 column 22 "ÈÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ¼".
	   02 line 24 column 25 "(C) writen by trerunvm@baki".
       01 kayit-edilsinmi.
	   02 line 25 column 20 "Bilgiler Kayit Edilsin mi? [ ]"
			bell.
	   02 line 25 column 48 pic x using answer reverse-video.
      *01 kayitbumu.
      *   02 line 25 column 20 "Kagida Dokum alinacak mi ? [ ]"
      *		bell.
      *   02 line 25 column 48 pic x using sorgu reverse-video.
       01 kayit-silinsinmi.
	  02 line 25 column 20 "Bilgiler Silinsin mi?      [ ]"
		bell.
	  02 line 25 column 48 pic x using answer reverse-video.
       01 boyle-kayit-yok.
	   02 line 25 column 20 "Boyle Bir kayit yok..........."
			bell.
       01 line25-sil.
	   02 line 25 column 01 blank line.
       01 rev-25satir.
	  02 line 25 column 01 pic x(80) from bos-cizgi
			reverse-video.
       01 dosya-hatasi.
	  02 blank screen.
	  02 line 23 column 20
		"Dosyalar a‡lamyor....".
	  02 line 24 column 20
		"Bilgi iŸlemi araynz".
       01 ust-satir .
            02 line 01 column 01
	    "GEN€L˜K VE SPOR GENEL MšDšRLš¦š/KAYSER˜"
                foreground-color 6 highlight.
            02 line 01 column 73 value "  /  /"
	       foreground-color 6 highlight.
            02 line 01 column 73 pic 99 using gun
               foreground-color 6 highlight.
            02 line 01 column 76 pic 99 using ay
               foreground-color 6 highlight.
            02 line 01 column 79 pic 99 using yil
               foreground-color 6 highlight.
	    02 line 24 column 01 value "<Esc> Vazge‡   <F1> Kayit   <F2>
      -     " ™nceki   <F3> Sonraki   <F5> ˜ptal             "
	    background-color 5 foreground-color 6 highlight.
       01 sicil-ekran0.
	    02 blank screen.
            02 line 03 column 01 value "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ
      -      "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            foreground-color 6 highlight.
	    02 line 03 column 30 "S ˜ C ˜ L    K A R T I" reverse-video.
            02 line 05 column 05 "G.Mdr No        :" highlight.
	    02 line 06 column 05 "Bolge No          :" highlight.
	    02 line 06 column 25 pic zzzzzzzzz9 using bolge-no
               foreground-color 3 highlight.
	    02 line 07 column 05 "Bolge No          :" highlight.
	    02 line 07 column 25 pic zzzzzzzzz9 using kulup-no
	       foreground-color 3 highlight.
	    02 line 08 column 05 "Ad Soyad        :" highlight.
	    02 line 08 column 25 pic x(30) using adisoyadi
	       foreground-color 3 highlight.
	    02 line 09 column 05 "Baba Adi          :" highlight.
	    02 line 09 column 25 pic x(15) using baba-adi
	       foreground-color 3 highlight.
	    02 line 10 column 05 "Ana Adi           :" highlight.
	    02 line 10 column 25 pic x(15) using ana-adi
	       foreground-color 3 highlight.

	    02 line 12 column 05 "Dogum tarihi      :   /  /" highlight.
	    02 line 12 column 25 pic 99 using dog-gun auto
               foreground-color 3 highlight.
	    02 line 12 column 28 pic 99 using dog-ay auto
	       foreground-color 3 highlight.
	    02 line 12 column 31 pic 99 using dog-yil auto
               foreground-color 3 highlight.
	    02 line 13 column 05 "Dogum Yeri        :" highlight.
	    02 line 13 column 25 pic x(15) using dogum-yeri
               foreground-color 3 highlight.

	    02 line 15 column 05 "Mahalle veya Koy  :" highlight.
	    02 line 15 column 25 pic x(15) using mah-koy
	       foreground-color 3 highlight.
	    02 line 16 column 05 "Nufusa Kayit Yeri :" highlight.
	    02 line 16 column 25 pic x(15) using kayit-yeri
               foreground-color 3 highlight.
	    02 line 17 column 05 "Cilt No           :" highlight.
	    02 line 17 column 25 pic x(8) using cilt-no
               foreground-color 3 highlight.
	    02 line 18 column 05 "Hane No           :" highlight.
	    02 line 18 column 25 pic x(5) using hane-no
               foreground-color 3 highlight.
	    02 line 19 column 05 "Sayfa No          :" highlight.
	    02 line 20 column 05 "Pasaport Tarihi   :   /  /" highlight.
	    02 line 20 column 25 pic 99 using pas-gun auto
               foreground-color 3 highlight.
	    02 line 20 column 28 pic 99 using pas-ay auto
               foreground-color 3 highlight.
	    02 line 20 column 31 pic 99 using pas-yil
               foreground-color 3 highlight.
	    02 line 21 column 05 "Lisans Tescil       Kulp T.Tarih    ˜
      -	    "l.Md.T.Tarih    G.Md.T.Tarih" highlight.
	    02 line 22 column 05 "Tarihleri         :   /  /
      -	    " /  /            /  /" highlight.
	    02 line 22 column 25 pic 99 using kulup-gun auto
               foreground-color 3 highlight.
	    02 line 22 column 28 pic 99 using kulup-ay auto
	       foreground-color 3 highlight.
	    02 line 22 column 31 pic 99 using kulup-yil
	       foreground-color 3 highlight.
            02 line 22 column 42 pic 99 using il-gun auto
               foreground-color 3 highlight.
	    02 line 22 column 45 pic 99 using il-ay auto
	       foreground-color 3 highlight.
	    02 line 22 column 48 pic 99 using il-yil
               foreground-color 3 highlight.
	    02 line 22 column 58 pic 99 using gen-gun auto
               foreground-color 3 highlight.
	    02 line 22 column 61 pic 99 using gen-ay auto
               foreground-color 3 highlight.
	    02 line 22 column 64 pic 99 using gen-yil
               foreground-color 3 highlight.
       01 sicil-oku01.
	  02 line 05 column 25 pic zzzzzzzzz9 using gmud-no
               foreground-color 3 highlight.
       01 adi-oku.
	    02 line 08 column 25 pic x(30) using adisoyadi
	       foreground-color 3 highlight.

       01 eklenecekmi.
          02 line 25 column 15 value
          "B”yle bir kayt yoktur. Eklenecek mi? < >" highlight.
          02 line 25 column 54 pic x using answer.
       01 lisans-ekran0.
	    02 blank screen.
            02 line 03 column 01 value "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ
      -      "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            foreground-color 6 highlight.
	    02 line 03 column 28
            " L ˜ S A N S     K A R T I " reverse-video.
            02 line 05 column 05 "G.Mdr No        :" highlight.
            02 line 06 column 05 "Lisans Tarihi     :   /  /" highlight.
	    02 line 07 column 05 "Lisans No         :" highlight.
            02 line 07 column 25 pic 9(10) using lisans-no
               foreground-color 2 highlight.
            02 line 08 column 05 "Spor Dal         :" highlight.
	    02 line 08 column 25 pic x(10) using lisans1
	       foreground-color 2 highlight.
            02 line 09 column 25 pic x(10) using lisans2
	       foreground-color 2 highlight.
            02 line 10 column 25 pic x(10) using lisans3
               foreground-color 2 highlight.
            02 line 11 column 25 pic x(10) using lisans4
	       foreground-color 2 highlight.
	    02 line 12 column 25 pic x(10) using lisans5
               foreground-color 2 highlight.
            02 line 13 column 05 "B”lgesi           :" highlight.
            02 line 13 column 25 pic x(25) using bolgesi
               foreground-color 2 highlight.
            02 line 14 column 05 "Kulp ˜smi        :" highlight.
            02 line 14 column 25 pic x(25) using kulup
               foreground-color 2 highlight.
	    02 line 15 column 05 "DŸnceler        :" highlight.
	    02 line 15 column 25 pic x(20) using dusunce
	       foreground-color 2 highlight.
	    02 line 17 column 05 "Vize D”nemi       :     /" highlight.
	    02 line 17 column 25 pic 9999 using donem1
	       foreground-color 2 highlight.
	    02 line 17 column 30 pic 9999 using donem2
	       foreground-color 2 highlight.
	    02 line 18 column 05 "Muayene Eden " highlight.
	    02 line 19 column 05 "Doktor Ad        :" highlight.
	    02 line 19 column 25 pic x(25) using doktor-adi
	       foreground-color 2 highlight.
	    02 line 20 column 05 "Diploma No        :" highlight.
	    02 line 20 column 25 pic x(10) using diploma-no
	       foreground-color 2 highlight.
       01 lisans-adi-yaz.
	    02 line 05 column 40 pic x(30) using adisoyadiyed
	       foreground-color 2 highlight.

       01 lisans-oku01.
	    02 line 05 column 25 pic zzzzzzzzz9 using lgmud-no
	       foreground-color 2 highlight.
       01 lisans-oku02.
	    02 line 06 column 25 pic 99 using lis-gun auto
	       foreground-color 2 highlight.
	    02 line 06 column 28 pic 99 using lis-ay  auto
	       foreground-color 2 highlight.
	    02 line 06 column 31 pic 99 using lis-yil
	       foreground-color 2 highlight.

       procedure division.
       empty.
	    accept tarih from date.
	    move spaces to adisoyadi
                           baba-adi
			   ana-adi
			   dogum-yeri
			   nufus-bilgi
			   konum konum1.

	    move zeros to  gmud-no
			   bolge-no
			   kulup-no
			   dog-tarihi
			   pas-tarihi
			   kulup-gun
			   kulup-ay
			   kulup-yil
			   il-gun
			   il-ay
			   il-yil
			   gen-gun
			   gen-ay
			   gen-yil.
       empty-lisans.
            move spaces to bolgesi
                           kulup
                           dusunce
			   doktor-adi
			   diploma-no
			   lisans1
			   lisans2
			   lisans3
			   lisans4
			   lisans5
			   konum konum1.
	    move zeros  to lgmud-no
			   lis-gun
			   lis-ay
			   lis-yil
			   lisans-no
			   donem1
			   donem2.
       lisans-dos-ac.
      * dosyalar a‡lyor.
	     move 0 to  islem.
	     perform btr-lsn.
	     if stat2 not = 00 display dosya-hatasi
				stop run.
       basla.
      * dosyalar a‡lyor.
      	     move 0 to  islem2.
	     perform btr-scl.
	     if stat not = 00 display dosya-hatasi
				stop run.


       basla01.
      * menu ekrana geliyor.
	   display menu-ekrani.
       basla02.
	   perform tus-prg.
      *   display (25 , 01) tus.
	   if tus = 01 go cik.
	   if tus = 02 perform empty go sicil00.
	   if tus = 03 perform empty-lisans move 0 to konum go lisans00.
      *    if tus = 04 go saglik00.
	   go basla02.

       sicil00.
	   display sicil-ekran0 ust-satir.
	   accept sicil-oku01.
	   accept tus from escape key.
	   if tus = 11 go sicil00.
	   if tus = 01 go basla01.
	   if tus = 02 go sicil-kaydet.
	   if tus = 03 move 7 to islem perform btr-scl-k1 go sicil00.
	   if tus = 04 move 6 to islem perform btr-scl-k1 go sicil00.
	   if tus = 06 go sicil-sil.
	   if gmud-no = zeros  go ada-gore.
	   move 5 to islem.
	   perform btr-scl-k1.
	   if stat not = 0 go yeni-kayit-sor.
       sicil01.
	   display sicil-ekran0 ust-satir sicil-oku01.
	   accept sicil-ekran0.
	   perform tus-prg2.
	   if tus = 11 go sicil00.
	   if tus = 01 go basla01.
	   if tus = 02 go sicil-kaydet.
	   if tus = 03 move 7 to islem perform btr-scl-k1 go sicil00.
	   if tus = 04 move 6 to islem perform btr-scl-k1 go sicil00.
	   if tus = 06 go sicil-sil.
	   if gmud-no = zeros  go ada-gore.
	   go sicil-kaydet.

       ada-gore.
	   perform empty.
	   display sicil-ekran0 ust-satir.
	   accept adi-oku.
	   move 5 to islem.
	   perform btr-scl-k2.
	   go sicil00.
       yeni-kayit-sor.
	   move gmud-no to gmud-no-yed.
	   perform empty.
	   move gmud-no-yed to gmud-no.
	   display eklenecekmi.
	   accept eklenecekmi.
	   if evet or hayir else go yeni-kayit-sor.
	   display line25-sil
	   if hayir go sicil00.
	   if evet go sicil01.

      * sicil01.
      *     perform tus-prg2.
      *     if tus = 01  go basla01.
      *     if tus = 02  go sicil-kaydet.
      *     if tus = 02  go sicil-sonra.

	   go sicil00.
       sicil-kaydet.
	   if gmud-no = zeros go sicil00.
	   display kayit-edilsinmi.
	   accept kayit-edilsinmi.
	   if evet or hayir else go sicil-kaydet.
	   if hayir go basla01.
	   move 2 to islem.
	   perform btr-scl.
	   if stat not = 0 move 3 to islem perform btr-scl.
	   perform empty.
	   go sicil00.
       sicil-sil.
	   display kayit-silinsinmi.
	   accept  kayit-silinsinmi.
	   if evet or hayir else go sicil-sil.
	   if hayir go sicil00.
	   move 4 to islem  perform btr-scl-k1.
	   move gmud-no to gmud-no-yed.
	   perform empty move gmud-no-yed to gmud-no.
	   go sicil00.

       saglik00.
	   display (01, 05) "3".
	   stop run.
       cik.
	   move 1 to islem.
	   perform btr-scl.
	   move 1 to islem2.
	   perform btr-lsn.
	   stop run.
      **************************************************************
      ********* scl kart kayt parametreler *********************
       btr-scl.
	    move 0 to stat.
	    call 'BTRV' using islem, stat, pos-bl-1,
		  scl-kayit, rec-len-1  param-dos   key-no-1.
	    move stat to stat-1.
	    if stat-1 = 84 go btr-scl.

       btr-scl-k1.
	   move 0 to stat.
	   call 'BTRV' using islem, stat, pos-bl-1,
		  scl-kayit, rec-len-1  gmud-no  key-no-1.
	   move stat to stat-1.
	   if stat-1 = 84 go btr-scl-k1.

       btr-scl-k2.
	   move 0 to stat.
	   call 'BTRV' using islem, stat, pos-bl-1,
                  scl-kayit, rec-len-1  adisoyadi key-no-2.
	   move stat to stat-1.
	   if stat-1 = 84 go btr-scl-k2.
      **************************************************************
      ********* lisans takip kayt parametreleri  ******************
       btr-lsn.
	    move 0 to stat2.
	    call 'BTRV' using islem2, stat2, pos-bl-12,
		  lisans-kayit, rec-len-12  param-dos2   key-no-12.
	    move stat2 to stat-12.
	    if stat-12 = 84 go btr-lsn.

       btr-lsn-k1.
	   move 0 to stat2.
	   call 'BTRV' using islem2, stat2, pos-bl-12,
		  lisans-kayit, rec-len-12  lisans-key key-no-12.
	   move stat2 to stat-12.
	   if stat-12 = 84 go btr-lsn-k1.

       tus-prg.
	   accept (24, 80) tus-1 with auto-skip no-echo.
	   accept tus from escape key.
	   display (24, 80) ' '.
       tus-prg2.
	   accept tus from escape key.
      ******************************************************************
      ********* lisans ttakp iŸlemleri ********************************
      ******************************************************************
       lisans-sonra00.
	   move 9 to islem2. perform btr-lsn-k1.
	   if konum = 0 move 5 to islem2 perform btr-lsn-k1.
	   if konum = 1 move 6 to islem2 perform btr-lsn-k1.
	   move 1 to konum  go lisans00.

       lisans00.
	   display lisans-ekran0 lisans-adi-yaz ust-satir lisans-oku02.
	   display  lisans-adi-yaz.
	   accept lisans-oku01.
	   accept tus from escape key.
	   move lgmud-no to gmud-no.
	   if tus = 01 go basla01.
	   move 5 to islem.
	   perform btr-scl-k1.
	   if stat not = 0 display boyle-kayit-yok
			   accept (25, 80) cev
			   display line25-sil
			   go lisans00.
	   move adisoyadi to adisoyadiyed.
	   display lisans-adi-yaz.
	   if tus = 11 go lisans00.
	   if tus = 01 go basla01.
	   if tus = 02 go lisans-kaydet.
	   if tus = 03 move 7 to islem2 perform btr-lsn-k1 go lisans00.
	   if tus = 04 go lisans-sonra00.
	   if tus = 06 go lisans-sil.
	   if lgmud-no = zeros go lisans00.
       lisans00-1.
	   display  lisans-adi-yaz.
	   accept lisans-oku02.
	   accept tus from escape key.
	   if lis-gun = 0 or lis-ay = 0 or lis-yil = 0 go lisans00-1.
	   if tus = 11 go lisans00.
	   if tus = 01 go basla01.
	   if tus = 02 go lisans-kaydet.
	   if tus = 03 move 7 to islem2 perform btr-lsn-k1 go lisans00.
	   if tus = 04 go lisans-sonra00.
	   if tus = 06 go lisans-sil.
	   if lgmud-no = zeros go lisans00.
	   move 5 to islem2.
	   perform btr-lsn-k1.
	   if stat2 not = 0 go lisans-kayit-sor.

       lisans01.
	   display lisans-ekran0 ust-satir lisans-oku01
		   lisans-oku02.
	   accept lisans-ekran0.
	   display  lisans-adi-yaz.
	   perform tus-prg2.
	   if tus = 11 go lisans00.
	   if tus = 01 go basla01.
	   if tus = 02 go lisans-kaydet.
	   if tus = 03 move 7 to islem2 perform btr-lsn-k1 go lisans00.
	   if tus = 04 go lisans-sonra00.
	   if tus = 06 go lisans-sil.
	   if lgmud-no = zeros go lisans00.
	   go lisans-kaydet.
       lisans-kaydet.
	   if lgmud-no = zeros go lisans00.
	   display kayit-edilsinmi.
	   accept kayit-edilsinmi.
	   if evet or hayir else go lisans-kaydet.
	   if hayir go basla01.
	   move 2 to islem2.
	   perform btr-lsn.
	   if stat2 not = 0 move 3 to islem2 perform btr-lsn.
	   perform empty-lisans.
	   go lisans00.
       lisans-kayit-sor.
	   move lgmud-no to gmud-no-yed.
	   perform empty.
	   move gmud-no-yed to lgmud-no.
	   display eklenecekmi.
	   accept eklenecekmi.
	   if evet or hayir else go lisans-kayit-sor.
	   display line25-sil
	   if hayir go lisans00.
	   if evet go lisans01.
       lisans-sil.
	   display kayit-silinsinmi.
	   accept  kayit-silinsinmi.
	   if evet or hayir else go lisans-sil.
	   if hayir go lisans00.
	   move 4 to islem2  perform btr-lsn-k1.
	   move lgmud-no to gmud-no.
	   perform empty-lisans move gmud-no to lgmud-no.
	   go lisans00.
