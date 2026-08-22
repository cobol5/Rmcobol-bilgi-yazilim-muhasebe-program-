      $SET NOMF RM
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    CURS.
       AUTHOR.        H.TURAN.
       DATE-WRITTEN.  4/10/1990.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.   CEL-366.
       OBJECT-COMPUTER.   CEL-366.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
      *COPY "END1.CBL".
           SELECT ENDLESS ASSIGN TO RANDOM END-SON
                  ORGANIZATION LINE SEQUENTIAL    FILE STATUS HA.
           SELECT IN-TAPE ASSIGN TO RANDOM "/MEMUR3/IN-TAPE.COB"
                  ORGANIZATION INDEXED  ACCESS MODE DYNAMIC
                  RECORD KEY IN-KEY     FILE STATUS HA.
       COPY "BILGI1.CBL".
       COPY "BASLIK1.CBL".
       COPY "MENU1.CBL".
       COPY "KURUM1.CBL".
       DATA DIVISION.
       FILE SECTION.
      *COPY "FD-END.CBL".
       COPY "FD-BASLI.CBL".
       COPY "FD-BILGI.CBL".
       COPY "FD-KURUM.CBL".
       COPY "FD-MENU.CBL".

       FD IN-TAPE LABEL RECORD STANDARD RECORD CONTAINS 81 CHARACTERS.
	1 TAPE-REC.
	  2 IN-KEY      PIC X.
	  2 IN-TAP      PIC X(80).

       FD ENDLESS LABEL RECORD STANDARD DATA RECORD END-KAY.
       1 END-KAY.
	 2 SHX      PIC X(68).
       WORKING-STORAGE SECTION.
       1 S.
	 2 SEC      PIC X(25) OCCURS 25 TIMES.
	 2 SEC25    PIC X(25) OCCURS 25 TIMES.

       1 SZ.
	 2 SECZ     PIC X(20) OCCURS 19 TIMES.
	 2 SECA     PIC X(11) OCCURS 9  TIMES.
	 2 SEC10    PIC X(10) OCCURS 9  TIMES.
	 2 SECE     PIC X(12) OCCURS 15 TIMES.
	 2 SECYOL   PIC X(22) OCCURS 10 TIMES.
	 2 SECL     PIC X(23) OCCURS 20 TIMES.
	 2 SECN     PIC X(13) OCCURS 15 TIMES.
	 2 SECB     PIC X(22) OCCURS 9  TIMES.
	 2 SECP     PIC X(24) OCCURS 8  TIMES.

       1 SN.
	 2 SECG           PIC X(21) OCCURS 15 TIMES.
	 2 SECG22         PIC X(15) OCCURS 9  TIMES.
	 2 SEG            PIC X(25) OCCURS 9  TIMES.

       1 SZ.
	 2 SECY           PIC X(16) OCCURS 9  TIMES.
	 2 SEC19          PIC X(19) OCCURS 9  TIMES.

       1 END-SON.
         2                PIC X(12) VALUE "/MEMUR3/A001".
         2                PIC X(4) VALUE ".IDX".

       1 IN-DIZI.
	 2 IN-DIZ         PIC X OCCURS 80 TIMES.
       1 I-DIZI.
	 2 I-DIZ          PIC X OCCURS 80 TIMES.

       1 BB-DIZI.
	 2 B-DIZ          PIC X OCCURS 80 TIMES.

       77 Z-BASLIK1       PIC X(30) JUST RIGHT.
       77 Z-BASLIK2       PIC X(30).
       77 Z-BASLIK5       PIC X(30) .
       77 OZEL-KESINTI-A  PIC X(13).
       77 BIL-NO          PIC 9999.
       77 SAT             PIC 99.
       77 BAS             PIC 99.
       77 ALT             PIC 99.
       77 K            PIC 99.
       77 KK           PIC 99.
       77 KK2          PIC 99.
       77 K1           PIC 99.
       77 J            PIC 999.
       77 II           PIC 999.
       77 I            PIC 999.
       77 K2           PIC 99.
       77 DEMO         PIC 9.
       77 YO           PIC 99.
       77 HA           PIC XX.
       77 SIF          PIC XXXX.
       77 CEV          PIC X.
       77 SAY          PIC 99.
       77 S-SIRA-NO1   PIC 9(5).
       77 CIZ24        PIC X(25)  VALUE ALL "Õ".
       77 CINS         PIC 9.
       77 SON          PIC 99.
       77 SON-1        PIC 99.
       77 KZ           PIC 99.
       77 K1Z          PIC 99.
       77 SONZ         PIC 99.
       77 EN-SAY       PIC 99.
       77 SONZ-1       PIC 99.
       77 AL           PIC X.
       77 CIZ          PIC X(8)   VALUE ALL "Õ".
       77 CIZ1         PIC X(16)  VALUE ALL "Õ".
       77 CIZ3         PIC X(13)  VALUE ALL "Õ".
       77 CIZ31        PIC X(23)  VALUE ALL "Õ".
       77 CIZ2         PIC X(11)  VALUE ALL "Õ".
       77 CIZG         PIC X(21)  VALUE ALL "Õ".
       77 CIZG15       PIC X(15)  VALUE ALL "Õ".
       77 CIG          PIC X(25)  VALUE ALL "Õ".
       77 CIZG22       PIC X(22)  VALUE ALL "Õ".
       77 CIZ10        PIC X(10)  VALUE ALL "Õ".
       77 CIZ20        PIC X(20)  VALUE ALL "Õ".
       77 CIZ4         PIC X(14)  VALUE ALL "Õ".
       77 CIZ41        PIC X(22)  VALUE ALL "Õ".
       77 CIZ21        PIC X(13)  VALUE ALL "Õ".
       77 AKCIZ4       PIC X(7)   VALUE ALL "Õ".
       77 AKCIZ42      PIC X(7)   VALUE ALL "Õ".
       77 AKCIZ4A      PIC X(30)  VALUE ALL "Õ".
       77 GRF5A        PIC X      VALUE "∫".
       77 SOLUST       PIC X      VALUE "…".
       77 SAGUST       PIC X      VALUE "ª".
       77 SOLALT       PIC X      VALUE "»".
       77 GRF4         PIC X      VALUE "Ã".
       77 SAGALT       PIC X      VALUE "º".
       77 GRF9         PIC X      VALUE "π".
 
       COPY "RENK.CBL".
       PROCEDURE DIVISION.
       DECLARATIVES.
       BAS5 SECTION 49.
	   USE AFTER STANDARD ERROR PROCEDURE ON BILGI BASLIK ENDLESS
	       MENU IN-TAPE KURUM.
       BAS6.
	   EXIT.
       END DECLARATIVES.
       MAIN SECTION 00.
       A.
           MOVE 1 TO DEMO.
           OPEN INPUT BASLIK.
	   IF HA = "9("   DISPLAY
	     "KLAVYE.COB DOSYASI BOZUK BAKIM YAPILMALI."
		     LINE 23 POSITION 11 REVERSE BLINK
	     "C:\MEMUR3>BAKIM KLAVYE.COB yaz ve enter"
		     LINE 24 POSITION 11 REVERSE BLINK
	      ACCEPT CEV LINE 25 POSITION 78  CLOSE BILGI   GO SON.
           MOVE 1 TO BAS-KEY
           READ BASLIK RECORD KEY BAS-KEY INVALID KEY GO RENK-1.
       AA.
           MOVE BASLIK1 TO Z-BASLIK1.      MOVE BASLIK2 TO Z-BASLIK2.  
           MOVE BASLIK5 TO Z-BASLIK5.
       RENK-1.
           CLOSE BASLIK.
           IF KL = 1  OPEN INPUT IN-TAPE             MOVE 1 TO IN-KEY
            READ IN-TAPE RECORD KEY IN-KEY
            MOVE IN-TAP TO I-DIZI   CLOSE IN-TAPE    GO RENK-2.
	   INITIALIZE IN-DIZI I-DIZI BB-DIZI.
	   DISPLAY " BAûLADI 1.  "  LINE 25 POSITION 10 .
	   OPEN INPUT ENDLESS.
           IF HA = "35"  DISPLAY
            " END.DAT uyumu yok.  Programcçnçza Baüvurunuz. "
              LINE 25 POSITION 10 REVERSE BLINK
                  ACCEPT CEV LINE 25 POSITION 55
               close ENDLESS     MOVE 1 TO DEMO    GO RR3.
	   MOVE 0 TO EN-SAY.
       OKU-END1.
	   ADD 1 TO EN-SAY.
	   READ ENDLESS NEXT AT END  GO AA2.
       AA2.
	   IF EN-SAY = 3  GO RR3.
	   GO OKU-END1.
       RR3.
      *    ACCEPT SHX  LINE 4 POSITION 1 LOW UPDATE.
           MOVE SHX TO IN-DIZI.
       KL.
	   MOVE 1 TO IN-KEY I.
	   OPEN OUTPUT IN-TAPE.
	   IF HA = "9("   DISPLAY
	     "IN-TAPE.COB DOSYASI BOZUK BAKIM YAPILMALI."
                 LINE 23 POSITION 11 REVERSE BLINK
	     "C:\MUHASE3>BAKIM IN-TAPE.COB yaz ve enter"
                 LINE 24 POSITION 11 REVERSE BLINK
	      ACCEPT CEV LINE 25 POSITION 78 CLOSE BILGI  GO SON.
	   IF HA = "35" close IN-TAPE        OPEN OUTPUT IN-TAPE
                        close IN-TAPE        OPEN I-O    IN-TAPE.
           DISPLAY " BAûLADI 2..  " LINE 25 POSITION 10 .
       I-DIZ.
           IF IN-DIZ(I) = "-"  OR  I > 79    COMPUTE J = I - 4
      *    IF IN-DIZ(I) = "-"  COMPUTE J = I - 4
	      MOVE 1 TO II              GO I-DIZ2.
	   ADD 1 TO I.
	   GO I-DIZ.

       I-DIZ2.
           DISPLAY " BAûLADI 2A ..  " LINE 25 POSITION 10.
	   IF II > 12     GO I-DIZ3.
	   MOVE IN-DIZ(J) TO I-DIZ(II)
           ADD 1 TO II J.
	   GO I-DIZ2.
       I-DIZ3.
      *    MOVE "3" TO I-DIZ(5)
      *        ACCEPT KL   LINE 5 POSITION 1 LOW UPDATE 
	   MOVE 1 TO IN-KEY.          MOVE I-DIZI TO IN-TAP.
	   WRITE TAPE-REC INVALID KEY REWRITE TAPE-REC.
	   CLOSE IN-TAPE.

       S-AKTAR.
	   CLOSE ENDLESS.
	   INITIALIZE BB-DIZI.

       RENK-2.
      *    ACCEPT IN-TAP LINE 24 POSITION 1 LOW UPDATE.
	   DISPLAY " BAûLADI 3 .. " LINE 25 POSITION 10.
      *        ACCEPT KL   LINE 6 POSITION 1 LOW UPDATE 
	   OPEN INPUT BILGI.
	   IF HA = "35"  DISPLAY
              "  BòLGò Dosyasç YOK ... " LINE 25 POSITION 1 REVERSE
      	         ACCEPT CEV LINE 25 POSITION 78  close BILGI  GO bb.
	   IF HA = "9("   DISPLAY
	     "BILGI òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI."
		     LINE 23 POSITION 11 REVERSE BLINK
	     "C:\MUHASE3>BAKIM BILGI.DAT yaz ve enter"
		     LINE 24 POSITION 11 REVERSE BLINK
	      ACCEPT CEV LINE 25 POSITION 78   CLOSE BILGI   GO SON.
       H6.
      *    ACCEPT IN-BILGI21 LINE 6 POSITION 23 LOW UPDATE
      *    WRITE BIL-KAYIT INVALID KEY REWRITE BIL-KAYIT.
      *    MOVE 1 TO BIL-NO
           MOVE 1 TO BIL-NO        MOVE BIL-NO TO BBILGI-NO.
      *    MOVE SPACES TO B-KURUM-NO.
	   READ BILGI RECORD KEY BILGI-NO INVALID KEY CLOSE BILGI
                MOVE 1 TO DEMO        GO RENK-21.
      *    GO H6.
	   MOVE IN-BILGI21 TO B-DIZ(1)
	   MOVE IN-BILGI22 TO B-DIZ(2)
	   MOVE IN-BILGI23 TO B-DIZ(3)
	   MOVE IN-BILGI24 TO B-DIZ(4)
	   MOVE "-"        TO B-DIZ(5)
	   MOVE IN-BILGI26 TO B-DIZ(6)
	   MOVE IN-BILGI27 TO B-DIZ(7)
	   MOVE IN-BILGI28 TO B-DIZ(8)
	   MOVE IN-BILGI29 TO B-DIZ(9)
      *    DISPLAY IN-BILGI21   LINE 1  POSITION 1 LOW.
      *    DISPLAY IN-BILGI22   LINE 2  POSITION 1 LOW.
      *    DISPLAY IN-BILGI23   LINE 3  POSITION 1 LOW.
      *    DISPLAY IN-BILGI24   LINE 4  POSITION 1 LOW.
      *    DISPLAY IN-BILGI25   LINE 5  POSITION 1 LOW.
      *    DISPLAY IN-BILGI26   LINE 6  POSITION 1 LOW.
      *    DISPLAY IN-BILGI27   LINE 7  POSITION 1 LOW.
      *    DISPLAY IN-BILGI28   LINE 8  POSITION 1 LOW.
      *    DISPLAY IN-BILGI29   LINE 9  POSITION 1 LOW.
      *    DISPLAY B-DIZ(1)     LINE 1  POSITION 11 LOW.
      *    DISPLAY B-DIZ(2)     LINE 2  POSITION 11 LOW.
      *    DISPLAY B-DIZ(3)     LINE 3  POSITION 11 LOW.
      *    DISPLAY B-DIZ(4)     LINE 4  POSITION 11 LOW.
      *    DISPLAY B-DIZ(5)     LINE 5  POSITION 11 LOW. 
      **   DISPLAY B-DIZ(6)     LINE 6  POSITION 11 LOW.
      *    DISPLAY B-DIZ(7)     LINE 7  POSITION 11 LOW.
      *    DISPLAY B-DIZ(8)     LINE 8  POSITION 11 LOW.
      *    DISPLAY B-DIZ(9)     LINE 9  POSITION 11 LOW.
	   CLOSE BILGI.
	   DISPLAY " BAûLADI 4 .. " LINE 25 POSITION 10.
       Son3.
      *    DISPLAY I-DIZI  LINE 16 POSITION 10 LOW REVERSE.
      *    ACCEPT  BB-DIZI LINE 17 POSITION 10 LOW UPDATE.
           IF BB-DIZI = I-DIZI               MOVE 0 TO DEMO
                  NEXT SENTENCE     ELSE     move 1 TO DEMO.
           MOVE 0 TO YO.

       bb.
           OPEN I-O BASLIK.
           MOVE 1 TO BAS-KEY
           READ BASLIK RECORD KEY BAS-KEY
           MOVE 1 TO KL.
           WRITE BASLIK-KAY INVALID KEY REWRITE BASLIK-KAY .
       BB2.
           CLOSE BASLIK.

           OPEN OUTPUT ENDLESS.      CLOSE ENDLESS.
****************
       RENK-21.
****************
      
       H7.
	   OPEN INPUT MENU.
	   MOVE 1 TO MENU-NO.
           IF HA = "35" DISPLAY
            "  MENU.DAT Dosyasç YOK ... " LINE 25 POSITION 1 REVERSE
              ACCEPT CEV LINE 25 POSITION 78    close MENU   GO M7.
	   IF HA = "9(" DISPLAY
             "MENU.DAT òSòMLò DATA DOSYASI BOZUK BAKIM YAPILMALI" 
                 LINE 23 POSITION 1 REVERSE BLINK
	    "KOMUT SATIRINA Äçkçp 'BAKIM1 MENU.DAT' yaz <ENTER>'a Dokun" 
                 LINE 24 POSITION 1 REVERSE
	     ACCEPT CEV LINE 25 POSITION 78  CLOSE MENU   GO M7.
       M6.
	   READ MENU RECORD KEY MENU-NO.
	   CLOSE MENU.
       M7.
       GEC.
           CALL "GEC"  CANCEL "GEC".
	   MOVE SPACES TO CONTROL-VALUE.
	   SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
       BILG.
           OPEN INPUT BILGI.
       OKU.
           READ BILGI NEXT AT END  GO S1.
           GO OKU.
       S1.
           CLOSE BILGI.


       MAVI-ZEMIN.
	   MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
	   MOVE COLOR-NAME(1) TO FOREGROUND-COLOR.
	   MOVE COLOR-NAME(4) TO BORDER-COLOR.
	   MOVE OZEL-KESINTI TO  OZEL-KESINTI-A.
	   DISPLAY " " LINE 1 POSITION 1 ERASE CONTROL CONTROL-VALUE.
       A1.
           MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
           MOVE COLOR-NAME (8) TO BACKGROUND-COLOR.
           DISPLAY
            "≤≤≤≤≤≤±±±±±±∞∞∞∞  Memur Bordro 2003   ∞∞∞∞±±±±±≤≤≤≤≤≤"
              LINE 10 POSITION 15 LOW CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
            "≤≤≤≤≤≤±±±±±±∞∞∞∞  Memur Bordro 2003   ∞∞∞∞±±±±±≤≤≤≤≤≤"
              LINE 11 POSITION 15 LOW CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
            "≤≤≤≤≤≤±±±±±±∞∞∞∞  Memur Bordro 2003   ∞∞∞∞±±±±±≤≤≤≤≤≤"
              LINE 12 POSITION 15 CONTROL CONTROL-VALUE

           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
            "≤≤≤≤≤≤±±±±±±∞∞∞∞  Memur Bordro 2003   ∞∞∞∞±±±±±≤≤≤≤≤≤"
              LINE 14 POSITION 15 CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           DISPLAY
            "≤≤≤≤≤≤±±±±±±∞∞∞∞  Memur Bordro 2003   ∞∞∞∞±±±±±≤≤≤≤≤≤"
              LINE 15 POSITION 15 LOW CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
           DISPLAY
            "≤≤≤≤≤≤±±±±±±∞∞∞∞  Memur Bordro 2003   ∞∞∞∞±±±±±≤≤≤≤≤≤"
               LINE 16 POSITION 15 LOW CONTROL CONTROL-VALUE.
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR
           MOVE COLOR-NAME (8) TO BACKGROUND-COLOR.
           DISPLAY
             "≤≤≤≤≤≤±±±±±±∞∞∞∞  Memur Bordro 2003   ∞∞∞∞±±±±±≤≤≤≤≤≤"
              LINE 13 POSITION 15  CONTROL CONTROL-VALUE.

      *  MOVE COLOR-NAME (6) TO BACKGROUND-COLOR.
      *   DISPLAY
      *	    "                      " LINE 8 POSITION 28 REVERSE LOW
      * CONTROL CONTROL-VALUE
      *	    "    M  E  M  U  R     " LINE 9 POSITION 28 REVERSE
      *		   CONTROL CONTROL-VALUE
      *	    "                      " LINE 10 POSITION 28 LOW REVERSE
      *	    "   B  O  R  D  R  O   " LINE 11 POSITION 28 REVERSE
      *		   CONTROL CONTROL-VALUE
      *	    "                      " LINE 12 POSITION 28 REVERSE LOW
      *	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
      *	   MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
      *     SET INTENSITY-HIGH TO TRUE
      *	   DISPLAY "±±±±±±±±±±±±±±±±±±±±±±" LINE 14 POSITION 29
      * 	           CONTROL CONTROL-VALUE
      * 	     "±" LINE  9 POSITION 50   CONTROL CONTROL-VALUE
      *	     "±" LINE 10 POSITION 50   CONTROL CONTROL-VALUE
      *	     "±" LINE 11 POSITION 50   CONTROL CONTROL-VALUE
      *   	"±" LINE 12 POSITION 50   CONTROL CONTROL-VALUE
      *	     "±" LINE 13 POSITION 50   CONTROL CONTROL-VALUE.
       A2.
       	   MOVE COLOR-NAME (7) TO BACKGROUND-COLOR.
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR
      *    SET INTENSITY-HIGH TO TRUE
	   DISPLAY " " LINE 2 POSITION 1 REVERSE CONTROL CONTROL-VALUE
            "                                        
      -"                     " LINE 1 POSITION 1 REVERSE
             CONTROL CONTROL-VALUE
       	    " Version  4.0 " LINE 19 POSITION 35 low
       		   CONTROL CONTROL-VALUE
               BASLIK3 LINE 2 POSITION 1 REVERSE CONTROL CONTROL-VALUE
             "                      Memur Bordro 2003  "
               LINE 2 POSITION 40 REVERSE  CONTROL CONTROL-VALUE

            "BilgiYAZILIM 1993-2003
      -"           " LINE 23 POSITION 1 REVERSE CONTROL CONTROL-VALUE

            "               Tel: 0312-230 23 32, Fax:0312-231 24 53 "
              LINE 23 POSITION 26 REVERSE CONTROL CONTROL-VALUE
            "                          C.Tel: 0522 215-21 00, 0533 764-5
      -"0 77, 0542 214-05 38 "
              LINE 24 POSITION 1 REVERSE CONTROL CONTROL-VALUE
	   MOVE 0 TO SAY.
******************
       ACIK.
	   OPEN INPUT BASLIK.
	   IF HA = "35" CLOSE BASLIK OPEN OUTPUT BASLIK 
			CLOSE BASLIK OPEN I-O    BASLIK GO SYAZ.
	   GO SYAZ2.
       SYAZ.
           MOVE 1 TO BAS-KEY
	   MOVE SPACES TO BASLIK1 BASLIK2 BASLIK3.
           WRITE BASLIK-KAY INVALID KEY CLOSE BASLIK GO SIFRE1.
	   CLOSE BASLIK go SIFRE1.
       SYAZ2.
	   READ BASLIK NEXT AT END GO SIFRE1.
	   CLOSE BASLIK.
       SIFRE1.
	   IF YO = 8  MOVE 0 TO YO  GO MENU-AL.
	   IF YO = 15 MOVE 55 TO K  MOVE 0 TO YO GO KUR-1.
	   IF YO = 24 MOVE 0 TO YO GO BASLIK-1.
	   IF YO = 25 MOVE 0 TO YO GO MENU-AL.
	   MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
	   DISPLAY "ûifre : " LINE 25 POSITION 62 CONTROL CONTROL-VALUE
	   MOVE COLOR-NAME (1) TO FOREGROUND-COLOR.
           ACCEPT SIF LINE 25 POSITION 70 CONTROL CONTROL-VALUE
               OFF NO BEEP REVERSE ON EXCEPTION YO GO SIFRE1.
           MOVE 1 TO K.
           IF SIF EQUAL "R3" OR "r3" GO AL1.
           IF SIF EQUAL "s9A3" OR "f7Y5"  MOVE 0 TO DEMO  GO AL1.
           ADD 1 TO SAY  GO IM2.
       IM2.
******************
           GO IM3 IM4 IM5 IM5A DEPENDING SAY.
           GO SIFRE1.
       IM3. 
           DISPLAY SPACE SIZE 25 LINE 25 POSITION 25.
           DISPLAY "HATALI ûòFRE TEKRAR DENE 1" LINE 25 POSITION 25 
             BLINK LOW.
           GO SIFRE1.
       IM4. 
	   DISPLAY SPACE SIZE 25 LINE 25 POSITION 25.
	   DISPLAY "HATALI ûòFRE TEKRAR DENE 2" LINE 25 POSITION 25
	     BLINK LOW.
	   GO SIFRE1.
       IM5.
	   DISPLAY SPACE SIZE 25 LINE 25 POSITION 25.
	   DISPLAY "LÅtfen ûifreyi ôßreniniz." LINE 25 POSITION 25
		BLINK LOW.
      *    DISPLAY SPACE LINE 21 ERASE EOS.
       IM5A.
	   GO SON.
       AL1.

           MOVE K-SEC TO KURUM-KOD.
      *     ACCEPT K-SEC LINE 20 UPDATE REVERSE

           OPEN INPUT KURUM.
           READ KURUM RECORD KEY KURUM-KOD.
      *    READ KURUM NEXT AT END CLOSE KURUM.
           CLOSE KURUM.
      *     ACCEPT KURUM-ADI LINE 21 UPDATE REVERSE

      *    OPEN INPUT BASLIK.
      *    READ BASLIK 
      *    CLOSE BASLIK.

       MENU.
           MOVE 0 TO YO.
	   MOVE SPACES TO CONTROL-VALUE.
	   SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
	   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
	   MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
      *    SET INTENSITY-HIGH TO TRUE.
      *----------------------------------------------------------------
	   DISPLAY " " LINE 2 POSITION 1 ERASE  CONTROL CONTROL-VALUE
             "                      Memur Bordro 2003  "
              LINE 2 POSITION 40 REVERSE
             "                                        "
              LINE 2 POSITION 1 REVERSE
            K-SEC LINE 2 POSITION 2 REVERSE
            BASLIK3 LINE 2 POSITION 1 REVERSE
            "                                        
      -"                     "  LINE 1 POSITION 1 REVERSE 
      **              CONTROL CONTROL-VALUE

      *    MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
      *    DISPLAY " M  E  N  ö " LINE 5 POSITION 34
      *              CONTROL CONTROL-VALUE.

	   MOVE COLOR-NAME(7) TO FOREGROUND-COLOR.
	   DISPLAY "F1 Yardçm " LINE 4 POSITION  2 REVERSE
                 CONTROL CONTROL-VALUE
            "www.BilgiYAZILIM.com.tr " LINE 17 POSITION 2 REVERSE
		CONTROL CONTROL-VALUE
            "www.BilgiYAZILIM.com " LINE 18 POSITION 2 REVERSE
		CONTROL CONTROL-VALUE
            "      0312 230 23 32 " LINE 19 POSITION 2 REVERSE
		CONTROL CONTROL-VALUE
            "Fax   0312 231 24 53 " LINE 20 POSITION 2 REVERSE
		CONTROL CONTROL-VALUE
            "C.Tel 0522 215 21 00 " LINE 21 POSITION 2 REVERSE
		CONTROL CONTROL-VALUE
            "      0533 764 50 77 " LINE 22 POSITION 2 REVERSE
		CONTROL CONTROL-VALUE
            "      0542 214 05 38 " LINE 23 POSITION 2 REVERSE
		CONTROL CONTROL-VALUE.
      *     ACCEPT KL  LINE 25 POSITION 1 LOW UPDATE REVERSE 

           IF DEMO = 1 and KL = 0   DISPLAY " Kçsçtlç Demo Kullançm."
                LINE 15 POSITION 2 reverse CONTROL CONTROL-VALUE.
           IF DEMO = 1 DISPLAY " Kçsçtlç Demo Kullançm. "
                LINE 15 POSITION 2 reverse CONTROL CONTROL-VALUE.

      *----------------------------------------------------------------
       EKRAN-1.
      *    MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
      *    DISPLAY SOLUST LINE 5 POSITION 24 LOW 
      *       CONTROL CONTROL-VALUE
      *     GRF9    LINE 5  POSITION 32 LOW
      *     GRF4    LINE 5  POSITION 47 LOW 
      *     AKCIZ4A LINE 5  POSITION 25 LOW
      *     AKCIZ42 LINE 5  POSITION 48 LOW
      *     SAGUST  LINE 5  POSITION 55 LOW 
      *     SAGALT  LINE 23 POSITION 55 LOW 
      *     SOLALT  LINE 23 POSITION 24 LOW 
      *     AKCIZ4  LINE 5  POSITION 25 LOW
      *     AKCIZ4A LINE 23 POSITION 25 LOW.
      *    PERFORM CIZ VARYING SAT FROM 6 BY 1 UNTIL SAT = 23.
      *    GO CIZ2.
      *CIZ.
      *    DISPLAY GRF5A LINE SAT POSITION 24 LOW
      *            GRF5A LINE SAT POSITION 55 LOW.
       CIZ2.
	   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
	   MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
           DISPLAY " Version  4.0 " LINE 3  POSITION 65 low
                   CONTROL CONTROL-VALUE
	   MOVE SPACES TO CONTROL-VALUE.
	   SET FCOLOR-EQUALS, BCOLOR-EQUALS, BORDER-EQUALS TO TRUE.
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
           DISPLAY
             " Puantaj - Sicil         " LINE 5  POSITION 27
	       CONTROL CONTROL-VALUE
             " Maaü DîkÅm              " LINE 6  POSITION 27
	       CONTROL CONTROL-VALUE
             " Genel Bilgiler          " LINE 7  POSITION 27
	       CONTROL CONTROL-VALUE
             " Listeler                " LINE 8  POSITION 27
	       CONTROL CONTROL-VALUE
             " Vergi òadesi            " LINE  9 POSITION 27
	       CONTROL CONTROL-VALUE
             " MÅsabaka-Hakem Bordro   " LINE 10 POSITION 27
	       CONTROL CONTROL-VALUE
             " ôzel Bordrolar          " LINE 11 POSITION 27
	       CONTROL CONTROL-VALUE
             " Maaü Defteri            " LINE 12 POSITION 27
	       CONTROL CONTROL-VALUE
             " Eczane Katçlçm Payç     " LINE 13 POSITION 27 
	       CONTROL CONTROL-VALUE
             " Hizmet Belge-òzin-Rapor " LINE 14 POSITION 27
	       CONTROL CONTROL-VALUE
	     " Kontrol Listeleri       " LINE 15 POSITION 27 
	       CONTROL CONTROL-VALUE
	     " Matrah-Kesinti DÅzeltme " LINE 16 POSITION 27 
               CONTROL CONTROL-VALUE
	     " Banka Disketi           " LINE 17 POSITION 27 
               CONTROL CONTROL-VALUE
	     " Emekli Sandçßç          " LINE 18 POSITION 27 
               CONTROL CONTROL-VALUE
	     " ôzel Evraklar           " LINE 19 POSITION 27 
               CONTROL CONTROL-VALUE
	     " Tahakkuk Mzk-Verile Emri" LINE 20 POSITION 27 
               CONTROL CONTROL-VALUE
	     " Yedekleme               " LINE 21 POSITION 27 
               CONTROL CONTROL-VALUE
	     " Äçkçü                   " LINE 22 POSITION 27
                CONTROL CONTROL-VALUE.
	    IF MENU1  = "2          " OR "4          "
	       DISPLAY " Banka Listesi           " LINE 10 POSITION 27
		CONTROL CONTROL-VALUE.
	    IF MENU1  = "3          " 
	       DISPLAY " Ek Ders                 " LINE 10 POSITION 27 
		 CONTROL CONTROL-VALUE.
      *      DISPLAY KURUM-ADI LINE 2 REVERSE.
       CU.
      *    MOVE "Puantaj - Sicil         " TO SEC(1).
      *    MOVE "Maaü DîkÅm              " to sec(2).
      *    MOVE "Genel Bilgiler          " to sec(3).
      *    MOVE "Listeler                " to sec(4).
      *    MOVE "Vergi òadesi            " to sec(5).
      *    MOVE "Ek Ders                 " to sec(6).
      *    MOVE "ôzel Bordrolar          " to sec(7).
      *    MOVE "Maaü Defteri            " to sec(8).
      *    MOVE "Tasarruf òülemleri      " to sec(9).
      *    MOVE "Atama-òzin-Rapor        " to sec(10).
      *    MOVE "Kontrol Listeleri       " to sec(11).
      *    MOVE "Matrah-Kesinti DÅzeltme " to sec(12).
      *    MOVE "Gîstergeler             " to sec(13).
      *    MOVE "Emekli Sandçßç          " to sec(14).
      *    MOVE "Yedekleme               " to sec(15).
      **   MOVE "Äçkçü                   " to sec(16).
       K.
	   MOVE 18 TO SON SONZ      COMPUTE SON-1 = SON - 1.
      *    MOVE 17 TO SONZ.   
	   COMPUTE SONZ-1 = SONZ - 1.
           PERFORM EKRAN.          PERFORM E.
       Z.
	   IF YO = 53 MOVE 0 TO YO GO C.
	   IF YO = 52 MOVE 0 TO YO GO D.
	   IF YO = 27 MOVE 0 TO YO GO SON.
      *    IF YO = 30 MOVE 0 TO YO GO D.
       Z1.
      *     DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF K = 1 DISPLAY
	    " Personel Sicil-Puantaj-Kiüisel Bilgileri.                
      -"                  " LINE 25 POSITION 1 LOW.
	   IF K = 2 DISPLAY 
	    " Personel Maaü DîkÅmÅ (Ekran ve Yazçcçya ).               
      -"                  " LINE 25 POSITION 1 LOW.
	   IF K = 3 DISPLAY
	    "Katsayç, Yan ôdeme, Taban Aylçk, Dißer YÅzde Oranlar.     
      -"                  " LINE 25 POSITION 1 LOW.
	   IF K = 4 DISPLAY
	   "Vakçf, Lojman , Banka, ôzel Aidat, Dißer , Sandçk.         
      -"                  " LINE 25 POSITION 1 LOW.
	   IF K = 5 DISPLAY
	    " ôzel Geáim òndirimi (Vergi òade) Bordrosu Hazçrlama.     
      -"                  " LINE 25 POSITION 1 LOW.
	   IF K = 6 DISPLAY
	    " MÅsabaka-Hakem Bordro Hazçrlama.                         
      -"          " LINE 25 POSITION 1 LOW.
	   IF MENU1 = ("2          " OR "4          ") and K = 6 DISPLAY
	    " Banka Listesi DîkÅmÅ Alma                               
      -"           " LINE 25 POSITION 1 low.
	   IF MENU1 = "3          " and K = 6     DISPLAY
	     " Ek Ders Hazçrlama.                                     
      -"          " LINE 25 POSITION 1 low.
	   IF K = 7 DISPLAY 
	     " 14 GÅnlÅk Fark Bordrosu, Kçst(Yevmiye) Bordro .        
      -"            " LINE 25 POSITION 1 LOW.
	   IF K = 8 DISPLAY 
	     " Maaü Defteri DîkÅmÅ (Ekran ve Yazçcçya ).               
      -"           " LINE 25 POSITION 1 LOW.

	   IF K = 9 DISPLAY
	    "Eczanelere Yapçlacak %20 Katçlçm Payç ôdemeleri iülemleri.
      -"               " LINE 25 POSITION 1 LOW.
	   IF K = 10 DISPLAY
	     "Kçdem Terfi , òzin , Rapor iülemeleri.
      -"                 " LINE 25 POSITION 1 LOW.
	   IF K = 11 DISPLAY
	    "Puantaj, òcra, òkraz, Borálanma, H. Sigorta, V.Matrahç    
      -"            " LINE 25 POSITION 1 LOW.
	   IF K = 12 DISPLAY
	    "V. Matrah, Tasarruf-Emekli Sandçk Kesintileri dÅzeltme.   
      -"             " LINE 25 POSITION 1 LOW.
	   IF K = 13 DISPLAY
	    " Bankalar iáin Maaü Disketi hazçrlama.                    
      -"             " LINE 25 POSITION 1 LOW.
	   IF K = 14 DISPLAY
	     " Aylçk ve Yçllçk Emekli Sandçßç òcmal.                   
      -"             " LINE 25 POSITION 1 LOW.
	   IF K = 15 DISPLAY
	     " Yurt iái Geáici Gîrev Yollußu hazçrlama.
      -"                   " LINE 25 POSITION 1 LOW.
	   IF K = 16 DISPLAY
	     " Maaü ve Ek Ders iáin Nakit Evrakç Hazçrlama.            
      -"                   " LINE 25 POSITION 1 LOW.
	   IF K = 17 DISPLAY
	     " Puantaj-Sicil Bilgilerini Disk(et)e Yedekleme.         
      -"                   " LINE 25 POSITION 1 LOW.
	   IF K = 18 DISPLAY
            " Programdan Äçkçü !!!...                                
      -"                   " LINE 25 POSITION 1 LOW REVERSE.
	   COMPUTE K1 = K + 4.
       Z2.
	   ACCEPT AL LINE 24 POSITION 79 TAB OFF NO BEEP
                  ON EXCEPTION YO  GO AAA.
	   MOVE 1 TO KK.
       AAA.
      *     DISPLAY YO LINE 23 POSITION 75 UPDATE LOW.
	   IF YO = 1   GO YARDIM.
	   IF YO = 15  MOVE 55 TO K  GO KUR-1.
	   IF YO = 24  GO BASLIK-1.
	   IF YO = 25 MOVE 0 TO YO GO MENU-AL.
	   IF YO = 53  GO C.
	   IF YO = 52  GO D.
	   IF YO = 13  GO B.
	   IF YO = 27  MOVE 0 TO YO  GO SONN.
	   IF K  = 22  GO SON.
       C.
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
	   DISPLAY SEC(K) LINE K1 POSITION 27 CONTROL CONTROL-VALUE.
	   COMPUTE SON-1  = SON - 1.      COMPUTE SONZ-1 = SONZ - 1.
	   IF K > SON-1     MOVE 1 TO K        PERFORM E
  	      ELSE          ADD 1 TO K         PERFORM E.
	   GO Z1.
       D.
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   MOVE COLOR-NAME(1) TO BACKGROUND-COLOR.
	   DISPLAY SEC(K) LINE K1 POSITION 27 CONTROL CONTROL-VALUE.
	   IF K < 2   MOVE SON TO K          PERFORM E
	      ELSE    SUBTRACT 1 FROM K      PERFORM E.
	   GO Z1.
       B.
	   MOVE 1 TO KK.
	   IF K = 1  GO BIM1.
	   IF K = 2  GO BIM2.
	   IF K = 3  GO GENEL.
	   IF K = 4  GO BIM5.
	   IF K = 5  GO VER-IADE.
	   IF MENU1 = "2          " and K = 6 GO BANKA.
	   IF MENU1 = ("3          " OR "4          ") and K = 6
                GO EK-DERS.
	   IF K = 6   GO OZEL-BORD.
	   IF K = 7   GO FARK.
	   IF K = 8   GO DEFTER.
	   IF K = 9   GO ECZANE.
	   IF K = 10  GO PERSONEL.
	   IF K = 11  GO KONTROL.
	   IF K = 12  GO HATA.
	   IF K = 13  GO B-DISKET.
	   IF K = 14  GO EMEK.
	   IF K = 15  GO YOL.
	   IF K = 16  GO NAKIT.
	   IF K = 17  GO YEDEKLE.
	   IF K = 55  GO KUR-1.
	   IF K = 18  GO SON.
       E.
	   COMPUTE K1 = K + 4.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
                   CONTROL CONTROL-VALUE.
       EKRAN.
	   MOVE " Puantaj - Sicil         " TO SEC(1).
	   MOVE " Maaü DîkÅm              " to sec(2).
	   MOVE " Genel Bilgiler          " to sec(3).
	   MOVE " Listeler                " to sec(4).
	   MOVE " Vergi òadesi            " to sec(5).
	   MOVE " MÅsabaka-Hakem Bordro   " to sec(6).
	   IF MENU1 = "2          " OR "4          "
	      MOVE " Banka Listesi           " to sec(6).
	   IF MENU1 = "3          "
	      MOVE " Ek Ders                 " to sec(6).
	   MOVE " ôzel Bordrolar          " to sec(7).
	   MOVE " Maaü Defteri            " to sec(8).
	   MOVE " Eczane Katçlçm Payç     " to sec(9).
	   MOVE " Hizmet Belge-òzin-Rapor " to sec(10).
	   MOVE " Kontrol Listeleri       " to sec(11).
	   MOVE " Matrah-Kesinti DÅzeltme " to sec(12).
	   MOVE " Banka Disketi           " to sec(13).
	   MOVE " Emekli Sandçßç          " to sec(14).
	   MOVE " ôzel Evraklar           " to sec(15).
	   MOVE " Tahakkuk Mzk-Verile Emri" to sec(16).
	   MOVE " Yedekleme               " to sec(17).
	   MOVE " Äçkçü                   " to sec(18).

       BIM1.
      *    Puantaj - Sicil
 
      *     MOVE 5 TO K1.
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
		   CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           MOVE 5 TO BAS   MOVE 9 TO ALT
	   DISPLAY
            SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
             CIZ24 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
	    SAGUST LINE BAS POSITION 78 CONTROL CONTROL-VALUE
	    SAGALT LINE ALT POSITION 78 CONTROL CONTROL-VALUE
	    SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
	     CIZ24 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM PMM VARYING SAT FROM 6 BY 1 UNTIL SAT = ALT.
	   GO PERS4.
       PMM.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
		   GRF5A LINE SAT POSITION 78 CONTROL CONTROL-VALUE.
       PERS4.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY "Puantaj Sicil           " LINE 6 POSITION 53 LOW
                    CONTROL CONTROL-VALUE
             "Otomatik Terfi          " LINE 7 POSITION 53 LOW
	            CONTROL CONTROL-VALUE
             "Personel Dißer Bilgileri" LINE 8 POSITION 53 LOW
                    CONTROL CONTROL-VALUE.
       PUM.
	   MOVE "Puantaj Sicil           " TO SECP(1).
	   MOVE "Otomatik Terfi          " TO SECP(2).
	   MOVE "Personel Dißer Bilgileri" TO SECP(3).
       PM2.
	   PERFORM EKRANP.          PERFORM EP.
       PM.
	   IF YO = 53  MOVE 0 TO YO  GO CP.
	   IF YO = 52  MOVE 0 TO YO  GO DP.
      *    IF YO = 30  MOVE 0 TO YO  GO D.
       Z1P.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY
              "Personele ait D/K, Yanôdeme, ôzelHizmet, LojmanTaz., Aile
      -"Yrd., KiüiselBilgi" LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY
              " Otomatik Atama-Terfi iülemi.
      -"                  " LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY
	      " Personela ait Dißer Bilgiler. SicilNo, Em-San No,Banka N
      -"o.                " LINE 25 POSITION 1 LOW.

	   COMPUTE K1 = KK + BAS.
       Z2P.
	   ACCEPT AL LINE 25 POSITION 77 OFF NO BEEP ON EXCEPTION YO
                  GO AP.
       AP.
	   IF YO = 53 GO CP.
	   IF YO = 52 GO DP.
	   IF YO = 13 GO BP.
	   IF YO = 27 MOVE 0 TO YO MOVE 1 TO K GO SIL.
	   IF K  = 22 GO SON.
       CP.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECP(KK) LINE K1 POSITION 53 LOW
                            CONTROL CONTROL-VALUE.
	   IF KK > 2  MOVE 1 TO KK                 PERFORM EP
	       ELSE   ADD  1 TO KK                 PERFORM EP.
	   GO Z1P.
       DP.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECP(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2  MOVE 3 TO KK                 PERFORM EP
	      ELSE    SUBTRACT 1 FROM KK           PERFORM EP.
	   GO Z1P.
       BP.
	   IF KK = 1  GO PERS.
	   IF KK = 2  GO TT.
	   IF KK = 3  GO D-PERS.
       EP.
	   COMPUTE K1 = KK + BAS
	   MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
	   DISPLAY SECP(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
       EKRANP.
	   MOVE "Puantaj Sicil           " TO SECP(1).
	   MOVE "Otomatik Terfi          " TO SECP(2).
	   MOVE "Personel Dißer Bilgileri" TO SECP(3).
       PERS.
      
	   MOVE 1 TO CINS.
	   CALL "PERS" USING DEMO.            CANCEL "PERS".
	   MOVE 1 TO K.            PERFORM AL1 THRU K.
           MOVE 1 TO KK.
	   GO BIM1.
       TT.
     
	   MOVE 2 TO CINS.
	   CALL "tt".        CANCEL "TT".
	   MOVE 1 TO K.      PERFORM AL1 THRU K.
	   MOVE 2 TO KK.
	   GO BIM1.

       D-PERS.
	   MOVE 2 TO CINS.
           CALL   "D-PERS" USING S-SIRA-NO1 DEMO
           CANCEL "D-PERS".
           MOVE 1 TO K.          PERFORM AL1 THRU K.
           MOVE 3 TO KK.   GO BIM1.

       PERSONEL.
	   CALL "P-cur" .         CANCEL "P-cur".
	   MOVE 10 TO K.           GO AL1.

       YARDIM.
	   CALL "OKU".             CANCEL "OKU".
	   GO AL1.

      *          M A A û  D ô K ö M ö
 
       BIM2.
	   MOVE 6 TO K1.
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
		   CONTROL CONTROL-VALUE
           MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           MOVE 6 TO BAS   MOVE 12 TO ALT
	   DISPLAY SOLUST LINE BAS POSITION 52  CONTROL CONTROL-VALUE
              CIZ20 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
            SAGUST LINE BAS POSITION 73 CONTROL CONTROL-VALUE
 	    SAGALT LINE ALT POSITION 73 CONTROL CONTROL-VALUE
	    SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
	     CIZ20 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM CIZM VARYING SAT FROM 7 BY 1  UNTIL  SAT = ALT.
	   GO MAAS.
       CIZM.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
		   GRF5A LINE SAT POSITION 73 CONTROL CONTROL-VALUE.
       MAAS.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY "Ekran              " LINE 7 POSITION 53 LOW
		      CONTROL CONTROL-VALUE
                   "Yazçcç Dar Kaßçt-A4" LINE 8 POSITION 53 LOW
		      CONTROL CONTROL-VALUE
		   "Yazçcç Geniü Kaßçt " LINE 9 POSITION 53 LOW
		     CONTROL CONTROL-VALUE
		   "Terfi Bordro Ekran " LINE 10 POSITION 53 LOW
		     CONTROL CONTROL-VALUE
                   "Terfi Bordro Yazçcç" LINE 11 POSITION 53 LOW
		     CONTROL CONTROL-VALUE.
       CUM.
       KM.
	   PERFORM EKRANM.          PERFORM EM.
       ZM.
	   IF YO = 53  MOVE 0 TO YO  GO CM.
	   IF YO = 52  MOVE 0 TO YO  GO DM.
      *    IF YO = 30  MOVE 0 TO YO  GO D.
       Z1M.
      *     DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY
              " Maaü Ekran DîkÅmÅ.
      -"                  " LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY
              " Dar(A4) Kaßçda Maaü DîkÅmÅ. 
      -"                " LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY
	      " Geniü Kaßçda Maaü DîkÅmÅ.
      -"             " LINE 25 POSITION 1 LOW.
           IF KK = 4 DISPLAY
            " Terfi Bordro Hazçrlama Ekran.
      -"              "  LINE 25 POSITION 1 LOW.
           IF KK = 5 DISPLAY
             " Terfi Bordro Hazçrlama Yazçcç.
      -"              "  LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       Z2M.
	   ACCEPT AL LINE 25 POSITION 77 OFF NO BEEP ON EXCEPTION YO
                  GO AM.
       AM.
	   IF YO = 53  GO CM.
	   IF YO = 52  GO DM.
	   IF YO = 13  GO BM.
	   IF YO = 27  MOVE 0 TO YO  MOVE 2 TO K  GO SIL.
	   IF K  = 22  GO SON.
       CM.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECZ(KK) LINE K1 POSITION 53 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK > 4     MOVE 1 TO KK           PERFORM EM
	       ELSE      ADD  1 TO KK           PERFORM EM.
	   GO Z1M.
       DM.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECZ(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2   MOVE 5 TO KK              PERFORM EM
	      ELSE   SUBTRACT 1 FROM KK          PERFORM EM.
	   GO Z1M.
       BM.
	   IF KK = 1 GO BIM3.
	   IF KK = 2 GO YAZI.
	   IF KK = 3 GO YAZ132.
           IF KK = 4 GO TERF.
           IF KK = 5 GO YTERF.
       EM.
	   COMPUTE K1 = KK + BAS
	   MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
	   DISPLAY SECZ(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
       EKRANM.
	   MOVE "Ekran              " TO SECZ(1).
	   MOVE "Yazçcç Dar Kaßçt-A4" TO SECZ(2).
	   MOVE "Yazçcç Geniü Kaßçt " TO SECZ(3).
           MOVE "Terfi Bordro Ekran " TO SECZ(4).
           MOVE "Terfi Bordro Yazçcç" TO SECZ(5).
       BIM3.
      *    IF DEMO = 1 GO BIM2.
	   MOVE 1 TO CINS.
	   CALL "MA" USING CINS DEMO.         CANCEL "MA".
           DISPLAY DEMO LINE 1 REVERSE
      *    ACCEPT CINS LINE 2 UPDATE
	   MOVE 2 TO K.
           PERFORM AL1 THRU K.           MOVE 1 TO KK.
	   MOVE 1 TO CINS.
	   GO BIM2.
       YAZI.
      *    IF DEMO = 1 GO BIM2.
	   MOVE 2 TO CINS.
      *     ACCEPT DEMO LINE 1 REVERSE UPDATE
	   CALL "ma" USING CINS DEMO.    CANCEL "MA".
	   MOVE 2 TO K.	      PERFORM AL1 THRU K.
	   MOVE 2 TO CINS .   
      * MOVE 0 TO DEMO
	   MOVE 2 TO KK.
	   GO BIM2.
       TERF.
      *    IF DEMO = 1 GO BIM2.
           MOVE 5 TO CINS.
	   CALL "TERF" USING CINS DEMO.      CANCEL "TERF".
      *    DISPLAY DEMO LINE 1 REVERSE
      *    ACCEPT CINS LINE 2 UPDATE
	   MOVE 2 TO K.
           PERFORM AL1 THRU K.           MOVE 4 TO KK.
           MOVE 5 TO CINS.
	   GO BIM2.
       YTERF.
           MOVE 6 TO CINS.
	   CALL "TERF" USING CINS DEMO.      CANCEL "TERF".
	   MOVE 2 TO K.
           PERFORM AL1 THRU K.           MOVE 5 TO KK.
           MOVE 6 TO CINS.
	   GO BIM2.
       YAZ132.
	   MOVE 1 TO KK KK2.
	   GO T-BIM2.

      *    CALL "DOKUM".         CANCEL "DOKUM".
      *    MOVE 2 TO K.
      *    PERFORM AL1 THRU K.
      *    MOVE 3 TO KK.
      *    GO BIM2.
       SAG-TARAF.
	   CALL "SAG-DOK".       CANCEL "SAG-DOK".
	   MOVE 2 TO K.          PERFORM AL1 THRU K.
	   MOVE 2 TO KK.
	   GO BIM2.



      *          132 lik D ô K ö M 
 
       T-BIM2.
      *    MOVE 1 TO KK2.
      *    MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
      *    DISPLAY SECZ(KK) LINE K1 POSITION 53 REVERSE 
      *           CONTROL CONTROL-VALUE.
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           MOVE 9 TO BAS   MOVE 12 TO ALT
	   DISPLAY SOLUST LINE BAS POSITION 69 CONTROL CONTROL-VALUE
              CIZ10 LINE BAS POSITION 70 CONTROL CONTROL-VALUE
	     SAGUST LINE BAS POSITION 80 CONTROL CONTROL-VALUE
	     SAGALT LINE ALT POSITION 80 CONTROL CONTROL-VALUE
	     SOLALT LINE ALT POSITION 69 CONTROL CONTROL-VALUE
	      CIZ10 LINE ALT POSITION 70 CONTROL CONTROL-VALUE
	   PERFORM T-CIZM VARYING SAT FROM 10 BY 1 UNTIL SAT = ALT.
	   GO T-MAAS.
       T-CIZM.
	   DISPLAY GRF5A LINE SAT POSITION 69  CONTROL CONTROL-VALUE
		   GRF5A LINE SAT POSITION 80  CONTROL CONTROL-VALUE.
       T-MAAS.
           MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           display "Tek Kaßçt " LINE 10 POSITION 70 LOW
                 CONTROL CONTROL-VALUE
            "Äift Kaßçt" LINE 11 POSITION 70 LOW CONTROL CONTROL-VALUE.
       T-CUM.
           MOVE "Tek Kaßçt " TO SEC10(1).
           MOVE "Äift Kaßçt" TO SEC10(2).
       T-KM.
           PERFORM T-EKRANM.          PERFORM T-EM.

       T-ZM.
	   IF YO = 53 MOVE 0 TO YO GO T-CM.
	   IF YO = 52 MOVE 0 TO YO GO T-DM.
      *    IF YO = 30 MOVE 0 TO YO GO D.
       T-Z1M.
      *     DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK2 = 1 DISPLAY 
             " Tek Paráa Geniü Kaßçt DîkÅmÅ  
      -"            " 
	       LINE 25 POSITION 1 LOW   CONTROL CONTROL-VALUE.
	   IF KK2 = 2 DISPLAY
	    " Äift Paráa Geniü Kaßçt DîkÅmÅ ( Äarüaf Bordro ).
      -"             " 
	      LINE 25 POSITION 1 LOW.
      *    IF KK2 = 4 DISPLAY
      *     " 132 lik Kaßçda Saß Taraf Maaü DîkÅmÅ ( Äarüaf Bordro-Kesin
      *"tiler kçsmç )."  LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK2 + BAS.
       T-Z2M.
	   ACCEPT AL LINE 25 POSITION 77 OFF NO BEEP ON EXCEPTION YO
	     GO T-AM.
       T-AM.
	   IF YO = 53 GO T-CM.
	   IF YO = 52 GO T-DM.
	   IF YO = 13 GO T-BM.
	   IF YO = 27 MOVE 0 TO YO MOVE 2 TO K 
	      PERFORM SIL-T MOVE 3 TO KK GO BIM2.
	   IF K  = 22 GO SON.
       T-CM.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SEC10(KK2) LINE K1 POSITION 70 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK2 > 1 MOVE 1 TO KK2                 PERFORM T-EM
		ELSE  ADD  1 TO KK2                 PERFORM T-EM.
	   GO T-Z1M.
       T-DM.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SEC10(KK2) LINE K1 POSITION 70 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK2 < 2 MOVE 2 TO KK2                 PERFORM T-EM
	      ELSE SUBTRACT 1 FROM KK2             PERFORM T-EM.
	   GO T-Z1M.

*********************

       T-BM.
	   IF KK2 = 1 GO T-BIM3.
	   IF KK2 = 2 GO T-YAZI.
	   IF KK2 = 3 GO T-YAZ132.
      *    IF KK = 4 GO SAG-TARAF.
       T-EM.
	   COMPUTE K1 = KK2 + BAS.
	   MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
	   DISPLAY SEC10(KK2) LINE K1 POSITION 70 REVERSE
		   CONTROL CONTROL-VALUE.
       T-EKRANM.
	   MOVE "Tek Kaßçt " TO SEC10(1).
	   MOVE "Äift Kaßçt" TO SEC10(2).
       T-BIM3.
	   MOVE 1 TO CINS.
      *     DISPLAY CINS LINE 1 POSITION 1 LOW
      *     ACCEPT DEMO LINE 2 POSITION 1 UPDATE
           IF DEMO = 1 GO T-BIM2.
	   CALL "DOKUM" USING CINS DEMO.       CANCEL "DOKUM".
      *     DISPLAY DEMO LINE 1 REVERSE
      *     ACCEPT CINS LINE 2 UPDATE
	   MOVE 2 TO K.	   PERFORM AL1 THRU K.
	   MOVE 3 TO KK.   PERFORM BIM2 THRU KM
      *     MOVE 0 TO DEMO
           MOVE 1 TO CINS KK2.
	   GO T-BIM2.

       T-YAZI.
	   MOVE 2 TO CINS.
      *    DISPLAY CINS LINE 1 POSITION 1 LOW
      *    ACCEPT DEMO LINE 2 POSITION 1 UPDATE
           IF DEMO = 1 GO T-BIM2.
	   CALL "DOKUM" USING CINS DEMO.    CANCEL "DOKUM".
      *    DISPLAY DEMO LINE 1 REVERSE
      *     ACCEPT DEMO LINE 2 UPDATE
	   MOVE 2 TO K.	   PERFORM AL1 THRU K.
	   MOVE 3 TO KK.   PERFORM BIM2 THRU KM
	   MOVE 2 TO KK2 CINS KK.
	   GO T-BIM2.
       T-YAZ132.
           IF DEMO = 1 GO T-BIM2.
	   CALL "DOKUM".   CANCEL "DOKUM".
      *    DISPLAY DEMO LINE 1 REVERSE
      *    ACCEPT CINS LINE 2 UPDATE
	   MOVE 2 TO K.    PERFORM AL1 THRU K.
	   MOVE 3 TO KK.   PERFORM BIM2 THRU KM
	   GO T-BIM2.
       T-SAG-TARAF.
           IF DEMO = 1 GO T-BIM2.
	   CALL "SAG-DOK".      CANCEL "SAG-DOK".
	   MOVE 2 TO K.         PERFORM AL1 THRU K.
	   MOVE 2 TO KK.        PERFORM BIM2 THRU KM
	   GO T-BIM2.

      *
      *        GENEL BòLGòLER
      *
       GENEL.
	   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    DISPLAY "Genel Bilgiler          " LINE K1 POSITION 27 
      *        REVERSE CONTROL CONTROL-VALUE
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
	       CONTROL CONTROL-VALUE
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE 7 TO BAS. MOVE 22 TO ALT
	   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
                     CIZG LINE BAS POSITION 53 CONTROL CONTROL-VALUE
                   SAGUST LINE BAS POSITION 74 CONTROL CONTROL-VALUE
                   SAGALT LINE ALT POSITION 74 CONTROL CONTROL-VALUE
                   SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
                     CIZG LINE ALT POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM GCIZ VARYING SAT FROM 8 BY 1 UNTIL SAT = ALT.
	   GO GGOST.
       GCIZ.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 74 CONTROL CONTROL-VALUE.
       GGOST.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY
            "Genel Deßiükenler   " LINE 8 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
            "Kurum Seá        " LINE 9  POSITION 53 LOW
               CONTROL CONTROL-VALUE
            "Kurum Aá         " LINE 10 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Vergi Bilgileri  " LINE 11 POSITION 53 LOW 
	       CONTROL CONTROL-VALUE
	    "Gîrev Kodlarç    " LINE 12 POSITION 53 LOW 
	       CONTROL CONTROL-VALUE
	    "Sabit Bilgiler   " LINE 13 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Sabit Bilgiler 2 " LINE 14 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Sendika Tançm    " LINE 15 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Gîsterge         " LINE 16 POSITION 53 LOW
               CONTROL CONTROL-VALUE
	    "Ek Gîsterge      " LINE 17 POSITION 53 LOW
               CONTROL CONTROL-VALUE
	    "Yazçcç Mod Seá   " LINE 18 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Program Yenileme " LINE 19 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Baülçk Hazçrlama " LINE 20 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
      *     "Kurum TÅr Seáme  " LINE 21 POSITION 53 LOW
      *        CONTROL CONTROL-VALUE
	    "Sisteme Äçkçü    " LINE 21 POSITION 53 LOW
	       CONTROL CONTROL-VALUE.
       GCUMA.
       GKMA.
	   PERFORM GEKRAN.           PERFORM GEMA.
       GZ1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 2 DISPLAY 
	   " Äalçüçlacak Kurumu seáme.                                 "
	     LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY 
	   " Kurum Tançmlama, Aáma                                     "
	     LINE 25 POSITION 1 LOW.

	   IF KK = 1 DISPLAY 
	   " Katsayç, Yan ôdeme, Tab.Ayl.Katsayç, Damga vergi Oranç vs.
      -"           " LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY 
	   " Damga-Gelir Vergisi, Matrah sçnçrlarç.                  
      -"           "  LINE 25 POSITION 1 LOW.
	   IF KK = 5 DISPLAY 
	   " Personel Gîrev Kod Tançmlama .                           
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 6 DISPLAY 
	   " Kurum Yetkili òsim ve önvan, Banka Hesap , Nakit Evrak Yetk
      -"ili isim."  LINE 25 POSITION 1 LOW.
	   IF KK = 7 DISPLAY 
	   " Kurumun baßlç old.kurum, ûehir, Kesinti Yîn, Atama Yçl
      -"         "  LINE 25 POSITION 1 LOW.
	   IF KK = 8 DISPLAY 
	   " Sendika Kod No Tançmlama.
      -"         "  LINE 25 POSITION 1 LOW.
	   IF KK = 9 DISPLAY 
	   " Gîstergeleri Tançmlama.
      -"         "  LINE 25 POSITION 1 LOW.
	   IF KK = 10 DISPLAY 
	   " Ek Gîstergeleri Tançmlama.       
      -"         "  LINE 25 POSITION 1 LOW.
	   IF KK = 11 DISPLAY 
	   " Yazçcç Mod Seáimi. (EPSON/IBM)
      -"         "  LINE 25 POSITION 1 LOW.
	   IF KK = 12 DISPLAY 
	   " DîkÅmanlar iáin Baülçk Yazma.  
      -"         "  LINE 25 POSITION 1 LOW.
	   IF KK = 13 DISPLAY
	   " Program Yenileme Disketini Bilgisasayar YÅkleme.
      -"         "  LINE 25 POSITION 1 LOW.
      *   IF KK = 14 DISPLAY 
      *      " Kurum TÅrÅ Seáme ve Kesinti adç giriü.
      *"         "  LINE 25 POSITION 1 LOW.
	   IF KK = 14 DISPLAY 
	   " MS-DOS òületim Sistemine Geáici Äçkçü. Exit yaz ve geri dîn
      -".        "  LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       GZ2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
	     GO GAMA.
       GAMA.
	   IF YO = 53 GO GCMA.
	   IF YO = 52 GO GDMA.
      *    IF YO = 10 GO GCMA.
      *    IF YO = 14 GO GDMA.
	   IF YO = 13 GO GBMA.
	   IF YO = 27 MOVE 0 TO YO  MOVE 3 TO K  GO SIL2.
	   IF KK = 22 GO SON.
       GCMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECG(KK) LINE K1 POSITION 53 LOW
		   CONTROL CONTROL-VALUE.
	   IF KK > 13   MOVE 1 TO KK           PERFORM GEMA
	       ELSE     ADD  1 TO KK           PERFORM GEMA.
	   GO GZ1MA.
       GDMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECG(KK) LINE K1 POSITION 53 LOW
		   CONTROL CONTROL-VALUE.
	   IF KK < 2   MOVE 14 TO KK              PERFORM GEMA
	      ELSE     SUBTRACT 1 FROM KK         PERFORM GEMA.
	   GO GZ1MA.
       GBMA.
	   IF KK = 1  GO GNAK1.
	   IF KK = 2  GO KSEC.
	   IF KK = 3  GO KAC.
	   IF KK = 4  GO GNAK2.
	   IF KK = 5  GO P-GOREV.
	   IF KK = 6  GO AMIR.
	   IF KK = 7  GO SABIT.
	   IF KK = 8  GO SENDTANI.
	   IF KK = 9  GO GOSTERGE.
	   IF KK = 10 GO EK-GOSTERGE.
           IF KK = 11 GO yaz-AYAR.
           IF KK = 12 GO YENILE.
           IF KK = 13 GO BASLIK-1.
      *     IF KK = 14 GO MENU-AL.
           IF KK = 14 GO SISTEM.
       GEMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECG(KK) LINE K1 POSITION 53 REVERSE
		   CONTROL CONTROL-VALUE.
      *    COMPUTE K1 = KK + 11.
      *    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
      *    DISPLAY SECN(KK) LINE K1 POSITION 63 REVERSE LOW
      *           CONTROL CONTROL-VALUE.
       GEKRAN.
	   MOVE "Genel Deßiükenler" TO SECG(1).
	   MOVE "Kurum Seá       " TO SECG(2).
	   MOVE "Kurum Aá        " TO SECG(3).
	   MOVE "Vergi Bilgileri " TO SECG(4).
	   MOVE "Gîrev Kodlarç   " TO SECG(5).
	   MOVE "Sabit Bilgiler  " TO SECG(6).
	   MOVE "Sabit Bilgiler 2" TO SECG(7).
	   MOVE "Sendika Tançm   " TO SECG(8).
	   move "Gîsterge        " TO SECG(9).
	   move "Ek Gîsterge     " TO SECG(10).
	   MOVE "Yazçcç Mod Seá  " TO SECG(11).
	   MOVE "Program Yenileme" TO SECG(12).
	   MOVE "Baülçk Hazçrlama" TO SECG(13).
      *    MOVE "Kurum TÅr Seáme " TO SECG(14).
	   MOVE "Sisteme Äçkçü   " TO SECG(14).

       KSEC.
	   CALL "KSEC".           CANCEL "KSEC".
	   MOVE 3 TO K.
           PERFORM H7 THRU M7.    PERFORM AL1 THRU K.
	   OPEN INPUT BASLIK.     MOVE 1 TO BAS-KEY I.
	   READ BASLIK RECORD KEY BAS-KEY.
	   CLOSE BASLIK.          GO GENEL.

       KAC.
	   CALL "KAC".             CANCEL "KAC".
	   MOVE 3 TO K. 
	   PERFORM AL1 THRU K.     GO GENEL.

       GNAK1.
	   CALL "BILGI".           CANCEL "BILGI".
	   MOVE 3 TO K.
	   PERFORM AL1 THRU K.     GO GENEL.

       GNAK2.
	   MOVE 0 TO BIL-NO.
	   CALL "BIL-VER" USING BIL-NO.  CANCEL "BIL-VER".
	   MOVE 3 TO K.                  PERFORM AL1 THRU K.	 
	   GO GENEL.
       P-GOREV.
	   MOVE 0 TO BIL-NO.
	   CALL "P-GOREV".               CANCEL "P-GOREV".
	   MOVE 3 TO K.                  PERFORM AL1 THRU K.   
	   GO GENEL.
       SENDTANI.
	   MOVE 0 TO BIL-NO.
	   CALL "SENDTANI".        CANCEL "SENDTANI".
	   MOVE 3 TO K.            PERFORM AL1 THRU K.   
	   GO GENEL.
       AMIR.
	   MOVE 0 TO BIL-NO.
	   CALL "SABIT".           CANCEL "SABIT".
	   MOVE 3 TO K.            PERFORM AL1 THRU K.   
	   GO GENEL.
       SABIT.
	   MOVE 0 TO BIL-NO.
	   CALL "SABIT2".          CANCEL "SABIT2".
	   MOVE 3 TO K.            PERFORM AL1 THRU K.   
	   GO GENEL.
       GOSTERGE.
	   CALL "GOSTERGE".        CANCEL "GOSTERGE".
	   MOVE 3 TO K.            PERFORM AL1 THRU K.    
	   GO GENEL.
       EK-GOSTERGE.
	   CALL "EKGOS".           CANCEL "EKGOS".
	   MOVE 3 TO K.            PERFORM AL1 THRU K.	  
	   GO GENEL.
       YAZ-AYAR.
	   MOVE 0 TO BIL-NO.
	   CALL "YAZ-AYAR".        CANCEL "YAZ-AYAR".
	   MOVE 3 TO K.            PERFORM AL1 THRU K.    
	   GO GENEL.
       KURUM-SEC.
           GO MENU-AL.
      *     MOVE 3 TO K.
      *     PERFORM AL1 THRU K.   
      * GO GENEL.

       YENILE.
	   MOVE 0 TO BIL-NO.
	   CALL "YENI2".            CANCEL "YENI2".
	   MOVE 3 TO K.           PERFORM AL1 THRU K.    
	   GO GENEL.
       SISTEM.
	   MOVE 0 TO BIL-NO.
	   CALL "SIS".            CANCEL "SIS".
	   MOVE 3 TO K.           PERFORM AL1 THRU K.    
	   GO GENEL.
      *
      *            A Y L I K      D ô K ö M L E R
      *
****************
       BIM5.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE.
           MOVE 5 TO BAS  MOVE 24 TO ALT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
                    CIZ31 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
                   SAGUST LINE BAS POSITION 76 CONTROL CONTROL-VALUE
                    CIZ31 LINE alt POSITION 53 CONTROL CONTROL-VALUE
                   SAGALT LINE alt POSITION 76 CONTROL CONTROL-VALUE
                   SOLALT LINE alt POSITION 52 CONTROL CONTROL-VALUE
	   PERFORM CIZA VARYING SAT FROM 6 BY 1 UNTIL SAT = alt.
	   GO AYLIK.
       CIZA.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 76 CONTROL CONTROL-VALUE.
       AYLIK.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY
            "Banka Listesi          " LINE 6  POSITION 53 LOW
             CONTROL CONTROL-VALUE
            "Lojman Kira            " LINE 7  POSITION 53 LOW
             CONTROL CONTROL-VALUE
            "Lojman Tazminat        " LINE 8 POSITION 53 LOW
              CONTROL CONTROL-VALUE
            "òlaá Katçlçm Payç      " LINE 9 POSITION 53 LOW
              CONTROL CONTROL-VALUE
              OZEL-KESINTI-A   LINE 10 POSITION 53 LOW 
             CONTROL CONTROL-VALUE
            "òlk-San Liste          " LINE 11 POSITION 53 LOW
             CONTROL CONTROL-VALUE
            "Personel Bildirimi     " LINE 12 POSITION 53 LOW
             CONTROL CONTROL-VALUE
            "Vakçf Listesi          " LINE 13 POSITION 53 LOW
             CONTROL CONTROL-VALUE
              MENU2 LINE 14 POSITION 53 LOW CONTROL CONTROL-VALUE
	    "Dißer Kesinti          " LINE 15 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Kooperatif - Sandçk    " LINE 16 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Memur Sendika          " LINE 17 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Oyak Kesinti Liste     " LINE 18 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Banka Liste - Ek Ders  " LINE 19 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
            "Personel Listesi       " LINE 20 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
            "Vergi,Tasarruf,E-Sandçk" LINE 21 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
            "Yçllçk Toplam Matrahlar" LINE 22 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
            "SeneBaüçEßitimTazminatç" LINE 23 POSITION 53 LOW
	       CONTROL CONTROL-VALUE.
       CUMA.
       KMA.
	   PERFORM EKRANMA.           PERFORM EMA.
       Z1MA.
	   IF KK = 1 DISPLAY " Banka iáin Maaü ôdeme Listesi       
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY " Lojman Kira Kesintileri Listesi      
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY " Aylçk Lojman Tazminatç ôdeme Listesi. 
      -"                 " LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY " %20 òlaá Katçlçm Pay Listesi. 
      -"                 " LINE 25 POSITION 1 LOW.
	   IF KK = 5 DISPLAY
              " ôzel Kesinti Listesi                
      -"                " LINE 25 POSITION 1 LOW.
	   IF KK = 6 DISPLAY
            " òlkOkul ôßretmenleri Yardçmlaüma Sandçk Listesi       
      -"             " LINE 25 POSITION 1 LOW.
	   IF KK = 7 DISPLAY
                " Personel Bildirimi Formu Hazçrlama.
      -"           " LINE 25 POSITION 1 LOW.
	   IF KK = 8 DISPLAY
	    " Vakçf Kesintileri Listesi                            
      -"               " LINE 25 POSITION 1 LOW.
	   IF KK = 9 DISPLAY
                " ôzel Aidat Kesinti Listesi.
      -"           " LINE 25 POSITION 1 LOW.
	   IF KK = 10 DISPLAY
	    " Dißer Kesintiler (Yemek, Yakçt, Telefon, òlaá Bedeli vs. )
      -" Listesi. "  LINE 25 POSITION 1 LOW.
	   IF KK = 11  DISPLAY
	    " Kooperatif Aidatç , Sandçk Kesintisi Listesi.    
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 12  DISPLAY
	    " Memur Sendika Aidatç.
      -"                   " LINE 25 POSITION 1 LOW.
	   IF KK = 13  DISPLAY
	    " Subay ôßretmen Oyak Kesinti Listesi.
      -"                   " LINE 25 POSITION 1 LOW.
	   IF KK = 14  DISPLAY
	    " Boü Personel Listesi.
      -"                   " LINE 25 POSITION 1 LOW.
	   IF KK = 15  DISPLAY
	    " Ek Ders iáin Banka Listesi.
      -"                   " LINE 25 POSITION 1 LOW.
	   IF KK = 16  DISPLAY
	    " Personelin Gelir Vergi, E-Sandçk, Tasarruf, vakçf aidat Li
      -"stesi.             " LINE 25 POSITION 1 LOW.
	   IF KK = 17  DISPLAY
	    " Yçllçk Gelir Vergi Matrahlarç Listesi.
      -"                   " LINE 25 POSITION 1 LOW.
	   IF KK = 18  DISPLAY
	    " Sene Baüç Eßitim Tazminatç Listesi.
      -"                   " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO AMA.
       AMA.
	   IF YO = 53  GO CMA.
	   IF YO = 52  GO DMA.
	   IF YO = 13  GO BMA.
	   IF YO = 27  MOVE 0 TO YO GO SIL.
	   IF KK = 22  GO SON.
       CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECL(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK > 17 MOVE 1 TO KK      PERFORM EMA
	      ELSE    ADD 1 TO KK       PERFORM EMA.
	   GO Z1MA.
       DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECL(KK) LINE K1 POSITION 53 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 18 TO KK          PERFORM EMA
	      ELSE   SUBTRACT 1 FROM KK     PERFORM EMA.
	   GO Z1MA.
       BMA.
	   IF KK = 1  GO BANKA.
	   IF KK = 2  GO LOJ-KIRA.
	   IF KK = 3  GO LOJMAN.
	   IF KK = 4  GO ILAC.
	   IF KK = 5  GO OZELKES.
	   IF KK = 6  GO SAHIS-KON.
	   IF KK = 7  GO PERS-BIL.
	   IF KK = 8  GO AIDAT.
	   IF KK = 9  GO spor.
	   IF KK = 10 GO DIGER.
	   IF KK = 11 GO SANDIK.
	   IF KK = 12 GO Sendika.
	   IF KK = 13 GO OYAK.
	   IF KK = 14 GO DBANKA1.
	   IF KK = 15 GO LIST.
	   IF KK = 16 GO ALIST.
	   IF KK = 17 GO YIL-MAT.
	   IF KK = 18 GO EGITAZ.
       EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME (5) TO FOREGROUND-COLOR.
	   DISPLAY SECL(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
       EKRANMA.
	   move "Banka Listesi          " TO SECL(1).
	   move "Lojman Kira            " TO SECL(2).
	   move "Lojman Tazminatç       " TO SECL(3).
	   move "òlaá Katçlçm Payç      " TO SECL(4).
	   move OZEL-KESINTI              TO SECL(5).
 	   move "òlk-San Liste          " TO SECL(6).
	   move "Personel Bildirimi     " TO SECL(7).
           move "Vakçf Listesi          " TO SECL(8).
	   move MENU2                     TO SECL(9).
	   move "Dißer Kesinti          " TO SECL(10).
 	   move "Kooperatif - Sandçk    " TO SECL(11).
 	   move "Memur Sendika          " TO SECL(12).
 	   move "Oyak Kesinti Liste     " TO SECL(13).
 	   move "Banka Liste - Ek Ders  " TO SECL(14).
 	   move "Personel Listesi       " TO SECL(15).
 	   move "Vergi,Tasarruf,E-Sandçk" TO SECL(16).
 	   move "Yçllçk Toplam Matrahlar" TO SECL(17).
 	   move "SeneBaüçEßitimTazminatç" TO SECL(18).
       EGITAZ.
	   CALL "EGITAZ".    CANCEL "EGITAZ".
	   MOVE 4 TO K.      PERFORM AL1 THRU K.     GO BIM5.
       ILAC.
	   CALL "ILAC".      CANCEL "ILAC".
	   MOVE 4 TO K.      PERFORM AL1 THRU K.       GO BIM5.
       OZELKES.
	   CALL "OZELKES".   CANCEL "OZELKES".
	   MOVE 4 TO K.      PERFORM AL1 THRU K.       GO BIM5.
       SAHIS-KON.
	   CALL "ILK-DOK".   CANCEL "ILK-DOK".
	   MOVE 4 TO K.      PERFORM AL1 THRU K.       GO BIM5.
       SPOR.
	   CALL "SPOR".      CANCEL "SPOR".
	   MOVE 4 TO K.      PERFORM AL1 THRU K.       GO BIM5.
       DIGER.
	   CALL "DIGER".     CANCEL "DIGER".
	   MOVE 4 TO K.      PERFORM AL1 THRU K        GO BIM5.
       BANKA.
	   CALL "BANKA".     CANCEL "BANKA".
	   MOVE 4 TO K.      PERFORM AL1 THRU K.
	   IF MENU1 = "2          " OR "4          " MOVE 6 TO K GO AL1.
	   GO BIM5.

       DBANKA1.
	   CALL "DBANKA".           CANCEL "DBANKA".
	   MOVE 4 TO K.	   PERFORM AL1 THRU K.      GO BIM5.
       PERS-BIL.
	   CALL "PERBIL".           CANCEL "PERBIL".
	   MOVE 4 TO K.	   PERFORM AL1 THRU K.	    GO BIM5.
       AIDAT.
	   CALL "AIDAT".           CANCEL "AIDAT".
	   MOVE 4 TO K.	   PERFORM AL1 THRU K.	   GO BIM5.
       LOJ-KIRA.
	   CALL "LOJ-KIRA".        CANCEL "LOJ-KIRA".
	   MOVE 4 TO K.	   PERFORM AL1 THRU K.     GO BIM5.
       LOJMAN.
	   CALL "LOJMAN".           CANCEL "LOJMAN".
	   MOVE 4 TO K.   PERFORM AL1 THRU K.   GO BIM5.
       OYAK.
	   CALL "OYAK".           CANCEL "OYAK".
	   MOVE 4 TO K.   PERFORM AL1 THRU K.  GO BIM5.
       SANDIK.
	   CALL "SANDIK".           CANCEL "SANDIK".
	   MOVE 4 TO K.   PERFORM AL1 THRU K.  GO BIM5.
       KON-OZET.
	   CALL "KON-TAH".           CANCEL "KON-TAH".
	   MOVE 4 TO K.   PERFORM AL1 THRU K.	   GO BIM5.
       ALIST.
	   CALL "ALISTE".           CANCEL "ALISTE".
	   MOVE 4 TO K.   PERFORM AL1 THRU K.	   GO BIM5.
       SENDIKA.
	   CALL "SEND".           CANCEL "SEND".
	   MOVE 4 TO K.   PERFORM AL1 THRU K.	   GO BIM5.
       YIL-MAT.
	   CALL "YILMATRA".           CANCEL "YILMATRA".
	   MOVE 4 TO K.   PERFORM AL1 THRU K.	   GO BIM5.
       LIST.
	   CALL "BLIST".           CANCEL "BLIST".
	   MOVE 4 TO K.   PERFORM AL1 THRU K.	   GO BIM5.
*******************
       VER-IADE.
           CALL "VER-IA".         CANCEL "VER-IA".
           MOVE 5 TO K.           GO MENU.
      *
      *         ôZEL VERGò òADE
      *
           DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
                  CONTROL CONTROL-VALUE
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE 9 TO BAS  MOVE 12 TO ALT
           DISPLAY SOLUST LINE BAS POSITION 52  CONTROL CONTROL-VALUE
             CIZG15 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
             SAGUST LINE BAS POSITION 68 CONTROL CONTROL-VALUE
             SAGALT LINE ALT POSITION 68 CONTROL CONTROL-VALUE
             SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
            CIZG15  LINE ALT POSITION 53 CONTROL CONTROL-VALUE
           PERFORM VCIZ VARYING SAT FROM 10 BY 1 UNTIL SAT = ALT.
           GO VGOST.
       VCIZ.
           DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 68 CONTROL CONTROL-VALUE.
       VGOST.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY
            "Vergi òade     " LINE 10 POSITION 53 LOw
              CONTROL CONTROL-VALUE
            "ôzel Vergi òade" LINE 11 POSITION 53 LOW
              CONTROL CONTROL-VALUE.
       VCUMA.
      *     MOVE 1 TO KK.
       VKMA.
           PERFORM VEKRAN.           PERFORM VEMA.
       VZ1MA.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY 
            " Vergi òade(ôzel Geáim òndirimi ).
      -"             "   LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY
             " 1998 Yçlç iáin Vergi òndirimi.
      -"              " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + BAS.
       VZ2MA.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
             GO VAMA.
       VAMA.
           IF YO = 10 GO VCMA.
           IF YO = 14 GO VDMA.
           IF YO = 13 GO VBMA.
           IF YO = 27  MOVE 0 TO YO  MOVE 5 TO K  GO SIL2.
           IF KK = 22 GO SON.
       VCMA.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY SECG22(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
           IF KK > 1 MOVE 1 TO KK           PERFORM VEMA
               ELSE  ADD 1 TO KK            PERFORM VEMA.
           GO VZ1MA.
       VDMA.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY SECG22(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 2 TO KK                 PERFORM VEMA
              ELSE   SUBTRACT 1 FROM KK           PERFORM VEMA.
           GO VZ1MA.
       VBMA.
           IF KK = 1 GO VER-I.
           IF KK = 2 GO O-VER.
       VEMA.
           COMPUTE K1 = KK + BAS.
           MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
           DISPLAY SECG22(KK) LINE K1 POSITION 53 REVERSE 
                  CONTROL CONTROL-VALUE.
       VEKRAN.
           MOVE "Vergi òade     " TO SECG22(1).
           MOVE "ôzel Vergi òade" TO SECG22(2).

       VER-I.
           CALL "VER-IA".           CANCEL "VER-IA".
           MOVE 5 TO K.
           PERFORM AL1 THRU K.
      *     MOVE 1 TO KK.
           GO VER-IADE.
       O-VER.
           CALL "ozelIADE".           CANCEL "OZELIADE".
           MOVE 5 TO K.
           PERFORM AL1 THRU K.
      *     MOVE 1 TO KK.
           GO K.




       EK-DERS.
           IF DEMO = 1 GO BIM2.
      *
      *         EK DERS  
      *
           DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
                   CONTROL CONTROL-VALUE
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           MOVE 9 TO BAS   MOVE 13 TO ALT
           DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
             CIZG15 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
             SAGUST LINE BAS POSITION 68 CONTROL CONTROL-VALUE
             SAGALT LINE ALT POSITION 68 CONTROL CONTROL-VALUE
             SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
             CIZG15 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
           PERFORM DECIZ VARYING SAT FROM 10 BY 1 UNTIL SAT = ALT.
           GO DEGOST.
       DECIZ.
           DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 68 CONTROL CONTROL-VALUE.
       DEGOST.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY
            "Ek Ders Puantaj" LINE 10 POSITION 53 LOw
		 CONTROL CONTROL-VALUE
            "Ek Ders        " LINE 11 POSITION 53 LOW
		 CONTROL CONTROL-VALUE 
            "BankaListe Ders" LINE 12 POSITION 53 LOW
		 CONTROL CONTROL-VALUE.
       DECUMA.
      *    MOVE 1 TO KK.
       DEKMA.
           PERFORM DEEKRAN.           PERFORM DEEMA.
       DEZ1MA.
           DISPLAY " " LINE 25 POSITION 1 ERASE eos.
           IF KK = 1 DISPLAY 
            " Ek ders Puantaj Hazçrlama.       
      -"             "   LINE 25 POSITION 1 LOW.
           IF KK = 2 DISPLAY
             " Sadece Ekders Miktarlarçnç yazma. 
      -"              " LINE 25 POSITION 1 LOW.
           IF KK = 3 DISPLAY
             " Ekders iáin Banka Listesi. 
      -"              " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + BAS.
       DEZ2MA.
           ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO DEAMA.
       DEAMA.
           IF YO = 10 GO DECMA.
           IF YO = 14 GO DEDMA.
           IF YO = 13 GO DEBMA.
           IF YO = 27 MOVE 0 TO YO  MOVE 6 TO K GO SIL2.
           IF KK = 22 GO SON.
       DECMA.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY SECG22(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
           IF KK > 2 MOVE 1 TO KK           PERFORM DEEMA
               ELSE  ADD 1 TO KK            PERFORM DEEMA.
           GO DEZ1MA.
       DEDMA.
           MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY SECG22(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 3 TO KK                 PERFORM DEEMA
              ELSE   SUBTRACT 1 FROM KK           PERFORM DEEMA.
           GO DEZ1MA.
       DEBMA.
           IF KK = 1 GO EEDERS.
           IF KK = 2 GO DERS.
           IF KK = 3 GO DBANKA.
       DEEMA.
           COMPUTE K1 = KK + BAS.
           MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
           DISPLAY SECG22(KK) LINE K1 POSITION 53 REVERSE 
                  CONTROL CONTROL-VALUE.
       DEEKRAN.
           MOVE "Ek Ders Puantaj" TO SECG22(1).
           MOVE "Ek Ders        " TO SECG22(2).
           MOVE "BankaListe Ders" TO SECG22(3).

       EEDERS.
	   CALL "EDERS".           CANCEL "EDERS".
           MOVE 6 TO K.
           PERFORM AL1 THRU K.  
           GO EK-DERS.
       DERS.
	   CALL "DERS".           CANCEL "DERS".
	   MOVE 6 TO K.
	   PERFORM AL1 THRU K.     
	   GO EK-DERS.
       DBANKA.
	   CALL "DBANKA".           CANCEL "DBANKA".
           MOVE 6 TO K.
           PERFORM AL1 THRU K.      GO EK-DERS.

      *
      *          ôZEL BORDROLAR
      *
      
       FARK.
	   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    DISPLAY "ôzel Bordrolar          " LINE K1 POSITION 27 LOW
      *        reverse CONTROL CONTROL-VALUE
           MOVE 11 TO BAS  MOVE 17 TO ALT
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
                   CONTROL CONTROL-VALUE
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
           DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
                CIG LINE BAS POSITION 53 CONTROL CONTROL-VALUE
             SAGUST LINE BAS POSITION 78 CONTROL CONTROL-VALUE
             SAGALT LINE ALT POSITION 78 CONTROL CONTROL-VALUE
             SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
                CIG LINE ALT POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM FCIZ VARYING SAT FROM 12 BY 1 UNTIL SAT = ALT.
	   GO FGOST.
       FCIZ.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 78 CONTROL CONTROL-VALUE.
       FGOST.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY "Ek Ders Puantaj          " LINE 12 POSITION 53 LOW
                 CONTROL CONTROL-VALUE
	           "Fark Bordro              " LINE 13 POSITION 53 LOW
                 CONTROL CONTROL-VALUE
	           "Nema ôdeme               " LINE 14 POSITION 53 LOW
                 CONTROL CONTROL-VALUE
                   "Äeüitli ôdemeler Bordrosu" LINE 15 POSITION 53 LOW
                 CONTROL CONTROL-VALUE 
	           "Yevmiye(KçstMaaü) Bordro " LINE 16 POSITION 53 LOW
                 CONTROL CONTROL-VALUE.
       FCUMA.
       FKMA.
	   PERFORM FEKRAN.           PERFORM FEMA.
       FZ1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY
	     " ôßretmen Ek Ders Puantaj ve Ders öcret Bordrosu.
      -"               " LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY
	     " Fark Bordro ( 14 GÅnlÅk ).                         
      -"               " LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY "Äeüitli ôdemeler Bordrosu.
      -"               " LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY "Yevmiye (Kçstelyum Maaü) Bordrosu.
      -"               " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       FZ2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
	     GO FAMA.
       FAMA.
	   IF YO = 10 GO FCMA.
	   IF YO = 14 GO FDMA.
	   IF YO = 13 GO FBMA.
	   IF YO = 27 MOVE 0 TO YO MOVE 7 TO K GO SIL2.
	   IF KK = 22 GO SON.
       FCMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SEG(KK) LINE K1 POSITION 53 LOW CONTROL CONTROL-VALUE
	   IF KK > 4 MOVE 1 TO KK           PERFORM FEMA
	       ELSE  ADD 1  TO KK           PERFORM FEMA.
	   GO FZ1MA.
       FDMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SEG(KK) LINE K1 POSITION 53 LOW
		   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 5 TO KK               PERFORM FEMA
	      ELSE    SUBTRACT 1 FROM KK        PERFORM FEMA.
	   GO FZ1MA.
**********************
*****************
       FBMA.
	   IF KK = 1 GO EDERS.
	   IF KK = 2 GO FARK1.
	   IF KK = 3 GO NEMA1.
	   IF KK = 4 GO CESIT.
	   IF KK = 5 GO KIST.
       FEMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SEG(KK) LINE K1 POSITION 53 REVERSE
		  CONTROL CONTROL-VALUE.
       FEKRAN.
	   MOVE "Ek Ders Puantaj          " TO SEG(1).
	   MOVE "Fark Bordro              " TO SEG(2).
	   MOVE "Nema ôdeme               " TO SEG(3).
	   MOVE "Äeüitli ôdemeler Bordrosu" TO SEG(4).
	   MOVE "Yevmiye(KçstMaaü) Bordro " TO SEG(5).

       EDERS.
	   CALL "EDERS".           CANCEL "EDERS".
	   MOVE 7 TO K.
	   PERFORM AL1 THRU K.       MOVE 2 TO KK.
	   GO FARK.

       FARK1.
	   CALL "FARK".              CANCEL "FARK".
	   MOVE 7 TO K.
	   PERFORM AL1 THRU K.       MOVE 1 TO KK.
	   GO FARK.
       CESIT.
	   CALL "CESIT".           CANCEL "CESIT".
	   MOVE 7 TO K.
	   PERFORM AL1 THRU K.       MOVE 2 TO KK.
	   GO FARK.
       KIST.
	   CALL "YOVMIYE".           CANCEL "YOVMIYE".
	   MOVE 7 TO K.
	   PERFORM AL1 THRU K.       MOVE 2 TO KK.
	   GO FARK.


       OGRETMEN.
	   CALL "OGRETMEN".          CANCEL "OGRETMEN".
	   MOVE 4 TO K.
	   PERFORM AL1 THRU K.
      *    MOVE 1 TO KK.
           GO FARK.

       KON-OZET.
	   CALL "KON-TAH".           CANCEL "KON-TAH".
	   MOVE 4 TO K.
	   PERFORM AL1 THRU K.	  
	   GO FARK.
       NEMA1.
	   CALL "NEMA".           CANCEL "NEMA".
	   MOVE 4 TO K.
	   PERFORM AL1 THRU K.	  
	   GO FARK.

*******************
       OZEL-BORD.
      *    CALL "ders".
      *    CANCEL "ders".
      *    MOVE 4 TO K.
      *    GO AL1.
	  
      *      MöSABAKA   B O R D R O L A R I
 
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
		CONTROL CONTROL-VALUE
           MOVE 10 TO BAS    MOVE 19 TO ALT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 52  CONTROL CONTROL-VALUE
	      CIZ41 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
	     SAGUST LINE BAS POSITION 75 CONTROL CONTROL-VALUE
	     SAGALT LINE ALT POSITION 75 CONTROL CONTROL-VALUE
             SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
              CIZ41 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM CIZA1 VARYING SAT FROM 11 BY 1 UNTIL SAT = ALT.
	   GO OZEL.
       CIZA1.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
		   GRF5A LINE SAT POSITION 75 CONTROL CONTROL-VALUE.
       OZEL.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY
	     "MÅsabaka Bordro       " LINE 11 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	     "Hakem Bordro          " LINE 12 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	     "Spor Okul Bordro      " LINE 13 POSITION 53 LOW
	       CONTROL CONTROL-VALUE

	     "Hakem Bordro(ôzel)    " LINE 14 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	     "Spor Okul Bordro(ôzel)" LINE 15 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	     "Gîrev Tançmlama       " LINE 16 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	     "Branü Tançmlama       " LINE 17 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	     "Gîrev Daßçtçm         " LINE 18 POSITION 53 LOW
	       CONTROL CONTROL-VALUE.
       O-CUMA.
       O-KMA.
	   PERFORM O-EKRAN.          PERFORM O-EMA.
       O-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY 
	    "  Personel iáin MÅsabaka Bordrosu.                  
      -"            "  LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY
	    " Hakem Bordrosu Hazçrlama.                                "
              LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY 
	    " Spor Okullarç ( Fahri Antrenîr ) Bordrosu.               "
	      LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY
	    " Hakem Bordrosu Hazçrlama.                                "
              LINE 25 POSITION 1 LOW.
	   IF KK = 5 DISPLAY 
	    " Spor Okullarç ( Fahri Antrenîr ) Bordrosu.               "
	      LINE 25 POSITION 1 LOW.
	   IF KK = 6 DISPLAY 
	    " MÅsabaka-Hakem Bordrolarç iáin Gîrev tançmlama( Kodlama )"
	      LINE 25 POSITION 1 LOW.
	   IF KK = 7 DISPLAY 
	    " MÅsabaka-Spor Okul Bordrolarç iáin Branü tançmlama.      "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 8 DISPLAY
	     " MÅsabaka Gîrev Daßçtçm Evraklarç.                       "
                LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       O-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
	     GO O-AMA.
       O-AMA.
	   IF YO = 53 GO O-CMA.
	   IF YO = 52 GO O-DMA.
	   IF YO = 13 GO O-BMA.
	   IF YO = 27 MOVE 0 TO YO GO SIL.
	   IF KK = 22 GO SON.
       O-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECB(KK) LINE K1 POSITION 53 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK > 7 MOVE 1 TO KK             PERFORM O-EMA
	      ELSE
		    ADD 1 TO KK               PERFORM O-EMA.
	   GO O-Z1MA.
       O-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECB(KK) LINE K1 POSITION 53 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 8 TO KK            PERFORM O-EMA
	      ELSE
                     SUBTRACT 1 FROM KK      PERFORM O-EMA.
	   GO O-Z1MA.
       O-BMA.
	   IF KK = 1  GO MUSABAKA.
	   IF KK = 2  GO HAKEM2.
	   IF KK = 3  GO S-OKUL2.
	   IF KK = 4  GO HAKEM.
	   IF KK = 5  GO S-OKUL.
	   IF KK = 6  GO GOREV.
	   IF KK = 7  GO BRANS.
	   IF KK = 8  GO GOR-DAG.
       O-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECB(KK) LINE K1 POSITION 53 REVERSE 
		  CONTROL CONTROL-VALUE.
       O-EKRAN.
	   MOVE "MÅsabaka Bordro       " TO SECB(1).
	   MOVE "Hakem Bordro          " TO SECB(2).
	   MOVE "Spor Okul Bordro      " TO SECB(3).
	   MOVE "Hakem Bordro(ôzel)    " TO SECB(4).
	   MOVE "Spor Okul Bordro(ôzel)" TO SECB(5).
	   MOVE "Gîrev Tançmlama       " TO SECB(6).
	   MOVE "Branü Tançmlama       " TO SECB(7).
	   MOVE "Gîrev Daßçtçm         " TO SECB(8).
       MUSABAKA.
           IF DEMO = 1 GO OZEL-BORD.
	   CALL "MUSABAKA" USING DEMO.  CANCEL "MUSABAKA".
	   MOVE 6 TO K.               PERFORM AL1 THRU K.
	   GO OZEL-BORD.
       HAKEM2.
           IF DEMO = 1 GO OZEL-BORD.
	   CALL "HAKEM2".             CANCEL "HAKEM2".
	   MOVE 6 TO K.               PERFORM AL1 THRU K.
	   GO OZEL-BORD.
       S-OKUL2.
	   CALL "OKUL2".              CANCEL "OKUL2".
	   MOVE 6 TO K.               PERFORM AL1 THRU K.
	   GO OZEL-BORD.
       HAKEM.
           IF DEMO = 1 GO OZEL-BORD.
	   CALL "HAKEM" USING DEMO.   CANCEL "HAKEM".
	   MOVE 6 TO K.               PERFORM AL1 THRU K.
	   GO OZEL-BORD.
       S-OKUL.
	   CALL "OKUL".               CANCEL "OKUL".
	   MOVE 6 TO K.               PERFORM AL1 THRU K.
	   GO OZEL-BORD.
       GOREV.
	   CALL "m-GOREV".            CANCEL "M-GOREV".
	   MOVE 6 TO K.               PERFORM AL1 THRU K.
	   GO OZEL-BORD.
       BRANS.
	   CALL "BRANS".              CANCEL "BRANS".
	   MOVE 6 TO K.
	   PERFORM AL1 THRU K.
	   GO OZEL-BORD.
       GOR-DAG.
	   CALL "GOR-DAG".            CANCEL "GOR-DAG".
	   MOVE 6 TO K.               PERFORM AL1 THRU K.
	   GO OZEL-BORD.

       DEFTER.

      *
      *         MAAS DEFTER   
      *

	   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
      *    DISPLAY "Maas Defteri            " LINE 15 POSITION 27 LOW
      *        CONTROL CONTROL-VALUE
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
                   CONTROL CONTROL-VALUE
           MOVE  12 to BAS     MOVE 15 TO ALT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 52  CONTROL CONTROL-VALUE
            CIZG15 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
            SAGUST LINE BAS POSITION 68 CONTROL CONTROL-VALUE
            SAGALT LINE ALT POSITION 68 CONTROL CONTROL-VALUE
            SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
            CIZG15 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM DCIZ VARYING SAT FROM 13 BY 1 UNTIL SAT = ALT.
	   GO dGOST.
       DCIZ.
	   DISPLAY GRF5A LINE SAT POSITION 52 
		 CONTROL CONTROL-VALUE
            GRF5A LINE SAT POSITION 68 CONTROL CONTROL-VALUE.
       DGOST.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY
	    "Defter DîkÅm  " LINE 13 POSITION 53 LOw
		CONTROL CONTROL-VALUE
	    "DÅzeltme      " LINE 14 POSITION 53 LOW
	       CONTROL CONTROL-VALUE.
       DCUMA.
	   MOVE "Defter DîkÅm  " TO SECG22(1).
	   MOVE "DÅzeltme      " TO SECG22(2).
      *    MOVE 1 TO KK.
       DKMA.
	   PERFORM DEKRAN.           PERFORM DEMA.
       DZ1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY 
	    " Maaü Defter DîkÅm .                                   
      -"          "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY
	     " Maaü Defter Kayçtlarçnç DÅzeltme.                       " 
	       LINE 25 POSITION 1 LOW.

	   COMPUTE K1 = KK + BAS.
       DZ2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
	     GO DAMA.
       DAMA.
	   IF YO = 10  GO DCMA.
	   IF YO = 14  GO DDMA.
	   IF YO = 13  GO DBMA.
	   IF YO = 27  MOVE 0 TO YO  MOVE 8 TO K  GO SIL2.
	   IF KK = 22  GO SON.
       DCMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECG22(KK) LINE K1 POSITION 53 LOW
		   CONTROL CONTROL-VALUE.
	   IF KK > 1 MOVE 1 TO KK           PERFORM DEMA
	       ELSE  ADD 1 TO KK            PERFORM DEMA.
	   GO DZ1MA.
       DDMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECG22(KK) LINE K1 POSITION 53 LOW
		   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 2 TO KK                 PERFORM DEMA
	      ELSE   SUBTRACT 1 FROM KK           PERFORM DEMA.
	   GO DZ1MA.
       DBMA.
	   IF KK = 1 GO DEF.
	   IF KK = 2 GO DDUZ.
       DEMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECG22(KK) LINE K1 POSITION 53 REVERSE 
		  CONTROL CONTROL-VALUE.
       DEKRAN.
	   MOVE "Defter DîkÅm  " TO SECG22(1).
	   MOVE "DÅzeltme      " TO SECG22(2).
       DEF.
	   CALL "DEFTER".           CANCEL "DEFTER".
	   MOVE 8 TO K.             PERFORM AL1 THRU K.
	   GO DEFTER.
       DDUZ.
	   CALL "DEFDUZEL".         CANCEL "DEFDUZEL".
	   MOVE 8 TO K.	            PERFORM AL1 THRU K.
	   GO DEFTER.

******************
      *
      *          E C Z A N E 
      *

       ECZANE.
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
	   DISPLAY SEC(K) LINE K1 POSITION 27 reverse
	      CONTROL CONTROL-VALUE
           move  13 to bas MOVE 18 TO ALT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
		CIZ20 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
	      SAGUST LINE BAS POSITION 73 CONTROL CONTROL-VALUE
	      SAGALT LINE ALT POSITION 73 CONTROL CONTROL-VALUE
	      SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
		CIZ20 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM CIZA2 VARYING SAT FROM 14 BY 1 UNTIL SAT = 18.
	   GO Y-OZEL.
       CIZA2.
	   DISPLAY GRF5A LINE SAT POSITION 52 
		 CONTROL CONTROL-VALUE
             GRF5A LINE SAT POSITION 73 CONTROL CONTROL-VALUE.
       Y-OZEL.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY "Reáete Giriü       " LINE 14 POSITION 53 LOW
                     CONTROL CONTROL-VALUE
		   "Eczane Katçlçm Payç" LINE 15 POSITION 53 LOW
                     CONTROL CONTROL-VALUE 
                   "Eczane Reáete Liste" LINE 16 POSITION 53 LOW
                     CONTROL CONTROL-VALUE
                   "Eczane Tançmlama   " LINE 17 POSITION 53 LOW
                     CONTROL CONTROL-VALUE.
       Y-CUMA.
	   MOVE "Reáete Giriü       " TO SEC19(1).
	   MOVE "Eczane Katçlçm Payç" TO SEC19(2).
	   MOVE "Eczane Reáete Liste" TO SEC19(3).
	   MOVE "Eczane Tançmlama   " TO SEC19(4).
      *    MOVE 1 TO KK.
       Y-KMA.
	   PERFORM Y-EKRAN.          PERFORM Y-EMA.
       Y-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY
              " Personelin Reáete Tutarlarç giriüi(ûahçs Bazçnda).
      -"                  " LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY
              " Eczanelere yapçlacak %20 Katçlçm Payç ôdeme Listesi.
      -"                " LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY
	      " Eczaneler iáin Reáete Tutar Listesi.
      -"             " LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY
	      " Eczane Tançmlama.
      -"             " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + bas.
       Y-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
	     GO Y-AMA.
       Y-AMA.
	   IF YO = 53 GO Y-CMA.
	   IF YO = 52 GO Y-DMA.
	   IF YO = 13 GO Y-BMA.
	   IF YO = 27 MOVE 0 TO YO GO SIL-G.
	   IF KK = 22 GO SON.
       Y-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SEC19(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK > 3 MOVE 1 TO KK             PERFORM Y-EMA
	      ELSE   ADD  1 TO KK             PERFORM Y-EMA.
	   GO Y-Z1MA.
       Y-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SEC19(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 4 TO KK              PERFORM Y-EMA
	      ELSE   SUBTRACT 1 FROM KK        PERFORM Y-EMA.
	   GO Y-Z1MA.
       Y-BMA.
	   IF KK = 1 GO TAS.
	   IF KK = 2 GO SAH-TAS.
	   IF KK = 3 GO AY-TAS.
	   IF KK = 4 GO NEMA.
       Y-EMA.
	   COMPUTE K1 = KK + bas.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SEC19(KK) LINE K1 POSITION 53 REVERSE 
		  CONTROL CONTROL-VALUE.
       Y-EKRAN.
	   MOVE "Reáete Giriü       " TO SEC19(1).
	   MOVE "Eczane Katçlçm Payç" TO SEC19(2).
	   MOVE "Eczane Reáete Liste" TO SEC19(3).
	   MOVE "Eczane Tançmlama   " TO SEC19(4).
       TAS.
	   CALL "ECZA" USING DEMO.  CANCEL "ECZA".
	   MOVE 9 TO K.             PERFORM AL1 THRU K.
	   GO ECZANE.
       SAH-TAS.
	   CALL "EC-KATIL".       CANCEL "EC-KATIL".
	   MOVE 9 TO K.           PERFORM AL1 THRU K.
	   GO ECZANE.
       AY-TAS.
	   CALL "ECZA-LIS".       CANCEL "ECZA-LIS".
	   MOVE 9 TO K.           PERFORM AL1 THRU K.
	   GO ECZANE.
       NEMA.
	   CALL "ECZANE".         CANCEL "ECZANE".
	   MOVE 9 TO K.           PERFORM AL1 THRU K.
	   GO ECZANE.

       KONTROL.
	   MOVE 2 TO SON SONZ       COMPUTE SON-1 = SON - 1.
	   COMPUTE SONZ-1 = SONZ - 1.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
	   MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE 14 POSITION 52 CONTROL CONTROL-VALUE
                     CIZ3 LINE 14 POSITION 53 CONTROL CONTROL-VALUE
                   SAGUST LINE 14 POSITION 66 CONTROL CONTROL-VALUE
                     CIZ3 LINE 24 POSITION 53 CONTROL CONTROL-VALUE
                   SAGALT LINE 24 POSITION 66 CONTROL CONTROL-VALUE
                   SOLALT LINE 24 POSITION 52 CONTROL CONTROL-VALUE.
	   PERFORM CIZA11 VARYING SAT FROM 15 BY 1 UNTIL SAT = 24.
	   GO KONT.
       CIZA11.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
		   GRF5A LINE SAT POSITION 66 CONTROL CONTROL-VALUE.
       KONT.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY "Terfi Liste  " LINE 15 POSITION 53 LOW
               CONTROL CONTROL-VALUE
      	    "Em-Terfi List" LINE 16 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
            "Genel Kontrol" LINE 17 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "òcra  Takip  " LINE 18 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "òkraz Takip  " LINE 19 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Em-san Borá  " LINE 20 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Hayat Sigorta" LINE 21 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "Aylçk Matrah " LINE 22 POSITION 53 LOW
	       CONTROL CONTROL-VALUE
	    "ûahçs Matrah " LINE 23 POSITION 53 LOW
	       CONTROL CONTROL-VALUE.
       K-CUMA.
	   move "Terfi liste  " TO SECN(1).
	   move "Em-Terfi List" TO SECN(2).
	   move "Genel Kontrol" TO SECN(3).
	   move "òcra  Takip  " TO SECN(4).
	   move "òkraz Takip  " TO SECN(5).
	   move "Em-san Borá  " TO SECN(6).
	   move "Hayat Sigorta" TO SECN(7).
	   move "Aylçk Matrah " TO SECN(8).
	   move "ûahçs Matrah " TO SECN(9).
      *    MOVE 1 TO KK.
       K-KMA.
	   PERFORM K-EKRAN.           PERFORM K-EMA.
       K-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1UERASE eos.
	   IF KK = 1  DISPLAY 
	    "  Aylara Gîre Sçralç Maaü Terfi Listesi.             
      -"            "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 2  DISPLAY
	    "  Aylara Gîre Sçralç Emekli Terfi Listesi.                "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY
	    " Personel Toplu Puantaj-Sicil Durumu.                  "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY
	    " òcra Takip Listesi .                                   "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 5 DISPLAY
	     " òkraz Takip Listesi .                                  "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 6 DISPLAY
	     " Emekli Sandçßç Askerlik Borálanma Takip Listesi.       "
	      LINE 25 POSITION 1 LOW.
	   IF KK = 7 DISPLAY
	     " Hayat Sigorta Takip Listesi .                         "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 8 DISPLAY 
	     " Vergi Matrahç Takip Listesi .                         "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 9 DISPLAY
	    " ûahçs Vergi Matrahç Takip Listesi .                 
      -"            "
	     LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + 14.
       K-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
	     GO K-AMA.
       K-AMA.
	   IF YO = 53 GO K-CMA.
	   IF YO = 52 GO K-DMA.
	   IF YO = 13 GO K-BMA.
	   IF YO = 27  MOVE 0 TO YO  GO SIL-G.
	   IF KK = 22 GO SON.
       K-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECN(KK) LINE K1 POSITION 53 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK > 8 MOVE 1 TO KK               PERFORM K-EMA
	       ELSE
		     ADD 1 TO KK                PERFORM K-EMA.
	   GO K-Z1MA.
       K-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECN(KK) LINE K1 POSITION 53 LOW
		      CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 9 TO KK              PERFORM K-EMA
	      ELSE
		     SUBTRACT 1 FROM KK        PERFORM K-EMA.
	   GO K-Z1MA.
       K-BMA.
	   IF KK = 1 GO TERFI.
	   IF KK = 2 GO E-TERFI.
	   IF KK = 3 GO GENEL-KONT.
	   IF KK = 4 GO ICRA.
	   IF KK = 5 GO IKRAZ.
	   IF KK = 6 GO BORC.
	   IF KK = 7 GO HAYAT.
	   IF KK = 8 GO VER-MAT.
	   IF KK = 9 GO SAHIS-MAT.
       K-EMA.
	   COMPUTE K1 = KK + 14.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECN(KK) LINE K1 POSITION 53 REVERSE 
		  CONTROL CONTROL-VALUE.
       K-EKRAN.
	   move "Terfi liste  " TO SECN(1).
	   move "Em-Terfi List" TO SECN(2).
	   move "Genel Kontrol" TO SECN(3).
	   move "òcra  Takip  " TO SECN(4).
	   move "òkraz Takip  " TO SECN(5).
	   move "Em-san Borá  " TO SECN(6).
	   move "Hayat Sigorta" TO SECN(7).
	   move "Aylçk Matrah " TO SECN(8).
	   move "ûahçs Matrah " TO SECN(9).

       TERFI.
	   CALL "TERFIDOK".       CANCEL "TERFIDOK".
	   MOVE 11 TO K.
	   PERFORM AL1 THRU K.
	   GO KONTROL.
       E-TERFI.
	   CALL "EM-TERF".       CANCEL "EM-TERF".
	   MOVE 11 TO K.
	   PERFORM AL1 THRU K.
	   GO KONTROL.
       GENEL-KONT.
	   CALL "KONTROL".        CANCEL "KONTROL".
	   MOVE 11 TO K.
	   PERFORM AL1 THRU K.
	   GO KONTROL.
       ICRA.
	   CALL "ICRA".           CANCEL "ICRA".
	   MOVE 11 TO K.
	   PERFORM AL1 THRU K.
	   GO KONTROL.
       BORC.
	   CALL "BORC".           CANCEL "BORC".
	   MOVE 11 TO K.
	   PERFORM AL1 THRU K.
	   GO KONTROL.
       IKRAZ.
	   CALL "IKRAZ".          CANCEL "IKRAZ".
	   MOVE 11 TO K.
	   PERFORM AL1 THRU K.
	   GO KONTROL.
       HAYAT.
	   CALL "HAYAT".          CANCEL "HAYAT".
	   MOVE 11 TO K.
	   PERFORM AL1 THRU K.
	   GO KONTROL.
       VER-MAT.
	   CALL "VER-MAT".        CANCEL "VER-MAT".
	   MOVE 11 TO K.
	   PERFORM AL1 THRU K.
	   GO KONTROL.
       SAHIS-MAT.
	   CALL "SAHISMAT".       CANCEL "SAHISMAT".
	   MOVE 11 TO K.
	   PERFORM AL1 THRU K.
	   GO KONTROL.

       HATA.

      *          H A T A  D ö Z E L T M E

	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           move  16 to bas   move 20  to alt
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
	     CIZ1  LINE BAS POSITION 53 CONTROL CONTROL-VALUE
            SAGUST LINE BAS POSITION 69 CONTROL CONTROL-VALUE
	    SAGALT LINE ALT POSITION 69 CONTROL CONTROL-VALUE
            SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
              CIZ1 LINE ALT POSITION 53 CONTROL CONTROL-VALUE.
	   PERFORM CIZA3 VARYING SAT FROM 17 BY 1 UNTIL SAT = alt.
	   GO H-OZEL.
       CIZA3.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
		   GRF5A LINE SAT POSITION 69 CONTROL CONTROL-VALUE.
       H-OZEL.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY
	    "Vergi Matrahç  " LINE 17 POSITION 53 LOW
              CONTROL CONTROL-VALUE
	    "Tasarruf       " LINE 18 POSITION 53 LOW
	      CONTROL CONTROL-VALUE
	    "Emekli Sandçßç " LINE 19 POSITION 53 LOW
               CONTROL CONTROL-VALUE.
       H-CUMA.
       H-KMA.
	   PERFORM H-EKRAN.           PERFORM H-EMA.
       H-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY
	    " Gelir Vergisi Matrahç dÅzeltme.                        
      -"           " LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY
	    " Tasarruf Kesinti dÅzeltme.                               "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY 
	    " Emekli Sandçßç Kiüi ve Kurum Kesinti dÅzeltme.      
      -"       " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       H-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
	     GO H-AMA.
       H-AMA.
	   IF YO = 53 GO H-CMA.
	   IF YO = 52 GO H-DMA.
	   IF YO = 13 GO H-BMA.
	   IF YO = 27 MOVE 0 TO YO   GO SIL-G.
	   IF KK = 22 GO SON.
       H-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECY(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK > 2 MOVE 1 TO KK         PERFORM H-EMA
	      ELSE    ADD 1 TO KK         PERFORM H-EMA.
	   GO H-Z1MA.
       H-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECY(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 3 TO KK           PERFORM H-EMA
	      ELSE   SUBTRACT 1 FROM KK     PERFORM H-EMA.
	   GO H-Z1MA.
       H-BMA.
	   IF KK = 1 GO H-VERGI.
	   IF KK = 2 GO H-TAS.
	   IF KK = 3 GO H-EMEK.
      *    IF KK = 3 GO BANKA.
      *    IF KK = 4 GO ILKSAN.
       H-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECY(KK) LINE K1 POSITION 53 REVERSE 
		  CONTROL CONTROL-VALUE.
       H-EKRAN.
	   MOVE "Vergi Matrahç  " to SECY(1).
	   MOVE "Tasarruf       " to SECY(2).
	   MOVE "Emekli Sandçßç " to SECY(3).
       H-TAS.
	   CALL "HATA-TAS".           CANCEL "HATA-TAS".
	   MOVE 12 TO K2.             PERFORM AL1 THRU K.
	   GO HATA.
       H-VERGI.
	   CALL "HATA-VER".           CANCEL "HATA-VER".
	   MOVE 12 TO K2.             PERFORM AL1 THRU K.
	   GO HATA.
       H-EMEK.
	   CALL "HATSANDI".           CANCEL "HATSANDI".
	   MOVE 12 TO K2.             PERFORM AL1 THRU K.
	   GO HATA.

       YOL.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           move 16 TO BAS  MOVE 24 TO ALT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
                   CIZG22 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
                   SAGUST LINE BAS POSITION 75 CONTROL CONTROL-VALUE
                   SAGALT LINE ALT POSITION 75 CONTROL CONTROL-VALUE
                   SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
                   CIZG22 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM YOL1 VARYING SAT FROM 17 BY 1 UNTIL SAT = ALT.
	   GO YO-EKRAN.
       YOL1.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 75 CONTROL CONTROL-VALUE.
       YO-EKRAN.
	   move " Geáici Gîrev Yollußu "  TO SECYOL(1).
	   move " SÅrekli Gîrev Yollußu"  TO SECYOL(2).
	   move " Maaü Nakil Bildirimi "  TO SECYOL(3).
	   move " Kademe Terfi Formu   "  TO SECYOL(4).
	   move " Derece Terfi Formu   "  TO SECYOL(5).
	   move " Gîrev Yeri Belgesi   "  TO SECYOL(6).
	   move " Hasta Sevk Kaßçdç    "  TO SECYOL(7).
       YOST.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY
	     SECYOL(1) LINE 17 POSITION 53 LOW CONTROL CONTROL-VALUE
	     SECYOL(2) LINE 18 POSITION 53 LOW CONTROL CONTROL-VALUE
	     SECYOL(3) LINE 19 POSITION 53 LOW CONTROL CONTROL-VALUE
             SECYOL(4) LINE 20 POSITION 53 LOW CONTROL CONTROL-VALUE 
             SECYOL(5) LINE 21 POSITION 53 LOW CONTROL CONTROL-VALUE  
             SECYOL(6) LINE 22 POSITION 53 LOW CONTROL CONTROL-VALUE
             SECYOL(7) LINE 23 POSITION 53 LOW CONTROL CONTROL-VALUE.
       YO-CUMA.
       YO-KMA.
	   PERFORM YO-EKRAN.    PERFORM YO-EMA.
       YO-Z1MA.
	   IF KK = 1 DISPLAY
	    "  Geáici Gîrev Yollußu. Yazçcç DîkÅmÅ Hazçrlama          "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY
	    " SÅrekli Gîrev Yollußu. Yazçcç DîkÅmÅ Hazçrlama          "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY
	    "  Maaü Nakil Bildirimi Yazçcç DîkÅmÅ Hazçrlama           "
               LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY
	    "  Kademe Terfi Formu Yazçcç DîkÅmÅ Hazçrlama             "
               LINE 25 POSITION 1 LOW.
	   IF KK = 5 DISPLAY
	    "  Derece Terfi Formu Yazçcç DîkÅmÅ Hazçrlama             "
               LINE 25 POSITION 1 LOW.
	   IF KK = 6 DISPLAY
            "  Gîrev Yeri Belgesi Hazçrlama.                         "
               LINE 25 POSITION 1 LOW.
	   IF KK = 7 DISPLAY
            "  Hasta Sevk Kaßçdç Hazçrlama.                          "
               LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       YO-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO YO-AMA.
       YO-AMA.
           IF YO = 53 GO yo-CMA.
           IF YO = 52 GO yo-DMA.
	   IF YO = 10 GO YO-CMA.
	   IF YO = 14 GO YO-DMA.
	   IF YO = 13 GO YO-BMA.
	   IF YO = 27 MOVE 0 TO YO   GO SIL-G.

	   IF KK = 22 GO SON.

       YO-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECYOL(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
           IF KK > 6 MOVE 1 TO KK           PERFORM YO-EMA
	       ELSE  ADD 1 TO KK            PERFORM YO-EMA.
	   GO YO-Z1MA.
       YO-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECYOL(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
           IF KK < 2 MOVE 7 TO KK            PERFORM YO-EMA
              ELSE   SUBTRACT 1 FROM KK      PERFORM YO-EMA.
	   GO YO-Z1MA.
       YO-BMA.
	   IF KK = 1 GO YOLLUK.
	   IF KK = 2 GO SYOLLUK.
	   IF KK = 3 GO MNAKIL.
           IF KK = 4 GO TERFIDOK.
           IF KK = 5 GO DERTERF.
           IF KK = 6 GO GOREVYER.
           IF KK = 7 GO hasta.
       YO-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECYOL(KK) LINE K1 POSITION 53 REVERSE 
		  CONTROL CONTROL-VALUE.
       YOLLUK.
           IF DEMO = 1  GO YOL.
	   CALL "GY".          CANCEL "GY".
	   MOVE 15 TO K.       PERFORM AL1 THRU K.
           GO YOL.
       SYOLLUK.
           IF DEMO = 1  GO YOL.
	   CALL "SYOL".        CANCEL "SYOL".
	   MOVE 15 TO K.       PERFORM AL1 THRU K.
           GO YOL.
       MNAKIL.
           IF DEMO = 1  GO YOL.
	   CALL "MN".          CANCEL "MN".
	   MOVE 15 TO K.       PERFORM AL1 THRU K.
	   GO YOL.

       TERFIDOK.
           IF DEMO = 1  GO YOL.
	   CALL "KADTERF".     CANCEL "KADTERF".
	   MOVE 15 TO K.       PERFORM AL1 THRU K.
	   GO YOL.
       DERTERF.
           IF DEMO = 1  GO YOL.
	   CALL "DERTERF".     CANCEL "DERTERF".
	   MOVE 15 TO K.       PERFORM AL1 THRU K.
	   GO YOL.

       GOREVYER.
	   CALL "GOREVYER".    CANCEL "GOREVYER".
	   MOVE 15 TO K.       PERFORM AL1 THRU K.
	   GO YOL.
       HASTA.
	   CALL "HASTAs".      CANCEL "HASTAs".
	   MOVE 15 TO K.       PERFORM AL1 THRU K.
	   GO YOL.

      *
      *             BANKA DòSKETò
      *
       B-DISKET.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
	   MOVE COLOR-NAME (4) TO FOREGROUND-COLOR.
           move 17 TO BAS  MOVE 22 TO ALT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
                     CIZ2 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
                   SAGUST LINE BAS POSITION 64 CONTROL CONTROL-VALUE
                   SAGALT LINE ALT POSITION 64 CONTROL CONTROL-VALUE
                   SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
                     CIZ2 LINE ALT POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM CIZA12 VARYING SAT FROM 18 BY 1 UNTIL SAT = ALT.
	   GO GOST.
       CIZA12.
	   DISPLAY GRF5A LINE SAT POSITION 52 CONTROL CONTROL-VALUE
                   GRF5A LINE SAT POSITION 64 CONTROL CONTROL-VALUE.
       GOST.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY
	    "òü Bankasç " LINE 18 POSITION 53 LOW CONTROL CONTROL-VALUE
	    "òü Bankasç2" LINE 19 POSITION 53 LOW CONTROL CONTROL-VALUE
	    "PamukBank  " LINE 20 POSITION 53 LOW CONTROL CONTROL-VALUE
	    "VakçfBank  " LINE 21 POSITION 53 LOW CONTROL CONTROL-VALUE.
       G-KMA.
	   PERFORM G-EKRAN.    PERFORM G-EMA.
       G-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
 	   IF KK = 1 DISPLAY
	    "  òü Bankasç iáin Banka Disketi   .                       "
	       LINE 25 POSITION 1 LOW.
 	   IF KK = 2 DISPLAY
	    "  Eski òü Bankasç iáin Banka Disketi   .                  "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY
            "  Emlak Bankasç iáin Disket   .                           "
               LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY
            "  Vakçflar Bankasç iáin Disket   .                        "
               LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       G-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO G-AMA.
       G-AMA.
           IF YO = 53 GO G-CMA.
           IF YO = 52 GO G-DMA.
	   IF YO = 10 GO G-CMA.
	   IF YO = 14 GO G-DMA.
	   IF YO = 13 GO G-BMA.
	   IF YO = 27  MOVE 0 TO YO  GO SIL-G.
	   IF KK = 22 GO SON.
       G-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 LOW
                            CONTROL CONTROL-VALUE.
	   IF KK > 3 MOVE 1 TO KK           PERFORM G-EMA
	       ELSE
                     ADD 1 TO KK            PERFORM G-EMA.
	   GO G-Z1MA.
       G-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 4 TO KK	     PERFORM G-EMA
	      ELSE
		     SUBTRACT 1 FROM KK      PERFORM G-EMA.
	   GO G-Z1MA.
       G-BMA.
	   IF KK = 1 GO B-DISK.
	   IF KK = 2 GO ESKI-IS.
	   IF KK = 3 GO EK-B-DISK.
	   IF KK = 4 GO VAKIF-DISK.
      *    IF KK = 3 GO BANKA.
      *    IF KK = 4 GO ILKSAN.
       G-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
      *    COMPUTE K1 = KK + 20.
      *    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
      *    DISPLAY SECA(KK) LINE K1 POSITION 63 REVERSE 
      *           CONTROL CONTROL-VALUE.
       G-EKRAN.
	   move "òü Bankasç "  TO SECA(1).
	   move "òü Bankasç2"  TO SECA(2).
	   move "PamukBank  "  TO SECA(3).
	   move "VakçfBank  "  TO SECA(4).
       B-DISK.
	   CALL "DISKE-IS"         CANCEL "DISKE-IS".
	   MOVE 13 TO K.
	   PERFORM AL1 THRU K.  
	   GO B-DISKET.
       ESKI-IS.
	   CALL "ESKI-IS"         CANCEL "ESKI-IS".
	   MOVE 13 TO K.
	   PERFORM AL1 THRU K.  
	   GO B-DISKET.
       EK-B-DISK.
	   CALL "DISK-PAM".        CANCEL "DISK-PAM".
	   MOVE 13 TO K.
	   PERFORM AL1 THRU K.
	   GO B-DISKET.
       VAKIF-DISK.
	   CALL "VAKIFB".          CANCEL "VAKIFB".
	   MOVE 13 TO K.
	   PERFORM AL1 THRU K.
	   GO B-DISKET.

      *
      *      
      *

       YEDEKLE.
	   CALL "DISK".            CANCEL "DISK".
      *   MOVE 17 TO K.
           GO MENU.
       YEDE.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           move 21 TO BAS   MOVE 24 TO ALT
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE BAS POSITION 52 CONTROL CONTROL-VALUE
               CIZ2 LINE BAS POSITION 53 CONTROL CONTROL-VALUE
             SAGUST LINE BAS POSITION 64 CONTROL CONTROL-VALUE
             SAGALT LINE ALT POSITION 64 CONTROL CONTROL-VALUE
             SOLALT LINE ALT POSITION 52 CONTROL CONTROL-VALUE
               CIZ2 LINE ALT POSITION 53 CONTROL CONTROL-VALUE.
	   PERFORM D-CIZA12 VARYING SAT FROM 22 BY 1 UNTIL SAT = ALT.
	   GO D-GOST.
       D-CIZA12.
	   DISPLAY GRF5A LINE SAT POSITION 52
                   CONTROL CONTROL-VALUE
             GRF5A LINE SAT POSITION 64 CONTROL CONTROL-VALUE.
       D-GOST.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY
             "Hard Diske " LINE 22 POSITION 53 LOW
		 CONTROL CONTROL-VALUE
             "Diskete    " LINE 23 POSITION 53 LOW
		 CONTROL CONTROL-VALUE.
       D-CUMA.
	   move "Hard Diske "  TO SECA(1).
	   move "Diskete    "  TO SECA(2).
      *   MOVE 1 TO KK.
       D-KMA.
	   PERFORM D-EKRAN.             PERFORM D-EMA.
       D-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY 
	    " Hard Diske Bilgileri Yedekleme.         
      -"            " LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY 
	    " Diskete Bilgileri Yedekleme. 
      -"            " LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + BAS.
       D-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
                  GO D-AMA.
       D-AMA.
           IF YO = 53 GO d-CMA.
           IF YO = 52 GO d-DMA.
	   IF YO = 10 GO D-CMA.
	   IF YO = 14 GO D-DMA.
	   IF YO = 13 GO D-BMA.
	   IF YO = 27 MOVE 0 TO YO GO SIL-G.
	   IF KK = 22 GO SON.
       D-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 LOW
                   CONTROL CONTROL-VALUE.
	   IF KK > 1 MOVE 1 TO KK           PERFORM D-EMA
	       ELSE
		     ADD 1 TO KK            PERFORM D-EMA.
	   GO D-Z1MA.
       D-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 LOW
                    CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 2 TO KK                 PERFORM D-EMA
	      ELSE
		     SUBTRACT 1 FROM KK           PERFORM D-EMA.
	   GO D-Z1MA.
       D-BMA.
	   IF KK = 1 GO DISK.
	   IF KK = 2 GO DISKET.
      *    IF KK = 3 GO BANKA.
      *    IF KK = 4 GO ILKSAN.
       D-EMA.
	   COMPUTE K1 = KK + BAS.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECA(KK) LINE K1 POSITION 53 REVERSE 
                   CONTROL CONTROL-VALUE.
      *    COMPUTE K1 = KK + 20.
      *    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
      *    DISPLAY SECA(KK) LINE K1 POSITION 53 REVERSE 
      *           CONTROL CONTROL-VALUE.
       D-EKRAN.
	   move "Hard Diske "  TO SECA(1).
	   move "Diskete    "  TO SECA(2).
       DISK.
	   CALL "DISK".            CANCEL "DISK".
	   MOVE 17 TO K.           PERFORM AL1 THRU K.
           GO YEDEKLE.
       DISKET.
	   CALL "DISKET".          CANCEL "DISKET".
	   MOVE 17 TO K.	   PERFORM AL1 THRU K.
           GO YEDEKLE.

      *
      *      emekli sandçßç
      *
       EMEK.
	   DISPLAY SEC(K) LINE K1 POSITION 27 REVERSE
           MOVE   18 to BAS    move   22 to alt
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY SOLUST LINE bas POSITION 52
                   CONTROL CONTROL-VALUE
               CIZ4 LINE bas POSITION 53 CONTROL CONTROL-VALUE
             SAGUST LINE bas POSITION 67 CONTROL CONTROL-VALUE
             SAGALT LINE alt POSITION 67 CONTROL CONTROL-VALUE
             SOLALT LINE alt POSITION 52 CONTROL CONTROL-VALUE
               CIZ4 LINE alt POSITION 53 CONTROL CONTROL-VALUE
	   PERFORM E-CIZ VARYING SAT FROM 19 BY 1 UNTIL SAT = alt.
	   GO EGOST.
       E-CIZ.
	   DISPLAY GRF5A LINE SAT POSITION 52 
		 CONTROL CONTROL-VALUE
 	    GRF5A LINE SAT POSITION 67 CONTROL CONTROL-VALUE.
       EGOST.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
	   DISPLAY
             "Em-San Aylçk " LINE 19 POSITION 53 LOW
		 CONTROL CONTROL-VALUE
             "Em-San Yçllçk" LINE 20 POSITION 53 LOW
		 CONTROL CONTROL-VALUE
             "Em-San òcmal " LINE 21 POSITION 53 LOW
		 CONTROL CONTROL-VALUE.
       
       E-CUMA.
           perform E-EKRAN.
       E-KMA.
      *    PERFORM E-EKRAN.
	   PERFORM E-EMA.
       E-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY 
            " Emekli Sandçßç Aylçk Kesinti Listesi .                   "
	       LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY " Emekli Sandçßç Yçllçk òcmali.           "
               LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY " Emekli Sandçßç Aylçk òcmali.           "
               LINE 25 POSITION 1 LOW.
	   COMPUTE K1 = KK + bas.
       E-Z2MA.
	   ACCEPT AL LINE 24 POSITION 79 OFF NO BEEP ON EXCEPTION YO
	     GO E-AMA.
       E-AMA.
           IF YO = 53 GO E-CMA.
           IF YO = 52 GO E-DMA.
	   IF YO = 10 GO E-CMA.
	   IF YO = 14 GO E-DMA.
	   IF YO = 13 GO E-BMA.
	   IF YO = 27 MOVE 0 TO YO GO SIL-G.
	   IF KK = 22 GO SON.
       E-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECN(KK) LINE K1 POSITION 53 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK > 2 MOVE 1 TO KK           PERFORM E-EMA
	       ELSE   ADD 1 TO KK             PERFORM E-EMA.
	   GO E-Z1MA.
       E-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
	   DISPLAY SECN(KK) LINE K1 POSITION 53 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 3 TO KK                 PERFORM E-EMA
	      ELSE
		     SUBTRACT 1 FROM KK           PERFORM E-EMA.
	   GO E-Z1MA.
       E-BMA.
	   IF KK = 1 GO EM-SAHIS.
	   IF KK = 2 GO EM-YILLIK.
	   IF KK = 3 GO EM-ICMAL.
       E-EMA.
	   COMPUTE K1 = KK + bas.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
	   DISPLAY SECN(KK) LINE K1 POSITION 53 REVERSE 
		  CONTROL CONTROL-VALUE.
       E-EKRAN.
	   move "Em-San Aylçk "  TO SECN(1).
	   move "Em-San Yçllçk"  TO SECN(2).
	   move "Em-San òcmal "  TO SECN(3).
       EM-SAHIS.
	   CALL "EM-SAHIS".           CANCEL "EM-SAHIS".
	   MOVE 14 TO K.
	   PERFORM AL1 THRU K.
	   GO EMEK.
       EM-YILLIK.
	   CALL "EMEK".            CANCEL "EMEK".
	   MOVE 14 TO K.
	   PERFORM AL1 THRU K.
	   GO EMEK.
       EM-ICMAL.
	   CALL "EM-ICMAL".           CANCEL "EM-ICMAL".
	   MOVE 14 TO K.
	   PERFORM AL1 THRU K.
	   GO EMEK.

       NAKIT.
	   DISPLAY SEC(K) LINE K1 POSITION 27 LOW.
	   MOVE COLOR-NAME (6) TO FOREGROUND-COLOR.
           DISPLAY SOLUST LINE 19 POSITION 52 
	           CONTROL CONTROL-VALUE
             CIZ21 LINE 19 POSITION 53  CONTROL CONTROL-VALUE
            SAGUST LINE 19 POSITION 66  CONTROL CONTROL-VALUE
            SAGALT LINE 24 POSITION 66  CONTROL CONTROL-VALUE
            SOLALT LINE 24 POSITION 52  CONTROL CONTROL-VALUE
             CIZ21 LINE 24 POSITION 53 CONTROL CONTROL-VALUE
           PERFORM N-CIZ VARYING SAT FROM 20 BY 1 UNTIL SAT = 24.
	   GO N-GOST.
       N-CIZ.
           DISPLAY GRF5A LINE SAT POSITION 52 
	           CONTROL CONTROL-VALUE
            GRF5A LINE SAT POSITION 66 CONTROL CONTROL-VALUE.
       N-GOST.
	   MOVE COLOR-NAME (8) TO FOREGROUND-COLOR.
           DISPLAY "Maaü Nakit   " LINE 20 POSITION 53 LOW
	           CONTROL CONTROL-VALUE
                   "Ek Ders Nakit" LINE 21 POSITION 53 LOW
	           CONTROL CONTROL-VALUE
                   "ôzel Nakit   " LINE 22 POSITION 53 LOW
	           CONTROL CONTROL-VALUE
                   "Fark Nakit   " LINE 23 POSITION 53 LOW
	           CONTROL CONTROL-VALUE.
       N-CUMA.
	   MOVE "Maaü Nakit "   TO SECN(1).
	   MOVE "Ek Ders Nakit" TO SECN(2).
	   MOVE "ôzel Nakit   " TO SECN(3).
	   MOVE "Fark Nakit   " TO SECN(4).
       N-KMA.
	   PERFORM N-EKRAN.           PERFORM N-EMA.
       N-Z1MA.
      *    DISPLAY " " LINE 25 POSITION 1 ERASE eos.
	   IF KK = 1 DISPLAY
	    "  Maaü iáin NAKòT Evrakç.        
      -"              " LINE 25 POSITION 1 LOW.
	   IF KK = 2 DISPLAY 
	    "  Ek Ders iáin NAKòT Evrakç.         
      -"              " LINE 25 POSITION 1 LOW.
	   IF KK = 3 DISPLAY 
	    "  òlaá Bedeli, Yolluk vs.iáin NAKòT Evrakç.           
      -"              " LINE 25 POSITION 1 LOW.
	   IF KK = 4 DISPLAY 
	    "  Farm Maaü iáin Nakit Alma.                          
      -"              " LINE 25 POSITION 1 LOW.
           COMPUTE K1 = KK + 19.
       N-Z2MA.
           ACCEPT AL LINE 25 POSITION 78 OFF NO BEEP ON EXCEPTION YO
                  GO N-AMA.
       N-AMA.
           IF YO = 53 GO N-CMA.
           IF YO = 52 GO N-DMA.
	   IF YO = 10 GO N-CMA.
	   IF YO = 14 GO N-DMA.
	   IF YO = 13 GO N-BMA.
	   IF YO = 27 MOVE 0 TO YO GO SIL-G.
	   IF KK = 22 GO SON.
       N-CMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY SECN(KK) LINE K1 POSITION 53 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK > 3 MOVE 1 TO KK                  PERFORM N-EMA
	       ELSE
		     ADD 1 TO KK                   PERFORM N-EMA.
	   GO N-Z1MA.
       N-DMA.
	   MOVE COLOR-NAME(8) TO FOREGROUND-COLOR.
           DISPLAY SECN(KK) LINE K1 POSITION 53 LOW
		  CONTROL CONTROL-VALUE.
	   IF KK < 2 MOVE 4 TO KK                 PERFORM N-EMA
                  ELSE
		     SUBTRACT 1 FROM KK           PERFORM N-EMA.
	   GO N-Z1MA.
       N-BMA.
	   IF KK = 1 GO N-NAK1.
	   IF KK = 2 GO N-NAK2.
	   IF KK = 3 GO N-NAK3.
	   IF KK = 4 GO F-NAK.
       N-EMA.
           COMPUTE K1 = KK + 19.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
           DISPLAY SECN(KK) LINE K1 POSITION 53 REVERSE
		  CONTROL CONTROL-VALUE.
      *    COMPUTE K1 = KK + 21.
      *    MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
      *    DISPLAY SECN(KK) LINE K1 POSITION 63 REVERSE 
      *           CONTROL CONTROL-VALUE.
       N-EKRAN.
	   MOVE "Maaü Nakit   "  TO SECN(1).
	   MOVE "Ek Ders Nakit"  TO SECN(2).
	   MOVE "ôzel Nakit   "  TO SECN(3).
	   MOVE "Fark Nakit   "  TO SECN(4).
       N-NAK1.
	   CALL "NAKIT".           CANCEL "NAKIT".
	   PERFORM AL1 THRU K.     GO NAKIT.
       N-NAK2.
	   CALL "DNAKIT".          CANCEL "DNAKIT".
	   PERFORM AL1 THRU K.     GO NAKIT.
       N-NAK3.
           IF DEMO = 1 GO BIM2.
	   CALL "oNAKIT".           CANCEL "ONAKIT".
	   PERFORM AL1 THRU K.      GO NAKIT.

       F-NAK.
           IF DEMO = 1  GO BIM2.
	   CALL "FNAKIT".           CANCEL "FNAKIT".
      *    MOVE 12 TO K.
	   PERFORM AL1 THRU K.    
	   GO NAKIT.

       SIL.   
	   MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
	   PERFORM SIL1 VARYING SAT FROM 5 BY 1 UNTIL SAT = 25.
	   GO K.
       SIL1.
	   DISPLAY 
	    "                            " LINE SAT POSITION 52 LOW
	      CONTROL CONTROL-VALUE.

       SIL2.   
	   MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
	   PERFORM SIL3 VARYING SAT FROM 6 BY 1 UNTIL SAT = 24.
	   GO K.
       SIL3.
	   DISPLAY "                             " 
		LINE SAT POSITION 52 LOW
	      CONTROL CONTROL-VALUE.
       SIL-G.   
	   MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
	   PERFORM SIL11 VARYING SAT FROM 11 BY 1 UNTIL SAT = 26.
      *    MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
	   GO K.
       SIL11.
	   DISPLAY "                             " 
                   LINE SAT POSITION 52 LOW.

       SIL-T.
	   PERFORM SIL1-T VARYING SAT FROM 8 BY 1 UNTIL SAT = 15.
	   MOVE COLOR-NAME(5) TO FOREGROUND-COLOR.
       SIL1-T.
	   DISPLAY 
 	    "                  " LINE SAT POSITION 64 LOW
		   CONTROL CONTROL-VALUE.

       MENU-AL.
	   MOVE COLOR-NAME(4) TO FOREGROUND-COLOR.
	   MOVE COLOR-NAME(7) TO BACKGROUND-COLOR.
      *----------------------------------------------------------------
	   DISPLAY " " LINE 2 POSITION 1 ERASE  CONTROL CONTROL-VALUE
             "                      Memur Bordro 2003  "
              LINE 2 POSITION 40 REVERSE
             " KURUM TöR SEÄME                        "
              LINE 2 POSITION 1 REVERSE
	    "  Kurum TÅr Seá :"      LINE 14 POSITION 17 REVERSE
	    "Kesinti Adç Yaz :"      LINE 15 POSITION 17 REVERSE
	   MOVE 1 TO MENU-NO.
	   OPEN INPUT MENU.
	   IF HA = "35"  DISPLAY
		" MenÅ Dosya yok.  Programcçnçza Baüvurunuz. "
		LINE 25 POSITION 10 REVERSE BLINK
		ACCEPT CEV LINE 25 POSITION 55
			CLOSE MENU OPEN OUTPUT MENU 
			CLOSE MENU OPEN I-O    MENU  close MENU  GO M1.
	   READ MENU RECORD KEY MENU-NO INVALID KEY  CLOSE MENU  GO M1.
           CLOSE MENU.
       M1.
           DISPLAY "1_ Genálik-Spor, 2_ Genel, 3_ Okul, 4_ Adliye  " 
             LINE 18 POSITION 19 low.
          ACCEPT MENU1 LINE 14 POSITION 35 NO BEEP UPDATE
            ON EXCEPTION YO
             MOVE 3 TO K   PERFORM AL1 THRU K
             GO GENEL.
       M2.
	   IF MENU1 = "3       " AND MENU2 = SPACES
              MOVE "òLK-SAN BORÄ" TO MENU2.
	   IF MENU2 = SPACES   MOVE "Kesinti Yaz " TO MENU2.
	   DISPLAY " " LINE 18 ERASE EOS
           ACCEPT MENU2 LINE 15 POSITION 35 NO BEEP UPDATE
                  ON EXCEPTION YO GO M1.
	   MOVE 1 TO MENU-NO.
	   OPEN I-O MENU.
	   WRITE MENU-KAYIT INVALID KEY REWRITE MENU-KAYIT.
	   CLOSE MENU.

           MOVE 3 TO K.
           PERFORM AL1 THRU K.    
           GO GENEL.
      *     GO SIFRE1.

       KUR-1.
           CALL "ME-KES"   CANCEL "ME-KES".
           MOVE 1 TO K     MOVE 0 TO YO    GO A.
       BASLIK-1.
           CALL "SIF"      CANCEL "SIF".
           MOVE 0 TO YO    MOVE 3 TO K.
           PERFORM AL1 THRU K.             GO GENEL.
       SONN.
	   MOVE COLOR-NAME(8) TO BACKGROUND-COLOR.
	   MOVE COLOR-NAME(6) TO FOREGROUND-COLOR.
	   DISPLAY " " LINE 1 ERASE
            "        Programdan Äçkçlçyor.      "
             LINE 6 POSITION 30 blink CONTROL CONTROL-VALUE
            "<Enter> Äçk, <Esc> Aman Dur Yapma "
             LINE 7 POSITION 30 CONTROL CONTROL-VALUE
	   ACCEPT CEV LINE 25 POSITION 75 NO BEEP UPDATE
             ON EXCEPTION YO GO AL1.
       SON.
           CALL "GEC2"  CANCEL "GEC2".
	   OPEN OUTPUT IN-TAPE ENDLESS.	   CLOSE IN-TAPE ENDLESS.
       BASL.
           OPEN I-O BASLIK.
           MOVE 1 TO BAS-KEY
      *     READ BASLIK RECORD KEY BAS-KEY
      *    ACCEPT KL LINE 23 POSITION 1 UPDATE REVERSE.
           MOVE 0 TO KL.
           WRITE BASLIK-KAY INVALID KEY REWRITE BASLIK-KAY.
           CLOSE BASLIK.
           MOVE COLOR-NAME (8) TO BACKGROUND-COLOR.
      	   MOVE COLOR-NAME (6) TO FOREGROUND-COLOR
	   DISPLAY " " LINE 1 ERASE  CONTROL CONTROL-VALUE
            "Bilgi YAZILIM Bilgisayar Program Yazçlçm Hizmetleri ≥
      -"www.BilgiYAZILIM.com " LINE 3 POSITION 1
            "Ançttepe M. Onur S. 62/12     06570  Maltepe/ANKARA ≥
      -"                    " LINE 4 POSITION 1
            "Tel : (0312) 230 23 32, Fax: 231 24 53, C.Tel : 0542- 214 0
      -"5 38 " LINE 5 POSITION 1 
            "C.Tel: 0533-764 50 77, 0522-215 21 00  " LINE 6 POSITION 1
	    "e-mail : hasanturan1@yahoo.com,    sokebil@isnet.net.tr "
               LINE 8 POSITION 1 
      *       "TÅm haklarç Saklçdçr.   " LINE 12 POSITION 10
             " Detaylç òsteklerinizi Fax veya e-mail ile Bildirebilirsin
      -"iz.        " LINE 14 POSITION 2
            "Bize telefonla ulaüamçyorsançz Fax veya e-maal gînderin, bi
      -"z sizi arçyalçm. " LINE 10 POSITION 2
              "      òyi GÅnler  òyi Äalçümalar .      "
                LINE 17 POSITION 10 
             "*   Yedekleme Yapmayç Unutmayçnçz  *"
               LINE 19 POSITION 15  BLINK
      *      " Yedekleme iáin YEDEK yazçp enter'a Dokunun.     "
      *        LINE 20 POSITION 5 .
           MOVE COLOR-NAME (4) TO BACKGROUND-COLOR.
      *   DISPLAY "  Bilgi YAZILIM            www.BilgiYazilim.com  " 
      *          LINE 1 POSITION 9  CONTROL CONTROL-VALUE

	   DISPLAY 
            "Bilgi YAZILIM " LINE 3 POSITION 1 CONTROL CONTROL-VALUE
            "Genel bakçm iáin BAKIM1 Yazçp enter' a Dokunun.  "
               LINE 21 POSITION 7   
            "Haftada en az 1-2 kez Yedekleme Yapçnçz."
               LINE 22 POSITION 7   
            "Yedekleme iáin Komut satçrçna YEDEK yazçp ENTER'a Dokunun."
               LINE 23 POSITION 7   
            "Yedekleme Disketlerini fazla kullanmayçn. 3-4 kez kullançp
      -"arüive alçn. " LINE 24 POSITION 7
	   DISPLAY " " LINE 24 POSITION 1 CONTROL CONTROL-VALUE.
	   STOP RUN.
       SON1.
           DISPLAY "  " LINE 1 ERASE
           " Bilgi YAZILIM  Bilgisayar Program Yazçlçm Hizmetleri "
             LINE 6 POSITION 10 LOW
           " Ançttepe M. Onur S. 62/12      06570   Maltepe / ANKARA "
             LINE 7 POSITION 10 LOW
             "  Tel : 0312 230 23 32 " LINE 10 POSITION 20 LOW
                                      CONTROL CONTROL-VALUE
             "  Fax : 0312 231 24 53 " LINE 11 POSITION 20 LOW
                                      CONTROL CONTROL-VALUE
             "C.Tel : 0522 215 21 00  " LINE 12 POSITION 20
                                      CONTROL CONTROL-VALUE
             "        0533 764 50 77  " LINE 13 POSITION 20
                                      CONTROL CONTROL-VALUE
             "        0542 214 05 38 " LINE 14 POSITION 20 LOW
                                      CONTROL CONTROL-VALUE
             " TÅm haklarç Saklçdçr. " LINE 16 POSITION 20 LOW
             " òzinsiz Baüka bir bilgisayara kopyalanamaz. "
                 LINE 17 POSITION 20 LOW
             "*** Yetkisiz Kullançm. ûifre òsteyiniz.  ***"
	       LINE 20 POSITION 2 LOW BLINK.
	   STOP RUN.
