     H OPTION(*NODEBUGIO)
     FNASABAH   UF A E           K DISK
     FNSBPSCD   IF   E           K DISK
     F*TABLOG    IF A E             DISK
     F*TABNAS    IF A E           K DISK
     FTBNSB8FM  CF   E             WORKSTN
     F                                     SFILE(SFLL:D_RRN)
     F                                     SFILE(wdwpl:d_wdrrn)
      *
     D                SDS
     D  PGM                    1     10
     D  USROPR               254    263
      * DEFINE DUMMY FIELD
     D D_RRN           S              4  0
     D D_PAGESFL       S              4  0 INZ(0012)
     D D_PGUP          S             13  0
     D D_PGDN          S             13  0
     D d_wdrrn         s              4  0
      *
      * Define untuk switching data Old
     d o_acnm          s                   like(ACCTNU)
     d o_snam          s                   like(CUSTNA)
     d o_cdrg          s                   like(TACDRG)
     d o_adr1          s                   like(ADDRES)
     d o_kdps          s                   like(PSCODE)
     d o_gndr          s                   like(GENDER)
     d o_hpno          s                   like(PHONE)
     d o_prcd          s                   like(INDPST)
      *
      *******************************************************
      **           MAIN PROGRAM
      *******************************************************
     C                   EVAL      PGMNAM = PGM
     C     RFSHTAG       TAG
     C     *LOVAL        SETLL     NASABAH
     C                   EXSR      $BLDSFL
     C                   DOW       *IN03 = *OFF
      *
     C                   IF        *IN12 = *ON
     C                   EVAL      *IN12 = *OFF
     C                   GOTO      RFSHTAG
     C                   ENDIF
      *
     C                   WRITE     SFLFTR
     C                   EXFMT     SFLC
      *
     C                   Exsr      $option
      *
     C                   EXSR      $FUNCTION
     C                   ENDDO
      *
     C                   EVAL      *INLR = *ON
      ****************************************************
      **    BUILD SUBFILE
      ****************************************************
     C     $BLDSFL       BEGSR
      *
     C                   EXSR      $CLRSFL
     C                   EXSR      $LOADSFL
      *
     C                   ENDSR
      ****************************************************
      **    CLEAR SUBFILE
      ****************************************************
     C     $CLRSFL       BEGSR
      *
     C                   EVAL      *IN75 = *ON
     C                   WRITE     SFLC
     C                   EVAL      *IN75 = *OFF
      *
     C                   ENDSR
      ****************************************************
      **    LOAD SUBFILE
      ****************************************************
     C     $LOADSFL      BEGSR
      *
     C                   EVAL      D_RRN = 0
     C                   READ      NASABAH
     C                   DOW       NOT %EOF
      *
     C*                  EVAL      D_RRN += 1
     C                   EVAL      D_RRN = D_RRN + 1
      *
     C                   EVAL      A@CTNU = ACCTNU
     C                   EVAL      C@STNA = CUSTNA
     C                   EVAL      A@DRES = ADDRES
     C                   EVAL      P@ONE  = PHONE
     C                   WRITE     SFLL
      *
     C                   IF        D_RRN = D_PAGESFL
     c                   EVAL      D_PGDN = ACCTNU
     C                   LEAVE
     C                   ELSEIF    D_RRN = 1
     C                   EVAL      D_PGUP = ACCTNU
     C                   ENDIF
      *
     C                   READ      NASABAH
     C                   ENDDO
      *
     C                   IF        D_RRN = 0
     C                   EVAL      *IN76 = *ON
     C                   ELSE
     C                   EVAL      *IN76 = *OFF
     C                   ENDIF
      *
     C                   READ      NASABAH
     C                   IF        NOT %EOF
     C                   EVAL      *IN77 = *ON
     C                   ELSE
     C                   EVAL      *IN77 = *OFF
     C                   ENDIF
      *
     C*                  WRITE     SFLFTR
     C*                  EXFMT     SFLC
      *
     C                   ENDSR
      ********************************************************
      **    SUB ROUTINE FUNCTION
      ********************************************************
     C     $FUNCTION     BEGSR
      *
     C                   SELECT
     C                   WHEN      *IN05 = *ON
     C     *LOVAL        SETLL     NASABAH
     C                   EXSR      $BLDSFL
     C                   WHEN      *IN06 = *ON
     C                   EXSR      $ADD
     C                   WHEN      *IN50 = *ON
     C                   EVAL      *IN50 = *OFF
     C                   IF        NOT %EOF
     C     D_PGDN        SETGT     NASABAH
     C                   EXSR      $BLDSFL
     C                   ENDIF
     C                   WHEN      *IN51 = *ON
     C                   EVAL      *IN51 = *OFF
     C                   EXSR      $PAGEUP
     C     D_PGUP        SETLL     NASABAH
     C                   EXSR      $BLDSFL
     c                   WHEN      A@CTNU <> *ZERO
     c     A@CTNU        SETLL     NASABAH
     C                   EVAL      A@CTNU = *ZERO
     C                   EXSR      $BLDSFL
     C                   ENDSL
     C                   ENDSR
      ********************************************************
      **     SUB ROUTINE PAGE UP
      ********************************************************
     C     $PAGEUP       BEGSR
     C                   EVAL      D_RRN = 12
     C     D_PGUP        SETLL     NASABAH
     C                   READP     NASABAH
     C                   DOW       NOT %EOF
     C                   EVAL      D_RRN -= 1
     C                   IF        D_RRN  = 0
     C                   LEAVE
     C                   ENDIF
     C                   READP     NASABAH
     C                   ENDDO
      *
     C                   IF        NOT %EOF(NASABAH) OR D_RRN <> 12
     C                   EVAL      D_PGUP = ACCTNU
     C                   ENDIF
     C                   ENDSR
      *====================================================
      *    Subroutin Add
      *====================================================
     C     $ADD          BEGSR
     * Membersihkan Screen
     C                   CLEAR                   SCRADD
     * Looping agar hanya saat F12 saja yang bisa keluar dari screen Add
     C                   DOW       *IN12  = *OFF
     C                   EVAL      PGMNAM = PGM
     C                   EXFMT     SCRADD
     * Keluar saat F12 di tekan
     C                   IF        *IN12 = *ON
     C*                  EVAL      *IN12 = *OFF
     C                   LEAVE
     C                   ENDIF
     * Validasi data-data yang akan masuk ke PF NSBMAST
     * Cek Account
     C                   IF        A@CTNU = *ZERO
     C                   EVAL      w@msg  = 'Account Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   ITER
     C                   ELSE
     C     A@CTNU        CHAIN     NASABAH
     C                   IF        %FOUND(NASABAH)
     C                   EVAL      w@msg  = 'Account Already Exist'
     C                   EXFMT     wdwmsg
     C                   ITER
     C                   ENDIF
     C                   ENDIF
     * Cek nama
     C                   IF        C@STNA = *blanks
     c                   EVAL      w@msg  = 'Account Name Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 10
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
      *
     * Cek Picklist
     c                   If        *IN01 = *on and FLNAM = 'T@CDRG'
     c                   Exsr      $Picklist
     c                   Iter
     C                   ENDIF
     * Cek Religion Code
     C                   IF        T@CDRG = *blanks
     C                   EVAL      w@msg  = 'Religion Code Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 12
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ELSE
     C*    T@CDRG        CHAIN     NSBPSCD
     C*                  IF        not %found(NSBPSCD)
     C*                  EVAL      w@msg  = 'Religion Code Not Found'
     C*                  EXFMT     wdwmsg
     C*                  ELSE
     C                   EVAL      TA@SRG = TADSRG
     C*                  ENDIF
     C                   ENDIF
     * Cek Addres #1
     C                   IF        A@DRES = *blanks
     C                   EVAL      w@msg  = 'Addres Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 13
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
     * Cek Postal Code
     C                   IF        P@CODE = *zero
     C                   EVAL      w@msg  = 'Postal Code Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 16
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
     * Cek Gender
     C                   IF        G@NDER = *blanks
     C                   EVAL      w@msg  = 'Gender Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 17
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
     * Cek No HP
     C                   IF        P@ONE  = *zero
     C                   EVAL      w@msg  = 'No. Hp Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 18
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
     * Cek Amount Balance
     C                   IF        I@DPST = *zero
     C                   EVAL      w@msg  = 'Amount Balance Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 20
     C                   EVAL      COL    = 34
     C                   ITER
     c                   ENDIF
      * Saat Save data
     C                   IF        *in04  = *on
     C                   EVAL      w@sure = 'N'
     C                   EXFMT     wdsure
     C                   IF        w@sure = 'Y'
     C                   EXSR      $wrtdata
     C                   ENDIF
     C                   ENDIF
     C                   ENDDO
     C                   ENDSR
      *======================================
      * Subroutine Write data ke NSBMAST
      *======================================
     C     $wrtdata      BEGSR
     C                   CLEAR                   NASREC
     C*                  CLEAR                   RECTABL
     C                   EVAL      ACCTNU = A@CTNU
     C                   EVAL      CUSTNA = C@STNA
     C                   EVAL      TACDRG = T@CDRG
     C                   EVAL      ADDRES = A@DRES
     C                   EVAL      PSCODE = P@CODE
     C                   EVAL      GENDER = G@NDER
     C                   EVAL      PHONE  = P@ONE
     C                   EVAL      INDPST = I@DPST
     C                   WRITE     NASREC
      * Write Log
     C*                  EVAL      ACCTNU = 'ADD'
     C*                  EVAL      Tauser = usropr
     C*                  EVAL      Tadate = %dec(%date())
     C*                  EVAL      Tatime = %dec(%time())
     C*                  WRITE     RECTABL
     C                   CLEAR                   scradd
     C                   ENDSR
      *_____________________________________________________
      *         SUBROUTIN PICKLIST
      *_____________________________________________________
     C     $Picklist     BEGSR
     C                   DOW       *IN12 = *OFF
     C                   EXSR      $BLDPL
     C                   READC     WDWPL
     C                   IF        NOT %EOF
     C                   IF        W@OPT = 'X'
     C                   Eval      T@CDRG = w@cdrg
     C                   Eval      TA@SRG = w@dsrg
     C                   Eval      *in12  = *on
     C                   Endif
     C                   Endif
     C                   Enddo
     C                   Eval      *in12  = *off
     C                   Endsr
      *=============================================
      *   Subroutin Build Picklist
      *=============================================
     c     $bldpl        Begsr
      * Clear Subfile picklist
     c                   Eval      *in85 = *on
     c                   Write     Wdwblk
     c                   Write     Wdwplc
     c                   Eval      *in85 = *off
      * Load  Subfile picklist
     c                   Eval      d_wdrrn = 0
     c     *loval        Setll     NSBPSCD
     c                   Read      NSBPSCD
     c                   Dow       Not %eof
     c                   Eval      d_wdrrn += 1
     c                   Eval      W@cdrg   = tacdrg
     c                   Eval      W@dsrg   = tadsrg
     c                   Write     wdwpl
     c                   Read      NSBPSCD
     c                   Enddo
      * Cek d_wdrrn
     c                   If        d_wdrrn  = 0
     c                   Eval      *in86    = *on
     c                   Else
     c                   Eval      *in86    = *off
     c                   Endif
      * Menampilkan more/ bottom
     c                   Read      NSBPSCD
     c                   If        Not %eof
     c                   Eval      *in87 = *on
     c                   Else
     c                   Eval      *in87 = *off
     c                   Endif
      * Tampilkan Window Subfile
      *
     c                   Write     wdwftr
     c                   Exfmt     wdwplc
     c                   Endsr
      *====================================
      *    Subroutine Option
      *====================================
     c     $option       Begsr
      * Cek rrn
     c                   If        d_rrn > 0
     c                   Readc     sfll
     c                   Dow       Not %eof
     c                   Exsr      $swidt
      * Cek Option
     c                   Select
     c                   When      Optsfl = '2'
     c                   Exsr      $upd
     c                   When      Optsfl = '4'
     c                   Exsr      $dlt
     c                   When      Optsfl = '5'
     c                   Exsr      $dsp
     c                   Endsl
     c
      * Refresh data setelah memilih option
     c*                  Eval      *in05  = *on
      * Hapus Option
     c                   Eval      optsfl = ' '
     c                   Update    sfll
     c                   Readc     sfll
     c                   Enddo
      *
     c                   Endif
     c                   Endsr
      *====================================
      *    Subroutine Switching Data
      *====================================
     c     $swidt        Begsr
     c     A@CTNU        Chain     NASABAH
     c                   If        %found(NASABAH)
     c                   Eval      A@CTNU = ACCTNU
     c                   Eval      C@STNA = CUSTNA
     C                   EVAL      T@CDRG = TACDRG
     c                   Eval      A@DRES = ADDRES
     c                   Eval      P@CODE = PSCODE
     c                   Eval      G@NDER = GENDER
     c                   Eval      P@ONE  = PHONE
     c                   Eval      I@DPST = INDPST
     c     T@CDRG        Chain     NSBPSCD
     c                   If        %found(NSBPSCD)
     c                   Eval      T@DSRG = TADSRG
     c                   Endif
     c                   Endif
     c                   Endsr
      *====================================
      *    Subroutine Display
      *====================================
     c     $dsp          Begsr
     c                   Dow       *in12 = *off
     c                   Exfmt     Scrdsp
     c                   Enddo
     c                   Eval      *in12 = *off
     C                   Endsr
      *====================================================
      *    Subroutin Upd
      *====================================================
     c     $upd          Begsr
      * Simpan data yang lama
     c                   Eval      o_acnm = ACCTNU
     c                   Eval      o_snam = CUSTNA
     c                   Eval      o_cdrg = TACDRG
     c                   Eval      o_adr1 = ADDRES
     c                   Eval      o_kdps = PSCODE
     c                   Eval      o_gndr = GENDER
     c                   Eval      o_hpno = PHONE
     c                   Eval      o_prcd = INDPST
      * Looping agar hanya saat F12 saja yang bisa keluar dari screen Upd
     c                   Dow       *in12  = *off
     c                   Eval      Pgmnam = pgm
     c                   Exfmt     scrupd
      * Keluar saat F12 di tekan
     c                   If        *in12  = *on
     c                   Eval      *in12  = *off
     c                   Leave
     c                   Endif
      * Validasi data-data yang akan masuk ke PF NSBMAST
      * Cek nama
     C                   IF        C@STNA = *blanks
     c                   EVAL      w@msg  = 'Account Name Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 10
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
      *
      * Cek Picklist
     c                   If        *IN01 = *on and FLNAM = 'T@CDRG'
     c                   Exsr      $Picklist
     c                   Iter
     C                   ENDIF
      * Cek Religion Code
     C                   IF        T@CDRG = *blanks
     C                   EVAL      w@msg  = 'Religion Code Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 12
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ELSE
     C     T@CDRG        CHAIN     NSBPSCD
     C                   IF        not %found(NSBPSCD)
     C                   EVAL      w@msg  = 'Religion Code Not Found'
     C                   EXFMT     wdwmsg
     C                   ELSE
     C                   EVAL      TA@SRG = TADSRG
     C                   ENDIF
     C                   ENDIF
      * Cek Addres #1
     C                   IF        A@DRES = *blanks
     C                   EVAL      w@msg  = 'Addres Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 13
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
      * Cek Postal Code
     C                   IF        P@CODE = *zero
     C                   EVAL      w@msg  = 'Postal Code Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 16
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
      * Cek Gender
     C                   IF        G@NDER = *blanks
     C                   EVAL      w@msg  = 'Gender Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 17
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
      * Cek No HP
     C                   IF        P@ONE  = *zero
     C                   EVAL      w@msg  = 'No. Hp Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 18
     C                   EVAL      COL    = 34
     C                   ITER
     C                   ENDIF
      * Cek Amount Balance
     C                   IF        I@DPST = *zero
     C                   EVAL      w@msg  = 'Amount Balance Cannot Be Blanks'
     C                   EXFMT     wdwmsg
     C                   EVAL      ROW    = 20
     C                   EVAL      COL    = 34
     C                   ITER
     c                   ENDIF
      * Saat Save data
     C                   IF        *in04  = *on
     C                   EVAL      w@sure = 'N'
     C                   EXFMT     wdsure
     C                   IF        w@sure = 'Y'
     c                   If        A@CTNU <> o_acnm or C@STNA <> o_snam or
     c                             T@CDRG <> o_cdrg or A@DRES <> o_adr1 or
     c                             P@CODE <> o_kdps or G@NDER <> o_gndr or
     c                             P@ONE  <> o_hpno
     c                   Exsr      $upddata
     c                   LEAVE
     C                   ELSE
     C                   EVAL      W@MSG = 'DATA NOT CHANGED'
     C                   EXFMT     WDWMSG
     C                   ITER
     C                   ENDIF
     C                   ENDIF
     C                   ENDIF
     C                   ENDDO
     C                   ENDSR
      *====================================================
      *    Subroutin Dlt
      *====================================================
     c     $dlt          Begsr
     c                   Dow       *in12 = *off
     c                   Exfmt     Scrdlt
      * Saat Save data
     c                   If        *in04  = *on
     c                   Eval      w@sure = 'N'
     c                   Exfmt     wdsure
     c                   If        w@sure = 'Y'
     c                   Exsr      $dltdata
     c                   Eval      *in12 = *on
     c                   Endif
     c                   Endif
     c                   Enddo
     c*                  Eval      *in12 = *off
     c                   Endsr
      *======================================
      * Subroutine Update data ke TABNAS
      *======================================
     c     $upddata      Begsr
     c*                  Clear                   RECTABL
     c                   Eval      ACCTNU = A@CTNU
     c                   Eval      CUSTNA = C@STNA
     c                   Eval      TACDRG = T@CDRG
     c                   Eval      ADDRES = A@DRES
     c                   Eval      PSCODE = P@CODE
     c                   Eval      GENDER = G@NDER
     c                   Eval      PHONE  = P@ONE
     c                   Eval      INDPST = I@DPST
     c                   UPDATE    NASREC
      * Write Log
     c*                  Eval      ACCTNU = o_acnm
     c*                  Eval      CUSTNA = o_snam
     c*                  Eval      TACDRG = o_cdrg
     c*                  Eval      ADDRES = o_adr1
      *                                     %editc(o_kdps:'X') --> '00000909090'
      *                                     %char(o_kdps)      --> '909090     '
      *                                     %dec(o_kdps)       -->  909090
     c*                  Eval      PSCODE = o_kdps
     c*                  Eval      GENDER = o_gndr
     c*                  Eval      PHONE  = o_hpno
     c*                  Eval      Taactn = 'UPDATE'
     c*                  Eval      Tauser = usropr
      *                                     %date = 02252020 ---> Type-nya date
      *                                     %time = 111536   ---> Type-nya Time
     c*                  Eval      Tadate = %dec(%date())
     c*                  Eval      Tatime = %dec(%time())
     c*                  WRITE     RECTABL
     c                   Endsr
      *======================================
      * Subroutine Delete data dari TABNAS
      *======================================
     c     $dltdata      Begsr
     c*                  Clear                   RECTABL
     c                   Eval      ACCTNU = A@CTNU
     c                   Eval      CUSTNA = C@STNA
     c                   Eval      TACDRG = T@CDRG
     c                   Eval      ADDRES = A@DRES
     c                   Eval      PSCODE = P@CODE
     c                   Eval      GENDER = G@NDER
     c                   Eval      PHONE  = P@ONE
     c                   Eval      INDPST = I@DPST
     * Write Log
     c*                  Eval      TAACTN = 'DELETE'
     c*                  Eval      Tauser = usropr
     c*                  Eval      Tadate = %dec(%date())
     c*                  Eval      Tatime = %dec(%time())
     c*                  write     RECTABL
     * Delete Tabnas
     c                   Delete    NASREC
     c                   Endsr
