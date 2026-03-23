C---------------------------------------------------------
C    TOOLPACK/1    Release: 2.4
C---------------------------------------------------------
C---------------------------------------------------------
C    TOOLPACK/1    Release: 2.4
C---------------------------------------------------------
 
 
 
 
 
 
 
 
C                                   parameter length
 
 
 
 
 
 
 
C ----------------------------------------------------------------------
C
C       Y Y L E X   -   Lexer interface for Yacc-generated parser
C
C       This version scans the source text directly
C
 
        INTEGER FUNCTION YYLEX(YYLVAL)
        INTEGER YYLVAL
 
        COMMON/LEXIO/TKDESC,CMDESC,IODCI
        INTEGER TKDESC,CMDESC,IODCI
 
        COMMON/TOKNCC/TOKTYP,TOKLEN,TOKTXT,TOKNUM
        INTEGER TOKTYP,TOKLEN,TOKTXT(1322),TOKNUM
 
        COMMON/YCONTX/PUNAMP,STMTNO
        INTEGER PUNAMP,STMTNO
 
        COMMON/YYCTX2/LASTYP,LASTXT,LASLEN
        INTEGER LASTYP,LASTXT,LASLEN
 
C---------------------------------------------------------
C    TOOLPACK/1    Release: 2.4
C---------------------------------------------------------
C
C  TKLAST = LAST TOKEN NUMBER
C
      INTEGER TZEOF ,TASSIG,TBACKS,TBLOCK,TCALL ,TCLOSE,TCOMMO,TCONTI,
     +        TDATA ,TDO   ,TDIMEN,TELSE ,TELSIF,TEND  ,TENDFI,TENDIF,
     +        TENTRY,TEQUIV,TEXTER,TFUNCT,TFORMA,TGOTO ,TIF   ,TIMPLI,
     +        TINQUI,TINTRI,TOPEN ,TPARAM,TPAUSE,TPRINT,TPROGR,TREAD ,
     +        TRETUR,TREWIN,TSAVE ,TSTOP ,TSUBRO,TTHEN ,TTO   ,TWRITE,
     +        TINTEG,TREAL ,TDOUBL,TCOMPL,TLOGIC,TCHARA,TDCMPL,TCOMMA,
     +        TEQUAL,TCOLON,TLPARN,TRPARN,TLE   ,TLT   ,TEQ   ,TNE   ,
     +        TGE   ,TGT   ,TAND  ,TOR   ,TEQV  ,TNEQV ,TNOT  ,TSTAR ,
     +        TDSTAR,TPLUS ,TMINUS,TSLASH,TCNCAT,TDCNST,TLCNST,TRCNST,
     +        TPCNST,TCCNST,THCNST,TNAME ,TFIELD,TSCALE,TZEOS ,TCMMNT,
     +        TFMTKD,TENDKD,TERRKD,TKLAST
      PARAMETER (TZEOF = 1,TASSIG= 2,TBACKS= 3,TBLOCK= 4,TCALL = 5,
     +           TCLOSE= 6,TCOMMO= 7,TCONTI= 8,TDATA = 9,TDO   =10,
     +           TDIMEN=11,TELSE =12,TELSIF=13,TEND  =14,TENDFI=15,
     +           TENDIF=16,TENTRY=17,TEQUIV=18,TEXTER=19,TFUNCT=20,
     +           TFORMA=21,TGOTO =22,TIF   =23,TIMPLI=24,TINQUI=25,
     +           TINTRI=26,TOPEN =27,TPARAM=28,TPAUSE=29,TPRINT=30,
     +           TPROGR=31,TREAD =32,TRETUR=33,TREWIN=34,TSAVE =35,
     +           TSTOP =36,TSUBRO=37,TTHEN =38,TTO   =39,TWRITE=40,
     +           TINTEG=41,TREAL =42,TDOUBL=43,TCOMPL=44,TLOGIC=45,
     +           TCHARA=46,TDCMPL=47,TCOMMA=48,TEQUAL=49,TCOLON=50,
     +           TLPARN=51,TRPARN=52,TLE   =53,TLT   =54,TEQ   =55,
     +           TNE   =56,TGE   =57,TGT   =58,TAND  =59,TOR   =60,
     +           TEQV  =61,TNEQV =62,TNOT  =63,TSTAR =64,TDSTAR=65,
     +           TPLUS =66,TMINUS=67,TSLASH=68,TCNCAT=69,TDCNST=70,
     +           TLCNST=71,TRCNST=72,TPCNST=73,TCCNST=74,THCNST=75,
     +           TNAME =76,TFIELD=77,TSCALE=78,TZEOS =79,TCMMNT=80,
     +           TFMTKD=81,TENDKD=82,TERRKD=83,TKLAST=83)
 
 
        SAVE
 
        INTEGER STATUS,FSTCMT,LSTCMT,STMNUM,TXTPTR,FSTDIG
 
        INTEGER ADDSTR
        EXTERNAL ZSCAN,ZPTINT,PUTCH,REMARK,ZPUTTK,ZTKGTQ,ZTKPTQ,ZTOCAP
 
        IF (TOKNUM.EQ.0) THEN
            FSTCMT=1
            LSTCMT=0
            STMNUM=1
        ELSE
            LASTYP=TOKTYP
            LASLEN=TOKLEN
            LASTXT=TXTPTR
        END IF
 
 100    CALL ZSCAN(TOKTYP,TOKLEN,TOKTXT,TKDESC,STATUS)
        TOKNUM=TOKNUM+1
        IF (STATUS.NE.-2 .AND. STATUS.NE.-1002) THEN
            IF (STATUS.EQ.-100) THEN
                CALL YERROR('Attempt to Read past Eof on token stream')
                YYLEX=0
            ELSE IF (STATUS.EQ.-1) THEN
                CALL YERROR('Invalid Token Stream')
                YYLEX=0
            ELSE
                CALL YERROR('Unknown status returned from scanner')
                YYLEX=0
            END IF
        ELSE IF (TOKTYP.EQ.TCMMNT) THEN
            CALL ZPUTTK(TOKTYP,TOKLEN,TOKTXT,CMDESC)
            IF (LSTCMT.EQ.0) THEN
                LSTCMT=FSTCMT
            ELSE
                LSTCMT=LSTCMT+1
            END IF
            GOTO 100
        ELSE IF (TOKTYP.NE.TZEOF) THEN
            YYLVAL=0
            YYLEX=TOKTYP+256
C *** Delete the next statement if case-sensitive names required
            IF (TOKTYP.EQ.TNAME .OR. TOKTYP.EQ.TENDKD .OR.
     +          TOKTYP.EQ.TERRKD) CALL ZTOCAP(TOKTXT)
            IF (TOKTYP.EQ.TDCNST) THEN
C             Remove leading zeros from digit strings
              DO 10 FSTDIG=1,TOKLEN-1
                IF (TOKTXT(FSTDIG).NE.48) GOTO 20
  10          CONTINUE
  20          CONTINUE
              IF (FSTDIG.NE.1) THEN
                TOKLEN=TOKLEN-FSTDIG+1
                DO 30 J=1,TOKLEN
  30            TOKTXT(J)=TOKTXT(J+FSTDIG-1)
                TOKTXT(TOKLEN+1)=129
              ENDIF
            ENDIF
 
            IF (TOKLEN.GT.0) YYLVAL=ADDSTR(TOKTXT)
            IF (TOKTYP.EQ.TZEOS) THEN
                IF (LSTCMT.NE.0) THEN
                    CALL ZPTINT(STMNUM,1,IODCI)
                    CALL PUTCH(32,IODCI)
                    CALL ZPTINT(FSTCMT,1,IODCI)
                    CALL PUTCH(32,IODCI)
                    CALL ZPTINT(LSTCMT,1,IODCI)
                    CALL PUTCH(10,IODCI)
                    FSTCMT=LSTCMT+1
                    LSTCMT=0
                END IF
                STMNUM=STMNUM+1
                STMTNO=STMTNO+1
            END IF
        ELSE
C (TOKTYP.EQ.TZEOF)
            CALL ZPUTTK(TOKTYP,TOKLEN,TOKTXT,CMDESC)
            YYLEX=0
            CALL ZTKGTQ(TKDESC)
            CALL ZTKPTQ(CMDESC)
        END IF
        TXTPTR=MAX(1,YYLVAL)
 
        END
C ----------------------------------------------------------------------
C
C       I N I L E X   -   Initialise the scanner
C
 
        SUBROUTINE INILEX(SRCFD,CMTFD,CIFD)
        INTEGER SRCFD,CMTFD,CIFD
 
        COMMON/TOKNCC/TOKTYP,TOKLEN,TOKTXT,TOKNUM
        INTEGER TOKTYP,TOKLEN,TOKTXT(1322),TOKNUM
 
        COMMON/LEXIO/TKDESC,CMDESC,IODCI
        INTEGER TKDESC,CMDESC,IODCI
 
        COMMON/YYCTX2/LASTYP,LASTXT,LASLEN
        INTEGER LASTYP,LASTXT,LASLEN
 
        SAVE
 
        INTEGER ZTKGTI,ZTKPTI
        EXTERNAL ZTKGTI,ZTKPTI
 
        TKDESC=ZTKGTI(0,SRCFD,-1)
        CMDESC=ZTKPTI(1,-1,CMTFD)
        IODCI=CIFD
        TOKNUM=0
        LASTYP=0
        LASTXT=0
        LASLEN=0
 
        END
