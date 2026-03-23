C---------------------------------------------------------
C    TOOLPACK/1    Release: 2.4
C---------------------------------------------------------
        PROGRAM ISTYP
 
        INTEGER TKNPTH(134),CMTPTH(134),TREPTH(134),
     +          SYMPTH(134),CIPTH(134),IODTKN,IODCMT,
     +          IODTRE,IODSYM,IODCI,NERROR,NWARN
 
        INTEGER YPARSE
 
        INTEGER GETARG,OPEN,CREATE
        EXTERNAL ZINIT,ZMESS,ERROR,ZQUIT,GETARG,OPEN,CREATE,
     +           ZCHOUT,ZPTINT,PUTCH,ZYSOUT,ZYTOUT
 
        CALL ZINIT
        CALL INISTR
        CALL INISYM
        CALL INITRE
 
        IF (GETARG(1,TKNPTH,81).EQ.-100) CALL NAMES(1,TKNPTH)
        IF (GETARG(2,CMTPTH,81).EQ.-100) CALL NAMES(2,CMTPTH)
        IF (GETARG(3,TREPTH,81).EQ.-100) CALL NAMES(3,TREPTH)
        IF (GETARG(4,SYMPTH,81).EQ.-100) CALL NAMES(4,SYMPTH)
        IF (GETARG(5,CIPTH,81).EQ.-100) CALL NAMES(5,CIPTH)
 
        IODTKN=OPEN(TKNPTH,0)
        IF (IODTKN.EQ.-1) CALL ERROR('Token Path Open Failed')
        IODCMT=OPEN(CMTPTH,0)
        IF (IODCMT.EQ.-1) CALL ERROR('Comment Path Open Failed')
        IODTRE=CREATE(TREPTH,1)
        IF (IODTRE.EQ.-1) CALL ERROR('Tree Path Create Failed')
        IODSYM=CREATE(SYMPTH,1)
        IF (IODSYM.EQ.-1) CALL ERROR('Symbol table Create Failed')
        IODCI=CREATE(CIPTH,1)
        IF (IODCI.EQ.-1) CALL ERROR('Comment index Create Failed')
 
        IF (YPARSE(IODTKN,IODCMT,IODSYM,IODCI,NERROR,NWARN).EQ.0) THEN
            CALL ZYSOUT(IODSYM)
            CALL ZYTOUT(IODTRE)
            IF (NERROR+NWARN.EQ.0) THEN
                CALL ZMESS('[ISTYP Normal Termination]',1)
                CALL ZQUIT(-2)
            ELSE IF (NERROR.EQ.0) THEN
                CALL ZCHOUT('[ISTYP Terminated, ',1)
                CALL ZPTINT(NWARN,1,1)
                CALL ZCHOUT(' war'//'ning',1)
                IF (NWARN.GT.1) CALL PUTCH(115,1)
                CALL ZMESS(']',1)
                CALL ZQUIT(-1002)
            ELSE
                CALL ZCHOUT('[ISTYP Terminated, ',1)
                CALL ZPTINT(NERROR,1,1)
                CALL ZCHOUT(' er'//'ror',1)
                IF (NERROR.GT.1) CALL PUTCH(115,1)
                CALL ZMESS(']',1)
                CALL ZQUIT(-1)
            END IF
        ELSE
            CALL ERROR('[ISTYP Fatal Error -- Terminated]')
        END IF
 
        END
C ----------------------------------------------------------------------
C
C       N A M E S   -   Input the pathname of a required file from stdin
C
 
        SUBROUTINE NAMES(NUMBER,PATH)
        INTEGER NUMBER,PATH(*)
 
        INTEGER JUNK,PROMPT(23,5)
 
        SAVE PROMPT
 
        INTEGER ZGTCMD
        EXTERNAL ZGTCMD,ZPRMPT
 
C "Input token stream: "
C "Input comment stream: "
C "Output parse tree: "
C "Output symbol table: "
C "Output comment index: "
 
        DATA (PROMPT(I,1),I=1,21)/73,110,112,117,116,32,116,
     +111,107,101,110,32,115,116,114,101,97,109,58,
     +32,129/,
     +       (PROMPT(I,2),I=1,23)/73,110,112,117,116,32,99,
     +111,109,109,101,110,116,32,115,116,114,101,97,109,
     +58,32,129/,
     +       (PROMPT(I,3),I=1,20)/79,117,116,112,117,116,32,
     +112,97,114,115,101,32,116,114,101,101,58,32,
     +129/,
     +       (PROMPT(I,4),I=1,22)/79,117,116,112,117,116,32,
     +115,121,109,98,111,108,32,116,97,98,108,101,
     +58,32,129/,
     +       (PROMPT(I,5),I=1,23)/79,117,116,112,117,116,32,
     +99,111,109,109,101,110,116,32,105,110,100,101,120,
     +58,32,129/
 
        CALL ZPRMPT(PROMPT(1,NUMBER))
        JUNK=ZGTCMD(PATH,0)
 
        END
