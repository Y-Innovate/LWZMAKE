/* REXX */
/**********************************************************************/
/* Program    : UNIXCMD0                                              */
/*                                                                    */
/* Description: This program accepts a Unix System Services command   */
/*              and executes it.                                      */
/*                                                                    */
/* Environment: Any (plain LWZMAKE, TSO, ISPF)                        */
/*                                                                    */
/* Parameters : A single unix command.                                */
/*              LWZMAKE passes the .USSHOME directory as a second     */
/*              argument, which is used to set HOME.                  */
/*                                                                    */
/* Returns    : 0 when unix command returned = 0                      */
/*              8 when unix command returned != 0                     */
/*                                                                    */
/* Sample code:                                                       */
/* _par = "mkdir -m 755 /u/myusr/newdir"                              */
/*                                                                    */
/* CALL 'UNIXCMD' _par                                                */
/*                                                                    */
/* _rc = RESULT                                                       */
/**********************************************************************/
PARSE ARG g.arg
g.ussHome = STRIP(ARG(2))    /* .USSHOME passed by LWZMAKE, if set */
PARSE SOURCE . . g.rexxname .

CALL init

CALL executeCmd

SAY 'UNIXCMD0 returns 'g.error
EXIT g.error

/**********************************************************************/
/* Initializations                                                    */
/**********************************************************************/
init: PROCEDURE EXPOSE g. SIGL
SAY '******************************************'
SAY '* UNIXCMD0                               *'
SAY '******************************************'
SAY g.arg

g.error = 0

RETURN

executeCmd: PROCEDURE EXPOSE g. SIGL __environment.
/**********************************************************************/
/* Execute UNIX command                                               */
/**********************************************************************/

CALL buildEnv

CALL BPXWUNIX g.arg,,_stdout.,_stderr.,'_env.',1

CMDRESULT = RESULT
SAY 'RESULT = 'CMDRESULT
IF CMDRESULT /= 0 THEN DO
   g.error = 8
END

SAY 'STDOUT'
DO i = 1 TO _stdout.0
   SAY _stdout.i
END
SAY 'STDERR'
DO i = 1 TO _stderr.0
   SAY _stderr.i
END

RETURN

buildEnv:
/**********************************************************************/
/* Build the environment stem _env. for BPXWUNIX. Copy the current    */
/* environment (__environment.) if there is one, and make sure HOME   */
/* is set. HOME comes from, in order of preference:                   */
/*  1. .USSHOME passed by LWZMAKE as the second argument              */
/*  2. HOME in the current environment                                */
/*  3. the home directory in the user's OMVS segment                  */
/* Shares executeCmd's variables (no PROCEDURE).                       */
/**********************************************************************/
_env.0 = 0
_hasHome = 0

IF g.ussHome /= '' THEN DO
   _env.1 = 'HOME='g.ussHome
   _env.0 = 1
   _hasHome = 1
END

IF DATATYPE(__environment.0,'W') THEN DO
   DO i = 1 TO __environment.0
      IF LEFT(__environment.i,5) == 'HOME=' THEN DO
         IF _hasHome THEN ITERATE   /* .USSHOME takes precedence */
         _hasHome = 1
      END
      _n = _env.0 + 1
      _env._n = __environment.i
      _env.0 = _n
   END
END

IF \_hasHome THEN DO
   _x = SYSCALLS('ON')
   _user = USERID()
   ADDRESS SYSCALL 'getpwnam (_user) _pw.'
   IF RC = 0 & RETVAL > 0 THEN DO
      _n = _env.0 + 1
      _env._n = 'HOME='_pw.PW_DIR
      _env.0 = _n
   END
   ELSE DO
      SAY 'UNIXCMD0 could not determine home directory for '_user
   END
END

RETURN
