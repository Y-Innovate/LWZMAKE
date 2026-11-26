/* REXX */
/**********************************************************************/
/* Program    : CPYDEPS                                               */
/*                                                                    */
/* Description: This function scans a COBOL source file in USS for    */
/*              COPY and EXEC SQL INCLUDE statements, follows nested  */
/*              COPY statements in copybooks, and returns the         */
/*              copybooks found as PDS(E) member names, so they can   */
/*              be used as prerequisites in a makefile rule.          */
/*                                                                    */
/*              Only copybooks that exist as <name>.cpy in the given  */
/*              copybook directory are returned. Copybooks from other */
/*              libraries (CEEIGZCT, DFHAID, SQLCA, ...) are skipped. */
/*                                                                    */
/*              Files may be ISO8859-1 or IBM-1047, the encoding is   */
/*              detected per file.                                    */
/*                                                                    */
/* Environment: Any (uses SYSCALL)                                    */
/*                                                                    */
/* Parameters : The function accepts a single parameter string with   */
/*              the following syntax:                                 */
/*                                                                    */
/*              >>--source_path--copybook_dir--copybook_pds-->        */
/*                                                                    */
/* Returns    : Space delimited list of copybook_pds(member) names,   */
/*              or an empty string when no copybooks were found, or   */
/*              1 when a file could not be read, which makes the      */
/*              build of the target unconditional (fail safe).        */
/*                                                                    */
/* Sample code:                                                       */
/* $(objtgts) : $(cbllib)($%) +                                       */
/*   ${function CPYDEPS,$(cbldir)/$%.cbl $(cpydir) $(cpylib)}         */
/**********************************************************************/
PARSE ARG g.arg
PARSE SOURCE . . g.rexxname .

CALL init

CALL parseArguments

IF g.error == 0 THEN DO
   CALL scanFile g.srcfile
END

/* Process copybooks found, including the ones found while scanning  */
/* copybooks, until there are none left                               */
DO i = 1 WHILE g.error == 0 & i <= g.found.0
   CALL scanFile g.cpydir'/'g.found.i'.cpy'
END

IF g.error /= 0 THEN DO
   CALL log 'Returning 1 to force an unconditional build'
   RETURN '1'
END

retValue = ''
DO i = 1 TO g.found.0
   retValue = retValue g.cpylib'('g.found.i')'
END
retValue = STRIP(retValue)

SAY 'Return value: 'retValue

RETURN retValue

/**********************************************************************/
/* Initialize                                                         */
/**********************************************************************/
init: PROCEDURE EXPOSE g. SIGL

SAY COPIES('*',100)
SAY '* CPYDEPS'
SAY COPIES('*',100)

g.error = 0

g.srcfile = ''
g.cpydir = ''
g.cpylib = ''

g.found.0 = 0     /* copybooks found, in order of discovery          */

/* Translate table ISO8859-1 to IBM-1047 for X'20' through X'7E',    */
/* X'0A' (LF) becomes X'15' (NL) and every other byte becomes blank. */
_hex = '405A7F7B5B6C507D4D5D5C4E6B604B61' ||,
       'F0F1F2F3F4F5F6F7F8F97A5E4C7E6E6F' ||,
       '7CC1C2C3C4C5C6C7C8C9D1D2D3D4D5D6' ||,
       'D7D8D9E2E3E4E5E6E7E8E9ADE0BD5F6D' ||,
       '79818283848586878889919293949596' ||,
       '979899A2A3A4A5A6A7A8A9C04FD0A1'
g.a2e = OVERLAY(X2C(_hex),COPIES(' ',256),X2D('20')+1)
g.a2e = OVERLAY('15'X,g.a2e,X2D('0A')+1)

RETURN

/**********************************************************************/
/* Parse arguments                                                    */
/**********************************************************************/
parseArguments: PROCEDURE EXPOSE g. SIGL

PARSE VAR g.arg g.srcfile g.cpydir g.cpylib .

IF g.srcfile == '' | g.cpydir == '' | g.cpylib == '' THEN DO
   CALL log 'Expected: source_path copybook_dir copybook_pds'
   CALL log 'Received: 'g.arg
   g.error = 8
END
ELSE DO
   SAY 'Source file:      'g.srcfile
   SAY 'Copybook dir:     'g.cpydir
   SAY 'Copybook library: 'g.cpylib
END

RETURN

/**********************************************************************/
/* Scan one file for COPY <name> and EXEC SQL INCLUDE <name>          */
/* Only columns 8-72 are scanned, comment lines are skipped. The      */
/* state is carried across lines, so a name on the next line is found.*/
/**********************************************************************/
scanFile: PROCEDURE EXPOSE g. SIGL

PARSE ARG _path

_data = readFile(_path)

IF g.error /= 0 THEN RETURN

_pending = ''
_start = 1
_len = LENGTH(_data)

DO WHILE _start <= _len
   _end = POS('15'X,_data,_start)
   IF _end == 0 THEN _end = _len + 1

   _line = SUBSTR(_data,_start,_end - _start)
   _start = _end + 1

   IF LENGTH(_line) < 8 THEN ITERATE

   _ind = SUBSTR(_line,7,1)
   IF _ind == '*' | _ind == '/' THEN ITERATE

   _text = TRANSLATE(SUBSTR(_line,8,65))

   DO WHILE _text /= ''
      PARSE VAR _text _word _text

      SELECT
      WHEN _pending == 'COPY' | _pending == 'INCLUDE' THEN DO
         CALL addCopybook _word
         _pending = ''
      END
      WHEN _word == 'COPY' THEN _pending = 'COPY'
      WHEN _word == 'SQL' THEN _pending = 'SQL'
      WHEN _word == 'INCLUDE' & _pending == 'SQL' THEN ,
         _pending = 'INCLUDE'
      OTHERWISE _pending = ''
      END
   END
END

RETURN

/**********************************************************************/
/* Add a copybook name if it exists in the copybook directory and it  */
/* wasn't found before                                                */
/**********************************************************************/
addCopybook: PROCEDURE EXPOSE g. SIGL

PARSE ARG _name

_name = STRIP(_name,'T','.')
_name = STRIP(STRIP(_name,'B',"'"),'B','"')

IF _name == '' | LENGTH(_name) > 8 THEN RETURN
IF g.seen._name == 1 THEN RETURN

g.seen._name = 1

_x = SYSCALLS('ON')

path = g.cpydir'/'_name'.cpy'

ADDRESS SYSCALL 'stat (path) st.'

IF RC == 0 & RETVAL >= 0 THEN DO
   _n = g.found.0 + 1
   g.found._n = _name
   g.found.0 = _n
END

RETURN

/**********************************************************************/
/* Read a whole USS file and return its content in EBCDIC with X'15'  */
/* as line separator                                                  */
/**********************************************************************/
readFile: PROCEDURE EXPOSE g. SIGL

PARSE ARG path

_x = SYSCALLS('ON')

ADDRESS SYSCALL 'open (path)' O_RDONLY '000'

IF RC /= 0 | RETVAL < 0 THEN DO
   CALL log 'Open failed for 'path' RETVAL='RETVAL' ERRNO='ERRNO
   g.error = 8
   RETURN ''
END

_fd = RETVAL
_data = ''

DO FOREVER
   _buf = ''
   ADDRESS SYSCALL 'read' _fd '_buf' 32768
   IF RC /= 0 | RETVAL < 0 THEN DO
      CALL log 'Read failed for 'path' RETVAL='RETVAL' ERRNO='ERRNO
      g.error = 8
      LEAVE
   END
   IF RETVAL == 0 THEN LEAVE
   _data = _data || _buf
END

ADDRESS SYSCALL 'close' _fd

IF g.error /= 0 THEN RETURN ''

/* Source lines are mostly blanks: more ASCII blanks (X'20') than    */
/* EBCDIC blanks (X'40') means the file is ISO8859-1                  */
_sample = SUBSTR(_data,1,MIN(LENGTH(_data),4096))
_ebcdic = LENGTH(_sample) - LENGTH(SPACE(_sample,0))
/* X'40' becomes X'00' and X'20' becomes X'40', then count blanks     */
_sample = TRANSLATE(_sample,'0040'X,'4020'X)
_ascii = LENGTH(_sample) - LENGTH(SPACE(_sample,0))

IF _ascii > _ebcdic THEN DO
   _data = TRANSLATE(_data,g.a2e,XRANGE('00'X,'FF'X))
END

RETURN _data

/**********************************************************************/
/* Log a message                                                      */
/**********************************************************************/
log: PROCEDURE EXPOSE g. SIGL

PARSE ARG _msg

SAY g.rexxname SIGL _msg

RETURN
