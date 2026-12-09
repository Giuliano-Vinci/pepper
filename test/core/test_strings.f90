!> String routines of [[pepper_strings]] (wildcard matching, significant
!> digits, words, number recognition, keyword extraction, list building,
!> shifts, searches, quoted strings, the error messages of [[nparsd]] and
!> [[nparsi]]) and the context routines of [[pepper_text]] ([[hx2int]],
!> [[cyclec]], [[shiftc]], [[repsub]], [[remsub]], [[chckid]], and
!> [[locln]] and [[countc]] on a text file), mostly with the examples of
!> their NAIF documentation.
program test_strings

   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context
   use pepper_strings, only: bedec, beint, benum, beuns, cpos, cposr, eqchr, frstnp, frstpc, kxtrct, &
      lastpc, lbuild, lparse, lparsm, lx4uns, lxqstr, matchi, matchw, nblen, nbwid, ncpos, ncposr, &
      nechr, nparsd, nparsi, nthwd, parsqs, pcwid, pos, posr, quote, replwd, rjust, shiftl, shiftr, &
      sigdgt, wdcnt, wdindx, zzinssub, zzrepsub, zzrepsub_inplace

   implicit none

   character(*), parameter :: textfile = 'test_strings_text.txt'  ! the text file of locln and countc

   type(pepper_instance), target :: spice
   type(pepper_context) :: ctx
   integer :: failures = 0

   ctx = spice%new_context()

   call test_matchw()
   call test_sigdgt()
   call test_words()
   call test_numbers()
   call test_kxtrct()
   call test_lists()
   call test_shifts()
   call test_searches()
   call test_quoted()
   call test_misc()
   call test_nparse_errors()
   call test_hx2int()
   call test_text_routines()
   call test_text_file()
   call test_locati()

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_strings: all checks passed'

contains

   !> Count and report a failed check.
   subroutine check(ok, what)
      logical, intent(in) :: ok  !! the check passed
      character(*), intent(in) :: what  !! what was checked
      if (.not. ok) then
         failures = failures + 1
         print '(2a)', 'FAILED: ', what
      end if
   end subroutine check

   !> Check that the last call signaled the short error SHORT, then reset
   !> the error status.
   subroutine expect_error(short, what)
      character(*), intent(in) :: short  !! the expected short error message
      character(*), intent(in) :: what  !! what was checked
      character(80) :: msg
      if (.not. ctx%failed()) then
         call check(.false., what // ': no error signaled')
         return
      end if
      call ctx%getmsg('SHORT', msg)
      call check(msg == short, what // ': signaled ' // trim(msg) // ', expected ' // short)
      call ctx%reset()
   end subroutine expect_error

   !> Check that no error was signaled (and clear one that was).
   subroutine expect_ok(what)
      character(*), intent(in) :: what  !! what was checked
      character(80) :: msg
      if (ctx%failed()) then
         call ctx%getmsg('SHORT', msg)
         call check(.false., what // ': unexpected ' // trim(msg))
         call ctx%reset()
      end if
   end subroutine expect_ok

   !> [[matchw]] (the example of its documentation) and [[matchi]].
   subroutine test_matchw()
      character(*), parameter :: s = '  ABCDEFGHIJKLMNOPQRSTUVWXYZ  '
      call check(matchw(s, '*A*', '*', '%'), 'matchw *A*')
      call check(.not. matchw(s, 'A%D*', '*', '%'), 'matchw A%D*')
      call check(matchw(s, 'A%C*', '*', '%'), 'matchw A%C*')
      call check(.not. matchw(s, '%A*', '*', '%'), 'matchw %A*')
      call check(matchw(s, '%%CD*Z', '*', '%'), 'matchw %%CD*Z')
      call check(.not. matchw(s, '%%CD', '*', '%'), 'matchw %%CD')
      call check(matchw(s, 'A*MN*Y*Z', '*', '%'), 'matchw A*MN*Y*Z')
      call check(.not. matchw(s, 'A*MN*Y*%Z', '*', '%'), 'matchw A*MN*Y*%Z')
      call check(matchw(s, '*BCD*Z*', '*', '%'), 'matchw *BCD*Z*')
      call check(.not. matchw(s, '*bcd*z*', '*', '%'), 'matchw *bcd*z*')
      call check(matchw(s, ' *BCD*Z*  ', '*', '%'), 'matchw blank-padded template')
      call check(matchw('abc', '*', '*', '%') .and. matchw(' ', ' ', '*', '%') .and. matchw(' ', '*', '*', '%'), &
                 'matchw, trivial templates')
      call check(.not. matchw('abc', ' ', '*', '%') .and. .not. matchw(' ', 'a', '*', '%'), &
                 'matchw, blank string or template')
      call check(matchw('abc', '%%%', '*', '%') .and. .not. matchw('abc', '%%', '*', '%') &
                 .and. matchw('abcabc', '*c*c', '*', '%') .and. .not. matchw('abcabd', '*c*c', '*', '%'), &
                 'matchw, wild characters')
      call check(matchi(s, '*bcd*z*', '*', '%'), 'matchi, case-insensitive')
      call check(matchi(' ', ' ', '*', '%') .and. .not. matchi('abc', ' ', '*', '%'), 'matchi, blank template')
   end subroutine test_matchw

   !> [[sigdgt]]: the examples of its documentation.
   subroutine test_sigdgt()
      character(40) :: out
      call sigdgt('0.123456000000D-04', out)
      call check(out == '0.123456D-04', 'sigdgt 0.123456000000D-04: ' // out)
      call sigdgt('  -9.2100000000000', out)
      call check(out == '-9.21', 'sigdgt -9.21: ' // out)
      call sigdgt('       13', out)
      call check(out == '13', 'sigdgt 13: ' // out)
      call sigdgt('    00013', out)
      call check(out == '00013', 'sigdgt 00013: ' // out)
      call sigdgt(' .314 159 265 300 000 e1', out)
      call check(out == '.314 159 265 3e1', 'sigdgt .314 159 265 3e1: ' // out)
      call sigdgt('   123    45     6', out)
      call check(out == '123 45 6', 'sigdgt 123 45 6: ' // out)
      call sigdgt('  .000000000', out)
      call check(out == '0', 'sigdgt 0: ' // out)
      call sigdgt('1.500', out)
      call check(out == '1.5', 'sigdgt 1.5: ' // out)
      call sigdgt('100', out)
      call check(out == '100', 'sigdgt 100: ' // out)
      call sigdgt('1.25E3', out)
      call check(out == '1.25E3', 'sigdgt 1.25E3: ' // out)
      call sigdgt('  3.14   15 ', out)
      call check(out == '3.14 15', 'sigdgt 3.14 15: ' // out)
      call sigdgt(' ', out)
      call check(out == ' ', 'sigdgt blank: ' // out)
   end subroutine test_sigdgt

   !> [[wdindx]], [[replwd]], [[wdcnt]], [[nthwd]].
   subroutine test_words()
      ! Not padded: the last word ends at LEN(S). SPICELIB's WDINDX read one
      ! character past STRING there when the word was not found earlier
      ! (fixed in PEPPER; a bounds error with the debug profile).
      character(*), parameter :: s = 'PUT THE POTATOES IN THE POT'
      character(*), parameter :: woodsy = '  Woodsy is the Anti-Pollution  Owl.'
      character(50) :: out, word
      integer(ip) :: loc
      call check(wdindx(s, 'POT') == 25, 'wdindx POT')
      call check(wdindx(s, 'TOES') == 0, 'wdindx TOES')
      call check(wdindx(s, 'PUT') == 1, 'wdindx PUT')
      call check(wdindx(s, 'THE') == 5, 'wdindx THE')
      call check(wdindx(s, 'IN THE') == 18, 'wdindx IN THE')
      call check(wdindx(s, 'THE PO') == 0, 'wdindx THE PO')
      call check(wdindx(s, ' ') == 0 .and. wdindx(' ', 'POT') == 0, 'wdindx, blank strings')
      call check(wdindx(' ABC ', 'ABC') == 2 .and. wdindx(' ABC ', 'XYZ') == 0, 'wdindx, word as long as the string')
      call check(wdindx(s, 'POTATOES IN THE POT AND MORE') == 0, 'wdindx, word longer than the rest')
      call replwd(woodsy, -1_ip, '   an   ', out)
      call check(out == woodsy, 'replwd -1')
      call replwd(woodsy, 0_ip, '   an   ', out)
      call check(out == woodsy, 'replwd 0')
      call replwd(woodsy, 1_ip, '   an   ', out)
      call check(out == '  an is the Anti-Pollution  Owl.', 'replwd 1: ' // out)
      call replwd(woodsy, 3_ip, '   an   ', out)
      call check(out == '  Woodsy is an Anti-Pollution  Owl.', 'replwd 3: ' // out)
      call replwd(woodsy, 4_ip, '   an   ', out)
      call check(out == '  Woodsy is the an  Owl.', 'replwd 4: ' // out)
      call replwd(woodsy, 5_ip, '   an   ', out)
      call check(out == '  Woodsy is the Anti-Pollution  an', 'replwd 5: ' // out)
      call replwd(woodsy, 6_ip, '   an   ', out)
      call check(out == woodsy, 'replwd 6')
      ! A blank NEW: the word becomes one blank and the blanks around it are
      ! kept (as documented in Exceptions and Detailed Output; SPICELIB's
      ! example, '  Woodsy is Anti-Pollution  Owl.', was corrected).
      call replwd(woodsy, 3_ip, ' ', out)
      call check(out == '  Woodsy is   Anti-Pollution  Owl.', 'replwd 3, blank: ' // out)
      call check(wdcnt('Now is the time') == 4 .and. wdcnt('  for all  ') == 2 &
                 .and. wdcnt('good,men.to_come') == 1 .and. wdcnt(' ') == 0, 'wdcnt')
      call nthwd('one two  ', 3_ip, word, loc)
      call check(word == ' ' .and. loc == 0, 'nthwd past the last word')
      call nthwd('  one two', 2_ip, word, loc)
      call check(word == 'two' .and. loc == 7, 'nthwd')
   end subroutine test_words

   !> [[bedec]], [[benum]], [[beint]], [[beuns]]: the table of their documentation.
   subroutine test_numbers()
      character(16), parameter :: uns(3) = [character(16) :: '0', '21', '21994217453648']
      character(16), parameter :: ints(3) = [character(16) :: '+0', '-13', '  +21946  ']
      character(16), parameter :: dec(5) = [character(16) :: '1.23', '12.', '.17', '+4.1', '-.25']
      character(16), parameter :: num(3) = [character(16) :: '2.3e17', '17.D-13275849', '-.194265E+0004']
      character(16), parameter :: bad(10) = [character(16) :: '3/4', '37+14', 'E12', '217,346.91', &
                                             '3.14 159 264', 'PI', 'FIVE', 'CXIV', ' ', '.']
      call check(all(beuns(uns)) .and. all(beint(uns)) .and. all(bedec(uns)) .and. all(benum(uns)), 'unsigned')
      call check(.not. any(beuns(ints)) .and. all(beint(ints)) .and. all(bedec(ints)) .and. all(benum(ints)), &
                 'integers')
      call check(.not. any(beuns(dec)) .and. .not. any(beint(dec)) .and. all(bedec(dec)) .and. all(benum(dec)), &
                 'decimal numbers')
      call check(.not. any(beuns(num)) .and. .not. any(beint(num)) .and. .not. any(bedec(num)) &
                 .and. all(benum(num)), 'numbers')
      call check(.not. any(beuns(bad)) .and. .not. any(beint(bad)) .and. .not. any(bedec(bad)) &
                 .and. .not. any(benum(bad)), 'not numbers')
      call check(.not. beint('+ 1') .and. .not. beint('-') .and. .not. bedec('+') .and. .not. bedec('1.2.3') &
                 .and. .not. benum('1e') .and. .not. benum('e5') .and. .not. bedec('-.') &
                 .and. .not. benum('1.0e+'), 'malformed numbers')
      call check(.not. bedec('.') .and. bedec(' .5') .and. .not. bedec('1 .5') .and. bedec(' -.5') &
                 .and. .not. bedec('1-.5') .and. bedec('-.5') .and. bedec('12.5') .and. bedec('1.5 '), &
                 'bedec, cases')
      call check(benum('1.5e3') .and. .not. benum('1.5 e3') .and. .not. benum('1.5e 3') .and. .not. benum('e') &
                 .and. benum(' -12D+3 '), 'benum, cases')
   end subroutine test_numbers

   !> [[kxtrct]]: the examples of its documentation.
   subroutine test_kxtrct()
      character(10), parameter :: t1(4) = [character(10) :: 'FROM', 'TO', 'BEGINNING', 'ENDING']
      character(10), parameter :: t2(3) = [character(10) :: 'ADDRESS:', 'PHONE:', 'NAME:']
      character(60) :: wordsq, substr
      logical :: found
      wordsq = 'FROM 1 October 1984 12:00:00 TO 1 January 1987'
      call kxtrct('TO', t1, 4_ip, wordsq, found, substr)
      call check(found .and. wordsq == 'FROM 1 October 1984 12:00:00' .and. substr == '1 January 1987', &
                 'kxtrct, example 1: ' // trim(wordsq) // '|' // substr)
      wordsq = 'FROM 1 October 1984 12:00:00 TO 1 January 1987'
      call kxtrct('FROM', t1, 4_ip, wordsq, found, substr)
      call check(found .and. wordsq == ' TO 1 January 1987' .and. substr == '1 October 1984 12:00:00', &
                 'kxtrct, example 2: ' // trim(wordsq) // '|' // substr)
      wordsq = 'ADDRESS: 4800 OAK GROVE DRIVE PHONE: 354-4321 '
      call kxtrct('ADDRESS:', t2, 3_ip, wordsq, found, substr)
      call check(found .and. wordsq == ' PHONE: 354-4321' .and. substr == '4800 OAK GROVE DRIVE', &
                 'kxtrct, example 3: ' // trim(wordsq) // '|' // substr)
      wordsq = 'ADDRESS: 4800 OAK GROVE DRIVE PHONE: 354-4321 '
      call kxtrct('NAME:', t2, 3_ip, wordsq, found, substr)
      call check(.not. found .and. wordsq == 'ADDRESS: 4800 OAK GROVE DRIVE PHONE: 354-4321' &
                 .and. substr == ' ', 'kxtrct, example 4')
      wordsq = 'NAME: '
      call kxtrct('NAME:', t2, 3_ip, wordsq, found, substr)
      call check(found .and. wordsq == ' ' .and. substr == ' ', 'kxtrct, keyword alone')
   end subroutine test_kxtrct

   !> [[lbuild]] (the examples of its documentation), [[lparse]], [[lparsm]].
   subroutine test_lists()
      character(10) :: items(8)
      character(60) :: list
      integer(ip) :: n
      items(1:7) = [character(10) :: 'A', '  number', 'of', ' words', 'separated', '  by', 'spaces']
      call lbuild(items, 7_ip, ' ', list)
      call check(list == 'A number of words separated by spaces', 'lbuild, example 1: ' // list)
      items = [character(10) :: ' ', ' ', 'option1', ' ', 'option2', ' ', ' ', ' ']
      call lbuild(items, 8_ip, '/', list)
      call check(list == '//option1//option2///', 'lbuild, example 2: ' // list)
      items(1:4) = [character(10) :: 'Bob', 'Carol', 'Ted', 'Alice']
      call lbuild(items, 4_ip, ' and ', list)
      call check(list == 'Bob and Carol and Ted and Alice', 'lbuild, example 3: ' // list)
      call lbuild(items, 0_ip, ',', list)
      call check(list == ' ', 'lbuild, no items')
      call lparse('a, b,', ',', 8_ip, n, items)
      call check(n == 3 .and. items(1) == 'a' .and. items(2) == 'b' .and. items(3) == ' ', 'lparse, final delimiter')
      call lparsm(' ', ',;', 8_ip, n, items)
      call check(n == 1 .and. items(1) == ' ', 'lparsm, blank list')
      call lparsm('x;y,', ',;', 8_ip, n, items)
      call check(n == 3 .and. items(2) == 'y' .and. items(3) == ' ', 'lparsm, final delimiter')
   end subroutine test_lists

   !> [[shiftl]], [[shiftr]], [[rjust]]: the examples of their documentation.
   subroutine test_shifts()
      character(5) :: s5
      character(6) :: s6
      character(3) :: short
      character(10) :: long
      call shiftl('abcde', 2_ip, ' ', s5)
      call check(s5 == 'cde  ', 'shiftl twice')
      call shiftr('abcde', 1_ip, ' ', s5)
      call check(s5 == ' abcd', 'shiftr once')
      call shiftr('12345 ', 1_ip, '.', s6)
      call check(s6 == '.12345', 'shiftr with fill')
      call shiftl('Apple ', 10_ip, '.', s6)
      call check(s6 == '......', 'shiftl ten times')
      call shiftr('abcde ', 2_ip, '-', short)
      call check(short == '--a', 'shiftr into a short string')
      call shiftr('abcde ', 2_ip, '-', long)
      call check(long == '--abcd', 'shiftr into a long string')
      call shiftl('abcde ', 2_ip, '-', short)
      call check(short == 'cde', 'shiftl into a short string')
      ! The input is shifted, filled to its length, then padded with blanks
      ! (SPICELIB's documentation had 'cde ..     ', corrected).
      call shiftl('abcde ', 2_ip, '-', long)
      call check(long == 'cde --', 'shiftl into a long string: ' // long)
      call shiftl('abc', 0_ip, '-', s5)
      call check(s5 == 'abc', 'shiftl by zero')
      call shiftl('abc', -1_ip, '-', s5)
      call check(s5 == 'abc', 'shiftl by a negative count')
      call rjust(' ', s5)
      call check(s5 == ' ', 'rjust of a blank string')
      call rjust('abcdef', short)
      call check(short == 'def', 'rjust into a short string: ' // short)
      call rjust(' ab ', s6)
      call check(s6 == '    ab', 'rjust')
   end subroutine test_shifts

   !> [[cposr]], [[ncposr]] (the examples of their documentation),
   !> [[cpos]], [[ncpos]], [[pos]], [[posr]].
   subroutine test_searches()
      character(*), parameter :: s = 'BOB, JOHN, TED, AND MARTIN    '
      character(*), parameter :: letters = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
      integer(ip), parameter :: starts(12) = [30, 29, 28, 27, 26, 19, 15, 14, 10, 9, 4, 3]
      integer(ip), parameter :: found(12) = [30, 29, 28, 27, 20, 16, 15, 11, 10, 5, 4, 0]
      integer :: i
      do i = 1, size(starts)
         call check(cposr(s, ' ,', starts(i)) == found(i), 'cposr')
         call check(ncposr(s, letters, starts(i)) == found(i), 'ncposr')
      end do
      call check(cposr(s, ' ,', 231_ip) == 30 .and. cposr(s, ' ,', 31_ip) == 30 .and. cposr(s, ' ,', 0_ip) == 0 &
                 .and. cposr(s, ' ,', -10_ip) == 0, 'cposr, start out of bounds')
      call check(cposr(s, 'JOHN', 23_ip) == 18 .and. cposr(s, 'OHNJ', 23_ip) == 18 .and. cposr(s, 'NJOH', 23_ip) == 18, &
                 'cposr, order within chars')
      call check(ncposr(s, letters, 0_ip) == 0 .and. ncposr(s, letters, -4_ip) == 0 &
                 .and. ncposr(s, letters, 31_ip) == 30 .and. ncposr(s, letters, 123_ip) == 30, &
                 'ncposr, start out of bounds')
      call check(ncposr(s, 'JOHN', 7_ip) == 5 .and. ncposr(s, 'OHJN', 7_ip) == 5, 'ncposr, order within chars')
      call check(ncposr('aaa', 'a', 3_ip) == 0, 'ncposr, not found')
      call check(cpos(s, ',', 6_ip) == 10 .and. cpos('abc', 'x', 1_ip) == 0 .and. cpos('abc', 'a', 5_ip) == 0, 'cpos')
      call check(ncpos('aab', 'a', 1_ip) == 3 .and. ncpos('aaa', 'a', 1_ip) == 0, 'ncpos')
      call check(pos(s, 'JOHN', 1_ip) == 6 .and. pos('abc', 'x', 1_ip) == 0, 'pos')
      call check(posr(s, ', ', 30_ip) == 15 .and. posr('abc', 'x', 3_ip) == 0, 'posr')
   end subroutine test_searches

   !> [[parsqs]] (the examples of its documentation and every error) and
   !> [[lxqstr]] (the examples of its documentation).
   subroutine test_quoted()
      character(*), parameter :: dq = '"'
      character(40) :: value
      character(80) :: errmsg
      character(3) :: short
      integer(ip) :: length, ptr, last, nchar
      logical :: error
      call parsqs('"SPICE"', dq, value, length, error, errmsg, ptr)
      call check(.not. error .and. value == 'SPICE' .and. length == 5, 'parsqs "SPICE"')
      call parsqs('"""SPICE"" system"', dq, value, length, error, errmsg, ptr)
      call check(.not. error .and. value == '"SPICE" system' .and. length == 14, 'parsqs, doubled quotes')
      call parsqs('" "', dq, value, length, error, errmsg, ptr)
      call check(.not. error .and. value == ' ' .and. length == 1, 'parsqs, one blank')
      call parsqs('"SPICE"', '''', value, length, error, errmsg, ptr)
      call check(error .and. errmsg == 'String token does not start with quote character', &
                 'parsqs, other quote: ' // errmsg)
      call parsqs('''''', '''', value, length, error, errmsg, ptr)
      call check(error .and. errmsg == 'Null (zero length) string token', 'parsqs, null token: ' // errmsg)
      ! SPICELIB's PARSQS did not return after the error for a blank QCHAR:
      ! a later message replaced it. PEPPER returns.
      call parsqs('"SPICE"', ' ', value, length, error, errmsg, ptr)
      call check(error .and. errmsg == 'The quote character must be non-blank, but isn''t' .and. ptr == 1, &
                 'parsqs, blank quote: ' // errmsg)
      call parsqs('   ', dq, value, length, error, errmsg, ptr)
      call check(error .and. errmsg == 'Blank input string', 'parsqs, blank string: ' // errmsg)
      call parsqs('"SPICE', dq, value, length, error, errmsg, ptr)
      call check(error .and. errmsg == 'String token does not end with quote character', &
                 'parsqs, no final quote: ' // errmsg)
      call parsqs('"ab"c"', dq, value, length, error, errmsg, ptr)
      call check(error .and. errmsg == 'Interior quote character is not doubled' .and. ptr == 4, &
                 'parsqs, single interior quote: ' // errmsg)
      call parsqs('"ab""', dq, value, length, error, errmsg, ptr)
      call check(error .and. ptr == 4, 'parsqs, doubled final quote: ' // errmsg)
      call parsqs('"SPICE"', dq, short, length, error, errmsg, ptr)
      call check(error .and. short == 'SPI' .and. errmsg(1:22) == 'Output string too shor', &
                 'parsqs, short output: ' // errmsg)
      call lxqstr('The "SPICE" system', dq, 5_ip, last, nchar)
      call check(last == 11 .and. nchar == 7, 'lxqstr 1')
      call lxqstr('The "SPICE" system', dq, 1_ip, last, nchar)
      call check(last == 0 .and. nchar == 0, 'lxqstr 2')
      call lxqstr('The "SPICE" system', '''', 5_ip, last, nchar)
      call check(last == 4 .and. nchar == 0, 'lxqstr 3')
      call lxqstr('The """SPICE"" system"', dq, 5_ip, last, nchar)
      call check(last == 22 .and. nchar == 18, 'lxqstr 4')
      call lxqstr('The """SPICE"""" system', dq, 5_ip, last, nchar)
      call check(last == 15 .and. nchar == 11, 'lxqstr 5')
      call lxqstr('The &&&SPICE system', '&', 5_ip, last, nchar)
      call check(last == 6 .and. nchar == 2, 'lxqstr 6')
      call lxqstr(''' ''', '''', 1_ip, last, nchar)
      call check(last == 3 .and. nchar == 3, 'lxqstr 7')
      call lxqstr('''''', '''', 1_ip, last, nchar)
      call check(last == 2 .and. nchar == 2, 'lxqstr 8')
      call lxqstr('"abc', dq, 1_ip, last, nchar)
      call check(last == 0 .and. nchar == 0, 'lxqstr, no closing quote')
   end subroutine test_quoted

   !> [[frstpc]], [[lastpc]], [[frstnp]], [[pcwid]], [[nbwid]], [[nblen]],
   !> [[quote]], [[eqchr]], [[nechr]], [[lx4uns]], [[zzinssub]], [[zzrepsub]].
   subroutine test_misc()
      character(10) :: s
      character(47) :: arr(4)
      character(60) :: out
      character(3) :: out3
      character(9) :: inplace
      integer(ip) :: last, nchar, i
      s = ' ' // achar(2) // achar(3) // 'ABC' // achar(7) // achar(8) // achar(9) // ' '
      call check(frstpc(s) == 4 .and. lastpc(s) == 6 .and. frstnp(s) == 2, 'frstpc, lastpc, frstnp')
      call check(frstpc(' ') == 0 .and. lastpc(' ') == 0 .and. lastpc(achar(1)) == 0 .and. frstnp('abc') == 0, &
                 'frstpc, lastpc, frstnp of blank and non-printing strings')
      arr = [character(47) :: 'A string of medium length', 'A very long string, much longer than the rest', &
             'Shorter', 'Short']
      call check(nbwid(arr, 4_ip) == 45 .and. nbwid(arr, 0_ip) == 0, 'nbwid')
      do i = 1, 4
         arr(i)(len_trim(arr(i)) + 1:) = repeat(achar(0), 47)
      end do
      ! SPICELIB's PCWID returned 47 here (its test of non-printing
      ! characters used .AND. for .OR.); PEPPER gives the documented 45.
      call check(pcwid(arr, 4_ip) == 45, 'pcwid, null padding')
      call check(pcwid([character(3) :: achar(0)//achar(0)//achar(0), achar(127)//'  '], 2_ip) == 0, &
                 'pcwid, no printable character')
      arr(2) = 'A very long string, much longer than the others'
      call check(pcwid(arr, 4_ip) == 47 .and. pcwid(arr, 0_ip) == 0, 'pcwid, full element')
      call check(nblen('ABCDE') == 5 .and. nblen('AN EXAMPLE') == 10 .and. nblen('   AN EXAMPLE  ') == 10 &
                 .and. nblen('               ') == 0, 'nblen')
      call quote('    This string has leading and trailing blanks  ', '(', ')', out)
      call check(out == '(This string has leading and trailing blanks)', 'quote: ' // out)
      call quote('         ', '(', ')', out)
      call check(out == '( )', 'quote of a blank string: ' // out)
      call check(eqchr(char(200), char(200)) .and. .not. eqchr(char(200), char(201)) .and. eqchr('a', 'A'), &
                 'eqchr')
      call check(nechr(char(200), char(201)) .and. .not. nechr(char(200), char(200)) .and. .not. nechr('b', 'B'), &
                 'nechr')
      call lx4uns('123', 0_ip, last, nchar)
      call check(nchar == 0 .and. last == -1, 'lx4uns, first out of range')
      call lx4uns('a123b', 2_ip, last, nchar)
      call check(nchar == 3 .and. last == 4, 'lx4uns')
      call zzinssub('abc', 'x', 4_ip, out3)
      call check(out3 == 'abc', 'zzinssub past the end of the output')
      call zzrepsub('abcdef', 2_ip, 4_ip, 'XY', out)
      call check(out == 'aXYef', 'zzrepsub')
      ! RIGHT < LEFT-1: no substitution. SPICELIB left OUT unset (equal to
      ! IN only in place); PEPPER sets OUT = IN.
      out = 'junk'
      call zzrepsub('abcdef', 5_ip, 2_ip, 'XY', out)
      call check(out == 'abcdef', 'zzrepsub, right < left-1: ' // out)
      inplace = 'abcdef'
      call zzrepsub_inplace(inplace, 5_ip, 2_ip, 'XY')
      call check(inplace == 'abcdef', 'zzrepsub_inplace, right < left-1')
   end subroutine test_misc

   !> The errors of [[nparsd]] and [[nparsi]]: unexpected characters in
   !> each state, exponents out of range and integers out of range.
   subroutine test_nparse_errors()
      character(16), parameter :: bad(10) = [character(16) :: char(200) // '1', '1P', 'I', 'PI3', '1e5e3', &
                                             '1e+-5', '1.2.3', '1e99999', 'x', '+-1']
      character(80) :: error
      real(wp) :: x
      integer(ip) :: ptr, n
      integer :: i
      do i = 1, size(bad)
         call nparsd(bad(i), x, error, ptr)
         call check(error /= ' ' .and. ptr > 0, 'nparsd error for ' // trim(bad(i)))
      end do
      call nparsd('PI', x, error, ptr)
      call check(error == ' ' .and. abs(x - acos(-1.0_wp)) < 1e-15_wp, 'nparsd PI')
      call nparsd('-2.5e2', x, error, ptr)
      call check(error == ' ' .and. x == -250.0_wp, 'nparsd -2.5e2')
      call nparsi('3e10', n, error, ptr)
      call check(error /= ' ' .and. ptr == 1, 'nparsi, out of range: ' // error)
      call nparsi('-12', n, error, ptr)
      call check(error == ' ' .and. n == -12, 'nparsi -12')
   end subroutine test_nparse_errors

   !> [[hx2int]]: the examples of its documentation.
   subroutine test_hx2int()
      character(80) :: errmsg
      integer(ip) :: number
      logical :: error
      character(12), parameter :: hex(11) = [character(12) :: '1', '-1', 'DF', 'Df', '+3ABC', 'ff', '-20', &
                                             '0', '7FFFFFFF', '-7FFFFFFF', '-80000000']
      integer(ip), parameter :: values(11) = [1_ip, -1_ip, 223_ip, 223_ip, 15036_ip, 255_ip, -32_ip, 0_ip, &
                                              2147483647_ip, -2147483647_ip, -huge(1_ip) - 1_ip]
      integer :: i
      do i = 1, size(hex)
         call ctx%hx2int(hex(i), number, error, errmsg)
         call check(.not. error .and. number == values(i) .and. errmsg == ' ', 'hx2int ' // hex(i))
      end do
      call ctx%hx2int('  -1a  ', number, error, errmsg)
      call check(.not. error .and. number == -26, 'hx2int with blanks')
      call ctx%hx2int(' ', number, error, errmsg)
      call check(error .and. errmsg == 'ERROR: A blank input string is not allowed.', 'hx2int blank: ' // errmsg)
      call ctx%hx2int('-AB238Q', number, error, errmsg)
      call check(error .and. errmsg == 'ERROR: Illegal character ''Q'' encountered.', 'hx2int -AB238Q: ' // errmsg)
      call ctx%hx2int('AB238Q', number, error, errmsg)
      call check(error .and. errmsg == 'ERROR: Illegal character ''Q'' encountered.', 'hx2int AB238Q: ' // errmsg)
      call ctx%hx2int('- AAA', number, error, errmsg)
      call check(error .and. errmsg == 'ERROR: Illegal character '' '' encountered.', 'hx2int - AAA: ' // errmsg)
      call ctx%hx2int('80000000', number, error, errmsg)
      call check(error .and. errmsg == 'ERROR: Integer too large to be represented.', 'hx2int 80000000: ' // errmsg)
      call ctx%hx2int('-800F0000', number, error, errmsg)
      call check(error .and. errmsg == 'ERROR: Integer too small to be represented.', 'hx2int -800F0000: ' // errmsg)
      call ctx%hx2int('-80000001', number, error, errmsg)
      call check(error .and. errmsg == 'ERROR: Integer too small to be represented.', 'hx2int -80000001: ' // errmsg)
      call ctx%hx2int('100000000', number, error, errmsg)
      call check(error .and. errmsg == 'ERROR: Integer too large to be represented.', 'hx2int 100000000: ' // errmsg)
      call expect_ok('hx2int')
   end subroutine test_hx2int

   !> [[cyclec]], [[shiftc]], [[repsub]], [[remsub]], [[chckid]], with
   !> their errors, and their immediate return when an error is signaled.
   subroutine test_text_routines()
      character(5) :: s5
      character(6) :: s6
      character(60) :: out
      character(3) :: out3
      call ctx%cyclec('abcde', 'L', 2_ip, s5)
      call check(s5 == 'cdeab', 'cyclec left twice')
      call ctx%cyclec('abcde ', 'l', 2_ip, s6)
      call check(s6 == 'cde ab', 'cyclec left twice, trailing blank')
      call ctx%cyclec('abcde', 'R', 1_ip, s5)
      call check(s5 == 'eabcd', 'cyclec right once')
      call ctx%cyclec('abcdef', 'r', -2_ip, s6)
      call check(s6 == 'cdefab', 'cyclec right -2')
      call ctx%cyclec('abcdef', 'R', 3_ip, out3)
      call check(out3 == 'def', 'cyclec into a short string')
      ! A multiple of the length: SPICELIB returned without setting OUTSTR
      ! (its examples held only in place); PEPPER sets OUTSTR = INSTR.
      s6 = 'junk'
      call ctx%cyclec('Apple ', 'L', 6_ip, s6)
      call check(s6 == 'Apple ', 'cyclec left six times: ' // s6)
      s6 = 'junk'
      call ctx%cyclec('Apple ', 'R', 24_ip, s6)
      call check(s6 == 'Apple ', 'cyclec right twenty-four times: ' // s6)
      out = repeat('x', len(out))
      call ctx%cyclec('abc', 'L', 1_ip, out)
      call check(out == 'bca', 'cyclec into a longer string (blank-padded): ' // out)
      call ctx%cyclec('', 'L', 1_ip, s5)
      call check(s5 == ' ', 'cyclec of an empty string')
      call expect_ok('cyclec')
      call ctx%cyclec('abc', 'X', 1_ip, s5)
      call expect_error('SPICE(INVALIDDIRECTION)', 'cyclec, bad direction')
      ! shiftc
      call ctx%shiftc('abcde', 'L', 2_ip, ' ', s5)
      call check(s5 == 'cde  ', 'shiftc L 2')
      call ctx%shiftc('abcde', 'l', -1_ip, ' ', s5)
      call check(s5 == ' abcd', 'shiftc l -1')
      call ctx%shiftc('12345 ', 'R', 1_ip, '.', s6)
      call check(s6 == '.12345', 'shiftc R 1')
      call ctx%shiftc('abcde', 'r', -2_ip, '.', s5)
      call check(s5 == 'cde..', 'shiftc r -2')
      call expect_ok('shiftc')
      call ctx%shiftc('abcde', 'U', 1_ip, ' ', s5)
      call expect_error('SPICE(ILLEGSHIFTDIR)', 'shiftc, bad direction')
      ! repsub
      call ctx%repsub('The defendant,, was found innocent.', 15_ip, 14_ip, ' Imelda Marcos', out)
      call check(out == 'The defendant, Imelda Marcos, was found innocent.', 'repsub, insertion: ' // out)
      call ctx%repsub('ABCDEFG', 2_ip, 5_ip, 'x', out)
      call check(out == 'AxFG', 'repsub, shorter replacement: ' // out)
      call ctx%repsub('ABCDEFG', 2_ip, 2_ip, 'xyz', out)
      call check(out == 'AxyzCDEFG', 'repsub, longer replacement: ' // out)
      call expect_ok('repsub')
      call ctx%repsub('ABC', 0_ip, 1_ip, 'x', out)
      call expect_error('SPICE(BEFOREBEGSTR)', 'repsub, left < 1')
      call ctx%repsub('ABC', 2_ip, 4_ip, 'x', out)
      call expect_error('SPICE(PASTENDSTR)', 'repsub, right past the end')
      call ctx%repsub('ABC', 3_ip, 1_ip, 'x', out)
      call expect_error('SPICE(BADSUBSTR)', 'repsub, right < left-1')
      ! remsub
      call ctx%remsub('ABCDEFGHIJ', 3_ip, 5_ip, out)
      call check(out == 'ABFGHIJ', 'remsub 1: ' // out)
      call ctx%remsub('The best rabbit', 5_ip, 8_ip, out)
      call check(out == 'The  rabbit', 'remsub 2: ' // out)
      call ctx%remsub('The other woman', 1_ip, 4_ip, out)
      call check(out == 'other woman', 'remsub 3: ' // out)
      call ctx%remsub('An Apple a day', 2_ip, 2_ip, out)
      call check(out == 'A Apple a day', 'remsub 4: ' // out)
      call expect_ok('remsub')
      call ctx%remsub('An Apple a day', 5_ip, 2_ip, out)
      call expect_error('SPICE(INVALIDINDEX)', 'remsub, left > right')
      call ctx%remsub('An Apple a day', 0_ip, 0_ip, out)
      call expect_error('SPICE(INVALIDINDEX)', 'remsub, 0')
      call ctx%remsub('An Apple a day', -3_ip, 3_ip, out)
      call expect_error('SPICE(INVALIDINDEX)', 'remsub, negative left')
      ! chckid
      call ctx%chckid('frame name', 10_ip, 'J2000')
      call expect_ok('chckid, valid ID')
      call ctx%chckid('frame' // achar(1), 10_ip, 'J2000')
      call expect_error('SPICE(NONPRINTABLECHARS)', 'chckid, non-printing class')
      call ctx%chckid('frame name', 0_ip, 'J2000')
      call expect_error('SPICE(INVALIDCOUNT)', 'chckid, maxlen 0')
      call ctx%chckid('frame name', 3_ip, 'J2000')
      call expect_error('SPICE(IDSTRINGTOOLONG)', 'chckid, long ID')
      call ctx%chckid(' ', 3_ip, 'J2000')
      call expect_error('SPICE(IDSTRINGTOOLONG)', 'chckid, long ID, blank class')
      call ctx%chckid('frame name', 10_ip, 'J2' // achar(9) // '000')
      call expect_error('SPICE(NONPRINTABLECHARS)', 'chckid, non-printing ID')
      call ctx%chckid(' ', 10_ip, 'J2' // achar(9) // '000')
      call expect_error('SPICE(NONPRINTABLECHARS)', 'chckid, non-printing ID, blank class')
      ! nothing happens when an error was signaled
      call ctx%sigerr('SPICE(TESTERROR)')
      call ctx%cyclec('abcde', 'L', 1_ip, s5)
      call ctx%shiftc('abcde', 'L', 1_ip, ' ', s5)
      call ctx%repsub('ABC', 1_ip, 1_ip, 'x', out)
      call ctx%remsub('ABC', 1_ip, 1_ip, out)
      call ctx%chckid('frame name', 0_ip, 'J2000')
      call expect_error('SPICE(TESTERROR)', 'text routines when failed')
   end subroutine test_text_routines

   !> Delete the text file if it exists.
   subroutine delete_file()
      integer :: unit
      logical :: exists
      inquire (file=textfile, exist=exists)
      if (exists) then
         open (newunit=unit, file=textfile, status='old')
         close (unit, status='delete')
      end if
   end subroutine delete_file

   !> [[locln]] (the examples of its documentation) and [[countc]] on a
   !> text file. (Line 28 of SPICELIB's example file was 'BEGIN POEM', a typo
   !> for 'END POEM', corrected in PEPPER's header.)
   subroutine test_text_file()
      character(48), parameter :: lines(34) = [character(48) :: &
         'BEGIN POEM', '   Oh snail,', '   Climb Mount Fuji,', '   But slowly, slowly!', 'END POEM', ' ', &
         'BEGIN PROSE', '   Lady, one of us has this book open', '   to the wrong page.', 'END PROSE', ' ', &
         'BEGIN POEM', '   John Keats, John Keats,', '   John,', '   Put your scarf on.', 'END POEM', ' ', &
         'BEGIN QUOTE', '   That''s not writing. That''s typing.', ' ', &
         '            (Truman Capote on Jack Kerouac)', 'END QUOTE', ' ', &
         'BEGIN POEM', '   Twice five syllables', '   Plus seven isn''t much, but', '   That''s haiku for you.', &
         'END POEM', ' ', 'BEGIN EQUATION', '         2', '   e = mc', 'END EQUATION', &
         'a' // achar(9) // 'tab']
      character(80) :: line
      integer :: unit, i
      integer(ip) :: iunit, b, e, n
      logical :: found
      call delete_file()
      open (newunit=unit, file=textfile, status='new', action='write')
      do i = 1, size(lines)
         write (unit, '(a)') trim(lines(i))
      end do
      close (unit)
      open (newunit=unit, file=textfile, status='old', action='read')
      iunit = int(unit, ip)
      ! example 1: line numbers relative to the position of the file
      call ctx%locln(iunit, 'BEGIN POEM', 'END POEM', line, b, e, found)
      call check(found .and. b == 1 .and. e == 5, 'locln, first poem')
      call ctx%locln(iunit, 'BEGIN POEM', 'END POEM', line, b, e, found)
      call check(found .and. b == 7 .and. e == 11, 'locln, second poem')
      call ctx%locln(iunit, 'BEGIN POEM', 'END POEM', line, b, e, found)
      call check(found .and. b == 8 .and. e == 12, 'locln, third poem')
      call ctx%locln(iunit, 'BEGIN POEM', 'END POEM', line, b, e, found)
      call check(.not. found, 'locln, no more poems')
      ! example 2: case is significant
      rewind (unit)
      call ctx%locln(iunit, 'begin poem', 'end poem', line, b, e, found)
      call check(.not. found, 'locln, case is significant')
      ! example 3: blank markers
      rewind (unit)
      call ctx%locln(iunit, ' ', 'BEGIN PROSE', line, b, e, found)
      call check(found .and. b == 1 .and. e == 7, 'locln, blank begin marker')
      rewind (unit)
      call ctx%locln(iunit, 'BEGIN QUOTE', ' ', line, b, e, found)
      call check(found .and. b == 18 .and. e == size(lines), 'locln, blank end marker')
      ! example 4: the same marker
      rewind (unit)
      call ctx%locln(iunit, 'BEGIN POEM', 'BEGIN POEM', line, b, e, found)
      call check(found .and. b == 1 .and. e == 12, 'locln, the same marker')
      call expect_ok('locln')
      ! countc
      n = ctx%countc(iunit, 1_ip, 5_ip, line)
      call check(n == sum(len_trim(lines(1:5))), 'countc, lines 1 to 5')
      n = ctx%countc(iunit, 12_ip, 33_ip, line)
      call check(n == sum(len_trim(lines(12:33))), 'countc, lines 12 to 33')
      call expect_ok('countc')
      n = ctx%countc(iunit, 5_ip, 4_ip, line)
      call expect_error('SPICE(CANNOTFINDGRP)', 'countc, bline > eline')
      n = ctx%countc(iunit, 0_ip, 4_ip, line)
      call expect_error('SPICE(CANNOTFINDGRP)', 'countc, bline 0')
      n = ctx%countc(iunit, 35_ip, 40_ip, line)
      call expect_error('SPICE(CANNOTFINDGRP)', 'countc, past the end of the file')
      n = ctx%countc(iunit, 30_ip, 34_ip, line)
      call expect_error('SPICE(INVALIDTEXT)', 'countc, non-printing character')
      ! nothing happens when an error was signaled
      call ctx%sigerr('SPICE(TESTERROR)')
      n = ctx%countc(iunit, 1_ip, 5_ip, line)
      call check(n == 0, 'countc when failed')
      found = .true.
      call ctx%locln(iunit, ' ', ' ', line, b, e, found)
      call expect_error('SPICE(TESTERROR)', 'text file routines when failed')
      close (unit)
      ! read errors: the file connected for unformatted access
      open (newunit=unit, file=textfile, status='old', action='read', form='unformatted', access='sequential')
      iunit = int(unit, ip)
      n = ctx%countc(iunit, 1_ip, 5_ip, line)
      call expect_error('SPICE(FILEREADFAILED)', 'countc, read error')
      call ctx%locln(iunit, 'BEGIN POEM', 'END POEM', line, b, e, found)
      call expect_error('SPICE(FILEREADFAILED)', 'locln, read error')
      close (unit)
      call delete_file()
   end subroutine test_text_file

   !> [[locati]]: identifiers in a list, the most recent first, and an
   !> invalid head of the list.
   subroutine test_locati()
      integer(ip), parameter :: lbpool = -5  ! lower bound of a linked list pool
      integer(ip) :: list(1, 3), pool(2, lbpool:3), at, first
      logical :: presnt
      call ctx%lnkini(3_ip, pool)
      at = 0
      call ctx%locati([7_ip], 1_ip, list, pool, at, presnt)
      call check(.not. presnt .and. at == 1 .and. list(1, 1) == 7, 'locati, first identifier')
      first = at
      call ctx%locati([8_ip], 1_ip, list, pool, at, presnt)
      call check(.not. presnt .and. list(1, at) == 8, 'locati, second identifier')
      call ctx%locati([7_ip], 1_ip, list, pool, at, presnt)
      call check(presnt .and. at == first, 'locati, identifier present')
      call expect_ok('locati')
      at = 0
      call ctx%locati([9_ip], 1_ip, list, pool, at, presnt)
      call expect_error('SPICE(ADDRESSOUTOFBOUNDS)', 'locati, head 0')
   end subroutine test_locati

end program test_strings
