!> DAS files through the module API: the text transfer format (DASBT
!> writes it, DASTB reads it back: the same comments and data, and a
!> damaged transfer file is refused with the right error), the encoding
!> of characters (WRENCC, RDENCC), text lines (WRITLA, READLA), the
!> comment area (DASAC, DASEC, DASDC, DASRCR, DASACU, DASECU), updates
!> through the record buffers, files of several directory records, and the
!> errors of the record and file-summary routines.
program test_das

   use, intrinsic :: iso_fortran_env, only: int64
   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context, zzdasgrd, zzdasgri

   implicit none

   character(*), parameter :: das1 = 'test_das_1.das'  !! the DAS written by the test
   character(*), parameter :: das2 = 'test_das_2.das'  !! the DAS read back from text
   character(*), parameter :: xfr = 'test_das.xfr'  !! the transfer file
   character(*), parameter :: bad = 'test_das_bad.xfr'  !! a damaged transfer file
   character(*), parameter :: txt = 'test_das.txt'  !! a text file (comments, lines)
   integer(ip), parameter :: nchars = 5000  !! characters in the test DAS (more than one transfer block)
   integer(ip), parameter :: ndps = 1500  !! doubles in the test DAS
   integer(ip), parameter :: nints = 2500  !! integers in the test DAS
   integer(ip), parameter :: ncom = 40  !! comment lines in the test DAS
   integer(ip), parameter :: maxlin = 20000  !! lines of a transfer file held in memory
   type(pepper_instance), target :: spice
   type(pepper_context) :: ctx
   character(80) :: comments(ncom)
   character(200), allocatable :: lines(:)
   integer :: nlines
   integer :: failures = 0

   ctx = spice%new_context()
   allocate (lines(maxlin))
   call make_comments()
   call remove_all()

   call test_encoding()
   call test_lines()
   call test_transfer_round_trip()
   call test_transfer_variants()
   call test_transfer_errors()
   call test_dasbt_errors()
   call test_comment_area()
   call test_comment_units()
   call test_record_errors()
   call test_summary_errors()
   call test_io_errors()
   call test_updates()
   call test_directories()
   call test_misc_errors()

   call ctx%close_unloaded_files()
   call remove_all()

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_das: all checks passed'

contains

   !> Count and report a failed check.
   subroutine check(ok, what)
      logical, intent(in) :: ok  !! the check passed
      character(*), intent(in) :: what  !! what was checked
      character(1840) :: msg
      if (.not. ok) then
         failures = failures + 1
         print '(2a)', 'FAILED: ', what
         if (ctx%failed()) then
            call ctx%getmsg('LONG', msg)
            print '(2a)', '   ', trim(msg)
         end if
      end if
   end subroutine check

   !> Check that the last call signalled the short error `short`, then
   !> clear the error.
   subroutine check_error(short, what)
      character(*), intent(in) :: short  !! the expected short error message
      character(*), intent(in) :: what  !! what was checked
      character(80) :: msg
      character(1840) :: long
      msg = ' '
      if (ctx%failed()) call ctx%getmsg('SHORT', msg)
      if (msg /= short) then
         failures = failures + 1
         print '(4a)', 'FAILED: ', what, ': expected ', short
         if (ctx%failed()) then
            call ctx%getmsg('LONG', long)
            print '(4a)', '   got ', trim(msg), ': ', trim(long)
         else
            print '(a)', '   no error'
         end if
      end if
      call ctx%reset()
   end subroutine check_error

   !> Check that no error was signalled; clear it if one was.
   subroutine check_ok(what)
      character(*), intent(in) :: what  !! what was checked
      call check(.not. ctx%failed(), what)
      call ctx%reset()
   end subroutine check_ok

   !> Remove a file if it exists.
   subroutine remove(name)
      character(*), intent(in) :: name  !! the file
      integer :: unit, ios
      logical :: still_open
      inquire (file=name, opened=still_open)
      if (still_open) error stop 'a file to delete is still open (Windows cannot delete it): '//name
      open (newunit=unit, file=name, status='old', iostat=ios)
      if (ios == 0) close (unit, status='delete')
   end subroutine remove

   !> Remove all the test's files.
   subroutine remove_all()
      call remove(das1)
      call remove(das2)
      call remove(xfr)
      call remove(bad)
      call remove(txt)
   end subroutine remove_all

   !> Close a DAS file that an error left open (if it is open), and clear
   !> the error.
   subroutine close_if_open(name)
      character(*), intent(in) :: name  !! the file
      integer(ip) :: h
      call ctx%reset()
      call ctx%dasfnh(name, h)
      if (.not. ctx%failed()) call ctx%dascls(h)
      call ctx%reset()
      call ctx%close_unloaded_files()
   end subroutine close_if_open

   !> The comment lines of the test DAS: printable characters, quotes and
   !> blank lines.
   subroutine make_comments()
      integer :: i, j
      do i = 1, ncom
         comments(i) = ' '
         if (mod(i, 7) == 0) cycle  ! a blank line
         do j = 1, 60 + mod(i, 20)
            comments(i)(j:j) = achar(32 + mod(i*7 + j, 95))
         end do
      end do
      comments(3) = 'A line with ''quotes'' and "double quotes" and @ signs.'
   end subroutine make_comments

   !> The character data of the test DAS (all printable characters).
   pure function char_data() result(c)
      character(nchars) :: c  !! the characters
      integer :: i
      do i = 1, nchars
         c(i:i) = achar(32 + mod(i*13, 95))
      end do
   end function char_data

   !> Write a DAS: `nc` characters, `nd` doubles, `ni` integers, and the
   !> comment lines if `with_comments`.
   subroutine make_das(name, nc, nd, ni, with_comments)
      character(*), intent(in) :: name  !! the file
      integer(ip), intent(in) :: nc  !! number of characters
      integer(ip), intent(in) :: nd  !! number of doubles
      integer(ip), intent(in) :: ni  !! number of integers
      logical, intent(in) :: with_comments  !! add the comment lines
      integer(ip) :: h, i
      character(nchars) :: c
      real(wp) :: d(ndps)
      integer(ip) :: k(nints)
      call remove(name)
      c = char_data()
      d = [(real(i, wp)/7.0_wp*(-1.0_wp)**i*10.0_wp**mod(i, 300), i = 1, ndps)]
      ! HUGE and -HUGE: SPICELIB's HX2DP refused values above DPMAX (fixed)
      d(1:5) = [0.0_wp, huge(1.0_wp), -tiny(1.0_wp), 1.0_wp/3.0_wp, -huge(1.0_wp)]
      k = [(i*i*(-1)**i, i = 1, nints)]
      k(1:3) = [huge(0_ip), -huge(0_ip) - 1, 0_ip]
      call ctx%dasonw(name, 'TEST', 'PEPPER DAS test file', 0_ip, h)
      if (with_comments) call ctx%dasac(h, int(ncom, ip), comments)
      if (nc > 0) call ctx%dasadc(h, nc, 1_ip, nchars, [c])
      if (nd > 0) call ctx%dasadd(h, nd, d)
      if (ni > 0) call ctx%dasadi(h, ni, k)
      call ctx%dascls(h)
      call check_ok('make_das '//name)
   end subroutine make_das

   !> Whether two DAS files have the same comments and data.
   logical function same_das(name1, name2) result(same)
      character(*), intent(in) :: name1  !! one file
      character(*), intent(in) :: name2  !! the other
      integer(ip) :: h1, h2, lc1, ld1, li1, lc2, ld2, li2, n1, n2
      character(nchars) :: c1(1), c2(1)
      real(wp) :: d1(ndps), d2(ndps)
      integer(ip) :: k1(nints), k2(nints)
      character(80) :: buf1(ncom + 5), buf2(ncom + 5)
      logical :: done1, done2
      call ctx%dasopr(name1, h1)
      call ctx%dasopr(name2, h2)
      call ctx%daslla(h1, lc1, ld1, li1)
      call ctx%daslla(h2, lc2, ld2, li2)
      same = lc1 == lc2 .and. ld1 == ld2 .and. li1 == li2
      if (same .and. lc1 > 0) then
         c1 = ' '
         c2 = ' '
         call ctx%dasrdc(h1, 1_ip, lc1, 1_ip, nchars, c1)
         call ctx%dasrdc(h2, 1_ip, lc2, 1_ip, nchars, c2)
         same = c1(1) == c2(1)
      end if
      if (same .and. ld1 > 0) then
         call ctx%dasrdd(h1, 1_ip, ld1, d1)
         call ctx%dasrdd(h2, 1_ip, ld2, d2)
         same = all(transfer(d1(:ld1), 0_int64, ld1) == transfer(d2(:ld2), 0_int64, ld2))
      end if
      if (same .and. li1 > 0) then
         call ctx%dasrdi(h1, 1_ip, li1, k1)
         call ctx%dasrdi(h2, 1_ip, li2, k2)
         same = all(k1(:li1) == k2(:li2))
      end if
      if (same) then
         call ctx%dasec(h1, int(size(buf1), ip), n1, buf1, done1)
         call ctx%dasec(h2, int(size(buf2), ip), n2, buf2, done2)
         same = n1 == n2 .and. done1 .and. done2
         if (same) same = all(buf1(:n1) == buf2(:n2))
      end if
      call ctx%dascls(h1)
      call ctx%dascls(h2)
      same = same .and. .not. ctx%failed()
   end function same_das

   !> Read a text file into `lines` (`nlines` of them).
   subroutine read_lines(name)
      character(*), intent(in) :: name  !! the file
      integer :: unit, ios
      open (newunit=unit, file=name, status='old', action='read')
      nlines = 0
      do
         read (unit, '(a)', iostat=ios) lines(nlines + 1)
         if (ios /= 0) exit
         nlines = nlines + 1
      end do
      close (unit)
   end subroutine read_lines

   !> Write `lines(1:n)` to a text file.
   subroutine write_lines(name, n)
      character(*), intent(in) :: name  !! the file
      integer, intent(in) :: n  !! number of lines
      integer :: unit, i
      call remove(name)
      open (newunit=unit, file=name, status='new', action='write')
      do i = 1, n
         write (unit, '(a)') trim(lines(i))
      end do
      close (unit)
   end subroutine write_lines

   !> Convert a transfer file to the binary DAS `binary`: open it, skip
   !> the information line, and call [[dastb]].
   subroutine to_binary(text, binary)
      character(*), intent(in) :: text  !! the transfer file
      character(*), intent(in) :: binary  !! the DAS to create
      integer :: unit
      character(80) :: info
      call remove(binary)
      open (newunit=unit, file=text, status='old', action='read')
      read (unit, '(a)') info
      call ctx%dastb(int(unit, ip), binary)
      close (unit)
   end subroutine to_binary

   !> Convert the binary DAS `binary` to the transfer file `text`.
   subroutine to_text(binary, text)
      character(*), intent(in) :: binary  !! the DAS
      character(*), intent(in) :: text  !! the transfer file to create
      integer :: unit
      call remove(text)
      open (newunit=unit, file=text, status='new', action='write')
      call ctx%dasbt(binary, int(unit, ip))
      close (unit)
   end subroutine to_text

   !> The index of the first line of `lines` that begins with `key`
   !> (after the `skip`-th such line), 0 if none.
   integer function find_line(key, skip) result(k)
      character(*), intent(in) :: key  !! the beginning of the line
      integer, intent(in), optional :: skip  !! number of matches to pass over
      integer :: i, n
      n = 0
      if (present(skip)) n = skip
      do k = 1, nlines
         if (index(adjustl(lines(k)), key) == 1) then
            if (n == 0) return
            n = n - 1
         end if
      end do
      k = 0
   end function find_line

   !> WRENCC and RDENCC: characters (all printable ones, quotes, and the
   !> escape character @) round trip through a text file in several
   !> lines; errors: N < 1, a read past the end, bad encodings.
   subroutine test_encoding()
      character(1) :: chars(500), back(500)
      character(4) :: c4(10), b4(10)
      integer :: unit, i
      do i = 1, size(chars)
         chars(i) = achar(32 + mod(i*11, 95))
      end do
      chars(10:13) = ['''', '@', '@', '''']
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      call ctx%wrencc(int(unit, ip), int(size(chars), ip), chars)
      c4 = ['ab''c', '@@@@', '    ', 'x y ', 'ZZZZ', '~~~~', '1234', '"q" ', '@''@''', 'end.']
      call ctx%wrencc(int(unit, ip), 40_ip, c4)
      call ctx%wrencc(int(unit, ip), 0_ip, c4)
      call check_error('SPICE(INVALIDARGUMENT)', 'wrencc: N < 1')
      close (unit)
      call check_ok('wrencc')
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%rdencc(int(unit, ip), int(size(back), ip), back)
      call check(.not. ctx%failed() .and. all(back == chars), 'rdencc: the characters come back')
      b4 = ' '
      call ctx%rdencc(int(unit, ip), 40_ip, b4)
      call check(.not. ctx%failed() .and. all(b4 == c4), 'rdencc: strings of 4 come back')
      call ctx%rdencc(int(unit, ip), 0_ip, b4)
      call check_error('SPICE(INVALIDARGUMENT)', 'rdencc: N < 1')
      call ctx%rdencc(int(unit, ip), 10_ip, back)
      call check_error('SPICE(FILEREADFAILED)', 'rdencc: past the end of the file')
      close (unit)
      ! bad encodings: lines written by hand
      call rdencc_error(['''ab@ZZcd'''], 'SPICE(DECODINGERROR)', 'rdencc: a bad escape sequence')
   end subroutine test_encoding

   !> Write `text` to a file and read it with RDENCC: check the error.
   subroutine rdencc_error(text, short, what)
      character(*), intent(in) :: text(:)  !! the lines of the file
      character(*), intent(in) :: short  !! the expected short error
      character(*), intent(in) :: what  !! what was checked
      integer :: unit, i
      character(1) :: back(100)
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      do i = 1, size(text)
         write (unit, '(a)') trim(text(i))
      end do
      close (unit)
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%rdencc(int(unit, ip), 10_ip, back)
      close (unit)
      call check_error(short, what)
   end subroutine rdencc_error

   !> WRITLA, WRITLN, READLA and READLN: lines round trip; READLA stops at
   !> MAXLIN and reports the end of the file.
   subroutine test_lines()
      character(40) :: out(5), in(6)
      character(40) :: line
      integer(ip) :: n
      logical :: eof
      integer :: unit
      out = [character(40) :: 'first line', '', '  indented', 'fourth', 'last line']
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      call ctx%writla(5_ip, out, int(unit, ip))
      call ctx%writln('one more', int(unit, ip))
      close (unit)
      call check_ok('writla, writln')
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%readln(int(unit, ip), line, eof)
      call check(line == out(1) .and. .not. eof, 'readln: the first line')
      call ctx%readla(int(unit, ip), 2_ip, n, in, eof)
      call check(n == 2 .and. .not. eof .and. all(in(:2) == out(2:3)), 'readla: the next 2 lines')
      call ctx%readla(int(unit, ip), 5_ip, n, in, eof)
      call check(n == 3 .and. eof .and. all(in(:2) == out(4:5)) .and. in(3) == 'one more', &
                 'readla: the rest, and the end of the file')
      rewind (unit)
      call ctx%readla(int(unit, ip), 6_ip, n, in, eof)
      call ctx%readln(int(unit, ip), line, eof)
      call check(eof, 'readln: the end of the file')
      close (unit)
      call check_ok('readla, readln')
      ! errors: reading from or writing to a unit opened the other way
      open (newunit=unit, file=txt, status='old', action='write', position='append')
      call ctx%readln(int(unit, ip), line, eof)
      call check_error('SPICE(FILEREADFAILED)', 'readln: a unit opened for writing')
      call ctx%readla(int(unit, ip), 5_ip, n, in, eof)
      call check_error('SPICE(FILEREADFAILED)', 'readla: a unit opened for writing')
      close (unit)
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%writln('x', int(unit, ip))
      call check_error('SPICE(FILEWRITEFAILED)', 'writln: a unit opened for reading')
      call ctx%writla(2_ip, out, int(unit, ip))
      call check_error('SPICE(FILEWRITEFAILED)', 'writla: a unit opened for reading')
      close (unit)
      call remove(txt)
   end subroutine test_lines

   !> DASBT writes the test DAS (comments, characters, doubles, integers:
   !> several blocks each) as text; DASTB reads it back: the same.
   subroutine test_transfer_round_trip()
      call make_das(das1, nchars, ndps, nints, .true.)
      call to_text(das1, xfr)
      call check_ok('dasbt')
      call to_binary(xfr, das2)
      call check_ok('dastb')
      call check(same_das(das1, das2), 'DAS transfer round trip: the same comments and data')
      call read_lines(xfr)
      call check(find_line('BEGIN_COMMENT_BLOCK') > 0 .and. find_line('TOTAL_INTEGER_BLOCKS') > 0, &
                 'the transfer file has comment and integer blocks')
   end subroutine test_transfer_round_trip

   !> Round trips of DAS files with some areas empty: no comments; only
   !> integers; only doubles; only characters; nothing at all.
   subroutine test_transfer_variants()
      integer(ip) :: shape(3, 5)
      integer :: k
      shape = reshape([0_ip, 0_ip, 10_ip, 0_ip, 5_ip, 0_ip, 7_ip, 0_ip, 0_ip, 0_ip, 0_ip, 0_ip, &
                       nchars, ndps, nints], [3, 5])
      do k = 1, 5
         call make_das(das1, shape(1, k), shape(2, k), shape(3, k), k == 5 .and. .false.)
         call to_text(das1, xfr)
         call to_binary(xfr, das2)
         call check_ok('transfer variant')
         call check(same_das(das1, das2), 'DAS transfer round trip, some areas empty')
      end do
   end subroutine test_transfer_variants

   !> Replace line `k` of the original transfer file by `new`, convert the
   !> damaged file, and check the error.
   subroutine damaged(k, new, short, what)
      integer, intent(in) :: k  !! the line to replace (0: the file is cut before line -k... see `cut`)
      character(*), intent(in) :: new  !! the new line
      character(*), intent(in) :: short  !! the expected short error
      character(*), intent(in) :: what  !! what was checked
      character(200) :: old
      if (k < 1) then
         call check(.false., 'damaged: no such line: '//what)
         return
      end if
      old = lines(k)
      lines(k) = new
      call write_lines(bad, nlines)
      lines(k) = old
      call to_binary(bad, das2)
      call check_error(short, what)
      call close_if_open(das2)
   end subroutine damaged

   !> Cut the original transfer file before line `k`, convert it, and
   !> check the error.
   subroutine cut(k, short, what)
      integer, intent(in) :: k  !! the first line left out
      character(*), intent(in) :: short  !! the expected short error
      character(*), intent(in) :: what  !! what was checked
      call write_lines(bad, k - 1)
      call to_binary(bad, das2)
      call check_error(short, what)
      call close_if_open(das2)
   end subroutine cut

   !> The damaged transfer files of one area: `b`, `e`, `t` are its begin,
   !> end and total keywords.
   subroutine area_errors(b, e, t)
      character(*), intent(in) :: b  !! the begin block keyword
      character(*), intent(in) :: e  !! the end block keyword
      character(*), intent(in) :: t  !! the total blocks keyword
      character(*), parameter :: err = 'SPICE(BADDASTRANSFERFILE)'
      integer :: kb, ke, kt, nb, cb, nt, ct
      character(100) :: kw
      kb = find_line(b)
      ke = find_line(e)
      kt = find_line(t)
      read (lines(kb)(len(b) + 1:), *) nb, cb
      read (lines(kt)(len(t) + 1:), *) nt, ct
      call damaged(kb, b//' X 5', err, b//': bad block number')
      call damaged(kb, b//' 1 X', err, b//': bad count')
      call damaged(ke, e//' X 5', err, e//': bad block number')
      write (kw, '(a, 1x, i0, a)') e, nb, ' X'
      call damaged(ke, kw, err, e//': bad count')
      write (kw, '(a, 1x, i0, 1x, i0)') e, nb + 1, cb
      call damaged(ke, kw, err, e//': block numbers differ')
      write (kw, '(a, 1x, i0, 1x, i0)') e, nb, cb + 1
      call damaged(ke, kw, err, e//': counts differ')
      call damaged(kt, t//' X 5', err, t//': bad number of blocks')
      write (kw, '(a, 1x, i0, a)') t, nt, ' X'
      call damaged(kt, kw, err, t//': bad count')
      write (kw, '(a, 1x, i0, 1x, i0)') t, nt + 1, ct
      call damaged(kt, kw, err, t//': numbers of blocks differ')
      write (kw, '(a, 1x, i0, 1x, i0)') t, nt, ct + 1
      call damaged(kt, kw, err, t//': counts differ')
      call damaged(kb, 'NOT_A_KEYWORD 1 2', err, b//': unknown keyword')
      call cut(kt, 'SPICE(FILEREADFAILED)', t//': the file ends before the total')
      call damaged(kb + 1, '''@@@''', 'SPICE(DECODINGERROR)', b//': bad data')
   end subroutine area_errors

   !> DASTB refuses damaged transfer files: bad block markers and counts in
   !> each area, unknown keywords, a file that ends early, a bad ID word,
   !> reserved records.
   subroutine test_transfer_errors()
      integer :: unit
      call make_das(das1, nchars, ndps, nints, .true.)
      call to_text(das1, xfr)
      call read_lines(xfr)
      call area_errors('BEGIN_COMMENT_BLOCK', 'END_COMMENT_BLOCK', 'TOTAL_COMMENT_BLOCKS')
      call area_errors('BEGIN_CHARACTER_BLOCK', 'END_CHARACTER_BLOCK', 'TOTAL_CHARACTER_BLOCKS')
      call area_errors('BEGIN_DP_BLOCK', 'END_DP_BLOCK', 'TOTAL_DP_BLOCKS')
      call area_errors('BEGIN_INTEGER_BLOCK', 'END_INTEGER_BLOCK', 'TOTAL_INTEGER_BLOCKS')
      ! the header: ID word, internal file name, reserved records and characters
      call damaged(2, '''DAF/SPK''', 'SPICE(NOTADASFILE)', 'dastb: not a DAS')
      call cut(2, 'SPICE(FILEREADFAILED)', 'dastb: no ID word')
      call cut(3, 'SPICE(FILEREADFAILED)', 'dastb: no internal file name')
      call damaged(4, '''1''', 'SPICE(BADDASFILE)', 'dastb: reserved records')
      call damaged(5, '''1''', 'SPICE(BADDASFILE)', 'dastb: reserved characters')
      call damaged(4, '''Z''', 'SPICE(DECODINGERROR)', 'dastb: bad count of reserved records')
      call damaged(6, '''Z''', 'SPICE(DECODINGERROR)', 'dastb: bad count of comment records')
      call damaged(find_line('TOTAL_COMMENT_BLOCKS') + 1, '''Z''', 'SPICE(DECODINGERROR)', &
                   'dastb: bad count of characters')
      ! a unit opened for writing: nothing can be read
      call remove(bad)
      open (newunit=unit, file=bad, status='new', action='write')
      call ctx%dastb(int(unit, ip), das2)
      close (unit)
      call check_error('SPICE(FILEREADFAILED)', 'dastb: a unit opened for writing')
      call close_if_open(das2)
      call remove(das2)
      call remove(bad)
   end subroutine test_transfer_errors

   !> DASBT errors: a file that is not a DAS, a unit opened for reading,
   !> reserved records in the DAS.
   subroutine test_dasbt_errors()
      integer :: unit
      integer(ip) :: h
      character(8) :: idword
      character(60) :: ifname
      integer(ip) :: nresvr, nresvc, ncomr, ncomc
      call make_das(das1, 10_ip, 10_ip, 10_ip, .false.)
      call remove(xfr)
      open (newunit=unit, file=xfr, status='new', action='write')
      close (unit)
      open (newunit=unit, file=xfr, status='old', action='read')
      call ctx%dasbt(das1, int(unit, ip))
      close (unit)
      call check_error('SPICE(FILEWRITEFAILED)', 'dasbt: a unit opened for reading')
      call close_if_open(das1)
      ! reserved records and characters (not implemented in DAS)
      call ctx%dasopw(das1, h)
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call ctx%daswfr(h, idword, ifname, nresvr, 5_ip, ncomr, ncomc)
      call ctx%dascls(h)
      call check_ok('daswfr: reserved characters')
      call to_text(das1, xfr)
      call check_error('SPICE(BADDASFILE)', 'dasbt: reserved characters')
      call close_if_open(das1)
      ! lines longer than the transfer file's record length: DASBT stops
      ! at the first one (the internal file name; the encoded comments;
      ! the encoded characters)
      call make_das(das1, 10_ip, 10_ip, 10_ip, .false.)
      call dasbt_recl(40, 'the internal file name')
      call make_das(das1, 10_ip, 10_ip, 10_ip, .true.)
      call dasbt_recl(64, 'the comments')
      call make_das(das1, 10_ip, 10_ip, 10_ip, .false.)
      call dasbt_recl(64, 'the characters')
      ! a file that does not exist
      call remove(das2)
      call to_text(das2, xfr)
      call check(ctx%failed(), 'dasbt: no such file')
      call ctx%reset()
      call make_das(das1, 10_ip, 10_ip, 10_ip, .false.)
      ! (Not reserved records: the file record would claim a record that
      ! the file does not have, and DASOPR reads past the end of a
      ! directory record, at pepper_das.f90:4565.)
      call remove(xfr)
   end subroutine test_dasbt_errors

   !> DASBT to a transfer file whose records hold `recl` characters: the
   !> write of the first longer line fails.
   subroutine dasbt_recl(recl, what)
      integer, intent(in) :: recl  !! the record length of the transfer file
      character(*), intent(in) :: what  !! the line that does not fit
      integer :: unit
      call remove(xfr)
      open (newunit=unit, file=xfr, status='new', action='write', recl=recl)
      call ctx%dasbt(das1, int(unit, ip))
      close (unit)
      call check_error('SPICE(FILEWRITEFAILED)', 'dasbt: a line longer than the record length: '//what)
      call close_if_open(das1)
      call remove(xfr)
   end subroutine dasbt_recl

   !> DASAC, DASEC (a small buffer: in several calls), DASDC, DASRCR,
   !> DASACR, and their errors.
   subroutine test_comment_area()
      integer(ip) :: h, n, ncomr, ncomc, nresvr, nresvc
      character(80) :: buf(7), all_lines(ncom)
      character(8) :: idword
      character(60) :: ifname
      logical :: done
      integer :: got
      call make_das(das1, 100_ip, 100_ip, 100_ip, .true.)
      call ctx%dasopr(das1, h)
      got = 0
      done = .false.
      do while (.not. done .and. .not. ctx%failed())
         call ctx%dasec(h, int(size(buf), ip), n, buf, done)
         all_lines(got + 1:got + n) = buf(:n)
         got = got + int(n)
      end do
      call check(got == ncom .and. all(all_lines == comments), 'dasec: the comments in 7-line pieces')
      call ctx%dasac(h, 1_ip, ['x'])
      call check_error('SPICE(DASINVALIDACCESS)', 'dasac: a file open for reading')
      call ctx%dasdc(h)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasdc: a file open for reading')
      call ctx%dascls(h)
      ! add more comments, then delete them all
      call ctx%dasopw(das1, h)
      call ctx%dasac(h, 0_ip, ['x'])
      call check_error('SPICE(INVALIDARGUMENT)', 'dasac: N < 1')
      call ctx%dasac(h, 1_ip, ['bad '//achar(7)//' line'])
      call check_error('SPICE(ILLEGALCHARACTER)', 'dasac: a nonprinting character')
      call ctx%dasac(h, 2_ip, [character(80) :: 'more', 'comments'])
      call check_ok('dasac: more comments')
      call ctx%dasdc(h)
      call check_ok('dasdc')
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(ncomr == 0 .and. ncomc == 0, 'dasdc: no comment records left')
      call ctx%dasec(h, int(size(buf), ip), n, buf, done)
      call check(n == 0 .and. done .and. .not. ctx%failed(), 'dasec: no comments')
      ! DASACR and DASRCR
      call ctx%dasacr(h, 3_ip)
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(ncomr == 3 .and. .not. ctx%failed(), 'dasacr: three comment records')
      call ctx%dasrcr(h, 2_ip)
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(ncomr == 1 .and. .not. ctx%failed(), 'dasrcr: one comment record left')
      call ctx%dasrcr(h, 5_ip)
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(ncomr == 0 .and. .not. ctx%failed(), 'dasrcr: more records than there are, all removed')
      call ctx%dasrcr(h, -1_ip)
      call check_error('SPICE(DASINVALIDCOUNT)', 'dasrcr: a negative count')
      call ctx%dascls(h)
      call check(same_das(das1, das1), 'the data are still there')
      call ctx%dasopr(das1, h)
      call ctx%dasrcr(h, 1_ip)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasrcr: a file open for reading')
      call ctx%dasacr(h, 1_ip)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasacr: a file open for reading')
      call ctx%dascls(h)
      call ctx%dasec(h, int(size(buf), ip), n, buf, done)
      call check_error('SPICE(DASNOSUCHHANDLE)', 'dasec: a closed file')
      call test_dasec_more()
      call ctx%dasrcr(h, 1_ip)
      call check_error('SPICE(DASNOSUCHHANDLE)', 'dasrcr: a closed file')
   end subroutine test_comment_area

   !> DASEC: a bad buffer size, lines too long for the buffer, two files
   !> read in pieces at the same time; DASAC: a line that ends exactly at
   !> the end of a comment record.
   subroutine test_dasec_more()
      integer(ip) :: h1, h2, n, n1, n2
      character(80) :: buf(3), all1(ncom), all2(ncom)
      character(10) :: short(5)
      character(1024) :: long(2)
      logical :: done1, done2
      call make_das(das1, 10_ip, 10_ip, 10_ip, .true.)
      call make_das(das2, 20_ip, 0_ip, 0_ip, .true.)
      call ctx%dasopr(das1, h1)
      call ctx%dasopr(das2, h2)
      call ctx%dasec(h1, 0_ip, n, buf, done1)
      call check_error('SPICE(INVALIDARGUMENT)', 'dasec: BUFSIZ = 0')
      call ctx%dasec(h1, int(size(short), ip), n, short, done1)
      call check_error('SPICE(COMMENTTOOLONG)', 'dasec: lines longer than the buffer''s')
      ! both files in pieces of 3 lines, interleaved; the first one ends
      ! first (it is dropped from the middle of DASEC's table)
      n1 = 0
      n2 = 0
      done1 = .false.
      done2 = .false.
      call ctx%dasec(h2, 3_ip, n, buf, done2)
      all2(1:n) = buf(:n)
      n2 = n
      do while (.not. done1 .and. .not. ctx%failed())
         call ctx%dasec(h1, 3_ip, n, buf, done1)
         all1(n1 + 1:n1 + n) = buf(:n)
         n1 = n1 + n
      end do
      do while (.not. done2 .and. .not. ctx%failed())
         call ctx%dasec(h2, 3_ip, n, buf, done2)
         all2(n2 + 1:n2 + n) = buf(:n)
         n2 = n2 + n
      end do
      call check(n1 == ncom .and. n2 == ncom .and. all(all1 == comments) .and. all(all2 == comments), &
                 'dasec: two files in pieces, interleaved')
      call ctx%dascls(h1)
      call ctx%dascls(h2)
      ! a line of 1024 characters: its end of line marker starts a record
      call ctx%dasopw(das1, h1)
      call ctx%dasdc(h1)
      long(1) = repeat('a', 1024)
      long(2) = 'next'
      call ctx%dasac(h1, 2_ip, long)
      call ctx%dascls(h1)
      call ctx%dasopr(das1, h1)
      call ctx%dasec(h1, 2_ip, n, long, done1)
      call check(n == 2 .and. done1 .and. long(1) == repeat('a', 1024) .and. long(2) == 'next', &
                 'dasac: a line that fills a comment record')
      call ctx%dascls(h1)
      call check_ok('test_dasec_more')
      call remove(das2)
   end subroutine test_dasec_more

   !> DASACU (comments from a text file between markers, or to its end) and
   !> DASECU (the comments to a text file); their errors.
   subroutine test_comment_units()
      integer :: unit, i
      integer(ip) :: h, n
      logical :: comnts, eof, done
      character(80) :: buf(2*ncom + 10)
      call make_das(das1, 10_ip, 10_ip, 10_ip, .false.)
      ! a text file: a header, the begin marker, the comments, the end marker
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      write (unit, '(a)') 'header line', 'BEGIN', (trim(comments(i)), i = 1, ncom), 'END', 'trailer'
      close (unit)
      call ctx%dasopw(das1, h)
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%dasacu(int(unit, ip), 'BEGIN', 'END', .false., h)
      call check_ok('dasacu: between markers')
      rewind (unit)
      call ctx%dasacu(int(unit, ip), 'BEGIN', ' ', .true., h)
      call check_ok('dasacu: to the end, after a blank line')
      rewind (unit)
      call ctx%dasacu(int(unit, ip), 'NO SUCH MARKER', ' ', .false., h)
      call check_error('SPICE(MARKERNOTFOUND)', 'dasacu: no begin marker')
      rewind (unit)
      call ctx%dasacu(int(unit, ip), 'BEGIN', 'NO SUCH MARKER', .false., h)
      call check_error('SPICE(MARKERNOTFOUND)', 'dasacu: no end marker')
      close (unit)
      call ctx%dascls(h)
      call check_ok('dascls')
      call ctx%dasopr(das1, h)
      call ctx%dasec(h, int(size(buf), ip), n, buf, done)
      call check(n == 2*ncom + 3 .and. all(buf(:ncom) == comments) .and. buf(ncom + 1) == ' ' &
                 .and. all(buf(ncom + 2:2*ncom + 1) == comments) .and. buf(2*ncom + 2) == 'END' &
                 .and. buf(2*ncom + 3) == 'trailer', 'dasacu: the comments')
      ! DASECU: the comments to a text file
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='readwrite')
      call ctx%dasecu(h, int(unit, ip), comnts)
      call check(comnts .and. .not. ctx%failed(), 'dasecu: comments found')
      rewind (unit)
      call ctx%readla(int(unit, ip), int(size(buf), ip), n, buf, eof)
      call check(n == 2*ncom + 3 .and. all(buf(:ncom) == comments), 'dasecu: the comments in the text file')
      close (unit)
      ! DASACU: a text file opened for writing
      open (newunit=unit, file=txt, status='old', action='write', position='append')
      call ctx%dascls(h)
      call ctx%dasopw(das1, h)
      call ctx%dasacu(int(unit, ip), 'BEGIN', ' ', .false., h)
      call check_error('SPICE(FILEREADFAILED)', 'dasacu: a unit opened for writing')
      close (unit)
      call ctx%dascls(h)
      call ctx%dasopr(das1, h)
      ! DASACU on a file open for reading
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%dasacu(int(unit, ip), 'BEGIN', ' ', .false., h)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasacu: a DAS open for reading')
      ! DASECU: a unit opened for reading
      call ctx%dasecu(h, int(unit, ip), comnts)
      call check_error('SPICE(FILEWRITEFAILED)', 'dasecu: a unit opened for reading')
      close (unit)
      call ctx%dascls(h)
      ! a nonprinting character in the comments of the text file
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      write (unit, '(a)') 'BEGIN', 'bad '//achar(7)//' line', 'END'
      close (unit)
      call ctx%dasopw(das1, h)
      call ctx%dasdc(h)
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%dasacu(int(unit, ip), 'BEGIN', 'END', .false., h)
      call check_error('SPICE(ILLEGALCHARACTER)', 'dasacu: a nonprinting character (between markers)')
      rewind (unit)
      call ctx%dasacu(int(unit, ip), 'BEGIN', ' ', .false., h)
      call check_error('SPICE(ILLEGALCHARACTER)', 'dasacu: a nonprinting character (to the end)')
      close (unit)
      call ctx%dascls(h)
      ! DASECU: no comments
      call ctx%dasopr(das1, h)
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      call ctx%dasecu(h, int(unit, ip), comnts)
      call check(.not. comnts .and. .not. ctx%failed(), 'dasecu: no comments')
      close (unit)
      call ctx%dascls(h)
      call check_ok('test_comment_units')
      call remove(txt)
   end subroutine test_comment_units

   !> The record routines: indices out of range, updates of a file open
   !> for reading; the first call in a new context of each (it sets up the
   !> buffers).
   subroutine test_record_errors()
      integer(ip) :: h, ki(256)
      real(wp) :: d(128)
      character(1024) :: c
      call make_das(das1, 2000_ip, 300_ip, 300_ip, .false.)
      call ctx%dasopr(das1, h)
      block
         type(pepper_context) :: c1, c2, c3
         c1 = spice%new_context()
         c2 = spice%new_context()
         c3 = spice%new_context()
         call c1%dasrrd(h, 3_ip, 1_ip, 0_ip, d)
         call check(c1%failed(), 'dasrrd: LAST = 0')
         call c2%dasrri(h, 3_ip, 0_ip, 1_ip, ki)
         call check(c2%failed(), 'dasrri: FIRST = 0')
         call c3%dasrrc(h, 3_ip, 1_ip, 2000_ip, c)
         call check(c3%failed(), 'dasrrc: LAST too large')
         call c1%close_unloaded_files()
         call c2%close_unloaded_files()
         call c3%close_unloaded_files()
      end block
      call ctx%dasrrd(h, 3_ip, 200_ip, 1_ip, d)
      call check_error('SPICE(INDEXOUTOFRANGE)', 'dasrrd: FIRST too large')
      call ctx%dasrri(h, 3_ip, 1_ip, 300_ip, ki)
      call check_error('SPICE(INDEXOUTOFRANGE)', 'dasrri: LAST too large')
      call ctx%dasrrc(h, 3_ip, -1_ip, 2_ip, c)
      call check_error('SPICE(INDEXOUTOFRANGE)', 'dasrrc: FIRST < 1')
      call ctx%dasrrd(h, 3_ip, 5_ip, 4_ip, d)
      call ctx%dasrri(h, 3_ip, 5_ip, 4_ip, ki)
      call ctx%dasrrc(h, 3_ip, 5_ip, 4_ip, c)
      call check_ok('das record reads: LAST < FIRST, nothing read')
      call ctx%dasurd(h, 3_ip, 1_ip, 1_ip, d)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasurd: a file open for reading')
      call ctx%dasuri(h, 3_ip, 1_ip, 1_ip, ki)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasuri: a file open for reading')
      call ctx%dasurc(h, 3_ip, 1_ip, 1_ip, c)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasurc: a file open for reading')
      call ctx%daswrd(h, 3_ip, d)
      call check_error('SPICE(DASINVALIDACCESS)', 'daswrd: a file open for reading')
      call ctx%daswri(h, 3_ip, ki)
      call check_error('SPICE(DASINVALIDACCESS)', 'daswri: a file open for reading')
      call ctx%daswrc(h, 3_ip, c)
      call check_error('SPICE(DASINVALIDACCESS)', 'daswrc: a file open for reading')
      call ctx%dasudd(h, 1_ip, 1_ip, d)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasudd: a file open for reading')
      call ctx%dasudi(h, 1_ip, 1_ip, ki)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasudi: a file open for reading')
      call ctx%dasudc(h, 1_ip, 1_ip, 1_ip, 1_ip, [c])
      call check_error('SPICE(DASINVALIDACCESS)', 'dasudc: a file open for reading')
      call ctx%dascls(h)
      call ctx%dasopw(das1, h)
      d = 1.0_wp
      ki = 1
      call ctx%dasurd(h, 3_ip, 0_ip, 1_ip, d)
      call check_error('SPICE(INDEXOUTOFRANGE)', 'dasurd: FIRST < 1')
      call ctx%dasuri(h, 3_ip, 1_ip, 1000_ip, ki)
      call check_error('SPICE(INDEXOUTOFRANGE)', 'dasuri: LAST too large')
      call ctx%dasurc(h, 3_ip, 2000_ip, 1_ip, c)
      call check_error('SPICE(INDEXOUTOFRANGE)', 'dasurc: FIRST too large')
      call ctx%dasurd(h, 3_ip, 2_ip, 1_ip, d)
      call ctx%dasuri(h, 3_ip, 2_ip, 1_ip, ki)
      call ctx%dasurc(h, 3_ip, 2_ip, 1_ip, c)
      call check_ok('das record updates: LAST < FIRST, nothing written')
      ! updates past the last address in use
      call ctx%dasudd(h, 300_ip, 301_ip, d)
      call check_error('SPICE(INVALIDADDRESS)', 'dasudd: past the last address')
      call ctx%dasudi(h, 0_ip, 1_ip, ki)
      call check_error('SPICE(INVALIDADDRESS)', 'dasudi: address 0')
      call ctx%dasudc(h, 2000_ip, 2001_ip, 1_ip, 2_ip, [c])
      call check_error('SPICE(INVALIDADDRESS)', 'dasudc: past the last address')
      call ctx%dascls(h)
   end subroutine test_record_errors

   !> DASUFS, DASHFN, DASLUH, DASSIH, DASHLU: handles that are not open,
   !> files open for reading, bad access names.
   subroutine test_summary_errors()
      integer(ip) :: h, h2, unit, nresvr, nresvc, ncomr, ncomc, free, lastla(3), lastrc(3), lastwd(3)
      character(255) :: fname
      call make_das(das1, 10_ip, 10_ip, 10_ip, .false.)
      call ctx%dasopr(das1, h)
      call ctx%dashfs(h, nresvr, nresvc, ncomr, ncomc, free, lastla, lastrc, lastwd)
      call check(lastla(1) == 10 .and. lastla(2) == 10 .and. lastla(3) == 10, 'dashfs: the last addresses')
      call ctx%dasufs(h, nresvr, nresvc, ncomr, ncomc, free, lastla, lastrc, lastwd)
      call check_error('SPICE(DASINVALIDACCESS)', 'dasufs: a file open for reading')
      call ctx%dashfn(h, fname)
      call check(fname == das1 .and. .not. ctx%failed(), 'dashfn: the file name')
      call ctx%dashlu(h, unit)
      call ctx%dasluh(unit, h2)
      call check(h2 == h .and. .not. ctx%failed(), 'dasluh: the handle of the unit')
      call ctx%dassih(h, 'READ')
      call check_ok('dassih: READ')
      call ctx%dassih(h, 'WRITE')
      call check_error('SPICE(DASINVALIDACCESS)', 'dassih: WRITE, a file open for reading')
      call ctx%dassih(h, 'APPEND')
      call check_error('SPICE(INVALIDOPTION)', 'dassih: a bad access name')
      call ctx%dascls(h)
      call ctx%dasluh(unit, h2)
      call check_error('SPICE(DASNOSUCHUNIT)', 'dasluh: a unit not connected to a DAS')
      call ctx%dashfn(h, fname)
      call check_error('SPICE(DASNOSUCHHANDLE)', 'dashfn: a closed file')
      call ctx%dassih(h, 'READ')
      call check_error('SPICE(DASNOSUCHHANDLE)', 'dassih: a closed file')
      call ctx%dasufs(h, nresvr, nresvc, ncomr, ncomc, free, lastla, lastrc, lastwd)
      call check_error('SPICE(DASNOSUCHHANDLE)', 'dasufs: a closed file')
      ! DASUFS on a file open for writing, with new comment counts: the
      ! file record is rewritten
      call ctx%dasopw(das1, h)
      call ctx%dashfs(h, nresvr, nresvc, ncomr, ncomc, free, lastla, lastrc, lastwd)
      call ctx%dasufs(h, nresvr, nresvc, ncomr, ncomc + 1, free, lastla, lastrc, lastwd)
      call ctx%dasufs(h, nresvr, nresvc, ncomr, ncomc, free, lastla, lastrc, lastwd)
      call check_ok('dasufs: a file open for writing')
      call ctx%dascls(h)
   end subroutine test_summary_errors

   !> DASIOC, DASIOD, DASIOI: a bad action, a read past the end of the
   !> file, a write to a file open for reading.
   subroutine test_io_errors()
      integer(ip) :: h, unit, ki(256)
      real(wp) :: d(128)
      character(1024) :: c
      integer :: u, recl
      c = repeat('x', len(c))
      d = 1.0_wp
      ki = 1
      call make_das(das1, 10_ip, 10_ip, 10_ip, .false.)
      call ctx%dasopr(das1, h)
      call ctx%dashlu(h, unit)
      call ctx%dasioc('MOVE', unit, 3_ip, c)
      call check_error('SPICE(UNRECOGNIZEDACTION)', 'dasioc: a bad action')
      call ctx%dasiod('MOVE', unit, 3_ip, d)
      call check_error('SPICE(UNRECOGNIZEDACTION)', 'dasiod: a bad action')
      call ctx%dasioi('MOVE', unit, 3_ip, ki)
      call check_error('SPICE(UNRECOGNIZEDACTION)', 'dasioi: a bad action')
      call ctx%dasioc('READ', unit, 1000_ip, c)
      call check_error('SPICE(DASFILEREADFAILED)', 'dasioc: a record past the end')
      call ctx%dasiod('READ', unit, 1000_ip, d)
      call check_error('SPICE(DASFILEREADFAILED)', 'dasiod: a record past the end')
      call ctx%dasioi('READ', unit, 1000_ip, ki)
      call check_error('SPICE(DASFILEREADFAILED)', 'dasioi: a record past the end')
      call ctx%dascls(h)
      ! a unit of the test's own, opened with ACTION='READ' (DAS opens
      ! files for reading without it: SPICELIB's choice)
      inquire (iolength=recl) c
      open (newunit=u, file=das1, access='direct', recl=recl, form='unformatted', status='old', action='read')
      unit = u
      call ctx%dasioc('WRITE', unit, 3_ip, c)
      call check_error('SPICE(DASFILEWRITEFAILED)', 'dasioc: a unit opened for reading')
      call ctx%dasiod('WRITE', unit, 3_ip, d)
      call check_error('SPICE(DASFILEWRITEFAILED)', 'dasiod: a unit opened for reading')
      call ctx%dasioi('WRITE', unit, 3_ip, ki)
      call check_error('SPICE(DASFILEWRITEFAILED)', 'dasioi: a unit opened for reading')
      close (u)
   end subroutine test_io_errors

   !> Updates through the record buffers (ten records of each type): all
   !> of a file of 14 records of each type is updated (records leave the
   !> buffers and are written), some records twice (found in the buffer);
   !> whole records written by DASWRD, DASWRI, DASWRC; each routine is
   !> the first one of a new context (which sets up the buffers).
   subroutine test_updates()
      integer(ip), parameter :: nrec = 14, nc = 1024*nrec, nd = 128*nrec, ni = 256*nrec
      character(64), allocatable :: c(:), cb(:)
      real(wp), allocatable :: d(:), db(:)
      integer(ip), allocatable :: k(:), kb(:)
      integer(ip) :: h, i, clbase, clsize, recno, wordno, lc, ld, li
      real(wp) :: drec(128), dz(128)
      integer(ip) :: irec(256), iz(256)
      character(1024) :: crec
      allocate (c(nc/64), cb(nc/64), d(nd), db(nd), k(ni), kb(ni))
      do i = 1, nc/64
         write (c(i), '(a, i0, a)') 'element ', i, repeat('.', 50)
      end do
      d = [(real(i, wp), i = 1, nd)]
      k = [(i, i = 1, ni)]
      call remove(das1)
      call ctx%dasonw(das1, 'TEST', 'updates', 0_ip, h)
      call ctx%dasadc(h, nc, 1_ip, 64_ip, c)
      call ctx%dasadd(h, nd, d)
      call ctx%dasadi(h, ni, k)
      call ctx%dascls(h)
      call check_ok('test_updates: the file')
      ! the new values, through new contexts
      c = [(repeat('x', 64), i = 1, nc/64)]
      do i = 1, nc/64
         write (c(i), '(a, i0, a)') 'updated ', i, repeat('+', 50)
      end do
      d = -d
      k = -k
      call ctx%dasopw(das1, h)
      block
         type(pepper_context) :: u1, u2, u3
         u1 = spice%new_context()
         u2 = spice%new_context()
         u3 = spice%new_context()
         call u1%dasudc(h, 1_ip, nc, 1_ip, 64_ip, c)
         call u2%dasudd(h, 1_ip, nd, d)
         call u3%dasudi(h, 1_ip, ni, k)
         ! records found in the buffers (not the latest)
         call u2%dasudd(h, 1_ip, 1_ip, d)
         call u2%dasudd(h, 129_ip, 129_ip, d(129:))
         call u2%dasudd(h, 1_ip, 1_ip, d)
         call u3%dasudi(h, 1_ip, 1_ip, k)
         call u3%dasudi(h, 257_ip, 257_ip, k(257:))
         call u3%dasudi(h, 1_ip, 1_ip, k)
         call u1%dasudc(h, 1_ip, 1_ip, 1_ip, 1_ip, c)
         call u1%dasudc(h, 1025_ip, 1025_ip, 1_ip, 1_ip, c(17:))
         call u1%dasudc(h, 1_ip, 1_ip, 1_ip, 1_ip, c)
         ! Each context writes the records it holds updated (DASCLS writes
         ! only those of the context that calls it; the others' would be
         ! lost when they go away).
         call u1%daswbr(h)
         call u2%daswbr(h)
         call u3%daswbr(h)
         call check(.not. (u1%failed() .or. u2%failed() .or. u3%failed()), 'test_updates: updates')
      end block
      ! whole records, each routine first in a new context
      dz = 0.5_wp
      iz = 7
      crec = repeat('w', 1024)
      block
         type(pepper_context) :: w1, w2, w3
         w1 = spice%new_context()
         w2 = spice%new_context()
         w3 = spice%new_context()
         call ctx%dasa2l(h, 2_ip, nd, clbase, clsize, recno, wordno)
         call w1%daswrd(h, recno, dz)
         call w1%daswrd(h, recno - 1, dz)
         call w1%daswrd(h, recno, dz)
         call w1%dasrrd(h, recno, 1_ip, 128_ip, drec)
         call check(all(drec == dz) .and. .not. w1%failed(), 'daswrd, dasrrd: the last double record')
         call ctx%dasa2l(h, 3_ip, ni, clbase, clsize, recno, wordno)
         call w2%daswri(h, recno, iz)
         call w2%daswri(h, recno - 1, iz)
         call w2%daswri(h, recno, iz)
         call w2%dasrri(h, recno, 1_ip, 256_ip, irec)
         call check(all(irec == iz) .and. .not. w2%failed(), 'daswri, dasrri: the last integer record')
         call ctx%dasa2l(h, 1_ip, nc, clbase, clsize, recno, wordno)
         call w3%daswrc(h, recno, crec)
         call w3%daswrc(h, recno - 1, crec)
         call w3%daswrc(h, recno, crec)
         call w1%daswbr(h)
         call w2%daswbr(h)
         call w3%daswbr(h)
         call check(.not. w3%failed(), 'daswrc: the last character record')
      end block
      call ctx%dascls(h)
      d(nd - 255:) = 0.5_wp
      k(ni - 511:) = 7
      c(nc/64 - 31:) = repeat('w', 64)
      call ctx%dasopr(das1, h)
      call ctx%daslla(h, lc, ld, li)
      call ctx%dasrdc(h, 1_ip, nc, 1_ip, 64_ip, cb)
      call ctx%dasrdd(h, 1_ip, nd, db)
      call ctx%dasrdi(h, 1_ip, ni, kb)
      call check(lc == nc .and. ld == nd .and. li == ni, 'test_updates: the sizes')
      call check(all(cb == c), 'test_updates: the characters')
      call check(all(db == d), 'test_updates: the doubles')
      call check(all(kb == k), 'test_updates: the integers')
      ! ZZDASGRD, ZZDASGRI: a record past the end of the file
      call zzdasgrd(ctx, h, 100000_ip, drec)
      call check_error('SPICE(DASFILEREADFAILED)', 'zzdasgrd: a record past the end')
      call zzdasgri(ctx, h, 100000_ip, irec)
      call check_error('SPICE(DASFILEREADFAILED)', 'zzdasgri: a record past the end')
      call ctx%dascls(h)
      call check_ok('test_updates')
   end subroutine test_updates

   !> A file whose clusters alternate between the three types (a record
   !> each; in the order characters, doubles, integers, then the other way
   !> round), so that it has several directory records until DASCLS
   !> segregates it: reads while it is open (addresses found through
   !> several directory records); comment records added and removed (the
   !> records after them move); the text transfer.
   subroutine test_directories()
      integer(ip), parameter :: n = 100
      integer(ip) :: h, i, j, lc, ld, li, nresvr, nresvc, ncomr, ncomc
      character(8) :: idword
      character(60) :: ifname
      call remove(das1)
      call ctx%dasonw(das1, 'TEST', 'directories', 0_ip, h)
      do i = 1, n
         if (i <= n/2) then
            call ctx%dasadc(h, 1024_ip, 1_ip, 1024_ip, [repeat(achar(65 + mod(i, 26)), 1024)])
            call ctx%dasadd(h, 128_ip, [(real((i - 1)*128 + j, wp), j = 1, 128)])
            call ctx%dasadi(h, 256_ip, [(-((i - 1)*256 + j), j = 1, 256)])
         else
            call ctx%dasadi(h, 256_ip, [(-((i - 1)*256 + j), j = 1, 256)])
            call ctx%dasadd(h, 128_ip, [(real((i - 1)*128 + j, wp), j = 1, 128)])
            call ctx%dasadc(h, 1024_ip, 1_ip, 1024_ip, [repeat(achar(65 + mod(i, 26)), 1024)])
         end if
      end do
      call check_ok('test_directories: the file')
      call check(directory_data(h, n), 'test_directories: the data, several directory records')
      call ctx%dasacr(h, -1_ip)
      call check_error('SPICE(DASINVALIDCOUNT)', 'dasacr: a negative count')
      call ctx%dasacr(h, 2_ip)
      call check(directory_data(h, n), 'test_directories: the data after DASACR')
      call ctx%dasac(h, 3_ip, comments(1:3))
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(ncomr == 2 .and. ncomc > 0, 'test_directories: comment records added')
      call ctx%daslla(h, lc, ld, li)
      call check(lc == n*1024 .and. ld == n*128 .and. li == n*256, 'test_directories: the last addresses')
      call check(directory_comments(h, 3), 'test_directories: the comments after DASACR')
      ! DASRCR on a file of several directory records (SPICELIB moved only
      ! the first directory and left its pointers unchanged: the file was
      ! damaged). Two more empty comment records, then remove them.
      call ctx%dasacr(h, 2_ip)
      call ctx%dasrcr(h, 2_ip)
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(ncomr == 2 .and. ncomc > 0 .and. .not. ctx%failed(), &
                 'test_directories: DASRCR, several directory records')
      call check(directory_data(h, n), 'test_directories: the data after DASRCR, several directory records')
      call check(directory_comments(h, 3), 'test_directories: the comments after DASRCR')
      ! DASACR after DASRCR (the directories' pointers must be right), and
      ! DASRCR again
      call ctx%dasacr(h, 3_ip)
      call check(directory_data(h, n), 'test_directories: the data, DASACR after DASRCR')
      call check(directory_comments(h, 3), 'test_directories: the comments, DASACR after DASRCR')
      call ctx%dasrcr(h, 1_ip)
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(ncomr == 4 .and. .not. ctx%failed(), 'test_directories: DASACR then DASRCR, comment records')
      call check(directory_data(h, n), 'test_directories: the data, DASACR then DASRCR')
      call ctx%dascls(h)
      call check_ok('test_directories: dasacr, dasrcr')
      call ctx%dasopr(das1, h)
      call check(directory_data(h, n), 'test_directories: the data, reopened after DASRCR')
      call check(directory_comments(h, 3), 'test_directories: the comments, reopened after DASRCR')
      call ctx%dascls(h)
      ! SPICELIB's case: comment records from DASONW, all removed after
      ! the data were written
      call remove(das2)
      call ctx%dasonw(das2, 'TEST', 'directories', 2_ip, h)
      do i = 1, n
         call ctx%dasadc(h, 1024_ip, 1_ip, 1024_ip, [repeat(achar(65 + mod(i, 26)), 1024)])
         call ctx%dasadd(h, 128_ip, [(real((i - 1)*128 + j, wp), j = 1, 128)])
         call ctx%dasadi(h, 256_ip, [(-((i - 1)*256 + j), j = 1, 256)])
      end do
      call ctx%dasrcr(h, 2_ip)
      call check(directory_data(h, n), 'test_directories: DASONW with comment records, DASRCR')
      call ctx%dasacr(h, 1_ip)
      call check(directory_data(h, n), 'test_directories: DASONW with comment records, DASRCR, DASACR')
      call ctx%dasrcr(h, 1_ip)
      call ctx%dascls(h)
      call check_ok('test_directories: DASONW with comment records, DASRCR')
      call ctx%dasopr(das2, h)
      call check(directory_data(h, n), 'test_directories: DASONW with comment records, DASRCR, reopened')
      call ctx%dascls(h)
      call ctx%dasopw(das2, h)
      call ctx%dasacr(h, 2_ip)
      call ctx%dasac(h, 3_ip, comments(1:3))
      call ctx%dascls(h)
      call ctx%dasopr(das2, h)
      call check(directory_data(h, n) .and. directory_comments(h, 3), &
                 'test_directories: DASONW with comment records, DASRCR, DASACR, DASAC')
      call ctx%dascls(h)
      call remove(das2)
      ! the file segregated: one directory record
      call ctx%dasopw(das1, h)
      call ctx%dasdc(h)
      call ctx%dasrcr(h, 1_ip)
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(ncomr == 0, 'test_directories: comment records removed')
      call check(directory_data(h, n), 'test_directories: the data after DASRCR')
      call ctx%dasacr(h, 1_ip)
      call ctx%dasac(h, 3_ip, comments(1:3))
      call ctx%dascls(h)
      call check_ok('test_directories: dasrcr, dasacr')
      call ctx%dasopr(das1, h)
      call check(directory_data(h, n), 'test_directories: the data after DASRCR and DASACR')
      call ctx%dascls(h)
      call to_text(das1, xfr)
      call to_binary(xfr, das2)
      call check_ok('test_directories: the text transfer')
      call ctx%dasopr(das2, h)
      call check(directory_data(h, n), 'test_directories: the text transfer')
      call ctx%dascls(h)
      ! a file with comment records and no data
      call remove(das2)
      call ctx%dasonw(das2, 'TEST', 'no data', 3_ip, h)
      call ctx%dasrcr(h, 2_ip)
      call ctx%dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(ncomr == 1, 'dasrcr: a file with no data')
      call ctx%dascls(h)
      call check_ok('dasrcr: a file with no data')
      call remove(das2)
      call remove(xfr)
   end subroutine test_directories

   !> Whether the open file `h` of [[test_directories]] has its data (`n`
   !> records of each type).
   logical function directory_data(h, n) result(ok)
      integer(ip), intent(in) :: h  !! the file's handle
      integer(ip), intent(in) :: n  !! records of each type
      integer(ip) :: i
      integer(ip), allocatable :: k(:)
      real(wp), allocatable :: d(:)
      character(1024), allocatable :: c(:)
      allocate (k(n*256), d(n*128), c(n))
      call ctx%dasrdc(h, 1_ip, n*1024, 1_ip, 1024_ip, c)
      call ctx%dasrdd(h, 1_ip, n*128, d)
      call ctx%dasrdi(h, 1_ip, n*256, k)
      ok = .not. ctx%failed() .and. all(d == [(real(i, wp), i = 1, n*128)]) .and. all(k == [(-i, i = 1, n*256)])
      do i = 1, n
         ok = ok .and. c(i) == repeat(achar(65 + mod(i, 26)), 1024)
      end do
   end function directory_data

   !> Whether the open file `h` of [[test_directories]] has the first
   !> `n` comment lines (and no others).
   logical function directory_comments(h, n) result(ok)
      integer(ip), intent(in) :: h  !! the file's handle
      integer, intent(in) :: n  !! number of comment lines
      character(80) :: buf(ncom)
      integer(ip) :: got
      logical :: done
      call ctx%dasec(h, int(size(buf), ip), got, buf, done)
      ok = .not. ctx%failed() .and. done .and. got == n
      if (ok) ok = all(buf(:n) == comments(:n))
   end function directory_comments

   !> DASCUD: a bad type, a negative count; DASOPN: a blank name, and a
   !> file it creates; ZZDASGRD on a closed file.
   subroutine test_misc_errors()
      integer(ip) :: h, k(3)
      real(wp) :: drec(128)
      call remove(das2)
      call ctx%dasopn(' ', 'blank', h)
      call check_error('SPICE(BLANKFILENAME)', 'dasopn: a blank name')
      call ctx%dasopn(das2, 'DASOPN file', h)
      call check_ok('dasopn')
      ! A bad type (SPICELIB's DASCUD indexed LASTLA(TYPE) before it
      ! checked TYPE; PEPPER checks it first).
      call ctx%dascud(h, 4_ip, 1_ip)
      call check_error('SPICE(DASINVALIDTYPE)', 'dascud: a bad type')
      call ctx%dascud(h, 0_ip, 1_ip)
      call check_error('SPICE(DASINVALIDTYPE)', 'dascud: type 0')
      call ctx%dascud(h, 3_ip, -1_ip)
      call check_error('SPICE(VALUEOUTOFRANGE)', 'dascud: a negative count')
      call ctx%dasadi(h, 3_ip, [1_ip, 2_ip, 3_ip])
      call ctx%dascls(h)
      call ctx%dasopr(das2, h)
      call ctx%dasrdi(h, 1_ip, 3_ip, k)
      call check(all(k == [1_ip, 2_ip, 3_ip]) .and. .not. ctx%failed(), 'dasopn: the data')
      call ctx%dascls(h)
      call zzdasgrd(ctx, h, 2_ip, drec)
      call check(ctx%failed(), 'zzdasgrd: a closed file')
      call ctx%reset()
      call remove(das2)
   end subroutine test_misc_errors

end program test_das
