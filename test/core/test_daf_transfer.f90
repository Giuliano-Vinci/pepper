!> DAF text transfer through the module API: the SPICE transfer format
!> (DAFBT writes it, DAFTB reads it back), the old text format (DAFB2T and
!> DAFT2B, DAFB2A and DAFA2B), both round trips bit for bit, and damaged
!> transfer files refused with the right error; the encoding of numbers
!> (DP2HX, HX2DP, INT2HX, WRENCD, RDENCD, WRENCI, RDENCI); TXTOPN and
!> TXTOPR.
program test_daf_transfer

   use, intrinsic :: iso_fortran_env, only: int64
   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context

   implicit none

   character(*), parameter :: daf1 = 'test_daf_transfer_1.daf'  !! the DAF written by the test
   character(*), parameter :: daf2 = 'test_daf_transfer_2.daf'  !! the DAF read back from text
   character(*), parameter :: xfr = 'test_daf_transfer.xfr'  !! the transfer file
   character(*), parameter :: bad = 'test_daf_transfer_bad.xfr'  !! a damaged transfer file
   character(*), parameter :: txt = 'test_daf_transfer.txt'  !! a text file
   integer(ip), parameter :: nd = 2  !! doubles in a summary
   integer(ip), parameter :: ni = 5  !! integers in a summary (with the two addresses)
   integer(ip), parameter :: narr = 4  !! arrays in the test DAF
   integer(ip), parameter :: maxlen = 2500  !! length of the longest array
   integer, parameter :: maxlin = 6000  !! lines of a transfer file held in memory
   type(pepper_instance), target :: spice
   type(pepper_context) :: ctx
   character(3000), allocatable :: lines(:)  !! (DAFB2T writes 100 numbers to a line)
   integer :: nlines
   integer :: failures = 0

   ctx = spice%new_context()
   allocate (lines(maxlin))
   call remove_all()

   call test_hex()
   call test_encoding()
   call test_text_files()
   call test_spice_transfer()
   call test_spice_transfer_errors()
   call test_old_transfer()
   call test_old_transfer_errors()

   call ctx%close_unloaded_files()
   call remove_all()

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_daf_transfer: all checks passed'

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
      call remove(daf1)
      call remove(daf2)
      call remove(xfr)
      call remove(bad)
      call remove(txt)
   end subroutine remove_all

   !> Close a DAF that an error left open (if it is open), and clear the
   !> error.
   subroutine close_if_open(name)
      character(*), intent(in) :: name  !! the file
      integer(ip) :: h
      call ctx%reset()
      call ctx%daffnh(name, h)
      if (.not. ctx%failed()) call ctx%dafcls(h)
      call ctx%reset()
      call ctx%close_unloaded_files()
   end subroutine close_if_open

   !> The values of array `k` (of `n`): decimals of at most 15 significant
   !> digits, of many magnitudes and both signs, each the double nearest to
   !> its decimal (read from text): the old text format writes them in
   !> decimal, and compilers that write 15 digits (ifx) read them back
   !> exactly.
   pure function array_values(k, n) result(v)
      integer(ip), intent(in) :: k  !! the array number
      integer(ip), intent(in) :: n  !! its length
      real(wp) :: v(n)  !! the values
      integer(ip) :: i
      character(40) :: text
      do i = 1, n
         write (text, '(i0, a, i0)') mod(i*7919 + k, 99991)*(-1)**i, 'e', mod(i*37, 601) - 300
         read (text, *) v(i)
      end do
      if (n >= 4) v(1:4) = [0.0_wp, 1.0e308_wp, -2.2250738585073e-308_wp, 0.125_wp]
   end function array_values

   !> The length of array `k`.
   pure integer(ip) function array_length(k)
      integer(ip), intent(in) :: k  !! the array number
      array_length = merge(maxlen, 3_ip*k + 1_ip, k == 2)
   end function array_length

   !> Write a DAF of [[narr]] arrays (array 2 longer than a transfer
   !> buffer). `new` selects DAFONW (an ID word with a type) or DAFOPN (the
   !> old ID word, NAIF/DAF).
   subroutine make_daf(name, new)
      character(*), intent(in) :: name  !! the file
      logical, intent(in) :: new  !! DAFONW, not DAFOPN
      integer(ip) :: h, k, n
      real(wp) :: sum(nd + (ni + 1)/2)
      character(30) :: aname
      call remove(name)
      if (new) then
         call ctx%dafonw(name, 'TEST', nd, ni, 'PEPPER transfer test', 0_ip, h)
      else
         call ctx%dafopn(name, nd, ni, 'PEPPER transfer test, old', 0_ip, h)
      end if
      do k = 1, narr
         n = array_length(k)
         call ctx%dafps(nd, ni, [real(k, wp)*0.25_wp, -1.5e200_wp], [k, -k*1000, 77_ip, 0_ip, 0_ip], sum)
         write (aname, '(a, i0)') 'Array number ', k
         call ctx%dafbna(h, sum, aname)
         call ctx%dafada(array_values(k, n), n)
         call ctx%dafena()
      end do
      call ctx%dafcls(h)
      call check_ok('make_daf '//name)
   end subroutine make_daf

   !> Whether two DAFs have the same summaries, names and data, bit for bit
   !> (the addresses of the second one shifted by `shift`).
   logical function same_daf(name1, name2, shift) result(same)
      character(*), intent(in) :: name1  !! one file
      character(*), intent(in) :: name2  !! the other
      integer(ip), intent(in), optional :: shift  !! words of reserved records in the second file
      integer(ip), parameter :: mx = narr + 2
      integer(ip) :: n1, n2, len1(mx), len2(mx)
      real(wp) :: sum1(nd + (ni + 1)/2, mx), sum2(nd + (ni + 1)/2, mx), d1(maxlen, mx), d2(maxlen, mx)
      character(40) :: nam1(mx), nam2(mx)
      integer(ip) :: k
      call contents(name1, n1, sum1, nam1, len1, d1)
      call contents(name2, n2, sum2, nam2, len2, d2)
      if (present(shift)) then
         do k = 1, n2
            call shift_addresses(sum2(:, k), -shift)
         end do
      end if
      same = n1 == n2 .and. .not. ctx%failed()
      do k = 1, min(n1, n2)
         same = same .and. nam1(k) == nam2(k) .and. len1(k) == len2(k) &
                .and. all(transfer(sum1(:, k), 0_int64, size(sum1, 1)) == transfer(sum2(:, k), 0_int64, size(sum2, 1)))
         if (same) same = all(transfer(d1(:len1(k), k), 0_int64, len1(k)) == transfer(d2(:len2(k), k), 0_int64, len2(k)))
      end do
   end function same_daf

   !> Add `shift` to the addresses of a summary.
   subroutine shift_addresses(sum, shift)
      real(wp), intent(inout) :: sum(:)  !! the summary
      integer(ip), intent(in) :: shift  !! the shift
      real(wp) :: dc(nd)
      integer(ip) :: ic(ni)
      call ctx%dafus(sum, nd, ni, dc, ic)
      ic(ni - 1:) = ic(ni - 1:) + shift
      call ctx%dafps(nd, ni, dc, ic, sum)
   end subroutine shift_addresses

   !> The arrays of a DAF: their number, summaries, names, lengths and data.
   subroutine contents(name, n, sums, names, lens, data)
      character(*), intent(in) :: name  !! the file
      integer(ip), intent(out) :: n  !! number of arrays
      real(wp), intent(out) :: sums(:, :)  !! the summaries
      character(*), intent(out) :: names(:)  !! the names
      integer(ip), intent(out) :: lens(:)  !! the lengths
      real(wp), intent(out) :: data(:, :)  !! the data
      integer(ip) :: h, ic(ni)
      real(wp) :: dc(nd)
      logical :: found
      n = 0
      call ctx%dafopr(name, h)
      call ctx%dafbfs(h)
      call ctx%daffna(found)
      do while (found .and. n < size(lens))
         n = n + 1
         call ctx%dafgs(sums(:, n))
         call ctx%dafgn(names(n))
         call ctx%dafus(sums(:, n), nd, ni, dc, ic)
         lens(n) = ic(ni) - ic(ni - 1) + 1
         call ctx%dafgda(h, ic(ni - 1), ic(ni), data(:, n))
         call ctx%daffna(found)
      end do
      call ctx%dafcls(h)
   end subroutine contents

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

   !> Write `lines(1:n)` to a text file (or `lines(1:n)` and
   !> `lines(from:to)`).
   subroutine write_lines(name, n, from, to)
      character(*), intent(in) :: name  !! the file
      integer, intent(in) :: n  !! number of lines
      integer, intent(in), optional :: from  !! the first line of a second part
      integer, intent(in), optional :: to  !! the last line of the second part
      integer :: unit, i
      call remove(name)
      open (newunit=unit, file=name, status='new', action='write')
      do i = 1, n
         write (unit, '(a)') trim(lines(i))
      end do
      if (present(from) .and. present(to)) then
         do i = from, to
            write (unit, '(a)') trim(lines(i))
         end do
      end if
      close (unit)
   end subroutine write_lines

   !> The index of the first line of `lines` that begins with `key`, 0 if
   !> none.
   integer function find_line(key) result(k)
      character(*), intent(in) :: key  !! the beginning of the line
      do k = 1, nlines
         if (index(adjustl(lines(k)), key) == 1) return
      end do
      k = 0
   end function find_line

   !> DP2HX and HX2DP: numbers round trip bit for bit; the forms HX2DP
   !> accepts (leading blanks, signs, lower case, negative exponents) and
   !> refuses; INT2HX.
   subroutine test_hex()
      real(wp) :: values(14), x
      character(80) :: hstr, errmsg
      integer(ip) :: n, k
      logical :: error, ok
      values = [1.0_wp, -1.0_wp, 0.0_wp, 1.0e-300_wp, -1.0e-300_wp, 1.0e300_wp, -1.0e300_wp, &
                tiny(1.0_wp), -tiny(1.0_wp), 1.0_wp/3.0_wp, -2.0_wp/7.0_wp, 1.0e308_wp, &
                12345678.9_wp, -0.0625_wp]
      ok = .true.
      do k = 1, size(values)
         call ctx%dp2hx(values(k), hstr, n)
         call ctx%hx2dp(hstr(:n), x, error, errmsg)
         ok = ok .and. .not. error .and. transfer(x, 0_int64) == transfer(values(k), 0_int64)
      end do
      call check(ok, 'dp2hx, hx2dp: round trips')
      call hx('1^1', 1.0_wp, 'hx2dp: 1^1')
      call hx('   +10^2', 16.0_wp, 'hx2dp: leading blanks, a plus sign')
      call hx('-ff^2', -255.0_wp, 'hx2dp: lower case, negative')
      call hx('8^0', 0.5_wp, 'hx2dp: exponent 0')
      call hx('1^-2', 1.0_wp/4096.0_wp, 'hx2dp: a negative exponent')
      call hx_error(' ', 'blank', 'hx2dp: blank')
      call hx_error('1.5^1', 'Illegal', 'hx2dp: an illegal character')
      call hx_error('11111111111111111111111111111111^1', 'Too many digits', 'hx2dp: too many digits')
      call hx_error('1F', 'Missing exponent', 'hx2dp: no exponent')
      call hx_error('1^G', 'ERROR', 'hx2dp: a bad exponent')
      call hx_error('F^101', 'too large', 'hx2dp: too large')
      call hx_error('-F^101', 'too small', 'hx2dp: too small')
      ! HUGE and -HUGE round trip (SPICELIB's HX2DP compared with DPMAX,
      ! 1.79769313486231E308, less than HUGE, and refused them).
      call ctx%dp2hx(huge(1.0_wp), hstr, n)
      call ctx%hx2dp(hstr(:n), x, error, errmsg)
      call check(.not. error .and. x == huge(1.0_wp), 'dp2hx, hx2dp: HUGE: ' // trim(errmsg))
      call ctx%dp2hx(-huge(1.0_wp), hstr, n)
      call ctx%hx2dp(hstr(:n), x, error, errmsg)
      call check(.not. error .and. x == -huge(1.0_wp), 'dp2hx, hx2dp: -HUGE: ' // trim(errmsg))
      ! just past HUGE: refused (16**256 = 2**1024; and a mantissa that
      ! rounds to 1)
      call hx_error('1^101', 'too large', 'hx2dp: 2**1024')
      call hx_error('FFFFFFFFFFFFFFFF^100', 'too large', 'hx2dp: rounds past HUGE')
      call hx_error('-FFFFFFFFFFFFFFFF^100', 'too small', 'hx2dp: rounds past -HUGE')
      call ctx%int2hx(255_ip, hstr, n)
      call check(hstr(:n) == 'FF', 'int2hx: 255')
      call ctx%int2hx(-16_ip, hstr, n)
      call check(hstr(:n) == '-10', 'int2hx: -16')
      call ctx%int2hx(0_ip, hstr, n)
      call check(hstr(:n) == '0', 'int2hx: 0')
      call check_ok('test_hex')
   end subroutine test_hex

   !> Check that HX2DP converts `string` to `expected`.
   subroutine hx(string, expected, what)
      character(*), intent(in) :: string  !! the encoded number
      real(wp), intent(in) :: expected  !! its value
      character(*), intent(in) :: what  !! what was checked
      real(wp) :: x
      logical :: error
      character(80) :: errmsg
      call ctx%hx2dp(string, x, error, errmsg)
      call check(.not. error .and. x == expected, what)
   end subroutine hx

   !> Check that HX2DP refuses `string`, with a message that contains `key`.
   subroutine hx_error(string, key, what)
      character(*), intent(in) :: string  !! the encoded number
      character(*), intent(in) :: key  !! a part of the error message
      character(*), intent(in) :: what  !! what was checked
      real(wp) :: x
      logical :: error
      character(80) :: errmsg
      call ctx%hx2dp(string, x, error, errmsg)
      call check(error .and. index(errmsg, key) > 0, what//': '//trim(errmsg))
   end subroutine hx_error

   !> WRENCD, RDENCD, WRENCI, RDENCI: numbers round trip through a text file
   !> (more of them than one buffer); N < 1; reads past the end, bad
   !> encodings; writes to a unit opened for reading.
   subroutine test_encoding()
      real(wp) :: d(300), d2(300)
      integer(ip) :: k(300), k2(1000), i
      integer :: unit
      d = array_values(5_ip, 300_ip)
      k = [(i*i*(-1)**i, i = 1, 300)]
      k(1:2) = [huge(0_ip), -huge(0_ip) - 1]
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      call ctx%wrencd(int(unit, ip), 300_ip, d)
      call ctx%wrenci(int(unit, ip), 300_ip, k)
      call ctx%wrencd(int(unit, ip), 0_ip, d)
      call check_error('SPICE(INVALIDARGUMENT)', 'wrencd: N < 1')
      call ctx%wrenci(int(unit, ip), 0_ip, k)
      call check_error('SPICE(INVALIDARGUMENT)', 'wrenci: N < 1')
      close (unit)
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%rdencd(int(unit, ip), 300_ip, d2)
      call check(.not. ctx%failed() .and. all(transfer(d2, 0_int64, 300) == transfer(d, 0_int64, 300)), &
                 'rdencd: the doubles come back')
      call ctx%rdenci(int(unit, ip), 300_ip, k2)
      call check(.not. ctx%failed() .and. all(k2(:300) == k), 'rdenci: the integers come back')
      call ctx%rdencd(int(unit, ip), 0_ip, d2)
      call check_error('SPICE(INVALIDARGUMENT)', 'rdencd: N < 1')
      call ctx%rdenci(int(unit, ip), 0_ip, k2)
      call check_error('SPICE(INVALIDARGUMENT)', 'rdenci: N < 1')
      call ctx%rdencd(int(unit, ip), 1_ip, d2)
      call check_error('SPICE(FILEREADFAILED)', 'rdencd: past the end of the file')
      close (unit)
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%rdencd(int(unit, ip), 300_ip, d2)
      call ctx%rdenci(int(unit, ip), 1000_ip, k2)
      call check_error('SPICE(FILEREADFAILED)', 'rdenci: past the end of the file')
      ! writes to a unit opened for reading
      rewind (unit)
      call ctx%wrencd(int(unit, ip), 1_ip, d)
      call check_error('SPICE(FILEWRITEFAILED)', 'wrencd: a unit opened for reading')
      call ctx%wrenci(int(unit, ip), 1_ip, k)
      call check_error('SPICE(FILEWRITEFAILED)', 'wrenci: a unit opened for reading')
      close (unit)
      ! bad encodings
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      write (unit, '(a)') '''1^1''', '''1.5^1''', '''7''', '''XYZ'''
      close (unit)
      open (newunit=unit, file=txt, status='old', action='read')
      call ctx%rdencd(int(unit, ip), 2_ip, d2)
      call check_error('SPICE(DECODINGERROR)', 'rdencd: a bad encoding')
      call ctx%rdenci(int(unit, ip), 2_ip, k2)
      call check_error('SPICE(DECODINGERROR)', 'rdenci: a bad encoding')
      close (unit)
      call remove(txt)
   end subroutine test_encoding

   !> TXTOPN (a new text file) and TXTOPR (an existing one); their errors.
   subroutine test_text_files()
      integer(ip) :: unit
      character(20) :: line
      call remove(txt)
      call ctx%txtopn(txt, unit)
      call check_ok('txtopn')
      write (unit, '(a)') 'hello'
      close (unit)
      call ctx%txtopn(txt, unit)
      call check_error('SPICE(FILEOPENFAILED)', 'txtopn: the file exists')
      call ctx%txtopn(' ', unit)
      call check_error('SPICE(BLANKFILENAME)', 'txtopn: a blank name')
      call ctx%txtopr(txt, unit)
      call check_ok('txtopr')
      read (unit, '(a)') line
      close (unit)
      call check(line == 'hello', 'txtopr: the line')
      call ctx%txtopr(' ', unit)
      call check_error('SPICE(BLANKFILENAME)', 'txtopr: a blank name')
      call remove(txt)
      call ctx%txtopr(txt, unit)
      call check_error('SPICE(FILEOPENFAILED)', 'txtopr: no such file')
   end subroutine test_text_files

   !> DAFBT writes a DAF in the SPICE transfer format, DAFTB reads it back:
   !> the same summaries, names and data, bit for bit; a DAF with the old ID
   !> word (NAIF/DAF) too.
   subroutine test_spice_transfer()
      integer :: k, unit
      do k = 1, 2
         call make_daf(daf1, k == 1)
         call to_text(daf1, xfr)
         call check_ok('dafbt')
         call to_binary(xfr, daf2)
         call check_ok('daftb')
         call check(same_daf(daf1, daf2), 'SPICE transfer round trip, bit for bit')
      end do
      call test_huge_transfer()
      ! DAFBT: no such file; a unit opened for reading
      call remove(daf2)
      call to_text(daf2, xfr)
      call check(ctx%failed(), 'dafbt: no such file')
      call ctx%reset()
      call make_daf(daf1, .true.)
      call write_lines(xfr, 0)
      open (newunit=unit, file=xfr, status='old', action='read')
      call ctx%dafbt(daf1, int(unit, ip))
      close (unit)
      call check_error('SPICE(FILEWRITEFAILED)', 'dafbt: a unit opened for reading')
      call close_if_open(daf1)
   end subroutine test_spice_transfer

   !> HUGE and -HUGE in a summary and in an array survive DAFBT and DAFTB
   !> (SPICELIB's HX2DP refused them: SPICE(DECODINGERROR)).
   subroutine test_huge_transfer()
      integer(ip) :: h
      real(wp) :: sum(nd + (ni + 1)/2)
      call remove(daf1)
      call ctx%dafonw(daf1, 'TEST', nd, ni, 'PEPPER transfer test, HUGE', 0_ip, h)
      call ctx%dafps(nd, ni, [huge(1.0_wp), -huge(1.0_wp)], [1_ip, 2_ip, 3_ip, 0_ip, 0_ip], sum)
      call ctx%dafbna(h, sum, 'HUGE')
      call ctx%dafada([huge(1.0_wp), -huge(1.0_wp), tiny(1.0_wp), -tiny(1.0_wp), 0.0_wp], 5_ip)
      call ctx%dafena()
      call ctx%dafcls(h)
      call check_ok('test_huge_transfer: the DAF')
      call to_text(daf1, xfr)
      call check_ok('dafbt: HUGE')
      call to_binary(xfr, daf2)
      call check_ok('daftb: HUGE')
      call check(same_daf(daf1, daf2), 'SPICE transfer round trip of HUGE and -HUGE, bit for bit')
   end subroutine test_huge_transfer

   !> Convert the DAF `binary` to the SPICE transfer file `text`.
   subroutine to_text(binary, text)
      character(*), intent(in) :: binary  !! the DAF
      character(*), intent(in) :: text  !! the transfer file to create
      integer :: unit
      call remove(text)
      open (newunit=unit, file=text, status='new', action='write')
      call ctx%dafbt(binary, int(unit, ip))
      close (unit)
   end subroutine to_text

   !> Convert a SPICE transfer file to the DAF `binary`: open it, skip the
   !> information line, and call [[daftb]].
   subroutine to_binary(text, binary)
      character(*), intent(in) :: text  !! the transfer file
      character(*), intent(in) :: binary  !! the DAF to create
      integer :: unit, ios
      character(80) :: info
      call remove(binary)
      open (newunit=unit, file=text, status='old', action='read')
      read (unit, '(a)', iostat=ios) info
      call ctx%daftb(int(unit, ip), binary)
      close (unit)
   end subroutine to_binary

   !> Convert an old-format text file to the DAF `binary` with DAFT2B.
   subroutine old_to_binary(text, binary)
      character(*), intent(in) :: text  !! the text file
      character(*), intent(in) :: binary  !! the DAF to create
      integer :: unit
      call remove(binary)
      open (newunit=unit, file=text, status='old', action='read')
      call ctx%daft2b(int(unit, ip), binary, 0_ip)
      close (unit)
   end subroutine old_to_binary

   !> Replace line `k` of the original text file by `new` (or cut the file
   !> before line `k` if `new` is absent), convert the damaged file (the
   !> SPICE transfer format with DAFTB if `spice_format`, else the old one
   !> with DAFT2B), and check the error.
   subroutine damaged(spice_format, k, new, short, what)
      logical, intent(in) :: spice_format  !! DAFTB, not DAFT2B
      integer, intent(in) :: k  !! the line
      character(*), intent(in), optional :: new  !! the new line
      character(*), intent(in) :: short  !! the expected short error
      character(*), intent(in) :: what  !! what was checked
      character(3000) :: old
      if (k < 1) then
         call check(.false., 'damaged: no such line: '//what)
         return
      end if
      if (present(new)) then
         old = lines(k)
         lines(k) = new
         call write_lines(bad, nlines)
         lines(k) = old
      else
         call write_lines(bad, k - 1)
      end if
      if (spice_format) then
         call to_binary(bad, daf2)
      else
         call old_to_binary(bad, daf2)
      end if
      call check_error(short, what)
      call close_if_open(daf2)
   end subroutine damaged

   !> DAFTB refuses damaged transfer files: bad array markers and counts,
   !> unknown keywords, a file that ends early (anywhere), a bad ID word,
   !> bad encodings.
   subroutine test_spice_transfer_errors()
      character(*), parameter :: err = 'SPICE(BADDAFTRANSFERFILE)'
      integer :: kb, ke, kt, nb, cb, k
      character(100) :: kw
      call make_daf(daf1, .true.)
      call to_text(daf1, xfr)
      call read_lines(xfr)
      kb = find_line('BEGIN_ARRAY')
      ke = find_line('END_ARRAY')
      kt = find_line('TOTAL_ARRAYS')
      read (lines(kb)(len('BEGIN_ARRAY') + 1:), *) nb, cb
      call damaged(.true., kb, 'BEGIN_ARRAY X 5', err, 'daftb: bad array number')
      call damaged(.true., kb, 'BEGIN_ARRAY 1 X', err, 'daftb: bad count')
      call damaged(.true., ke, 'END_ARRAY X 5', err, 'daftb: bad end array number')
      write (kw, '(a, i0, a)') 'END_ARRAY ', nb, ' X'
      call damaged(.true., ke, kw, err, 'daftb: bad end count')
      write (kw, '(a, i0, 1x, i0)') 'END_ARRAY ', nb + 1, cb
      call damaged(.true., ke, kw, err, 'daftb: array numbers differ')
      write (kw, '(a, i0, 1x, i0)') 'END_ARRAY ', nb, cb + 1
      call damaged(.true., ke, kw, err, 'daftb: counts differ')
      call damaged(.true., kt, 'TOTAL_ARRAYS X', err, 'daftb: bad total')
      write (kw, '(a, i0)') 'TOTAL_ARRAYS ', narr + 1
      call damaged(.true., kt, kw, err, 'daftb: numbers of arrays differ')
      call damaged(.true., kb, 'NOT_A_KEYWORD 1 2', err, 'daftb: unknown keyword')
      call damaged(.true., 2, '''DAS/EK''', 'SPICE(NOTADAFFILE)', 'daftb: not a DAF')
      call damaged(.true., 3, '''XYZ''', 'SPICE(DECODINGERROR)', 'daftb: bad ND')
      call damaged(.true., kb + 2, '''1.5^1''', 'SPICE(DECODINGERROR)', 'daftb: bad summary double')
      call damaged(.true., kb + 2 + nd, '''XYZ''', 'SPICE(DECODINGERROR)', 'daftb: bad summary integer')
      call damaged(.true., kb + 2 + nd + ni - 2, 'x', 'SPICE(FILEREADFAILED)', 'daftb: bad count of data')
      call damaged(.true., kb + 2 + nd + ni - 1, '''1.5^1''', 'SPICE(DECODINGERROR)', 'daftb: bad data')
      ! the file cut before each of its lines up to the first array's
      ! data, and before the total: every read fails (RDENCI and RDENCD
      ! signal FILEREADFAILED too)
      do k = 2, kb + 2 + nd + ni
         call damaged(.true., k, short='SPICE(FILEREADFAILED)', what='daftb: the file ends early')
      end do
      call damaged(.true., kt, short='SPICE(FILEREADFAILED)', what='daftb: no total')
      call remove(bad)
      call remove(xfr)
      call remove(daf2)
   end subroutine test_spice_transfer_errors

   !> DAFB2T writes a DAF in the old text format, DAFT2B reads it back; and
   !> DAFB2A, DAFA2B (the same through file names), with reserved records.
   subroutine test_old_transfer()
      integer :: unit
      call make_daf(daf1, .true.)
      call remove(xfr)
      open (newunit=unit, file=xfr, status='new', action='write')
      call ctx%dafb2t(daf1, int(unit, ip))
      close (unit)
      call old_to_binary(xfr, daf2)
      call check_ok('dafb2t, daft2b')
      call check(same_daf(daf1, daf2), 'old text transfer round trip')
      call remove(xfr)
      call remove(daf2)
      call ctx%dafb2a(daf1, xfr)
      call ctx%dafa2b(xfr, daf2, 2_ip)
      call check_ok('dafb2a, dafa2b')
      call check(same_daf(daf1, daf2, 2_ip*128_ip), 'dafb2a, dafa2b round trip (two reserved records)')
      ! errors: a text file that exists; no such files
      call ctx%dafb2a(daf1, xfr)
      call check(ctx%failed(), 'dafb2a: the text file exists')
      call ctx%reset()
      call remove(daf2)
      call ctx%dafb2a(daf2, txt)
      call check(ctx%failed(), 'dafb2a: no such DAF')
      call ctx%reset()
      call close_if_open(daf2)
      call remove(txt)
      call ctx%dafa2b(txt, daf2, 0_ip)
      call check(ctx%failed(), 'dafa2b: no such text file')
      call ctx%reset()
      ! DAFB2T: no such file; a unit opened for reading
      open (newunit=unit, file=xfr, status='old', action='read')
      call ctx%dafb2t(daf2, int(unit, ip))
      call check(ctx%failed(), 'dafb2t: no such file')
      call ctx%reset()
      call ctx%dafb2t(daf1, int(unit, ip))
      call check_error('SPICE(DAFWRITEFAIL)', 'dafb2t: a unit opened for reading')
      close (unit)
      call close_if_open(daf1)
      call remove(xfr)
      call remove(daf2)
   end subroutine test_old_transfer

   !> DAFT2B refuses damaged text files: cut before any line (every read
   !> fails), too large a chunk, names or internal file names that differ,
   !> a bad ID word.
   subroutine test_old_transfer_errors()
      integer :: unit, k, i, k0
      integer(ip) :: n, lens(narr + 2)
      real(wp) :: sums(nd + (ni + 1)/2, narr + 2), data(maxlen, narr + 2)
      character(40) :: names(narr + 2)
      character(3000) :: old
      call make_daf(daf1, .true.)
      call remove(xfr)
      open (newunit=unit, file=xfr, status='new', action='write')
      call ctx%dafb2t(daf1, int(unit, ip))
      close (unit)
      call read_lines(xfr)
      do k = 1, nlines
         if (k > 60 .and. k < nlines - 5) cycle  ! (not inside the long array)
         call damaged(.false., k, short='SPICE(DAFREADFAIL)', what='daft2b: the file ends early')
      end do
      call damaged(.false., 1, '''DAS/EK''', 'SPICE(NOTADAFFILE)', 'daft2b: not a DAF')
      ! the lines of DAFB2T: ID word, ND, NI, internal file name, then for
      ! each array: 1, its name, its doubles, its integers, chunks (size,
      ! values), 0, its name again; then 0 and the internal file name again
      call damaged(.false., nlines, ' ''another name''', 'SPICE(DAFNOIFNMATCH)', &
                   'daft2b: internal file names differ')
      k = 0
      do i = 1, nlines
         if (adjustl(lines(i)) == '0' .and. k == 0) k = i
      end do
      call damaged(.false., k + 1, ' ''another array name''', 'SPICE(DAFNONAMEMATCH)', &
                   'daft2b: array names differ')
      ! the first chunk of the first array: its size, 4 (the first line
      ! that is just 4: the lines before are 1, the name, the doubles and
      ! the three integers of the summary)
      k = 0
      do i = 1, nlines
         if (adjustl(lines(i)) == '4' .and. k == 0) k = i
      end do
      call damaged(.false., k, ' 5000', 'SPICE(DAFOVERFLOW)', 'daft2b: a chunk too large')
      ! the four values of that chunk: bad numbers; repeat counts (as some
      ! compilers write them in list-directed output)
      call damaged(.false., k + 1, ' abc 1 2 3', 'SPICE(DAFREADFAIL)', 'daft2b: a bad number')
      call damaged(.false., k + 1, ' 0*1.0 1 2 3', 'SPICE(DAFREADFAIL)', 'daft2b: a repeat count of 0')
      call damaged(.false., k + 1, ' x*1.0 1 2 3', 'SPICE(DAFREADFAIL)', 'daft2b: a bad repeat count')
      ! (the values may take more than one line: compilers that write 80
      ! columns; the chunks end with a line 0)
      k0 = k + 1
      do while (adjustl(lines(k0)) /= '0')
         k0 = k0 + 1
      end do
      old = lines(k + 1)
      lines(k + 1) = ' 2*0.0, 2*0.125'
      call write_lines(bad, k + 1, k0, nlines)
      lines(k + 1) = old
      call old_to_binary(bad, daf2)
      call contents(daf2, n, sums, names, lens, data)
      call check(.not. ctx%failed() .and. n == narr .and. all(data(:4, 1) == [0.0_wp, 0.0_wp, 0.125_wp, 0.125_wp]), &
                 'daft2b: repeat counts')
      call ctx%reset()
      ! DAFA2B: a text file that DAFT2B refuses
      call write_lines(bad, 5)
      call remove(daf2)
      call ctx%dafa2b(bad, daf2, 0_ip)
      call check_error('SPICE(DAFREADFAIL)', 'dafa2b: a text file that ends early')
      call close_if_open(daf2)
      call remove(xfr)
      call remove(bad)
      call remove(daf2)
   end subroutine test_old_transfer_errors

end program test_daf_transfer
