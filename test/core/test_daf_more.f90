!> DAF files through the module API, beyond writing and searching: the
!> comment area (DAFAC, DAFEC, DAFDC, daf_comments), reserved records
!> (DAFARR, DAFRRR) in a file of several summary records, reordering
!> (DAFRA), renaming and rewriting summaries (DAFRN, DAFRS, DAFWS),
!> searches (DAFCS, DAFGH, DAFFPA), and the errors of the DAF routines:
!> bad parameters, no search or write in progress, bad addresses and
!> records, files open for reading.
program test_daf_more

   use pepper_kinds, only: ip, wp
   use pepper_containers, only: string
   use pepper_instance_module, only: pepper_instance, pepper_context

   implicit none

   character(*), parameter :: daf1 = 'test_daf_more_1.daf'  !! a DAF written by the test
   character(*), parameter :: daf2 = 'test_daf_more_2.daf'  !! another one
   integer(ip), parameter :: nd = 1  !! doubles in a summary
   integer(ip), parameter :: ni = 3  !! integers in a summary (with the two addresses)
   integer(ip), parameter :: ss = nd + (ni + 1)/2  !! size of a summary
   integer(ip), parameter :: narr = 100  !! arrays in the test DAF (three summary records)
   type(pepper_instance), target :: spice
   type(pepper_context), target :: ctx
   character(80) :: comments(30)
   integer :: failures = 0

   ctx = spice%new_context()
   call make_comments()
   call remove(daf1)
   call remove(daf2)

   call test_comments()
   call test_comment_records()
   call test_reserved()
   call test_reorder()
   call test_rename()
   call test_searches()
   call test_search_errors()
   call test_open_errors()
   call test_write_errors()
   call test_address_errors()

   call ctx%close_unloaded_files()
   call remove(daf1)
   call remove(daf2)

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_daf_more: all checks passed'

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

   !> Check that the last call (of `c`, or of the test's context) signalled
   !> the short error `short`, then clear the error.
   subroutine check_error(short, what, c)
      character(*), intent(in) :: short  !! the expected short error message
      character(*), intent(in) :: what  !! what was checked
      type(pepper_context), intent(inout), optional, target :: c  !! the context (default: the test's)
      type(pepper_context), pointer :: p
      character(80) :: msg
      character(1840) :: long
      if (present(c)) then
         p => c
      else
         p => ctx
      end if
      msg = ' '
      if (p%failed()) call p%getmsg('SHORT', msg)
      if (msg /= short) then
         failures = failures + 1
         print '(4a)', 'FAILED: ', what, ': expected ', short
         if (p%failed()) then
            call p%getmsg('LONG', long)
            print '(4a)', '   got ', trim(msg), ': ', trim(long)
         else
            print '(a)', '   no error'
         end if
      end if
      call p%reset()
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

   !> Comment lines: printable characters, blank lines.
   subroutine make_comments()
      integer :: i, j
      do i = 1, size(comments)
         comments(i) = ' '
         if (mod(i, 6) == 0) cycle
         do j = 1, 50 + mod(i*7, 30)
            comments(i)(j:j) = achar(32 + mod(i*11 + j*3, 95))
         end do
      end do
   end subroutine make_comments

   !> The name of array `k`.
   pure function array_name(k) result(name)
      integer(ip), intent(in) :: k  !! the array number
      character(8) :: name  !! its name
      write (name, '(a, i4.4)') 'ARR ', k
   end function array_name

   !> The length of array `k`.
   pure integer(ip) function array_length(k)
      integer(ip), intent(in) :: k  !! the array number
      array_length = mod(k*7_ip, 50_ip) + 1
   end function array_length

   !> Write a DAF of `n` arrays (array k: the values 1000 k + 1, ...;
   !> summary: the double k/2, the integer k), with `resv` reserved records.
   subroutine make_daf(name, n, resv)
      character(*), intent(in) :: name  !! the file
      integer(ip), intent(in) :: n  !! number of arrays
      integer(ip), intent(in) :: resv  !! number of reserved records
      integer(ip) :: h, k, i, m
      real(wp) :: sum(ss)
      call remove(name)
      call ctx%dafonw(name, 'TEST', nd, ni, 'PEPPER more DAF tests', resv, h)
      do k = 1, n
         m = array_length(k)
         call ctx%dafps(nd, ni, [real(k, wp)/2.0_wp], [k, 0_ip, 0_ip], sum)
         call ctx%dafbna(h, sum, array_name(k))
         call ctx%dafada([(1000.0_wp*k + i, i = 1, m)], m)
         call ctx%dafena()
      end do
      call ctx%dafcls(h)
      call check_ok('make_daf '//name)
   end subroutine make_daf

   !> Whether the open DAF `h` has the arrays of [[make_daf]] in the order
   !> `order` (the array numbers, in the order of the file).
   logical function has_arrays(h, order) result(ok)
      integer(ip), intent(in) :: h  !! the file's handle
      integer(ip), intent(in) :: order(:)  !! the array numbers, in order
      real(wp) :: sum(ss), dc(nd), data(60)
      integer(ip) :: ic(ni), k, i, m
      character(8) :: name
      logical :: found
      ok = .true.
      call ctx%dafbfs(h)
      do k = 1, size(order)
         call ctx%daffna(found)
         if (.not. found) then
            ok = .false.
            exit
         end if
         call ctx%dafgs(sum)
         call ctx%dafgn(name)
         call ctx%dafus(sum, nd, ni, dc, ic)
         m = array_length(order(k))
         call ctx%dafgda(h, ic(2), ic(3), data)
         ok = ok .and. name == array_name(order(k)) .and. ic(1) == order(k) .and. &
              dc(1) == real(order(k), wp)/2.0_wp .and. ic(3) - ic(2) + 1 == m .and. &
              all(data(:m) == [(1000.0_wp*order(k) + i, i = 1, m)])
      end do
      if (ok) then
         call ctx%daffna(found)
         ok = .not. found .and. .not. ctx%failed()
      end if
   end function has_arrays

   !> The array numbers 1 to `n`.
   pure function natural(n) result(order)
      integer(ip), intent(in) :: n  !! how many
      integer(ip) :: order(n)  !! 1, 2, ..., n
      integer(ip) :: i
      order = [(i, i = 1, n)]
   end function natural

   !> All the comments of the open DAF `h`, through DAFEC in pieces of
   !> `piece` lines.
   subroutine all_comments(h, piece, lines, n)
      integer(ip), intent(in) :: h  !! the file's handle
      integer(ip), intent(in) :: piece  !! lines per call of DAFEC
      character(*), intent(out) :: lines(:)  !! the comments
      integer(ip), intent(out) :: n  !! the number of lines
      integer(ip) :: got
      logical :: done
      character(len(lines)) :: buf(piece)
      n = 0
      done = .false.
      do while (.not. done .and. .not. ctx%failed())
         call ctx%dafec(h, piece, got, buf, done)
         lines(n + 1:n + got) = buf(:got)
         n = n + got
      end do
   end subroutine all_comments

   !> DAFAC (lines in several records, appended to; a line that ends at the
   !> end of a record, an end of comments that starts one), DAFEC (in
   !> pieces; two files at once), daf_comments, DAFDC; their errors.
   subroutine test_comments()
      integer(ip) :: h, h2, n, n2, k
      character(1840) :: long
      character(1000) :: lines(70), lines2(70), buf(2)
      type(string), allocatable :: cl(:)
      logical :: done, same
      call make_daf(daf1, 10_ip, 0_ip)
      call ctx%dafopw(daf1, h)
      call ctx%dafac(h, 0_ip, comments)
      call check_error('SPICE(INVALIDARGUMENT)', 'dafac: N = 0')
      call ctx%dafac(h, 1_ip, ['bad '//achar(9)//' tab'])
      call check_error('SPICE(ILLEGALCHARACTER)', 'dafac: a nonprinting character')
      call ctx%dafac(h, int(size(comments), ip), comments)
      call ctx%dafac(h, 3_ip, [character(80) :: 'appended 1', 'appended 2', ''])
      call check_ok('dafac')
      call ctx%dafcls(h)
      call check(has_arrays_of(daf1, natural(10_ip)), 'dafac: the arrays are still there')
      call ctx%dafopr(daf1, h)
      call all_comments(h, 4_ip, lines, n)
      call check(n == size(comments) + 3 .and. all(lines(:size(comments)) == comments) .and. &
                 lines(n - 2) == 'appended 1' .and. lines(n) == ' ', 'dafec: the comments in pieces')
      call ctx%daf_comments(h, cl)
      same = size(cl) == n
      if (same) then
         do k = 1, n
            same = same .and. cl(k)%s == trim(lines(k))
         end do
      end if
      call check(same .and. .not. ctx%failed(), 'daf_comments: the same lines')
      call ctx%dafec(h, 0_ip, n, buf, done)
      call check_error('SPICE(INVALIDARGUMENT)', 'dafec: BUFSIZ = 0')
      call ctx%dafac(h, 1_ip, ['x'])
      ! the message names the whole file (DAFSIH had a one-character name)
      call ctx%getmsg('LONG', long)
      call check(index(long, daf1//'''') > 0, 'dafac, dafsih: the whole file name: '//trim(long))
      call check_error('SPICE(DAFINVALIDACCESS)', 'dafac: a file open for reading')
      call ctx%dafdc(h)
      call check_error('SPICE(DAFINVALIDACCESS)', 'dafdc: a file open for reading')
      ! two files read in pieces at the same time
      call make_daf(daf2, 3_ip, 0_ip)
      call ctx%dafopw(daf2, h2)
      call ctx%dafac(h2, int(size(comments), ip), comments)
      call ctx%dafcls(h2)
      call ctx%dafopr(daf2, h2)
      call ctx%dafec(h2, 2_ip, n2, lines2, done)
      call all_comments(h, 5_ip, lines, n)
      call all_comments(h2, 3_ip, lines2(3:), k)
      call check(n == size(comments) + 3 .and. k + n2 == size(comments) .and. &
                 all(lines2(:size(comments)) == comments), 'dafec: two files at once')
      call ctx%dafcls(h2)
      call ctx%dafcls(h)
      ! lines that end at the end of a record: a line of 1000 characters
      ! (its end of line starts a record), a line of 999 (the end of the
      ! comments starts a record)
      call ctx%dafopw(daf1, h)
      call ctx%dafdc(h)
      call check_ok('dafdc')
      lines(1) = repeat('a', 1000)
      lines(2) = repeat('b', 998)
      call ctx%dafac(h, 2_ip, lines)
      call ctx%dafcls(h)
      call ctx%dafopr(daf1, h)
      call all_comments(h, 3_ip, lines2, n)
      call check(n == 2 .and. lines2(1) == repeat('a', 1000) .and. lines2(2) == repeat('b', 998), &
                 'dafac: lines that end at the end of a record')
      call ctx%dafcls(h)
      call ctx%dafopw(daf1, h)
      call ctx%dafdc(h)
      lines(1) = repeat('c', 999)
      call ctx%dafac(h, 1_ip, lines)
      call ctx%dafcls(h)
      call ctx%dafopr(daf1, h)
      call all_comments(h, 3_ip, lines2, n)
      call check(n == 1 .and. lines2(1) == repeat('c', 999), 'dafac: the end of the comments starts a record')
      call ctx%dafcls(h)
      ! no comments at all
      call ctx%dafopw(daf1, h)
      call ctx%dafdc(h)
      call ctx%dafcls(h)
      call ctx%dafopr(daf1, h)
      call ctx%dafec(h, 3_ip, n, lines, done)
      call check(n == 0 .and. done .and. .not. ctx%failed(), 'dafec: no comment records')
      call ctx%daf_comments(h, cl)
      call check(size(cl) == 0 .and. .not. ctx%failed(), 'daf_comments: no comment records')
      call ctx%dafcls(h)
      call check(has_arrays_of(daf1, natural(10_ip)), 'dafdc: the arrays are still there')
      call ctx%dafec(h, 3_ip, n, lines, done)
      call check_error('SPICE(DAFNOSUCHHANDLE)', 'dafec: a closed file')
      call remove(daf2)
   end subroutine test_comments

   !> Whether the DAF `name` has the arrays of [[make_daf]] in the order
   !> `order`.
   logical function has_arrays_of(name, order) result(ok)
      character(*), intent(in) :: name  !! the file
      integer(ip), intent(in) :: order(:)  !! the array numbers, in order
      integer(ip) :: h
      call ctx%dafopr(name, h)
      ok = has_arrays(h, order)
      call ctx%dafcls(h)
   end function has_arrays_of

   !> Comment records that are reserved and empty (DAFEC finds no
   !> comments; DAFAC fills them), and one that is damaged (no end of
   !> comments): BADCOMMENTAREA.
   subroutine test_comment_records()
      integer(ip) :: h, n
      character(80) :: lines(40)
      character(1000) :: crec
      type(string), allocatable :: cl(:)
      logical :: done
      call make_daf(daf1, 5_ip, 3_ip)
      call ctx%dafopr(daf1, h)
      call ctx%dafec(h, 3_ip, n, lines, done)
      call check(n == 0 .and. done .and. .not. ctx%failed(), 'dafec: empty reserved records')
      call ctx%daf_comments(h, cl)
      call check(size(cl) == 0 .and. .not. ctx%failed(), 'daf_comments: empty reserved records')
      call ctx%dafcls(h)
      call ctx%dafopw(daf1, h)
      call ctx%dafac(h, int(size(comments), ip), comments)
      call ctx%dafcls(h)
      call ctx%dafopr(daf1, h)
      call all_comments(h, 7_ip, lines, n)
      call check(n == size(comments) .and. all(lines(:n) == comments), 'dafac: in reserved records')
      call ctx%dafcls(h)
      call check(has_arrays_of(daf1, natural(5_ip)), 'dafac in reserved records: the arrays')
      ! damaged: the comment records without an end of comments
      call make_daf(daf1, 5_ip, 2_ip)
      call ctx%dafopw(daf1, h)
      crec = repeat('z', 1000)
      call ctx%dafwcr(h, 2_ip, crec)
      call ctx%dafwcr(h, 3_ip, crec)
      call ctx%dafac(h, 1_ip, ['x'])
      call check_error('SPICE(BADCOMMENTAREA)', 'dafac: no end of comments')
      call ctx%dafcls(h)
      call ctx%dafopr(daf1, h)
      call ctx%dafec(h, 3_ip, n, lines, done)
      call check_error('SPICE(BADCOMMENTAREA)', 'dafec: no end of comments')
      call ctx%daf_comments(h, cl)
      call check_error('SPICE(BADCOMMENTAREA)', 'daf_comments: no end of comments')
      call ctx%dafrcr(h, 2_ip, crec(1:999))
      call check_error('SPICE(DAFBADCRECLEN)', 'dafrcr: a record of 999 characters')
      call ctx%dafrcr(h, 1000_ip, crec)
      call check_error('SPICE(DAFCRNOTFOUND)', 'dafrcr: past the end of the file')
      call ctx%dafwcr(h, 2_ip, crec)
      call check_error('SPICE(DAFINVALIDACCESS)', 'dafwcr: a file open for reading')
      call ctx%dafcls(h)
   end subroutine test_comment_records

   !> DAFARR and DAFRRR in a file of three summary records: the arrays stay
   !> as they were; DAFRRR removes at most the reserved records there are.
   subroutine test_reserved()
      integer(ip) :: h, nd2, ni2, fward, bward, free
      character(60) :: ifname
      call make_daf(daf1, narr, 0_ip)
      call ctx%dafopw(daf1, h)
      call ctx%dafarr(h, 3_ip)
      call ctx%dafrfr(h, nd2, ni2, ifname, fward, bward, free)
      call check(fward == 5 .and. .not. ctx%failed(), 'dafarr: three reserved records')
      call check(has_arrays(h, natural(narr)), 'dafarr: the arrays')
      call ctx%dafrrr(h, 2_ip)
      call ctx%dafrfr(h, nd2, ni2, ifname, fward, bward, free)
      call check(fward == 3 .and. .not. ctx%failed(), 'dafrrr: one reserved record left')
      call check(has_arrays(h, natural(narr)), 'dafrrr: the arrays')
      call ctx%dafrrr(h, 10_ip)
      call ctx%dafrfr(h, nd2, ni2, ifname, fward, bward, free)
      call check(fward == 2 .and. .not. ctx%failed(), 'dafrrr: more than there are, all removed')
      call ctx%dafrrr(h, 1_ip)
      call check_ok('dafrrr: none left')
      call ctx%dafcls(h)
      call check(has_arrays_of(daf1, natural(narr)), 'dafarr, dafrrr: the arrays, after closing')
      call ctx%dafopr(daf1, h)
      call ctx%dafrrr(h, 1_ip)
      call check_error('SPICE(DAFINVALIDACCESS)', 'dafrrr: a file open for reading')
      call ctx%dafarr(h, 1_ip)
      call check_error('SPICE(DAFINVALIDACCESS)', 'dafarr: a file open for reading')
      call ctx%dafcls(h)
   end subroutine test_reserved

   !> DAFRA: arrays in a new order (cycles of the order vector), across
   !> summary records; its errors.
   subroutine test_reorder()
      integer(ip) :: h, order(narr), expect(narr), i
      call make_daf(daf1, narr, 0_ip)
      call ctx%dafopw(daf1, h)
      ! reverse the order, and swap the first two after that
      order = [(narr + 1 - i, i = 1, narr)]
      expect = order
      call ctx%dafra(h, order, narr)
      call check(all(order == expect) .and. .not. ctx%failed(), 'dafra: the order vector is restored')
      call check(has_arrays(h, expect), 'dafra: the arrays in reverse order')
      order = natural(narr)
      order(1:3) = [3_ip, 1_ip, 2_ip]
      call ctx%dafra(h, order, 3_ip)
      expect(1:3) = [expect(3), expect(1), expect(2)]
      call check(has_arrays(h, expect), 'dafra: a cycle of three')
      call ctx%dafra(h, order, 1_ip)
      call check_ok('dafra: N = 1, nothing to do')
      order(1:3) = [1_ip, 1_ip, 2_ip]
      call ctx%dafra(h, order, 3_ip)
      call check_error('SPICE(DISORDER)', 'dafra: not an order vector')
      order = natural(narr)
      call ctx%dafcls(h)
      call make_daf(daf1, 3_ip, 0_ip)
      call ctx%dafopw(daf1, h)
      call ctx%dafra(h, order, 4_ip)
      call check_error('SPICE(DISARRAY)', 'dafra: more than the arrays')
      call ctx%dafcls(h)
   end subroutine test_reorder

   !> DAFRN (new names) and DAFRS (new summaries) for arrays in each of
   !> the summary records, then read back; DAFWS.
   subroutine test_rename()
      integer(ip) :: h, k, ic(ni)
      real(wp) :: sum(ss), dc(nd)
      character(8) :: name, new_name
      logical :: found, ok
      call make_daf(daf1, narr, 0_ip)
      call ctx%dafopw(daf1, h)
      call ctx%dafbfs(h)
      do k = 1, narr
         call ctx%daffna(found)
         if (mod(k, 3_ip) == 0) then
            name = array_name(k)
            call ctx%dafrn('NEW '//name(5:))
            call ctx%dafgs(sum)
            call ctx%dafus(sum, nd, ni, dc, ic)
            call ctx%dafps(nd, ni, -dc, ic, sum)
            call ctx%dafrs(sum)
         else if (mod(k, 3_ip) == 1) then
            call ctx%dafgs(sum)
            call ctx%dafws(sum)
         end if
      end do
      call ctx%dafcls(h)
      call check_ok('dafrn, dafrs, dafws')
      call ctx%dafopr(daf1, h)
      call ctx%dafbfs(h)
      ok = .true.
      do k = 1, narr
         call ctx%daffna(found)
         call ctx%dafgn(name)
         call ctx%dafgs(sum)
         call ctx%dafus(sum, nd, ni, dc, ic)
         if (mod(k, 3_ip) == 0) then
            new_name = array_name(k)
            new_name(1:4) = 'NEW '
            ok = ok .and. name == new_name .and. dc(1) == -real(k, wp)/2.0_wp
         else
            ok = ok .and. name == array_name(k) .and. dc(1) == real(k, wp)/2.0_wp
         end if
      end do
      call check(ok .and. .not. ctx%failed(), 'dafrn, dafrs: the new names and summaries')
      ! DAFRN, DAFRS, DAFWS on a file open for reading
      call ctx%dafbfs(h)
      call ctx%daffna(found)
      call ctx%dafrn('X')
      call check_error('SPICE(DAFINVALIDACCESS)', 'dafrn: a file open for reading')
      call ctx%dafrs(sum)
      call check_error('SPICE(DAFINVALIDACCESS)', 'dafrs: a file open for reading')
      call ctx%dafws(sum)
      call check_error('SPICE(DAFILLEGWRITE)', 'dafws: a file open for reading')
      call ctx%dafcls(h)
   end subroutine test_rename

   !> Searches: backward (DAFBBS, DAFFPA) across summary records; two
   !> searches at once (DAFCS selects one, DAFGH tells which).
   subroutine test_searches()
      integer(ip) :: h1, h2, h, k, ic(ni)
      real(wp) :: sum(ss), dc(nd)
      logical :: found, ok
      call make_daf(daf1, narr, 0_ip)
      call make_daf(daf2, 5_ip, 0_ip)
      call ctx%dafopr(daf1, h1)
      call ctx%dafopr(daf2, h2)
      call ctx%dafbbs(h1)
      ok = .true.
      do k = narr, 1, -1
         call ctx%daffpa(found)
         call ctx%dafgs(sum)
         call ctx%dafus(sum, nd, ni, dc, ic)
         ok = ok .and. found .and. ic(1) == k
      end do
      call ctx%daffpa(found)
      call check(ok .and. .not. found .and. .not. ctx%failed(), 'dafbbs, daffpa: all arrays backward')
      call ctx%dafbfs(h1)
      call ctx%daffna(found)
      call ctx%dafbfs(h2)
      call ctx%daffna(found)
      call ctx%daffna(found)
      call ctx%dafgh(h)
      call check(h == h2, 'dafgh: the latest search')
      call ctx%dafcs(h1)
      call ctx%dafgh(h)
      call check(h == h1, 'dafcs, dafgh: the first search again')
      call ctx%daffna(found)
      call ctx%dafgs(sum)
      call ctx%dafus(sum, nd, ni, dc, ic)
      call check(found .and. ic(1) == 2, 'dafcs: the first search goes on')
      call ctx%dafcs(h2)
      call ctx%daffna(found)
      call ctx%dafgs(sum)
      call ctx%dafus(sum, nd, ni, dc, ic)
      call check(found .and. ic(1) == 3, 'dafcs: the second search goes on')
      call ctx%dafcls(h2)
      call ctx%dafcs(h2)
      call check_error('SPICE(DAFNOSUCHHANDLE)', 'dafcs: a closed file')
      call ctx%dafcls(h1)
      call make_daf(daf2, 3_ip, 0_ip)
      call ctx%dafopr(daf2, h2)
      call ctx%dafcs(h2)
      call check_error('SPICE(DAFNOSEARCH)', 'dafcs: a file not searched')
      call ctx%dafcls(h2)
      call remove(daf2)
   end subroutine test_searches

   !> The search routines in a new context (no search), before the first
   !> array and after the last.
   subroutine test_search_errors()
      integer(ip) :: h, reads, reqs
      real(wp) :: sum(ss)
      character(8) :: name
      logical :: found
      call make_daf(daf1, 3_ip, 0_ip)
      block
         type(pepper_context) :: c1, c2, c3, c4, c5, c6, c7, c8
         c1 = spice%new_context()
         c2 = spice%new_context()
         c3 = spice%new_context()
         c4 = spice%new_context()
         c5 = spice%new_context()
         c6 = spice%new_context()
         c7 = spice%new_context()
         c8 = spice%new_context()
         call c1%dafgs(sum)
         call check_error('SPICE(DAFNOSEARCH)', 'dafgs: no search', c1)
         call c2%dafgn(name)
         call check_error('SPICE(DAFNOSEARCH)', 'dafgn: no search', c2)
         call c3%dafgh(h)
         call check_error('SPICE(DAFNOSEARCH)', 'dafgh: no search', c3)
         call c4%dafrs(sum)
         call check_error('SPICE(DAFNOSEARCH)', 'dafrs: no search', c4)
         call c5%dafws(sum)
         call check_error('SPICE(DAFNOSEARCH)', 'dafws: no search', c5)
         call c6%dafrn(name)
         call check_error('SPICE(DAFNOSEARCH)', 'dafrn: no search', c6)
         call c7%daffna(found)
         call check_error('SPICE(DAFNOSEARCH)', 'daffna: no search', c7)
         call c8%daffpa(found)
         call check_error('SPICE(DAFNOSEARCH)', 'daffpa: no search', c8)
         call c1%dafcs(1_ip)
         call check(c1%failed(), 'dafcs: no such file')
         call c1%reset()
         call c2%dafada([1.0_wp], 1_ip)
         call check_error('SPICE(DAFNOWRITE)', 'dafada: no write', c2)
         call c3%dafena()
         call check_error('SPICE(DAFNOWRITE)', 'dafena: no write', c3)
         call c4%dafnrr(reads, reqs)
         call check(reads == 0 .and. reqs == 0, 'dafnrr: a new context')
      end block
      call ctx%dafopw(daf1, h)
      call ctx%dafbfs(h)
      call ctx%dafgs(sum)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafgs: before the first array')
      call ctx%dafgn(name)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafgn: before the first array')
      call ctx%dafrs(sum)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafrs: before the first array')
      call ctx%dafws(sum)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafws: before the first array')
      call ctx%dafrn(name)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafrn: before the first array')
      call ctx%daffna(found)
      call ctx%daffna(found)
      call ctx%daffna(found)
      call ctx%daffna(found)
      call check(.not. found, 'daffna: past the last array')
      call ctx%dafgs(sum)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafgs: after the last array')
      call ctx%dafgn(name)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafgn: after the last array')
      call ctx%dafrs(sum)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafrs: after the last array')
      call ctx%dafws(sum)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafws: after the last array')
      call ctx%dafrn(name)
      call check_error('SPICE(NOCURRENTARRAY)', 'dafrn: after the last array')
      call ctx%dafcls(h)
   end subroutine test_search_errors

   !> DAFONW and DAFOPN: bad parameters; reserved records (DAFOPN, the old
   !> way of making a DAF); DAFOPW, DAFOPR of files that are not DAFs.
   subroutine test_open_errors()
      integer(ip) :: h, nd2, ni2, fward, bward, free
      character(60) :: ifname
      call remove(daf2)
      call ctx%dafonw(daf2, ' ', nd, ni, 'x', 0_ip, h)
      call check_error('SPICE(BLANKFILETYPE)', 'dafonw: a blank type')
      call ctx%dafonw(daf2, 'A'//achar(7), nd, ni, 'x', 0_ip, h)
      call check_error('SPICE(ILLEGALCHARACTER)', 'dafonw: a nonprinting character in the type')
      call ctx%dafonw(daf2, 'TEST', -1_ip, ni, 'x', 0_ip, h)
      call check_error('SPICE(DAFINVALIDPARAMS)', 'dafonw: ND < 0')
      call ctx%dafonw(daf2, 'TEST', nd, 1_ip, 'x', 0_ip, h)
      call check_error('SPICE(DAFINVALIDPARAMS)', 'dafonw: NI < 2')
      call ctx%dafonw(daf2, 'TEST', 120_ip, 20_ip, 'x', 0_ip, h)
      call check_error('SPICE(DAFINVALIDPARAMS)', 'dafonw: the summary too large')
      call ctx%dafonw(daf2, 'TEST', nd, ni, 'x', -1_ip, h)
      call check_error('SPICE(DAFNORESV)', 'dafonw: RESV < 0')
      call ctx%dafopn(daf2, -1_ip, ni, 'x', 0_ip, h)
      call check_error('SPICE(DAFINVALIDPARAMS)', 'dafopn: ND < 0')
      call ctx%dafopn(daf2, nd, 300_ip, 'x', 0_ip, h)
      call check_error('SPICE(DAFINVALIDPARAMS)', 'dafopn: NI too large')
      call ctx%dafopn(daf2, 120_ip, 20_ip, 'x', 0_ip, h)
      call check_error('SPICE(DAFINVALIDPARAMS)', 'dafopn: the summary too large')
      call ctx%dafopn(daf2, nd, ni, 'x', -1_ip, h)
      call check_error('SPICE(DAFNORESV)', 'dafopn: RESV < 0')
      call ctx%dafopn(daf2, nd, ni, 'DAFOPN, reserved records', 3_ip, h)
      call ctx%dafrfr(h, nd2, ni2, ifname, fward, bward, free)
      call check(fward == 5 .and. nd2 == nd .and. ni2 == ni .and. .not. ctx%failed(), &
                 'dafopn: three reserved records')
      call ctx%dafbna(h, [1.0_wp, 0.0_wp], 'ONE')
      call ctx%dafada([1.0_wp, 2.0_wp], 2_ip)
      call ctx%dafena()
      call ctx%dafcls(h)
      call check_ok('dafopn: an array')
      call remove(daf2)
   end subroutine test_open_errors

   !> DAFBNA, DAFADA, DAFENA, DAFCAD: arrays added to two files at once
   !> (DAFCAD switches between them), conflicts; writes to a file open for
   !> reading.
   subroutine test_write_errors()
      integer(ip) :: h, h2, i
      real(wp) :: sum(ss), rec(128)
      call make_daf(daf1, 3_ip, 0_ip)
      call make_daf(daf2, 3_ip, 0_ip)
      call ctx%dafopw(daf1, h)
      call ctx%dafopw(daf2, h2)
      call ctx%dafcad(h)
      call check_error('SPICE(NOARRAYSTARTED)', 'dafcad: no array begun')
      ! array 4 of both files, added in turns
      call ctx%dafps(nd, ni, [2.0_wp], [4_ip, 0_ip, 0_ip], sum)
      call ctx%dafbna(h, sum, array_name(4_ip))
      call ctx%dafada([(4000.0_wp + i, i = 1, 3)], 3_ip)
      call ctx%dafbna(h2, sum, array_name(4_ip))
      call ctx%dafada([(4000.0_wp + i, i = 1, 2)], 2_ip)
      call ctx%dafcad(h)
      call ctx%dafada([(4000.0_wp + i, i = 4, array_length(4_ip))], array_length(4_ip) - 3)
      call ctx%dafena()
      call ctx%dafcad(h2)
      call ctx%dafada([(4000.0_wp + i, i = 3, array_length(4_ip))], array_length(4_ip) - 2)
      call ctx%dafena()
      call check_ok('dafcad: two files at once')
      ! the latest file has no array in progress
      call ctx%dafada([1.0_wp], 1_ip)
      call check_error('SPICE(DAFNEWCONFLICT)', 'dafada: no array begun')
      call ctx%dafena()
      call check_error('SPICE(DAFNEWCONFLICT)', 'dafena: no array begun')
      call ctx%dafcad(h)
      call check_error('SPICE(NOARRAYSTARTED)', 'dafcad: the array was ended')
      call ctx%dafcls(h)
      call ctx%dafcls(h2)
      call check(has_arrays_of(daf1, natural(4_ip)), 'dafcad: the arrays of the first file')
      call check(has_arrays_of(daf2, natural(4_ip)), 'dafcad: the arrays of the second file')
      block
         type(pepper_context) :: c1
         c1 = spice%new_context()
         call ctx%dafopw(daf1, h)
         call c1%dafcad(h)
         call check_error('SPICE(NOARRAYSTARTED)', 'dafcad: a new context', c1)
         call ctx%dafcls(h)
      end block
      call remove(daf2)
      call ctx%dafopr(daf1, h)
      call ctx%dafbna(h, sum, 'X')
      call check_error('SPICE(DAFINVALIDACCESS)', 'dafbna: a file open for reading')
      call ctx%dafcad(h)
      call check_error('SPICE(DAFINVALIDACCESS)', 'dafcad: a file open for reading')
      rec = 0.0_wp
      call ctx%dafwdr(h, 4_ip, rec)
      call check_error('SPICE(DAFILLEGWRITE)', 'dafwdr: a file open for reading')
      call ctx%dafwda(h, 1_ip, 1_ip, rec)
      call check_error('SPICE(DAFILLEGWRITE)', 'dafwda: a file open for reading')
      call ctx%dafcls(h)
      call ctx%dafcad(h)
      call check_error('SPICE(DAFNOSUCHHANDLE)', 'dafcad: a closed file')
   end subroutine test_write_errors

   !> Addresses and records: DAFGDA, DAFRDA, DAFWDA with bad addresses;
   !> reads past the end of the file (zeros, or not found); DAFRWA, DAFARW;
   !> DAFHSF and DAFSIH for a closed file, a bad access name.
   subroutine test_address_errors()
      integer(ip) :: h, addr, recno, wordno, nd2, ni2
      real(wp) :: data(300), data2(300)
      logical :: found
      call make_daf(daf1, 3_ip, 0_ip)
      call ctx%dafopw(daf1, h)
      call ctx%dafgda(h, 0_ip, 1_ip, data)
      call check_error('SPICE(DAFNEGADDR)', 'dafgda: address 0')
      call ctx%dafgda(h, 5_ip, 4_ip, data)
      call check_error('SPICE(DAFBEGGTEND)', 'dafgda: BEGIN > END')
      call ctx%dafrda(h, 0_ip, 1_ip, data)
      call check_error('SPICE(DAFNEGADDR)', 'dafrda: address 0')
      call ctx%dafrda(h, 5_ip, 4_ip, data)
      call check_error('SPICE(DAFBEGGTEND)', 'dafrda: BEGIN > END')
      call ctx%dafwda(h, 0_ip, 1_ip, data)
      call check_error('SPICE(DAFNEGADDR)', 'dafwda: address 0')
      call ctx%dafwda(h, 5_ip, 4_ip, data)
      call check_error('SPICE(DAFBEGGTEND)', 'dafwda: BEGIN > END')
      ! past the end of the file: zeros
      data = 1.0_wp
      call ctx%dafgda(h, 128_ip*100 + 1, 128_ip*102, data)
      call check(all(data(:256) == 0.0_wp) .and. .not. ctx%failed(), 'dafgda: zeros past the end of the file')
      data = 1.0_wp
      call ctx%dafrda(h, 128_ip*100 + 1, 128_ip*102, data)
      call check(all(data(:256) == 0.0_wp) .and. .not. ctx%failed(), 'dafrda: zeros past the end of the file')
      call ctx%dafgdr(h, 100_ip, 1_ip, 128_ip, data, found)
      call check(.not. found .and. .not. ctx%failed(), 'dafgdr: no record past the end of the file')
      call ctx%dafgsr(h, 100_ip, 1_ip, 128_ip, data, found)
      call check(.not. found .and. .not. ctx%failed(), 'dafgsr: no record past the end of the file')
      ! a range of four records (two whole ones in the middle)
      call ctx%dafgda(h, 100_ip, 100_ip + 299_ip, data)
      call ctx%dafrda(h, 100_ip, 100_ip + 299_ip, data2)
      call check(all(data == data2) .and. .not. ctx%failed(), 'dafrda, dafgda: four records')
      call ctx%dafcls(h)
      call ctx%dafrwa(0_ip, 1_ip, addr)
      call check_error('SPICE(DAFNOSUCHADDR)', 'dafrwa: record 0')
      call ctx%dafrwa(3_ip, 5_ip, addr)
      call check(addr == 2*128 + 5, 'dafrwa: record 3, word 5')
      call ctx%dafarw(0_ip, recno, wordno)
      call check_error('SPICE(DAFNOSUCHADDR)', 'dafarw: address 0')
      call ctx%dafhsf(h, nd2, ni2)
      call check_error('SPICE(DAFNOSUCHHANDLE)', 'dafhsf: a closed file')
      call ctx%dafopr(daf1, h)
      call ctx%dafsih(h, 'APPEND')
      call check_error('SPICE(INVALIDOPTION)', 'dafsih: a bad access name')
      call ctx%dafcls(h)
      call ctx%dafsih(h, 'READ')
      call check_error('SPICE(DAFNOSUCHHANDLE)', 'dafsih: a closed file')
   end subroutine test_address_errors

end program test_daf_more
