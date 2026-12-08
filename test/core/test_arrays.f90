!> Array utilities: the searches, extrema, sums, logical tests, order
!> vectors and swaps of [[pepper_arrays]], and the context routines of
!> [[pepper_array_ops]]: cycling, insertion and removal of elements
!> ([[inslai]], [[remlai]], ...), packing ([[packai]], ...) and the doubly
!> linked list pools (LNK*), with their error cases.
program test_arrays

   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context
   use pepper_arrays, only: alltru, bschoc, bsrchd, fillc, isordv, isrchc, isrchd, lstcld, lstcli, &
      lstltc, lstltd, lstlti, maxac, maxad, maxai, minac, minad, minai, notru, orderc, prodad, reordc, &
      reordd, reordi, reordl, sameai, somfls, somtru, sumad, sumai, swapc, touchc, touchl

   implicit none

   integer(ip), parameter :: lbpool = -5  ! lower bound of a linked list pool
   integer(ip), parameter :: psize = 10  ! number of nodes of the pool of this test

   type(pepper_instance), target :: spice
   type(pepper_context) :: ctx
   integer :: failures = 0

   ctx = spice%new_context()

   call test_searches()
   call test_extrema_sums()
   call test_logicals()
   call test_order_vectors()
   call test_swapc()
   call test_cycle()
   call test_insert_remove()
   call test_pack()
   call test_linked_lists()
   call test_linked_list_errors()

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_arrays: all checks passed'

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

   !> Searches: [[bschoc]], [[bsrchd]], [[isrchc]], [[isrchd]], [[lstltc]],
   !> [[lstltd]], [[lstlti]], [[lstcld]], [[lstcli]].
   subroutine test_searches()
      character(6), parameter :: fruit(3) = [character(6) :: 'pear', 'apple', 'fig']
      integer(ip), parameter :: forder(3) = [2, 3, 1]  ! order vector of FRUIT
      character(6), parameter :: words(5) = [character(6) :: 'apple', 'bear', 'cake', 'dragon', 'egg']
      real(wp), parameter :: d(5) = [1.0_wp, 3.0_wp, 5.0_wp, 7.0_wp, 9.0_wp]
      real(wp), parameter :: ddup(4) = [2.0_wp, 2.0_wp, 2.0_wp, 5.0_wp]
      integer(ip), parameter :: i5(5) = [1, 3, 5, 7, 9]
      integer(ip), parameter :: idup(4) = [2, 2, 2, 5]
      call check(bschoc('fig', 3_ip, fruit, forder) == 3 .and. bschoc('pear', 3_ip, fruit, forder) == 1 &
                 .and. bschoc('apple', 3_ip, fruit, forder) == 2, 'bschoc, found')
      call check(bschoc('kiwi', 3_ip, fruit, forder) == 0 .and. bschoc('zzz', 3_ip, fruit, forder) == 0 &
                 .and. bschoc('a', 3_ip, fruit, forder) == 0, 'bschoc, not found')
      call check(bsrchd(7.0_wp, 5_ip, d) == 4 .and. bsrchd(4.0_wp, 5_ip, d) == 0, 'bsrchd')
      call check(isrchc('fig', 3_ip, fruit) == 3 .and. isrchc('kiwi', 3_ip, fruit) == 0, 'isrchc')
      call check(isrchd(5.0_wp, 5_ip, d) == 3 .and. isrchd(2.0_wp, 5_ip, d) == 0, 'isrchd')
      call check(lstltc('cat', 5_ip, words) == 3, 'lstltc, middle')
      call check(lstltc('bear', 5_ip, words) == 1, 'lstltc, equal element')
      call check(lstltc('aaa', 5_ip, words) == 0 .and. lstltc('apple', 5_ip, words) == 0, 'lstltc, first')
      call check(lstltc('zebra', 5_ip, words) == 5, 'lstltc, past the end')
      call check(lstltc('cat', 0_ip, words) == 0, 'lstltc, empty array')
      call check(lstltc('dog', 4_ip, words) == 3, 'lstltc, even count')
      call check(lstltd(4.0_wp, 0_ip, d) == 0 .and. lstltd(4.0_wp, 5_ip, d) == 2, 'lstltd')
      call check(lstlti(4_ip, 0_ip, i5) == 0 .and. lstlti(1_ip, 5_ip, i5) == 0 &
                 .and. lstlti(6_ip, 5_ip, i5) == 3, 'lstlti')
      call check(lstcld(4.0_wp, 0_ip, d) == 0, 'lstcld, empty array')
      call check(lstcld(3.9_wp, 5_ip, d) == 2 .and. lstcld(4.1_wp, 5_ip, d) == 3, 'lstcld, middle')
      call check(lstcld(1.0_wp, 4_ip, ddup) == 3, 'lstcld, first of equal elements')
      call check(lstcld(10.0_wp, 5_ip, d) == 5, 'lstcld, past the end')
      call check(lstcli(4_ip, 0_ip, i5) == 0, 'lstcli, empty array')
      call check(lstcli(4_ip, 5_ip, [1_ip, 3_ip, 3_ip, 3_ip, 9_ip]) == 4, 'lstcli, last of equal elements')
      call check(lstcli(6_ip, 5_ip, i5) == 4 .and. lstcli(4_ip, 5_ip, [1_ip, 3_ip, 6_ip, 7_ip, 9_ip]) == 2, &
                 'lstcli, middle')
      call check(lstcli(1_ip, 4_ip, idup) == 3, 'lstcli, first of equal elements')
      call check(lstcli(10_ip, 5_ip, i5) == 5, 'lstcli, past the end')
   end subroutine test_searches

   !> [[maxac]], [[minac]], [[maxad]], [[minad]], [[maxai]], [[minai]],
   !> [[sumad]], [[sumai]], [[prodad]], [[sameai]], [[fillc]], [[touchc]].
   subroutine test_extrema_sums()
      character(4), parameter :: c(4) = [character(4) :: 'b', 'd', 'a', 'c']
      real(wp), parameter :: d(4) = [2.0_wp, -1.0_wp, 8.0_wp, 0.5_wp]
      integer(ip), parameter :: i4(4) = [4, -2, 9, 1]
      character(4) :: cval, filled(3)
      real(wp) :: dval
      integer(ip) :: ival, loc
      call maxac(c, 4_ip, cval, loc)
      call check(cval == 'd' .and. loc == 2, 'maxac')
      call maxac(c, 0_ip, cval, loc)
      call check(loc == 0, 'maxac, empty array')
      call minac(c, 4_ip, cval, loc)
      call check(cval == 'a' .and. loc == 3, 'minac')
      call minac(c, 0_ip, cval, loc)
      call check(loc == 0, 'minac, empty array')
      call maxad(d, 4_ip, dval, loc)
      call check(dval == 8.0_wp .and. loc == 3, 'maxad')
      call maxad(d, 0_ip, dval, loc)
      call check(loc == 0, 'maxad, empty array')
      call minad(d, 4_ip, dval, loc)
      call check(dval == -1.0_wp .and. loc == 2, 'minad')
      call minad(d, 0_ip, dval, loc)
      call check(loc == 0, 'minad, empty array')
      call maxai(i4, 4_ip, ival, loc)
      call check(ival == 9 .and. loc == 3, 'maxai')
      call maxai(i4, 0_ip, ival, loc)
      call check(loc == 0, 'maxai, empty array')
      call minai(i4, 4_ip, ival, loc)
      call check(ival == -2 .and. loc == 2, 'minai')
      call minai(i4, 0_ip, ival, loc)
      call check(loc == 0, 'minai, empty array')
      call check(sumad(d, 4_ip) == 9.5_wp .and. sumad(d, 0_ip) == 0.0_wp, 'sumad')
      call check(sumai(i4, 4_ip) == 12 .and. sumai(i4, 0_ip) == 0, 'sumai')
      call check(prodad(d, 4_ip) == -8.0_wp .and. prodad(d, 0_ip) == 1.0_wp, 'prodad')
      call check(sameai(i4, [4_ip, -2_ip, 9_ip, 0_ip], 3_ip) .and. .not. sameai(i4, [4_ip, -2_ip, 9_ip, 0_ip], 4_ip), &
                 'sameai')
      call fillc('xy', 3_ip, filled)
      call check(all(filled == 'xy'), 'fillc')
      call check(touchc('abc') == 'a', 'touchc')
   end subroutine test_extrema_sums

   !> [[alltru]], [[notru]], [[somtru]], [[somfls]], [[touchl]].
   subroutine test_logicals()
      logical, parameter :: mixed(3) = [.true., .false., .true.]
      logical, parameter :: yes(3) = .true.
      logical, parameter :: no(3) = .false.
      call check(alltru(yes, 3_ip) .and. .not. alltru(mixed, 3_ip) .and. alltru(no, 0_ip), 'alltru')
      call check(notru(no, 3_ip) .and. .not. notru(mixed, 3_ip) .and. notru(yes, 0_ip), 'notru')
      call check(somtru(mixed, 3_ip) .and. .not. somtru(no, 3_ip) .and. .not. somtru(yes, 0_ip), 'somtru')
      call check(somfls(mixed, 3_ip) .and. .not. somfls(yes, 3_ip) .and. .not. somfls(no, 0_ip), 'somfls')
      call check(touchl(.true.) .and. .not. touchl(.false.), 'touchl')
   end subroutine test_logicals

   !> [[isordv]], [[orderc]] and the reordering routines.
   subroutine test_order_vectors()
      character(6) :: c(3)
      integer(ip) :: iorder(3), v(4), ia(3)
      real(wp) :: da(1)
      logical :: la(3)
      v(1:3) = [3, 1, 2]
      call check(isordv(v, 3_ip), 'isordv, permutation')
      call check(all(v(1:3) == [3, 1, 2]), 'isordv restores its argument')
      v(1:3) = [3, 1, 4]
      call check(.not. isordv(v, 3_ip), 'isordv, element out of range')
      v(1:3) = [1, 1, 3]
      call check(.not. isordv(v, 3_ip), 'isordv, repeated element')
      v(1) = 1
      call check(isordv(v, 1_ip), 'isordv, one element')
      v(1) = 2
      call check(.not. isordv(v, 1_ip), 'isordv, one element out of range')
      call check(.not. isordv(v, 0_ip), 'isordv, no elements')
      c = [character(6) :: 'pear', 'apple', 'fig']
      call orderc(c, 3_ip, iorder)
      call check(all(iorder == [2, 3, 1]), 'orderc')
      call reordc(iorder, 3_ip, c)
      call check(c(1) == 'apple' .and. c(2) == 'fig' .and. c(3) == 'pear' .and. all(iorder == [2, 3, 1]), &
                 'reordc')
      iorder = [3, 1, 2]
      ia = [10, 20, 30]
      call reordi(iorder, 3_ip, ia)
      call check(all(ia == [30, 10, 20]), 'reordi')
      la = [.true., .false., .false.]
      call reordl(iorder, 3_ip, la)
      call check(.not. la(1) .and. la(2) .and. .not. la(3), 'reordl')
      ! one element: nothing to do
      iorder(1) = 1
      call reordc(iorder, 1_ip, c)
      call reordi(iorder, 1_ip, ia)
      call reordl(iorder, 1_ip, la)
      da(1) = 4.0_wp
      call reordd(iorder, 1_ip, da)
      call check(c(1) == 'apple' .and. ia(1) == 30 .and. da(1) == 4.0_wp, 'reorder one element')
   end subroutine test_order_vectors

   !> [[swapc]] of strings of different lengths.
   subroutine test_swapc()
      character(5) :: long
      character(3) :: short
      long = 'hello'
      short = 'abc'
      call swapc(long, short)
      call check(long == 'abc' .and. short == 'hel', 'swapc, longer first')
      long = 'hello'
      short = 'abc'
      call swapc(short, long)
      call check(long == 'abc' .and. short == 'hel', 'swapc, shorter first')
   end subroutine test_swapc

   !> [[cyclac]], [[cyclad]], [[cyclai]], [[cyadip]], [[cyaiip]]: the examples, and a bad direction.
   subroutine test_cycle()
      character(6), parameter :: a(4) = [character(6) :: 'apple', 'bear', 'cake', 'dragon']
      character(6) :: out(4)
      real(wp) :: dout(3)
      integer(ip) :: iout(3)
      call ctx%cyclac(a, 4_ip, 'F', 1_ip, out)
      call check(out(1) == 'dragon' .and. out(2) == 'apple' .and. out(4) == 'cake', 'cyclac forward')
      call ctx%cyclac(a, 4_ip, 'b', 1_ip, out)
      call check(out(1) == 'bear' .and. out(4) == 'apple', 'cyclac backward')
      call ctx%cyclad([1.0_wp, 2.0_wp, 3.0_wp], 3_ip, 'F', 2_ip, dout)
      call check(all(dout == [2.0_wp, 3.0_wp, 1.0_wp]), 'cyclad')
      call ctx%cyclai([1_ip, 2_ip, 3_ip], 3_ip, 'B', 4_ip, iout)
      call check(all(iout == [2, 3, 1]), 'cyclai')
      call expect_ok('cycla*')
      ! SPICELIB's CYCLAD, CYCLAI, CYADIP and CYAIIP tested DIR == 'F' twice
      ! instead of 'F' and 'f', so they rejected a lower-case 'f'; PEPPER
      ! accepts it (as CYCLAC does).
      call ctx%cyclad([1.0_wp, 2.0_wp, 3.0_wp], 3_ip, 'f', 1_ip, dout)
      call check(all(dout == [3.0_wp, 1.0_wp, 2.0_wp]), 'cyclad, lower-case f')
      call ctx%cyclai([1_ip, 2_ip, 3_ip], 3_ip, 'f', 1_ip, iout)
      call check(all(iout == [3, 1, 2]), 'cyclai, lower-case f')
      dout = [1.0_wp, 2.0_wp, 3.0_wp]
      call ctx%cyadip(3_ip, 'f', 1_ip, dout)
      call check(all(dout == [3.0_wp, 1.0_wp, 2.0_wp]), 'cyadip, lower-case f')
      iout = [1_ip, 2_ip, 3_ip]
      call ctx%cyaiip(3_ip, 'f', 1_ip, iout)
      call check(all(iout == [3, 1, 2]), 'cyaiip, lower-case f')
      call expect_ok('cycl*, lower-case f')
      call ctx%cyclac(a, 4_ip, 'f', 1_ip, out)
      call check(out(1) == 'dragon', 'cyclac, lower-case f')
      call ctx%cyclac(a, 4_ip, 'X', 1_ip, out)
      call expect_error('SPICE(INVALIDDIRECTION)', 'cyclac, bad direction')
      call ctx%cyclad([1.0_wp, 2.0_wp, 3.0_wp], 3_ip, 'L', 1_ip, dout)
      call expect_error('SPICE(INVALIDDIRECTION)', 'cyclad, bad direction')
      call ctx%cyclai([1_ip, 2_ip, 3_ip], 3_ip, 'R', 1_ip, iout)
      call expect_error('SPICE(INVALIDDIRECTION)', 'cyclai, bad direction')
   end subroutine test_cycle

   !> [[inslac]], [[inslad]], [[inslai]], [[remlac]], [[remlad]],
   !> [[remlai]], with locations out of range and too many elements.
   subroutine test_insert_remove()
      character(4) :: c(6)
      real(wp) :: d(6)
      integer(ip) :: i(6), na
      c(1:3) = [character(4) :: 'a', 'b', 'c']
      na = 3
      call ctx%inslac([character(4) :: 'x', 'y'], 2_ip, 2_ip, c, na)
      call check(na == 5 .and. c(1) == 'a' .and. c(2) == 'x' .and. c(3) == 'y' .and. c(4) == 'b', 'inslac')
      call ctx%remlac(2_ip, 1_ip, c, na)
      call check(na == 3 .and. c(1) == 'y' .and. c(3) == 'c', 'remlac')
      call ctx%inslac([character(4) :: 'z'], 1_ip, 5_ip, c, na)
      call expect_error('SPICE(INVALIDINDEX)', 'inslac, location past the end')
      call ctx%remlac(1_ip, 0_ip, c, na)
      call expect_error('SPICE(INVALIDINDEX)', 'remlac, location 0')
      call ctx%remlac(3_ip, 2_ip, c, na)
      call expect_error('SPICE(NONEXISTELEMENTS)', 'remlac, too many elements')
      d(1:3) = [1.0_wp, 2.0_wp, 3.0_wp]
      na = 3
      call ctx%inslad([9.0_wp], 1_ip, 4_ip, d, na)
      call check(na == 4 .and. d(4) == 9.0_wp, 'inslad at the end')
      call ctx%remlad(2_ip, 3_ip, d, na)
      call check(na == 2 .and. all(d(1:2) == [1.0_wp, 2.0_wp]), 'remlad')
      call ctx%inslad([9.0_wp], 1_ip, 0_ip, d, na)
      call expect_error('SPICE(INVALIDINDEX)', 'inslad, location 0')
      call ctx%remlad(1_ip, 3_ip, d, na)
      call expect_error('SPICE(INVALIDINDEX)', 'remlad, location past the end')
      call ctx%remlad(2_ip, 2_ip, d, na)
      call expect_error('SPICE(NONEXISTELEMENTS)', 'remlad, too many elements')
      i(1:2) = [5, 6]
      na = 2
      call ctx%inslai([1_ip, 2_ip], 2_ip, 1_ip, i, na)
      call check(na == 4 .and. all(i(1:4) == [1, 2, 5, 6]), 'inslai')
      call ctx%remlai(1_ip, 4_ip, i, na)
      call check(na == 3 .and. all(i(1:3) == [1, 2, 5]), 'remlai')
      call ctx%inslai([1_ip], 1_ip, -1_ip, i, na)
      call expect_error('SPICE(INVALIDINDEX)', 'inslai, negative location')
      call ctx%remlai(1_ip, 4_ip, i, na)
      call expect_error('SPICE(INVALIDINDEX)', 'remlai, location past the end')
      call ctx%remlai(4_ip, 1_ip, i, na)
      call expect_error('SPICE(NONEXISTELEMENTS)', 'remlai, too many elements')
   end subroutine test_insert_remove

   !> [[packac]], [[packad]], [[packai]]: the example, a limit on the
   !> output, and an invalid index.
   subroutine test_pack()
      character(10), parameter :: names(9) = [character(10) :: 'MIMAS', 'ENCELADUS', 'TETHYS', 'DIONE', &
                                              'RHEA', 'TITAN', 'HYPERION', 'IAPETUS', 'PHOEBE']
      integer(ip), parameter :: sel(4) = [2, 4, 6, 7]
      character(10) :: out(9)
      real(wp) :: dout(9), dout2(9)
      integer(ip) :: iout(9), iout2(9), nout, k
      call ctx%packac(names, sel, 4_ip, 9_ip, nout, out)
      call check(nout == 4 .and. out(1) == 'ENCELADUS' .and. out(2) == 'DIONE' .and. out(3) == 'TITAN' &
                 .and. out(4) == 'HYPERION', 'packac')
      call ctx%packad([(real(k, wp), k = 1, 9)], sel, 4_ip, 2_ip, nout, dout)
      call check(nout == 2 .and. all(dout(1:2) == [2.0_wp, 4.0_wp]), 'packad, limited output')
      call ctx%packai([(k * 10, k = 1, 9)], sel, 4_ip, 9_ip, nout, iout)
      call check(nout == 4 .and. all(iout(1:4) == [20, 40, 60, 70]), 'packai')
      call expect_ok('packa*')
      call ctx%packac(names, [1_ip, 0_ip], 2_ip, 9_ip, nout, out)
      call expect_error('SPICE(INVALIDINDEX)', 'packac, index 0')
      call ctx%packad(dout, [-1_ip], 1_ip, 9_ip, nout, dout2)
      call expect_error('SPICE(INVALIDINDEX)', 'packad, negative index')
      call ctx%packai(iout, [3_ip, 0_ip], 2_ip, 9_ip, nout, iout2)
      call expect_error('SPICE(INVALIDINDEX)', 'packai, index 0')
   end subroutine test_pack

   !> The nodes of the list that contains NODE, from its head, as a string
   !> such as '1 2 3'.
   function list_of(pool, node) result(s)
      integer(ip), intent(in) :: pool(2, lbpool:psize)  !! the pool
      integer(ip), intent(in) :: node  !! a node of the list
      character(60) :: s
      integer(ip) :: n
      character(8) :: word
      s = ' '
      n = ctx%lnkhl(node, pool)
      do while (n > 0)
         write (word, '(i0)') n
         s = trim(s) // ' ' // word
         n = ctx%lnknxt(n, pool)
      end do
      s = adjustl(s)
   end function list_of

   !> Build lists in a pool and rearrange them: [[lnkini]], [[lnkan]],
   !> [[lnkila]], [[lnkilb]], [[lnkhl]], [[lnktl]], [[lnknxt]],
   !> [[lnkprv]], [[lnkxsl]], [[lnkfsl]], [[lnknfn]], [[lnksiz]].
   subroutine test_linked_lists()
      integer(ip) :: pool(2, lbpool:psize), node, tail, i
      call ctx%lnkini(psize, pool)
      call check(ctx%lnksiz(pool) == psize .and. ctx%lnknfn(pool) == psize, 'lnkini')
      ! the list 1 2 3 4 5 (example 2 of lnkila)
      tail = 0
      do i = 1, 5
         call ctx%lnkan(pool, node)
         call ctx%lnkila(tail, node, pool)
         tail = node
      end do
      call check(list_of(pool, 3_ip) == '1 2 3 4 5', 'lnkila builds a list: ' // list_of(pool, 3_ip))
      call check(ctx%lnknfn(pool) == psize - 5, 'lnknfn')
      call check(ctx%lnkhl(3_ip, pool) == 1 .and. ctx%lnktl(3_ip, pool) == 5, 'lnkhl, lnktl')
      call check(ctx%lnkhl(0_ip, pool) == 0 .and. ctx%lnktl(-1_ip, pool) == 0, 'lnkhl, lnktl of the nil node')
      call check(ctx%lnknxt(2_ip, pool) == 3 .and. ctx%lnkprv(2_ip, pool) == 1, 'lnknxt, lnkprv')
      call check(ctx%lnknxt(5_ip, pool) <= 0 .and. ctx%lnkprv(1_ip, pool) <= 0, 'lnknxt, lnkprv at the ends')
      ! the list 7 6, built with lnkilb
      call ctx%lnkan(pool, node)
      call ctx%lnkan(pool, node)
      call ctx%lnkilb(7_ip, 6_ip, pool)
      call check(list_of(pool, 6_ip) == '7 6', 'lnkilb: ' // list_of(pool, 6_ip))
      ! insert 7 6 after 2, given by its tail node
      call ctx%lnkila(2_ip, 6_ip, pool)
      call check(list_of(pool, 1_ip) == '1 2 7 6 3 4 5', 'lnkila in the middle: ' // list_of(pool, 1_ip))
      ! extract 7 6 again
      call ctx%lnkxsl(7_ip, 6_ip, pool)
      call check(list_of(pool, 1_ip) == '1 2 3 4 5' .and. list_of(pool, 6_ip) == '7 6', &
                 'lnkxsl in the middle: ' // list_of(pool, 1_ip))
      ! insert 7 6 before 4, given by its tail node
      call ctx%lnkilb(6_ip, 4_ip, pool)
      call check(list_of(pool, 1_ip) == '1 2 3 7 6 4 5', 'lnkilb in the middle: ' // list_of(pool, 1_ip))
      ! extract the tail 4 5 and the head 1 2
      call ctx%lnkxsl(4_ip, 5_ip, pool)
      call check(list_of(pool, 1_ip) == '1 2 3 7 6' .and. list_of(pool, 5_ip) == '4 5', &
                 'lnkxsl of the tail: ' // list_of(pool, 1_ip))
      call ctx%lnkxsl(1_ip, 2_ip, pool)
      call check(list_of(pool, 3_ip) == '3 7 6' .and. list_of(pool, 2_ip) == '1 2', &
                 'lnkxsl of the head: ' // list_of(pool, 3_ip))
      ! free 7 6 (part of 3 7 6) and the whole list 4 5
      call ctx%lnkfsl(7_ip, 6_ip, pool)
      call check(list_of(pool, 3_ip) == '3', 'lnkfsl of a sublist: ' // list_of(pool, 3_ip))
      call ctx%lnkfsl(4_ip, 5_ip, pool)
      call check(ctx%lnknfn(pool) == psize - 3, 'lnkfsl frees the nodes')
      call expect_ok('linked lists')
   end subroutine test_linked_lists

   !> The errors of the linked list routines: invalid and free nodes, and
   !> sublists whose tail does not follow the head.
   subroutine test_linked_list_errors()
      integer(ip) :: pool(2, lbpool:psize), node, i, n
      call ctx%lnkini(0_ip, pool)
      call expect_error('SPICE(INVALIDCOUNT)', 'lnkini, no nodes')
      call ctx%lnkini(psize, pool)
      do i = 1, 3
         call ctx%lnkan(pool, node)
         if (i > 1) call ctx%lnkila(i - 1, node, pool)
      end do
      ! node 9 is free, node 11 out of range
      n = ctx%lnkhl(11_ip, pool)
      call expect_error('SPICE(INVALIDNODE)', 'lnkhl, node out of range')
      n = ctx%lnkhl(9_ip, pool)
      call expect_error('SPICE(UNALLOCATEDNODE)', 'lnkhl, free node')
      n = ctx%lnktl(11_ip, pool)
      call expect_error('SPICE(INVALIDNODE)', 'lnktl, node out of range')
      n = ctx%lnktl(9_ip, pool)
      call expect_error('SPICE(UNALLOCATEDNODE)', 'lnktl, free node')
      n = ctx%lnknxt(0_ip, pool)
      call expect_error('SPICE(INVALIDNODE)', 'lnknxt, node 0')
      n = ctx%lnknxt(9_ip, pool)
      call expect_error('SPICE(UNALLOCATEDNODE)', 'lnknxt, free node')
      n = ctx%lnkprv(11_ip, pool)
      call expect_error('SPICE(INVALIDNODE)', 'lnkprv, node out of range')
      n = ctx%lnkprv(9_ip, pool)
      call expect_error('SPICE(UNALLOCATEDNODE)', 'lnkprv, free node')
      call ctx%lnkila(11_ip, 1_ip, pool)
      call expect_error('SPICE(INVALIDNODE)', 'lnkila, node out of range')
      call ctx%lnkila(1_ip, 9_ip, pool)
      call expect_error('SPICE(UNALLOCATEDNODE)', 'lnkila, free node')
      call ctx%lnkilb(1_ip, 0_ip, pool)
      call expect_ok('lnkilb before the nil node does nothing')
      call ctx%lnkilb(1_ip, 11_ip, pool)
      call expect_error('SPICE(INVALIDNODE)', 'lnkilb, node out of range')
      call ctx%lnkilb(9_ip, 1_ip, pool)
      call expect_error('SPICE(UNALLOCATEDNODE)', 'lnkilb, free node')
      call ctx%lnkxsl(0_ip, 1_ip, pool)
      call expect_error('SPICE(INVALIDNODE)', 'lnkxsl, node 0')
      call ctx%lnkxsl(1_ip, 9_ip, pool)
      call expect_error('SPICE(UNALLOCATEDNODE)', 'lnkxsl, free node')
      call ctx%lnkxsl(3_ip, 1_ip, pool)
      call expect_error('SPICE(INVALIDSUBLIST)', 'lnkxsl, tail before head')
      call ctx%lnkfsl(1_ip, 11_ip, pool)
      call expect_error('SPICE(INVALIDNODE)', 'lnkfsl, node out of range')
      call ctx%lnkfsl(9_ip, 1_ip, pool)
      call expect_error('SPICE(UNALLOCATEDNODE)', 'lnkfsl, free node')
      call ctx%lnkfsl(2_ip, 1_ip, pool)
      call expect_error('SPICE(INVALIDSUBLIST)', 'lnkfsl, tail before head')
      call check(list_of(pool, 1_ip) == '1 2 3', 'the list is unchanged by the errors: ' // list_of(pool, 1_ip))
   end subroutine test_linked_list_errors

end program test_arrays
