!> Cells, sets and windows of [[pepper_cells]]: the set relations
!> ([[seti]], [[setd]], [[setc]]) and set operations ([[unioni]],
!> [[interi]], [[diffi]], [[sdiffi]] and their D and C forms) against a
!> reference computed here for every pair of a few sample sets, with
!> output cells large enough and too small; the cell utilities (sizes,
!> cardinalities, validation, appending, copying, insertion, removal,
!> membership) with their error cases; and the window routines (WN*).
program test_cells

   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context, zzwninsd

   implicit none

   integer(ip), parameter :: lbcell = -5  ! lower bound of a cell
   integer(ip), parameter :: maxcell = 20  ! upper bound of the cells of this test
   integer, parameter :: cl = 6  ! length of the elements of the character cells
   integer, parameter :: nsets = 8  ! number of sample sets
   integer, parameter :: maxel = 4  ! maximum number of elements of a sample set
   ! The sample sets: {}, {1}, {1,2}, {2,3}, {1,2,3}, {4,5}, {1,3,5}, {2,3,4,6}.
   integer(ip), parameter :: setlen(nsets) = [0, 1, 2, 2, 3, 2, 3, 4]
   integer(ip), parameter :: setval(maxel, nsets) = reshape([ &
      0, 0, 0, 0,  1, 0, 0, 0,  1, 2, 0, 0,  2, 3, 0, 0, &
      1, 2, 3, 0,  4, 5, 0, 0,  1, 3, 5, 0,  2, 3, 4, 6], [maxel, nsets])
   character(2), parameter :: relops(8) = ['= ', '<>', '<=', '< ', '>=', '> ', '& ', '~ ']
   character(1), parameter :: setops(4) = ['U', 'I', 'D', 'S']  ! union, intersection, difference, symmetric

   type(pepper_instance), target :: spice
   type(pepper_context) :: ctx
   integer :: failures = 0

   ctx = spice%new_context()

   call test_encoding()
   call test_excess()
   call test_relations()
   call test_operations()
   call test_short_elements()
   call test_control_area()
   call test_validate()
   call test_append_copy()
   call test_insert_remove()
   call test_failed_state()
   call test_windows()
   call test_window_errors()
   call test_window_relations()

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_cells: all checks passed'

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

   !> The element of a character set for the integer V.
   pure function cname(v) result(s)
      integer(ip), intent(in) :: v  !! the integer
      character(cl) :: s
      write (s, '(a, i0)') 'E', v
   end function cname

   !> Whether sample set K contains V.
   pure logical function has(k, v)
      integer, intent(in) :: k  !! index of the sample set
      integer(ip), intent(in) :: v  !! the value
      has = any(setval(1:setlen(k), k) == v)
   end function has

   !> The reference result of the set operation OP of sample sets KA and KB.
   subroutine ref_op(op, ka, kb, r, nr)
      character(1), intent(in) :: op  !! 'U', 'I', 'D' or 'S'
      integer, intent(in) :: ka  !! index of the first sample set
      integer, intent(in) :: kb  !! index of the second sample set
      integer(ip), intent(out) :: r(:)  !! the elements of the result, increasing
      integer(ip), intent(out) :: nr  !! the number of elements of the result
      integer(ip) :: v
      logical :: inc
      nr = 0
      r = 0
      do v = 1, 9
         select case (op)
         case ('U')
            inc = has(ka, v) .or. has(kb, v)
         case ('I')
            inc = has(ka, v) .and. has(kb, v)
         case ('D')
            inc = has(ka, v) .and. .not. has(kb, v)
         case default
            inc = has(ka, v) .neqv. has(kb, v)
         end select
         if (inc) then
            nr = nr + 1
            r(nr) = v
         end if
      end do
   end subroutine ref_op

   !> The reference value of the set relation OP between sample sets KA and KB.
   logical function ref_rel(op, ka, kb)
      character(*), intent(in) :: op  !! the relational operator of [[seti]]
      integer, intent(in) :: ka  !! index of the first sample set
      integer, intent(in) :: kb  !! index of the second sample set
      logical :: asubb, bsuba, common
      integer(ip) :: v
      asubb = .true.
      bsuba = .true.
      common = .false.
      do v = 1, 9
         if (has(ka, v) .and. .not. has(kb, v)) asubb = .false.
         if (has(kb, v) .and. .not. has(ka, v)) bsuba = .false.
         if (has(ka, v) .and. has(kb, v)) common = .true.
      end do
      select case (op)
      case ('=')
         ref_rel = asubb .and. bsuba
      case ('<>')
         ref_rel = .not. (asubb .and. bsuba)
      case ('<=')
         ref_rel = asubb
      case ('<')
         ref_rel = asubb .and. .not. bsuba
      case ('>=')
         ref_rel = bsuba
      case ('>')
         ref_rel = bsuba .and. .not. asubb
      case ('&')
         ref_rel = common
      case default
         ref_rel = .not. common
      end select
   end function ref_rel

   !> Load sample set K into an integer cell of size SIZE.
   subroutine load_i(k, size, cell)
      integer, intent(in) :: k  !! index of the sample set
      integer(ip), intent(in) :: size  !! size of the cell
      integer(ip), intent(inout) :: cell(lbcell:maxcell)  !! the cell
      cell = 0
      call ctx%ssizei(size, cell)
      cell(1:setlen(k)) = setval(1:setlen(k), k)
      call ctx%scardi(setlen(k), cell)
   end subroutine load_i

   !> Load sample set K into a double precision cell of size SIZE.
   subroutine load_d(k, size, cell)
      integer, intent(in) :: k  !! index of the sample set
      integer(ip), intent(in) :: size  !! size of the cell
      real(wp), intent(inout) :: cell(lbcell:maxcell)  !! the cell
      cell = 0.0_wp
      call ctx%ssized(size, cell)
      cell(1:setlen(k)) = real(setval(1:setlen(k), k), wp)
      call ctx%scardd(setlen(k), cell)
   end subroutine load_d

   !> Load sample set K into a character cell of size SIZE.
   subroutine load_c(k, size, cell)
      integer, intent(in) :: k  !! index of the sample set
      integer(ip), intent(in) :: size  !! size of the cell
      character(cl), intent(inout) :: cell(lbcell:maxcell)  !! the cell
      integer :: i
      cell = ' '
      call ctx%ssizec(size, cell)
      do i = 1, setlen(k)
         cell(i) = cname(setval(i, k))
      end do
      call ctx%scardc(setlen(k), cell)
   end subroutine load_c

   !> [[chbase]], [[enchar]] and [[dechar]], and their errors.
   subroutine test_encoding()
      character(5) :: s5
      character(3) :: s3
      integer(ip) :: n
      call check(ctx%chbase() == 128, 'chbase')
      call ctx%enchar(123456789_ip, s5)
      call ctx%dechar(s5, n)
      call check(n == 123456789_ip, 'enchar/dechar round trip')
      call ctx%enchar(0_ip, s5)
      call ctx%dechar(s5, n)
      call check(n == 0 .and. s5 == repeat(achar(0), 5), 'enchar of 0')
      call ctx%enchar(1_ip, s3)
      call expect_error('SPICE(INSUFFLEN)', 'enchar into a short string')
      call ctx%enchar(-1_ip, s5)
      call expect_error('SPICE(OUTOFRANGE)', 'enchar of a negative number')
      call ctx%dechar('abc', n)
      call expect_error('SPICE(INSUFFLEN)', 'dechar of a short string')
   end subroutine test_encoding

   !> [[excess]]: the long error message for one and for several excess elements.
   subroutine test_excess()
      character(200) :: msg
      call ctx%excess(1_ip, 'set')
      call ctx%sigerr('SPICE(SETEXCESS)')
      call ctx%getmsg('LONG', msg)
      call check(msg == 'An excess of 1 element could not be accommodated in the output set.', &
                 'excess, one element: ' // trim(msg))
      call expect_error('SPICE(SETEXCESS)', 'excess, one element')
      call ctx%excess(3_ip, 'window')
      call ctx%sigerr('SPICE(WINDOWEXCESS)')
      call ctx%getmsg('LONG', msg)
      call check(msg == 'An excess of 3 elements could not be accommodated in the output window.', &
                 'excess, three elements: ' // trim(msg))
      call expect_error('SPICE(WINDOWEXCESS)', 'excess, three elements')
      ! No excess: no message is set.
      call ctx%excess(0_ip, 'set')
      call expect_ok('excess of 0')
   end subroutine test_excess

   !> [[seti]], [[setd]] and [[setc]] for every operator and pair of sample sets.
   subroutine test_relations()
      integer(ip) :: ai(lbcell:maxcell), bi(lbcell:maxcell)
      real(wp) :: ad(lbcell:maxcell), bd(lbcell:maxcell)
      character(cl) :: ac(lbcell:maxcell), bc(lbcell:maxcell)
      integer :: ka, kb, iop
      logical :: expected
      character(40) :: what
      do ka = 1, nsets
         call load_i(ka, 10_ip, ai)
         call load_d(ka, 10_ip, ad)
         call load_c(ka, 10_ip, ac)
         do kb = 1, nsets
            call load_i(kb, 10_ip, bi)
            call load_d(kb, 10_ip, bd)
            call load_c(kb, 10_ip, bc)
            do iop = 1, size(relops)
               expected = ref_rel(trim(relops(iop)), ka, kb)
               write (what, '(a, i0, 3a, i0)') 'set ', ka, ' ', trim(relops(iop)), ' set ', kb
               call check(ctx%seti(ai, trim(relops(iop)), bi) .eqv. expected, 'seti: ' // what)
               call check(ctx%setd(ad, trim(relops(iop)), bd) .eqv. expected, 'setd: ' // what)
               call check(ctx%setc(ac, trim(relops(iop)), bc) .eqv. expected, 'setc: ' // what)
            end do
         end do
      end do
      call expect_ok('set relations')
      call check(.not. ctx%seti(ai, '?', bi), 'seti, bad operator: false')
      call expect_error('SPICE(INVALIDOPERATION)', 'seti, bad operator')
      call check(.not. ctx%setd(ad, '=<', bd), 'setd, bad operator: false')
      call expect_error('SPICE(INVALIDOPERATION)', 'setd, bad operator')
      call check(.not. ctx%setc(ac, '!', bc), 'setc, bad operator: false')
      call expect_error('SPICE(INVALIDOPERATION)', 'setc, bad operator')
   end subroutine test_relations

   !> Union, intersection, difference and symmetric difference of every
   !> pair of sample sets, for the three types, into output cells of sizes
   !> 1, 2 and 10: a too small output cell keeps the first elements of the
   !> result and SPICE(SETEXCESS) is signaled.
   subroutine test_operations()
      integer(ip) :: ai(lbcell:maxcell), bi(lbcell:maxcell), ci(lbcell:maxcell)
      real(wp) :: ad(lbcell:maxcell), bd(lbcell:maxcell), cd(lbcell:maxcell)
      character(cl) :: ac(lbcell:maxcell), bc(lbcell:maxcell), cc(lbcell:maxcell)
      integer(ip), parameter :: csizes(3) = [1, 2, 10]
      integer(ip) :: r(9), nr, nkept, i
      integer :: ka, kb, iop, is
      logical :: ok
      character(60) :: what
      do ka = 1, nsets
         call load_i(ka, 10_ip, ai)
         call load_d(ka, 10_ip, ad)
         call load_c(ka, 10_ip, ac)
         do kb = 1, nsets
            call load_i(kb, 10_ip, bi)
            call load_d(kb, 10_ip, bd)
            call load_c(kb, 10_ip, bc)
            do iop = 1, size(setops)
               call ref_op(setops(iop), ka, kb, r, nr)
               do is = 1, size(csizes)
                  write (what, '(3a, i0, a, i0, a, i0)') 'operation ', setops(iop), ' of sets ', ka, &
                     ' and ', kb, ', output size ', csizes(is)
                  nkept = min(nr, csizes(is))
                  call load_i(1, csizes(is), ci)
                  call load_d(1, csizes(is), cd)
                  call load_c(1, csizes(is), cc)
                  select case (setops(iop))
                  case ('U')
                     call ctx%unioni(ai, bi, ci)
                  case ('I')
                     call ctx%interi(ai, bi, ci)
                  case ('D')
                     call ctx%diffi(ai, bi, ci)
                  case default
                     call ctx%sdiffi(ai, bi, ci)
                  end select
                  call result_status(nr, csizes(is), 'integer ' // what)
                  ok = ctx%cardi(ci) == nkept
                  if (ok) ok = all(ci(1:nkept) == r(1:nkept))
                  call check(ok, 'integer ' // what)
                  select case (setops(iop))
                  case ('U')
                     call ctx%uniond(ad, bd, cd)
                  case ('I')
                     call ctx%interd(ad, bd, cd)
                  case ('D')
                     call ctx%diffd(ad, bd, cd)
                  case default
                     call ctx%sdiffd(ad, bd, cd)
                  end select
                  call result_status(nr, csizes(is), 'double precision ' // what)
                  ok = ctx%cardd(cd) == nkept
                  if (ok) ok = all(cd(1:nkept) == real(r(1:nkept), wp))
                  call check(ok, 'double precision ' // what)
                  select case (setops(iop))
                  case ('U')
                     call ctx%unionc(ac, bc, cc)
                  case ('I')
                     call ctx%interc(ac, bc, cc)
                  case ('D')
                     call ctx%diffc(ac, bc, cc)
                  case default
                     call ctx%sdiffc(ac, bc, cc)
                  end select
                  call result_status(nr, csizes(is), 'character ' // what)
                  ok = ctx%cardc(cc) == nkept
                  if (ok) ok = all([(cc(i) == cname(r(i)), i = 1, nkept)])
                  call check(ok, 'character ' // what)
               end do
            end do
         end do
      end do
   end subroutine test_operations

   !> Check the error status after a set operation: SPICE(SETEXCESS) if the
   !> result has more elements than the output cell can hold.
   subroutine result_status(nr, csize, what)
      integer(ip), intent(in) :: nr  !! number of elements of the result
      integer(ip), intent(in) :: csize  !! size of the output cell
      character(*), intent(in) :: what  !! what was checked
      if (nr > csize) then
         call expect_error('SPICE(SETEXCESS)', what)
      else
         call expect_ok(what)
      end if
   end subroutine result_status

   !> The character set operations and [[copyc]] signal
   !> SPICE(ELEMENTSTOOSHORT) when the output elements are shorter than the
   !> input elements.
   subroutine test_short_elements()
      character(cl) :: a(lbcell:maxcell), b(lbcell:maxcell)
      character(cl - 1) :: c(lbcell:maxcell)
      character(10) :: long(lbcell:maxcell)
      character(cl) :: copy(lbcell:maxcell)
      call load_c(3, 10_ip, a)
      call load_c(4, 10_ip, b)
      c = ' '
      call ctx%ssizec(10_ip, c)
      call ctx%unionc(a, b, c)
      call expect_error('SPICE(ELEMENTSTOOSHORT)', 'unionc, short elements')
      call ctx%interc(a, b, c)
      call expect_error('SPICE(ELEMENTSTOOSHORT)', 'interc, short elements')
      call ctx%diffc(a, b, c)
      call expect_error('SPICE(ELEMENTSTOOSHORT)', 'diffc, short elements')
      call ctx%sdiffc(a, b, c)
      call expect_error('SPICE(ELEMENTSTOOSHORT)', 'sdiffc, short elements')
      ! copyc truncating elements
      long = ' '
      call ctx%ssizec(5_ip, long)
      long(1) = 'ABCDEFGHIJ'
      long(2) = 'XY'
      call ctx%scardc(2_ip, long)
      copy = ' '
      call ctx%ssizec(5_ip, copy)
      call ctx%copyc(long, copy)
      call expect_error('SPICE(ELEMENTSTOOSHORT)', 'copyc, truncated elements')
      call check(copy(1) == 'ABCDEF' .and. copy(2) == 'XY', 'copyc, truncated elements copied')
      ! a long string in the control area (elements -5 to -2 are copied too)
      long = ' '
      call ctx%ssizec(5_ip, long)
      long(1) = 'XY'
      call ctx%scardc(1_ip, long)
      long(-2) = 'ABCDEFGHIJ'
      call ctx%copyc(long, copy)
      call expect_error('SPICE(ELEMENTSTOOSHORT)', 'copyc, truncated control area')
   end subroutine test_short_elements

   !> Sizes and cardinalities: [[cardi]], [[sizei]] and the D and C forms
   !> on invalid control areas, [[scardi]] and [[ssizei]] with invalid values.
   subroutine test_control_area()
      integer(ip) :: ci(lbcell:maxcell)
      real(wp) :: cd(lbcell:maxcell)
      character(cl) :: cc(lbcell:maxcell)
      integer(ip) :: n
      ! negative size
      ci = 0
      ci(-1) = -1
      n = ctx%cardi(ci)
      call expect_error('SPICE(INVALIDSIZE)', 'cardi, negative size')
      n = ctx%sizei(ci)
      call expect_error('SPICE(INVALIDSIZE)', 'sizei, negative size')
      cd = 0.0_wp
      cd(-1) = -1.0_wp
      n = ctx%cardd(cd)
      call expect_error('SPICE(INVALIDSIZE)', 'cardd, negative size')
      n = ctx%sized(cd)
      call expect_error('SPICE(INVALIDSIZE)', 'sized, negative size')
      ! negative cardinality
      ci(-1) = 5
      ci(0) = -2
      n = ctx%cardi(ci)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'cardi, negative cardinality')
      n = ctx%sizei(ci)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'sizei, negative cardinality')
      cd(-1) = 5.0_wp
      cd(0) = -2.0_wp
      n = ctx%cardd(cd)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'cardd, negative cardinality')
      n = ctx%sized(cd)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'sized, negative cardinality')
      ! cardinality greater than the size
      ci(0) = 6
      n = ctx%cardi(ci)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'cardi, cardinality > size')
      n = ctx%sizei(ci)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'sizei, cardinality > size')
      cd(0) = 6.0_wp
      n = ctx%cardd(cd)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'cardd, cardinality > size')
      n = ctx%sized(cd)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'sized, cardinality > size')
      ! A character cell's size and cardinality are encoded by enchar,
      ! which cannot encode negative numbers.
      cc = ' '
      call ctx%ssizec(3_ip, cc)
      call ctx%enchar(4_ip, cc(0))
      n = ctx%cardc(cc)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'cardc, cardinality > size')
      n = ctx%sizec(cc)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'sizec, cardinality > size')
      ! valid cells
      call load_c(5, 7_ip, cc)
      call check(ctx%sizec(cc) == 7 .and. ctx%cardc(cc) == 3, 'sizec, cardc')
      call load_d(5, 7_ip, cd)
      call check(ctx%sized(cd) == 7 .and. ctx%cardd(cd) == 3, 'sized, cardd')
      call load_i(5, 7_ip, ci)
      call check(ctx%sizei(ci) == 7 .and. ctx%cardi(ci) == 3, 'sizei, cardi')
      call expect_ok('valid cells')
      ! invalid values for scard* and ssize*
      call ctx%scardi(-1_ip, ci)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'scardi, negative')
      call ctx%scardi(8_ip, ci)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'scardi, more than the size')
      call ctx%scardd(-1_ip, cd)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'scardd, negative')
      call ctx%scardc(8_ip, cc)
      call expect_error('SPICE(INVALIDCARDINALITY)', 'scardc, more than the size')
      call ctx%ssizei(-1_ip, ci)
      call expect_error('SPICE(INVALIDSIZE)', 'ssizei, negative')
      call ctx%ssized(-1_ip, cd)
      call expect_error('SPICE(INVALIDSIZE)', 'ssized, negative')
      call ctx%ssizec(-1_ip, cc)
      call expect_error('SPICE(INVALIDSIZE)', 'ssizec, negative')
   end subroutine test_control_area

   !> [[validi]], [[validd]], [[validc]]: sort and remove duplicates, and
   !> signal SPICE(INVALIDSIZE) if the size is less than the initial number.
   subroutine test_validate()
      integer(ip) :: ci(lbcell:maxcell)
      real(wp) :: cd(lbcell:maxcell)
      character(cl) :: cc(lbcell:maxcell)
      ci = 0
      ci(1:6) = [5, 1, 3, 1, 2, 5]
      call ctx%validi(10_ip, 6_ip, ci)
      call check(ctx%cardi(ci) == 4 .and. ctx%sizei(ci) == 10 .and. all(ci(1:4) == [1, 2, 3, 5]), 'validi')
      cd = 0.0_wp
      cd(1:6) = [5.0_wp, 1.0_wp, 3.0_wp, 1.0_wp, 2.0_wp, 5.0_wp]
      call ctx%validd(10_ip, 6_ip, cd)
      call check(ctx%cardd(cd) == 4 .and. all(cd(1:4) == [1.0_wp, 2.0_wp, 3.0_wp, 5.0_wp]), 'validd')
      cc = ' '
      cc(1:6) = [character(cl) :: 'pear', 'apple', 'fig', 'apple', 'date', 'pear']
      call ctx%validc(10_ip, 6_ip, cc)
      call check(ctx%cardc(cc) == 4 .and. cc(1) == 'apple' .and. cc(2) == 'date' .and. cc(3) == 'fig' &
                 .and. cc(4) == 'pear', 'validc')
      call expect_ok('valid*')
      call ctx%validi(3_ip, 6_ip, ci)
      call expect_error('SPICE(INVALIDSIZE)', 'validi, size < n')
      call ctx%validd(3_ip, 6_ip, cd)
      call expect_error('SPICE(INVALIDSIZE)', 'validd, size < n')
      call ctx%validc(3_ip, 6_ip, cc)
      call expect_error('SPICE(INVALIDSIZE)', 'validc, size < n')
   end subroutine test_validate

   !> [[appndi]], [[appndd]], [[appndc]], and [[copyi]], [[copyd]],
   !> [[copyc]], with full and too small output cells.
   subroutine test_append_copy()
      integer(ip) :: ci(lbcell:maxcell), ci2(lbcell:maxcell)
      real(wp) :: cd(lbcell:maxcell), cd2(lbcell:maxcell)
      character(cl) :: cc(lbcell:maxcell), cc2(lbcell:maxcell)
      call load_i(1, 2_ip, ci)
      call ctx%appndi(7_ip, ci)
      call ctx%appndi(-3_ip, ci)
      call check(ctx%cardi(ci) == 2 .and. ci(1) == 7 .and. ci(2) == -3, 'appndi')
      call ctx%appndi(9_ip, ci)
      call expect_error('SPICE(CELLTOOSMALL)', 'appndi, full cell')
      call load_d(1, 2_ip, cd)
      call ctx%appndd(7.5_wp, cd)
      call ctx%appndd(-3.5_wp, cd)
      call check(ctx%cardd(cd) == 2 .and. cd(1) == 7.5_wp .and. cd(2) == -3.5_wp, 'appndd')
      call ctx%appndd(9.0_wp, cd)
      call expect_error('SPICE(CELLTOOSMALL)', 'appndd, full cell')
      call load_c(1, 2_ip, cc)
      call ctx%appndc('one', cc)
      call ctx%appndc('two', cc)
      call check(ctx%cardc(cc) == 2 .and. cc(1) == 'one' .and. cc(2) == 'two', 'appndc')
      call ctx%appndc('three', cc)
      call expect_error('SPICE(CELLTOOSMALL)', 'appndc, full cell')
      ! copies
      call load_i(8, 10_ip, ci)
      call load_i(1, 10_ip, ci2)
      call ctx%copyi(ci, ci2)
      call check(ctx%cardi(ci2) == 4 .and. all(ci2(1:4) == [2, 3, 4, 6]), 'copyi')
      call load_i(1, 2_ip, ci2)
      call ctx%copyi(ci, ci2)
      call expect_error('SPICE(CELLTOOSMALL)', 'copyi, small cell')
      call check(ctx%cardi(ci2) == 2 .and. all(ci2(1:2) == [2, 3]), 'copyi, small cell: first elements')
      call load_d(8, 10_ip, cd)
      call load_d(1, 3_ip, cd2)
      call ctx%copyd(cd, cd2)
      call expect_error('SPICE(CELLTOOSMALL)', 'copyd, small cell')
      call check(ctx%cardd(cd2) == 3 .and. all(cd2(1:3) == [2.0_wp, 3.0_wp, 4.0_wp]), &
                 'copyd, small cell: first elements')
      call load_c(8, 10_ip, cc)
      call load_c(1, 1_ip, cc2)
      call ctx%copyc(cc, cc2)
      call expect_error('SPICE(CELLTOOSMALL)', 'copyc, small cell')
      call check(ctx%cardc(cc2) == 1 .and. cc2(1) == cname(2_ip), 'copyc, small cell: first element')
   end subroutine test_append_copy

   !> [[insrti]], [[removd]], [[removc]], [[elemi]], [[elemd]], [[elemc]],
   !> [[ordi]], [[ordd]], [[ordc]].
   subroutine test_insert_remove()
      integer(ip) :: ci(lbcell:maxcell)
      real(wp) :: cd(lbcell:maxcell)
      character(cl) :: cc(lbcell:maxcell)
      call load_i(7, 10_ip, ci)  ! {1,3,5}
      call ctx%insrti(4_ip, ci)
      call ctx%insrti(3_ip, ci)
      call check(ctx%cardi(ci) == 4 .and. all(ci(1:4) == [1, 3, 4, 5]), 'insrti')
      call ctx%removi(1_ip, ci)
      call ctx%removi(2_ip, ci)
      call check(ctx%cardi(ci) == 3 .and. all(ci(1:3) == [3, 4, 5]), 'removi')
      call check(ctx%elemi(4_ip, ci) .and. .not. ctx%elemi(1_ip, ci), 'elemi')
      call check(ctx%ordi(5_ip, ci) == 3 .and. ctx%ordi(6_ip, ci) == 0, 'ordi')
      call load_d(7, 10_ip, cd)
      call ctx%insrtd(2.0_wp, cd)
      call ctx%removd(3.0_wp, cd)
      call ctx%removd(4.0_wp, cd)
      call check(ctx%cardd(cd) == 3 .and. all(cd(1:3) == [1.0_wp, 2.0_wp, 5.0_wp]), 'insrtd, removd')
      call check(ctx%elemd(2.0_wp, cd) .and. .not. ctx%elemd(3.0_wp, cd), 'elemd')
      call check(ctx%ordd(5.0_wp, cd) == 3 .and. ctx%ordd(2.5_wp, cd) == 0, 'ordd')
      call load_c(7, 10_ip, cc)
      call ctx%insrtc(cname(2_ip), cc)
      call ctx%removc(cname(1_ip), cc)
      call ctx%removc(cname(9_ip), cc)
      call check(ctx%cardc(cc) == 3 .and. cc(1) == cname(2_ip) .and. cc(3) == cname(5_ip), 'insrtc, removc')
      call check(ctx%elemc(cname(3_ip), cc) .and. .not. ctx%elemc(cname(1_ip), cc), 'elemc')
      call check(ctx%ordc(cname(3_ip), cc) == 2 .and. ctx%ordc('E7', cc) == 0, 'ordc')
      ! a full set
      call load_i(8, 4_ip, ci)
      call ctx%insrti(5_ip, ci)
      call expect_error('SPICE(SETEXCESS)', 'insrti into a full set')
      call expect_ok('insert/remove')
   end subroutine test_insert_remove

   !> With an error already signaled, the routines return at once (functions
   !> return .false. or 0) and change nothing.
   subroutine test_failed_state()
      integer(ip) :: ai(lbcell:maxcell), bi(lbcell:maxcell), ci(lbcell:maxcell)
      real(wp) :: ad(lbcell:maxcell), bd(lbcell:maxcell), cd(lbcell:maxcell)
      character(cl) :: ac(lbcell:maxcell), bc(lbcell:maxcell), cc(lbcell:maxcell)
      character(5) :: s5
      integer(ip) :: n
      call load_i(5, 10_ip, ai)
      call load_i(4, 10_ip, bi)
      call load_i(1, 10_ip, ci)
      call load_d(5, 10_ip, ad)
      call load_d(4, 10_ip, bd)
      call load_d(1, 10_ip, cd)
      call load_c(5, 10_ip, ac)
      call load_c(4, 10_ip, bc)
      call load_c(1, 10_ip, cc)
      call ctx%sigerr('SPICE(TESTERROR)')
      call check(ctx%cardc(ac) == 0 .and. ctx%cardd(ad) == 0 .and. ctx%cardi(ai) == 0, 'card* when failed')
      call check(ctx%sizec(ac) == 0 .and. ctx%sized(ad) == 0 .and. ctx%sizei(ai) == 0, 'size* when failed')
      call check(.not. (ctx%elemc(cname(1_ip), ac) .or. ctx%elemd(1.0_wp, ad) .or. ctx%elemi(1_ip, ai)), &
                 'elem* when failed')
      call check(ctx%ordc(cname(1_ip), ac) == 0 .and. ctx%ordd(1.0_wp, ad) == 0 .and. ctx%ordi(1_ip, ai) == 0, &
                 'ord* when failed')
      call check(.not. (ctx%setc(ac, '=', ac) .or. ctx%setd(ad, '=', ad) .or. ctx%seti(ai, '=', ai)), &
                 'set* when failed')
      call ctx%unioni(ai, bi, ci)
      call ctx%uniond(ad, bd, cd)
      call ctx%unionc(ac, bc, cc)
      call ctx%interi(ai, bi, ci)
      call ctx%interd(ad, bd, cd)
      call ctx%interc(ac, bc, cc)
      call ctx%diffi(ai, bi, ci)
      call ctx%diffd(ad, bd, cd)
      call ctx%diffc(ac, bc, cc)
      call ctx%sdiffi(ai, bi, ci)
      call ctx%sdiffd(ad, bd, cd)
      call ctx%sdiffc(ac, bc, cc)
      call check(ci(0) == 0 .and. cd(0) == 0.0_wp, 'set operations when failed')
      call ctx%appndc('x', cc)
      call ctx%appndd(1.0_wp, cd)
      call ctx%appndi(1_ip, ci)
      call ctx%insrtc('x', cc)
      call ctx%removc(cname(1_ip), ac)
      call ctx%removd(1.0_wp, ad)
      call check(ctx%cardi(ci) == 0 .and. ai(1) == 1 .and. ad(1) == 1.0_wp, 'append/insert/remove when failed')
      call ctx%enchar(5_ip, s5)
      call ctx%dechar('xxxxx', n)
      call ctx%excess(2_ip, 'set')
      ! windows
      call check(ctx%wncard(ad) == 0, 'wncard when failed')
      call check(.not. ctx%wnelmd(1.0_wp, ad), 'wnelmd when failed')
      call check(.not. ctx%wnincd(1.0_wp, 1.0_wp, ad), 'wnincd when failed')
      call check(.not. ctx%wnreld(ad, '=', ad), 'wnreld when failed')
      call ctx%wnvald(10_ip, 2_ip, ad)
      call ctx%wnfild(1.0_wp, ad)
      call ctx%wnexpd(1.0_wp, 1.0_wp, ad)
      call ctx%wninsd(7.0_wp, 8.0_wp, ad)
      call zzwninsd(ctx, 7.0_wp, 8.0_wp, 'ctx', ad)
      call check(ad(1) == 1.0_wp, 'window routines when failed')
      call expect_error('SPICE(TESTERROR)', 'routines when failed')
   end subroutine test_failed_state

   !> Load a window of size WSIZE with the intervals of ENDPTS.
   subroutine load_w(endpts, wsize, w)
      real(wp), intent(in) :: endpts(:)  !! the endpoints, in order
      integer(ip), intent(in) :: wsize  !! the size of the window
      real(wp), intent(inout) :: w(lbcell:maxcell)  !! the window
      w = 0.0_wp
      call ctx%ssized(wsize, w)
      w(1:size(endpts)) = endpts
      call ctx%scardd(int(size(endpts), ip), w)
   end subroutine load_w

   !> Whether window W holds exactly the endpoints ENDPTS.
   logical function same_w(w, endpts)
      real(wp), intent(in) :: w(lbcell:maxcell)  !! the window
      real(wp), intent(in) :: endpts(:)  !! the expected endpoints
      same_w = ctx%cardd(w) == size(endpts)
      if (same_w) same_w = all(w(1:size(endpts)) == endpts)
   end function same_w

   !> Window routines: validation, filling, membership, inclusion,
   !> extraction, expansion and contraction, insertion, summaries, and the
   !> binary operations.
   subroutine test_windows()
      real(wp) :: a(lbcell:maxcell), b(lbcell:maxcell), c(lbcell:maxcell)
      real(wp) :: meas, avg, stddev, l, r
      integer(ip) :: ismall, ilong
      ! wnvald: unordered and overlapping intervals
      a = 0.0_wp
      a(1:6) = [7.0_wp, 11.0_wp, 1.0_wp, 3.0_wp, 2.0_wp, 4.0_wp]
      call ctx%wnvald(8_ip, 6_ip, a)
      call check(same_w(a, [1.0_wp, 4.0_wp, 7.0_wp, 11.0_wp]) .and. ctx%sized(a) == 8, 'wnvald')
      call check(ctx%wncard(a) == 2, 'wncard')
      ! wnfild: gaps of at most 2 are filled
      call load_w([1.0_wp, 3.0_wp, 7.0_wp, 11.0_wp, 12.0_wp, 14.0_wp, 20.0_wp, 30.0_wp], 10_ip, a)
      call ctx%wnfild(2.0_wp, a)
      call check(same_w(a, [1.0_wp, 3.0_wp, 7.0_wp, 14.0_wp, 20.0_wp, 30.0_wp]), 'wnfild')
      call load_w([real(wp) ::], 10_ip, b)
      call ctx%wnfild(2.0_wp, b)
      call check(ctx%cardd(b) == 0, 'wnfild, empty window')
      ! wnelmd, wnincd
      call check(ctx%wnelmd(8.0_wp, a) .and. ctx%wnelmd(14.0_wp, a) .and. .not. ctx%wnelmd(5.0_wp, a) &
                 .and. .not. ctx%wnelmd(40.0_wp, a), 'wnelmd')
      call check(ctx%wnincd(8.0_wp, 10.0_wp, a) .and. .not. ctx%wnincd(10.0_wp, 16.0_wp, a) &
                 .and. .not. ctx%wnincd(31.0_wp, 32.0_wp, a), 'wnincd')
      ! wnfetd
      call ctx%wnfetd(a, 2_ip, l, r)
      call check(l == 7.0_wp .and. r == 14.0_wp, 'wnfetd')
      ! wnextd
      call load_w([1.0_wp, 3.0_wp, 7.0_wp, 11.0_wp], 10_ip, b)
      call ctx%wnextd('L', b)
      call check(same_w(b, [1.0_wp, 1.0_wp, 7.0_wp, 7.0_wp]), 'wnextd L')
      call load_w([1.0_wp, 3.0_wp, 7.0_wp, 11.0_wp], 10_ip, b)
      call ctx%wnextd('r', b)
      call check(same_w(b, [3.0_wp, 3.0_wp, 11.0_wp, 11.0_wp]), 'wnextd r')
      ! wnexpd with negative amounts removes intervals that become empty; wncond
      call load_w([1.0_wp, 2.0_wp, 5.0_wp, 10.0_wp, 12.0_wp, 12.5_wp], 10_ip, b)
      call ctx%wnexpd(-1.0_wp, -1.0_wp, b)
      call check(same_w(b, [6.0_wp, 9.0_wp]), 'wnexpd, negative')
      call load_w([1.0_wp, 2.0_wp, 5.0_wp, 10.0_wp], 10_ip, b)
      call ctx%wncond(1.0_wp, 2.0_wp, b)
      call check(same_w(b, [6.0_wp, 8.0_wp]), 'wncond')
      ! wnsumd: shortest interval last, longest second
      call load_w([1.0_wp, 3.0_wp, 7.0_wp, 11.0_wp, 12.0_wp, 12.5_wp], 10_ip, b)
      call ctx%wnsumd(b, meas, avg, stddev, ismall, ilong)
      call check(meas == 6.5_wp .and. abs(avg - 6.5_wp / 3) < 1e-14_wp .and. ismall == 5 .and. ilong == 3, &
                 'wnsumd')
      call check(abs(stddev - sqrt(20.25_wp / 3 - (6.5_wp / 3)**2)) < 1e-12_wp, 'wnsumd, standard deviation')
      call load_w([real(wp) ::], 10_ip, b)
      call ctx%wnsumd(b, meas, avg, stddev, ismall, ilong)
      call check(meas == 0.0_wp .and. avg == 0.0_wp .and. stddev == 0.0_wp .and. ismall == 0 .and. ilong == 0, &
                 'wnsumd, empty window')
      ! wninsd and zzwninsd merging several intervals
      call load_w([1.0_wp, 2.0_wp, 3.0_wp, 4.0_wp, 5.0_wp, 6.0_wp, 8.0_wp, 9.0_wp], 10_ip, b)
      call ctx%wninsd(0.5_wp, 5.5_wp, b)
      call check(same_w(b, [0.5_wp, 6.0_wp, 8.0_wp, 9.0_wp]), 'wninsd merging intervals')
      call load_w([1.0_wp, 2.0_wp, 3.0_wp, 4.0_wp, 5.0_wp, 6.0_wp, 8.0_wp, 9.0_wp], 10_ip, b)
      call zzwninsd(ctx, 1.5_wp, 5.5_wp, 'test', b)
      call check(same_w(b, [1.0_wp, 6.0_wp, 8.0_wp, 9.0_wp]), 'zzwninsd merging intervals')
      call zzwninsd(ctx, 6.5_wp, 7.0_wp, 'test', b)
      call check(same_w(b, [1.0_wp, 6.0_wp, 6.5_wp, 7.0_wp, 8.0_wp, 9.0_wp]), 'zzwninsd new interval')
      ! wncomd
      call load_w([1.0_wp, 3.0_wp, 7.0_wp, 11.0_wp, 23.0_wp, 27.0_wp], 10_ip, a)
      call load_w([real(wp) ::], 10_ip, c)
      call ctx%wncomd(5.0_wp, 25.0_wp, a, c)
      call check(same_w(c, [5.0_wp, 7.0_wp, 11.0_wp, 23.0_wp]), 'wncomd')
      ! wndifd
      call load_w([1.0_wp, 10.0_wp], 10_ip, a)
      call load_w([2.0_wp, 3.0_wp, 5.0_wp, 6.0_wp], 10_ip, b)
      call load_w([real(wp) ::], 10_ip, c)
      call ctx%wndifd(a, b, c)
      call check(same_w(c, [1.0_wp, 2.0_wp, 3.0_wp, 5.0_wp, 6.0_wp, 10.0_wp]), 'wndifd, holes')
      call load_w([1.0_wp, 5.0_wp, 8.0_wp, 12.0_wp], 10_ip, a)
      call load_w([0.0_wp, 2.0_wp, 4.0_wp, 9.0_wp, 11.0_wp, 13.0_wp], 10_ip, b)
      call ctx%wndifd(a, b, c)
      call check(same_w(c, [2.0_wp, 4.0_wp, 9.0_wp, 11.0_wp]), 'wndifd, overlaps')
      call load_w([0.0_wp, 20.0_wp], 10_ip, b)
      call ctx%wndifd(a, b, c)
      call check(ctx%cardd(c) == 0, 'wndifd, covered')
      ! a singleton interval of B inside an interval of A removes nothing
      call load_w([1.0_wp, 10.0_wp], 10_ip, a)
      call load_w([3.0_wp, 3.0_wp, 5.0_wp, 6.0_wp], 10_ip, b)
      call ctx%wndifd(a, b, c)
      call check(same_w(c, [1.0_wp, 5.0_wp, 6.0_wp, 10.0_wp]), 'wndifd, singleton interval')
      ! wnintd
      call load_w([1.0_wp, 3.0_wp, 5.0_wp, 7.0_wp, 9.0_wp, 11.0_wp], 10_ip, a)
      call load_w([0.0_wp, 10.0_wp], 10_ip, b)
      call ctx%wnintd(a, b, c)
      call check(same_w(c, [1.0_wp, 3.0_wp, 5.0_wp, 7.0_wp, 9.0_wp, 10.0_wp]), 'wnintd')
      ! wnunid
      call load_w([1.0_wp, 2.0_wp, 5.0_wp, 6.0_wp, 6.5_wp, 8.0_wp], 10_ip, a)
      call load_w([3.0_wp, 4.0_wp, 5.5_wp, 7.0_wp, 7.5_wp, 9.0_wp], 10_ip, b)
      call ctx%wnunid(a, b, c)
      call check(same_w(c, [1.0_wp, 2.0_wp, 3.0_wp, 4.0_wp, 5.0_wp, 9.0_wp]), 'wnunid')
      call expect_ok('window routines')
   end subroutine test_windows

   !> The errors of the window routines.
   subroutine test_window_errors()
      real(wp) :: a(lbcell:maxcell), b(lbcell:maxcell), c(lbcell:maxcell)
      real(wp) :: l, r
      integer(ip) :: n
      character(400) :: msg
      ! wnvald
      a = 0.0_wp
      a(1:3) = [1.0_wp, 2.0_wp, 3.0_wp]
      call ctx%wnvald(10_ip, 3_ip, a)
      call expect_error('SPICE(UNMATCHENDPTS)', 'wnvald, odd count')
      call ctx%wnvald(2_ip, 4_ip, a)
      call expect_error('SPICE(WINDOWTOOSMALL)', 'wnvald, size < n')
      a(1:4) = [1.0_wp, 2.0_wp, 4.0_wp, 3.0_wp]
      call ctx%wnvald(10_ip, 4_ip, a)
      call expect_error('SPICE(BADENDPOINTS)', 'wnvald, left > right')
      ! wncard of an odd cardinality
      call load_w([1.0_wp, 2.0_wp, 3.0_wp], 10_ip, a)
      n = ctx%wncard(a)
      call expect_error('SPICE(INVALIDSIZE)', 'wncard, odd cardinality')
      ! wncomd
      call load_w([1.0_wp, 2.0_wp], 10_ip, a)
      call load_w([real(wp) ::], 10_ip, c)
      call ctx%wncomd(5.0_wp, 4.0_wp, a, c)
      call expect_error('SPICE(BADENDPOINTS)', 'wncomd, left > right')
      ! wnextd
      call ctx%wnextd('X', a)
      call expect_error('SPICE(INVALIDENDPNTSPEC)', 'wnextd, bad side')
      ! wnfetd
      call ctx%wnfetd(a, 2_ip, l, r)
      call expect_error('SPICE(NOINTERVAL)', 'wnfetd, no such interval')
      call ctx%wnfetd(a, 0_ip, l, r)
      call expect_error('SPICE(NOINTERVAL)', 'wnfetd, interval 0')
      call ctx%wninsd(2.0_wp, 1.0_wp, a)
      call expect_error('SPICE(BADENDPOINTS)', 'wninsd, left > right')
      call load_w([1.0_wp, 2.0_wp], 2_ip, a)
      call ctx%wninsd(5.0_wp, 6.0_wp, a)
      call expect_error('SPICE(WINDOWEXCESS)', 'wninsd, full window')
      call zzwninsd(ctx, 5.0_wp, 6.0_wp, 'ZZCONTEXT', a)
      call expect_error('SPICE(WINDOWEXCESS)', 'zzwninsd, full window')
      ! a new interval between two intervals of a full window
      call load_w([1.0_wp, 2.0_wp, 5.0_wp, 6.0_wp], 4_ip, a)
      call ctx%wninsd(3.0_wp, 4.0_wp, a)
      call expect_error('SPICE(WINDOWEXCESS)', 'wninsd, full window, interval in a gap')
      call zzwninsd(ctx, 3.0_wp, 4.0_wp, 'ZZCONTEXT', a)
      call ctx%getmsg('LONG', msg)
      call check(index(msg, 'ZZCONTEXT') > 0, 'zzwninsd, the context in the message')
      call expect_error('SPICE(WINDOWEXCESS)', 'zzwninsd, full window, interval in a gap')
      call check(same_w(a, [1.0_wp, 2.0_wp, 5.0_wp, 6.0_wp]), 'full window unchanged')
      ! wndifd: three intervals do not fit in a window of size 4
      call load_w([1.0_wp, 10.0_wp], 10_ip, a)
      call load_w([2.0_wp, 3.0_wp, 5.0_wp, 6.0_wp], 10_ip, b)
      call load_w([real(wp) ::], 4_ip, c)
      call ctx%wndifd(a, b, c)
      call expect_error('SPICE(WINDOWEXCESS)', 'wndifd, small window')
      call load_w([1.0_wp, 2.0_wp, 4.0_wp, 6.0_wp, 8.0_wp, 9.0_wp], 10_ip, a)
      call load_w([5.0_wp, 5.5_wp, 7.0_wp, 7.5_wp], 10_ip, b)
      call load_w([real(wp) ::], 2_ip, c)
      call ctx%wndifd(a, b, c)
      call expect_error('SPICE(WINDOWEXCESS)', 'wndifd, small window, later intervals')
      ! wnintd, both ways
      call load_w([1.0_wp, 3.0_wp, 5.0_wp, 7.0_wp, 9.0_wp, 11.0_wp], 10_ip, a)
      call load_w([0.0_wp, 10.0_wp], 10_ip, b)
      call load_w([real(wp) ::], 2_ip, c)
      call ctx%wnintd(a, b, c)
      call expect_error('SPICE(WINDOWEXCESS)', 'wnintd, small window')
      call ctx%wnintd(b, a, c)
      call expect_error('SPICE(WINDOWEXCESS)', 'wnintd, small window, reversed')
      ! wnunid: overlapping intervals of both windows after the output is full
      call load_w([1.0_wp, 2.0_wp, 5.0_wp, 6.0_wp, 6.5_wp, 8.0_wp], 10_ip, a)
      call load_w([3.0_wp, 4.0_wp, 5.5_wp, 7.0_wp, 7.5_wp, 9.0_wp], 10_ip, b)
      call load_w([real(wp) ::], 2_ip, c)
      call ctx%wnunid(a, b, c)
      call expect_error('SPICE(WINDOWEXCESS)', 'wnunid, small window')
      call ctx%wnunid(b, a, c)
      call expect_error('SPICE(WINDOWEXCESS)', 'wnunid, small window, reversed')
   end subroutine test_window_errors

   !> [[wnreld]] for every operator.
   subroutine test_window_relations()
      real(wp) :: a(lbcell:maxcell), b(lbcell:maxcell), c(lbcell:maxcell)
      call load_w([1.0_wp, 3.0_wp, 7.0_wp, 11.0_wp], 10_ip, a)
      call load_w([1.0_wp, 3.0_wp, 7.0_wp, 11.0_wp, 20.0_wp, 30.0_wp], 10_ip, b)
      call load_w([1.0_wp, 3.0_wp, 7.0_wp, 12.0_wp], 10_ip, c)
      call check(.not. ctx%wnreld(a, '=', b), 'wnreld a = b')
      call check(ctx%wnreld(a, '=', a), 'wnreld a = a')
      call check(.not. ctx%wnreld(a, '=', c), 'wnreld a = c')
      call check(ctx%wnreld(a, '<>', c) .and. .not. ctx%wnreld(a, '<>', a), 'wnreld <>')
      call check(ctx%wnreld(a, '<=', b) .and. ctx%wnreld(a, '<=', a) .and. .not. ctx%wnreld(b, '<=', a), &
                 'wnreld <=')
      call check(ctx%wnreld(a, '<', b) .and. .not. ctx%wnreld(a, '<', a), 'wnreld <')
      call check(ctx%wnreld(b, '>=', a) .and. ctx%wnreld(a, '>=', a) .and. .not. ctx%wnreld(a, '>=', b), &
                 'wnreld >=')
      call check(ctx%wnreld(b, '>', a) .and. .not. ctx%wnreld(a, '>', a), 'wnreld >')
      call check(ctx%wnreld(c, '>', a) .and. .not. ctx%wnreld(c, '<', b), 'wnreld, c')
      call expect_ok('wnreld')
      call check(.not. ctx%wnreld(a, '=>', b), 'wnreld, bad operator: false')
      call expect_error('SPICE(INVALIDOPERATION)', 'wnreld, bad operator')
   end subroutine test_window_relations

end program test_cells
