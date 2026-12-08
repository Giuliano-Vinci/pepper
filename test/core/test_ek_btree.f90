!> The EK's B*-trees (the indexes of EK columns) and pages, through the
!> private routines: trees grown key by key ([[zzektrin]]) and in one
!> shot ([[zzektr1s]]) to three levels and more, then emptied key by key
!> ([[zzektrdl]]: underflows, rotations, 3-2 merges and root
!> collapses), and freed ([[zzektrfr]]); the pages' allocation, reuse
!> and statistics. Each tree is checked against an array kept here.
program test_ek_btree

   use, intrinsic :: iso_fortran_env, only: int64
   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context, zzektrit, zzektrin, zzektrdl, &
      zzektrsz, zzektrdp, zzektrlk, zzektr1s, zzektrfr, zzektrls, zzekpgst, zzekpgal, zzekpgan, &
      zzekpgfr, zzekpgrc, zzekpgrd, zzekpgri, zzekpgwc, zzekpgwd, zzekpgwi, zzekpgbs, zzekpgpg, &
      zzekpgch
   use pepper_inc_ektype, only: ek_chr => chr, ek_dp => dp, ek_int => int
   use pepper_inc_ekpage, only: pgsizc, pgsizd, pgsizi
   use pepper_test_kernels, only: delete_file

   implicit none

   character(*), parameter :: file = 'test_ek_btree.bes'
   type(pepper_instance), target :: spice
   type(pepper_context), pointer :: ctx
   integer(ip) :: handle
   integer :: failures = 0
   integer(ip) :: seed = 12345  !! state of [[random_int]]

   ctx => spice%context()
   call delete_file(file)
   call ctx%ekopn(file, file, 0_ip, handle)
   call check(no_error('ekopn'), 'open a new EK')

   call test_grow_and_shrink()
   call test_one_shot()
   call test_free_tree()
   call test_pages()
   call test_errors()

   call ctx%ekcls(handle)
   call check(no_error('ekcls'), 'close the EK')
   call ctx%close_unloaded_files()
   call delete_file(file)

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_ek_btree: all checks passed'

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

   !> True if no error is signaled; otherwise print the error and reset.
   logical function no_error(what)
      character(*), intent(in) :: what  !! what was done
      character(1840) :: msg
      no_error = .not. ctx%failed()
      if (.not. no_error) then
         call ctx%getmsg('LONG', msg)
         print '(4a)', '   error in ', what, ': ', trim(msg)
         call ctx%reset()
      end if
   end function no_error

   !> The short error message signaled (blank if none); the error is reset.
   function short_error() result(short)
      character(80) :: short  !! the short message
      short = ' '
      if (ctx%failed()) then
         call ctx%getmsg('SHORT', short)
         call ctx%reset()
      end if
   end function short_error

   !> A pseudo-random integer from 1 to `n` (a linear congruential
   !> generator: the same sequence on every platform).
   integer(ip) function random_int(n)
      integer(ip), intent(in) :: n  !! the largest value
      seed = int(mod(1103515245_int64*seed + 12345_int64, 2147483648_int64), ip)
      random_int = 1 + int(mod(int(seed, int64), int(n, int64)), ip)
   end function random_int

   !> The tree's values are those of the model, in order, and its size is
   !> the model's.
   logical function same(tree, model, n)
      integer(ip), intent(in) :: tree  !! the root of the tree
      integer(ip), intent(in) :: model(:)  !! the values expected
      integer(ip), intent(in) :: n  !! the number of values expected
      integer(ip) :: key, ptr
      same = zzektrsz(ctx, handle, tree) == n
      if (.not. same) print '(a, 2(1x, i0))', '   size, expected:', zzektrsz(ctx, handle, tree), n
      do key = 1, n
         call zzektrdp(ctx, handle, tree, key, ptr)
         if (ptr /= model(key)) then
            print '(a, 3(1x, i0))', '   key, value, expected:', key, ptr, model(key)
            same = .false.
            exit
         end if
      end do
      same = same .and. no_error('same')
   end function same

   !> The depth of a tree: the level of the node of its first key.
   integer(ip) function depth(tree)
      integer(ip), intent(in) :: tree  !! the root of the tree
      integer(ip) :: idx, node, noffst, level, value
      if (zzektrsz(ctx, handle, tree) == 0) then
         depth = 0
         return
      end if
      call zzektrlk(ctx, handle, tree, 1_ip, idx, node, noffst, level, value)
      depth = level
   end function depth

   !> Insert keys at random places, at the start and at the end, to four
   !> levels; then delete them in the same ways until the tree is empty.
   subroutine test_grow_and_shrink()
      integer(ip), parameter :: n = 9000
      integer(ip) :: tree, model(n), nk, i, key, value, maxdepth
      logical :: ok
      call zzektrit(ctx, handle, tree)
      call check(no_error('zzektrit') .and. zzektrsz(ctx, handle, tree) == 0, 'a new tree is empty')
      nk = 0
      ok = .true.
      maxdepth = 0
      do i = 1, n
         select case (mod(i, 5_ip))
         case (0)
            key = 1
         case (1)
            key = nk + 1
         case default
            key = random_int(nk + 1)
         end select
         value = 10*i
         call zzektrin(ctx, handle, tree, key, value)
         model(key + 1:nk + 1) = model(key:nk)
         model(key) = value
         nk = nk + 1
         if (mod(i, 1500_ip) == 0) then
            ok = ok .and. same(tree, model, nk)
            maxdepth = max(maxdepth, depth(tree))
         end if
      end do
      call check(ok .and. same(tree, model, nk), 'grow: the tree matches the model')
      maxdepth = max(maxdepth, depth(tree))
      call check(maxdepth >= 3, 'grow: the tree has three levels or more')
      ! linear searches for values
      call check(zzektrls(ctx, handle, tree, model(1)) == 1, 'zzektrls: the first value')
      call check(zzektrls(ctx, handle, tree, model(nk/2)) == nk/2, 'zzektrls: a middle value')
      call check(zzektrls(ctx, handle, tree, model(nk)) == nk, 'zzektrls: the last value')
      call check(zzektrls(ctx, handle, tree, -5_ip) == 0, 'zzektrls: a value not there')
      ! shrink
      ok = .true.
      do i = 1, n
         select case (mod(i, 4_ip))
         case (0)
            key = 1
         case (1)
            key = nk
         case default
            key = random_int(nk)
         end select
         call zzektrdl(ctx, handle, tree, key)
         model(key:nk - 1) = model(key + 1:nk)
         nk = nk - 1
         if (mod(i, 1000_ip) == 0 .or. nk < 100) then
            if (mod(i, 1000_ip) == 0 .or. mod(nk, 7_ip) == 0) ok = ok .and. same(tree, model, nk)
         end if
      end do
      call check(ok .and. same(tree, model, 0_ip), 'shrink: the tree matches the model')
      call check(depth(tree) == 0, 'shrink: the tree is empty')
      ! the empty tree takes keys again
      call zzektrin(ctx, handle, tree, 1_ip, 77_ip)
      call check(same(tree, [77_ip], 1_ip), 'an emptied tree takes a key')
      call zzektrdl(ctx, handle, tree, 1_ip)
      call check(no_error('delete the last key') .and. zzektrsz(ctx, handle, tree) == 0, 'empty again')
   end subroutine test_grow_and_shrink

   !> One-shot loads of trees of several sizes; a large one emptied from
   !> the front, another from the back.
   subroutine test_one_shot()
      integer(ip), parameter :: sizes(7) = [1_ip, 50_ip, 82_ip, 83_ip, 700_ip, 5300_ip, 12000_ip]
      integer(ip) :: tree, model(12400), i, j, nk
      logical :: ok
      do i = 1, size(sizes)
         do j = 1, sizes(i)
            model(j) = 3*j + i
         end do
         call zzektrit(ctx, handle, tree)
         call zzektr1s(ctx, handle, tree, sizes(i), model)
         call check(no_error('zzektr1s') .and. same(tree, model, sizes(i)), 'one-shot load of a tree')
      end do
      call check(depth(tree) >= 3, 'one-shot: three levels or more')
      ! insert into the full one-shot tree, then delete from the front
      nk = sizes(size(sizes))
      do j = 1, 300
         call zzektrin(ctx, handle, tree, 2*j, -j)
         model(2*j + 1:nk + 1) = model(2*j:nk)
         model(2*j) = -j
         nk = nk + 1
      end do
      call check(same(tree, model, nk), 'one-shot: insertions')
      ok = .true.
      do while (nk > 0)
         call zzektrdl(ctx, handle, tree, 1_ip)
         model(1:nk - 1) = model(2:nk)
         nk = nk - 1
         if (mod(nk, 2000_ip) == 0) ok = ok .and. same(tree, model, nk)
      end do
      call check(ok .and. zzektrsz(ctx, handle, tree) == 0, 'one-shot: emptied from the front')
      ! a second large tree, emptied from the back
      nk = 6000
      model(1:nk) = [(j, j = 1, nk)]
      call zzektrit(ctx, handle, tree)
      call zzektr1s(ctx, handle, tree, nk, model)
      ok = .true.
      do while (nk > 0)
         call zzektrdl(ctx, handle, tree, nk)
         nk = nk - 1
         if (mod(nk, 1500_ip) == 0) ok = ok .and. same(tree, model, nk)
      end do
      call check(ok .and. no_error('empty from the back'), 'one-shot: emptied from the back')
      ! a third, emptied from the middle
      nk = 6000
      model(1:nk) = [(-j, j = 1, nk)]
      call zzektrit(ctx, handle, tree)
      call zzektr1s(ctx, handle, tree, nk, model)
      ok = .true.
      do while (nk > 0)
         j = (nk + 1)/2
         call zzektrdl(ctx, handle, tree, j)
         model(j:nk - 1) = model(j + 1:nk)
         nk = nk - 1
         if (mod(nk, 1000_ip) == 0) ok = ok .and. same(tree, model, nk)
      end do
      call check(ok .and. no_error('empty from the middle'), 'one-shot: emptied from the middle')
   end subroutine test_one_shot

   !> Freeing a tree returns its pages to the free list.
   subroutine test_free_tree()
      integer(ip) :: tree, nfree0, nfree1, nfree2, j, values(4000)
      values = [(j, j = 1, 4000)]
      call zzekpgst(ctx, handle, 'N_I_FREE', nfree0)
      call zzektrit(ctx, handle, tree)
      call zzektr1s(ctx, handle, tree, 4000_ip, values)
      call zzekpgst(ctx, handle, 'N_I_FREE', nfree1)
      call zzektrfr(ctx, handle, tree)
      call zzekpgst(ctx, handle, 'N_I_FREE', nfree2)
      call check(no_error('zzektrfr') .and. nfree1 < nfree0 .and. nfree2 == nfree0, &
                 'zzektr1s takes free pages, zzektrfr returns them')
      ! a small tree (the root only) too
      call zzektrit(ctx, handle, tree)
      call zzektrin(ctx, handle, tree, 1_ip, 5_ip)
      call zzektrfr(ctx, handle, tree)
      call check(no_error('zzektrfr (root only)'), 'zzektrfr: a tree of one node')
   end subroutine test_free_tree

   !> Pages of each type: allocation, writing, reading, freeing and
   !> reuse, and the statistics.
   subroutine test_pages()
      integer(ip) :: pc, pd, pi, base, p2, nalloc(3), nfree(3), ipage(pgsizi), iback(pgsizi), j, pg
      real(wp) :: dpage(pgsizd), dback(pgsizd)
      character(pgsizc) :: cpage, cback
      call zzekpgch(ctx, handle, 'WRITE')
      call check(no_error('zzekpgch'), 'zzekpgch: the EK is open for writing')
      call zzekpgal(ctx, handle, ek_chr, pc, base)
      call zzekpgal(ctx, handle, ek_dp, pd, base)
      call zzekpgal(ctx, handle, ek_int, pi, base)
      call check(no_error('zzekpgal'), 'zzekpgal: pages of three types')
      cpage = repeat('pepper ', pgsizc/7)
      dpage = [(j*0.5_wp, j = 1, pgsizd)]
      ipage = [(j*3, j = 1, pgsizi)]
      call zzekpgwc(ctx, handle, pc, cpage)
      call zzekpgwd(ctx, handle, pd, dpage)
      call zzekpgwi(ctx, handle, pi, ipage)
      call zzekpgrc(ctx, handle, pc, cback)
      call zzekpgrd(ctx, handle, pd, dback)
      call zzekpgri(ctx, handle, pi, iback)
      call check(cback == cpage, 'a character page read back')
      call check(all(dback == dpage), 'a double precision page read back')
      call check(all(iback == ipage), 'an integer page read back')
      ! the base addresses, and the pages of addresses
      call zzekpgbs(ctx, ek_int, pi, base)
      call zzekpgpg(ctx, ek_int, base + 1, pg, p2)
      call check(pg == pi .and. p2 == base, 'zzekpgpg inverts zzekpgbs (integer)')
      call zzekpgbs(ctx, ek_dp, pd, base)
      call zzekpgpg(ctx, ek_dp, base + pgsizd, pg, p2)
      call check(pg == pd .and. p2 == base, 'zzekpgpg inverts zzekpgbs (double precision)')
      call zzekpgbs(ctx, ek_chr, pc, base)
      call zzekpgpg(ctx, ek_chr, base + 10, pg, p2)
      call check(pg == pc .and. p2 == base, 'zzekpgpg inverts zzekpgbs (character)')
      ! free them; the next allocations reuse them
      call stats(nalloc, nfree)
      call zzekpgfr(ctx, handle, ek_chr, pc)
      call zzekpgfr(ctx, handle, ek_dp, pd)
      call zzekpgfr(ctx, handle, ek_int, pi)
      call check(no_error('zzekpgfr'), 'zzekpgfr: three pages freed')
      block
         integer(ip) :: a2(3), f2(3)
         call stats(a2, f2)
         call check(all(f2 == nfree + 1), 'one more free page of each type')
      end block
      call zzekpgal(ctx, handle, ek_chr, p2, base)
      call check(p2 == pc, 'a freed character page is reused')
      call zzekpgal(ctx, handle, ek_dp, p2, base)
      call check(p2 == pd, 'a freed double precision page is reused')
      call zzekpgal(ctx, handle, ek_int, p2, base)
      call check(p2 == pi, 'a freed integer page is reused')
      ! zzekpgan always appends a new page
      call zzekpgan(ctx, handle, ek_int, p2, base)
      call check(no_error('zzekpgan') .and. p2 > pi, 'zzekpgan: a new page')
      call zzekpgan(ctx, handle, ek_chr, p2, base)
      call zzekpgan(ctx, handle, ek_dp, p2, base)
      call check(no_error('zzekpgan'), 'zzekpgan: character and double precision pages')
      ! errors
      call zzekpgst(ctx, handle, 'NO_SUCH_STAT', j)
      call check(short_error() == 'SPICE(INVALIDOPTION)', 'zzekpgst: an unknown statistic')
      call zzekpgal(ctx, handle, 7_ip, p2, base)
      call check(short_error() /= ' ', 'zzekpgal: an unknown type')
      call zzekpgan(ctx, handle, 7_ip, p2, base)
      call check(short_error() /= ' ', 'zzekpgan: an unknown type')
      call zzekpgfr(ctx, handle, 7_ip, 1_ip)
      call check(short_error() /= ' ', 'zzekpgfr: an unknown type')
      call zzekpgfr(ctx, handle, ek_int, 1000000_ip)
      call check(short_error() /= ' ', 'zzekpgfr: a page not allocated')
      call zzekpgfr(ctx, handle, ek_chr, 0_ip)
      call check(short_error() /= ' ', 'zzekpgfr: page 0')
      call zzekpgfr(ctx, handle, ek_dp, -1_ip)
      call check(short_error() /= ' ', 'zzekpgfr: page -1')
      call zzekpgbs(ctx, 7_ip, 1_ip, base)
      call check(short_error() /= ' ', 'zzekpgbs: an unknown type')
      call zzekpgpg(ctx, 7_ip, 1_ip, p2, base)
      call check(short_error() /= ' ', 'zzekpgpg: an unknown type')
      call zzekpgri(ctx, handle, 0_ip, iback)
      call check(short_error() /= ' ', 'zzekpgri: page 0')
      call zzekpgrd(ctx, handle, 0_ip, dback)
      call check(short_error() /= ' ', 'zzekpgrd: page 0')
      call zzekpgrc(ctx, handle, 0_ip, cback)
      call check(short_error() /= ' ', 'zzekpgrc: page 0')
      call zzekpgch(ctx, handle, 'APPEND')
      call check(short_error() /= ' ', 'zzekpgch: an unknown access')
   end subroutine test_pages

   !> The numbers of allocated and free pages of each type.
   subroutine stats(nalloc, nfree)
      integer(ip), intent(out) :: nalloc(3)  !! allocated pages: character, double precision, integer
      integer(ip), intent(out) :: nfree(3)  !! free pages: character, double precision, integer
      call zzekpgst(ctx, handle, 'N_C_ALLOC', nalloc(1))
      call zzekpgst(ctx, handle, 'N_D_ALLOC', nalloc(2))
      call zzekpgst(ctx, handle, 'N_I_ALLOC', nalloc(3))
      call zzekpgst(ctx, handle, 'N_C_FREE', nfree(1))
      call zzekpgst(ctx, handle, 'N_D_FREE', nfree(2))
      call zzekpgst(ctx, handle, 'N_I_FREE', nfree(3))
   end subroutine stats

   !> Keys out of range, and loads into trees that are not empty.
   subroutine test_errors()
      integer(ip) :: tree, ptr, idx, node, noffst, level, value
      call zzektrit(ctx, handle, tree)
      call zzektrin(ctx, handle, tree, 1_ip, 1_ip)
      call zzektrin(ctx, handle, tree, 3_ip, 3_ip)
      call check(short_error() /= ' ', 'zzektrin: a key past the end')
      call zzektrin(ctx, handle, tree, 0_ip, 3_ip)
      call check(short_error() /= ' ', 'zzektrin: key 0')
      ! (ZZEKTRUD, under ZZEKTRDL, signals the error of a key out of
      ! range; SPICELIB set the message only, and did nothing)
      call zzektrdl(ctx, handle, tree, 2_ip)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'zzektrdl: a key past the end')
      call zzektrdl(ctx, handle, tree, 0_ip)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'zzektrdl: key 0')
      call check(same(tree, [1_ip], 1_ip), 'zzektrdl: keys out of range, the tree unchanged')
      call zzektrdp(ctx, handle, tree, 2_ip, ptr)
      call check(short_error() /= ' ', 'zzektrdp: a key past the end')
      call zzektrlk(ctx, handle, tree, 5_ip, idx, node, noffst, level, value)
      call check(short_error() /= ' ', 'zzektrlk: a key past the end')
      call zzektr1s(ctx, handle, tree, 2_ip, [1_ip, 2_ip])
      call check(short_error() /= ' ', 'zzektr1s: a tree that is not empty')
   end subroutine test_errors

end program test_ek_btree
