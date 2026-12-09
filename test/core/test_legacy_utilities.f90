!> The legacy interface ([[pepper_legacy]]: SPICELIB's names and
!> arguments, on the legacy context) of the utility routines: cells, sets
!> and windows, arrays, array operations and linked lists, strings and
!> text. Each wrapper only forwards its arguments, so one call with a
!> checked result is enough for each; no error is signaled (the legacy
!> context's error action is SPICELIB's).
program test_legacy_utilities

   use pepper_kinds, only: ip, wp
   use pepper_legacy, only: failed, &
      ! cells, sets and windows
      appndd, cardc, cardd, cardi, chbase, dechar, diffc, diffd, elemc, elemd, enchar, excess, insrtc, interc, &
      interd, interi, ordc, ordd, ordi, removd, scardc, scardd, scardi, sdiffc, sdiffd, sdiffi, setc, setd, &
      seti, sizec, ssizec, ssized, ssizei, unionc, uniond, unioni, wncomd, wncond, wnelmd, wnextd, wnfild, &
      wnincd, wnintd, wnreld, wnunid, wnvald, &
      ! arrays
      alltru, bschoc, bschoi, bsrchd, bsrchi, fillc, isordv, isrchd, lstcld, lstcli, lstlec, lstlei, &
      lstltc, lstlti, maxac, maxad, minac, minad, minai, notru, orderc, orderi, prodad, reordc, reordi, &
      reordl, rmdupd, rmdupi, sameai, somfls, somtru, sumad, sumai, touchc, touchl, &
      ! array operations and linked lists
      cyclac, inslai, lnkan, lnkhl, lnkila, lnkini, lnknxt, lnktl, packai, remlai, swapai, &
      ! strings
      astrip, bedec, beint, benum, beuns, cmprss, cpos, cposr, dpstr, eqchr, esrchc, frstnp, frstpc, &
      kxtrct, lastpc, lbuild, lparse, ltrim, lx4uns, lxqstr, matchw, nblen, nbwid, ncpos, ncposr, nechr, &
      parsqs, pcwid, posr, quote, replwd, samch, samchi, samsbi, samsub, scanrj, shiftl, shiftr, sigdgt, &
      wdindx, zzinssub, zzrepsub, &
      ! text
      cyclec, hx2int, remsub, repsub, shiftc

   implicit none

   integer(ip), parameter :: lbcell = -5  ! lower bound of a cell
   integer(ip), parameter :: lbpool = -5  ! lower bound of a linked list pool

   integer :: failures = 0

   call test_cells()
   call test_windows()
   call test_arrays()
   call test_array_ops()
   call test_strings()
   call test_text()
   call check(.not. failed(), 'no error signaled')

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_legacy_utilities: all checks passed'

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

   !> Load an integer set of size 10.
   subroutine load_i(vals, cell)
      integer(ip), intent(in) :: vals(:)  !! the elements, increasing
      integer(ip), intent(inout) :: cell(lbcell:10)  !! the set
      integer(ip) :: csize, card
      csize = 10
      card = int(size(vals), ip)
      cell = 0
      call ssizei(csize, cell)
      cell(1:card) = vals
      call scardi(card, cell)
   end subroutine load_i

   !> Load a double precision set or window of size 10.
   subroutine load_d(vals, cell)
      real(wp), intent(in) :: vals(:)  !! the elements, increasing
      real(wp), intent(inout) :: cell(lbcell:10)  !! the set
      integer(ip) :: csize, card
      csize = 10
      card = int(size(vals), ip)
      cell = 0.0_wp
      call ssized(csize, cell)
      cell(1:card) = vals
      call scardd(card, cell)
   end subroutine load_d

   !> Load a character set of size 10.
   subroutine load_c(vals, cell)
      character(*), intent(in) :: vals(:)  !! the elements, increasing
      character(6), intent(inout) :: cell(lbcell:10)  !! the set
      integer(ip) :: csize, card
      csize = 10
      card = int(size(vals), ip)
      cell = ' '
      call ssizec(csize, cell)
      cell(1:card) = vals
      call scardc(card, cell)
   end subroutine load_c

   !> Cells and sets.
   subroutine test_cells()
      integer(ip) :: ai(lbcell:10), bi(lbcell:10), ci(lbcell:10)
      real(wp) :: ad(lbcell:10), bd(lbcell:10), cd(lbcell:10)
      character(6) :: ac(lbcell:10), bc(lbcell:10), cc(lbcell:10)
      character(5) :: s5
      integer(ip) :: n
      call check(chbase() == 128, 'chbase')
      n = 4242
      call enchar(n, s5)
      n = 0
      call dechar(s5, n)
      call check(n == 4242, 'enchar, dechar')
      n = 0
      call excess(n, 'set')
      call load_i([1_ip, 3_ip, 5_ip], ai)
      call load_i([3_ip, 4_ip], bi)
      call load_i([integer(ip) ::], ci)
      call unioni(ai, bi, ci)
      call check(cardi(ci) == 4 .and. all(ci(1:4) == [1, 3, 4, 5]), 'unioni')
      call interi(ai, bi, ci)
      call check(cardi(ci) == 1 .and. ci(1) == 3, 'interi')
      call sdiffi(ai, bi, ci)
      call check(cardi(ci) == 3 .and. all(ci(1:3) == [1, 4, 5]), 'sdiffi')
      call check(seti(ai, '&', bi) .and. .not. seti(ai, '=', bi), 'seti')
      call check(ordi(5_ip, ai) == 3, 'ordi')
      call load_d([1.0_wp, 3.0_wp, 5.0_wp], ad)
      call load_d([3.0_wp, 4.0_wp], bd)
      call load_d([real(wp) ::], cd)
      call uniond(ad, bd, cd)
      call check(cardd(cd) == 4, 'uniond')
      call interd(ad, bd, cd)
      call check(cardd(cd) == 1 .and. cd(1) == 3.0_wp, 'interd')
      call diffd(ad, bd, cd)
      call check(cardd(cd) == 2 .and. all(cd(1:2) == [1.0_wp, 5.0_wp]), 'diffd')
      call sdiffd(ad, bd, cd)
      call check(cardd(cd) == 3, 'sdiffd')
      call check(setd(ad, '~', bd) .eqv. .false., 'setd')
      call check(elemd(5.0_wp, ad) .and. ordd(5.0_wp, ad) == 3, 'elemd, ordd')
      call appndd(9.0_wp, ad)
      call removd(3.0_wp, ad)
      call check(cardd(ad) == 3 .and. all(ad(1:3) == [1.0_wp, 5.0_wp, 9.0_wp]), 'appndd, removd')
      call load_c([character(6) :: 'a', 'c', 'e'], ac)
      call load_c([character(6) :: 'c', 'd'], bc)
      call load_c([character(6) :: 'x'], cc)
      call unionc(ac, bc, cc)
      call check(cardc(cc) == 4 .and. sizec(cc) == 10, 'unionc, sizec')
      call interc(ac, bc, cc)
      call check(cardc(cc) == 1 .and. cc(1) == 'c', 'interc')
      call diffc(ac, bc, cc)
      call check(cardc(cc) == 2 .and. cc(1) == 'a' .and. cc(2) == 'e', 'diffc')
      call sdiffc(ac, bc, cc)
      call check(cardc(cc) == 3, 'sdiffc')
      call check(setc(ac, '<>', bc), 'setc')
      call insrtc('b', ac)
      call check(elemc('b', ac) .and. ordc('c', ac) == 3, 'insrtc, elemc, ordc')
   end subroutine test_cells

   !> Windows.
   subroutine test_windows()
      real(wp) :: a(lbcell:10), b(lbcell:10), c(lbcell:10)
      integer(ip) :: wsize, n
      a = 0.0_wp
      a(1:4) = [5.0_wp, 6.0_wp, 1.0_wp, 3.0_wp]
      wsize = 10
      n = 4
      call wnvald(wsize, n, a)
      call check(cardd(a) == 4 .and. all(a(1:4) == [1.0_wp, 3.0_wp, 5.0_wp, 6.0_wp]), 'wnvald')
      call check(wnelmd(2.0_wp, a) .and. wnincd(5.0_wp, 6.0_wp, a), 'wnelmd, wnincd')
      call load_d([0.0_wp, 4.0_wp], b)
      call load_d([real(wp) ::], c)
      call wnintd(a, b, c)
      call check(cardd(c) == 2 .and. c(2) == 3.0_wp, 'wnintd')
      call wnunid(a, b, c)
      call check(cardd(c) == 4 .and. c(1) == 0.0_wp .and. c(2) == 4.0_wp, 'wnunid')
      call check(wnreld(c, '>', a), 'wnreld')
      call wncomd(0.0_wp, 10.0_wp, a, c)
      call check(cardd(c) == 6 .and. c(2) == 1.0_wp .and. c(6) == 10.0_wp, 'wncomd')
      call wnfild(3.0_wp, a)
      call check(cardd(a) == 2 .and. a(2) == 6.0_wp, 'wnfild')
      call wncond(1.0_wp, 1.0_wp, a)
      call check(cardd(a) == 2 .and. a(1) == 2.0_wp .and. a(2) == 5.0_wp, 'wncond')
      call wnextd('R', a)
      call check(a(1) == 5.0_wp .and. a(2) == 5.0_wp, 'wnextd')
   end subroutine test_windows

   !> Arrays.
   subroutine test_arrays()
      character(6) :: c(3), cval
      integer(ip) :: iorder(3), ia(3), loc, n, v(3)
      real(wp) :: da(4), dval
      logical :: la(2)
      c = [character(6) :: 'pear', 'apple', 'fig']
      call orderc(c, 3_ip, iorder)
      call check(all(iorder == [2, 3, 1]), 'orderc')
      call check(bschoc('fig', 3_ip, c, iorder) == 3, 'bschoc')
      call check(lstltc('b', 3_ip, [character(6) :: 'a', 'c', 'e']) == 1 &
                 .and. lstlec('c', 3_ip, [character(6) :: 'a', 'c', 'e']) == 2, 'lstltc, lstlec')
      call maxac(c, 3_ip, cval, loc)
      call check(cval == 'pear' .and. loc == 1, 'maxac')
      call minac(c, 3_ip, cval, loc)
      call check(cval == 'apple' .and. loc == 2, 'minac')
      call reordc(iorder, 3_ip, c)
      call check(c(1) == 'apple' .and. c(3) == 'pear', 'reordc')
      call fillc('z', 3_ip, c)
      call check(all(c == 'z') .and. touchc('xy') == 'x', 'fillc, touchc')
      ia = [30, 10, 20]
      call orderi(ia, 3_ip, iorder)
      call check(all(iorder == [2, 3, 1]) .and. bschoi(20_ip, 3_ip, ia, iorder) == 3, 'orderi, bschoi')
      call reordi(iorder, 3_ip, ia)
      call check(all(ia == [10, 20, 30]) .and. bsrchi(30_ip, 3_ip, ia) == 3, 'reordi, bsrchi')
      call check(lstlei(25_ip, 3_ip, ia) == 2 .and. lstlti(20_ip, 3_ip, ia) == 1 .and. lstcli(24_ip, 3_ip, ia) == 2, &
                 'lstlei, lstlti, lstcli')
      call check(sameai(ia, [10_ip, 20_ip, 30_ip], 3_ip) .and. sumai(ia, 3_ip) == 60, 'sameai, sumai')
      call minai(ia, 3_ip, n, loc)
      call check(n == 10 .and. loc == 1, 'minai')
      v = [2, 3, 1]
      call check(isordv(v, 3_ip), 'isordv')
      n = 3
      ia = [1, 1, 2]
      call rmdupi(n, ia)
      call check(n == 2 .and. ia(1) == 1 .and. ia(2) == 2, 'rmdupi')
      n = 4
      da = [3.0_wp, 1.0_wp, 3.0_wp, 2.0_wp]
      call check(prodad(da, 4_ip) == 18.0_wp .and. sumad(da, 4_ip) == 9.0_wp .and. isrchd(1.0_wp, 4_ip, da) == 2, &
                 'prodad, sumad, isrchd')
      call maxad(da, 4_ip, dval, loc)
      call check(dval == 3.0_wp .and. loc == 1, 'maxad')
      call minad(da, 4_ip, dval, loc)
      call check(dval == 1.0_wp .and. loc == 2, 'minad')
      call rmdupd(n, da)
      call check(n == 3 .and. all(da(1:3) == [1.0_wp, 2.0_wp, 3.0_wp]), 'rmdupd')
      call check(bsrchd(2.0_wp, 3_ip, da) == 2 .and. lstcld(2.2_wp, 3_ip, da) == 2, 'bsrchd, lstcld')
      la = [.true., .false.]
      call check(.not. alltru(la, 2_ip) .and. .not. notru(la, 2_ip) .and. somtru(la, 2_ip) .and. somfls(la, 2_ip) &
                 .and. touchl(.true.), 'alltru, notru, somtru, somfls, touchl')
      iorder(1:2) = [2, 1]
      call reordl(iorder, 2_ip, la)
      call check(.not. la(1) .and. la(2), 'reordl')
   end subroutine test_arrays

   !> Array operations and linked lists.
   subroutine test_array_ops()
      character(6) :: out(3)
      integer(ip) :: a(6), na, nout, iout(3), pool(2, lbpool:4), node, tail, i
      call cyclac([character(6) :: 'a', 'b', 'c'], 3_ip, 'F', 1_ip, out)
      call check(out(1) == 'c' .and. out(2) == 'a', 'cyclac')
      a(1:3) = [1, 2, 3]
      na = 3
      call inslai([9_ip], 1_ip, 2_ip, a, na)
      call check(na == 4 .and. all(a(1:4) == [1, 9, 2, 3]), 'inslai')
      call remlai(1_ip, 1_ip, a, na)
      call check(na == 3 .and. all(a(1:3) == [9, 2, 3]), 'remlai')
      call swapai(1_ip, 1_ip, 2_ip, 2_ip, a)
      call check(all(a(1:3) == [2, 3, 9]), 'swapai')
      call packai(a, [3_ip, 1_ip], 2_ip, 3_ip, nout, iout)
      call check(nout == 2 .and. all(iout(1:2) == [9, 2]), 'packai')
      call lnkini(4_ip, pool)
      tail = 0
      do i = 1, 3
         call lnkan(pool, node)
         call lnkila(tail, node, pool)
         tail = node
      end do
      call check(lnkhl(3_ip, pool) == 1 .and. lnktl(1_ip, pool) == 3 .and. lnknxt(1_ip, pool) == 2, &
                 'lnkini, lnkan, lnkila, lnkhl, lnktl, lnknxt')
   end subroutine test_array_ops

   !> Strings.
   subroutine test_strings()
      character(40) :: out, value, errmsg
      character(10) :: items(3)
      character(30) :: wordsq
      character(10), parameter :: terms(2) = [character(10) :: 'FROM', 'TO']
      integer(ip) :: last, nchar, length, ptr, ntokns, ident(3), beg(3), fin(3)
      logical :: found, error
      call astrip('a-b-c', '-', '-', out)
      call check(out == 'abc', 'astrip')
      call check(bedec('1.5') .and. beint('-3') .and. benum('1e5') .and. beuns('42') .and. .not. beuns('-1'), &
                 'bedec, beint, benum, beuns')
      call cmprss(' ', 1_ip, 'a   b', out)
      call check(out == 'a b', 'cmprss')
      call check(cpos('abc', 'c', 1_ip) == 3 .and. cposr('abca', 'a', 3_ip) == 1 .and. ncpos('aab', 'a', 1_ip) == 3 &
                 .and. ncposr('baa', 'a', 3_ip) == 1 .and. posr('abab', 'ab', 4_ip) == 3, 'cpos, cposr, ncpos, ncposr, posr')
      call dpstr(1.5_wp, 3_ip, out)
      call check(adjustl(out) == '1.50E+00', 'dpstr: ' // out)
      call check(eqchr('a', 'A') .and. nechr('a', 'b') .and. samch('abc', 2_ip, 'xbz', 2_ip) &
                 .and. samchi('abc', 2_ip, 'XBZ', 2_ip) .and. samsub('abcd', 2_ip, 3_ip, 'xbc', 2_ip, 3_ip) &
                 .and. samsbi('abcd', 2_ip, 3_ip, 'XBC', 2_ip, 3_ip), 'eqchr, nechr, samch, samchi, samsub, samsbi')
      call check(esrchc('B', 3_ip, [character(3) :: 'a', 'b', 'c']) == 2, 'esrchc')
      call check(frstnp('a' // achar(1)) == 2 .and. frstpc(' a') == 2 .and. lastpc('ab ') == 2 .and. ltrim('  x') == 3 &
                 .and. nblen(' ab ') == 2, 'frstnp, frstpc, lastpc, ltrim, nblen')
      wordsq = 'FROM 1 TO 2'
      call kxtrct('TO', terms, 2_ip, wordsq, found, out)
      call check(found .and. out == '2' .and. wordsq == 'FROM 1', 'kxtrct')
      items = [character(10) :: 'a', 'b', 'c']
      call lbuild(items, 3_ip, ',', out)
      call check(out == 'a,b,c', 'lbuild')
      call lparse('x,y', ',', 3_ip, length, items)
      call check(length == 2 .and. items(2) == 'y', 'lparse')
      call lx4uns('12a', 1_ip, last, nchar)
      call check(last == 2 .and. nchar == 2, 'lx4uns')
      call lxqstr('"ab"', '"', 1_ip, last, nchar)
      call check(last == 4 .and. nchar == 4, 'lxqstr')
      call check(matchw('abc', 'a*', '*', '%'), 'matchw')
      call check(nbwid(items, 3_ip) == 1 .and. pcwid(items, 0_ip) == 0, 'nbwid, pcwid')
      call parsqs('"ab"', '"', value, length, error, errmsg, ptr)
      call check(.not. error .and. value == 'ab' .and. length == 2, 'parsqs')
      call quote('ab', '[', ']', out)
      call check(out == '[ab]', 'quote')
      call replwd('one two', 2_ip, 'three', out)
      call check(out == 'one three', 'replwd')
      ntokns = 3
      ident = [1, 0, 2]
      beg = [1, 3, 5]
      fin = [2, 3, 6]
      call scanrj([0_ip], 1_ip, ntokns, ident, beg, fin)
      call check(ntokns == 2 .and. all(ident(1:2) == [1, 2]) .and. all(beg(1:2) == [1, 5]) .and. all(fin(1:2) == [2, 6]), &
                 'scanrj')
      call shiftl('abc', 1_ip, '-', out)
      call check(out == 'bc-', 'shiftl')
      call shiftr('abc', 1_ip, '-', out)
      call check(out == '-ab', 'shiftr')
      call sigdgt('1.500', out)
      call check(out == '1.5', 'sigdgt')
      call check(wdindx('one two ', 'two') == 5, 'wdindx')
      call zzinssub('ac', 'b', 2_ip, out)
      call check(out == 'abc', 'zzinssub')
      call zzrepsub('abc', 2_ip, 2_ip, 'XY', out)
      call check(out == 'aXYc', 'zzrepsub')
   end subroutine test_strings

   !> Text routines.
   subroutine test_text()
      character(10) :: out, errmsg
      integer(ip) :: number
      logical :: error
      call cyclec('abc', 'L', 1_ip, out)
      call check(out == 'bca', 'cyclec')
      ! in place (the legacy wrapper copies the input), by a multiple of
      ! the length
      out = 'abc'
      call cyclec(out, 'L', 10_ip, out)
      call check(out == 'abc', 'cyclec in place, by the length')
      call shiftc('abc', 'R', 1_ip, '.', out)
      call check(out == '.ab', 'shiftc')
      call repsub('abc', 2_ip, 2_ip, 'XY', out)
      call check(out == 'aXYc', 'repsub')
      call remsub('abc', 2_ip, 2_ip, out)
      call check(out == 'ac', 'remsub')
      call hx2int('1F', number, error, errmsg)
      call check(.not. error .and. number == 31, 'hx2int')
   end subroutine test_text

end program test_legacy_utilities
