!> The legacy (SPICELIB-style) interface of the EK subsystem: write an EK
!> record by record and by fast load, update and delete records, read it
!> back through the readers and the low-level routines (segment and column
!> descriptors, record trees, pages, entry readers), query it, and write,
!> load and search a type 1 star catalog, and work on the trees and pages
!> of a scratch EK. Each check goes through the
!> wrappers of [[pepper_legacy_ek]] and [[pepper_legacy_ek_storage]], on
!> the default context, with the error action set to RETURN.
program test_legacy_ek

   use pepper_kinds, only: ip, wp
   use pepper_bounds, only: lbcell
   use pepper_inc_eksegdsc, only: sdscsz, ncidx, nridx, rtidx, snoidx
   use pepper_inc_ekcoldsc, only: cdscsz, clsidx
   use pepper_inc_ekattdsc, only: adscsz, atttyp, attsiz
   use pepper_inc_ektype, only: ek_chr => chr, ek_dp => dp, ek_int => int
   use pepper_inc_ekpage, only: pgsizc, pgsizd, pgsizi
   use pepper_legacy_errsys, only: erract, errdev, failed, reset, getmsg
   use pepper_legacy_ek, only: ekbseg, ekinsr, ekappr, ekifld, ekrcec, ekrced, ekrcei, ekaclc, &
      ekacld, ekacli, ekacec, ekaced, ekacei, eklef, ekuef, ekntab, ektnam, ekccnt, ekcii, &
      eksrch, eknelt, ekgc, ekgd, ekgi, ekdelr, ekuced, ekucei, ekucec, ekfind, ekpsel, &
      zzekencd, zzeknres, zzektres, zzeksemc, zzekrd01, zzekrd02, zzekrd03, zzekrd04, zzekrd05, &
      zzekrd06, zzekrd07, zzekrd08, zzekrsc, zzekrsd, zzekrsi, zzekesiz, zzekgcdp, &
      stcc01, stcl01, stcf01, stcg01
   use pepper_legacy_ek_storage, only: ekopn, ekopr, ekopw, ekops, ekcls, ekshdw, ekffld, ekssum, &
      eknseg, zzeksdsc, zzekcdsc, zzekmloc, zzeksinf, zzekstyp, zzekcnam, zzektrsz, zzektrdp, &
      zzektrbs, zzekrp2n, zzekpgch, zzekpgbs, zzekpgpg, zzekpgri, zzekgrs, zzekgrcp, zzekrd09, &
      zzekqini, zzekscan, zzekpars, zzekreqi, zzekqtab, zzekqsel, zzekqcnj, zzekqord, zzekpdec, &
      zzeksz04, zzeksz05, zzeksz06, zzektrit, zzektrin, zzektrdl, zzektr1s, zzektrfr, zzektrap, &
      zzektrls, zzekpgan, zzekpgal, zzekpgfr, zzekpgwi, zzekpgwd, zzekpgrd, zzekpgwc, zzekpgrc, zzekpgst
   use pepper_legacy_das, only: dasfnh
   use pepper_test_kernels, only: delete_file

   implicit none

   character(*), parameter :: file = 'test_legacy_ek.bes'
   character(*), parameter :: catalog = 'test_legacy_ek_stars.bes'
   integer(ip), parameter :: ncols = 7
   character(*), parameter :: cols(ncols) = [character(2) :: 'I', 'D', 'C', 'IA', 'DV', 'CA', 'CV']
   character(*), parameter :: decls(ncols) = [character(70) :: &
      'DATATYPE = INTEGER, INDEXED = TRUE', &
      'DATATYPE = DOUBLE PRECISION, NULLS_OK = TRUE', &
      'DATATYPE = CHARACTER*(8), INDEXED = TRUE', &
      'DATATYPE = INTEGER, SIZE = 2', &
      'DATATYPE = DOUBLE PRECISION, SIZE = VARIABLE, NULLS_OK = TRUE', &
      'DATATYPE = CHARACTER*(4), SIZE = 3', &
      'DATATYPE = CHARACTER*(*)']
   integer :: failures = 0
   character(80) :: setting

   setting = 'RETURN'
   call erract('SET', setting)
   setting = 'NULL'
   call errdev('SET', setting)
   call delete_file(file)
   call delete_file(catalog)

   call write_ek()
   call read_ek()
   call query_ek()
   call low_level_queries()
   call star_catalog()
   call errors()
   call trees_and_pages()

   call delete_file(file)
   call delete_file(catalog)

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_legacy_ek: all checks passed'

contains

   !> Record a failed check.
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
      character(5) :: option
      no_error = .not. failed()
      if (.not. no_error) then
         option = 'LONG'
         call getmsg(option, msg)
         print '(4a)', '   error in ', what, ': ', trim(msg)
         call reset()
      end if
   end function no_error

   !> Check that an error is signaled, and reset it.
   subroutine expect_error(what)
      character(*), intent(in) :: what  !! what was done
      call check(failed(), what)
      call reset()
   end subroutine expect_error

   !> The values of row `id` of table LTAB.
   subroutine row_values(id, ival, dval, dnull, cval, ia, nd, dv, dvnull, ca, cv)
      integer(ip), intent(in) :: id  !! the row
      integer(ip), intent(out) :: ival  !! I
      real(wp), intent(out) :: dval  !! D
      logical, intent(out) :: dnull  !! D is null
      character(*), intent(out) :: cval  !! C
      integer(ip), intent(out) :: ia(2)  !! IA
      integer(ip), intent(out) :: nd  !! the size of DV
      real(wp), intent(out) :: dv(:)  !! DV
      logical, intent(out) :: dvnull  !! DV is null
      character(*), intent(out) :: ca(3)  !! CA
      character(*), intent(out) :: cv  !! CV
      integer(ip) :: k
      ival = 10*id
      dval = id + 0.5_wp
      dnull = id == 2
      write (cval, '(a, i0)') 'NAME', id
      ia = [id, -id]
      nd = id
      dv(1:nd) = [(id + k/4.0_wp, k = 1, nd)]
      dvnull = id == 4
      ca = [character(4) :: 'A', 'BB', 'CCC']
      ca(1) = achar(iachar('A') + id)
      cv = repeat('x', 3*id)
   end subroutine row_values

   !> Add (or update) the entries of a record of table LTAB from row `id`.
   subroutine put_row(handle, segno, recno, id, update)
      integer(ip), intent(in) :: handle  !! the EK
      integer(ip), intent(in) :: segno  !! the segment
      integer(ip), intent(in) :: recno  !! the record
      integer(ip), intent(in) :: id  !! the row
      logical, intent(in) :: update  !! update the entries (else add them)
      integer(ip) :: ival, ia(2), nd, seg, rec, one, two, three
      real(wp) :: dval, dv(8)
      logical :: dnull, dvnull, no
      character(8) :: cval
      character(4) :: ca(3)
      character(40) :: cv
      character(2) :: col
      call row_values(id, ival, dval, dnull, cval, ia, nd, dv, dvnull, ca, cv)
      seg = segno
      rec = recno
      one = 1
      two = 2
      three = 3
      no = .false.
      if (update) then
         col = 'I'
         call ekucei(handle, seg, rec, col, one, [ival], no)
         col = 'D'
         call ekuced(handle, seg, rec, col, one, [dval], dnull)
         col = 'C'
         call ekucec(handle, seg, rec, col, one, [cval], no)
         col = 'IA'
         call ekucei(handle, seg, rec, col, two, ia, no)
         col = 'DV'
         call ekuced(handle, seg, rec, col, nd, dv, dvnull)
         col = 'CA'
         call ekucec(handle, seg, rec, col, three, ca, no)
         col = 'CV'
         call ekucec(handle, seg, rec, col, one, [cv], no)
      else
         col = 'I'
         call ekacei(handle, seg, rec, col, one, [ival], no)
         col = 'D'
         call ekaced(handle, seg, rec, col, one, [dval], dnull)
         col = 'C'
         call ekacec(handle, seg, rec, col, one, [cval], no)
         col = 'IA'
         call ekacei(handle, seg, rec, col, two, ia, no)
         col = 'DV'
         call ekaced(handle, seg, rec, col, nd, dv, dvnull)
         col = 'CA'
         call ekacec(handle, seg, rec, col, three, ca, no)
         col = 'CV'
         call ekacec(handle, seg, rec, col, one, [cv], no)
      end if
   end subroutine put_row

   !> Write the EK: table LTAB record by record (rows 5, 1, 2 and 4 in that
   !> order, after an insertion, a deletion and an update), table LF by
   !> fast load and table FX (fixed-count columns) by fast load.
   subroutine write_ek()
      integer(ip) :: handle, segno, recno, id, ncomch, n, nr, rcptrs(3), wkindx(3), entszs(3)
      character(40) :: name
      character(10) :: tab
      character(2) :: col
      logical :: nlflgs(3)
      name = file
      ncomch = 100
      call ekopn(name, name, ncomch, handle)
      call check(no_error('ekopn'), 'ekopn')
      tab = 'LTAB'
      n = ncols
      call ekbseg(handle, tab, n, cols, decls, segno)
      call check(no_error('ekbseg') .and. segno == 1, 'ekbseg')
      do id = 1, 4
         call ekappr(handle, segno, recno)
         call put_row(handle, segno, recno, id, .false.)
      end do
      call check(no_error('ekappr, ekace*'), 'ekappr and ekace*')
      ! insert row 5 first; delete row 3; rewrite row 1 (as row 1)
      recno = 1
      call ekinsr(handle, segno, recno)
      id = 5
      call put_row(handle, segno, recno, id, .false.)
      recno = 4
      call ekdelr(handle, segno, recno)
      recno = 2
      id = 1
      call put_row(handle, segno, recno, id, .true.)
      call check(no_error('ekinsr, ekdelr, ekuce*'), 'ekinsr, ekdelr and ekuce*')
      ! table LF: fast load
      tab = 'LF'
      n = 3
      nr = 3
      call ekifld(handle, tab, n, nr, [character(2) :: 'FI', 'FD', 'FC'], &
                  [character(70) :: 'DATATYPE = INTEGER, INDEXED = TRUE', &
                   'DATATYPE = DOUBLE PRECISION, INDEXED = TRUE, NULLS_OK = TRUE', &
                   'DATATYPE = CHARACTER*(6), INDEXED = TRUE'], segno, rcptrs)
      entszs = 1
      nlflgs = [.false., .true., .false.]
      col = 'FI'
      call ekacli(handle, segno, col, [3_ip, 1_ip, 2_ip], entszs, nlflgs, rcptrs, wkindx)
      col = 'FD'
      ! (one value per row, the value of a null entry ignored)
      call ekacld(handle, segno, col, [3.5_wp, 0.0_wp, 2.5_wp], entszs, nlflgs, rcptrs, wkindx)
      col = 'FC'
      call ekaclc(handle, segno, col, [character(6) :: 'three', 'one', 'two'], entszs, nlflgs, rcptrs, &
                  wkindx)
      call ekffld(handle, segno, rcptrs)
      call check(no_error('LF fast load') .and. segno == 2, 'fast load of LF')
      ! table FX: fixed-count columns
      tab = 'FX'
      call ekifld(handle, tab, n, nr, [character(2) :: 'XI', 'XD', 'XC'], &
                  [character(70) :: 'DATATYPE = INTEGER, FIXED_COUNT = TRUE, NULLS_OK = TRUE', &
                   'DATATYPE = DOUBLE PRECISION, FIXED_COUNT = TRUE', &
                   'DATATYPE = CHARACTER*(5), FIXED_COUNT = TRUE, NULLS_OK = TRUE'], segno, rcptrs)
      nlflgs = [.false., .true., .false.]
      col = 'XI'
      call ekacli(handle, segno, col, [7_ip, 0_ip, 9_ip], entszs, nlflgs, rcptrs, wkindx)
      nlflgs = .false.
      col = 'XD'
      call ekacld(handle, segno, col, [7.5_wp, 8.5_wp, 9.5_wp], entszs, nlflgs, rcptrs, wkindx)
      nlflgs = [.true., .false., .false.]
      col = 'XC'
      call ekaclc(handle, segno, col, [character(5) :: ' ', 'eight', 'nine'], entszs, nlflgs, rcptrs, wkindx)
      call ekffld(handle, segno, rcptrs)
      call check(no_error('FX fast load') .and. segno == 3, 'fast load of FX')
      call ekcls(handle)
      call check(no_error('ekcls'), 'ekcls')
   end subroutine write_ek

   !> Read the EK back: the summaries, the readers (EKRCE*) and the
   !> low-level routines on the descriptors of each segment.
   subroutine read_ek()
      integer(ip), parameter :: rows(4) = [5, 1, 2, 4]
      integer(ip) :: handle, seg, rec, id, nvals, ivals(8), j, nrows, nc, sizes(10), strlns(10)
      integer(ip) :: ival, ia(2), nd, segdsc(sdscsz), coldsc(cdscsz), cdscrs(cdscsz, 10), recptr
      integer(ip) :: p, base, cvlen, beg, last, datptr, status, pagei(256), elt, typ, addr
      real(wp) :: dval, dv(8), dvals(8)
      logical :: dnull, dvnull, isnull, indexd(10), nullok(10), isshad, found, ok
      character(8) :: cval
      character(4) :: ca(3)
      character(40) :: cv, cvals(3), name
      character(64) :: tabnam, cnames(10), column
      character(4) :: dtypes(10)
      character(2) :: col
      name = file
      call ekopr(name, handle)
      call check(no_error('ekopr') .and. eknseg(handle) == 3, 'ekopr and eknseg')
      call ekshdw(handle, isshad)
      call check(.not. isshad, 'ekshdw')
      seg = 1
      call ekssum(handle, seg, tabnam, nrows, nc, cnames, dtypes, sizes, strlns, indexd, nullok)
      call check(no_error('ekssum') .and. tabnam == 'LTAB' .and. nrows == 4 .and. nc == ncols .and. &
                 all(cnames(:ncols) == cols) .and. dtypes(2) == 'DP' .and. sizes(4) == 2 .and. &
                 sizes(5) == -1 .and. strlns(3) == 8 .and. strlns(7) == -1 .and. indexd(1) .and. &
                 .not. indexd(2) .and. nullok(2) .and. .not. nullok(1), 'ekssum of LT')
      ! the readers, record by record
      ok = .true.
      do rec = 1, 4
         id = rows(rec)
         call row_values(id, ival, dval, dnull, cval, ia, nd, dv, dvnull, ca, cv)
         col = 'I'
         call ekrcei(handle, seg, rec, col, nvals, ivals, isnull)
         ok = ok .and. nvals == 1 .and. ivals(1) == ival .and. .not. isnull
         col = 'D'
         call ekrced(handle, seg, rec, col, nvals, dvals, isnull)
         ok = ok .and. isnull .eqv. dnull
         if (.not. dnull) ok = ok .and. dvals(1) == dval
         col = 'C'
         call ekrcec(handle, seg, rec, col, nvals, cvals, isnull)
         ok = ok .and. cvals(1) == cval
         col = 'IA'
         call ekrcei(handle, seg, rec, col, nvals, ivals, isnull)
         ok = ok .and. nvals == 2 .and. all(ivals(:2) == ia)
         col = 'DV'
         call ekrced(handle, seg, rec, col, nvals, dvals, isnull)
         ok = ok .and. isnull .eqv. dvnull
         if (.not. dvnull) ok = ok .and. nvals == nd .and. all(dvals(:nd) == dv(:nd))
         col = 'CA'
         call ekrcec(handle, seg, rec, col, nvals, cvals, isnull)
         ok = ok .and. nvals == 3 .and. all(cvals == ca)
         col = 'CV'
         call ekrcec(handle, seg, rec, col, nvals, cvals, isnull)
         ok = ok .and. cvals(1) == cv
      end do
      call check(no_error('ekrce*') .and. ok, 'ekrce* on LT')
      ! descriptors and the record tree
      call zzeksdsc(handle, seg, segdsc)
      call check(segdsc(ncidx) == ncols .and. segdsc(nridx) == 4 .and. segdsc(snoidx) == 1, 'zzeksdsc')
      call zzekmloc(handle, seg, p, base)
      call check(no_error('zzekmloc') .and. p > 0, 'zzekmloc')
      call zzeksinf(handle, seg, tabnam, segdsc, cnames, cdscrs)
      call check(no_error('zzeksinf') .and. tabnam == 'LTAB' .and. all(cnames(:ncols) == cols), 'zzeksinf')
      nc = ncols
      call check(zzekstyp(nc, cdscrs) == 1, 'zzekstyp of LT')
      call check(zzektrsz(handle, segdsc(rtidx)) == 4, 'zzektrsz')
      call check(zzektrbs(1_ip) > 0, 'zzektrbs')
      ok = .true.
      do rec = 1, 4
         call zzektrdp(handle, segdsc(rtidx), rec, recptr)
         ok = ok .and. zzekrp2n(handle, seg, recptr) == rec
         call zzekgrs(handle, recptr, status)
         id = rows(rec)
         call row_values(id, ival, dval, dnull, cval, ia, nd, dv, dvnull, ca, cv)
         do j = 1, ncols
            column = cols(j)
            call zzekcdsc(handle, segdsc, column, coldsc)
            call zzekcnam(handle, coldsc, column)
            ok = ok .and. column == cols(j)
            call zzekgcdp(handle, segdsc, coldsc, recptr, datptr)
            elt = 1
            select case (coldsc(clsidx))
            case (1)
               call zzekrd01(handle, segdsc, coldsc, recptr, ivals(1), isnull)
               ok = ok .and. ivals(1) == ival
               call zzekrsi(handle, segdsc, coldsc, recptr, elt, ivals(1), isnull, found)
               ok = ok .and. found .and. ivals(1) == ival
            case (2)
               call zzekrd02(handle, segdsc, coldsc, recptr, dvals(1), isnull)
               ok = ok .and. (isnull .eqv. dnull)
               call zzekrsd(handle, segdsc, coldsc, recptr, elt, dvals(1), isnull, found)
               ok = ok .and. found .and. (isnull .eqv. dnull)
            case (3)
               call zzekrd03(handle, segdsc, coldsc, recptr, cvlen, cvals(1), isnull)
               if (j == 3) ok = ok .and. cvals(1) == cval
               if (j == 7) ok = ok .and. cvals(1) == cv .and. cvlen == 3*id
               call zzekrsc(handle, segdsc, coldsc, recptr, elt, cvlen, cvals(1), isnull, found)
               ok = ok .and. found
            case (4)
               beg = 1
               last = 2
               call zzekrd04(handle, segdsc, coldsc, recptr, beg, last, ivals, isnull, found)
               ok = ok .and. found .and. all(ivals(:2) == ia)
               ok = ok .and. zzeksz04(handle, segdsc, coldsc, recptr) == 2
               ok = ok .and. zzekesiz(handle, segdsc, coldsc, recptr) == 2
               elt = 2
               call zzekrsi(handle, segdsc, coldsc, recptr, elt, ivals(1), isnull, found)
               ok = ok .and. found .and. ivals(1) == -id
            case (5)
               if (.not. dvnull) then
                  beg = 1
                  last = nd
                  call zzekrd05(handle, segdsc, coldsc, recptr, beg, last, dvals, isnull, found)
                  ok = ok .and. found .and. all(dvals(:nd) == dv(:nd))
                  ok = ok .and. zzeksz05(handle, segdsc, coldsc, recptr) == nd
                  elt = nd
                  call zzekrsd(handle, segdsc, coldsc, recptr, elt, dvals(1), isnull, found)
                  ok = ok .and. found .and. dvals(1) == dv(nd)
               end if
            case (6)
               beg = 2
               last = 3
               call zzekrd06(handle, segdsc, coldsc, recptr, beg, last, cvals, isnull, found)
               ok = ok .and. found .and. cvals(1) == ca(2) .and. cvals(2) == ca(3)
               ok = ok .and. zzeksz06(handle, segdsc, coldsc, recptr) == 3
               elt = 3
               call zzekrsc(handle, segdsc, coldsc, recptr, elt, cvlen, cvals(1), isnull, found)
               ok = ok .and. found .and. cvals(1) == ca(3)
            end select
         end do
      end do
      call check(no_error('LT low-level reads') .and. ok, 'low-level reads of LT')
      ! pages
      typ = ek_int
      call zzekpgbs(typ, p, base)
      addr = base + 1
      call zzekpgpg(typ, addr, p, base)
      call zzekpgri(handle, p, pagei)
      call check(no_error('pages') .and. base + 1 == addr, 'zzekpgbs, zzekpgpg and zzekpgri')
      name = 'READ'
      call zzekpgch(handle, name)
      call check(no_error('zzekpgch READ'), 'zzekpgch: READ access')
      name = 'WRITE'
      call zzekpgch(handle, name)
      call expect_error('zzekpgch: WRITE access to a file open for reading')
      ! the fixed-count segment
      seg = 3
      call zzeksdsc(handle, seg, segdsc)
      call zzeksinf(handle, seg, tabnam, segdsc, cnames, cdscrs)
      nc = 3
      call check(zzekstyp(nc, cdscrs) == 2, 'zzekstyp of FX')
      ok = .true.
      ! (in a fixed-count segment, the record pointer is the record number)
      do rec = 1, 3
         column = 'XI'
         call zzekcdsc(handle, segdsc, column, coldsc)
         call zzekrd07(handle, segdsc, coldsc, rec, ival, isnull)
         ok = ok .and. (isnull .eqv. rec == 2)
         if (rec /= 2) ok = ok .and. ival == 6 + rec
         column = 'XD'
         call zzekcdsc(handle, segdsc, column, coldsc)
         call zzekrd08(handle, segdsc, coldsc, rec, dval, isnull)
         ok = ok .and. dval == 6.5_wp + rec
         column = 'XC'
         call zzekcdsc(handle, segdsc, column, coldsc)
         call zzekrd09(handle, segdsc, coldsc, rec, cvlen, cval, isnull)
         ok = ok .and. (isnull .eqv. rec == 1)
         if (rec == 3) ok = ok .and. cval == 'nine'
      end do
      call check(no_error('FX reads') .and. ok, 'reads of FX')
      call ekcls(handle)
      call check(no_error('ekcls'), 'ekcls after reading')
   end subroutine read_ek

   !> Load the EK and query it: the table summaries, EKFIND, EKPSEL and
   !> the fetch routines.
   subroutine query_ek()
      integer(ip) :: handle, n, cc, idx, nmrows, row, nelt, ival, xbegs(4), xends(4), sel, elt
      integer(ip) :: attdsc(adscsz)
      real(wp) :: dval
      logical :: error, null, found
      character(256) :: errmsg, query
      character(40) :: name, cval
      character(32) :: table, column, tabs(4), scols(4)
      character(4) :: xtypes(4), xclass(4)
      name = file
      call eklef(name, handle)
      call check(no_error('eklef'), 'eklef')
      call ekntab(n)
      call check(n == 3, 'ekntab')
      idx = 2
      call ektnam(idx, table)
      call check(table == 'LF', 'ektnam')
      table = 'LTAB'
      call ekccnt(table, cc)
      call check(cc == ncols, 'ekccnt')
      idx = 4
      call ekcii(table, idx, column, attdsc)
      call check(no_error('ekcii') .and. column == 'IA' .and. attdsc(atttyp) == ek_int .and. &
                 attdsc(attsiz) == 2, 'ekcii')
      query = 'SELECT I, D, C, DV FROM LTAB WHERE I >= 20 ORDER BY C DESC'
      call ekfind(query, nmrows, error, errmsg)
      call check(.not. error .and. nmrows == 3, 'ekfind')
      if (nmrows == 3) then
         sel = 1
         row = 1
         elt = 1
         call ekgi(sel, row, elt, ival, null, found)
         call check(found .and. ival == 50, 'ekgi')
         sel = 2
         row = 3
         call ekgd(sel, row, elt, dval, null, found)
         call check(found .and. null, 'ekgd: a null value')
         sel = 3
         row = 2
         call ekgc(sel, row, elt, cval, null, found)
         call check(found .and. cval == 'NAME4', 'ekgc')
         sel = 4
         row = 2
         call eknelt(sel, row, nelt)
         call check(nelt == 1, 'eknelt: a null entry')
         row = 1
         call eknelt(sel, row, nelt)
         call check(nelt == 5, 'eknelt')
      end if
      query = 'SELECT L.FC, T.I FROM LF L, LTAB T WHERE L.FI < T.I'
      call ekpsel(query, n, xbegs, xends, xtypes, xclass, tabs, scols, error, errmsg)
      call check(.not. error .and. n == 2 .and. xtypes(1) == 'CHR' .and. xtypes(2) == 'INT' .and. &
                 tabs(1) == 'LF' .and. scols(2) == 'I' .and. xclass(1) == 'COL', 'ekpsel')
      query = 'SELECT L.FC, T.C FROM LF L, LTAB T WHERE L.FD < T.D ORDER BY L.FC'
      call ekfind(query, nmrows, error, errmsg)
      call check(.not. error .and. nmrows == 7, 'ekfind: a join')
      query = 'SELECT FC FROM LF WHERE FC LIKE "t*" ORDER BY FI'
      call ekfind(query, nmrows, error, errmsg)
      call check(.not. error .and. nmrows == 2, 'ekfind: LIKE')
      query = 'SELECT FC FROM NOSUCH'
      call ekfind(query, nmrows, error, errmsg)
      call check(error, 'ekfind: no such table')
      call ekuef(handle)
      call check(no_error('ekuef'), 'ekuef')
   end subroutine query_ek

   !> The steps of EKFIND one by one: initialize, scan, parse, resolve
   !> names and times, check semantics, read the encoded query back and
   !> search; then the same through ZZEKENCD and EKSRCH.
   subroutine low_level_queries()
      integer(ip), parameter :: room = 200
      integer(ip) :: handle, isize, dsize, ntoken, tokens(room), lxbegs(room), lxends(room), values(room)
      integer(ip) :: chbegs(room), chends(room), eqryi(lbcell:2000), errptr, value, n, lxbeg, lxend
      integer(ip) :: tabidx, colidx, sense, cnjsiz, nmrows, pardsc(10)
      real(wp) :: numvls(room), eqryd(room)
      logical :: error
      character(room) :: chrbuf
      character(2000) :: eqryc
      character(256) :: errmsg, query, name
      character(32) :: table, alias, column
      name = file
      call eklef(name, handle)
      query = 'SELECT T.I, D FROM LTAB T WHERE I > 10 AND C <> "x" OR I = 50 ORDER BY T.C DESC'
      isize = 2000
      dsize = room
      call zzekqini(isize, dsize, eqryi, eqryc, eqryd)
      isize = room
      call zzekscan(query, isize, isize, ntoken, tokens, lxbegs, lxends, values, numvls, chrbuf, chbegs, &
                    chends, error, errmsg)
      call check(.not. error .and. ntoken > 10, 'zzekscan')
      call zzekpars(query, ntoken, lxbegs, lxends, tokens, values, numvls, chrbuf, chbegs, chends, eqryi, &
                    eqryc, eqryd, error, errmsg)
      if (error) print '(2a)', '   zzekpars: ', trim(errmsg)
      call check(.not. error, 'zzekpars')
      call zzeknres(query, eqryi, eqryc, error, errmsg, errptr)
      call check(.not. error, 'zzeknres')
      call zzektres(query, eqryi, eqryc, eqryd, error, errmsg, errptr)
      call check(.not. error, 'zzektres')
      call zzeksemc(query, eqryi, eqryc, error, errmsg, errptr)
      call check(.not. error .and. no_error('query steps'), 'zzeksemc')
      name = 'NUM_TABLES'
      call zzekreqi(eqryi, name, value)
      call check(value == 1, 'zzekreqi: NTABS')
      n = 1
      call zzekqtab(eqryi, eqryc, n, table, alias)
      call check(table == 'LTAB' .and. alias == 'T', 'zzekqtab')
      n = 2
      call zzekqsel(eqryi, eqryc, n, lxbeg, lxend, table, tabidx, column, colidx)
      call check(column == 'D' .and. lxbeg > 0 .and. lxend == lxbeg, 'zzekqsel')
      n = 1
      call zzekqcnj(eqryi, n, cnjsiz)
      call check(cnjsiz == 2, 'zzekqcnj')
      call zzekqord(eqryi, eqryc, n, table, tabidx, column, colidx, sense)
      call check(column == 'C' .and. no_error('zzekq*'), 'zzekqord')
      call eksrch(eqryi, eqryc, eqryd, nmrows, error, errmsg)
      call check(.not. error .and. nmrows == 3 .and. no_error('eksrch'), 'eksrch')
      ! the same through ZZEKENCD
      eqryi(lbcell:0) = 0
      eqryi(-1) = 2000
      call zzekencd(query, eqryi, eqryc, eqryd, error, errmsg, errptr)
      call check(.not. error .and. no_error('zzekencd'), 'zzekencd')
      call eksrch(eqryi, eqryc, eqryd, nmrows, error, errmsg)
      call check(.not. error .and. nmrows == 3, 'eksrch after zzekencd')
      query = 'SELECT I FROM LTAB WHERE NOSUCH = 1'
      call zzekencd(query, eqryi, eqryc, eqryd, error, errmsg, errptr)
      call check(error, 'zzekencd: no such column')
      call reset()
      ! a declaration
      query = 'DATATYPE = CHARACTER*(12), SIZE = 3, NULLS_OK = TRUE'
      call zzekpdec(query, pardsc)
      call check(no_error('zzekpdec') .and. pardsc(2) == ek_chr .and. pardsc(3) == 12 .and. &
                 pardsc(4) == 3, 'zzekpdec')
      call ekuef(handle)
      call check(no_error('ekuef'), 'unload after the query steps')
   end subroutine low_level_queries

   !> A type 1 star catalog: write it, check it, load it, search it and
   !> fetch the stars found.
   subroutine star_catalog()
      integer(ip), parameter :: nstar = 5
      real(wp), parameter :: rpd = acos(-1.0_wp)/180
      character(*), parameter :: names(7) = [character(16) :: 'CATALOG_NUMBER', 'RA', 'DEC', 'RA_SIGMA', &
         'DEC_SIGMA', 'VISUAL_MAGNITUDE', 'SPECTRAL_TYPE']
      real(wp), parameter :: ra(nstar) = [10.0_wp, 20.0_wp, 30.0_wp, 350.0_wp, 5.0_wp]
      real(wp), parameter :: dec(nstar) = [1.0_wp, -2.0_wp, 3.0_wp, 0.5_wp, 40.0_wp]
      integer(ip) :: handle, segno, n, nr, i, rcptrs(nstar), wkindx(nstar), entszs(nstar), nstars, catnum
      integer(ip) :: istar
      logical :: nlflgs(nstar), istyp1
      character(64) :: name, tabnam, sptype
      character(256) :: errmsg
      character(16) :: column
      real(wp) :: west, east, south, north, r, d, rs, ds, vmag
      name = catalog
      n = 100
      call ekopn(name, name, n, handle)
      tabnam = 'STARS'
      n = 7
      nr = nstar
      call ekifld(handle, tabnam, n, nr, names, &
                  [character(40) :: 'DATATYPE = INTEGER', 'DATATYPE = DOUBLE PRECISION', &
                   'DATATYPE = DOUBLE PRECISION', 'DATATYPE = DOUBLE PRECISION', &
                   'DATATYPE = DOUBLE PRECISION', 'DATATYPE = DOUBLE PRECISION', &
                   'DATATYPE = CHARACTER*(4)'], segno, rcptrs)
      entszs = 1
      nlflgs = .false.
      column = names(1)
      call ekacli(handle, segno, column, [(100 + i, i = 1, nstar)], entszs, nlflgs, rcptrs, wkindx)
      column = names(2)
      call ekacld(handle, segno, column, ra, entszs, nlflgs, rcptrs, wkindx)
      column = names(3)
      call ekacld(handle, segno, column, dec, entszs, nlflgs, rcptrs, wkindx)
      column = names(4)
      call ekacld(handle, segno, column, [(0.01_wp*i, i = 1, nstar)], entszs, nlflgs, rcptrs, wkindx)
      column = names(5)
      call ekacld(handle, segno, column, [(0.02_wp*i, i = 1, nstar)], entszs, nlflgs, rcptrs, wkindx)
      column = names(6)
      call ekacld(handle, segno, column, [(1.0_wp*i, i = 1, nstar)], entszs, nlflgs, rcptrs, wkindx)
      column = names(7)
      call ekaclc(handle, segno, column, [character(4) :: 'A0', 'B1', 'G2', 'K3', 'M4'], entszs, nlflgs, &
                  rcptrs, wkindx)
      call ekffld(handle, segno, rcptrs)
      call ekcls(handle)
      call check(no_error('write the catalog'), 'write the star catalog')
      call stcc01(name, tabnam, istyp1, errmsg)
      call check(no_error('stcc01') .and. istyp1 .and. tabnam == 'STARS', 'stcc01')
      call stcl01(name, tabnam, handle)
      call check(no_error('stcl01') .and. tabnam == 'STARS', 'stcl01')
      ! a box from RA 5 to 25 degrees, DEC -5 to 5: stars 1 and 2
      west = 5*rpd
      east = 25*rpd
      south = -5*rpd
      north = 5*rpd
      call stcf01(tabnam, west, east, south, north, nstars)
      call check(no_error('stcf01') .and. nstars == 2, 'stcf01')
      istar = 2
      call stcg01(istar, r, d, rs, ds, catnum, sptype, vmag)
      call check(no_error('stcg01') .and. abs(r - ra(catnum - 100)*rpd) < 1.0e-12_wp .and. &
                 abs(d - dec(catnum - 100)*rpd) < 1.0e-12_wp .and. vmag == catnum - 100, 'stcg01')
      ! across RA 0: stars 4 (RA 350) and 1 (RA 10)
      west = 340*rpd
      east = 15*rpd
      call stcf01(tabnam, west, east, south, north, nstars)
      call check(no_error('stcf01 across 0') .and. nstars == 2, 'stcf01 across RA 0')
      call ekuef(handle)
      ! not a star catalog
      name = file
      call stcc01(name, tabnam, istyp1, errmsg)
      call check(no_error('stcc01 LTAB') .and. .not. istyp1 .and. errmsg /= ' ', 'stcc01: not a catalog')
      ! STCC01 closes the file it opened (SPICELIB left it open when the
      ! file was not a catalog): no handle is attached to the file
      call dasfnh(name, handle)
      call check(failed(), 'stcc01: the file closed after "not a catalog"')
      call reset()
   end subroutine star_catalog

   !> Errors through the legacy interface (the error action is RETURN).
   subroutine errors()
      integer(ip) :: handle, h2, seg, rec, nvals, ivals(4), segdsc(sdscsz), recptr, ptr
      logical :: isnull
      character(40) :: name
      character(2) :: col
      name = 'test_legacy_ek_none.bes'
      call ekopr(name, handle)
      call expect_error('ekopr: no such file')
      call ekopw(name, handle)
      call expect_error('ekopw: no such file')
      name = file
      call ekopr(name, handle)
      seg = 1
      rec = 1
      call ekappr(handle, seg, rec)
      call expect_error('ekappr: a file open for reading')
      col = 'D'
      call ekrcei(handle, seg, rec, col, nvals, ivals, isnull)
      call expect_error('ekrcei: a double precision column')
      call ekcls(handle)
      ! a scratch EK
      call ekops(h2)
      call check(no_error('ekops'), 'ekops')
      name = 'S'
      nvals = 1
      call ekbseg(h2, name, nvals, ['A'], ['DATATYPE = INTEGER'], seg)
      call ekappr(h2, seg, rec)
      col = 'A'
      call ekacei(h2, seg, rec, col, nvals, [4_ip], .false.)
      call ekrcei(h2, seg, rec, col, nvals, ivals, isnull)
      call zzeksdsc(h2, seg, segdsc)
      call zzektrdp(h2, segdsc(rtidx), rec, recptr)
      call zzekgrcp(h2, recptr, ptr)
      call check(no_error('zzekgrcp'), 'zzekgrcp')
      call check(no_error('scratch EK') .and. ivals(1) == 4, 'a scratch EK')
      call ekcls(h2)
      call check(no_error('ekcls scratch'), 'close the scratch EK')
   end subroutine errors

   !> Trees and pages of a scratch EK through the legacy wrappers.
   subroutine trees_and_pages()
      integer(ip) :: handle, tree, key, value, i, n, ptr, p, base, typ, nfree0, nfree1
      integer(ip) :: values(100), pagei(pgsizi), backi(pgsizi)
      real(wp) :: paged(pgsizd), backd(pgsizd)
      character(pgsizc) :: pagec, backc
      character(16) :: stat
      logical :: ok
      call ekops(handle)
      ! a tree: one-shot load, append, insert, delete, search, free
      call zzektrit(handle, tree)
      values = [(10*i, i = 1, 100)]
      n = 100
      call zzektr1s(handle, tree, n, values)
      value = 1010
      call zzektrap(handle, tree, value, key)
      call check(key == 101, 'zzektrap')
      key = 1
      value = 5
      call zzektrin(handle, tree, key, value)
      key = 50
      call zzektrdl(handle, tree, key)
      call check(zzektrsz(handle, tree) == 101, 'zzektrsz after the changes')
      key = 2
      call zzektrdp(handle, tree, key, ptr)
      call check(ptr == 10, 'zzektrdp')
      value = 1010
      call check(zzektrls(handle, tree, value) == 101, 'zzektrls')
      call zzektrfr(handle, tree)
      call check(no_error('trees'), 'tree operations')
      ! pages of each type
      stat = 'N_I_FREE'
      call zzekpgst(handle, stat, nfree0)
      typ = ek_int
      call zzekpgan(handle, typ, p, base)
      pagei = [(i, i = 1, pgsizi)]
      call zzekpgwi(handle, p, pagei)
      call zzekpgri(handle, p, backi)
      ok = all(backi == pagei)
      call zzekpgfr(handle, typ, p)
      call zzekpgst(handle, stat, nfree1)
      ok = ok .and. nfree1 == nfree0 + 1
      call zzekpgal(handle, typ, p, base)
      typ = ek_dp
      call zzekpgal(handle, typ, p, base)
      paged = [(i/8.0_wp, i = 1, pgsizd)]
      call zzekpgwd(handle, p, paged)
      call zzekpgrd(handle, p, backd)
      ok = ok .and. all(backd == paged)
      typ = ek_chr
      call zzekpgal(handle, typ, p, base)
      pagec = repeat('legacy ', pgsizc/7)
      call zzekpgwc(handle, p, pagec)
      call zzekpgrc(handle, p, backc)
      ok = ok .and. backc == pagec
      call check(no_error('pages') .and. ok, 'page operations')
      call ekcls(handle)
      call check(no_error('ekcls'), 'close the scratch EK of trees and pages')
   end subroutine trees_and_pages

end program test_legacy_ek
