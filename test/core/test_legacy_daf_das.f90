!> The legacy interface of DAF and DAS (SPICELIB's names and arguments,
!> on the legacy context): every routine of [[pepper_legacy_daf]] and
!> [[pepper_legacy_das]] once, in round trips whose results are checked.
program test_legacy_daf_das

   use, intrinsic :: iso_fortran_env, only: int64
   use pepper_kinds, only: ip, wp
   use pepper_bounds, only: lbcell
   use pepper_legacy

   implicit none

   character(*), parameter :: daf1 = 'test_legacy_1.daf'  !! a DAF
   character(*), parameter :: daf2 = 'test_legacy_2.daf'  !! another DAF
   character(*), parameter :: das1 = 'test_legacy_1.das'  !! a DAS
   character(*), parameter :: das2 = 'test_legacy_2.das'  !! another DAS
   character(*), parameter :: txt = 'test_legacy.txt'  !! a text file
   character(*), parameter :: raw = 'test_legacy.bin'  !! a direct-access file
   integer :: failures = 0
   character(80) :: setting

   call remove_all()
   setting = 'RETURN'
   call erract('SET', setting)
   setting = 'NONE'
   call errprt('SET', setting)

   call test_daf_write()
   call test_daf_read()
   call test_daf_update()
   call test_daf_text()
   call test_encoding()
   call test_file_records()
   call test_das_write()
   call test_das_read()
   call test_das_comments()
   call test_das_other()
   call test_das_text()

   call remove_all()
   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_legacy_daf_das: all checks passed'

contains

   !> Count and report a failed check (and an error, which is cleared).
   subroutine check(ok, what)
      logical, intent(in) :: ok  !! the check passed
      character(*), intent(in) :: what  !! what was checked
      character(1840) :: msg
      if (.not. ok .or. failed()) then
         failures = failures + 1
         print '(2a)', 'FAILED: ', what
         if (failed()) then
            call getmsg('LONG', msg)
            print '(2a)', '   ', trim(msg)
            call reset()
         end if
      end if
   end subroutine check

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
      call remove(das1)
      call remove(das2)
      call remove(txt)
      call remove(raw)
   end subroutine remove_all

   !> The data of array `k` of the test DAF.
   pure function array_data(k) result(d)
      integer(ip), intent(in) :: k  !! the array number
      real(wp) :: d(200)  !! its data
      integer :: i
      d = [(100.0_wp*k + i/8.0_wp, i = 1, 200)]
   end function array_data

   !> DAFONW, DAFBNA, DAFADA, DAFCAD, DAFENA, DAFPS, DAFCLS: two arrays;
   !> DAFOPN: a DAF the old way.
   subroutine test_daf_write()
      integer(ip) :: h, k
      real(wp) :: sum(3), d(200)
      call dafonw(daf1, 'TEST', 1_ip, 3_ip, 'legacy DAF', 0_ip, h)
      do k = 1, 2
         call dafps(1_ip, 3_ip, [real(k, wp)], [k, 0_ip, 0_ip], sum)
         call dafbna(h, sum, 'ARRAY')
         d = array_data(k)
         call dafada(d, 100_ip)
         call dafcad(h)
         call dafada(d(101:), 100_ip)
         call dafena()
      end do
      call dafcls(h)
      call check(.true., 'dafonw, dafbna, dafada, dafcad, dafena, dafcls')
      call dafopn(daf2, 1_ip, 3_ip, 'legacy DAF, old', 0_ip, h)
      call dafps(1_ip, 3_ip, [9.0_wp], [9_ip, 0_ip, 0_ip], sum)
      call dafbna(h, sum, 'OLD')
      d = array_data(9_ip)
      call dafada(d, 10_ip)
      call dafena()
      call dafcls(h)
      call check(.true., 'dafopn')
   end subroutine test_daf_write

   !> The reading routines of DAF on the test DAF.
   subroutine test_daf_read()
      integer(ip) :: h, h2, unit, nd, ni, ic(3), fward, bward, free, reads, reqs, addr, recno, wordno
      integer(ip) :: fhset(lbcell:10)
      real(wp) :: sum(3), dc(1), d(200), rec(128), rec2(128)
      character(60) :: ifname
      character(8) :: idword
      character(255) :: fname
      character(40) :: name
      character(1000) :: crec
      logical :: found, ok
      call dafopr(daf1, h)
      call dafhsf(h, nd, ni)
      call check(nd == 1 .and. ni == 3, 'dafhsf')
      call dafhlu(h, unit)
      call dafluh(unit, h2)
      call check(h2 == h, 'dafhlu, dafluh')
      call dafhfn(h, fname)
      call daffnh(fname, h2)
      call check(fname == daf1 .and. h2 == h, 'dafhfn, daffnh')
      call ssizei(10_ip, fhset)
      call dafhof(fhset)
      call check(cardi(fhset) == 1 .and. fhset(1) == h, 'dafhof')
      call dafsih(h, 'READ')
      call check(.true., 'dafsih')
      ! a forward search, then a backward one; DAFCS, DAFGH
      call dafbfs(h)
      call daffna(found)
      call dafgs(sum)
      call dafgn(name)
      call dafus(sum, 1_ip, 3_ip, dc, ic)
      call check(found .and. dc(1) == 1.0_wp .and. name == 'ARRAY' .and. ic(1) == 1, &
                 'dafbfs, daffna, dafgs, dafgn, dafus')
      call dafgda(h, ic(2), ic(3), d)
      call check(all(d == array_data(1_ip)), 'dafgda')
      d = 0.0_wp
      call dafrda(h, ic(2), ic(3), d)
      call check(all(d == array_data(1_ip)), 'dafrda')
      call dafgh(h2)
      call check(h2 == h, 'dafgh')
      call dafbbs(h)
      call daffpa(found)
      call dafgs(sum)
      call dafus(sum, 1_ip, 3_ip, dc, ic)
      call check(found .and. ic(1) == 2, 'dafbbs, daffpa')
      call dafcs(h)
      call daffpa(found)
      call check(found, 'dafcs')
      ! records
      call dafarw(ic(2), recno, wordno)
      call dafrwa(recno, wordno, addr)
      call check(addr == ic(2), 'dafarw, dafrwa')
      call dafgdr(h, recno, 1_ip, 128_ip, rec, found)
      call check(found, 'dafgdr')
      call dafgsr(h, 2_ip, 1_ip, 128_ip, rec2, found)
      call check(found .and. nint(rec2(3)) == 2, 'dafgsr: two arrays in the summary record')
      call dafrdr(h, recno, 1_ip, 128_ip, rec2, found)
      call check(found .and. all(rec2 == rec), 'dafrdr')
      call zzdafgdr(h, recno, rec2, found)
      call check(found .and. all(rec2 == rec), 'zzdafgdr')
      call zzdafgsr(h, 2_ip, 1_ip, 3_ip, rec2, found)
      call check(found .and. nint(rec2(3)) == 2, 'zzdafgsr')
      call zzdafgfr(h, idword, nd, ni, ifname, fward, bward, free, found)
      call check(found .and. idword == 'DAF/TEST' .and. ifname == 'legacy DAF', 'zzdafgfr')
      call dafrfr(h, nd, ni, ifname, fward, bward, free)
      call check(fward == 2 .and. ifname == 'legacy DAF', 'dafrfr')
      call dafrcr(h, 3_ip, crec)
      call check(crec(1:5) == 'ARRAY', 'dafrcr: the name record')
      call dafnrr(reads, reqs)
      call check(reqs >= reads .and. reads >= 0, 'dafnrr')
      call dafcls(h)
      ok = .true.
      call check(ok, 'test_daf_read')
   end subroutine test_daf_read

   !> The updating routines of DAF: comments, reserved records, new names
   !> and summaries, an order, records rewritten with what they held.
   subroutine test_daf_update()
      integer(ip) :: h, n, nd, ni, fward, bward, free, order(2), ic(3)
      real(wp) :: sum(3), rec(128), dc(1), d(200)
      character(60) :: ifname
      character(80) :: buf(5)
      character(1000) :: crec
      character(40) :: name
      logical :: done, found
      call dafopw(daf1, h)
      call dafac(h, 2_ip, [character(80) :: 'legacy comment 1', 'legacy comment 2'])
      call dafec(h, 5_ip, n, buf, done)
      call check(n == 2 .and. done .and. buf(2) == 'legacy comment 2', 'dafac, dafec')
      call dafdc(h)
      call dafec(h, 5_ip, n, buf, done)
      call check(n == 0 .and. done, 'dafdc')
      call dafarr(h, 2_ip)
      call dafrrr(h, 2_ip)
      call dafrfr(h, nd, ni, ifname, fward, bward, free)
      call check(fward == 2, 'dafarr, dafrrr')
      call dafwfr(h, nd, ni, ifname, fward, bward, free)
      call dafrcr(h, 3_ip, crec)
      call dafwcr(h, 3_ip, crec)
      call dafgdr(h, 4_ip, 1_ip, 128_ip, rec, found)
      call dafwdr(h, 4_ip, rec)
      call dafgda(h, 400_ip, 410_ip, d)
      call dafwda(h, 400_ip, 410_ip, d)
      call check(.true., 'dafwfr, dafwcr, dafwdr, dafwda')
      call dafbfs(h)
      call daffna(found)
      call dafgs(sum)
      call dafrs(sum)
      call dafws(sum)
      call dafrn('FIRST')
      order = [2_ip, 1_ip]
      call dafra(h, order, 2_ip)
      call dafcls(h)
      call check(.true., 'dafrs, dafws, dafrn, dafra')
      call dafopr(daf1, h)
      call dafbfs(h)
      call daffna(found)
      call dafgs(sum)
      call dafgn(name)
      call dafus(sum, 1_ip, 3_ip, dc, ic)
      call dafgda(h, ic(2), ic(3), d)
      call check(ic(1) == 2 .and. name == 'ARRAY' .and. all(d == array_data(2_ip)), &
                 'the second array is first')
      call daffna(found)
      call dafgn(name)
      call check(name == 'FIRST', 'the first array, renamed, is second')
      call dafcls(h)
   end subroutine test_daf_update

   !> DAFBT and DAFTB; DAFB2T and DAFT2B; DAFB2A and DAFA2B: each makes the
   !> DAF again.
   subroutine test_daf_text()
      integer :: unit
      character(80) :: info
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      call dafbt(daf1, int(unit, ip))
      close (unit)
      open (newunit=unit, file=txt, status='old', action='read')
      read (unit, '(a)') info
      call remove(daf2)
      call daftb(int(unit, ip), daf2)
      close (unit)
      call check(same_daf(), 'dafbt, daftb')
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      call dafb2t(daf1, int(unit, ip))
      close (unit)
      open (newunit=unit, file=txt, status='old', action='read')
      call remove(daf2)
      call daft2b(int(unit, ip), daf2, 0_ip)
      close (unit)
      call check(same_daf(), 'dafb2t, daft2b')
      call remove(txt)
      call remove(daf2)
      call dafb2a(daf1, txt)
      call dafa2b(txt, daf2, 0_ip)
      call check(same_daf(), 'dafb2a, dafa2b')
      call remove(txt)
      call remove(daf2)
   end subroutine test_daf_text

   !> Whether the DAFs daf1 and daf2 have the same arrays (data).
   logical function same_daf() result(same)
      integer(ip) :: h1, h2, ic1(3), ic2(3)
      real(wp) :: sum(3), dc(1), d1(200), d2(200)
      logical :: f1, f2
      call dafopr(daf1, h1)
      call dafopr(daf2, h2)
      same = .true.
      call dafbfs(h1)
      call dafbfs(h2)
      do
         call dafcs(h1)
         call daffna(f1)
         if (f1) then
            call dafgs(sum)
            call dafus(sum, 1_ip, 3_ip, dc, ic1)
         end if
         call dafcs(h2)
         call daffna(f2)
         if (f2) then
            call dafgs(sum)
            call dafus(sum, 1_ip, 3_ip, dc, ic2)
         end if
         same = same .and. (f1 .eqv. f2)
         if (.not. (f1 .and. f2)) exit
         call dafgda(h1, ic1(2), ic1(3), d1)
         call dafgda(h2, ic2(2), ic2(3), d2)
         same = same .and. ic1(3) - ic1(2) == ic2(3) - ic2(2)
         if (same) same = all(d1(:ic1(3) - ic1(2) + 1) == d2(:ic1(3) - ic1(2) + 1))
      end do
      call dafcls(h1)
      call dafcls(h2)
      same = same .and. .not. failed()
   end function same_daf

   !> The encodings: INT2HX, DP2HX, HX2DP; WRENCI, WRENCD, WRENCC and
   !> RDENCI, RDENCD, RDENCC through TXTOPN and TXTOPR; WRITLN, WRITLA,
   !> READLN, READLA; ZZXLATED (a big-endian double).
   subroutine test_encoding()
      integer(ip) :: unit, length, k(3), n
      real(wp) :: x, d(2), out(1)
      character(40) :: hstr, errmsg, lines(3)
      character(1) :: c(5)
      character(8) :: be
      logical :: error, eof
      call int2hx(255_ip, hstr, length)
      call check(hstr(:length) == 'FF', 'int2hx')
      call dp2hx(0.5_wp, hstr, length)
      call hx2dp(hstr(:length), x, error, errmsg)
      call check(.not. error .and. x == 0.5_wp, 'dp2hx, hx2dp')
      call remove(txt)
      call txtopn(txt, unit)
      call wrenci(unit, 3_ip, [1_ip, -2_ip, 300_ip])
      call wrencd(unit, 2_ip, [1.5_wp, -1.0e-200_wp])
      call wrencc(unit, 5_ip, ['a', '''', '@', 'b', ' '])
      call writln('a line', unit)
      call writla(2_ip, [character(40) :: 'line 2', 'line 3'], unit)
      close (unit)
      call txtopr(txt, unit)
      call rdenci(unit, 3_ip, k)
      call rdencd(unit, 2_ip, d)
      call rdencc(unit, 5_ip, c)
      call check(all(k == [1_ip, -2_ip, 300_ip]) .and. all(d == [1.5_wp, -1.0e-200_wp]) .and. &
                 all(c == ['a', '''', '@', 'b', ' ']), 'wrenci, wrencd, wrencc, rdenci, rdencd, rdencc')
      call readln(unit, lines(1), eof)
      call readla(unit, 3_ip, n, lines(2:), eof)
      call check(lines(1) == 'a line' .and. n == 2 .and. lines(3) == 'line 3', 'writln, writla, readln, readla')
      close (unit)
      call remove(txt)
      ! 1.0 in the big-endian format (BIG-IEEE is binary file format 1)
      be = achar(63)//achar(240)//repeat(achar(0), 6)
      call zzxlated(1_ip, be, 1_ip, out)
      call check(out(1) == 1.0_wp, 'zzxlated: a big-endian 1.0')
   end subroutine test_encoding

   !> ZZDAFNFR and ZZDASNFR write a file record to a unit of the test's own.
   subroutine test_file_records()
      integer :: unit, recl
      character(1024) :: record
      call remove(raw)
      inquire (iolength=recl) record
      open (newunit=unit, file=raw, access='direct', recl=recl, form='unformatted', status='new')
      call zzdafnfr(int(unit, ip), 'DAF/TEST', 1_ip, 3_ip, 'raw', 2_ip, 2_ip, 1025_ip, 'LTL-IEEE')
      read (unit, rec=1) record
      call check(record(1:8) == 'DAF/TEST', 'zzdafnfr')
      call zzdasnfr(int(unit, ip), 'DAS/TEST', 'raw DAS', 0_ip, 0_ip, 0_ip, 0_ip, 'LTL-IEEE')
      read (unit, rec=1) record
      call check(record(1:8) == 'DAS/TEST', 'zzdasnfr')
      close (unit, status='delete')
   end subroutine test_file_records

   !> DASONW, DASADC, DASADD, DASADI, DASCUD, DASCLS; record and address
   !> routines while the file is open for writing.
   subroutine test_das_write()
      integer(ip) :: h, k(300), lastc, lastd, lasti, clbase, clsize, recno, wordno, i
      integer(ip) :: nresvr, nresvc, ncomr, ncomc, free, lastla(3), lastrc(3), lastwd(3), ri(256)
      real(wp) :: d(300), rd(128)
      character(1024) :: rc
      character(30) :: c(1)
      character(8) :: idword
      character(60) :: ifname
      character(10) :: access
      call dasonw(das1, 'TEST', 'legacy DAS', 0_ip, h)
      c(1) = 'characters of the legacy DAS.'
      d = [(real(i, wp)/4.0_wp, i = 1, 300)]
      k = [(-i, i = 1, 300)]
      call dasadc(h, 30_ip, 1_ip, 30_ip, c)
      call dasadd(h, 300_ip, d)
      call dasadi(h, 300_ip, k)
      call dascud(h, 3_ip, 0_ip)
      call daslla(h, lastc, lastd, lasti)
      call check(lastc == 30 .and. lastd == 300 .and. lasti == 300, 'dasonw, dasadc, dasadd, dasadi, daslla')
      call dasham(h, access)
      call check(access == 'WRITE', 'dasham')
      call dashfs(h, nresvr, nresvc, ncomr, ncomc, free, lastla, lastrc, lastwd)
      call dasufs(h, nresvr, nresvc, ncomr, ncomc, free, lastla, lastrc, lastwd)
      call dasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call daswfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(idword == 'DAS/TEST' .and. ifname == 'legacy DAS', 'dashfs, dasufs, dasrfr, daswfr')
      ! the record of double 200: read, updated with the same values, written
      call dasa2l(h, 2_ip, 200_ip, clbase, clsize, recno, wordno)
      call dasrrd(h, recno, 1_ip, 128_ip, rd)
      call dasurd(h, recno, 1_ip, 128_ip, rd)
      call daswrd(h, recno, rd)
      call check(rd(wordno) == 50.0_wp, 'dasa2l, dasrrd, dasurd, daswrd')
      call dasa2l(h, 3_ip, 200_ip, clbase, clsize, recno, wordno)
      call dasrri(h, recno, 1_ip, 256_ip, ri)
      call dasuri(h, recno, 1_ip, 256_ip, ri)
      call daswri(h, recno, ri)
      call check(ri(wordno) == -200, 'dasrri, dasuri, daswri')
      call dasa2l(h, 1_ip, 1_ip, clbase, clsize, recno, wordno)
      call dasrrc(h, recno, 1_ip, 1024_ip, rc)
      call dasurc(h, recno, 1_ip, 1024_ip, rc)
      call daswrc(h, recno, rc)
      call check(rc(1:30) == c(1), 'dasrrc, dasurc, daswrc')
      call dasudd(h, 1_ip, 1_ip, [-1.0_wp])
      call dasudi(h, 1_ip, 1_ip, [77_ip])
      call dasudc(h, 1_ip, 1_ip, 1_ip, 1_ip, ['C'])
      call daswbr(h)
      call dassdr(h)
      call dascls(h)
      call check(.true., 'dasudd, dasudi, dasudc, daswbr, dassdr, dascls')
   end subroutine test_das_write

   !> The reading routines of DAS.
   subroutine test_das_read()
      integer(ip) :: h, h2, unit, k(3), ri(256)
      integer(ip) :: fhset(lbcell:10), nresvr, nresvc, ncomr, ncomc
      real(wp) :: d(3), rd(128)
      character(30) :: c(1)
      character(1024) :: rc
      character(255) :: fname
      character(8) :: idword
      character(60) :: ifname
      call dasopr(das1, h)
      call dasrdc(h, 1_ip, 30_ip, 1_ip, 30_ip, c)
      call dasrdd(h, 1_ip, 3_ip, d)
      call dasrdi(h, 1_ip, 3_ip, k)
      call check(c(1) == 'Characters of the legacy DAS.' .and. all(d == [-1.0_wp, 0.5_wp, 0.75_wp]) .and. &
                 all(k == [77_ip, -2_ip, -3_ip]), 'dasrdc, dasrdd, dasrdi: the updated values')
      call dashlu(h, unit)
      call dasluh(unit, h2)
      call check(h2 == h, 'dashlu, dasluh')
      call dashfn(h, fname)
      call dasfnh(fname, h2)
      call check(fname == das1 .and. h2 == h, 'dashfn, dasfnh')
      call ssizei(10_ip, fhset)
      call dashof(fhset)
      call check(cardi(fhset) == 1 .and. fhset(1) == h, 'dashof')
      call dassih(h, 'READ')
      call zzdasrfr(h, idword, ifname, nresvr, nresvc, ncomr, ncomc)
      call check(idword == 'DAS/TEST' .and. ifname == 'legacy DAS', 'dassih, zzdasrfr')
      ! the records after the file record and the directory: characters,
      ! doubles, integers
      call zzdasgrd(h, 4_ip, rd)
      call dasiod('READ', unit, 4_ip, rd)
      call check(rd(1) == -1.0_wp, 'zzdasgrd, dasiod')
      call zzdasgri(h, 7_ip, ri)
      call dasioi('READ', unit, 7_ip, ri)
      call check(ri(1) == 77, 'zzdasgri, dasioi')
      call dasioc('READ', unit, 3_ip, rc)
      call check(rc(1:1) == 'C', 'dasioc')
      call dascls(h)
   end subroutine test_das_read

   !> DASAC, DASEC, DASECU, DASACU, DASDC, DASACR, DASRCR, DASLLC.
   subroutine test_das_comments()
      integer(ip) :: h, n, unit
      character(80) :: buf(5)
      logical :: done, comnts
      call dasopw(das1, h)
      call dasacr(h, 1_ip)
      call dasac(h, 2_ip, [character(80) :: 'das comment 1', 'das comment 2'])
      call dasec(h, 5_ip, n, buf, done)
      call check(n == 2 .and. done .and. buf(2) == 'das comment 2', 'dasacr, dasac, dasec')
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='readwrite')
      call dasecu(h, int(unit, ip), comnts)
      call check(comnts, 'dasecu')
      call dasdc(h)
      rewind (unit)
      call dasacu(int(unit, ip), 'das comment 1', ' ', .false., h)
      close (unit)
      call dasec(h, 5_ip, n, buf, done)
      call check(n == 1 .and. buf(1) == 'das comment 2', 'dasdc, dasacu')
      call dasdc(h)
      call dasrcr(h, 1_ip)
      call dasllc(h)
      call check(.true., 'dasrcr, dasllc')
      call remove(txt)
   end subroutine test_das_comments

   !> DASOPN (the old way) and DASOPS (a scratch DAS).
   subroutine test_das_other()
      integer(ip) :: h, k(2)
      call remove(das2)
      call dasopn(das2, 'legacy DASOPN', h)
      call dasadi(h, 2_ip, [5_ip, 6_ip])
      call dascls(h)
      call dasopr(das2, h)
      call dasrdi(h, 1_ip, 2_ip, k)
      call dascls(h)
      call check(all(k == [5_ip, 6_ip]), 'dasopn')
      call dasops(h)
      call dasadi(h, 2_ip, [7_ip, 8_ip])
      call dasrdi(h, 1_ip, 2_ip, k)
      call dascls(h)
      call check(all(k == [7_ip, 8_ip]), 'dasops')
      call remove(das2)
   end subroutine test_das_other

   !> DASBT and DASTB: the DAS again.
   subroutine test_das_text()
      integer :: unit
      integer(ip) :: h, k(300), k2(300)
      character(80) :: info
      call remove(txt)
      open (newunit=unit, file=txt, status='new', action='write')
      call dasbt(das1, int(unit, ip))
      close (unit)
      open (newunit=unit, file=txt, status='old', action='read')
      read (unit, '(a)') info
      call remove(das2)
      call dastb(int(unit, ip), das2)
      close (unit)
      call dasopr(das1, h)
      call dasrdi(h, 1_ip, 300_ip, k)
      call dascls(h)
      call dasopr(das2, h)
      call dasrdi(h, 1_ip, 300_ip, k2)
      call dascls(h)
      call check(all(k == k2), 'dasbt, dastb')
      call remove(txt)
      call remove(das2)
   end subroutine test_das_text

end program test_legacy_daf_das
