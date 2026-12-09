!> Writing EKs: a table with columns of every class (indexed scalars,
!> fixed and variable-length strings, fixed and variable-size arrays,
!> null values) written by a fast load ([[ekifld]], [[ekacli]],
!> [[ekacld]], [[ekaclc]], [[ekffld]]) and record by record ([[ekappr]],
!> [[ekinsr]], [[ekacei]], [[ekaced]], [[ekacec]]); then entries updated
!> ([[ekucei]], [[ekuced]], [[ekucec]]) and records deleted
!> ([[ekdelr]]). After each stage every entry is read back ([[ekrcei]],
!> [[ekrced]], [[ekrcec]]) and compared with the values kept here, and
!> the indexes are checked by queries. The writers' errors are checked
!> too.
program test_ek_write

   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context, zzeksdsc, zzektrdp, zzekpgpg, &
      zzekslnk, zzekglnk
   use pepper_inc_eksegdsc, only: sdscsz, rtidx
   use pepper_inc_ektype, only: ek_int => int
   use pepper_test_kernels, only: delete_file

   implicit none

   character(*), parameter :: file = 'test_ek_write.bes'
   character(*), parameter :: file2 = 'test_ek_write_2.bes'
   character(*), parameter :: file3 = 'test_ek_write_3.bes'
   integer(ip), parameter :: ncols = 14
   character(*), parameter :: cols(ncols) = [character(4) :: 'I1', 'D1', 'C1', 'CV', 'IA', 'IV', 'DA', &
      'DV', 'CA', 'CW', 'T1', 'I2', 'D2', 'C2']
   !> The type of each column: I, D or C.
   character(*), parameter :: types(ncols) = [character(1) :: 'I', 'D', 'C', 'C', 'I', 'I', 'D', 'D', &
      'C', 'C', 'D', 'I', 'D', 'C']
   character(*), parameter :: decls(ncols) = [character(70) :: &
      'DATATYPE = INTEGER, INDEXED = TRUE, NULLS_OK = TRUE', &
      'DATATYPE = DOUBLE PRECISION, INDEXED = TRUE, NULLS_OK = TRUE', &
      'DATATYPE = CHARACTER*(12), INDEXED = TRUE, NULLS_OK = TRUE', &
      'DATATYPE = CHARACTER*(*), NULLS_OK = TRUE', &
      'DATATYPE = INTEGER, SIZE = 3, NULLS_OK = TRUE', &
      'DATATYPE = INTEGER, SIZE = VARIABLE, NULLS_OK = TRUE', &
      'DATATYPE = DOUBLE PRECISION, SIZE = 2', &
      'DATATYPE = DOUBLE PRECISION, SIZE = VARIABLE, NULLS_OK = TRUE', &
      'DATATYPE = CHARACTER*(6), SIZE = 2, NULLS_OK = TRUE', &
      'DATATYPE = CHARACTER*(20), SIZE = VARIABLE, NULLS_OK = TRUE', &
      'DATATYPE = TIME, INDEXED = TRUE', &
      'DATATYPE = INTEGER', &
      'DATATYPE = DOUBLE PRECISION, NULLS_OK = TRUE', &
      'DATATYPE = CHARACTER*(8)']
   !> The variable-size columns.
   logical, parameter :: variable(ncols) = [.false., .false., .false., .false., .false., .true., .false., &
      .true., .false., .true., .false., .false., .false., .false.]
   integer(ip), parameter :: na = 300  !! rows of the fast-loaded segment
   integer(ip), parameter :: nb = 80  !! rows of the segment written record by record
   integer(ip), parameter :: maxlen = 1700  !! the longest string

   type(pepper_instance), target :: spice
   type(pepper_context), pointer :: ctx
   integer :: failures = 0
   !> The rows of each segment, in record order: the ID of each row.
   integer(ip), allocatable :: rows_a(:), rows_b(:)
   !> The version of each row's values (0 as written, 1 updated), by ID.
   integer(ip) :: version(2000) = 0

   ctx => spice%context()
   call delete_file(file)
   call delete_file(file2)
   call delete_file(file3)

   call write_segments()
   call check_file('as written')
   call update_and_delete()
   call check_file('after updates and deletions')
   call test_queries()
   call test_ekssum()
   call test_write_errors()
   call test_read_errors()
   call test_declaration_errors()
   call test_scratch_ek()
   call test_fast_load_deletions(.false.)
   call test_fast_load_deletions(.true.)
   call test_fixed_count()

   call ctx%close_unloaded_files()
   call delete_file(file)
   call delete_file(file2)
   call delete_file(file3)

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_ek_write: all checks passed'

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

   !> Check that an error is signaled, and reset it.
   subroutine expect_error(what, code)
      character(*), intent(in) :: what  !! what was done
      character(*), intent(in), optional :: code  !! the short message expected
      character(80) :: short
      short = short_error()
      if (present(code)) then
         if (short /= code) print '(4a)', '   ', what, ': got ', trim(short)
         call check(short == code, what)
      else
         call check(short /= ' ', what)
      end if
   end subroutine expect_error

   !> An integer as a string.
   function str(i) result(s)
      integer(ip), intent(in) :: i  !! the integer
      character(12) :: s
      write (s, '(i0)') i
   end function str

   ! --- the values -----------------------------------------------------

   !> The entry of an integer column for row `id`.
   subroutine entry_i(col, id, n, vals, isnull)
      character(*), intent(in) :: col  !! the column
      integer(ip), intent(in) :: id  !! the row
      integer(ip), intent(out) :: n  !! the number of values
      integer(ip), intent(out) :: vals(:)  !! the values
      logical, intent(out) :: isnull  !! the entry is null
      integer(ip) :: v, k
      v = version(id)
      select case (col)
      case ('I1')
         n = 1
         vals(1) = mod(id*37 + v*5, 1000_ip)
         isnull = merge(mod(id, 3_ip) == 0, mod(id, 11_ip) == 0, v == 1)
      case ('IA')
         n = 3
         vals(1:3) = [id, -id, 2*id] + v
         isnull = merge(mod(id, 7_ip) == 2, mod(id, 23_ip) == 0, v == 1)
      case ('IV')
         n = mod(id + v, 5_ip) + 1
         vals(1:n) = [(id*10 + k + v*100, k = 1, n)]
         isnull = merge(mod(id, 8_ip) == 3, mod(id, 29_ip) == 0, v == 1)
      case default
         n = 1
         vals(1) = id*2 + v
         isnull = .false.
      end select
   end subroutine entry_i

   !> The entry of a double precision or time column for row `id`.
   subroutine entry_d(col, id, n, vals, isnull)
      character(*), intent(in) :: col  !! the column
      integer(ip), intent(in) :: id  !! the row
      integer(ip), intent(out) :: n  !! the number of values
      real(wp), intent(out) :: vals(:)  !! the values
      logical, intent(out) :: isnull  !! the entry is null
      integer(ip) :: v, k
      v = version(id)
      select case (col)
      case ('D1')
         n = 1
         vals(1) = id*1.5_wp - 100 + v*0.25_wp
         isnull = merge(mod(id, 4_ip) == 0, mod(id, 13_ip) == 0, v == 1)
      case ('DA')
         n = 2
         vals(1:2) = [id/2.0_wp, -id/4.0_wp] + v
         isnull = .false.
      case ('DV')
         n = mod(id + 2*v, 4_ip) + 1
         vals(1:n) = [(id + k/8.0_wp + v, k = 1, n)]
         isnull = merge(mod(id, 9_ip) == 4, mod(id, 31_ip) == 0, v == 1)
      case ('T1')
         n = 1
         vals(1) = id*3600.0_wp + v*60
         isnull = .false.
      case default
         n = 1
         vals(1) = -id*0.5_wp - v
         isnull = merge(mod(id, 14_ip) == 7, mod(id, 43_ip) == 0, v == 1)
      end select
   end subroutine entry_d

   !> The entry of a character column for row `id`.
   subroutine entry_c(col, id, n, vals, isnull)
      character(*), intent(in) :: col  !! the column
      integer(ip), intent(in) :: id  !! the row
      integer(ip), intent(out) :: n  !! the number of values
      character(*), intent(out) :: vals(:)  !! the values
      logical, intent(out) :: isnull  !! the entry is null
      integer(ip) :: v, k
      v = version(id)
      vals = ' '
      select case (col)
      case ('C1')
         n = 1
         vals(1) = 'K' // str(mod(id*7 + v, 500_ip))
         isnull = merge(mod(id, 5_ip) == 0, mod(id, 17_ip) == 0, v == 1)
      case ('CV')
         n = 1
         if (mod(id, 50_ip) == 5) then
            vals(1) = repeat('L', 1100 + mod(id, 500_ip)) // '#' // str(id + v)
         else
            vals(1) = repeat(achar(97 + mod(id, 26_ip)), mod(id*3 + v*7, 40_ip) + 1) // '#' // str(id)
         end if
         isnull = merge(mod(id, 6_ip) == 1, mod(id, 19_ip) == 0, v == 1)
      case ('CA')
         n = 2
         vals(1) = 'a' // str(mod(id + v, 100_ip))
         vals(2) = 'b' // str(mod(id, 100_ip))
         isnull = merge(mod(id, 10_ip) == 5, mod(id, 37_ip) == 0, v == 1)
      case ('CW')
         n = mod(id + v, 3_ip) + 1
         do k = 1, n
            vals(k) = 'w' // trim(str(k)) // '-' // str(id + v)
         end do
         isnull = merge(mod(id, 12_ip) == 6, mod(id, 41_ip) == 0, v == 1)
      case default
         n = 1
         vals(1) = 'c' // str(id + v)
         isnull = .false.
      end select
   end subroutine entry_c

   ! --- writing --------------------------------------------------------

   !> Add (or update) every entry of a record from the values of row `id`.
   subroutine put_record(handle, segno, recno, id, update, skip)
      integer(ip), intent(in) :: handle  !! the EK
      integer(ip), intent(in) :: segno  !! the segment
      integer(ip), intent(in) :: recno  !! the record
      integer(ip), intent(in) :: id  !! the row
      logical, intent(in) :: update  !! update the entries (else add them)
      character(*), intent(in), optional :: skip  !! a column to leave out
      integer(ip) :: j, n, ivals(10), seg
      real(wp) :: dvals(10)
      character(maxlen) :: cvals(4)
      logical :: isnull
      do j = 1, ncols
         seg = segno
         if (present(skip)) then
            if (cols(j) == skip) cycle
         end if
         select case (types(j))
         case ('I')
            call entry_i(cols(j), id, n, ivals, isnull)
            if (update) then
               call ctx%ekucei(handle, seg, recno, cols(j), n, ivals, isnull)
            else
               call ctx%ekacei(handle, seg, recno, cols(j), n, ivals, isnull)
            end if
         case ('D')
            call entry_d(cols(j), id, n, dvals, isnull)
            if (update) then
               call ctx%ekuced(handle, seg, recno, cols(j), n, dvals, isnull)
            else
               call ctx%ekaced(handle, seg, recno, cols(j), n, dvals, isnull)
            end if
         case default
            call entry_c(cols(j), id, n, cvals, isnull)
            if (update) then
               call ctx%ekucec(handle, seg, recno, cols(j), n, cvals, isnull)
            else
               call ctx%ekacec(handle, seg, recno, cols(j), n, cvals, isnull)
            end if
         end select
         ! stop at the first error: the EK routines do not check for one
         ! between reading the segment and column descriptors
         if (ctx%failed()) then
            call check(no_error('put_record, column '//cols(j)), 'put_record, column '//cols(j))
            return
         end if
      end do
   end subroutine put_record

   !> Segment 1: a fast load of rows 1 to [[na]]; segment 2: rows 1001
   !> to 1000+[[nb]], half appended, half inserted among them.
   subroutine write_segments()
      integer(ip) :: handle, segno, rcptrs(na), wkindx(na), j, i, n, nv, entszs(na), recno, id
      integer(ip), allocatable :: ivals(:)
      real(wp), allocatable :: dvals(:)
      character(maxlen), allocatable :: cvals(:)
      logical :: nlflgs(na)
      integer(ip) :: ibuf(10)
      real(wp) :: dbuf(10)
      character(maxlen) :: cbuf(4)
      call ctx%ekopn(file, file, 100_ip, handle)
      call ctx%ekifld(handle, 'WT', ncols, na, cols, decls, segno, rcptrs)
      call check(no_error('ekifld') .and. segno == 1, 'ekifld: segment 1')
      allocate (ivals(10*na), dvals(10*na), cvals(4*na))
      do j = 1, ncols
         nv = 0
         do i = 1, na
            select case (types(j))
            case ('I')
               call entry_i(cols(j), i, n, ibuf, nlflgs(i))
            case ('D')
               call entry_d(cols(j), i, n, dbuf, nlflgs(i))
            case default
               call entry_c(cols(j), i, n, cbuf, nlflgs(i))
            end select
            ! a null entry of variable size takes no room
            if (nlflgs(i) .and. variable(j)) n = 0
            entszs(i) = n
            select case (types(j))
            case ('I')
               ivals(nv + 1:nv + n) = ibuf(1:n)
            case ('D')
               dvals(nv + 1:nv + n) = dbuf(1:n)
            case default
               cvals(nv + 1:nv + n) = cbuf(1:n)
            end select
            nv = nv + n
         end do
         select case (types(j))
         case ('I')
            call ctx%ekacli(handle, segno, cols(j), ivals, entszs, nlflgs, rcptrs, wkindx)
         case ('D')
            call ctx%ekacld(handle, segno, cols(j), dvals, entszs, nlflgs, rcptrs, wkindx)
         case default
            call ctx%ekaclc(handle, segno, cols(j), cvals, entszs, nlflgs, rcptrs, wkindx)
         end select
         call check(no_error('ekacl* '//cols(j)), 'fast load of column '//cols(j))
      end do
      call ctx%ekffld(handle, segno, rcptrs)
      call check(no_error('ekffld'), 'ekffld')
      rows_a = [(i, i = 1, na)]
      ! segment 2, record by record
      call ctx%ekbseg(handle, 'WT', ncols, cols, decls, segno)
      call check(no_error('ekbseg') .and. segno == 2, 'ekbseg: segment 2')
      rows_b = [integer(ip) ::]
      do i = 1, nb/2
         id = 1000 + i
         call ctx%ekappr(handle, segno, recno)
         call put_record(handle, segno, recno, id, .false.)
         rows_b = [rows_b, id]
      end do
      do i = nb/2 + 1, nb
         id = 1000 + i
         recno = mod(i*7, size(rows_b, kind=ip)) + 1
         call ctx%ekinsr(handle, segno, recno)
         call put_record(handle, segno, recno, id, .false.)
         rows_b = [rows_b(:recno - 1), id, rows_b(recno:)]
      end do
      call check(no_error('write segment 2'), 'write segment 2')
      call ctx%ekcls(handle)
      call check(no_error('ekcls'), 'close the new EK')
   end subroutine write_segments

   !> Update some records of both segments, delete others, and append
   !> records to the fast-loaded segment.
   subroutine update_and_delete()
      integer(ip) :: handle, i, recno, id, seg
      call ctx%ekopw(file, handle)
      call check(no_error('ekopw'), 'ekopw')
      ! updates
      do i = 1, size(rows_a)
         id = rows_a(i)
         if (mod(id, 4_ip) == 1) then
            version(id) = 1
            call put_record(handle, 1_ip, i, id, .true.)
         end if
      end do
      do i = 1, size(rows_b)
         id = rows_b(i)
         if (mod(id, 3_ip) == 0) then
            version(id) = 1
            call put_record(handle, 2_ip, i, id, .true.)
         end if
      end do
      call check(no_error('updates'), 'update entries')
      ! deletions (from the last record back, so that record numbers
      ! stay), from both segments: records 20 and 19 of the fast-loaded
      ! one share a record pointer page (SPICELIB's ZZEKFF01 left the
      ! link count of such a page at 0, so EKDELR freed it twice and
      ! corrupted the free list)
      do i = size(rows_a), 1, -1
         if (mod(i, 7_ip) == 3 .or. i == 20 .or. i == 19) then
            recno = i
            call ctx%ekdelr(handle, 1_ip, recno)
            rows_a = [rows_a(:i - 1), rows_a(i + 1:)]
         end if
      end do
      do i = size(rows_b), 1, -1
         if (mod(i, 4_ip) == 1) then
            recno = i
            call ctx%ekdelr(handle, 2_ip, recno)
            rows_b = [rows_b(:i - 1), rows_b(i + 1:)]
         end if
      end do
      call check(no_error('deletions'), 'delete records')
      ! records appended to the fast-loaded segment
      do i = 1, 5
         id = 500 + i
         seg = 1
         call ctx%ekappr(handle, seg, recno)
         call put_record(handle, seg, recno, id, .false.)
         rows_a = [rows_a, id]
      end do
      ! a record inserted first in segment 2, then its entries updated
      ! twice (null, then the values again)
      id = 1500
      recno = 1
      call ctx%ekinsr(handle, 2_ip, recno)
      call put_record(handle, 2_ip, recno, id, .false.)
      call null_record(handle, 2_ip, recno)
      call put_record(handle, 2_ip, recno, id, .true.)
      rows_b = [id, rows_b]
      call check(no_error('append and insert'), 'append and insert records')
      call ctx%ekcls(handle)
      call check(no_error('ekcls'), 'close the updated EK')
   end subroutine update_and_delete

   !> Set every entry of a record that may be null to null.
   subroutine null_record(handle, segno, recno)
      integer(ip), intent(in) :: handle  !! the EK
      integer(ip), intent(in) :: segno  !! the segment
      integer(ip), intent(in) :: recno  !! the record
      integer(ip) :: j, seg, n
      ! NVALS is ignored for a null entry, as EKUCE* document (SPICELIB
      ! wanted the size of a fixed-size array entry): 1 for every column
      integer(ip), parameter :: zeros_i(3) = 0
      real(wp), parameter :: zeros_d(3) = 0.0_wp
      character(1), parameter :: blanks(3) = ' '
      do j = 1, ncols
         if (index(decls(j), 'NULLS_OK') == 0) cycle
         seg = segno
         n = 1
         select case (types(j))
         case ('I')
            call ctx%ekucei(handle, seg, recno, cols(j), n, zeros_i, .true.)
         case ('D')
            call ctx%ekuced(handle, seg, recno, cols(j), n, zeros_d, .true.)
         case default
            call ctx%ekucec(handle, seg, recno, cols(j), n, blanks, .true.)
         end select
         call check(no_error('null_record, column '//cols(j)), 'null_record, column '//cols(j))
      end do
   end subroutine null_record

   ! --- reading --------------------------------------------------------

   !> Read every entry of the EK and compare it with the values expected.
   subroutine check_file(stage)
      character(*), intent(in) :: stage  !! the stage, for the messages
      integer(ip) :: handle
      call ctx%ekopr(file, handle)
      call check(no_error('ekopr') .and. ctx%eknseg(handle) == 2, stage//': two segments')
      call check_segment(handle, 1_ip, rows_a, stage)
      call check_segment(handle, 2_ip, rows_b, stage)
      call ctx%ekcls(handle)
      call check(no_error('ekcls'), stage//': close')
   end subroutine check_file

   !> Compare the entries of a segment with the values expected.
   subroutine check_segment(handle, segno, rows, stage)
      integer(ip), intent(in) :: handle  !! the EK
      integer(ip), intent(in) :: segno  !! the segment
      integer(ip), intent(in) :: rows(:)  !! the rows expected, in record order
      character(*), intent(in) :: stage  !! the stage, for the messages
      integer(ip) :: i, j, n, nvals, seg, ivals(10), iexp(10), nrows, ncol
      real(wp) :: dvals(10), dexp(10)
      character(maxlen) :: cvals(4), cexp(4)
      logical :: isnull, expnull, ok
      character(64) :: tabnam, cnames(ncols)
      character(8) :: dtypes(ncols)
      integer(ip) :: sizes(ncols), strlns(ncols)
      logical :: indexd(ncols), nullok(ncols)
      call ctx%ekssum(handle, segno, tabnam, nrows, ncol, cnames, dtypes, sizes, strlns, indexd, nullok)
      call check(nrows == size(rows) .and. ncol == ncols .and. tabnam == 'WT', &
                 stage//': the number of records of segment '//str(segno))
      do j = 1, ncols
         ok = .true.
         do i = 1, size(rows)
            seg = segno
            select case (types(j))
            case ('I')
               call entry_i(cols(j), rows(i), n, iexp, expnull)
               call ctx%ekrcei(handle, seg, i, cols(j), nvals, ivals, isnull)
               if (.not. expnull) ok = ok .and. nvals == n .and. all(ivals(1:n) == iexp(1:n))
            case ('D')
               call entry_d(cols(j), rows(i), n, dexp, expnull)
               call ctx%ekrced(handle, seg, i, cols(j), nvals, dvals, isnull)
               if (.not. expnull) ok = ok .and. nvals == n .and. all(dvals(1:n) == dexp(1:n))
            case default
               call entry_c(cols(j), rows(i), n, cexp, expnull)
               call ctx%ekrcec(handle, seg, i, cols(j), nvals, cvals, isnull)
               if (.not. expnull) ok = ok .and. nvals == n .and. all(cvals(1:n) == cexp(1:n))
            end select
            ok = ok .and. (isnull .eqv. expnull)
            if (.not. ok) then
               print '(a, 3(1x, i0), 1x, 2l2)', '   segment, record, row, null:', segno, i, rows(i), &
                  isnull, expnull
               exit
            end if
         end do
         call check(ok .and. no_error('read'), stage//': segment '//trim(str(segno))//', column '//cols(j))
      end do
   end subroutine check_segment

   ! --- queries --------------------------------------------------------

   !> The indexes after the updates and deletions: queries on the
   !> indexed columns give the rows expected, in order.
   subroutine test_queries()
      integer(ip) :: handle, i, n, ival(10), nmrows, row, got
      integer(ip), allocatable :: expected(:), all_rows(:)
      logical :: isnull, error, null, found, ok
      character(1840) :: errmsg
      real(wp) :: dv(10)
      call spice%eklef(file, handle)
      call check(no_error('eklef'), 'load the EK')
      all_rows = [rows_a, rows_b]
      ! I1, indexed, with nulls: sorted
      expected = [integer(ip) ::]
      do i = 1, size(all_rows)
         call entry_i('I1', all_rows(i), n, ival, isnull)
         if (.not. isnull) expected = [expected, ival(1)]
      end do
      call sort(expected)
      call ctx%ekfind('SELECT I1 FROM WT WHERE I1 IS NOT NULL ORDER BY I1', nmrows, error, errmsg)
      ok = .not. error .and. nmrows == size(expected)
      if (ok) then
         do row = 1, nmrows
            call ctx%ekgi(1_ip, row, 1_ip, got, null, found)
            ok = ok .and. got == expected(row)
         end do
      end if
      call check(ok, 'query on the index of I1')
      ! I1 compared with a value: the index lookups
      call count_query('SELECT I1 FROM WT WHERE I1 < 300', count_i1(300_ip, -1))
      call count_query('SELECT I1 FROM WT WHERE I1 <= 300', count_i1(300_ip, -2))
      call count_query('SELECT I1 FROM WT WHERE I1 = 300', count_i1(300_ip, 0))
      call count_query('SELECT I1 FROM WT WHERE I1 >= 300', count_i1(300_ip, 2))
      call count_query('SELECT I1 FROM WT WHERE I1 > 300', count_i1(300_ip, 1))
      ! (T1 is compared with time strings, which need a leapseconds
      ! kernel: test_ek_query has those queries)
      ! C1 and D1
      n = 0
      do i = 1, size(all_rows)
         call entry_d('D1', all_rows(i), row, dv, isnull)
         if (.not. isnull .and. dv(1) > 50) n = n + 1
      end do
      call count_query('SELECT D1 FROM WT WHERE D1 > 50', n)
      call count_query('SELECT C1 FROM WT WHERE C1 IS NULL', count_null('C1'))
      call count_query('SELECT CV FROM WT WHERE CV IS NULL', count_null('CV'))
      call count_query('SELECT D2 FROM WT WHERE D2 IS NULL', count_null('D2'))
      call count_query('SELECT IA FROM WT', size(all_rows, kind=ip))
      call spice%ekuef(handle)
      call check(no_error('ekuef'), 'unload the EK')
   end subroutine test_queries

   !> Run a query; check the number of rows.
   subroutine count_query(query, expected)
      character(*), intent(in) :: query  !! the query
      integer(ip), intent(in) :: expected  !! the number of rows expected
      integer(ip) :: nmrows
      logical :: error
      character(1840) :: errmsg
      call ctx%ekfind(query, nmrows, error, errmsg)
      if (error .or. nmrows /= expected) print '(2a, 2(1x, i0))', '   ', trim(errmsg), nmrows, expected
      call check(.not. error .and. nmrows == expected .and. no_error(query), query)
   end subroutine count_query

   !> The number of rows whose I1 compares with `x` as given: -2 (<=), -1
   !> (<), 0 (=), 1 (>), 2 (>=); null values are less than all others.
   integer(ip) function count_i1(x, op)
      integer(ip), intent(in) :: x  !! the value compared
      integer, intent(in) :: op  !! the comparison
      integer(ip) :: i, n, ival(10)
      logical :: isnull, hit
      integer(ip), allocatable :: all_rows(:)
      all_rows = [rows_a, rows_b]
      count_i1 = 0
      do i = 1, size(all_rows)
         call entry_i('I1', all_rows(i), n, ival, isnull)
         select case (op)
         case (-2); hit = isnull .or. ival(1) <= x
         case (-1); hit = isnull .or. ival(1) < x
         case (0); hit = .not. isnull .and. ival(1) == x
         case (1); hit = .not. isnull .and. ival(1) > x
         case default; hit = .not. isnull .and. ival(1) >= x
         end select
         if (hit) count_i1 = count_i1 + 1
      end do
   end function count_i1

   !> The number of null entries of a scalar column.
   integer(ip) function count_null(col)
      character(*), intent(in) :: col  !! the column
      integer(ip) :: i, n
      real(wp) :: dv(10)
      character(maxlen) :: cv(4)
      logical :: isnull
      integer(ip), allocatable :: all_rows(:)
      all_rows = [rows_a, rows_b]
      count_null = 0
      do i = 1, size(all_rows)
         if (col == 'D2') then
            call entry_d(col, all_rows(i), n, dv, isnull)
         else
            call entry_c(col, all_rows(i), n, cv, isnull)
         end if
         if (isnull) count_null = count_null + 1
      end do
   end function count_null

   !> Sort integers in increasing order (insertion sort).
   subroutine sort(a)
      integer(ip), intent(inout) :: a(:)  !! the integers
      integer(ip) :: i, j, t
      do i = 2, size(a)
         t = a(i)
         j = i - 1
         do while (j >= 1)
            if (a(j) <= t) exit
            a(j + 1) = a(j)
            j = j - 1
         end do
         a(j + 1) = t
      end do
   end subroutine sort

   !> EKSSUM's description of the columns.
   subroutine test_ekssum()
      integer(ip) :: handle, nrows, ncol, sizes(ncols), strlns(ncols)
      character(64) :: tabnam, cnames(ncols)
      character(8) :: dtypes(ncols)
      logical :: indexd(ncols), nullok(ncols)
      call ctx%ekopr(file, handle)
      call ctx%ekssum(handle, 2_ip, tabnam, nrows, ncol, cnames, dtypes, sizes, strlns, indexd, nullok)
      call check(no_error('ekssum') .and. all(cnames == cols), 'ekssum: the column names')
      call check(dtypes(1) == 'INT' .and. dtypes(2) == 'DP' .and. dtypes(3) == 'CHR' .and. dtypes(11) == 'TIME', &
                 'ekssum: the types')
      call check(sizes(5) == 3 .and. sizes(6) == -1 .and. sizes(1) == 1 .and. sizes(9) == 2, 'ekssum: the sizes')
      call check(strlns(3) == 12 .and. strlns(4) == -1 .and. strlns(10) == 20, 'ekssum: the string lengths')
      call check(indexd(1) .and. indexd(3) .and. .not. indexd(4) .and. indexd(11), 'ekssum: the indexes')
      call check(nullok(1) .and. .not. nullok(7) .and. .not. nullok(14), 'ekssum: null values allowed')
      call ctx%ekssum(handle, 3_ip, tabnam, nrows, ncol, cnames, dtypes, sizes, strlns, indexd, nullok)
      call expect_error('ekssum: segment 3')
      call ctx%ekssum(handle, 0_ip, tabnam, nrows, ncol, cnames, dtypes, sizes, strlns, indexd, nullok)
      call expect_error('ekssum: segment 0')
      call ctx%ekcls(handle)
   end subroutine test_ekssum

   ! --- errors ---------------------------------------------------------

   !> The writers' errors: wrong types, columns, sizes, records and
   !> segments; null values where none are allowed; a file open for
   !> reading.
   subroutine test_write_errors()
      integer(ip) :: handle, hr, segno, recno, seg, rec, rcptrs(3), wkindx(3)
      call ctx%ekopw(file, handle)
      call check(no_error('ekopw'), 'reopen for writing')
      seg = 2
      call ctx%ekappr(handle, seg, recno)
      call check(no_error('ekappr'), 'append a record')
      ! wrong types
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'D1', 1_ip, [1_ip], .false.)
      call expect_error('ekacei: a double precision column', 'SPICE(WRONGDATATYPE)')
      seg = 2
      call ctx%ekaced(handle, seg, recno, 'I1', 1_ip, [1.0_wp], .false.)
      call expect_error('ekaced: an integer column', 'SPICE(WRONGDATATYPE)')
      seg = 2
      call ctx%ekacec(handle, seg, recno, 'I1', 1_ip, ['x'], .false.)
      call expect_error('ekacec: an integer column', 'SPICE(WRONGDATATYPE)')
      ! unknown columns
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'NOPE', 1_ip, [1_ip], .false.)
      call expect_error('ekacei: no such column')
      seg = 2
      call ctx%ekaced(handle, seg, recno, 'NOPE', 1_ip, [1.0_wp], .false.)
      call expect_error('ekaced: no such column')
      seg = 2
      call ctx%ekacec(handle, seg, recno, 'NOPE', 1_ip, ['x'], .false.)
      call expect_error('ekacec: no such column')
      ! null values not allowed
      seg = 2
      call ctx%ekaced(handle, seg, recno, 'DA', 2_ip, [1.0_wp, 2.0_wp], .true.)
      call expect_error('ekaced: a null value where none is allowed')
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'I2', 1_ip, [1_ip], .true.)
      call expect_error('ekacei: a null value where none is allowed')
      seg = 2
      call ctx%ekacec(handle, seg, recno, 'C2', 1_ip, ['x'], .true.)
      call expect_error('ekacec: a null value where none is allowed')
      ! wrong sizes
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'IA', 2_ip, [1_ip, 2_ip], .false.)
      call expect_error('ekacei: two values for an entry of three')
      seg = 2
      call ctx%ekaced(handle, seg, recno, 'DA', 3_ip, [1.0_wp, 2.0_wp, 3.0_wp], .false.)
      call expect_error('ekaced: three values for an entry of two')
      seg = 2
      call ctx%ekacec(handle, seg, recno, 'CA', 1_ip, ['x'], .false.)
      call expect_error('ekacec: one value for an entry of two')
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'IV', 0_ip, [1_ip], .false.)
      call expect_error('ekacei: no values')
      ! a scalar entry has size 1: NVALS must be 1 (SPICELIB took the
      ! first of several values), but is ignored for a null entry, also
      ! of an array column (SPICELIB wanted the array's size)
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'I1', 2_ip, [7_ip, 8_ip], .false.)
      call expect_error('ekacei: two values for a scalar', 'SPICE(INVALIDCOUNT)')
      seg = 2
      call ctx%ekaced(handle, seg, recno, 'D1', 0_ip, [7.0_wp], .false.)
      call expect_error('ekaced: no values for a scalar', 'SPICE(INVALIDCOUNT)')
      seg = 2
      call ctx%ekacec(handle, seg, recno, 'C1', 3_ip, ['a', 'b', 'c'], .false.)
      call expect_error('ekacec: three values for a scalar', 'SPICE(INVALIDCOUNT)')
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'I1', 1_ip, [7_ip], .false.)
      call check(no_error('ekacei: one value for a scalar'), 'ekacei: one value for a scalar')
      call check(read_i(handle, 2_ip, recno, 'I1') == 7, 'ekacei: the value of a scalar')
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'IA', 1_ip, [0_ip], .true.)
      call check(no_error('ekacei: a null array entry, nvals 1'), 'ekacei: a null array entry with NVALS = 1')
      seg = 2
      call ctx%ekaced(handle, seg, recno, 'DV', 0_ip, [0.0_wp], .true.)
      call check(no_error('ekaced: a null entry, nvals 0'), 'ekaced: a null variable-size entry with NVALS = 0')
      ! a string longer than the column's is truncated, as documented
      ! (EKACEC)
      seg = 2
      call ctx%ekacec(handle, seg, recno, 'C1', 1_ip, ['a string longer than twelve'], .false.)
      call check(no_error('ekacec: a string too long'), 'ekacec: a string too long')
      call check(read_c(handle, 2_ip, recno, 'C1') == 'a string lon', 'ekacec: a string truncated')
      ! a column entry added twice
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'I2', 1_ip, [1_ip], .false.)
      call check(no_error('ekacei I2'), 'add an entry')
      seg = 2
      call ctx%ekacei(handle, seg, recno, 'I2', 1_ip, [2_ip], .false.)
      call expect_error('ekacei: an entry added twice')
      ! records and segments out of range
      seg = 2
      rec = 1000
      call ctx%ekacei(handle, seg, rec, 'I2', 1_ip, [1_ip], .false.)
      call expect_error('ekacei: record 1000')
      ! a segment out of range, or a handle not of an EK (SPICELIB went on
      ! after ZZEKSDSC's error, to loop over an undefined column count: a
      ! hang)
      call bad_segments(handle)
      seg = 9
      call ctx%ekappr(handle, seg, rec)
      call expect_error('ekappr: segment 9')
      call ctx%ekinsr(handle, 2_ip, 0_ip)
      call expect_error('ekinsr: record 0')
      call ctx%ekinsr(handle, 2_ip, 1000_ip)
      call expect_error('ekinsr: record 1000')
      call ctx%ekinsr(handle, 0_ip, 1_ip)
      call expect_error('ekinsr: segment 0')
      rec = 0
      call ctx%ekdelr(handle, 2_ip, rec)
      call expect_error('ekdelr: record 0')
      rec = 1000
      call ctx%ekdelr(handle, 2_ip, rec)
      call expect_error('ekdelr: record 1000')
      rec = 1
      call ctx%ekdelr(handle, 7_ip, rec)
      call expect_error('ekdelr: segment 7')
      ! updates
      seg = 2
      call ctx%ekucei(handle, seg, 1_ip, 'D1', 1_ip, [1_ip], .false.)
      call expect_error('ekucei: a double precision column', 'SPICE(WRONGDATATYPE)')
      seg = 2
      call ctx%ekuced(handle, seg, 1_ip, 'C1', 1_ip, [1.0_wp], .false.)
      call expect_error('ekuced: a character column', 'SPICE(WRONGDATATYPE)')
      seg = 2
      call ctx%ekucec(handle, seg, 1_ip, 'D1', 1_ip, ['x'], .false.)
      call expect_error('ekucec: a double precision column', 'SPICE(WRONGDATATYPE)')
      ! a null value in a column without nulls, the old entry not null
      ! (SPICELIB checked NULLS_OK only when the old entry was null); the
      ! entry is unchanged
      call update_errors(handle, rows_b(1))
      seg = 2
      call ctx%ekuced(handle, seg, 1_ip, 'DA', 1_ip, [1.0_wp], .false.)
      call expect_error('ekuced: one value for an entry of two')
      seg = 2
      call ctx%ekucec(handle, seg, 1_ip, 'NOPE', 1_ip, ['x'], .false.)
      call expect_error('ekucec: no such column')
      seg = 2
      call ctx%ekucei(handle, seg, 5000_ip, 'I2', 1_ip, [1_ip], .false.)
      call expect_error('ekucei: record 5000')
      ! the record appended is completed, or the file would not close
      ! (I1, C1 and I2 are set: update every entry)
      call put_record(handle, 2_ip, recno, 1999_ip, .true.)
      ! fast load errors
      call ctx%ekifld(handle, 'FAST', 1_ip, 3_ip, ['X'], ['DATATYPE = INTEGER'], segno, rcptrs)
      call check(no_error('ekifld'), 'ekifld: a second fast load')
      call ctx%ekacld(handle, segno, 'X', [1.0_wp, 2.0_wp, 3.0_wp], [1_ip, 1_ip, 1_ip], &
                      [.false., .false., .false.], rcptrs, wkindx)
      call expect_error('ekacld: an integer column', 'SPICE(WRONGDATATYPE)')
      call ctx%ekaclc(handle, segno, 'X', ['a', 'b', 'c'], [1_ip, 1_ip, 1_ip], [.false., .false., .false.], &
                      rcptrs, wkindx)
      call expect_error('ekaclc: an integer column', 'SPICE(WRONGDATATYPE)')
      call ctx%ekacli(handle, segno, 'Y', [1_ip, 2_ip, 3_ip], [1_ip, 1_ip, 1_ip], [.false., .false., .false.], &
                      rcptrs, wkindx)
      call expect_error('ekacli: no such column')
      ! the null flags of a column without nulls are ignored, as EKACL*
      ! document (no error, unlike EKACEI): the value is stored
      call ctx%ekacli(handle, segno, 'X', [1_ip, 2_ip, 3_ip], [1_ip, 1_ip, 1_ip], [.false., .true., .false.], &
                      rcptrs, wkindx)
      call check(no_error('ekacli: a null flag in a column without nulls'), &
                 'ekacli: a null flag in a column without nulls')
      call ctx%ekffld(handle, segno, rcptrs)
      call check(no_error('ekffld'), 'ekffld: the second fast load')
      call ctx%ekifld(handle, 'FAST2', 2_ip, 3_ip, ['X', 'Y'], ['DATATYPE = INTEGER', 'DATATYPE = INTEGER'], &
                      segno, rcptrs)
      call ctx%ekacli(handle, segno, 'X', [1_ip, 2_ip, 3_ip], [1_ip, 1_ip, 1_ip], [.false., .false., .false.], &
                      rcptrs, wkindx)
      call ctx%ekffld(handle, segno, rcptrs)
      call expect_error('ekffld: a column missing')
      call ctx%ekifld(handle, 'FAST3', 1_ip, 0_ip, ['X'], ['DATATYPE = INTEGER'], segno, rcptrs)
      call expect_error('ekifld: no rows')
      call ctx%ekcls(handle)
      call short_ignore()
      ! a file open for reading
      call ctx%ekopr(file, hr)
      if (.not. no_error('ekopr')) then
         call check(.false., 'ekopr: the EK closed after the error tests')
         return
      end if
      seg = 1
      call ctx%ekappr(hr, seg, rec)
      call expect_error('ekappr: a file open for reading')
      seg = 1
      call ctx%ekucei(hr, seg, 1_ip, 'I2', 1_ip, [5_ip], .false.)
      call expect_error('ekucei: a file open for reading')
      rec = 1
      call ctx%ekdelr(hr, 1_ip, rec)
      call expect_error('ekdelr: a file open for reading')
      call ctx%ekcls(hr)
      call short_ignore()
      ! no such files
      call ctx%ekopr('test_ek_write_none.bes', hr)
      call expect_error('ekopr: no such file')
      call ctx%ekopw('test_ek_write_none.bes', hr)
      call expect_error('ekopw: no such file')
   end subroutine test_write_errors

   !> True if the entry of column `col` of a record holds the values of
   !> row `id`.
   logical function entry_ok(handle, segno, recno, col, id)
      integer(ip), intent(in) :: handle  !! the EK
      integer(ip), intent(in) :: segno  !! the segment
      integer(ip), intent(in) :: recno  !! the record
      character(*), intent(in) :: col  !! the column
      integer(ip), intent(in) :: id  !! the row
      integer(ip) :: j, n, nvals, seg, ivals(10), iexp(10)
      real(wp) :: dvals(10), dexp(10)
      character(maxlen) :: cvals(4), cexp(4)
      logical :: isnull, expnull
      j = findloc(cols, col, dim=1)
      seg = segno
      select case (types(j))
      case ('I')
         call entry_i(col, id, n, iexp, expnull)
         call ctx%ekrcei(handle, seg, recno, col, nvals, ivals, isnull)
         entry_ok = expnull .or. (nvals == n .and. all(ivals(1:n) == iexp(1:n)))
      case ('D')
         call entry_d(col, id, n, dexp, expnull)
         call ctx%ekrced(handle, seg, recno, col, nvals, dvals, isnull)
         entry_ok = expnull .or. (nvals == n .and. all(dvals(1:n) == dexp(1:n)))
      case default
         call entry_c(col, id, n, cexp, expnull)
         call ctx%ekrcec(handle, seg, recno, col, nvals, cvals, isnull)
         entry_ok = expnull .or. (nvals == n .and. all(cvals(1:n) == cexp(1:n)))
      end select
      entry_ok = entry_ok .and. (isnull .eqv. expnull) .and. .not. ctx%failed()
   end function entry_ok

   !> Updates of record 1 of segment 2 (row `id`) that are errors: null
   !> values in columns without nulls (SPICELIB allowed them when the old
   !> entry was not null), wrong numbers of values (SPICELIB deleted an
   !> array entry before finding the error). The entries are unchanged.
   subroutine update_errors(handle, id)
      integer(ip), intent(in) :: handle  !! the EK
      integer(ip), intent(in) :: id  !! the row of record 1 of segment 2
      integer(ip) :: seg
      seg = 2
      call ctx%ekucei(handle, seg, 1_ip, 'I2', 1_ip, [5_ip], .true.)
      call expect_error('ekucei: a null value in a column without nulls', 'SPICE(BADATTRIBUTE)')
      call check(entry_ok(handle, 2_ip, 1_ip, 'I2', id), 'ekucei: I2 unchanged after the error')
      seg = 2
      call ctx%ekuced(handle, seg, 1_ip, 'DA', 2_ip, [1.0_wp, 2.0_wp], .true.)
      call expect_error('ekuced: a null value in a column without nulls', 'SPICE(BADATTRIBUTE)')
      call check(entry_ok(handle, 2_ip, 1_ip, 'DA', id), 'ekuced: DA unchanged after the error')
      seg = 2
      call ctx%ekucec(handle, seg, 1_ip, 'C2', 1_ip, ['x'], .true.)
      call expect_error('ekucec: a null value in a column without nulls', 'SPICE(BADATTRIBUTE)')
      call check(entry_ok(handle, 2_ip, 1_ip, 'C2', id), 'ekucec: C2 unchanged after the error')
      seg = 2
      call ctx%ekuced(handle, seg, 1_ip, 'T1', 1_ip, [1.0_wp], .true.)
      call expect_error('ekuced: a null value in a time column without nulls', 'SPICE(BADATTRIBUTE)')
      call check(entry_ok(handle, 2_ip, 1_ip, 'T1', id), 'ekuced: T1 unchanged after the error')
      seg = 2
      call ctx%ekucei(handle, seg, 1_ip, 'IA', 2_ip, [1_ip, 2_ip], .false.)
      call expect_error('ekucei: two values for an entry of three', 'SPICE(INVALIDCOUNT)')
      call check(entry_ok(handle, 2_ip, 1_ip, 'IA', id), 'ekucei: IA unchanged after the error')
      seg = 2
      call ctx%ekucec(handle, seg, 1_ip, 'CA', 3_ip, ['x', 'y', 'z'], .false.)
      call expect_error('ekucec: three values for an entry of two', 'SPICE(INVALIDCOUNT)')
      call check(entry_ok(handle, 2_ip, 1_ip, 'CA', id), 'ekucec: CA unchanged after the error')
      seg = 2
      call ctx%ekucei(handle, seg, 1_ip, 'I1', 2_ip, [1_ip, 2_ip], .false.)
      call expect_error('ekucei: two values for a scalar', 'SPICE(INVALIDCOUNT)')
      call check(entry_ok(handle, 2_ip, 1_ip, 'I1', id), 'ekucei: I1 unchanged after the error')
      seg = 2
      call ctx%ekucei(handle, seg, 1_ip, 'IV', 0_ip, [1_ip], .false.)
      call expect_error('ekucei: no values', 'SPICE(INVALIDCOUNT)')
      call check(entry_ok(handle, 2_ip, 1_ip, 'IV', id), 'ekucei: IV unchanged after the error')
   end subroutine update_errors

   !> The writers and readers with a segment out of range, or a handle
   !> not of an open EK: an error each, no hang.
   subroutine bad_segments(handle)
      integer(ip), intent(in) :: handle  !! the EK, open for writing, with two segments
      integer(ip) :: k, h, seg, nvals, ivals(3), rcptrs(1), wkindx(1)
      real(wp) :: dvals(3)
      character(8) :: cvals(3)
      logical :: isnull
      character(20) :: what
      do k = 1, 3
         select case (k)
         case (1)
            h = handle
            seg = 9
            what = 'segment 9'
         case (2)
            h = handle
            seg = 0
            what = 'segment 0'
         case default
            h = 123456
            seg = 1
            what = 'a bad handle'
         end select
         call ctx%ekacei(h, seg, 1_ip, 'I2', 1_ip, [1_ip], .false.)
         call expect_error('ekacei: '//what)
         call ctx%ekaced(h, seg, 1_ip, 'D2', 1_ip, [1.0_wp], .false.)
         call expect_error('ekaced: '//what)
         call ctx%ekacec(h, seg, 1_ip, 'C2', 1_ip, ['x'], .false.)
         call expect_error('ekacec: '//what)
         call ctx%ekucei(h, seg, 1_ip, 'I2', 1_ip, [1_ip], .false.)
         call expect_error('ekucei: '//what)
         call ctx%ekuced(h, seg, 1_ip, 'D2', 1_ip, [1.0_wp], .false.)
         call expect_error('ekuced: '//what)
         call ctx%ekucec(h, seg, 1_ip, 'C2', 1_ip, ['x'], .false.)
         call expect_error('ekucec: '//what)
         call ctx%ekrcei(h, seg, 1_ip, 'I2', nvals, ivals, isnull)
         call expect_error('ekrcei: '//what)
         call ctx%ekrced(h, seg, 1_ip, 'D2', nvals, dvals, isnull)
         call expect_error('ekrced: '//what)
         call ctx%ekrcec(h, seg, 1_ip, 'C2', nvals, cvals, isnull)
         call expect_error('ekrcec: '//what)
         rcptrs = 0
         call ctx%ekacli(h, seg, 'I2', [1_ip], [1_ip], [.false.], rcptrs, wkindx)
         call expect_error('ekacli: '//what)
         call ctx%ekacld(h, seg, 'D2', [1.0_wp], [1_ip], [.false.], rcptrs, wkindx)
         call expect_error('ekacld: '//what)
         call ctx%ekaclc(h, seg, 'C2', ['x'], [1_ip], [.false.], rcptrs, wkindx)
         call expect_error('ekaclc: '//what)
      end do
   end subroutine bad_segments

   !> The first value of an integer entry, read with [[ekrcei]].
   integer(ip) function read_i(handle, segno, recno, column)
      integer(ip), intent(in) :: handle  !! the EK
      integer(ip), intent(in) :: segno  !! the segment
      integer(ip), intent(in) :: recno  !! the record
      character(*), intent(in) :: column  !! the column
      integer(ip) :: seg, nvals, ivals(10)
      logical :: isnull
      seg = segno
      ivals = -huge(1_ip)
      call ctx%ekrcei(handle, seg, recno, column, nvals, ivals, isnull)
      read_i = ivals(1)
   end function read_i

   !> The first value of a character entry, read with [[ekrcec]].
   function read_c(handle, segno, recno, column) result(value)
      integer(ip), intent(in) :: handle  !! the EK
      integer(ip), intent(in) :: segno  !! the segment
      integer(ip), intent(in) :: recno  !! the record
      character(*), intent(in) :: column  !! the column
      character(40) :: value  !! the value
      integer(ip) :: seg, nvals
      character(maxlen) :: cvals(4)
      logical :: isnull
      seg = segno
      cvals = ' '
      call ctx%ekrcec(handle, seg, recno, column, nvals, cvals, isnull)
      value = cvals(1)
   end function read_c

   !> Reset an error that may have been signaled.
   subroutine short_ignore()
      character(80) :: short
      short = short_error()
   end subroutine short_ignore

   !> The readers' errors.
   subroutine test_read_errors()
      integer(ip) :: handle, seg, nvals, ivals(10)
      real(wp) :: dvals(10)
      character(maxlen) :: cvals(4)
      logical :: isnull
      call ctx%ekopr(file, handle)
      seg = 1
      call ctx%ekrcei(handle, seg, 1_ip, 'D1', nvals, ivals, isnull)
      call expect_error('ekrcei: a double precision column', 'SPICE(WRONGDATATYPE)')
      seg = 1
      call ctx%ekrced(handle, seg, 1_ip, 'C1', nvals, dvals, isnull)
      call expect_error('ekrced: a character column', 'SPICE(WRONGDATATYPE)')
      seg = 1
      call ctx%ekrcec(handle, seg, 1_ip, 'I1', nvals, cvals, isnull)
      call expect_error('ekrcec: an integer column', 'SPICE(WRONGDATATYPE)')
      seg = 1
      call ctx%ekrcei(handle, seg, 1_ip, 'NOPE', nvals, ivals, isnull)
      call expect_error('ekrcei: no such column')
      ! records out of range (SPICELIB read on through an undefined record
      ! pointer after ZZEKTRDP's error); segments: see test_write_errors
      seg = 1
      call ctx%ekrcec(handle, seg, 100000_ip, 'C1', nvals, cvals, isnull)
      call expect_error('ekrcec: record 100000', 'SPICE(INDEXOUTOFRANGE)')
      seg = 1
      call ctx%ekrcec(handle, seg, 0_ip, 'CV', nvals, cvals, isnull)
      call expect_error('ekrcec: record 0, a variable-length string', 'SPICE(INDEXOUTOFRANGE)')
      seg = 1
      call ctx%ekrcec(handle, seg, 100000_ip, 'CA', nvals, cvals, isnull)
      call expect_error('ekrcec: record 100000, an array', 'SPICE(INDEXOUTOFRANGE)')
      seg = 2
      call ctx%ekrced(handle, seg, 0_ip, 'D1', nvals, dvals, isnull)
      call expect_error('ekrced: record 0', 'SPICE(INDEXOUTOFRANGE)')
      seg = 2
      call ctx%ekrced(handle, seg, 100000_ip, 'DV', nvals, dvals, isnull)
      call expect_error('ekrced: record 100000, an array', 'SPICE(INDEXOUTOFRANGE)')
      seg = 1
      call ctx%ekrcei(handle, seg, 100000_ip, 'I1', nvals, ivals, isnull)
      call expect_error('ekrcei: record 100000', 'SPICE(INDEXOUTOFRANGE)')
      seg = 1
      call ctx%ekrcei(handle, seg, -1_ip, 'IV', nvals, ivals, isnull)
      call expect_error('ekrcei: record -1, an array', 'SPICE(INDEXOUTOFRANGE)')
      call cached_lookups(handle)
      ! the time column read as doubles
      seg = 2
      call ctx%ekrced(handle, seg, 1_ip, 'T1', nvals, dvals, isnull)
      call check(no_error('ekrced T1') .and. nvals == 1, 'ekrced: a time column')
      call ctx%ekcls(handle)
   end subroutine test_read_errors

   !> Record pointer lookups in a file open for reading, which ZZEKTRLK
   !> caches: a failed lookup between two in the same leaf of a tree
   !> does not spoil the second (SPICELIB kept the cache of the first
   !> after the page buffer was overwritten).
   subroutine cached_lookups(handle)
      integer(ip), intent(in) :: handle  !! the EK, open for reading
      integer(ip) :: segdsc(sdscsz), tree, key, ptr, expected
      call zzeksdsc(ctx, handle, 1_ip, segdsc)
      tree = segdsc(rtidx)
      do key = 100, 120
         call zzektrdp(ctx, handle, tree, key + 1, expected)
         call zzektrdp(ctx, handle, tree, key, ptr)
         call zzektrdp(ctx, handle, tree, 100000_ip, ptr)
         call check(short_error() == 'SPICE(INDEXOUTOFRANGE)', 'zzektrdp: key 100000')
         call zzektrdp(ctx, handle, tree, key + 1, ptr)
         if (ptr /= expected) then
            call check(.false., 'zzektrdp: a lookup after a failed one, key '//str(key + 1))
            exit
         end if
      end do
      call check(no_error('cached lookups'), 'zzektrdp: lookups after failed ones')
   end subroutine cached_lookups

   !> Column and segment declarations that are rejected.
   subroutine test_declaration_errors()
      integer(ip) :: handle, segno, i, rcptrs(2)
      character(80), parameter :: bad(*) = [character(80) :: &
         'INDEXED = TRUE', &
         'DATATYPE', &
         'DATATYPE = ', &
         'DATATYPE = COMPLEX', &
         'DATATYPE = CHARACTER*(X)', &
         'DATATYPE = INTEGER, SIZE', &
         'DATATYPE = INTEGER, SIZE = X', &
         'DATATYPE = CHARACTER*(*), SIZE = VARIABLE', &
         'DATATYPE = INTEGER, NULLS_OK', &
         'DATATYPE = INTEGER, NULLS_OK = MAYBE', &
         'DATATYPE = INTEGER, INDEXED', &
         'DATATYPE = INTEGER, INDEXED = MAYBE', &
         'DATATYPE = INTEGER, SIZE = 2, INDEXED = TRUE', &
         'DATATYPE = INTEGER, FIXED_COUNT', &
         'DATATYPE = INTEGER, FIXED_COUNT = MAYBE', &
         'DATATYPE = INTEGER, SIZE = 3, FIXED_COUNT = TRUE', &
         'DATATYPE = INTEGER SIZE = 2', &
         'DATATYPE = INTEGER, FIXED_COUNT = YES']
      ! Declarations SPICELIB accepted, which are errors (EKBSEG's
      ! exception 8, arrays of variable-length strings, unknown and
      ! repeated keywords): SPICE(BADCOLUMNDECL)
      character(80), parameter :: bad_decl(*) = [character(80) :: &
         'DATATYPE = CHARACTER*(0)', &
         'DATATYPE = CHARACTER*(-3)', &
         'DATATYPE = INTEGER, SIZE = 0', &
         'DATATYPE = DOUBLE PRECISION, SIZE = -2', &
         'DATATYPE = CHARACTER*(*), SIZE = 2', &
         'DATATYPE = INTEGER, COLOR = RED', &
         'COLOR = RED, DATATYPE = INTEGER', &
         'DATATYPE = INTEGER, DATATYPE = INTEGER', &
         'DATATYPE = INTEGER, NULLS_OK = TRUE, NULLS_OK = FALSE', &
         'DATATYPE = INTEGER,, NULLS_OK = TRUE']
      ! accepted: the limits (no upper limit on a string length in
      ! PEPPER), and a trailing comma
      character(80), parameter :: accepted(*) = [character(80) :: &
         'DATATYPE = CHARACTER*(1)', &
         'DATATYPE = CHARACTER*(1024)', &
         'DATATYPE = CHARACTER*(5000)', &
         'DATATYPE = CHARACTER*(*), SIZE = 1', &
         'DATATYPE = INTEGER, SIZE = 1', &
         'DATATYPE = INTEGER, SIZE = 1000', &
         'DATATYPE = INTEGER,', &
         'datatype = integer, nulls_ok = true']
      call ctx%ekopn(file2, file2, 0_ip, handle)
      do i = 1, size(bad)
         call ctx%ekbseg(handle, 'BAD', 1_ip, ['X'], [bad(i)], segno)
         call expect_error('ekbseg: the declaration '//trim(bad(i)))
      end do
      do i = 1, size(bad_decl)
         call ctx%ekbseg(handle, 'BAD', 1_ip, ['X'], [bad_decl(i)], segno)
         call expect_error('ekbseg: the declaration '//trim(bad_decl(i)), 'SPICE(BADCOLUMNDECL)')
      end do
      ! (SPICELIB signaled SPICE(BADCOLUMDECL), misspelled, for a missing
      ! DATATYPE)
      call ctx%ekbseg(handle, 'BAD', 1_ip, ['X'], ['SIZE = 2'], segno)
      call expect_error('ekbseg: no DATATYPE', 'SPICE(BADCOLUMNDECL)')
      do i = 1, size(accepted)
         call ctx%ekbseg(handle, 'ODD', 1_ip, ['X'], [accepted(i)], segno)
         call check(no_error('ekbseg: '//accepted(i)), 'ekbseg: the declaration '//trim(accepted(i)))
      end do
      ! good declarations with every option
      call ctx%ekbseg(handle, 'GOOD', 4_ip, ['A', 'B', 'C', 'D'], [character(80) :: &
         'DATATYPE = INTEGER, INDEXED = FALSE, NULLS_OK = FALSE', &
         'DATATYPE = DOUBLE PRECISION, SIZE = 4, NULLS_OK = FALSE', &
         'DATATYPE = CHARACTER*(10), INDEXED = TRUE, NULLS_OK = TRUE', &
         'DATATYPE = INTEGER, FIXED_COUNT = FALSE'], segno)
      call check(no_error('ekbseg GOOD'), 'ekbseg: declarations with every option')
      ! segments rejected
      call ctx%ekbseg(handle, 'T', 0_ip, ['X'], ['DATATYPE = INTEGER'], segno)
      call expect_error('ekbseg: no columns')
      ! a column name twice, in any case (SPICELIB did not check that the
      ! names are distinct)
      call ctx%ekbseg(handle, 'T2', 2_ip, ['X', 'X'], ['DATATYPE = INTEGER', 'DATATYPE = INTEGER'], segno)
      call expect_error('ekbseg: a column name twice', 'SPICE(DUPLICATECOLUMN)')
      call ctx%ekbseg(handle, 'T2', 3_ip, ['Ab', 'B ', 'aB'], [character(20) :: 'DATATYPE = INTEGER', &
                      'DATATYPE = INTEGER', 'DATATYPE = TIME'], segno)
      call expect_error('ekbseg: a column name twice, in another case', 'SPICE(DUPLICATECOLUMN)')
      call ctx%ekifld(handle, 'T2', 2_ip, 2_ip, ['X', 'X'], ['DATATYPE = INTEGER', 'DATATYPE = INTEGER'], &
                      segno, rcptrs)
      call expect_error('ekifld: a column name twice', 'SPICE(DUPLICATECOLUMN)')
      call ctx%ekbseg(handle, 'T', 1_ip, ['1X'], ['DATATYPE = INTEGER'], segno)
      call expect_error('ekbseg: a column name not starting with a letter')
      call ctx%ekbseg(handle, 'T', 1_ip, ['X-Y'], ['DATATYPE = INTEGER'], segno)
      call expect_error('ekbseg: a column name with a hyphen')
      call ctx%ekbseg(handle, 'T', 1_ip, [repeat('X', 40)], ['DATATYPE = INTEGER'], segno)
      call expect_error('ekbseg: a column name too long')
      call ctx%ekbseg(handle, repeat('T', 70), 1_ip, ['X'], ['DATATYPE = INTEGER'], segno)
      call expect_error('ekbseg: a table name too long')
      call ctx%ekbseg(handle, 'T T', 1_ip, ['X'], ['DATATYPE = INTEGER'], segno)
      call expect_error('ekbseg: a table name with a blank')
      ! a fixed-count column in a segment started by EKBSEG (a segment of
      ! type 2, which only the fast load can fill; SPICELIB accepted it)
      call ctx%ekbseg(handle, 'T3', 1_ip, ['X'], ['DATATYPE = INTEGER, FIXED_COUNT = TRUE'], segno)
      call expect_error('ekbseg: a fixed-count column', 'SPICE(BADCOLUMNDECL)')
      call ctx%ekbseg(handle, 'T3', 1_ip, ['X'], ['DATATYPE = INTEGER, FIXED_COUNT = FALSE'], segno)
      call check(no_error('ekbseg: FIXED_COUNT = FALSE'), 'ekbseg: FIXED_COUNT = FALSE')
      call ctx%ekifld(handle, 'T', 2_ip, 2_ip, ['X', 'Y'], [character(40) :: 'DATATYPE = INTEGER, FIXED_COUNT = TRUE', &
                      'DATATYPE = INTEGER'], segno, rcptrs)
      call expect_error('ekifld: fixed-count and other columns')
      call ctx%ekcls(handle)
      call short_ignore()
   end subroutine test_declaration_errors

   !> Deletions from a fast-loaded segment (SPICELIB's ZZEKFF01 left the
   !> link counts of its record pointer pages at 0, and EKDELR freed such
   !> a page at each deletion from it: the free list was corrupted, so a
   !> new segment got number 1 and EKFFLD failed). With `spicelib_file`,
   !> the counts are set to 0 first, as in a file written by SPICELIB:
   !> EKDELR counts the pointers on the page instead. Then a new segment
   !> and a record are added, and everything is read back from the file
   !> reopened, and queried.
   subroutine test_fast_load_deletions(spicelib_file)
      logical, intent(in) :: spicelib_file  !! zero the link counts first
      integer(ip), parameter :: n = 100
      integer(ip) :: handle, segno, seg, rcptrs(n), wkindx(n), i, base, nlinks, recno, nvals, ival(1)
      integer(ip) :: pages(n), p1
      integer(ip), allocatable :: ids(:)
      logical :: isnull, ok, nlflgs(n)
      character(20) :: what
      what = merge('fast load, SPICELIB ', 'fast load           ', spicelib_file)
      call delete_file(file3)
      call ctx%ekopn(file3, file3, 0_ip, handle)
      call ctx%ekifld(handle, 'FL', 1_ip, n, ['N'], ['DATATYPE = INTEGER, INDEXED = TRUE'], segno, rcptrs)
      nlflgs = .false.
      call ctx%ekacli(handle, segno, 'N', [(10*i, i = 1, n)], [(1_ip, i = 1, n)], nlflgs, rcptrs, wkindx)
      call ctx%ekffld(handle, segno, rcptrs)
      call check(no_error(trim(what)//': write'), trim(what)//': write the segment')
      ! the record pointer pages: one link per record pointer on a page
      do i = 1, n
         call zzekpgpg(ctx, ek_int, rcptrs(i) + 1, pages(i), base)
      end do
      p1 = pages(1)
      call check(pages(n) /= p1, trim(what)//': two record pointer pages')
      do i = 1, n
         if (i > 1) then
            if (pages(i) == pages(i - 1)) cycle
         end if
         call zzekglnk(ctx, handle, ek_int, pages(i), nlinks)
         call check(nlinks == count(pages == pages(i)), trim(what)//': the link count of a record pointer page')
         if (spicelib_file) call zzekslnk(ctx, handle, ek_int, pages(i), 0_ip)
      end do
      ids = [(10*i, i = 1, n)]
      ! every record of the last page (it is freed once), 20 and 19, 5 to 1
      do i = n, 1, -1
         if (pages(i) == pages(n) .or. i == 20 .or. i == 19 .or. i <= 5) then
            recno = i
            call ctx%ekdelr(handle, segno, recno)
            ids = [ids(:i - 1), ids(i + 1:)]
         end if
      end do
      call check(no_error(trim(what)//': ekdelr'), trim(what)//': delete records')
      call zzekglnk(ctx, handle, ek_int, p1, nlinks)
      call check(nlinks == count(pages == p1) - 7, trim(what)//': the link count after the deletions')
      call ctx%ekcls(handle)
      ! a new segment, and a record appended to the first
      call ctx%ekopw(file3, handle)
      call ctx%ekifld(handle, 'FL2', 1_ip, 3_ip, ['M'], ['DATATYPE = INTEGER'], seg, rcptrs)
      call check(no_error(trim(what)//': ekifld') .and. seg == 2, trim(what)//': a new segment is number 2')
      call ctx%ekacli(handle, seg, 'M', [1_ip, 2_ip, 3_ip], [1_ip, 1_ip, 1_ip], nlflgs, rcptrs, wkindx)
      call ctx%ekffld(handle, seg, rcptrs)
      call check(no_error(trim(what)//': ekffld'), trim(what)//': fill the new segment')
      seg = 1
      call ctx%ekappr(handle, seg, recno)
      call ctx%ekacei(handle, seg, recno, 'N', 1_ip, [5000_ip], .false.)
      ids = [ids, 5000_ip]
      call check(no_error(trim(what)//': append') .and. ctx%eknseg(handle) == 2, trim(what)//': append a record')
      call ctx%ekcls(handle)
      ! read back
      call ctx%ekopr(file3, handle)
      call check(no_error(trim(what)//': ekopr') .and. ctx%eknseg(handle) == 2, trim(what)//': two segments')
      ok = .true.
      do i = 1, size(ids)
         seg = 1
         call ctx%ekrcei(handle, seg, i, 'N', nvals, ival, isnull)
         ok = ok .and. nvals == 1 .and. ival(1) == ids(i) .and. .not. isnull
      end do
      do i = 1, 3
         seg = 2
         call ctx%ekrcei(handle, seg, i, 'M', nvals, ival, isnull)
         ok = ok .and. nvals == 1 .and. ival(1) == i
      end do
      call check(ok .and. no_error(trim(what)//': read'), trim(what)//': the values read back')
      call ctx%ekcls(handle)
      ! queries on the index
      call spice%eklef(file3, handle)
      call count_query('SELECT N FROM FL', size(ids, kind=ip))
      call count_query('SELECT N FROM FL WHERE N >= 200', count(ids >= 200, kind=ip))
      call count_query('SELECT N FROM FL WHERE N < 300', count(ids < 300, kind=ip))
      call count_query('SELECT M FROM FL2', 3_ip)
      call spice%ekuef(handle)
      call check(no_error(trim(what)//': queries'), trim(what)//': queries')
   end subroutine test_fast_load_deletions

   !> Fixed-count columns (only the fast load writes them): records out
   !> of range are errors (SPICELIB did not check the record number for
   !> these classes).
   subroutine test_fixed_count()
      integer(ip) :: handle, segno, seg, rcptrs(3), wkindx(3), nvals, ival(1)
      real(wp) :: dval(1)
      character(8) :: cval(1)
      logical :: isnull
      call delete_file(file3)
      call ctx%ekopn(file3, file3, 0_ip, handle)
      call ctx%ekifld(handle, 'FC', 3_ip, 3_ip, [character(2) :: 'I', 'D', 'C'], [character(60) :: &
                      'DATATYPE = INTEGER, FIXED_COUNT = TRUE', &
                      'DATATYPE = DOUBLE PRECISION, FIXED_COUNT = TRUE', &
                      'DATATYPE = CHARACTER*(4), FIXED_COUNT = TRUE'], segno, rcptrs)
      call ctx%ekacli(handle, segno, 'I', [1_ip, 2_ip, 3_ip], [1_ip, 1_ip, 1_ip], [.false., .false., .false.], &
                      rcptrs, wkindx)
      call ctx%ekacld(handle, segno, 'D', [1.5_wp, 2.5_wp, 3.5_wp], [1_ip, 1_ip, 1_ip], &
                      [.false., .false., .false.], rcptrs, wkindx)
      call ctx%ekaclc(handle, segno, 'C', [character(4) :: 'a', 'b', 'c'], [1_ip, 1_ip, 1_ip], &
                      [.false., .false., .false.], rcptrs, wkindx)
      call ctx%ekffld(handle, segno, rcptrs)
      call ctx%ekcls(handle)
      call check(no_error('fixed count: write'), 'fixed count: write the segment')
      call ctx%ekopr(file3, handle)
      seg = 1
      call ctx%ekrcei(handle, seg, 3_ip, 'I', nvals, ival, isnull)
      call check(no_error('fixed count: ekrcei') .and. ival(1) == 3, 'fixed count: ekrcei, record 3')
      seg = 1
      call ctx%ekrced(handle, seg, 2_ip, 'D', nvals, dval, isnull)
      call check(no_error('fixed count: ekrced') .and. abs(dval(1) - 2.5_wp) < 1.0e-12_wp, &
                 'fixed count: ekrced, record 2')
      seg = 1
      call ctx%ekrcec(handle, seg, 1_ip, 'C', nvals, cval, isnull)
      call check(no_error('fixed count: ekrcec') .and. cval(1) == 'a', 'fixed count: ekrcec, record 1')
      seg = 1
      call ctx%ekrcei(handle, seg, 4_ip, 'I', nvals, ival, isnull)
      call expect_error('fixed count: ekrcei, record 4', 'SPICE(INDEXOUTOFRANGE)')
      seg = 1
      call ctx%ekrced(handle, seg, 0_ip, 'D', nvals, dval, isnull)
      call expect_error('fixed count: ekrced, record 0', 'SPICE(INDEXOUTOFRANGE)')
      seg = 1
      call ctx%ekrcec(handle, seg, 4_ip, 'C', nvals, cval, isnull)
      call expect_error('fixed count: ekrcec, record 4', 'SPICE(INDEXOUTOFRANGE)')
      call ctx%ekcls(handle)
   end subroutine test_fixed_count

   !> A scratch EK: written, read back, and gone when closed.
   subroutine test_scratch_ek()
      integer(ip) :: handle, segno, recno, nvals, ivals(3), seg
      logical :: isnull
      call ctx%ekops(handle)
      call check(no_error('ekops'), 'open a scratch EK')
      call ctx%ekbseg(handle, 'SCR', 1_ip, ['N'], ['DATATYPE = INTEGER, SIZE = VARIABLE'], segno)
      call ctx%ekappr(handle, segno, recno)
      call ctx%ekacei(handle, segno, recno, 'N', 3_ip, [4_ip, 5_ip, 6_ip], .false.)
      seg = segno
      call ctx%ekrcei(handle, seg, recno, 'N', nvals, ivals, isnull)
      call check(no_error('scratch EK') .and. nvals == 3 .and. all(ivals == [4, 5, 6]), 'a scratch EK read back')
      call ctx%ekcls(handle)
      call check(no_error('ekcls scratch'), 'close a scratch EK')
   end subroutine test_scratch_ek

end program test_ek_write
