!> The EK query manager: tables with columns of every class (scalars and
!> arrays, fixed and variable size, indexed or not, nulls allowed) are
!> written to two EKs, loaded with the instance's [[eklef]], and queried
!> with [[ekfind]]: every relational operator, AND/OR/NOT nesting,
!> ORDER BY on several columns, joins of two and three tables, time
!> values given as time strings, and malformed queries (parse and
!> semantic errors). The rows found are compared with those computed
!> here from the data written.
program test_ek_query

   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context
   use pepper_test_kernels, only: write_lsk, delete_file
   use pepper_inc_ekattdsc, only: adscsz, attcls, atttyp, attlen, attsiz, attidx, attnfl

   implicit none

   character(*), parameter :: file_a = 'test_ek_query_a.bes'  !! EMP and DEPTS
   character(*), parameter :: file_b = 'test_ek_query_b.bes'  !! more of EMP, PROJ and FIX
   character(*), parameter :: file_c = 'test_ek_query_c.bes'  !! files that do not load
   character(*), parameter :: lsk = 'test_ek_query.tls'
   !> The employees of the first segment of EMP, in the order written.
   integer(ip), parameter :: ids_a(10) = [50, 20, 80, 10, 100, 30, 70, 40, 90, 60]
   !> The employees of the second segment of EMP (in the second file).
   integer(ip), parameter :: ids_b(2) = [120, 110]
   !> All employees, sorted.
   integer(ip), parameter :: all_ids(12) = [10, 20, 30, 40, 50, 60, 70, 80, 90, 100, 110, 120]
   character(*), parameter :: names(12) = [character(8) :: 'ALICE', 'BOB', 'CAROL', 'DAVE', 'EVE', &
      'FRANK', 'GRACE', 'HAL', 'IVAN', 'JUDY', 'KEN', 'LEO']
   character(*), parameter :: cities(12) = [character(12) :: 'PARIS', 'ROME', 'OSLO', 'LIMA', &
      'BERN', 'KYIV', 'RIGA', 'NULL', 'CAIRO', 'DELHI', 'PERTH', 'QUITO']
   character(*), parameter :: emp_cols(11) = [character(8) :: 'ID', 'NAME', 'SALARY', 'DEPT', &
      'HIRED', 'NOTE', 'TAGS', 'SCORES', 'CODES', 'RATE', 'CITY']
   character(*), parameter :: emp_decls(11) = [character(80) :: &
      'DATATYPE = INTEGER, INDEXED = TRUE', &
      'DATATYPE = CHARACTER*(16), INDEXED = TRUE', &
      'DATATYPE = DOUBLE PRECISION, INDEXED = TRUE, NULLS_OK = TRUE', &
      'DATATYPE = INTEGER, NULLS_OK = TRUE', &
      'DATATYPE = TIME, INDEXED = TRUE', &
      'DATATYPE = CHARACTER*(*), NULLS_OK = TRUE', &
      'DATATYPE = CHARACTER*(8), SIZE = VARIABLE, NULLS_OK = TRUE', &
      'DATATYPE = DOUBLE PRECISION, SIZE = 3', &
      'DATATYPE = INTEGER, SIZE = VARIABLE, NULLS_OK = TRUE', &
      'DATATYPE = DOUBLE PRECISION', &
      'DATATYPE = CHARACTER*(12), NULLS_OK = TRUE']
   !> The departments (fast load).
   integer(ip), parameter :: deptnos(4) = [1, 2, 3, 4]
   character(*), parameter :: dnames(4) = [character(12) :: 'SALES', 'RESEARCH', 'ADMIN', 'EMPTY']
   real(wp), parameter :: budgets(4) = [1000.0_wp, 3000.0_wp, 2000.0_wp, 500.0_wp]
   !> The projects: number, department, name.
   integer(ip), parameter :: pnos(4) = [1, 2, 3, 4]
   integer(ip), parameter :: pdepts(4) = [1, 2, 2, 5]
   character(*), parameter :: pnames(4) = [character(12) :: 'APOLLO', 'BORG', 'CASSINI', 'DAWN']
   !> The table of fixed-count columns (classes 7, 8, 9).
   integer(ip), parameter :: fis(6) = [5, 3, 9, 1, 7, 2]
   logical, parameter :: fi_null(6) = [.false., .false., .false., .true., .false., .false.]
   real(wp), parameter :: fds(6) = [0.5_wp, 2.5_wp, -1.0_wp, 4.0_wp, 3.0_wp, 1.5_wp]
   character(*), parameter :: fcs(6) = [character(10) :: 'six', 'one', 'four', 'two', 'five', 'three']
   logical, parameter :: fc_null(6) = [.false., .false., .false., .false., .false., .true.]

   type(pepper_instance), target :: spice
   type(pepper_context), pointer :: ctx
   integer(ip) :: ha, hb
   integer :: failures = 0

   ctx => spice%context()
   call delete_file(file_a)
   call delete_file(file_b)
   call delete_file(file_c)
   call delete_file(lsk)
   call write_lsk(lsk)
   call spice%furnsh(lsk)
   call check(.not. ctx%failed(), 'load the LSK')

   call test_no_files()
   call write_file_a()
   call write_file_b()
   call spice%eklef(file_a, ha)
   call check(no_error('eklef A'), 'load EK A')
   call spice%eklef(file_b, hb)
   call check(no_error('eklef B'), 'load EK B')

   call test_tables()

   call test_ekpsel()
   call test_scalar_queries()
   call test_null_queries()
   call test_time_queries()
   call test_nested_queries()
   call test_column_comparisons()
   call test_order_by()
   call test_values()
   call test_fixed_count()
   call test_joins()
   call test_syntax_errors()
   call test_semantic_errors()
   call test_fetch_errors()

   call spice%ekuef(ha)
   call spice%ekuef(hb)
   call check(no_error('ekuef'), 'unload the EKs')
   call test_load_conflicts()

   call spice%unload(lsk)
   call ctx%close_unloaded_files()
   call delete_file(file_a)
   call delete_file(file_b)
   call delete_file(file_c)
   call delete_file(lsk)

   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_ek_query: all checks passed'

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

   ! --- the data -------------------------------------------------------

   !> The index of an employee in [[all_ids]].
   integer(ip) function k_of(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      k_of = id/10
   end function k_of

   !> The salary is null.
   logical function salary_null(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      salary_null = id == 30 .or. id == 70 .or. id == 120
   end function salary_null

   !> An employee's salary.
   real(wp) function salary(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      salary = id*100 + 0.5_wp
   end function salary

   !> The department is null.
   logical function dept_null(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      dept_null = id == 100
   end function dept_null

   !> An employee's department.
   integer(ip) function dept(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      dept = mod(id/10, 3_ip) + 1
   end function dept

   !> An employee's hiring time: midnight UTC, January (id/10), 2000.
   real(wp) function hired(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      character(40) :: utc
      write (utc, '(a, i0, a)') '2000 JAN ', id/10, ' 00:00:00'
      call ctx%str2et(utc, hired)
   end function hired

   !> The note is null.
   logical function note_null(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      note_null = id == 40
   end function note_null

   !> An employee's note (strings of different lengths).
   function note(id) result(s)
      integer(ip), intent(in) :: id  !! the employee's ID
      character(160) :: s
      s = 'Note on ' // trim(names(k_of(id))) // ': ' // repeat('x', id)
   end function note

   !> The tags are null.
   logical function tags_null(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      tags_null = id == 60
   end function tags_null

   !> The number of tags of an employee.
   integer(ip) function ntags(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      ntags = mod(id/10, 4_ip) + 1
   end function ntags

   !> Tag number `j` of an employee.
   function tag(id, j) result(s)
      integer(ip), intent(in) :: id  !! the employee's ID
      integer(ip), intent(in) :: j  !! the number of the tag
      character(8) :: s
      write (s, '(a, i0, a, i0)') 'T', j, '-', id
   end function tag

   !> The codes are null.
   logical function codes_null(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      codes_null = id == 90
   end function codes_null

   !> The city is null.
   logical function city_null(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      city_null = id == 80
   end function city_null

   !> An employee's rate (a non-indexed double).
   real(wp) function rate(id)
      integer(ip), intent(in) :: id  !! the employee's ID
      rate = id/8.0_wp
   end function rate

   !> Write one segment of EMP, record by record.
   subroutine write_emp(handle, ids)
      integer(ip), intent(in) :: handle  !! the EK
      integer(ip), intent(in) :: ids(:)  !! the employees, in the order written
      integer(ip) :: segno, recno, i, j, id
      character(8) :: tags(4)
      call ctx%ekbseg(handle, 'EMP', 11_ip, emp_cols, emp_decls, segno)
      do i = 1, size(ids)
         id = ids(i)
         call ctx%ekappr(handle, segno, recno)
         call ctx%ekacei(handle, segno, recno, 'ID', 1_ip, [id], .false.)
         call ctx%ekacec(handle, segno, recno, 'NAME', 1_ip, [names(k_of(id))], .false.)
         call ctx%ekaced(handle, segno, recno, 'SALARY', 1_ip, [salary(id)], salary_null(id))
         call ctx%ekacei(handle, segno, recno, 'DEPT', 1_ip, [dept(id)], dept_null(id))
         call ctx%ekaced(handle, segno, recno, 'HIRED', 1_ip, [hired(id)], .false.)
         call ctx%ekacec(handle, segno, recno, 'NOTE', 1_ip, [trim(note(id))], note_null(id))
         do j = 1, ntags(id)
            tags(j) = tag(id, j)
         end do
         call ctx%ekacec(handle, segno, recno, 'TAGS', ntags(id), tags, tags_null(id))
         call ctx%ekaced(handle, segno, recno, 'SCORES', 3_ip, &
                         [id + 0.25_wp, id + 0.5_wp, id + 0.75_wp], .false.)
         call ctx%ekacei(handle, segno, recno, 'CODES', id/10, [(id + j, j = 1, id/10)], codes_null(id))
         call ctx%ekaced(handle, segno, recno, 'RATE', 1_ip, [rate(id)], .false.)
         call ctx%ekacec(handle, segno, recno, 'CITY', 1_ip, [cities(k_of(id))], city_null(id))
      end do
   end subroutine write_emp

   !> EK A: EMP (record by record) and DEPTS (fast load).
   subroutine write_file_a()
      integer(ip) :: handle, segno, rcptrs(4), wkindx(4)
      integer(ip), parameter :: ones(4) = 1
      logical, parameter :: nonull(4) = .false.
      call ctx%ekopn(file_a, file_a, 0_ip, handle)
      call write_emp(handle, ids_a)
      call ctx%ekifld(handle, 'DEPTS', 3_ip, 4_ip, [character(8) :: 'DEPTNO', 'DNAME', 'BUDGET'], &
                      [character(60) :: 'DATATYPE = INTEGER, INDEXED = TRUE', &
                       'DATATYPE = CHARACTER*(12), INDEXED = TRUE', &
                       'DATATYPE = DOUBLE PRECISION, INDEXED = TRUE'], segno, rcptrs)
      call ctx%ekacli(handle, segno, 'DEPTNO', deptnos, ones, nonull, rcptrs, wkindx)
      call ctx%ekaclc(handle, segno, 'DNAME', dnames, ones, nonull, rcptrs, wkindx)
      call ctx%ekacld(handle, segno, 'BUDGET', budgets, ones, nonull, rcptrs, wkindx)
      call ctx%ekffld(handle, segno, rcptrs)
      call ctx%ekcls(handle)
      call check(no_error('write EK A'), 'write EK A')
   end subroutine write_file_a

   !> EK B: more of EMP, PROJ, and FIX (fixed-count columns, fast load).
   subroutine write_file_b()
      integer(ip) :: handle, segno, recno, i, rcptrs(6), wkindx(6)
      integer(ip), parameter :: ones(6) = 1
      call ctx%ekopn(file_b, file_b, 0_ip, handle)
      call write_emp(handle, ids_b)
      call ctx%ekbseg(handle, 'PROJ', 3_ip, [character(8) :: 'PNO', 'DEPTNO', 'PNAME'], &
                      [character(60) :: 'DATATYPE = INTEGER', 'DATATYPE = INTEGER, INDEXED = TRUE', &
                       'DATATYPE = CHARACTER*(12)'], segno)
      do i = 1, size(pnos)
         call ctx%ekappr(handle, segno, recno)
         call ctx%ekacei(handle, segno, recno, 'PNO', 1_ip, [pnos(i)], .false.)
         call ctx%ekacei(handle, segno, recno, 'DEPTNO', 1_ip, [pdepts(i)], .false.)
         call ctx%ekacec(handle, segno, recno, 'PNAME', 1_ip, [pnames(i)], .false.)
      end do
      call ctx%ekifld(handle, 'FIX', 3_ip, 6_ip, [character(8) :: 'FI', 'FD', 'FC'], &
                      [character(70) :: 'DATATYPE = INTEGER, FIXED_COUNT = TRUE, NULLS_OK = TRUE', &
                       'DATATYPE = DOUBLE PRECISION, FIXED_COUNT = TRUE', &
                       'DATATYPE = CHARACTER*(10), FIXED_COUNT = TRUE, NULLS_OK = TRUE'], segno, rcptrs)
      call ctx%ekacli(handle, segno, 'FI', fis, ones, fi_null, rcptrs, wkindx)
      call ctx%ekacld(handle, segno, 'FD', fds, ones, [(.false., i = 1, 6)], rcptrs, wkindx)
      call ctx%ekaclc(handle, segno, 'FC', fcs, ones, fc_null, rcptrs, wkindx)
      call ctx%ekffld(handle, segno, rcptrs)
      call ctx%ekcls(handle)
      call check(no_error('write EK B'), 'write EK B')
   end subroutine write_file_b

   ! --- queries --------------------------------------------------------

   !> Run a query whose first selected column is an integer; check that
   !> the rows are those expected, in that order.
   subroutine expect_ids(query, expected, distinct)
      character(*), intent(in) :: query  !! the query
      integer(ip), intent(in) :: expected(:)  !! the values of the first column, in order
      !> compare only the distinct values (a row found twice counted once:
      !> see [[test_nested_queries]])
      logical, intent(in), optional :: distinct
      integer(ip) :: nmrows, row, ival, n
      logical :: error, null, found, ok
      character(1840) :: errmsg
      integer(ip), allocatable :: got(:)
      call ctx%ekfind(query, nmrows, error, errmsg)
      if (error .or. ctx%failed()) then
         call check(.false., 'query: '//query//' -> '//trim(errmsg))
         if (ctx%failed()) ok = no_error(query)
         return
      end if
      allocate (got(nmrows))
      ok = .true.
      n = 0
      do row = 1, nmrows
         call ctx%ekgi(1_ip, row, 1_ip, ival, null, found)
         ok = ok .and. found
         if (null) ival = -huge(1_ip)
         if (present(distinct)) then
            if (distinct .and. n > 0) then
               if (any(got(:n) == ival)) cycle
            end if
         end if
         n = n + 1
         got(n) = ival
      end do
      got = got(:n)
      ok = ok .and. n == size(expected)
      if (ok) ok = all(got == expected)
      if (.not. ok) then
         print '(a, *(1x, i0))', '   expected:', expected
         print '(a, *(1x, i0))', '   got:     ', got
      end if
      call check(ok, 'query: '//query)
   end subroutine expect_ids

   !> Run a query, with no check of its rows (only that it is accepted).
   subroutine run_only(query)
      character(*), intent(in) :: query  !! the query
      integer(ip) :: nmrows
      logical :: error
      character(1840) :: errmsg
      call ctx%ekfind(query, nmrows, error, errmsg)
      call check(.not. error .and. no_error(query), 'query: '//query)
   end subroutine run_only

   !> Run a query that must be rejected: its error flag set, a message,
   !> and no error signaled.
   subroutine expect_error(query, contains)
      character(*), intent(in) :: query  !! the query
      character(*), intent(in), optional :: contains  !! a part of the expected message
      integer(ip) :: nmrows
      logical :: error, ok
      character(1840) :: errmsg
      call ctx%ekfind(query, nmrows, error, errmsg)
      ok = error .and. errmsg /= ' '
      if (present(contains)) ok = ok .and. index(errmsg, contains) > 0
      if (.not. ok) print '(4a)', '   query: ', query, ' -> ', trim(errmsg)
      if (ctx%failed()) then
         ok = no_error(query) .and. ok
      end if
      call check(ok, 'error expected: '//query)
   end subroutine expect_error

   !> The IDs of the employees with a property, sorted.
   function ids_where(mask) result(ids)
      logical, intent(in) :: mask(:)  !! the property, for each of [[all_ids]]
      integer(ip), allocatable :: ids(:)
      ids = pack(all_ids, mask)
   end function ids_where

   !> Sort employees on a column (a stable sort): null values first, as
   !> the EK orders them (null values precede all others), last when
   !> descending.
   function order(ids, column, descending) result(out)
      integer(ip), intent(in) :: ids(:)  !! the IDs, in their secondary order
      character(*), intent(in) :: column  !! the column: ID, NAME, SALARY, DEPT, RATE, CITY or NOTE
      logical, intent(in) :: descending  !! sort in descending order
      integer(ip), allocatable :: out(:)
      integer(ip) :: i, j, ti
      logical :: swap
      out = ids
      do i = 2, size(out)
         j = i
         do while (j > 1)
            if (descending) then
               swap = less(column, out(j - 1), out(j))
            else
               swap = less(column, out(j), out(j - 1))
            end if
            if (.not. swap) exit
            ti = out(j); out(j) = out(j - 1); out(j - 1) = ti
            j = j - 1
         end do
      end do
   end function order

   !> In the order of a column, the value of employee `a` precedes that
   !> of employee `b` (see [[order]]).
   logical function less(column, a, b)
      character(*), intent(in) :: column  !! the column
      integer(ip), intent(in) :: a  !! an employee
      integer(ip), intent(in) :: b  !! another employee
      logical :: na, nb
      select case (column)
      case ('SALARY'); na = salary_null(a); nb = salary_null(b)
      case ('DEPT'); na = dept_null(a); nb = dept_null(b)
      case ('CITY'); na = city_null(a); nb = city_null(b)
      case ('NOTE'); na = note_null(a); nb = note_null(b)
      case default; na = .false.; nb = .false.
      end select
      if (na .or. nb) then
         less = na .and. .not. nb
         return
      end if
      select case (column)
      case ('ID'); less = a < b
      case ('NAME'); less = names(k_of(a)) < names(k_of(b))
      case ('SALARY'); less = salary(a) < salary(b)
      case ('DEPT'); less = dept(a) < dept(b)
      case ('RATE'); less = rate(a) < rate(b)
      case ('CITY'); less = cities(k_of(a)) < cities(k_of(b))
      case ('NOTE'); less = note(a) < note(b)
      case default; less = .false.
      end select
   end function less

   !> EKFIND with no EK loaded: an error is signaled.
   subroutine test_no_files()
      integer(ip) :: nmrows, n
      logical :: error
      character(1840) :: errmsg
      ! (the table is not found: a semantic error, before the search
      ! that would signal SPICE(NOLOADEDFILES))
      call ctx%ekfind('SELECT ID FROM EMP', nmrows, error, errmsg)
      call check(error .and. index(errmsg, 'not currently loaded') > 0 .and. no_error('ekfind'), &
                 'ekfind with no EK loaded: an error')
      call ctx%ekntab(n)
      call check(no_error('ekntab') .and. n == 0, 'no tables loaded')
   end subroutine test_no_files

   !> The loaded tables and their columns.
   subroutine test_tables()
      integer(ip) :: n, i, ccount, attdsc(adscsz)
      character(64) :: table, column
      logical :: seen(4)
      call ctx%ekntab(n)
      call check(n == 4, 'four tables loaded')
      seen = .false.
      do i = 1, n
         call ctx%ektnam(i, table)
         select case (table)
         case ('EMP'); seen(1) = .true.
         case ('DEPTS'); seen(2) = .true.
         case ('PROJ'); seen(3) = .true.
         case ('FIX'); seen(4) = .true.
         end select
      end do
      call check(all(seen), 'the four tables by name')
      call ctx%ekccnt('EMP', ccount)
      call check(ccount == 11, 'EMP has 11 columns')
      call ctx%ekccnt('emp', ccount)
      call check(ccount == 11, 'table names are case-insensitive')
      do i = 1, ccount
         call ctx%ekcii('EMP', i, column, attdsc)
         select case (column)
         case ('NAME')
            call check(attdsc(attcls) == 3 .and. attdsc(atttyp) == 1 .and. attdsc(attlen) == 16 &
                       .and. attdsc(attsiz) == 1 .and. attdsc(attidx) /= -1, 'ekcii: NAME')
         case ('TAGS')
            call check(attdsc(attcls) == 6 .and. attdsc(attsiz) == -1 .and. attdsc(attnfl) /= -1, &
                       'ekcii: TAGS')
         case ('SCORES')
            call check(attdsc(attcls) == 5 .and. attdsc(attsiz) == 3, 'ekcii: SCORES')
         case ('CODES')
            call check(attdsc(attcls) == 4, 'ekcii: CODES')
         case ('HIRED')
            call check(attdsc(atttyp) == 4, 'ekcii: HIRED is a time')
         end select
      end do
      call check(no_error('ekcii'), 'ekcii')
      ! errors
      call ctx%ektnam(0_ip, table)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ektnam: index 0')
      call ctx%ektnam(5_ip, table)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ektnam: index 5')
      call ctx%ekccnt('NOSUCH', ccount)
      call check(short_error() == 'SPICE(TABLENOTLOADED)', 'ekccnt: no such table')
      call ctx%ekcii('NOSUCH', 1_ip, column, attdsc)
      call check(short_error() == 'SPICE(TABLENOTLOADED)', 'ekcii: no such table')
      call ctx%ekcii('EMP', 12_ip, column, attdsc)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekcii: index 12')
   end subroutine test_tables

   !> EKPSEL: the selected columns' types, classes, tables and names.
   subroutine test_ekpsel()
      integer(ip) :: n, xbegs(10), xends(10)
      character(8) :: xtypes(10), xclass(10)
      character(64) :: tabs(10), cols(10)
      logical :: error
      character(1840) :: errmsg
      character(*), parameter :: q = 'SELECT E.ID, D.DNAME, E.SALARY, HIRED, E.TAGS FROM EMP E, DEPTS D'
      call ctx%ekpsel(q, n, xbegs, xends, xtypes, xclass, tabs, cols, error, errmsg)
      call check(.not. error .and. n == 5, 'ekpsel: 5 columns')
      if (n == 5) then
         call check(xtypes(1) == 'INT' .and. xtypes(2) == 'CHR' .and. xtypes(3) == 'DP' &
                    .and. xtypes(4) == 'TIME' .and. xtypes(5) == 'CHR', 'ekpsel: types')
         call check(all(xclass(1:5) == 'COL'), 'ekpsel: classes')
         call check(tabs(1) == 'EMP' .and. tabs(2) == 'DEPTS' .and. tabs(4) == 'EMP', 'ekpsel: tables')
         call check(cols(1) == 'ID' .and. cols(2) == 'DNAME' .and. cols(5) == 'TAGS', 'ekpsel: columns')
         call check(q(xbegs(2):xends(2)) == 'D.DNAME' .and. q(xbegs(4):xends(4)) == 'HIRED', &
                    'ekpsel: positions')
      end if
      call ctx%ekpsel('SELECT FROM EMP', n, xbegs, xends, xtypes, xclass, tabs, cols, error, errmsg)
      call check(error .and. errmsg /= ' ', 'ekpsel: a parse error')
      call ctx%ekpsel('SELECT NOPE FROM EMP', n, xbegs, xends, xtypes, xclass, tabs, cols, error, errmsg)
      call check(error .and. errmsg /= ' ', 'ekpsel: a semantic error')
      call check(no_error('ekpsel'), 'ekpsel: no error signaled')
   end subroutine test_ekpsel

   !> One-column constraints with every relational operator, on indexed
   !> and non-indexed columns of each type.
   subroutine test_scalar_queries()
      integer(ip) :: i, d(12)
      real(wp) :: s(12), r(12)
      logical :: sn(12), dn(12), cn(12)
      character(12) :: c(12)
      d = [(dept(all_ids(i)), i = 1, 12)]
      dn = [(dept_null(all_ids(i)), i = 1, 12)]
      s = [(salary(all_ids(i)), i = 1, 12)]
      sn = [(salary_null(all_ids(i)), i = 1, 12)]
      r = [(rate(all_ids(i)), i = 1, 12)]
      cn = [(city_null(all_ids(i)), i = 1, 12)]
      c = cities
      call expect_ids('SELECT ID FROM EMP ORDER BY ID', all_ids)
      call expect_ids('select id from emp order by id', all_ids)
      ! an indexed integer column
      call expect_ids('SELECT ID FROM EMP WHERE ID = 50', [50_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ID EQ 50', [50_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ID = 55', [integer(ip) ::])
      call expect_ids('SELECT ID FROM EMP WHERE ID <> 50 ORDER BY ID', ids_where(all_ids /= 50))
      call expect_ids('SELECT ID FROM EMP WHERE ID != 50 ORDER BY ID', ids_where(all_ids /= 50))
      call expect_ids('SELECT ID FROM EMP WHERE ID NE 50 ORDER BY ID', ids_where(all_ids /= 50))
      call expect_ids('SELECT ID FROM EMP WHERE ID < 40 ORDER BY ID', ids_where(all_ids < 40))
      call expect_ids('SELECT ID FROM EMP WHERE ID LT 40 ORDER BY ID', ids_where(all_ids < 40))
      call expect_ids('SELECT ID FROM EMP WHERE ID <= 40 ORDER BY ID', ids_where(all_ids <= 40))
      call expect_ids('SELECT ID FROM EMP WHERE ID LE 40 ORDER BY ID', ids_where(all_ids <= 40))
      call expect_ids('SELECT ID FROM EMP WHERE ID > 80 ORDER BY ID', ids_where(all_ids > 80))
      call expect_ids('SELECT ID FROM EMP WHERE ID GT 80 ORDER BY ID', ids_where(all_ids > 80))
      call expect_ids('SELECT ID FROM EMP WHERE ID >= 80 ORDER BY ID', ids_where(all_ids >= 80))
      call expect_ids('SELECT ID FROM EMP WHERE ID GE 80 ORDER BY ID', ids_where(all_ids >= 80))
      call expect_ids('SELECT ID FROM EMP WHERE ID < 5 ORDER BY ID', [integer(ip) ::])
      call expect_ids('SELECT ID FROM EMP WHERE ID > 500 ORDER BY ID', [integer(ip) ::])
      call expect_ids('SELECT ID FROM EMP WHERE ID <= 120 ORDER BY ID', all_ids)
      call expect_ids('SELECT ID FROM EMP WHERE ID >= 10 ORDER BY ID', all_ids)
      ! an integer column compared with a real number, indexed (ID) and
      ! not (DEPT): the same rows as the comparison of the numbers
      ! (SPICELIB rounded the number for an indexed column: ID < 40.2
      ! missed 40, ID = 40.2 matched 40)
      call real_comparisons(d, dn)
      call expect_ids('SELECT ID FROM EMP WHERE ID < 40.0 ORDER BY ID', ids_where(all_ids < 40))
      call expect_ids('SELECT ID FROM EMP WHERE ID <= 40.0 ORDER BY ID', ids_where(all_ids <= 40))
      call expect_ids('SELECT ID FROM EMP WHERE ID > 80.0 ORDER BY ID', ids_where(all_ids > 80))
      call expect_ids('SELECT ID FROM EMP WHERE ID >= 80.0 ORDER BY ID', ids_where(all_ids >= 80))
      call expect_ids('SELECT ID FROM EMP WHERE ID <> 80.0 ORDER BY ID', ids_where(all_ids /= 80))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT < 1.5 ORDER BY ID', ids_where(dn .or. d < 1.5_wp))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT > 1.5 ORDER BY ID', ids_where(.not. dn .and. d > 1.5_wp))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT = 1.4 ORDER BY ID', [integer(ip) ::])
      call expect_ids('SELECT ID FROM EMP WHERE ID = 5.0D1', [50_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ID BETWEEN 30 AND 60 ORDER BY ID', &
                      ids_where(all_ids >= 30 .and. all_ids <= 60))
      call expect_ids('SELECT ID FROM EMP WHERE ID NOT BETWEEN 30 AND 60 ORDER BY ID', &
                      ids_where(all_ids < 30 .or. all_ids > 60))
      ! (the bounds of BETWEEN may be given in either order)
      call expect_ids('SELECT ID FROM EMP WHERE ID BETWEEN 60 AND 30 ORDER BY ID', [30_ip, 40_ip, 50_ip, 60_ip])
      ! a non-indexed integer column with nulls
      call expect_ids('SELECT ID FROM EMP WHERE DEPT = 2 ORDER BY ID', ids_where(.not. dn .and. d == 2))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT <> 2 ORDER BY ID', ids_where(dn .or. d /= 2))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT < 2 ORDER BY ID', ids_where(dn .or. d < 2))
      ! (null values are less than all others, and equal to each other)
      call expect_ids('SELECT ID FROM EMP WHERE DEPT <= 2 ORDER BY ID', ids_where(dn .or. d <= 2))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT > 2 ORDER BY ID', ids_where(.not. dn .and. d > 2))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT >= 2 ORDER BY ID', ids_where(.not. dn .and. d >= 2))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT = 2.0 ORDER BY ID', ids_where(.not. dn .and. d == 2))
      ! an indexed double column with nulls
      call expect_ids('SELECT ID FROM EMP WHERE SALARY = 5000.5', [50_ip])
      call expect_ids('SELECT ID FROM EMP WHERE SALARY > 5000 ORDER BY ID', ids_where(.not. sn .and. s > 5000))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY >= 5000.5 ORDER BY ID', &
                      ids_where(.not. sn .and. s >= 5000.5_wp))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY < 5000 ORDER BY ID', ids_where(sn .or. s < 5000))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY <= 4000.5 ORDER BY ID', &
                      ids_where(sn .or. s <= 4000.5_wp))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY <> 4000.5 ORDER BY ID', &
                      ids_where(sn .or. s /= 4000.5_wp))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY < 6000 AND SALARY > 2000 ORDER BY ID', &
                      ids_where(.not. sn .and. s < 6000 .and. s > 2000))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY = 9000 ORDER BY ID', [integer(ip) ::])
      ! an indexed double column compared with an integer
      call expect_ids('SELECT ID FROM EMP WHERE SALARY < 4001 ORDER BY ID', ids_where(sn .or. s < 4001))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY > 4001 ORDER BY ID', ids_where(.not. sn .and. s > 4001))
      ! a non-indexed double column
      call expect_ids('SELECT ID FROM EMP WHERE RATE > 7.5 ORDER BY ID', ids_where(r > 7.5_wp))
      call expect_ids('SELECT ID FROM EMP WHERE RATE <= 5 ORDER BY ID', ids_where(r <= 5))
      call expect_ids('SELECT ID FROM EMP WHERE RATE = 5 ORDER BY ID', ids_where(r == 5))
      call expect_ids('SELECT ID FROM EMP WHERE RATE BETWEEN 2 AND 6 ORDER BY ID', ids_where(r >= 2 .and. r <= 6))
      ! an indexed character column
      call expect_ids('SELECT ID FROM EMP WHERE NAME = ''EVE''', [50_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME = "EVE"', [50_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME = "eve"', [integer(ip) ::])
      call expect_ids('SELECT ID FROM EMP WHERE NAME < "CAROL" ORDER BY ID', [10_ip, 20_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME <= "CAROL" ORDER BY ID', [10_ip, 20_ip, 30_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME > "IVAN" ORDER BY ID', [100_ip, 110_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME >= "IVAN" ORDER BY ID', [90_ip, 100_ip, 110_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME <> "IVAN" ORDER BY ID', ids_where(all_ids /= 90))
      call expect_ids('SELECT ID FROM EMP WHERE NAME BETWEEN "B" AND "E" ORDER BY ID', [20_ip, 30_ip, 40_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME LIKE "*A*" ORDER BY ID', &
                      [10_ip, 30_ip, 40_ip, 60_ip, 70_ip, 80_ip, 90_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME LIKE "%A%" ORDER BY ID', [80_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME NOT LIKE "*A*" ORDER BY ID', &
                      [20_ip, 50_ip, 100_ip, 110_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME LIKE "J*"', [100_ip])
      ! a non-indexed character column with nulls
      call expect_ids('SELECT ID FROM EMP WHERE CITY = "OSLO"', [30_ip])
      call expect_ids('SELECT ID FROM EMP WHERE CITY < "M" ORDER BY ID', ids_where(cn .or. c < 'M'))
      call expect_ids('SELECT ID FROM EMP WHERE CITY >= "M" ORDER BY ID', ids_where(.not. cn .and. c >= 'M'))
      call expect_ids('SELECT ID FROM EMP WHERE CITY LIKE "*R*" ORDER BY ID', &
                      ids_where(.not. cn .and. index(c, 'R') > 0))
      call expect_ids('SELECT ID FROM EMP WHERE CITY NOT LIKE "*R*" ORDER BY ID', &
                      ids_where(.not. cn .and. index(c, 'R') == 0))
      call expect_ids('SELECT ID FROM EMP WHERE CITY = "NULL"', [integer(ip) ::])
      ! a variable-length string column
      call expect_ids('SELECT ID FROM EMP WHERE NOTE LIKE "Note on B*" ORDER BY ID', [20_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOTE > "Note on J" ORDER BY ID', [100_ip, 110_ip, 120_ip])
   end subroutine test_scalar_queries

   !> Integer columns compared with non-integral numbers, indexed (ID)
   !> and not (DEPT, with null values, which are less than all others):
   !> the rows are those the numbers' comparison gives, with every
   !> relational operator and BETWEEN.
   subroutine real_comparisons(d, dn)
      integer(ip), intent(in) :: d(12)  !! DEPT of each of [[all_ids]]
      logical, intent(in) :: dn(12)  !! DEPT is null
      character(*), parameter :: xs(*) = [character(6) :: '40.2', '39.8', '40.5', '79.9', '80.5', '-3.5', &
         '1.5', '2.5', '0.5', '125.7', '9.99', '1.0D-3', '-1.5']
      character(*), parameter :: ops(*) = [character(2) :: '=', '<>', '<', '<=', '>', '>=']
      integer(ip) :: i, k
      real(wp) :: x, a(12), dd(12)
      character(6) :: xbuf
      logical :: id_hit(12), dept_hit(12)
      a = real(all_ids, wp)
      dd = real(d, wp)
      do i = 1, size(xs)
         xbuf = xs(i)
         read (xbuf, *) x
         do k = 1, size(ops)
            select case (ops(k))
            case ('=')
               id_hit = a == x
               dept_hit = .not. dn .and. dd == x
            case ('<>')
               id_hit = a /= x
               dept_hit = dn .or. dd /= x
            case ('<')
               id_hit = a < x
               dept_hit = dn .or. dd < x
            case ('<=')
               id_hit = a <= x
               dept_hit = dn .or. dd <= x
            case ('>')
               id_hit = a > x
               dept_hit = .not. dn .and. dd > x
            case default
               id_hit = a >= x
               dept_hit = .not. dn .and. dd >= x
            end select
            call expect_ids('SELECT ID FROM EMP WHERE ID '//trim(ops(k))//' '//trim(xs(i))//' ORDER BY ID', &
                            ids_where(id_hit))
            call expect_ids('SELECT ID FROM EMP WHERE DEPT '//trim(ops(k))//' '//trim(xs(i))//' ORDER BY ID', &
                            ids_where(dept_hit))
         end do
      end do
      call expect_ids('SELECT ID FROM EMP WHERE ID BETWEEN 29.5 AND 60.5 ORDER BY ID', &
                      ids_where(a >= 29.5_wp .and. a <= 60.5_wp))
      call expect_ids('SELECT ID FROM EMP WHERE ID BETWEEN 30.5 AND 59.5 ORDER BY ID', &
                      ids_where(a >= 30.5_wp .and. a <= 59.5_wp))
      call expect_ids('SELECT ID FROM EMP WHERE ID NOT BETWEEN 30.5 AND 59.5 ORDER BY ID', &
                      ids_where(a < 30.5_wp .or. a > 59.5_wp))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT BETWEEN 1.5 AND 2.5 ORDER BY ID', &
                      ids_where(.not. dn .and. dd >= 1.5_wp .and. dd <= 2.5_wp))
      ! the indexed column of the fast-loaded table
      call expect_ids('SELECT DEPTNO FROM DEPTS WHERE DEPTNO < 2.5 ORDER BY DEPTNO', [1_ip, 2_ip])
      call expect_ids('SELECT DEPTNO FROM DEPTS WHERE DEPTNO = 2.5', [integer(ip) ::])
      call expect_ids('SELECT DEPTNO FROM DEPTS WHERE DEPTNO >= 2.5 ORDER BY DEPTNO', [3_ip, 4_ip])
      ! beyond the integers
      call expect_ids('SELECT ID FROM EMP WHERE ID < 1.0D30 ORDER BY ID', all_ids)
      call expect_ids('SELECT ID FROM EMP WHERE ID > -1.0D30 ORDER BY ID', all_ids)
      call expect_ids('SELECT ID FROM EMP WHERE ID >= 1.0D30', [integer(ip) ::])
      call expect_ids('SELECT ID FROM EMP WHERE ID <= -1.0D30', [integer(ip) ::])
   end subroutine real_comparisons

   !> IS NULL, IS NOT NULL, = NULL, <> NULL.
   subroutine test_null_queries()
      integer(ip) :: i
      logical :: sn(12), dn(12)
      sn = [(salary_null(all_ids(i)), i = 1, 12)]
      dn = [(dept_null(all_ids(i)), i = 1, 12)]
      call expect_ids('SELECT ID FROM EMP WHERE SALARY IS NULL ORDER BY ID', ids_where(sn))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY IS NOT NULL ORDER BY ID', ids_where(.not. sn))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY = NULL ORDER BY ID', ids_where(sn))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY != NULL ORDER BY ID', ids_where(.not. sn))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT IS NULL', [100_ip])
      call expect_ids('SELECT ID FROM EMP WHERE DEPT IS NOT NULL ORDER BY ID', ids_where(.not. dn))
      call expect_ids('SELECT ID FROM EMP WHERE CITY IS NULL', [80_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOTE IS NULL', [40_ip])
      call expect_ids('SELECT ID FROM EMP WHERE SALARY IS NULL OR DEPT IS NULL ORDER BY ID', ids_where(sn .or. dn))
      call expect_ids('SELECT ID FROM EMP WHERE NOT SALARY IS NULL ORDER BY ID', ids_where(.not. sn))
      ! a column that does not allow nulls has none
      call expect_ids('SELECT ID FROM EMP WHERE ID IS NULL', [integer(ip) ::])
      call expect_ids('SELECT ID FROM EMP WHERE NAME IS NOT NULL ORDER BY ID', all_ids)
   end subroutine test_null_queries

   !> A time column compared with time strings.
   subroutine test_time_queries()
      call expect_ids('SELECT ID FROM EMP WHERE HIRED < "2000 JAN 4" ORDER BY ID', [10_ip, 20_ip, 30_ip])
      call expect_ids('SELECT ID FROM EMP WHERE HIRED <= "2000 JAN 4 00:00:00" ORDER BY ID', &
                      [10_ip, 20_ip, 30_ip, 40_ip])
      call expect_ids('SELECT ID FROM EMP WHERE HIRED = "2000 JAN 4 00:00:00"', [40_ip])
      call expect_ids('SELECT ID FROM EMP WHERE HIRED > "2000-01-10T12:00" ORDER BY ID', [110_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE HIRED >= "JAN 10, 2000" ORDER BY ID', [100_ip, 110_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE HIRED BETWEEN "2000 JAN 2" AND "2000 JAN 5" ORDER BY ID', &
                      [20_ip, 30_ip, 40_ip, 50_ip])
      call expect_ids('SELECT ID FROM EMP WHERE HIRED NOT BETWEEN "2000 JAN 2" AND "2000 JAN 11" ORDER BY ID', &
                      [10_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE HIRED <> "2000 JAN 1" ORDER BY ID', ids_where(all_ids /= 10))
      call expect_ids('SELECT ID FROM EMP ORDER BY HIRED DESC', all_ids(12:1:-1))
   end subroutine test_time_queries

   !> AND, OR and NOT, nested with parentheses (ZZEKNRML's normalization).
   subroutine test_nested_queries()
      integer(ip) :: i, d(12)
      logical :: dn(12), sn(12)
      d = [(dept(all_ids(i)), i = 1, 12)]
      dn = [(dept_null(all_ids(i)), i = 1, 12)]
      sn = [(salary_null(all_ids(i)), i = 1, 12)]
      call expect_ids('SELECT ID FROM EMP WHERE ID < 30 OR ID > 100 ORDER BY ID', &
                      ids_where(all_ids < 30 .or. all_ids > 100))
      call expect_ids('SELECT ID FROM EMP WHERE (ID < 30 OR ID > 100) AND NOT (NAME = "LEO") ORDER BY ID', &
                      [10_ip, 20_ip, 110_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ( ID < 50 OR ID > 80 ) ORDER BY ID', &
                      ids_where(.not. (all_ids < 50 .or. all_ids > 80)))
      call expect_ids('SELECT ID FROM EMP WHERE NOT ( ID < 50 AND ID > 20 ) ORDER BY ID', &
                      ids_where(.not. (all_ids < 50 .and. all_ids > 20)))
      call expect_ids('SELECT ID FROM EMP WHERE NOT NOT ID = 10', [10_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT (NOT (ID = 10))', [10_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ((((ID = 10))))', [10_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ID BETWEEN 20 AND 110 ORDER BY ID', [10_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ID NOT BETWEEN 20 AND 30 ORDER BY ID', [20_ip, 30_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT NAME LIKE "*A*" ORDER BY ID', &
                      [20_ip, 50_ip, 100_ip, 110_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT NAME NOT LIKE "J*"', [100_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ID <> 40', [40_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ID < 110 ORDER BY ID', [110_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ID <= 110 ORDER BY ID', [120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ID > 20 ORDER BY ID', [10_ip, 20_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ID >= 20 ORDER BY ID', [10_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT SALARY IS NOT NULL ORDER BY ID', ids_where(sn))
      call expect_ids('SELECT ID FROM EMP WHERE NOT ( ( ( ID < 40 ) AND ( DEPT = 2 ) ) OR ' // &
                      '( ( ID >= 90 ) AND ( DEPT IS NULL ) ) ) ORDER BY ID', &
                      ids_where(.not. ((all_ids < 40 .and. .not. dn .and. d == 2) .or. (all_ids >= 90 .and. dn))))
      call expect_ids('SELECT ID FROM EMP WHERE (ID = 10 OR ID = 20) AND (DEPT = 2 OR DEPT = 3) ORDER BY ID', &
                      [10_ip, 20_ip])
      call expect_ids('SELECT ID FROM EMP WHERE (ID = 10 OR ID = 20 OR ID = 30) AND ' // &
                      '(DEPT = 1 OR DEPT = 3) AND (NAME LIKE "*O*" OR NAME LIKE "*L*") ORDER BY ID', &
                      [20_ip, 30_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ID = 10 AND DEPT = 2 OR ID = 20 AND DEPT = 3 OR ID = 30 ' // &
                      'ORDER BY ID', [10_ip, 20_ip, 30_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ((ID = 10 OR ID = 20) AND (DEPT = 2 OR DEPT = 3)) ' // &
                      'AND ID < 60 ORDER BY ID', [30_ip, 40_ip, 50_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ( NOT ( ID > 30 ) ) AND ( NOT ( NAME = "BOB" ) ) ORDER BY ID', &
                      [10_ip, 30_ip])
      ! (a row of the second segment meeting two of the conjunctions is
      ! found once: SPICELIB's ZZEKWEED compared the candidate's segment
      ! vector with itself, and the row was found twice)
      call expect_ids('SELECT ID FROM EMP WHERE NOT (ID BETWEEN 20 AND 100 AND NOT (DEPT = 1)) ORDER BY ID', &
                      ids_where(.not. (all_ids >= 20 .and. all_ids <= 100 .and. .not. (.not. dn .and. d == 1))))
      call expect_ids('SELECT ID FROM EMP WHERE ID > 100 OR DEPT = 1 ORDER BY ID', [30_ip, 60_ip, 90_ip, 110_ip, &
                      120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ID >= 110 OR ID = 120 OR ID < 20 ORDER BY ID', &
                      [10_ip, 110_ip, 120_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ID < 50 OR DEPT = 2 ORDER BY ID', [10_ip, 20_ip, 30_ip, 40_ip, &
                      70_ip])
      call expect_ids('SELECT ID FROM EMP WHERE (ID BETWEEN 20 AND 40) OR (ID BETWEEN 90 AND 100) ORDER BY ID', &
                      [20_ip, 30_ip, 40_ip, 90_ip, 100_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ID = 10 OR ID = 10 OR ID = 10', [10_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ID = 10 AND ID = 20', [integer(ip) ::])
      ! BETWEEN with columns as bounds
      call expect_ids('SELECT ID FROM EMP WHERE ID BETWEEN DEPT AND 50 ORDER BY ID', [10_ip, 20_ip, 30_ip, 40_ip, &
                      50_ip])
      call expect_ids('SELECT E.ID FROM EMP E WHERE E.SALARY BETWEEN E.ID AND 5000 ORDER BY E.ID', &
                      [10_ip, 20_ip, 40_ip])
      call expect_ids('SELECT E.ID FROM EMP E WHERE E.ID NOT BETWEEN E.DEPT AND 30 ORDER BY E.ID', &
                      ids_where(all_ids > 30))
      call expect_ids('SELECT E.ID FROM EMP E WHERE E.ID NOT BETWEEN 30 AND E.SALARY ORDER BY E.ID', &
                      ids_where(all_ids < 30 .or. (sn .and. all_ids > 30)))
      call expect_ids('SELECT ID FROM EMP WHERE NOT (ID BETWEEN 30 AND SALARY) ORDER BY ID', &
                      ids_where(all_ids < 30 .or. (sn .and. all_ids > 30)))
      call expect_ids('SELECT ID FROM EMP WHERE ID BETWEEN 20 AND 40 AND DEPT = 2 ORDER BY ID', [40_ip])
      call expect_ids('SELECT ID FROM EMP WHERE DEPT = 2 AND ID BETWEEN 20 AND 40 OR ID = 10 ORDER BY ID', &
                      [10_ip, 40_ip])
      call expect_ids('SELECT ID FROM EMP WHERE ID = 10 OR ID BETWEEN 20 AND 30 OR (NAME = "EVE") ORDER BY ID', &
                      [10_ip, 20_ip, 30_ip, 50_ip])
      call expect_error('SELECT ID FROM EMP WHERE (ID) = 10')
      call expect_ids('SELECT ID FROM EMP WHERE ID = 10 AND (NAME = "ALICE")', [10_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT (ID = 10 OR NOT (DEPT = 1 AND NOT (ID > 90))) ORDER BY ID', &
                      [30_ip, 60_ip, 90_ip])
      call expect_ids('SELECT ID FROM EMP WHERE (ID = 10 OR ID = 20) AND (ID = 20 OR ID = 30) AND ' // &
                      '(ID = 30 OR ID = 20 OR ID = 10)', [20_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NOT ((ID < 30 OR ID > 90) AND (DEPT = 2 OR DEPT = 3)) ' // &
                      'AND NOT (ID BETWEEN 40 AND 80) ORDER BY ID', [30_ip, 90_ip, 100_ip, 120_ip])
   end subroutine test_nested_queries

   !> Constraints comparing two columns.
   subroutine test_column_comparisons()
      integer(ip) :: i, d(12)
      real(wp) :: r(12), s(12)
      logical :: dn(12), sn(12)
      d = [(dept(all_ids(i)), i = 1, 12)]
      dn = [(dept_null(all_ids(i)), i = 1, 12)]
      r = [(rate(all_ids(i)), i = 1, 12)]
      s = [(salary(all_ids(i)), i = 1, 12)]
      sn = [(salary_null(all_ids(i)), i = 1, 12)]
      call expect_ids('SELECT ID FROM EMP WHERE RATE < DEPT ORDER BY ID', ids_where(.not. dn .and. r < d))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT >= RATE ORDER BY ID', ids_where(.not. dn .and. d >= r))
      call expect_ids('SELECT ID FROM EMP WHERE ID = ID ORDER BY ID', all_ids)
      call expect_ids('SELECT ID FROM EMP WHERE ID <> ID ORDER BY ID', [integer(ip) ::])
      call expect_ids('SELECT ID FROM EMP WHERE SALARY > RATE ORDER BY ID', ids_where(.not. sn .and. s > r))
      call expect_ids('SELECT ID FROM EMP WHERE SALARY <= ID ORDER BY ID', ids_where(sn .or. s <= all_ids))
      call expect_ids('SELECT ID FROM EMP WHERE NAME = NAME AND CITY <> NAME ORDER BY ID', &
                      all_ids)
      call expect_ids('SELECT ID FROM EMP WHERE NAME < CITY ORDER BY ID', &
                      ids_where([(.not. city_null(all_ids(i)) .and. names(i) < cities(i), i = 1, 12)]))
      call expect_ids('SELECT ID FROM EMP WHERE DEPT = DEPT ORDER BY ID', all_ids)
   end subroutine test_column_comparisons

   !> ORDER BY one and several columns, ascending and descending, with
   !> null values.
   subroutine test_order_by()
      call expect_ids('SELECT ID FROM EMP ORDER BY ID DESC', all_ids(12:1:-1))
      call expect_ids('SELECT ID FROM EMP ORDER BY ID ASC', all_ids)
      call expect_ids('SELECT ID FROM EMP ORDER BY NAME', all_ids)
      call expect_ids('SELECT ID FROM EMP ORDER BY NAME DESC', all_ids(12:1:-1))
      call expect_ids('SELECT ID FROM EMP WHERE ID > 50 ORDER BY NAME DESC', [120_ip, 110_ip, 100_ip, 90_ip, &
                      80_ip, 70_ip, 60_ip])
      call expect_ids('SELECT ID FROM EMP ORDER BY SALARY, ID', order(all_ids, 'SALARY', .false.))
      call expect_ids('SELECT ID FROM EMP ORDER BY SALARY DESC, ID', order(all_ids, 'SALARY', .true.))
      call expect_ids('SELECT ID FROM EMP ORDER BY DEPT, ID', order(all_ids, 'DEPT', .false.))
      call expect_ids('SELECT ID FROM EMP ORDER BY DEPT ASC, ID DESC', &
                      order(order(all_ids, 'ID', .true.), 'DEPT', .false.))
      call expect_ids('SELECT ID FROM EMP ORDER BY DEPT DESC, NAME DESC', &
                      order(order(all_ids, 'NAME', .true.), 'DEPT', .true.))
      call expect_ids('SELECT ID FROM EMP ORDER BY DEPT DESC, SALARY, ID', &
                      order(order(all_ids, 'SALARY', .false.), 'DEPT', .true.))
      call expect_ids('SELECT ID FROM EMP ORDER BY DEPT, SALARY DESC, RATE, ID', &
                      order(order(order(all_ids, 'RATE', .false.), 'SALARY', .true.), 'DEPT', .false.))
      call expect_ids('SELECT ID FROM EMP ORDER BY RATE DESC', order(all_ids, 'RATE', .true.))
      call expect_ids('SELECT ID FROM EMP ORDER BY CITY, ID', order(all_ids, 'CITY', .false.))
      call expect_ids('SELECT ID FROM EMP ORDER BY CITY DESC, ID', order(all_ids, 'CITY', .true.))
      call expect_ids('SELECT ID FROM EMP ORDER BY NOTE DESC', order(all_ids, 'NOTE', .true.))
      call expect_ids('SELECT ID FROM EMP ORDER BY NOTE', order(all_ids, 'NOTE', .false.))
      call expect_ids('SELECT ID, NAME FROM EMP WHERE DEPT = 1 ORDER BY HIRED DESC, NAME, ID', &
                      [120_ip, 90_ip, 60_ip, 30_ip])
   end subroutine test_order_by


   !> The values of every column of EMP, fetched with [[ekgi]], [[ekgd]]
   !> and [[ekgc]], with null flags and array entries ([[eknelt]]).
   subroutine test_values()
      integer(ip) :: nmrows, row, id, ival, nelt, j
      real(wp) :: dval
      character(300) :: cval
      character(1840) :: errmsg
      logical :: error, null, found, ok(10)
      call ctx%ekfind('SELECT ID, NAME, SALARY, DEPT, HIRED, NOTE, TAGS, SCORES, CODES, CITY FROM EMP ' // &
                      'ORDER BY ID', nmrows, error, errmsg)
      call check(.not. error .and. nmrows == 12, 'values: 12 rows')
      if (error .or. nmrows /= 12) return
      ok = .true.
      do row = 1, nmrows
         id = all_ids(row)
         call ctx%ekgi(1_ip, row, 1_ip, ival, null, found)
         ok(1) = ok(1) .and. found .and. .not. null .and. ival == id
         call ctx%ekgc(2_ip, row, 1_ip, cval, null, found)
         ok(2) = ok(2) .and. found .and. .not. null .and. cval == names(row)
         call ctx%ekgd(3_ip, row, 1_ip, dval, null, found)
         ok(3) = ok(3) .and. found .and. (null .eqv. salary_null(id))
         if (.not. null) ok(3) = ok(3) .and. dval == salary(id)
         call ctx%ekgi(4_ip, row, 1_ip, ival, null, found)
         ok(4) = ok(4) .and. found .and. (null .eqv. dept_null(id))
         if (.not. null) ok(4) = ok(4) .and. ival == dept(id)
         call ctx%ekgd(5_ip, row, 1_ip, dval, null, found)
         ok(5) = ok(5) .and. found .and. .not. null .and. dval == hired(id)
         call ctx%ekgc(6_ip, row, 1_ip, cval, null, found)
         ok(6) = ok(6) .and. found .and. (null .eqv. note_null(id))
         if (.not. null) ok(6) = ok(6) .and. cval == note(id)
         call ctx%eknelt(7_ip, row, nelt)
         call ctx%ekgc(7_ip, row, 1_ip, cval, null, found)
         ok(7) = ok(7) .and. found .and. (null .eqv. tags_null(id))
         if (.not. null) then
            ok(7) = ok(7) .and. nelt == ntags(id)
            do j = 1, nelt
               call ctx%ekgc(7_ip, row, j, cval, null, found)
               ok(7) = ok(7) .and. found .and. cval == tag(id, j)
            end do
            call ctx%ekgc(7_ip, row, nelt + 1, cval, null, found)
            ok(7) = ok(7) .and. .not. found
         end if
         call ctx%eknelt(8_ip, row, nelt)
         ok(8) = ok(8) .and. nelt == 3
         do j = 1, 3
            call ctx%ekgd(8_ip, row, j, dval, null, found)
            ok(8) = ok(8) .and. found .and. dval == id + 0.25_wp*j
         end do
         call ctx%ekgd(8_ip, row, 4_ip, dval, null, found)
         ok(8) = ok(8) .and. .not. found
         call ctx%eknelt(9_ip, row, nelt)
         call ctx%ekgi(9_ip, row, 1_ip, ival, null, found)
         ok(9) = ok(9) .and. found .and. (null .eqv. codes_null(id))
         if (.not. null) then
            ok(9) = ok(9) .and. nelt == id/10
            do j = 1, nelt
               call ctx%ekgi(9_ip, row, j, ival, null, found)
               ok(9) = ok(9) .and. found .and. ival == id + j
            end do
            call ctx%ekgi(9_ip, row, nelt + 1, ival, null, found)
            ok(9) = ok(9) .and. .not. found
         end if
         call ctx%ekgc(10_ip, row, 1_ip, cval, null, found)
         ok(10) = ok(10) .and. found .and. (null .eqv. city_null(id))
         if (.not. null) ok(10) = ok(10) .and. cval == cities(row)
      end do
      call check(no_error('values'), 'values: no error')
      do j = 1, 10
         call check(ok(j), 'values of column '//emp_cols(merge(j, j + 1, j < 10)))
      end do
   end subroutine test_values

   !> A table of fixed-count columns (classes 7, 8, 9): queries and
   !> [[ekrcei]], [[ekrced]], [[ekrcec]].
   subroutine test_fixed_count()
      integer(ip), parameter :: null_id = -huge(1_ip)
      integer(ip) :: nvals, ivals(2), seg
      real(wp) :: dvals(2)
      character(10) :: cvals(2)
      logical :: isnull
      call expect_ids('SELECT FI FROM FIX ORDER BY FD', [9_ip, 5_ip, 2_ip, 3_ip, 7_ip, null_id])
      call expect_ids('SELECT FI FROM FIX ORDER BY FI DESC', [9_ip, 7_ip, 5_ip, 3_ip, 2_ip, null_id])
      call expect_ids('SELECT FI FROM FIX WHERE FI > 2 ORDER BY FI', [3_ip, 5_ip, 7_ip, 9_ip])
      call expect_ids('SELECT FI FROM FIX WHERE FI <= 3 ORDER BY FI', [null_id, 2_ip, 3_ip])
      call expect_ids('SELECT FI FROM FIX WHERE FI IS NULL', [null_id])
      call expect_ids('SELECT FI FROM FIX WHERE FC IS NULL', [2_ip])
      call expect_ids('SELECT FI FROM FIX WHERE FC LIKE "*o*" ORDER BY FI', [null_id, 3_ip, 9_ip])
      call expect_ids('SELECT FI FROM FIX WHERE FC = "six"', [5_ip])
      call expect_ids('SELECT FI FROM FIX WHERE FC < "one" ORDER BY FC', [2_ip, 7_ip, 9_ip])
      call expect_ids('SELECT FI FROM FIX ORDER BY FC DESC', [null_id, 5_ip, 3_ip, 9_ip, 7_ip, 2_ip])
      call expect_ids('SELECT FI FROM FIX WHERE FD BETWEEN 1 AND 3 ORDER BY FD DESC', [7_ip, 3_ip, 2_ip])
      call expect_ids('SELECT FI FROM FIX WHERE FD > FI ORDER BY FI', [null_id])
      call expect_ids('SELECT FI FROM FIX WHERE FD < FI ORDER BY FI', [2_ip, 3_ip, 5_ip, 7_ip, 9_ip])
      ! the entries read with EKRCE* (segment 3 of EK B)
      seg = 3; call ctx%ekrcei(hb, seg, 3_ip, 'FI', nvals, ivals, isnull)
      call check(nvals == 1 .and. ivals(1) == 9 .and. .not. isnull, 'ekrcei: class 7')
      seg = 3; call ctx%ekrcei(hb, seg, 4_ip, 'FI', nvals, ivals, isnull)
      call check(isnull, 'ekrcei: class 7, null')
      seg = 3; call ctx%ekrced(hb, seg, 5_ip, 'FD', nvals, dvals, isnull)
      call check(nvals == 1 .and. dvals(1) == 3.0_wp .and. .not. isnull, 'ekrced: class 8')
      seg = 3; call ctx%ekrcec(hb, seg, 2_ip, 'FC', nvals, cvals, isnull)
      call check(nvals == 1 .and. cvals(1) == 'one' .and. .not. isnull, 'ekrcec: class 9')
      seg = 3; call ctx%ekrcec(hb, seg, 6_ip, 'FC', nvals, cvals, isnull)
      call check(isnull, 'ekrcec: class 9, null')
      call check(no_error('ekrce* on FIX'), 'ekrce* on FIX: no error')
   end subroutine test_fixed_count

   !> Joins of two and three tables.
   subroutine test_joins()
      integer(ip) :: nmrows, row, ival, i, j
      integer(ip), allocatable :: exp1(:), exp2(:)
      character(300) :: cval
      character(1840) :: errmsg
      logical :: error, null, found, ok
      ! EMP and DEPTS on the department
      call ctx%ekfind('SELECT E.ID, D.DNAME FROM EMP E, DEPTS D WHERE E.DEPT = D.DEPTNO ORDER BY E.ID', &
                      nmrows, error, errmsg)
      exp1 = ids_where([(.not. dept_null(all_ids(i)), i = 1, 12)])
      ok = .not. error .and. nmrows == size(exp1)
      if (ok) then
         do row = 1, nmrows
            call ctx%ekgi(1_ip, row, 1_ip, ival, null, found)
            call ctx%ekgc(2_ip, row, 1_ip, cval, null, found)
            ok = ok .and. ival == exp1(row) .and. cval == dnames(dept(exp1(row)))
         end do
      end if
      call check(ok, 'join EMP and DEPTS')
      ! the same, ordered by the department, with a constraint on DEPTS
      exp1 = [integer(ip) ::]
      exp2 = [integer(ip) ::]
      do j = 2, 3
         do i = 1, 12
            if (.not. dept_null(all_ids(i)) .and. dept(all_ids(i)) == j) then
               exp1 = [exp1, j]
               exp2 = [exp2, all_ids(i)]
            end if
         end do
      end do
      call expect_pairs('SELECT D.DEPTNO, E.ID FROM DEPTS D, EMP E WHERE D.DEPTNO = E.DEPT AND D.BUDGET > 1500 ' // &
                        'ORDER BY D.DEPTNO, E.ID', exp1, exp2)
      call expect_pairs('SELECT D.DEPTNO, E.ID FROM DEPTS D, EMP E WHERE E.DEPT = D.DEPTNO AND ' // &
                        'NOT (D.BUDGET <= 1500) ORDER BY D.DEPTNO DESC, E.ID DESC', exp1(size(exp1):1:-1), &
                        exp2(size(exp2):1:-1))
      ! three tables: the projects' employees
      exp1 = [integer(ip) ::]
      exp2 = [integer(ip) ::]
      do j = 1, size(pnos)
         do i = 1, 12
            if (.not. dept_null(all_ids(i)) .and. dept(all_ids(i)) == pdepts(j)) then
               exp1 = [exp1, pnos(j)]
               exp2 = [exp2, all_ids(i)]
            end if
         end do
      end do
      call expect_pairs('SELECT P.PNO, E.ID FROM EMP E, DEPTS D, PROJ P WHERE E.DEPT = D.DEPTNO AND ' // &
                        'D.DEPTNO = P.DEPTNO ORDER BY P.PNAME, E.ID', exp1, exp2)
      call expect_pairs('SELECT P.PNO, E.ID FROM PROJ P, EMP E, DEPTS D WHERE P.DEPTNO = D.DEPTNO AND ' // &
                        'D.DEPTNO = E.DEPT AND D.DNAME LIKE "*" ORDER BY P.PNO, E.ID', exp1, exp2)
      ! no join constraint: all pairs
      exp1 = [integer(ip) ::]
      exp2 = [integer(ip) ::]
      do i = 4, 1, -1
         do j = 1, 4
            exp1 = [exp1, deptnos(i)]
            exp2 = [exp2, pnos(j)]
         end do
      end do
      call expect_pairs('SELECT D.DEPTNO, P.PNO FROM DEPTS D, PROJ P ORDER BY D.DEPTNO DESC, P.PNO', exp1, exp2)
      ! a constraint other than equality
      call expect_pairs('SELECT D.DEPTNO, P.PNO FROM DEPTS D, PROJ P WHERE D.DEPTNO < P.DEPTNO ' // &
                        'ORDER BY D.DEPTNO, P.PNO', [1_ip, 1_ip, 1_ip, 2_ip, 3_ip, 4_ip], &
                        [2_ip, 3_ip, 4_ip, 4_ip, 4_ip, 4_ip])
      call expect_pairs('SELECT D.DEPTNO, P.PNO FROM DEPTS D, PROJ P WHERE D.DEPTNO >= P.DEPTNO AND ' // &
                        'P.PNO <> 1 ORDER BY D.DEPTNO, P.PNO', [2_ip, 2_ip, 3_ip, 3_ip, 4_ip, 4_ip], &
                        [2_ip, 3_ip, 2_ip, 3_ip, 2_ip, 3_ip])
      ! a table joined with itself
      call expect_pairs('SELECT A.ID, B.ID FROM EMP A, EMP B WHERE A.DEPT = B.DEPT AND A.ID < B.ID AND ' // &
                        'A.ID < 30 ORDER BY A.ID, B.ID', [10_ip, 10_ip, 20_ip, 20_ip, 20_ip], &
                        [40_ip, 70_ip, 50_ip, 80_ip, 110_ip])
      ! an OR across the tables
      call expect_ids('SELECT E.ID FROM EMP E, DEPTS D WHERE E.DEPT = D.DEPTNO AND ' // &
                      '(D.DNAME = "SALES" OR E.ID = 20) ORDER BY E.ID', [20_ip, 30_ip, 60_ip, 90_ip, 120_ip])
      ! unqualified columns, and tables named by their names
      call expect_ids('SELECT ID FROM EMP, DEPTS WHERE DEPT = DEPTNO AND ID < 30 ORDER BY ID', [10_ip, 20_ip])
      call expect_ids('SELECT EMP.ID FROM EMP, DEPTS WHERE EMP.DEPT = DEPTS.DEPTNO AND ' // &
                      'DEPTS.DNAME = "ADMIN" ORDER BY EMP.ID', [20_ip, 50_ip, 80_ip, 110_ip])
      ! comparisons of double and character columns of two tables
      call expect_ids('SELECT D.DEPTNO FROM DEPTS D, EMP E WHERE D.BUDGET < E.SALARY AND E.ID = 20 ' // &
                      'ORDER BY D.DEPTNO', [1_ip, 3_ip, 4_ip])
      call expect_ids('SELECT E.ID FROM EMP E, PROJ P WHERE E.CITY < P.PNAME AND P.PNO = 4 ORDER BY E.ID', &
                      [50_ip, 80_ip, 90_ip])
      ! no rows
      call expect_ids('SELECT E.ID FROM EMP E, DEPTS D WHERE E.DEPT = D.DEPTNO AND D.DEPTNO = 4', [integer(ip) ::])
   end subroutine test_joins

   !> Run a query selecting two integer columns; check both, in order.
   subroutine expect_pairs(query, first, second)
      character(*), intent(in) :: query  !! the query
      integer(ip), intent(in) :: first(:)  !! the expected values of the first column
      integer(ip), intent(in) :: second(:)  !! the expected values of the second column
      integer(ip) :: nmrows, row, i1, i2
      logical :: error, null, found, ok
      character(1840) :: errmsg
      call ctx%ekfind(query, nmrows, error, errmsg)
      ok = .not. error .and. nmrows == size(first)
      if (.not. ok) print '(a, i0, 2a)', '   rows: ', nmrows, ' ', trim(errmsg)
      if (ok) then
         do row = 1, nmrows
            call ctx%ekgi(1_ip, row, 1_ip, i1, null, found)
            call ctx%ekgi(2_ip, row, 1_ip, i2, null, found)
            if (i1 /= first(row) .or. i2 /= second(row)) then
               print '(a, i0, a, 2(1x, i0), a, 2(1x, i0))', '   row ', row, ': got', i1, i2, ' expected', &
                  first(row), second(row)
               ok = .false.
            end if
         end do
      end if
      call check(ok .and. no_error(query), 'query: '//query)
   end subroutine expect_pairs

   !> Malformed queries: their parse errors.
   subroutine test_syntax_errors()
      integer(ip) :: i
      character(4000) :: long
      call expect_error(' ')
      call expect_error('SELECT')
      call expect_error('SELECT ID')
      call expect_error('SELECT ID FROM')
      call expect_error('SELECT ID EMP')
      call expect_error('SELECT ID, FROM EMP')
      call expect_error('SELECT ID FROM EMP,')
      call expect_error('SELECT ID FROM EMP E E')
      ! (the clauses may come in any order; IS means =; a value may be
      ! parenthesized)
      call expect_ids('FROM EMP SELECT ID ORDER BY ID', all_ids)
      call expect_error('SELECT ID FROM EMP WHERE')
      call expect_error('SELECT ID FROM EMP WHERE ID')
      call expect_error('SELECT ID FROM EMP WHERE ID =')
      call expect_error('SELECT ID FROM EMP WHERE ID .LT. 5')
      call expect_error('SELECT ID FROM EMP WHERE 5 < ID')
      call expect_error('SELECT ID FROM EMP WHERE 5 = 5')
      call expect_error('SELECT ID FROM EMP WHERE NAME = ""')
      call expect_error('SELECT ID FROM EMP WHERE NAME = "ABC')
      call expect_error('SELECT ID FROM EMP WHERE ID = 1.5.5')
      call expect_error('SELECT ID FROM EMP ORDER ID')
      call expect_error('SELECT ID FROM EMP ORDER BY')
      call expect_error('SELECT ID FROM EMP ORDER BY ID,')
      call expect_error('SELECT ID FROM EMP ORDER BY ID ASC DESC')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 ORDER BY')
      call expect_error('SELECT ID FROM EMP WHERE ID BETWEEN 5')
      call expect_error('SELECT ID FROM EMP WHERE ID BETWEEN 5 AND')
      call expect_error('SELECT ID FROM EMP WHERE ID BETWEEN 5 OR 6')
      call expect_error('SELECT ID FROM EMP WHERE ID NOT BETWEEN 5')
      call expect_error('SELECT ID FROM EMP WHERE ID NOT BETWEEN AND 5')
      call expect_error('SELECT ID FROM EMP WHERE (ID = 5')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5)')
      call expect_error('SELECT ID FROM EMP WHERE ()')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 AND')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 OR')
      call expect_error('SELECT ID FROM EMP WHERE AND ID = 5')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 AND OR ID = 6')
      call expect_error('SELECT ID FROM EMP WHERE NOT')
      call expect_error('SELECT ID FROM EMP WHERE ID NOT 5')
      call expect_ids('SELECT ID FROM EMP WHERE ID IS 50', [50_ip])
      call expect_error('SELECT ID FROM EMP WHERE ID IS NOT')
      call expect_error('SELECT ID FROM EMP WHERE ID IS')
      call expect_error('SELECT ID FROM EMP WHERE NAME LIKE')
      call expect_error('SELECT ID FROM EMP WHERE NAME NOT LIKE')
      call expect_error('SELECT ID FROM EMP WHERE NAME NOT "A"')
      call expect_error('SELECT ID FROM EMP WHERE ID = = 5')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 5')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 ID = 6')
      call expect_error('SELECT ID FROM EMP WHERE ID = NULL NULL')
      call expect_error('SELECT ID FROM EMP WHERE NULL = ID')
      call expect_error('SELECT ID FROM EMP WHERE ID = WHERE')
      call expect_error('SELECT ID FROM EMP WHERE ID = SELECT')
      call expect_error('SELECT ID FROM EMP WHERE ID BETWEEN NULL AND 5')
      call expect_error('SELECT ID FROM EMP WHERE E.')
      call expect_error('SELECT ID FROM EMP WHERE .ID = 5')
      call expect_error('SELECT E. FROM EMP E')
      call run_only('SELECT ID FROM EMP WHERE ID = 5 ORDER BY ID WHERE ID = 6')
      call expect_error('SELECT ID FROM EMP FROM DEPTS')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 WHERE ID = 6')
      call expect_ids('SELECT ID ORDER BY ID FROM EMP', all_ids)
      call expect_error('SELECT ID FROM EMP WHERE ID = @')
      call expect_error('SELECT ID FROM EMP WHERE (ID = 5))')
      call expect_error('SELECT ID FROM EMP WHERE ((ID = 5)')
      call expect_ids('SELECT ID FROM EMP WHERE ID = (50)', [50_ip])
      call expect_error('SELECT ID FROM EMP WHERE ID (= 5)')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 NOT')
      call expect_error('SELECT ID FROM EMP WHERE ID BETWEEN 1 AND 2 AND')
      call expect_error('SELECT ID FROM EMP WHERE NOT (ID BETWEEN 1 AND)')
      ! misplaced tokens in each clause
      call expect_error('SELECT ID FROM 5')
      call expect_error('SELECT ID FROM "EMP"')
      call expect_error('SELECT ID FROM EMP 5')
      call expect_error('SELECT ID FROM EMP E 5')
      call expect_error('SELECT ID FROM EMP AND')
      call expect_error('SELECT ID FROM EMP E AND')
      call expect_error('SELECT ID FROM EMP E,')
      call expect_error('SELECT ID FROM EMP E, 5')
      call expect_error('SELECT ID FROM ORDER BY ID')
      call expect_error('SELECT ID FROM EMP E (')
      call expect_error('FROM EMP')
      call expect_error('FROM EMP WHERE ID = 1')
      call expect_error('FROM EMP SELECT')
      call expect_error('FROM EMP SELECT ID,')
      call expect_error('FROM EMP SELECT ID ID')
      call expect_error('FROM EMP SELECT ID AND')
      call expect_error('FROM EMP SELECT 5')
      call expect_error('FROM EMP SELECT ID, 5')
      call expect_error('FROM EMP SELECT ID, AND')
      call expect_error('SELECT 5 FROM EMP')
      call expect_error('SELECT "X" FROM EMP')
      call expect_error('SELECT ID ID FROM EMP')
      call expect_error('SELECT ID, 5 FROM EMP')
      call expect_error('SELECT ID, WHERE FROM EMP')
      call expect_error('SELECT ID AND FROM EMP')
      call expect_error('SELECT AND FROM EMP')
      call expect_error('SELECT ID FROM EMP ORDER BY 5')
      call expect_error('SELECT ID FROM EMP ORDER BY "X"')
      call expect_error('SELECT ID FROM EMP ORDER BY ID 5')
      call expect_error('SELECT ID FROM EMP ORDER BY ID, 5')
      call expect_error('SELECT ID FROM EMP ORDER BY ID ASC 5')
      call expect_error('SELECT ID FROM EMP ORDER BY ID ASC,')
      call expect_error('SELECT ID FROM EMP ORDER BY ID ASC AND')
      call expect_error('SELECT ID FROM EMP ORDER BY ID AND')
      call expect_error('SELECT ID FROM EMP ORDER BY AND')
      call expect_error('SELECT ID FROM EMP ORDER BY ID BY')
      call expect_error('SELECT ID FROM EMP ORDER')
      call expect_error('SELECT ID FROM EMP ORDER 5')
      call expect_error('SELECT ID FROM EMP ORDER BY E.')
      call expect_error('ORDER BY ID')
      call expect_error('ORDER BY ID DESC')
      call expect_error('WHERE ID = 10')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5, 6')
      call expect_error('SELECT ID FROM EMP WHERE ID BETWEEN 5 AND NULL')
      call expect_error('SELECT ID FROM EMP WHERE ID NOT BETWEEN NULL AND 5')
      call expect_error('SELECT ID FROM EMP WHERE ID BETWEEN NAME')
      call expect_error('SELECT ID FROM EMP WHERE ID BETWEEN 1 AND 2 3')
      call expect_error('SELECT ID FROM EMP WHERE ID NOT BETWEEN 1 AND 2 3')
      call expect_error('SELECT ID FROM EMP WHERE NOT ID')
      call expect_error('SELECT ID FROM EMP WHERE NOT 5')
      call expect_error('SELECT ID FROM EMP WHERE NOT NOT')
      call expect_error('SELECT ID FROM EMP WHERE NOT (')
      call expect_error('SELECT ID FROM EMP WHERE ( )')
      call expect_error('SELECT ID FROM EMP WHERE ID = 1 AND ( )')
      call expect_error('SELECT ID FROM EMP WHERE (ID = 1) (ID = 2)')
      call expect_error('SELECT ID FROM EMP WHERE (ID = 1) ID')
      call expect_error('SELECT ID FROM EMP WHERE ID = 1 OR (')
      call expect_error('SELECT ID FROM EMP WHERE ID = 1 OR NOT')
      call expect_error('SELECT ID FROM EMP WHERE ID = 1 AND NOT')
      call expect_error('SELECT ID FROM EMP WHERE ID LIKE LIKE "A"')
      call expect_ids('SELECT ID FROM EMP WHERE ID IS NOT 50 ORDER BY ID', ids_where(all_ids /= 50))
      call expect_error('SELECT ID FROM EMP WHERE ID IS NULL NULL')
      call expect_error('SELECT ID FROM EMP WHERE NULL')
      call expect_error('SELECT ID FROM EMP WHERE ID = 1E')
      call expect_error('SELECT ID FROM EMP WHERE ID = 1.5E+')
      call expect_error('SELECT ID FROM EMP WHERE ID = 1D99999')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5' // achar(1))
      ! an empty or blank query (an empty one crashed PEPPER's ZZEKSCAN)
      call expect_error('', 'blank')
      call expect_error('    ', 'blank')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 ' // achar(9) // ' OR ID = 6')
      call expect_error('SELECT ID FROM EMP WHERE ID = ''A''''')
      call expect_error('SELECT ID FROM EMP WHERE E.ID.X = 5')
      call expect_error('SELECT ID FROM EMP WHERE ID = E.')
      call expect_error('SELECT ID FROM EMP WHERE ID = 5 AND E. = 6')
      ! PEPPER has no limit on the numbers of tables, tokens,
      ! parentheses (SPICELIB's MAXTAB, MAXTOK...)
      call expect_ids('SELECT A.ID FROM EMP A, EMP B, EMP C, EMP D, EMP E, EMP F, EMP G, EMP H, ' // &
                      'EMP I, EMP J, EMP K WHERE A.ID = 10 AND B.ID = 20 AND C.ID = 30 AND D.ID = 40 AND ' // &
                      'E.ID = 50 AND F.ID = 60 AND G.ID = 70 AND H.ID = 80 AND I.ID = 90 AND J.ID = 100 ' // &
                      'AND K.ID = 110', [10_ip])
      long = 'SELECT ID FROM EMP WHERE ID = 10'
      do i = 1, 120
         long = trim(long) // ' OR ID = 10'
      end do
      call expect_ids(trim(long), [10_ip])
      long = 'SELECT ID FROM EMP WHERE ' // repeat('(', 300) // 'ID = 10' // repeat(')', 300)
      call expect_ids(trim(long), [10_ip])
      call expect_ids('SELECT ID FROM EMP WHERE NAME = "' // repeat('A', 1100) // '"', [integer(ip) ::])
   end subroutine test_syntax_errors

   !> Well-formed queries that refer to what is not there, or compare
   !> what cannot be compared.
   subroutine test_semantic_errors()
      integer(ip) :: i
      call expect_error('SELECT NOPE FROM EMP')
      call expect_error('SELECT ID FROM NOTABLE')
      call expect_error('SELECT ID FROM EMP WHERE NOPE = 1')
      call expect_error('SELECT ID FROM EMP ORDER BY NOPE')
      call expect_error('SELECT ID FROM EMP WHERE NAME EQ ALICE')
      ! a non-scalar column, named in the message (SPICELIB's ZZEKSEMC
      ! took the end of the name from LXE(2), not set for a first
      ! constraint or an ORDER BY with no constraint on two columns)
      call expect_error('SELECT ID FROM EMP WHERE TAGS = "A"', 'column <TAGS> having size -1')
      call expect_error('SELECT ID FROM EMP WHERE SCORES > 1.0', 'column <SCORES> having size 3')
      call expect_error('SELECT ID FROM EMP ORDER BY CODES', 'column <CODES> having size -1')
      call expect_error('SELECT ID FROM EMP WHERE ID = 1 ORDER BY SCORES', 'column <SCORES> having size 3')
      call expect_error('SELECT ID FROM EMP WHERE ID = TAGS', 'column <TAGS> having size -1')
      call expect_error('SELECT ID FROM EMP WHERE TAGS = ID', 'column <TAGS> having size -1')
      ! after an IS NULL constraint, the following constraints and the
      ! ORDER BY columns are checked too (SPICELIB returned)
      call expect_error('SELECT ID FROM EMP WHERE DEPT IS NULL AND NAME = 5')
      call expect_error('SELECT ID FROM EMP WHERE DEPT IS NULL ORDER BY TAGS', 'column <TAGS>')
      call expect_error('SELECT ID FROM EMP WHERE SALARY IS NOT NULL AND TAGS = "A"', 'column <TAGS>')
      call expect_ids('SELECT ID FROM EMP WHERE DEPT IS NULL AND ID > 0 ORDER BY ID', &
                      ids_where([(dept_null(all_ids(i)), i = 1, 12)]))
      call expect_error('SELECT ID FROM EMP WHERE ID = DEPT AND TAGS = "A"')
      call expect_error('SELECT ID FROM EMP WHERE ID = DEPT AND SCORES > 1')
      call expect_error('SELECT ID FROM EMP WHERE ID = TAGS')
      call expect_error('SELECT ID FROM EMP WHERE ID = DEPT ORDER BY TAGS')
      call expect_error('SELECT ID FROM EMP WHERE ID = DEPT ORDER BY CODES DESC')
      call expect_error('SELECT ID FROM EMP WHERE ID = "ABC"')
      call expect_error('SELECT ID FROM EMP WHERE NAME = 5')
      call expect_error('SELECT ID FROM EMP WHERE NAME < 5.5')
      call expect_error('SELECT ID FROM EMP WHERE SALARY = "X"')
      call expect_error('SELECT ID FROM EMP WHERE ID LIKE 5')
      call expect_error('SELECT ID FROM EMP WHERE SALARY NOT LIKE "5*"')
      call expect_error('SELECT ID FROM EMP WHERE ID = NAME')
      call expect_error('SELECT ID FROM EMP WHERE NAME > SALARY')
      call expect_error('SELECT ID FROM EMP WHERE HIRED < "not a time"')
      call expect_error('SELECT ID FROM EMP WHERE HIRED = 5')
      call expect_error('SELECT ID FROM EMP WHERE HIRED BETWEEN "2000 JAN 1" AND 7')
      call expect_error('SELECT ID FROM EMP WHERE ID BETWEEN "A" AND "B"')
      call expect_error('SELECT ID FROM EMP WHERE HIRED = NAME')
      call expect_error('SELECT E.ID FROM EMP E, DEPTS E')
      call expect_error('SELECT X.ID FROM EMP E')
      call expect_error('SELECT ID FROM EMP E WHERE X.ID = 5')
      call expect_error('SELECT ID FROM EMP E ORDER BY X.ID')
      call expect_error('SELECT E.NOPE FROM EMP E')
      call expect_error('SELECT DEPTNO FROM DEPTS, PROJ')
      call expect_error('SELECT ID FROM EMP, DEPTS, PROJ WHERE DEPTNO = 1')
      call expect_error('SELECT ID FROM EMP, DEPTS ORDER BY DEPTNO, PNO')
      call expect_error('SELECT ID FROM EMP, EMP')
      call run_only('SELECT DEPTS.DNAME FROM DEPTS D')
      call expect_error('SELECT ID FROM EMP E WHERE E.ID = D.DEPTNO')
   end subroutine test_semantic_errors

   !> Fetches that are not possible: the errors signaled.
   subroutine test_fetch_errors()
      integer(ip) :: nmrows, ival, nelt
      real(wp) :: dval
      character(20) :: cval
      character(1840) :: errmsg
      logical :: error, null, found
      call ctx%ekfind('SELECT ID, NAME, SALARY FROM EMP ORDER BY ID', nmrows, error, errmsg)
      call check(.not. error .and. nmrows == 12, 'fetch errors: the query')
      call ctx%ekgi(0_ip, 1_ip, 1_ip, ival, null, found)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekgi: column 0')
      call ctx%ekgi(4_ip, 1_ip, 1_ip, ival, null, found)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekgi: column 4')
      call ctx%ekgi(1_ip, 0_ip, 1_ip, ival, null, found)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekgi: row 0')
      call ctx%ekgi(1_ip, 13_ip, 1_ip, ival, null, found)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekgi: row 13')
      call ctx%ekgi(1_ip, 1_ip, 0_ip, ival, null, found)
      call check(short_error() /= ' ', 'ekgi: element 0')
      call ctx%ekgi(2_ip, 1_ip, 1_ip, ival, null, found)
      call check(short_error() == 'SPICE(INVALIDTYPE)', 'ekgi: a character column')
      call ctx%ekgd(2_ip, 1_ip, 1_ip, dval, null, found)
      call check(short_error() == 'SPICE(INVALIDTYPE)', 'ekgd: a character column')
      call ctx%ekgc(1_ip, 1_ip, 1_ip, cval, null, found)
      call check(short_error() == 'SPICE(INVALIDTYPE)', 'ekgc: an integer column')
      call ctx%ekgd(1_ip, 1_ip, 1_ip, dval, null, found)
      call check(short_error() /= ' ', 'ekgd: an integer column')
      call ctx%ekgc(0_ip, 1_ip, 1_ip, cval, null, found)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekgc: column 0')
      call ctx%ekgc(2_ip, 13_ip, 1_ip, cval, null, found)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekgc: row 13')
      call ctx%ekgd(9_ip, 1_ip, 1_ip, dval, null, found)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekgd: column 9')
      call ctx%ekgd(3_ip, 0_ip, 1_ip, dval, null, found)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekgd: row 0')
      call ctx%eknelt(0_ip, 1_ip, nelt)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'eknelt: column 0')
      call ctx%eknelt(1_ip, 14_ip, nelt)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'eknelt: row 14')
      ! a query with no rows: nothing to fetch
      call ctx%ekfind('SELECT ID FROM EMP WHERE ID = 3', nmrows, error, errmsg)
      call check(.not. error .and. nmrows == 0, 'fetch errors: an empty result')
      call ctx%ekgi(1_ip, 1_ip, 1_ip, ival, null, found)
      call check(short_error() == 'SPICE(INVALIDINDEX)', 'ekgi: no rows')
   end subroutine test_fetch_errors

   !> Write an EK of one or two tables of integer columns, of one row
   !> (the first table may be blank: an EK with no segments).
   subroutine write_tables(file, table1, cols1, decls1, table2, cols2, decls2)
      character(*), intent(in) :: file  !! the EK
      character(*), intent(in) :: table1  !! the first table (blank: none)
      character(*), intent(in) :: cols1(:)  !! its columns
      character(*), intent(in) :: decls1(:)  !! their declarations
      character(*), intent(in), optional :: table2  !! a second table
      character(*), intent(in), optional :: cols2(:)  !! its columns
      character(*), intent(in), optional :: decls2(:)  !! their declarations
      integer(ip) :: handle
      call ctx%close_unloaded_files()
      call delete_file(file)
      call ctx%ekopn(file, file, 0_ip, handle)
      if (table1 /= ' ') call write_segment(handle, table1, cols1, decls1)
      if (present(table2)) call write_segment(handle, table2, cols2, decls2)
      call ctx%ekcls(handle)
      call check(no_error('write '//file), 'write '//file)
   end subroutine write_tables

   !> Write a segment of one row (see [[write_tables]]): each column
   !> has the value 7.
   subroutine write_segment(h, table, cols, decls)
      integer(ip), intent(in) :: h  !! the EK
      character(*), intent(in) :: table  !! the table
      character(*), intent(in) :: cols(:)  !! its columns
      character(*), intent(in) :: decls(:)  !! their declarations
      integer(ip) :: segno, recno, i
      call ctx%ekbseg(h, table, size(cols, kind=ip), cols, decls, segno)
      call ctx%ekappr(h, segno, recno)
      do i = 1, size(cols)
         if (index(decls(i), 'INTEGER') > 0) then
            call ctx%ekacei(h, segno, recno, cols(i), 1_ip, [7_ip], .false.)
         else if (index(decls(i), 'CHARACTER') > 0) then
            call ctx%ekacec(h, segno, recno, cols(i), 1_ip, ['seven'], .false.)
         else
            call ctx%ekaced(h, segno, recno, cols(i), 1_ip, [7.0_wp], .false.)
         end if
      end do
   end subroutine write_segment

   !> Check that [[eklef]] closed the EK it failed to load after it found
   !> a conflict (SPICELIB signaled the error, then called EKCLS, which
   !> returned at once as an error was signaled: the file stayed open).
   subroutine close_after_abort(handle)
      integer(ip), intent(in) :: handle  !! the handle EKLEF returned
      integer(ip) :: h
      character(80) :: short
      call ctx%dasfnh(file_c, h)
      short = short_error()
      call check(short == 'SPICE(DASNOSUCHFILE)', 'eklef: the file closed after the failed load')
      call ctx%ekcls(handle)
      short = short_error()
   end subroutine close_after_abort

   !> EKs that do not load: no segments, and tables in conflict with
   !> those loaded. The tables loaded before are unchanged.
   subroutine test_load_conflicts()
      character(*), parameter :: i_decl = 'DATATYPE = INTEGER'
      character(8), parameter :: dept_cols(3) = [character(8) :: 'DEPTNO', 'DNAME', 'BUDGET']
      integer(ip) :: h, n, n0
      ! no segments
      call write_tables(file_c, ' ', [character(1) ::], [character(1) ::])
      call spice%eklef(file_c, h)
      call check(short_error() == 'SPICE(EKNOSEGMENTS)', 'eklef: an EK with no segments')
      call close_after_abort(h)
      ! two segments of a table, with different numbers of columns
      call write_tables(file_c, 'T1', [character(4) :: 'A', 'B'], [character(20) :: i_decl, i_decl], &
                        'T1', [character(4) :: 'A'], [character(20) :: i_decl])
      call spice%eklef(file_c, h)
      call check(short_error() == 'SPICE(EKCOLNUMMISMATCH)', 'eklef: segments with different column counts')
      call close_after_abort(h)
      call ctx%ekntab(n)
      call check(no_error('ekntab') .and. n == 0, 'eklef: nothing left loaded after a failed load')
      ! the same table in two EKs
      call spice%eklef(file_a, ha)
      call check(no_error('eklef A again'), 'load EK A again')
      call ctx%ekntab(n0)
      call write_tables(file_c, 'NEW', [character(4) :: 'X'], [character(20) :: i_decl], &
                        'DEPTS', dept_cols(1:2), [character(60) :: 'DATATYPE = INTEGER, INDEXED = TRUE', &
                        'DATATYPE = CHARACTER*(12), INDEXED = TRUE'])
      call spice%eklef(file_c, h)
      call check(short_error() == 'SPICE(EKCOLNUMMISMATCH)', 'eklef: a table with fewer columns')
      call close_after_abort(h)
      call write_tables(file_c, 'NEW', [character(4) :: 'X'], [character(20) :: i_decl], &
                        'DEPTS', [character(8) :: 'DEPTNO', 'DNAME', 'COST'], &
                        [character(60) :: 'DATATYPE = INTEGER, INDEXED = TRUE', &
                        'DATATYPE = CHARACTER*(12), INDEXED = TRUE', &
                        'DATATYPE = DOUBLE PRECISION, INDEXED = TRUE'])
      call spice%eklef(file_c, h)
      call check(short_error() == 'SPICE(EKMISSINGCOLUMN)', 'eklef: a column missing')
      call close_after_abort(h)
      call write_tables(file_c, 'DEPTS', dept_cols, &
                        [character(60) :: 'DATATYPE = INTEGER, INDEXED = TRUE', &
                        'DATATYPE = CHARACTER*(12), INDEXED = TRUE', 'DATATYPE = INTEGER, INDEXED = TRUE'])
      call spice%eklef(file_c, h)
      call check(short_error() == 'SPICE(BADATTRIBUTES)', 'eklef: a column of another type')
      call close_after_abort(h)
      call write_tables(file_c, 'DEPTS', dept_cols, &
                        [character(60) :: 'DATATYPE = INTEGER, INDEXED = TRUE', &
                        'DATATYPE = CHARACTER*(12), INDEXED = TRUE', 'DATATYPE = DOUBLE PRECISION'])
      call spice%eklef(file_c, h)
      call check(short_error() == 'SPICE(BADATTRIBUTES)', 'eklef: a column not indexed')
      call close_after_abort(h)
      call ctx%ekntab(n)
      call check(no_error('ekntab') .and. n == n0, 'eklef: the tables are those of EK A')
      call expect_ids('SELECT DEPTNO FROM DEPTS ORDER BY DEPTNO', deptnos)
      ! a matching table loads, and adds its rows
      call write_tables(file_c, 'DEPTS', dept_cols, &
                        [character(60) :: 'DATATYPE = INTEGER, INDEXED = TRUE', &
                        'DATATYPE = CHARACTER*(12), INDEXED = TRUE', &
                        'DATATYPE = DOUBLE PRECISION, INDEXED = TRUE'])
      call spice%eklef(file_c, h)
      call check(no_error('eklef C'), 'eklef: a table matching one loaded')
      call expect_ids('SELECT DEPTNO FROM DEPTS ORDER BY DEPTNO', [1_ip, 2_ip, 3_ip, 4_ip, 7_ip])
      ! loading a file again does nothing
      call spice%eklef(file_a, n)
      call check(no_error('eklef A twice') .and. n == ha, 'eklef: a file loaded twice')
      call spice%ekuef(h)
      call spice%ekuef(ha)
      call check(no_error('ekuef'), 'unload')
   end subroutine test_load_conflicts

end program test_ek_query
