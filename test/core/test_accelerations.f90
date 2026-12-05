!> Accelerations from the ephemeris data (plans/acceleration_plan.md):
!> SPKACC, SPKACCI, SXFORM2, EUL2XF2 and the prepared queries.
!>
!> - Each SPK type with a writer is written from a cubic trajectory, which
!>   its fit or interpolant reproduces exactly: the acceleration must be the
!>   cubic's, to rounding, and the state must be SPKEZR's, to the last bit.
!>   Types 1 and 21 (difference lines) are checked against a central
!>   difference of their velocity; type 5 (conics) against the two-body
!>   acceleration and a central difference.
!> - Frames: EUL2XF2 and SXFORM2 (text and binary PCK frames, a TK frame on
!>   top) against central differences of EUL2XF's and SXFORM's 6x6, the
!>   inverse, the composition of a chain, and the leading 6x6 block (SXFORM's
!>   to the last bit); switch frames with a PCK and a TK base.
!> - End to end: SPKACC in a rotating frame against a central difference of
!>   SPKEZR's velocity.
!> - Programmatic frames: a provider with `transform2` (SXFORM2, SPKACC,
!>   queries), TK frames below a provider without one, the errors; rotation
!>   tables (CK type 5 subtypes 0, 1 and 3) and CK frames (types 2 to 6)
!>   against an analytic rotation.
!> - Light time (LT, CN, XLT, XCN) in inertial and rotating frames, against
!>   central differences of SPKEZR's corrected velocity; constant-position
!>   and constant-velocity observers and targets (SPKCPOA, ...).
!> - Errors: SPICE(NOACCELERATION) for an aberration correction, a type 17
!>   segment, a dynamic and a programmatic frame, and a provider without
!>   an acceleration; a provider with one.
program test_accelerations

   use pepper_kinds, only: ip, wp
   use pepper_instance_module, only: pepper_instance, pepper_context, ephemeris_procedure, &
      frame_procedure, state_query, kernel_builder

   implicit none

   character(*), parameter :: spk = 'test_accelerations.bsp', pck = 'test_accelerations.bpc'
   real(wp), parameter :: gm = 398600.4418_wp  !! the Earth's GM (km^3/s^2)
   real(wp), parameter :: t0 = 0.0_wp, t1 = 4.0e5_wp  !! the coverage of the segments
   real(wp), parameter :: sc = 1.0e5_wp  !! the time scale of the cubic
   integer(ip), parameter :: center = 399
   type(pepper_instance), target :: spice
   type(pepper_context), pointer :: ctx
   integer :: failures = 0

   ctx => spice%context()
   call delete(spk)
   call delete(pck)
   call write_spk()
   call write_pck()
   call define_frames()
   call spice%furnsh(spk)
   call spice%furnsh(pck)
   call check(no_error('load'), 'load the kernels')

   call test_cubic_types()
   call test_difference_lines()
   call test_conics()
   call test_euler()
   call test_frames()
   call test_rotating()
   call test_queries()
   call test_providers()
   call test_programmatic_frames()
   call test_rotation_tables()
   call test_ck_frames()
   call test_light_time()
   call test_constant_states()
   call test_errors()

   call spice%kclear()
   call delete(spk)
   call delete(pck)
   if (failures > 0) then
      print '(i0, a)', failures, ' check(s) failed'
      stop 1
   end if
   print '(a)', 'test_accelerations: all checks passed'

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

   !> Print and clear the context's error, if any; true if there was none.
   logical function no_error(what)
      character(*), intent(in) :: what  !! what was called
      character(1840) :: msg
      no_error = .not. ctx%failed()
      if (.not. no_error) then
         call ctx%getmsg('LONG', msg)
         print '(3a)', what, ': ', trim(msg)
         call ctx%reset()
      end if
   end function no_error

   !> The short error message, and reset the error state.
   function short_error() result(msg)
      character(40) :: msg  !! the short message
      call ctx%getmsg('SHORT', msg)
      call ctx%reset()
   end function short_error

   !> Delete a file if it exists.
   subroutine delete(file)
      character(*), intent(in) :: file  !! the file name
      integer :: unit, iostat
      open (newunit=unit, file=file, status='old', iostat=iostat)
      if (iostat == 0) close (unit, status='delete')
   end subroutine delete

   !> The relative difference of two vectors (to the larger norm).
   pure real(wp) function reldiff(a, b)
      real(wp), intent(in) :: a(:)  !! one vector
      real(wp), intent(in) :: b(:)  !! the other
      reldiff = norm2(a - b) / max(norm2(a), norm2(b), tiny(1.0_wp))
   end function reldiff

   ! ----------------------------------------------------------------------
   ! The cubic trajectory: r(t) = A + B u + C u^2 + D u^3, u = t/SC
   ! ----------------------------------------------------------------------

   !> The cubic's position, velocity or acceleration (K = 0, 1, 2) at T.
   pure function cubic(t, k) result(r)
      real(wp), intent(in) :: t  !! the epoch
      integer, intent(in) :: k  !! the derivative
      real(wp) :: r(3)  !! the result
      real(wp), parameter :: a(3) = [7000.0_wp, -3000.0_wp, 1500.0_wp]
      real(wp), parameter :: b(3) = [20000.0_wp, 35000.0_wp, -8000.0_wp]
      real(wp), parameter :: c(3) = [-6000.0_wp, 4000.0_wp, 9000.0_wp]
      real(wp), parameter :: d(3) = [1500.0_wp, -2500.0_wp, 700.0_wp]
      real(wp) :: u
      u = t / sc
      select case (k)
      case (0)
         r = a + u*(b + u*(c + u*d))
      case (1)
         r = (b + u*(2*c + u*3*d)) / sc
      case default
         r = (2*c + 6*u*d) / sc**2
      end select
   end function cubic

   !> The state (6) of the cubic at T.
   pure function cubic_state(t) result(s)
      real(wp), intent(in) :: t  !! the epoch
      real(wp) :: s(6)  !! position and velocity
      s(1:3) = cubic(t, 0)
      s(4:6) = cubic(t, 1)
   end function cubic_state

   !> Chebyshev coefficients (degree 3, exact for a cubic) of a function's
   !> values at the four Chebyshev nodes of [A, B].
   subroutine cheb_fit(a, b, f, coef)
      real(wp), intent(in) :: a  !! the start of the interval
      real(wp), intent(in) :: b  !! its end
      interface
         !> The function fitted.
         pure function f(t) result(y)
            import :: wp
            real(wp), intent(in) :: t  !! the epoch
            real(wp) :: y(3)  !! its three components
         end function f
      end interface
      real(wp), intent(out) :: coef(4, 3)  !! the coefficients of each component
      real(wp), parameter :: pi = acos(-1.0_wp)
      real(wp) :: s(4), y(3, 4)
      integer :: j, k
      do j = 1, 4
         s(j) = cos(pi*(j - 0.5_wp)/4)
         y(:, j) = f((a + b)/2 + s(j)*(b - a)/2)
      end do
      do k = 0, 3
         coef(k + 1, :) = 0.0_wp
         do j = 1, 4
            coef(k + 1, :) = coef(k + 1, :) + y(:, j)*cos(k*acos(s(j)))
         end do
         coef(k + 1, :) = coef(k + 1, :)*2/4
      end do
      coef(1, :) = coef(1, :)/2
   end subroutine cheb_fit

   !> The cubic's position (for [[cheb_fit]]).
   pure function cubic_pos(t) result(y)
      real(wp), intent(in) :: t  !! the epoch
      real(wp) :: y(3)  !! the position
      y = cubic(t, 0)
   end function cubic_pos

   !> The cubic's velocity (for [[cheb_fit]]).
   pure function cubic_vel(t) result(y)
      real(wp), intent(in) :: t  !! the epoch
      real(wp) :: y(3)  !! the velocity
      y = cubic(t, 1)
   end function cubic_vel

   ! ----------------------------------------------------------------------
   ! The kernels
   ! ----------------------------------------------------------------------

   !> The SPK: a segment of each type, bodies 2001-2021 (2000 + the type,
   !> 2018/2118 and 2019/2119/2219 for the subtypes of types 18 and 19)
   !> relative to the Earth in J2000.
   subroutine write_spk()
      integer, parameter :: nrec = 4
      real(wp), parameter :: intlen = (t1 - t0)/nrec
      integer(ip) :: h, i
      real(wp) :: cp(4, 3), cv(4, 3), cdata2(12*nrec), cdata3(24*nrec), cdata20(15*nrec)
      real(wp) :: rec14(26, nrec), ep14(nrec)
      real(wp) :: a, b, states(6, 9), epochs(9), ep9(9), packts(12*9), pk6(6*9)
      real(wp) :: dl(71), state(6), states5(6, 3), ep5(3)
      real(wp) :: eqel(9), pm(3)
      integer :: k
      call ctx%spkopn(spk, 'accelerations', 0_ip, h)
      do i = 1, nrec
         a = t0 + (i - 1)*intlen
         b = a + intlen
         call cheb_fit(a, b, cubic_pos, cp)
         call cheb_fit(a, b, cubic_vel, cv)
         cdata2(12*(i - 1) + 1:12*i) = reshape(cp, [12])
         cdata3(24*(i - 1) + 1:24*i) = [reshape(cp, [12]), reshape(cv, [12])]
         ! type 14: midpoint, radius, then the six series
         rec14(:, i) = [(a + b)/2, (b - a)/2, reshape(cp, [12]), reshape(cv, [12])]
         ep14(i) = a
         ! type 20: each component's velocity series, then its position at
         ! the midpoint
         pm = cubic((a + b)/2, 0)
         cdata20(15*(i - 1) + 1:15*i) = [cv(:, 1), pm(1), cv(:, 2), pm(2), cv(:, 3), pm(3)]
      end do
      call ctx%spkw02(h, 2002_ip, center, 'J2000', t0, t1, 'type 2', intlen, nrec, 3_ip, cdata2, t0)
      call ctx%spkw03(h, 2003_ip, center, 'J2000', t0, t1, 'type 3', intlen, nrec, 3_ip, cdata3, t0)
      ! chains with links in other frames (an inertial one, a rotating one)
      call ctx%spkw02(h, 3002_ip, 2013_ip, 'ECLIPJ2000', t0, t1, 'type 2 on 2013', intlen, nrec, 3_ip, cdata2, t0)
      call ctx%spkw03(h, 3003_ip, 2002_ip, 'IAU_EARTH', t0, t1, 'type 3 on 2002', intlen, nrec, 3_ip, cdata3, t0)
      call ctx%spk14b(h, 'type 14', 2014_ip, center, 'J2000', t0, t1, 3_ip)
      call ctx%spk14a(h, nrec, reshape(rec14, [26*nrec]), ep14)
      call ctx%spk14e(h)
      call ctx%spkw20(h, 2020_ip, center, 'J2000', t0, t1, 'type 20', intlen/86400, nrec, 3_ip, cdata20, &
                      1.0_wp, 1.0_wp, 2451545.0_wp, t0/86400)
      ! the discrete types: 9 states at unequal (and equal) epochs
      do k = 1, 9
         epochs(k) = t0 + (k - 1)*(t1 - t0)/8
         ep9(k) = t0 + (t1 - t0)*((k - 1)/8.0_wp)**1.3_wp
         states(:, k) = cubic_state(epochs(k))
      end do
      call ctx%spkw08(h, 2008_ip, center, 'J2000', t0, t1, 'type 8', 3_ip, 9_ip, states, t0, (t1 - t0)/8)
      call ctx%spkw12(h, 2012_ip, center, 'J2000', t0, t1, 'type 12', 3_ip, 9_ip, states, t0, (t1 - t0)/8)
      do k = 1, 9
         states(:, k) = cubic_state(ep9(k))
         packts(12*(k - 1) + 1:12*k) = [cubic(ep9(k), 0), cubic(ep9(k), 1), cubic(ep9(k), 1), cubic(ep9(k), 2)]
         pk6(6*(k - 1) + 1:6*k) = states(:, k)
      end do
      call ctx%spkw09(h, 2009_ip, center, 'J2000', t0, t1, 'type 9', 3_ip, 9_ip, states, ep9)
      call ctx%spkw13(h, 2013_ip, center, 'J2000', t0, t1, 'type 13', 3_ip, 9_ip, states, ep9)
      call ctx%spkw18(h, 0_ip, 2018_ip, center, 'J2000', t0, t1, 'type 18.0', 3_ip, 9_ip, packts, ep9)
      call ctx%spkw18(h, 1_ip, 2118_ip, center, 'J2000', t0, t1, 'type 18.1', 3_ip, 9_ip, pk6, ep9)
      call ctx%spkw19(h, 2019_ip, center, 'J2000', t0, t1, 'type 19.0', 1_ip, [9_ip], [0_ip], [3_ip], &
                      packts, ep9, [t0, t1], .true.)
      call ctx%spkw19(h, 2119_ip, center, 'J2000', t0, t1, 'type 19.1', 1_ip, [9_ip], [1_ip], [3_ip], &
                      pk6, ep9, [t0, t1], .true.)
      call ctx%spkw19(h, 2219_ip, center, 'J2000', t0, t1, 'type 19.2', 1_ip, [9_ip], [2_ip], [3_ip], &
                      pk6, ep9, [t0, t1], .true.)
      ! types 1 and 21: one difference line (arbitrary: any table is a
      ! polynomial), valid from T1 - 1000 s to T1
      dl = 0.0_wp
      dl(1) = t1
      dl(2:16) = [(60.0_wp*k, k = 1, 15)]
      dl(17:22) = [7000.0_wp, 1.5_wp, -2000.0_wp, -0.7_wp, 300.0_wp, 0.2_wp]
      do k = 1, 7
         dl(22 + k) = 1.0e-6_wp/k
         dl(37 + k) = -2.0e-6_wp/(k*k)
         dl(52 + k) = 5.0e-7_wp*(-1)**k
      end do
      dl(68) = 8
      dl(69:71) = 7
      call ctx%spkw01(h, 2001_ip, center, 'J2000', t1 - 1000.0_wp, t1, 'type 1', 1_ip, dl, [t1])
      call ctx%spkw21(h, 2021_ip, center, 'J2000', t1 - 1000.0_wp, t1, 'type 21', 1_ip, 71_ip, dl, [t1])
      ! type 5: three states of one conic (body 2005), and of two (2105)
      state = [7000.0_wp, 1000.0_wp, 500.0_wp, -1.0_wp, 7.2_wp, 1.1_wp]
      do k = 1, 3
         ep5(k) = t0 + (k - 1)*3000.0_wp
         call ctx%prop2b(gm, state, ep5(k) - t0, states5(:, k))
      end do
      call ctx%spkw05(h, 2005_ip, center, 'J2000', t0, ep5(3), 'type 5', gm, 3_ip, states5, ep5)
      states5(4:6, 2) = states5(4:6, 2)*1.01_wp
      call ctx%spkw05(h, 2105_ip, center, 'J2000', t0, ep5(3), 'type 5b', gm, 3_ip, states5, ep5)
      ! type 17: equinoctial elements with (exaggerated) precession rates
      eqel = [7000.0_wp, 0.01_wp, 0.02_wp, 0.3_wp, 0.01_wp, 0.02_wp, 1.0e-6_wp, 1.0e-3_wp, 1.0e-6_wp]
      call ctx%spkw17(h, 2017_ip, center, 'J2000', t0, t1, 'type 17', t0, eqel, 0.0_wp, 1.5_wp)
      ! type 15: a precessing conic (an exaggerated J2: 1e-2), the node and
      ! the periapsis both precessing (J2FLG 0)
      call ctx%spkw15(h, 2015_ip, center, 'J2000', t0, t1, 'type 15', t0, &
                      [0.0_wp, -sin(0.5_wp), cos(0.5_wp)], [1.0_wp, 0.0_wp, 0.0_wp], 7500.0_wp, 0.1_wp, &
                      0.0_wp, [0.0_wp, 0.0_wp, 1.0_wp], gm, 1.0e-2_wp, 6378.0_wp)
      call write_barycentric(h)
      call ctx%spkcls(h)
      call check(no_error('write the SPK'), 'write the SPK')
   end subroutine write_spk

   !> The binary PCK: body 3999's frame, three quadratic Euler angles
   !> (PCK type 2).
   subroutine write_pck()
      integer, parameter :: nrec = 4
      real(wp), parameter :: intlen = (t1 - t0)/nrec
      real(wp) :: cdata(12*nrec), cp(4, 3), a, b
      integer(ip) :: h
      integer :: i
      call ctx%pckopn(pck, 'accelerations', 0_ip, h)
      do i = 1, nrec
         a = t0 + (i - 1)*intlen
         b = a + intlen
         call cheb_fit(a, b, angles, cp)
         cdata(12*(i - 1) + 1:12*i) = reshape(cp, [12])
      end do
      call ctx%pckw02(h, 3999_ip, 'J2000', t0, t1, 'angles', intlen, nrec, 3_ip, cdata, t0)
      call ctx%pckcls(h)
      call check(no_error('write the PCK'), 'write the PCK')
   end subroutine write_pck

   !> The binary PCK's angles: RA, DEC, W (radians), quadratic in time.
   pure function angles(t) result(y)
      real(wp), intent(in) :: t  !! the epoch
      real(wp) :: y(3)  !! the angles
      real(wp) :: u
      u = t/sc
      y = [0.3_wp + 0.02_wp*u + 0.004_wp*u*u, 1.1_wp - 0.01_wp*u + 0.002_wp*u*u, &
           2.0_wp + 7.0_wp*u - 0.05_wp*u*u]
   end function angles

   !> The frames: IAU_EARTH from text PCK constants (with a quadratic term
   !> and nutation terms of degree 2), MY_PCK (body 3999's binary PCK frame),
   !> TK frames on each, and a dynamic frame (no second derivative).
   subroutine define_frames()
      call spice%pdpool('BODY399_POLE_RA', 3_ip, [0.0_wp, -0.641_wp, 0.5_wp])
      call spice%pdpool('BODY399_POLE_DEC', 3_ip, [90.0_wp, -0.557_wp, -0.3_wp])
      call spice%pdpool('BODY399_PM', 3_ip, [190.147_wp, 360.9856235_wp, 1.0e-3_wp])
      call spice%pdpool('BODY3_MAX_PHASE_DEGREE', 1_ip, [2.0_wp])
      call spice%pdpool('BODY3_NUT_PREC_ANGLES', 6_ip, [125.0_wp, -1934.0_wp, 30.0_wp, &
                                                       250.0_wp, 72000.0_wp, -500.0_wp])
      call spice%pdpool('BODY399_NUT_PREC_RA', 2_ip, [-0.05_wp, 0.01_wp])
      call spice%pdpool('BODY399_NUT_PREC_DEC', 2_ip, [0.02_wp, -0.004_wp])
      call spice%pdpool('BODY399_NUT_PREC_PM', 2_ip, [0.03_wp, 0.002_wp])
      call define_frame('MY_PCK', 3000999_ip, 2_ip, 3999_ip, 399_ip)
      call define_frame('TK_ON_EARTH', 3000001_ip, 4_ip, 3000001_ip, 399_ip)
      call spice%pcpool('TKFRAME_3000001_RELATIVE', 1_ip, ['IAU_EARTH'])
      call spice%pcpool('TKFRAME_3000001_SPEC', 1_ip, ['ANGLES'])
      call spice%pcpool('TKFRAME_3000001_UNITS', 1_ip, ['DEGREES'])
      call spice%pipool('TKFRAME_3000001_AXES', 3_ip, [3_ip, 1_ip, 3_ip])
      call spice%pdpool('TKFRAME_3000001_ANGLES', 3_ip, [10.0_wp, 20.0_wp, 30.0_wp])
      call define_frame('TK_ON_PCK', 3000002_ip, 4_ip, 3000002_ip, 399_ip)
      call spice%pcpool('TKFRAME_3000002_RELATIVE', 1_ip, ['MY_PCK'])
      call spice%pcpool('TKFRAME_3000002_SPEC', 1_ip, ['ANGLES'])
      call spice%pcpool('TKFRAME_3000002_UNITS', 1_ip, ['DEGREES'])
      call spice%pipool('TKFRAME_3000002_AXES', 3_ip, [1_ip, 2_ip, 3_ip])
      call spice%pdpool('TKFRAME_3000002_ANGLES', 3_ip, [-5.0_wp, 40.0_wp, 12.0_wp])
      call define_frame('MY_MOD', 3000003_ip, 5_ip, 3000003_ip, 399_ip)
      call spice%pcpool('FRAME_MY_MOD_RELATIVE', 1_ip, ['J2000'])
      call spice%pcpool('FRAME_MY_MOD_DEF_STYLE', 1_ip, ['PARAMETERIZED'])
      call spice%pcpool('FRAME_MY_MOD_FAMILY', 1_ip, ['MEAN_EQUATOR_AND_EQUINOX_OF_DATE'])
      call spice%pcpool('FRAME_MY_MOD_PREC_MODEL', 1_ip, ['EARTH_IAU_1976'])
      call spice%pcpool('FRAME_MY_MOD_ROTATION_STATE', 1_ip, ['ROTATING'])
      ! switch frames (no times: the last base is selected): a PCK base and
      ! a TK base
      call define_frame('SW_PCK', 3000005_ip, 6_ip, 3000005_ip, 399_ip)
      call spice%pcpool('FRAME_3000005_ALIGNED_WITH', 2_ip, [character(12) :: 'TK_ON_EARTH', 'IAU_EARTH'])
      call define_frame('SW_TK', 3000006_ip, 6_ip, 3000006_ip, 399_ip)
      call spice%pcpool('FRAME_3000006_ALIGNED_WITH', 2_ip, [character(12) :: 'IAU_EARTH', 'TK_ON_EARTH'])
      call check(no_error('frames'), 'define the frames')
   end subroutine define_frames

   !> Define a frame's name, code, class, class ID and center.
   subroutine define_frame(name, code, class, clssid, cent)
      character(*), intent(in) :: name  !! the name
      integer(ip), intent(in) :: code  !! the ID code
      integer(ip), intent(in) :: class  !! the class
      integer(ip), intent(in) :: clssid  !! the class ID
      integer(ip), intent(in) :: cent  !! the center
      character(40) :: f
      write (f, '(a,i0,a)') 'FRAME_', code, '_'
      call spice%pipool('FRAME_' // name, 1_ip, [code])
      call spice%pcpool(trim(f) // 'NAME', 1_ip, [name])
      call spice%pipool(trim(f) // 'CLASS', 1_ip, [class])
      call spice%pipool(trim(f) // 'CLASS_ID', 1_ip, [clssid])
      call spice%pipool(trim(f) // 'CENTER', 1_ip, [cent])
   end subroutine define_frame

   ! ----------------------------------------------------------------------
   ! The tests
   ! ----------------------------------------------------------------------

   !> The types written from the cubic: the cubic's acceleration, SPKEZR's
   !> state, and a central difference of SPKEZR's velocity (exact: the
   !> velocity is quadratic).
   subroutine test_cubic_types()
      integer(ip), parameter :: bodies(13) = [2002_ip, 2003_ip, 2014_ip, 2020_ip, 2008_ip, 2009_ip, &
                                              2012_ip, 2013_ip, 2018_ip, 2118_ip, 2019_ip, 2119_ip, 2219_ip]
      real(wp), parameter :: ets(5) = [3.0e3_wp, 7.7e4_wp, 1.234e5_wp, 2.6e5_wp, 3.9e5_wp]
      real(wp), parameter :: h = 10.0_wp
      real(wp) :: st(9), s6(6), sp(6), sm(6), lt, lt2, worst, worstd, cd(3)
      integer :: i, k
      character(80) :: what
      logical :: same
      do i = 1, size(bodies)
         worst = 0.0_wp
         worstd = 0.0_wp
         same = .true.
         do k = 1, size(ets)
            call ctx%spkacci(bodies(i), ets(k), 'J2000', 'NONE', center, st, lt)
            call ctx%spkez(bodies(i), ets(k), 'J2000', 'NONE', center, s6, lt2)
            call ctx%spkez(bodies(i), ets(k) + h, 'J2000', 'NONE', center, sp, lt2)
            call ctx%spkez(bodies(i), ets(k) - h, 'J2000', 'NONE', center, sm, lt2)
            cd = (sp(4:6) - sm(4:6))/(2*h)
            same = same .and. all(st(1:6) == s6)
            worst = max(worst, reldiff(st(7:9), cubic(ets(k), 2)))
            worstd = max(worstd, reldiff(st(7:9), cd))
         end do
         write (what, '(a,i0)') 'body ', bodies(i)
         call check(no_error(trim(what)), trim(what) // ': no error')
         call check(same, trim(what) // ': the state is SPKEZ''s, to the last bit')
         if (worst > 1.0e-9_wp) print '(2a, es10.2)', trim(what), ': acceleration error ', worst
         call check(worst < 1.0e-9_wp, trim(what) // ': the cubic''s acceleration')
         call check(worstd < 1.0e-6_wp, trim(what) // ': a central difference of the velocity')
      end do
   end subroutine test_cubic_types

   !> Types 1 and 21: a central difference of the velocity (fourth order).
   subroutine test_difference_lines()
      integer(ip), parameter :: bodies(2) = [2001_ip, 2021_ip]
      real(wp) :: st(9), st21(9), lt, d
      integer :: i, k
      character(80) :: what
      do i = 1, 2
         d = 0.0_wp
         do k = 1, 4
            call ctx%spkacci(bodies(i), t1 - 900.0_wp + 200.0_wp*k, 'J2000', 'NONE', center, st, lt)
            d = max(d, reldiff(st(7:9), richardson(bodies(i), t1 - 900.0_wp + 200.0_wp*k)))
         end do
         write (what, '(a,i0)') 'difference lines, body ', bodies(i)
         if (d > 1.0e-7_wp) print '(2a, es10.2)', trim(what), ': error ', d
         call check(no_error(trim(what)) .and. d < 1.0e-7_wp, trim(what) // ': a central difference')
      end do
      call ctx%spkacci(2001_ip, t1 - 300.0_wp, 'J2000', 'NONE', center, st, lt)
      call ctx%spkacci(2021_ip, t1 - 300.0_wp, 'J2000', 'NONE', center, st21, lt)
      call check(all(st == st21), 'types 1 and 21: the same difference line, the same result')
   end subroutine test_difference_lines

   !> The derivative of a body's J2000 velocity relative to the Earth at
   !> ET: Richardson's extrapolation of two central differences.
   function richardson(body, et) result(a)
      integer(ip), intent(in) :: body  !! the body
      real(wp), intent(in) :: et  !! the epoch
      real(wp) :: a(3)  !! the acceleration
      real(wp), parameter :: h = 2.0_wp
      a = (4*cdiff(body, et, h/2) - cdiff(body, et, h))/3
   end function richardson

   !> A central difference of a body's J2000 velocity relative to the Earth.
   function cdiff(body, et, h) result(a)
      integer(ip), intent(in) :: body  !! the body
      real(wp), intent(in) :: et  !! the epoch
      real(wp), intent(in) :: h  !! the half step
      real(wp) :: a(3)  !! the difference
      real(wp) :: sp(6), sm(6), lt
      call ctx%spkez(body, et + h, 'J2000', 'NONE', center, sp, lt)
      call ctx%spkez(body, et - h, 'J2000', 'NONE', center, sm, lt)
      a = (sp(4:6) - sm(4:6))/(2*h)
   end function cdiff

   !> Type 5: one conic gives the two-body acceleration; two conics
   !> blended, a central difference of the velocity.
   subroutine test_conics()
      integer(ip), parameter :: analytic(2) = [2015_ip, 2017_ip]
      real(wp) :: st(9), lt, r, d1, d2
      integer :: k, i
      d1 = 0.0_wp
      d2 = 0.0_wp
      do k = 1, 5
         call ctx%spkacci(2005_ip, 500.0_wp + 1100.0_wp*k, 'J2000', 'NONE', center, st, lt)
         r = norm2(st(1:3))
         d1 = max(d1, reldiff(st(7:9), -gm*st(1:3)/r**3))
         call ctx%spkacci(2105_ip, 400.0_wp + 1100.0_wp*k, 'J2000', 'NONE', center, st, lt)
         d2 = max(d2, reldiff(st(7:9), richardson(2105_ip, 400.0_wp + 1100.0_wp*k)))
      end do
      call check(no_error('type 5') .and. d1 < 1.0e-12_wp, 'type 5: the two-body acceleration')
      if (d2 > 1.0e-7_wp) print '(a, es10.2)', 'type 5 (two conics): error ', d2
      call check(d2 < 1.0e-7_wp, 'type 5, two conics: a central difference')
      ! types 15 and 17: the derivative of the velocity (a central
      ! difference), not the two-body acceleration (the precession's terms)
      do k = 1, 2
         d1 = 0.0_wp
         d2 = 0.0_wp
         do i = 1, 5
            call ctx%spkacci(analytic(k), 500.0_wp + 7300.0_wp*i, 'J2000', 'NONE', center, st, lt)
            r = norm2(st(1:3))
            d1 = max(d1, reldiff(st(7:9), richardson(analytic(k), 500.0_wp + 7300.0_wp*i)))
            d2 = max(d2, reldiff(st(7:9), -gm*st(1:3)/r**3))
         end do
         if (d1 > 1.0e-9_wp) print '(a, i0, a, es10.2)', 'type ', analytic(k) - 2000, ': error ', d1
         call check(no_error('analytic types') .and. d1 < 1.0e-9_wp .and. d2 > 1.0e-6_wp, &
                    'analytic types: a central difference of the velocity')
      end do
   end subroutine test_conics

   !> EUL2XF2: its 6x6 is EUL2XF's; its second derivative block is a
   !> central difference of EUL2XF's derivative block (quadratic angles).
   subroutine test_euler()
      integer(ip), parameter :: axes(3, 3) = reshape([3_ip, 1_ip, 3_ip, 1_ip, 2_ip, 3_ip, 2_ip, 3_ip, 1_ip], [3, 3])
      real(wp), parameter :: h = 1.0e-4_wp
      real(wp) :: x9(9, 9), x6(6, 6), xp(6, 6), xm(6, 6), cd(3, 3), t
      integer :: k
      t = 3.0_wp
      do k = 1, 3
         call ctx%eul2xf2(eul(t, 2), axes(1, k), axes(2, k), axes(3, k), x9)
         call ctx%eul2xf(eul(t, 1), axes(1, k), axes(2, k), axes(3, k), x6)
         call ctx%eul2xf(eul(t + h, 1), axes(1, k), axes(2, k), axes(3, k), xp)
         call ctx%eul2xf(eul(t - h, 1), axes(1, k), axes(2, k), axes(3, k), xm)
         cd = (xp(4:6, 1:3) - xm(4:6, 1:3))/(2*h)
         call check(all(x9(1:6, 1:6) == x6), 'eul2xf2: its 6x6 is eul2xf''s')
         call check(all(x9(7:9, 7:9) == x6(1:3, 1:3)) .and. all(x9(7:9, 4:6) == 2*x6(4:6, 1:3)), &
                    'eul2xf2: the R and 2dR blocks')
         call check(maxval(abs(x9(7:9, 1:3) - cd)) < 1.0e-6_wp*maxval(abs(cd)), &
                    'eul2xf2: the second derivative against a central difference')
      end do
      call check(no_error('eul2xf2'), 'eul2xf2: no error')
   end subroutine test_euler

   !> Euler angles (quadratic) and their rates (and second derivatives:
   !> N = 2) at T.
   pure function eul(t, n) result(e)
      real(wp), intent(in) :: t  !! the epoch
      integer, intent(in) :: n  !! 1: 6 values; 2: 9 values
      real(wp), allocatable :: e(:)
      real(wp), parameter :: a(3) = [0.4_wp, 1.2_wp, -0.7_wp], b(3) = [0.3_wp, -0.2_wp, 0.5_wp], &
                             c(3) = [0.05_wp, 0.08_wp, -0.03_wp]
      if (n == 1) then
         e = [a + t*(b + t*c), b + 2*t*c]
      else
         e = [a + t*(b + t*c), b + 2*t*c, 2*c]
      end if
   end function eul

   !> SXFORM2 for frame pairs (text PCK, binary PCK, TK frames on them):
   !> the leading 6x6 is SXFORM's, the second derivative a central
   !> difference of SXFORM's derivative block; the inverse; a chain.
   subroutine test_frames()
      character(*), parameter :: frames(6) = [character(12) :: 'J2000', 'ECLIPJ2000', 'IAU_EARTH', &
                                               'MY_PCK', 'TK_ON_EARTH', 'TK_ON_PCK']
      real(wp), parameter :: et = 1.7e5_wp, h = 1.0_wp
      real(wp) :: x9(9, 9), y9(9, 9), z9(9, 9), x6(6, 6), xp(6, 6), xm(6, 6), cd(3, 3), id(9, 9), e
      integer :: i, j, k
      logical :: same
      character(80) :: what
      id = 0.0_wp
      do k = 1, 9
         id(k, k) = 1.0_wp
      end do
      do i = 1, size(frames)
         do j = 1, size(frames)
            write (what, '(4a)') trim(frames(i)), ' to ', trim(frames(j)), ': '
            call ctx%sxform2(trim(frames(i)), trim(frames(j)), et, x9)
            call ctx%sxform(trim(frames(i)), trim(frames(j)), et, x6)
            call ctx%sxform(trim(frames(i)), trim(frames(j)), et + h, xp)
            call ctx%sxform(trim(frames(i)), trim(frames(j)), et - h, xm)
            call check(no_error(trim(what)), trim(what) // 'no error')
            cd = (xp(4:6, 1:3) - xm(4:6, 1:3))/(2*h)
            same = all(x9(1:6, 1:6) == x6)
            call check(same, trim(what) // 'the leading 6x6 is SXFORM''s')
            e = maxval(abs(x9(7:9, 1:3) - cd))
            if (e > 1.0e-6_wp*max(maxval(abs(cd)), 1.0e-15_wp)) &
               print '(a, 2es12.3)', trim(what), e, maxval(abs(cd))
            call check(e <= 1.0e-6_wp*max(maxval(abs(cd)), 1.0e-15_wp), &
                       trim(what) // 'the second derivative against a central difference')
            call ctx%sxform2(trim(frames(j)), trim(frames(i)), et, y9)
            call check(maxval(abs(matmul(y9, x9) - id)) < 1.0e-12_wp, trim(what) // 'T T^-1 = I')
         end do
      end do
      ! switch frames: their selected base's transformation
      call ctx%sxform2('J2000', 'SW_PCK', et, x9)
      call ctx%sxform2('J2000', 'IAU_EARTH', et, y9)
      call check(no_error('switch (PCK)') .and. maxval(abs(x9 - y9)) < 1.0e-12_wp*maxval(abs(y9)), &
                 'sxform2: a switch frame with a PCK base')
      call ctx%sxform2('ECLIPJ2000', 'SW_TK', et, x9)
      call ctx%sxform2('ECLIPJ2000', 'TK_ON_EARTH', et, y9)
      call check(no_error('switch (TK)') .and. maxval(abs(x9 - y9)) < 1.0e-12_wp*maxval(abs(y9)), &
                 'sxform2: a switch frame with a TK base')
      ! a chain: J2000 -> TK_ON_EARTH -> TK_ON_PCK
      call ctx%sxform2('J2000', 'TK_ON_EARTH', et, x9)
      call ctx%sxform2('TK_ON_EARTH', 'TK_ON_PCK', et, y9)
      call ctx%sxform2('J2000', 'TK_ON_PCK', et, z9)
      call check(maxval(abs(matmul(y9, x9) - z9)) < 1.0e-12_wp, 'sxform2: the composition of a chain')
   end subroutine test_frames

   !> SPKACC in rotating frames: SPKEZR's state, and a central difference of
   !> SPKEZR's velocity (Richardson).
   subroutine test_rotating()
      character(*), parameter :: frames(4) = [character(12) :: 'IAU_EARTH', 'MY_PCK', 'TK_ON_EARTH', 'TK_ON_PCK']
      real(wp), parameter :: et = 2.2e5_wp, h = 2.0_wp
      real(wp) :: st(9), s6(6), a(3), lt
      integer :: i
      do i = 1, size(frames)
         call ctx%spkacc('2013', et, trim(frames(i)), 'NONE', 'EARTH', st, lt)
         call ctx%spkezr('2013', et, trim(frames(i)), 'NONE', 'EARTH', s6, lt)
         call check(no_error('spkacc ' // trim(frames(i))) .and. all(st(1:6) == s6), &
                    'spkacc in ' // trim(frames(i)) // ': SPKEZR''s state')
         a = (4*vdiff(trim(frames(i)), et, h/2) - vdiff(trim(frames(i)), et, h))/3
         if (reldiff(st(7:9), a) > 1.0e-7_wp) print '(2a, es10.2)', trim(frames(i)), ': ', reldiff(st(7:9), a)
         call check(reldiff(st(7:9), a) < 1.0e-7_wp, 'spkacc in ' // trim(frames(i)) // ': a central difference')
      end do
      ! the observer has a chain too: the Earth from body 2013
      call ctx%spkacc('EARTH', et, 'IAU_EARTH', 'NONE', '2013', st, lt)
      a = (4*vdiff2(et, h/2) - vdiff2(et, h))/3
      call check(no_error('spkacc Earth from 2013') .and. reldiff(st(7:9), a) < 1.0e-7_wp, &
                 'spkacc: the observer''s chain')
   end subroutine test_rotating

   !> A central difference of body 2013's velocity relative to the Earth in
   !> FRAME.
   function vdiff(frame, et, h) result(a)
      character(*), intent(in) :: frame  !! the frame
      real(wp), intent(in) :: et  !! the epoch
      real(wp), intent(in) :: h  !! the half step
      real(wp) :: a(3)  !! the difference
      real(wp) :: sp(6), sm(6), lt
      call ctx%spkezr('2013', et + h, frame, 'NONE', 'EARTH', sp, lt)
      call ctx%spkezr('2013', et - h, frame, 'NONE', 'EARTH', sm, lt)
      a = (sp(4:6) - sm(4:6))/(2*h)
   end function vdiff

   !> A central difference of the Earth's velocity relative to body 2013 in
   !> IAU_EARTH.
   function vdiff2(et, h) result(a)
      real(wp), intent(in) :: et  !! the epoch
      real(wp), intent(in) :: h  !! the half step
      real(wp) :: a(3)  !! the difference
      real(wp) :: sp(6), sm(6), lt
      call ctx%spkezr('EARTH', et + h, 'IAU_EARTH', 'NONE', '2013', sp, lt)
      call ctx%spkezr('EARTH', et - h, 'IAU_EARTH', 'NONE', '2013', sm, lt)
      a = (sp(4:6) - sm(4:6))/(2*h)
   end function vdiff2

   !> Prepared state queries with accelerations: SPKACC's results, to the
   !> last bit, one epoch at a time and in a batch, for chains of segments
   !> of types 2, 3 and 13 with links in inertial and rotating frames, in
   !> inertial and rotating output frames.
   subroutine test_queries()
      character(*), parameter :: frames(5) = [character(12) :: 'J2000', 'ECLIPJ2000', 'IAU_EARTH', &
                                              'MY_PCK', 'TK_ON_PCK']
      character(*), parameter :: pairs(2, 8) = reshape([character(5) :: &
         '2002', 'EARTH', '2003', 'EARTH', '2013', 'EARTH', '2002', '2013', &
         'EARTH', '2003', '3002', 'EARTH', '3003', '2013', '3002', '3003'], [2, 8])
      type(state_query) :: q
      real(wp) :: ets(40), states(6, 40), accs(3, 40), lts(40), st(9), s6(6), a(3), lt
      integer :: i, j, k
      logical :: same
      ! epochs back and forth across the records (the cached record changes)
      ets = [(t0 + 17.0_wp + mod(k*37, 39)*1.0e4_wp, k = 1, 40)]
      same = .true.
      do i = 1, size(pairs, 2)
         do j = 1, size(frames)
            call ctx%prepare_state(q, trim(pairs(1, i)), trim(pairs(2, i)), trim(frames(j)), 'NONE')
            call ctx%query_state(q, ets, states, lts, accs)
            do k = 1, size(ets)
               call ctx%spkacc(trim(pairs(1, i)), ets(k), trim(frames(j)), 'NONE', trim(pairs(2, i)), st, lt)
               call ctx%query_state(q, ets(k), s6, lt, a)
               if (.not. (all(states(:, k) == st(1:6)) .and. all(accs(:, k) == st(7:9)) &
                          .and. all(s6 == st(1:6)) .and. all(a == st(7:9)) .and. lts(k) == lt)) then
                  if (same) print '(5a, i0)', 'query differs: ', trim(pairs(1, i)), ' from ', &
                                              trim(pairs(2, i)), ' in ' // trim(frames(j)) // ' at ', k
                  same = .false.
               end if
               ! the states without accelerations: SPKEZR's
               call ctx%query_state(q, ets(k), s6, lt)
               same = same .and. all(s6 == st(1:6))
            end do
         end do
      end do
      call check(no_error('query accelerations') .and. same, 'prepared queries: SPKACC''s accelerations')
      call ctx%prepare_state(q, '2013', 'EARTH', 'IAU_EARTH', 'LT+S')
      call ctx%query_state(q, ets(1), s6, lt, a)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'prepared queries: a correction')
   end subroutine test_queries

   !> Programmatic bodies: a provider with an acceleration, and one without.
   subroutine test_providers()
      type(ephemeris_procedure) :: p
      real(wp) :: st(9), lt
      p%f => circle_state
      call spice%add_ephemeris(-500_ip, center, 'J2000', t0, t1, p)
      call ctx%spkacc('-500', 1.0e3_wp, 'J2000', 'NONE', 'EARTH', st, lt)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'a provider without an acceleration')
      p%acc_f => circle_acc
      call spice%add_ephemeris(-500_ip, center, 'J2000', t0, t1, p)
      call ctx%spkacc('-500', 1.0e3_wp, 'J2000', 'NONE', 'EARTH', st, lt)
      call check(no_error('provider acceleration') .and. &
                 reldiff(st(7:9), -(1.0e-3_wp)**2*st(1:3)) < 1.0e-14_wp, 'a provider''s acceleration')
      call spice%remove_ephemeris(-500_ip)
   end subroutine test_providers

   !> A circle of radius 10000 km and rate 1e-3 rad/s.
   subroutine circle_state(ctx, body, et, state, found)
      class(pepper_context), intent(inout) :: ctx  !! the context of the query
      integer(ip), intent(in) :: body  !! the body
      real(wp), intent(in) :: et  !! the epoch
      real(wp), intent(out) :: state(6)  !! the state
      logical, intent(out) :: found  !! a state is available
      real(wp), parameter :: r = 1.0e4_wp, w = 1.0e-3_wp
      state = [r*cos(w*et), r*sin(w*et), 0.0_wp, -r*w*sin(w*et), r*w*cos(w*et), 0.0_wp]
      found = .true.
      if (ctx%failed() .or. body == 0) found = .false.
   end subroutine circle_state

   !> The circle's state and acceleration.
   subroutine circle_acc(ctx, body, et, state, acc, found)
      class(pepper_context), intent(inout) :: ctx  !! the context of the query
      integer(ip), intent(in) :: body  !! the body
      real(wp), intent(in) :: et  !! the epoch
      real(wp), intent(out) :: state(6)  !! the state
      real(wp), intent(out) :: acc(3)  !! the acceleration
      logical, intent(out) :: found  !! a state is available
      call circle_state(ctx, body, et, state, found)
      acc = -(1.0e-3_wp)**2*state(1:3)
   end subroutine circle_acc

   !> SPICE(NOACCELERATION): a correction, a type 17 segment, a dynamic
   !> frame, a programmatic frame; and the names and SPKEZR's errors.
   subroutine test_errors()
      type(frame_procedure) :: f
      real(wp) :: st(9), lt, x9(9, 9)
      call ctx%spkacc('2013', 1.0e5_wp, 'J2000', 'LT+S', 'EARTH', st, lt)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'spkacc: LT+S')
      call ctx%spkacc('2013', 1.0e5_wp, 'J2000', 'BAD', 'EARTH', st, lt)
      call check(short_error() /= ' ', 'spkacc: an invalid correction')
      call ctx%spkacc('2013', 1.0e5_wp, 'MY_MOD', 'NONE', 'EARTH', st, lt)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'spkacc: a dynamic frame')
      call ctx%sxform2('J2000', 'MY_MOD', 1.0e5_wp, x9)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'sxform2: a dynamic frame')
      f%f => spin
      call spice%add_frame('MY_SPIN', 3000004_ip, 399_ip, f)
      call ctx%sxform2('MY_SPIN', 'J2000', 1.0e5_wp, x9)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'sxform2: a programmatic frame')
      call ctx%spkacc('NO_SUCH_BODY', 1.0e5_wp, 'J2000', 'NONE', 'EARTH', st, lt)
      call check(short_error() == 'SPICE(IDCODENOTFOUND)', 'spkacc: an unknown target')
      call ctx%spkacc('2013', 1.0e5_wp, 'NO_SUCH_FRAME', 'NONE', 'EARTH', st, lt)
      call check(short_error() == 'SPICE(UNKNOWNFRAME)', 'spkacc: an unknown frame')
      call ctx%spkacc('2013', 9.0e5_wp, 'J2000', 'NONE', 'EARTH', st, lt)
      call check(short_error() == 'SPICE(SPKINSUFFDATA)', 'spkacc: no data')
      call ctx%sxform2('J2000', 'NO_SUCH_FRAME', 1.0e5_wp, x9)
      call check(short_error() == 'SPICE(UNKNOWNFRAME)', 'sxform2: an unknown frame')
   end subroutine test_errors

   !> Programmatic frames: a provider with `transform2` (SXFORM2 against
   !> central differences of SXFORM, SPKACC against a central difference of
   !> SPKEZR's velocity, prepared queries against SPKACC); TK frames below a
   !> provider without one (its link is not needed); its own link, and a
   !> provider whose 9x9 leads to another frame than its 6x6 (errors).
   subroutine test_programmatic_frames()
      real(wp), parameter :: et = 2.2e5_wp, h = 2.0_wp
      type(frame_procedure) :: f
      type(state_query) :: q
      real(wp) :: x9(9, 9), x6(6, 6), xp(6, 6), xm(6, 6), xp2(6, 6), xm2(6, 6), d2(3, 3), y9(9, 9)
      real(wp) :: st(9), s6(6), a(3), lt
      f%f => prog_rot
      f%transform2_f => prog_rot9
      call spice%add_frame('PROG_ROT', 3000011_ip, 399_ip, f)
      ! the 9x9: SXFORM's 6x6, and a central difference of its dR/dt (Richardson)
      call ctx%sxform2('PROG_ROT', 'J2000', et, x9)
      call ctx%sxform('PROG_ROT', 'J2000', et, x6)
      call check(no_error('sxform2 PROG_ROT') .and. all(x9(1:6, 1:6) == x6), &
                 'programmatic frame: sxform2''s 6x6 is SXFORM''s')
      call ctx%sxform('PROG_ROT', 'J2000', et + h, xp)
      call ctx%sxform('PROG_ROT', 'J2000', et - h, xm)
      call ctx%sxform('PROG_ROT', 'J2000', et + h/2, xp2)
      call ctx%sxform('PROG_ROT', 'J2000', et - h/2, xm2)
      d2 = (4*(xp2(4:6, 1:3) - xm2(4:6, 1:3))/h - (xp(4:6, 1:3) - xm(4:6, 1:3))/(2*h))/3
      call check(reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9])) < 1.0e-7_wp, &
                 'programmatic frame: sxform2''s d2R/dt2 (a central difference)')
      call check(maxval(abs(x9(7:9, 4:6) - 2*x9(4:6, 1:3))) < 1.0e-18_wp .and. &
                 maxval(abs(x9(7:9, 7:9) - x9(1:3, 1:3))) < 1.0e-15_wp .and. all(x9(1:6, 7:9) == 0.0_wp), &
                 'programmatic frame: sxform2''s other blocks')
      call ctx%sxform2('J2000', 'PROG_ROT', et, y9)
      call check(no_error('sxform2 J2000 to PROG_ROT') .and. &
                 maxval(abs(matmul(y9, x9) - identity9())) < 1.0e-12_wp, 'programmatic frame: the inverse')
      ! SPKACC in the frame, and the prepared query
      call ctx%spkacc('2013', et, 'PROG_ROT', 'NONE', 'EARTH', st, lt)
      call ctx%spkezr('2013', et, 'PROG_ROT', 'NONE', 'EARTH', s6, lt)
      call check(no_error('spkacc PROG_ROT') .and. all(st(1:6) == s6), &
                 'spkacc in a programmatic frame: SPKEZR''s state')
      a = (4*vdiff('PROG_ROT', et, h/2) - vdiff('PROG_ROT', et, h))/3
      call check(reldiff(st(7:9), a) < 1.0e-7_wp, 'spkacc in a programmatic frame: a central difference')
      call ctx%prepare_state(q, '2013', 'EARTH', 'PROG_ROT', 'NONE')
      call ctx%query_state(q, et, s6, lt, a)
      call check(no_error('query PROG_ROT') .and. all(s6 == st(1:6)) .and. all(a == st(7:9)), &
                 'prepared query in a programmatic frame: SPKACC''s')
      ! TK frames below a programmatic frame without transform2: their
      ! common ancestor is the programmatic frame, whose link is not needed
      f%f => spin
      f%transform2_f => null()
      call spice%add_frame('PROG_NO', 3000014_ip, 399_ip, f)
      call define_frame('TK_ON_PROG1', 3000012_ip, 4_ip, 3000012_ip, 399_ip)
      call spice%pcpool('TKFRAME_3000012_RELATIVE', 1_ip, ['PROG_NO'])
      call spice%pcpool('TKFRAME_3000012_SPEC', 1_ip, ['ANGLES'])
      call spice%pcpool('TKFRAME_3000012_UNITS', 1_ip, ['DEGREES'])
      call spice%pipool('TKFRAME_3000012_AXES', 3_ip, [3_ip, 1_ip, 3_ip])
      call spice%pdpool('TKFRAME_3000012_ANGLES', 3_ip, [15.0_wp, -25.0_wp, 35.0_wp])
      call define_frame('TK_ON_PROG2', 3000013_ip, 4_ip, 3000013_ip, 399_ip)
      call spice%pcpool('TKFRAME_3000013_RELATIVE', 1_ip, ['PROG_NO'])
      call spice%pcpool('TKFRAME_3000013_SPEC', 1_ip, ['ANGLES'])
      call spice%pcpool('TKFRAME_3000013_UNITS', 1_ip, ['DEGREES'])
      call spice%pipool('TKFRAME_3000013_AXES', 3_ip, [1_ip, 2_ip, 3_ip])
      call spice%pdpool('TKFRAME_3000013_ANGLES', 3_ip, [5.0_wp, 6.0_wp, -7.0_wp])
      call ctx%sxform2('TK_ON_PROG1', 'TK_ON_PROG2', et, x9)
      call ctx%sxform('TK_ON_PROG1', 'TK_ON_PROG2', et, x6)
      call check(no_error('sxform2 below PROG_NO') .and. all(x9(1:6, 1:6) == x6) .and. &
                 all(x9(7:9, 1:6) == 0.0_wp), 'TK frames below a programmatic frame without transform2')
      call ctx%sxform2('TK_ON_PROG1', 'PROG_NO', et, x9)
      call check(no_error('sxform2 TK to PROG_NO'), 'a TK frame to its programmatic frame without transform2')
      call ctx%sxform2('TK_ON_PROG1', 'J2000', et, x9)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'through a programmatic frame without transform2')
      ! a 9x9 to another frame than the 6x6
      f%f => spin
      f%transform2_f => prog_rot9
      call spice%add_frame('PROG_BAD', 3000015_ip, 399_ip, f)
      call ctx%sxform2('PROG_BAD', 'J2000', et, x9)
      call check(short_error() == 'SPICE(INCONSISTENTFRAME)', 'a programmatic frame''s inconsistent 9x9')
   end subroutine test_programmatic_frames

   !> Rotation tables (CK type 5 in memory): a rotation about Z with a
   !> constant angular acceleration, sampled every 10 s, as Lagrange
   !> without angular velocities (subtype 1), Lagrange with them (3) and
   !> Hermite (0). SXFORM2: SXFORM's 6x6 to the last bit; d2R/dt2 against
   !> the analytic one and a central difference of SXFORM's dR/dt.
   subroutine test_rotation_tables()
      integer, parameter :: n = 41
      real(wp), parameter :: et = 203.7_wp, h = 0.5_wp
      character(*), parameter :: names(3) = [character(17) :: 'TABLE_LAGRANGE', 'TABLE_LAGRANGE_AV', 'TABLE_HERMITE']
      type(kernel_builder) :: kb
      real(wp) :: epochs(n), rots(3, 3, n), av(3, n), x9(9, 9), x6(6, 6), xp(6, 6), xm(6, 6), xp2(6, 6), xm2(6, 6)
      real(wp) :: d2(3, 3), c, s, th, w
      integer :: k
      do k = 1, n
         epochs(k) = 10.0_wp*(k - 1)
         th = table_angle(epochs(k), 0)
         c = cos(th)
         s = sin(th)
         rots(:, :, k) = reshape([c, -s, 0.0_wp, s, c, 0.0_wp, 0.0_wp, 0.0_wp, 1.0_wp], [3, 3])   ! base to frame
         av(:, k) = [0.0_wp, 0.0_wp, table_angle(epochs(k), 1)]
      end do
      call kb%frame_rotations(ctx, trim(names(1)), 3000021_ip, 399_ip, 'J2000', epochs, rots, 7_ip)
      call kb%frame_rotations(ctx, trim(names(2)), 3000022_ip, 399_ip, 'J2000', epochs, rots, 7_ip, av=av)
      call kb%frame_rotations(ctx, trim(names(3)), 3000023_ip, 399_ip, 'J2000', epochs, rots, 7_ip, av=av, &
                              method='HERMITE')
      call spice%load_kernel('rotation tables', kb)
      call check(no_error('rotation tables'), 'rotation tables: loaded')
      ! the analytic d2R/dt2 of the rotation from the frame to J2000
      th = table_angle(et, 0)
      w = table_angle(et, 1)
      c = cos(th)
      s = sin(th)
      d2 = table_angle(et, 2)*reshape([-s, c, 0.0_wp, -c, -s, 0.0_wp, 0.0_wp, 0.0_wp, 0.0_wp], [3, 3]) &
           + w**2*reshape([-c, -s, 0.0_wp, s, -c, 0.0_wp, 0.0_wp, 0.0_wp, 0.0_wp], [3, 3])
      do k = 1, size(names)
         call ctx%sxform2(trim(names(k)), 'J2000', et, x9)
         call ctx%sxform(trim(names(k)), 'J2000', et, x6)
         call check(no_error('sxform2 ' // trim(names(k))) .and. all(x9(1:6, 1:6) == x6), &
                    trim(names(k)) // ': sxform2''s 6x6 is SXFORM''s')
         if (reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9])) > 1.0e-9_wp) &
            print '(2a, es10.2)', trim(names(k)), ': ', reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9]))
         call check(reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9])) < 1.0e-9_wp, &
                    trim(names(k)) // ': d2R/dt2 (analytic)')
         call ctx%sxform(trim(names(k)), 'J2000', et + h, xp)
         call ctx%sxform(trim(names(k)), 'J2000', et - h, xm)
         call ctx%sxform(trim(names(k)), 'J2000', et + h/2, xp2)
         call ctx%sxform(trim(names(k)), 'J2000', et - h/2, xm2)
         d2 = (4*(xp2(4:6, 1:3) - xm2(4:6, 1:3))/h - (xp(4:6, 1:3) - xm(4:6, 1:3))/(2*h))/3
         if (reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9])) > 1.0e-9_wp) &
            print '(2a, es10.2)', trim(names(k)), ': ', reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9]))
         call check(reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9])) < 1.0e-9_wp, &
                    trim(names(k)) // ': d2R/dt2 (a central difference of SXFORM)')
         ! restore the analytic d2R for the next table
         d2 = table_angle(et, 2)*reshape([-s, c, 0.0_wp, -c, -s, 0.0_wp, 0.0_wp, 0.0_wp, 0.0_wp], [3, 3]) &
              + w**2*reshape([-c, -s, 0.0_wp, s, -c, 0.0_wp, 0.0_wp, 0.0_wp, 0.0_wp], [3, 3])
      end do
      call spice%unload('rotation tables')
   end subroutine test_rotation_tables

   !> The angle of the rotation tables' frames about Z relative to J2000,
   !> and its first and second derivatives (K = 0, 1, 2) at ET:
   !> 0.2 + 1e-3 t + 2e-6 t^2.
   pure real(wp) function table_angle(et, k)
      real(wp), intent(in) :: et  !! the epoch
      integer, intent(in) :: k  !! the derivative
      select case (k)
      case (0)
         table_angle = 0.2_wp + 1.0e-3_wp*et + 2.0e-6_wp*et**2
      case (1)
         table_angle = 1.0e-3_wp + 4.0e-6_wp*et
      case default
         table_angle = 4.0e-6_wp
      end select
   end function table_angle

   !> CK frames of types 2 to 6 (a CK file, a type 1 SCLK kept in TDT with
   !> 1000/1.001 ticks a second): a rotation about a fixed axis with a
   !> constant angular acceleration (type 2: a constant rate). SXFORM2's 6x6
   !> is SXFORM's to the last bit, and its d2R/dt2 is the analytic one, as
   !> closely as each type interpolates (type 3: constant-rate rotation
   !> between the instants, 1e-4; Chebyshev and Lagrange: 1e-8; type 2: 1e-11).
   subroutine test_ck_frames()
      character(*), parameter :: ck = 'test_accelerations.bc'
      character(*), parameter :: names(5) = [character(8) :: 'CK_T2', 'CK_T3', 'CK_T4', 'CK_T5', 'CK_T6']
      integer(ip), parameter :: codes(5) = [-77002_ip, -77003_ip, -77004_ip, -77005_ip, -77006_ip]
      real(wp), parameter :: tols(5) = [1.0e-11_wp, 1.0e-4_wp, 1.0e-8_wp, 1.0e-8_wp, 1.0e-8_wp]
      real(wp), parameter :: rate = 1.001_wp/1000  !! nominal seconds per tick
      integer, parameter :: n = 41, nc = 12
      real(wp) :: ets(n), ticks(n), q(4, n), av(3, n), q2(4, n), av2(3, n), pk(7, n)
      real(wp) :: x9(9, 9), x6(6, 6), d2(3, 3), et, a, b, tk(nc), y(7, nc), cf(nc, 7)
      real(wp), allocatable :: pkt4(:)
      integer(ip) :: h, sizes(n), np4
      integer :: k, j, m, i
      call delete(ck)
      call spice%pdpool('DELTET/DELTA_T_A', 1_ip, [32.184_wp])
      call spice%pdpool('DELTET/K', 1_ip, [1.657e-3_wp])
      call spice%pdpool('DELTET/EB', 1_ip, [1.671e-2_wp])
      call spice%pdpool('DELTET/M', 2_ip, [6.239996_wp, 1.99096871e-7_wp])
      call spice%pipool('SCLK_DATA_TYPE_77', 1_ip, [1_ip])
      call spice%pipool('SCLK01_TIME_SYSTEM_77', 1_ip, [2_ip])
      call spice%pipool('SCLK01_N_FIELDS_77', 1_ip, [2_ip])
      call spice%pdpool('SCLK01_MODULI_77', 2_ip, [1.0e9_wp, 1000.0_wp])
      call spice%pdpool('SCLK01_OFFSETS_77', 2_ip, [0.0_wp, 0.0_wp])
      call spice%pipool('SCLK01_OUTPUT_DELIM_77', 1_ip, [1_ip])
      call spice%pdpool('SCLK_PARTITION_START_77', 1_ip, [0.0_wp])
      call spice%pdpool('SCLK_PARTITION_END_77', 1_ip, [1.0e15_wp])
      call spice%pdpool('SCLK01_COEFFICIENTS_77', 3_ip, [0.0_wp, -1000.0_wp, 1.001_wp])
      do k = 1, size(names)
         call define_frame(trim(names(k)), codes(k), 3_ip, codes(k), -77_ip)
      end do
      call define_frame('CK_T1', -77001_ip, 3_ip, -77001_ip, -77_ip)
      do k = 1, n
         ets(k) = 10.0_wp*(k - 1)
         call ctx%sce2c(-77_ip, ets(k), ticks(k))
         call ck_pointing(ets(k), 2, q(:, k), av(:, k))
         call ck_pointing(ets(k), 1, q2(:, k), av2(:, k))
         pk(:, k) = [q(:, k), av(:, k)]
      end do
      call check(no_error('CK clock'), 'CK frames: the clock')
      call ctx%ckopn(ck, 'accelerations', 0_ip, h)
      ! type 2: constant rate (the second motion) in each interval
      call ctx%ckw02(h, ticks(1), ticks(n), codes(1), 'J2000', 'type 2', int(n - 1, ip), ticks(1:n-1), &
                     ticks(2:n), q2, av2, [(rate, k = 1, n - 1)])
      call ctx%ckw01(h, ticks(1), ticks(n), -77001_ip, 'J2000', .true., 'type 1', int(n, ip), ticks, q, av)
      call ctx%ckw03(h, ticks(1), ticks(n), codes(2), 'J2000', .true., 'type 3', int(n, ip), ticks, q, av, &
                     1_ip, ticks(1:1))
      ! type 4: Chebyshev series (degree NC - 1) of the quaternion and the
      ! angular velocity over each 40 s, in ticks
      allocate (pkt4(10*(9 + 7*nc)))
      np4 = 0
      m = 0
      do k = 1, n - 4, 4
         a = ticks(k)
         b = ticks(k + 4)
         do j = 1, nc
            tk(j) = cos(acos(-1.0_wp)*(j - 0.5_wp)/nc)
            call ctx%sct2e(-77_ip, (a + b)/2 + tk(j)*(b - a)/2, et)
            call ck_pointing(et, 2, y(1:4, j), y(5:7, j))
         end do
         do i = 0, nc - 1
            cf(i + 1, :) = 0.0_wp
            do j = 1, nc
               cf(i + 1, :) = cf(i + 1, :) + y(:, j)*cos(i*acos(tk(j)))
            end do
            cf(i + 1, :) = cf(i + 1, :)*2/nc
         end do
         cf(1, :) = cf(1, :)/2
         np4 = np4 + 1
         sizes(np4) = 2 + 7 + 7*nc
         pkt4(m + 1:m + sizes(np4)) = [(a + b)/2, (b - a)/2, (real(nc, wp), j = 1, 7), reshape(cf, [7*nc])]
         m = m + sizes(np4)
      end do
      call ctx%ckw04b(h, ticks(1), codes(3), 'J2000', .true., 'type 4')
      call ctx%ckw04a(h, np4, sizes, pkt4, [(ticks(4*(k - 1) + 1), k = 1, np4)])
      call ctx%ckw04e(h, ticks(4*np4 + 1))
      call ctx%ckw05(h, 3_ip, 7_ip, ticks(1), ticks(n), codes(4), 'J2000', .true., 'type 5', int(n, ip), ticks, &
                     reshape(pk, [7*n]), rate, 1_ip, ticks(1:1))
      call ctx%ckw06(h, codes(5), 'J2000', .true., ticks(1), ticks(n), 'type 6', 1_ip, [int(n, ip)], [3_ip], &
                     [7_ip], reshape(pk, [7*n]), [rate], ticks, [ticks(1), ticks(n)], .false.)
      call ctx%ckcls(h)
      call check(no_error('write the CK'), 'CK frames: write the CK')
      call spice%furnsh(ck)
      et = 203.7_wp
      do k = 1, size(names)
         call ctx%sxform2(trim(names(k)), 'J2000', et, x9)
         call ctx%sxform(trim(names(k)), 'J2000', et, x6)
         call check(no_error('sxform2 ' // trim(names(k))) .and. all(x9(1:6, 1:6) == x6), &
                    trim(names(k)) // ': sxform2''s 6x6 is SXFORM''s')
         d2 = ck_d2(et, merge(1, 2, k == 1))
         if (reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9])) > tols(k)) &
            print '(2a, es10.2)', trim(names(k)), ': ', reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9]))
         call check(reldiff(reshape(x9(7:9, 1:3), [9]), reshape(d2, [9])) < tols(k), &
                    trim(names(k)) // ': d2R/dt2')
      end do
      ! type 1 (discrete pointing): a rotation and angular velocity at the
      ! instants, no angular acceleration
      call ctx%sxform('CK_T1', 'J2000', ets(21), x6)
      call check(no_error('sxform CK_T1'), 'CK type 1: SXFORM at an instant')
      call ctx%sxform2('CK_T1', 'J2000', ets(21), x9)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'CK type 1: no acceleration')
      call spice%unload(ck)
      call delete(ck)
   end subroutine test_ck_frames

   !> The CK test's motion (K = 1: a constant rate; 2: and a constant
   !> angular acceleration) about a fixed axis: the angle and its first and
   !> second derivatives at ET.
   pure function ck_angle(et, k) result(th)
      real(wp), intent(in) :: et  !! the epoch
      integer, intent(in) :: k  !! the motion
      real(wp) :: th(0:2)  !! the angle and its derivatives
      th = [0.2_wp + 1.0e-3_wp*et, 1.0e-3_wp, 0.0_wp]
      if (k == 2) th = th + [2.0e-6_wp*et**2, 4.0e-6_wp*et, 4.0e-6_wp]
   end function ck_angle

   !> The axis of the CK test's motion, and its cross-product matrix.
   pure function ck_axis() result(kx)
      real(wp) :: kx(3, 3)  !! [a x]
      real(wp) :: ax(3)
      ax = [1.0_wp, 2.0_wp, 3.0_wp]/sqrt(14.0_wp)
      kx = reshape([0.0_wp, ax(3), -ax(2), -ax(3), 0.0_wp, ax(1), ax(2), -ax(1), 0.0_wp], [3, 3])
   end function ck_axis

   !> The rotation from the CK test's frame to J2000 (Rodrigues).
   pure function ck_rotation(et, k) result(r)
      real(wp), intent(in) :: et  !! the epoch
      integer, intent(in) :: k  !! the motion
      real(wp) :: r(3, 3)  !! the rotation
      real(wp) :: th(0:2), kx(3, 3)
      integer :: i
      th = ck_angle(et, k)
      kx = ck_axis()
      r = sin(th(0))*kx + (1 - cos(th(0)))*matmul(kx, kx)
      do i = 1, 3
         r(i, i) = r(i, i) + 1
      end do
   end function ck_rotation

   !> The CK test's d2R/dt2 (frame to J2000): (th'' K + th'^2 K^2) R.
   pure function ck_d2(et, k) result(d2)
      real(wp), intent(in) :: et  !! the epoch
      integer, intent(in) :: k  !! the motion
      real(wp) :: d2(3, 3)  !! the second derivative
      real(wp) :: th(0:2), kx(3, 3)
      th = ck_angle(et, k)
      kx = ck_axis()
      d2 = matmul(th(2)*kx + th(1)**2*matmul(kx, kx), ck_rotation(et, k))
   end function ck_d2

   !> The CK test's pointing at ET: the quaternion of the C-matrix (J2000
   !> to the frame) and the angular velocity (rad/s, in J2000).
   subroutine ck_pointing(et, k, q, av)
      real(wp), intent(in) :: et  !! the epoch
      integer, intent(in) :: k  !! the motion
      real(wp), intent(out) :: q(4)  !! the quaternion
      real(wp), intent(out) :: av(3)  !! the angular velocity
      real(wp) :: th(0:2), c(3, 3)
      c = transpose(ck_rotation(et, k))
      call ctx%m2q(c, q)
      th = ck_angle(et, k)
      av = th(1)*[1.0_wp, 2.0_wp, 3.0_wp]/sqrt(14.0_wp)
   end subroutine ck_pointing

   !> The bodies of the light time tests (type 13, 41 states each): the
   !> Earth around the barycenter (a circle of 1.5e8 km, period about a
   !> year) and body 3301 around it (1e9 km, so a light time near 3300 s).
   subroutine write_barycentric(h)
      integer(ip), intent(in) :: h  !! the SPK being written
      integer, parameter :: n = 41
      real(wp) :: ep(n), se(6, n), sf(6, n)
      integer :: k
      do k = 1, n
         ep(k) = t0 + (t1 - t0)*(k - 1)/(n - 1)
         se(:, k) = circle(1.5e8_wp, 2.0e-7_wp, 0.3_wp, ep(k))
         sf(:, k) = circle(1.0e9_wp, 3.0e-8_wp, -0.2_wp, ep(k))
      end do
      call ctx%spkw13(h, 399_ip, 0_ip, 'J2000', t0, t1, 'Earth', 7_ip, int(n, ip), se, ep)
      call ctx%spkw13(h, 3301_ip, 0_ip, 'J2000', t0, t1, 'far body', 7_ip, int(n, ip), sf, ep)
   end subroutine write_barycentric

   !> A circular orbit inclined by INC about X: the state at T.
   pure function circle(r, w, inc, t) result(st)
      real(wp), intent(in) :: r  !! the radius
      real(wp), intent(in) :: w  !! the rate
      real(wp), intent(in) :: inc  !! the inclination
      real(wp), intent(in) :: t  !! the epoch
      real(wp) :: st(6)  !! the state
      st = [r*cos(w*t), r*sin(w*t)*cos(inc), r*sin(w*t)*sin(inc), &
            -r*w*sin(w*t), r*w*cos(w*t)*cos(inc), r*w*cos(w*t)*sin(inc)]
   end function circle

   !> Light time corrections (LT, CN, XLT, XCN): SPKACC's state is
   !> SPKEZR's to the last bit, and its acceleration a central difference of
   !> SPKEZR's velocity (Richardson), for a near target (body 2013) and a
   !> far one (3301), in J2000, a PCK frame centered on the observer, and a
   !> rotating frame centered on body 3301 (SPKEZ's three branches for the
   !> frame's light time); prepared queries give SPKACC's results. Stellar
   !> aberration: SPICE(NOACCELERATION).
   subroutine test_light_time()
      character(*), parameter :: corrs(4) = [character(4) :: 'LT', 'CN', 'XLT', 'XCN']
      character(*), parameter :: frames(3) = [character(9) :: 'J2000', 'IAU_EARTH', 'PROG_FAR']
      character(*), parameter :: targs(2) = [character(4) :: '2013', '3301']
      real(wp), parameter :: et = 2.1e5_wp
      type(frame_procedure) :: f
      type(state_query) :: q
      real(wp) :: st(9), s6(6), a(3), lt, lt2, worst, h
      integer :: i, j, k
      logical :: same
      f%f => prog_rot
      f%transform2_f => prog_rot9
      call spice%add_frame('PROG_FAR', 3000031_ip, 3301_ip, f)
      worst = 0.0_wp
      same = .true.
      do i = 1, size(corrs)
         do j = 1, size(frames)
            do k = 1, size(targs)
               call ctx%spkacc(trim(targs(k)), et, trim(frames(j)), trim(corrs(i)), 'EARTH', st, lt)
               call ctx%spkezr(trim(targs(k)), et, trim(frames(j)), trim(corrs(i)), 'EARTH', s6, lt2)
               if (.not. no_error('spkacc ' // trim(corrs(i)) // ' ' // trim(frames(j)))) then
                  same = .false.
                  cycle
               end if
               same = same .and. all(st(1:6) == s6) .and. lt == lt2
               ! the step: wide in J2000 (the barycentric positions' rounding,
               ! about 1e-12 km/s, over small accelerations), narrower in the
               ! rotating frames (their truncation error)
               h = merge(200.0_wp, 50.0_wp, frames(j) == 'J2000')
               a = (4*ldiff(trim(targs(k)), et, trim(frames(j)), trim(corrs(i)), h/2) &
                    - ldiff(trim(targs(k)), et, trim(frames(j)), trim(corrs(i)), h))/3
               if (reldiff(st(7:9), a) > 1.0e-7_wp) print '(6a, es10.2)', 'light time: ', trim(targs(k)), ' ', &
                  trim(frames(j)), ' ', trim(corrs(i)), reldiff(st(7:9), a)
               worst = max(worst, reldiff(st(7:9), a))
               ! the prepared query
               call ctx%prepare_state(q, trim(targs(k)), 'EARTH', trim(frames(j)), trim(corrs(i)))
               call ctx%query_state(q, et, s6, lt2, a)
               same = same .and. all(s6 == st(1:6)) .and. all(a == st(7:9)) .and. lt2 == lt
            end do
         end do
      end do
      call check(same, 'light time: SPKEZR''s states, the queries SPKACC''s results')
      call check(worst < 1.0e-7_wp, 'light time: the acceleration (a central difference)')
      call ctx%spkacc('3301', et, 'J2000', 'LT+S', 'EARTH', st, lt)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'light time: stellar aberration')
      call ctx%prepare_state(q, '3301', 'EARTH', 'J2000', 'CN+S')
      call ctx%query_state(q, et, s6, lt2, a)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'light time: stellar aberration (query)')
   end subroutine test_light_time

   !> A central difference of SPKEZR's corrected velocity (observer: the
   !> Earth).
   function ldiff(targ, et, frame, corr, hh) result(d)
      character(*), intent(in) :: targ  !! the target
      real(wp), intent(in) :: et  !! the epoch
      character(*), intent(in) :: frame  !! the frame
      character(*), intent(in) :: corr  !! the aberration correction
      real(wp), intent(in) :: hh  !! the half step
      real(wp) :: d(3)  !! the difference
      real(wp) :: sp(6), sm(6), l
      call ctx%spkezr(targ, et + hh, frame, corr, 'EARTH', sp, l)
      call ctx%spkezr(targ, et - hh, frame, corr, 'EARTH', sm, l)
      d = (sp(4:6) - sm(4:6))/(2*hh)
   end function ldiff

   !> Constant-position and constant-velocity observers and targets
   !> (SPKCPOA, SPKCVOA, SPKCPTA, SPKCVTA): a station fixed in IAU_EARTH
   !> (and one moving uniformly in it) observing bodies 2013 and 3301, and
   !> a landmark fixed in IAU_EARTH (and one moving) seen from them. The
   !> states are SPKCPO's, SPKCVO's, SPKCPT's and SPKCVT's to the last bit;
   !> the accelerations central differences of their velocities, for the
   !> corrections NONE, LT, CN and XCN, the three evaluation loci, and the
   !> output frames J2000 and IAU_EARTH.
   subroutine test_constant_states()
      character(*), parameter :: corrs(4) = [character(4) :: 'NONE', 'LT', 'CN', 'XCN']
      character(*), parameter :: loci(3) = [character(8) :: 'OBSERVER', 'TARGET', 'CENTER']
      character(*), parameter :: frames(2) = [character(9) :: 'J2000', 'IAU_EARTH']
      character(*), parameter :: bodies(2) = [character(4) :: '2013', '3301']
      real(wp), parameter :: et = 2.1e5_wp
      real(wp), parameter :: pos(3) = [4000.0_wp, 3000.0_wp, 3500.0_wp], vel(3) = [0.1_wp, -0.2_wp, 0.05_wp]
      real(wp) :: st(9), s6(6), a(3), sp(6), sm(6), sp2(6), sm2(6), lt, lt2, h, worst
      integer :: i, j, k, b, m
      logical :: same
      same = .true.
      worst = 0.0_wp
      do m = 1, 4
         do i = 1, size(corrs)
            do j = 1, size(loci)
               do k = 1, size(frames)
                  do b = 1, size(bodies)
                     h = merge(200.0_wp, 50.0_wp, frames(k) == 'J2000')
                     call evaluate(m, trim(corrs(i)), trim(loci(j)), trim(frames(k)), trim(bodies(b)), et, &
                                   st, s6, lt, lt2)
                     if (.not. no_error('constant states')) then
                        same = .false.
                        cycle
                     end if
                     same = same .and. all(st(1:6) == s6) .and. lt == lt2
                     call evaluate(m, trim(corrs(i)), trim(loci(j)), trim(frames(k)), trim(bodies(b)), et + h, sp=sp)
                     call evaluate(m, trim(corrs(i)), trim(loci(j)), trim(frames(k)), trim(bodies(b)), et - h, sp=sm)
                     call evaluate(m, trim(corrs(i)), trim(loci(j)), trim(frames(k)), trim(bodies(b)), et + h/2, sp=sp2)
                     call evaluate(m, trim(corrs(i)), trim(loci(j)), trim(frames(k)), trim(bodies(b)), et - h/2, sp=sm2)
                     a = (4*(sp2(4:6) - sm2(4:6))/h - (sp(4:6) - sm(4:6))/(2*h))/3
                     if (reldiff(st(7:9), a) > 1.0e-7_wp) print '(a, i0, 8a, es10.2)', 'constant states ', m, ' ', &
                        trim(corrs(i)), ' ', trim(loci(j)), ' ', trim(frames(k)), ' ', trim(bodies(b)), reldiff(st(7:9), a)
                     worst = max(worst, reldiff(st(7:9), a))
                  end do
               end do
            end do
         end do
      end do
      call check(same, 'constant states: SPKCPO''s, SPKCVO''s, SPKCPT''s and SPKCVT''s states')
      call check(worst < 1.0e-7_wp, 'constant states: the accelerations (central differences)')
      call ctx%spkcpoa('3301', et, 'J2000', 'OBSERVER', 'LT+S', pos, 'EARTH', 'IAU_EARTH', st, lt)
      call check(short_error() == 'SPICE(NOACCELERATION)', 'constant states: stellar aberration')
   end subroutine test_constant_states

      !> One routine of [[test_constant_states]] (M: 1 SPKCPOA, 2 SPKCVOA,
      !> 3 SPKCPTA, 4 SPKCVTA) at T: the state and acceleration (ST, LT),
      !> the original's state (S6, LT6), or only the original's state (SP).
      subroutine evaluate(m, c, r, f, o, t, st, s6, lt, lt6, sp)
         real(wp), parameter :: pos(3) = [4000.0_wp, 3000.0_wp, 3500.0_wp], vel(3) = [0.1_wp, -0.2_wp, 0.05_wp]
         integer, intent(in) :: m  !! the routine
         character(*), intent(in) :: c  !! the aberration correction
         character(*), intent(in) :: r  !! the evaluation locus
         character(*), intent(in) :: f  !! the output frame
         character(*), intent(in) :: o  !! the body
         real(wp), intent(in) :: t  !! the epoch
         real(wp), intent(out), optional :: st(9)  !! the state and acceleration
         real(wp), intent(out), optional :: s6(6)  !! the original's state
         real(wp), intent(out), optional :: lt  !! the light time
         real(wp), intent(out), optional :: lt6  !! the original's
         real(wp), intent(out), optional :: sp(6)  !! the original's state, alone
         real(wp) :: x(6), l
         select case (m)
         case (1)
            if (present(st)) call ctx%spkcpoa(o, t, f, r, c, pos, 'EARTH', 'IAU_EARTH', st, lt)
            call ctx%spkcpo(o, t, f, r, c, pos, 'EARTH', 'IAU_EARTH', x, l)
         case (2)
            if (present(st)) call ctx%spkcvoa(o, t, f, r, c, [pos, vel], 1.0e5_wp, 'EARTH', 'IAU_EARTH', st, lt)
            call ctx%spkcvo(o, t, f, r, c, [pos, vel], 1.0e5_wp, 'EARTH', 'IAU_EARTH', x, l)
         case (3)
            if (present(st)) call ctx%spkcpta(pos, 'EARTH', 'IAU_EARTH', t, f, r, c, o, st, lt)
            call ctx%spkcpt(pos, 'EARTH', 'IAU_EARTH', t, f, r, c, o, x, l)
         case default
            if (present(st)) call ctx%spkcvta([pos, vel], 1.0e5_wp, 'EARTH', 'IAU_EARTH', t, f, r, c, o, st, lt)
            call ctx%spkcvt([pos, vel], 1.0e5_wp, 'EARTH', 'IAU_EARTH', t, f, r, c, o, x, l)
         end select
         if (present(s6)) s6 = x
         if (present(lt6)) lt6 = l
         if (present(sp)) sp = x
      end subroutine evaluate

   !> The 9x9 identity.
   pure function identity9() result(x)
      real(wp) :: x(9, 9)  !! the identity
      integer :: k
      x = 0.0_wp
      do k = 1, 9
         x(k, k) = 1.0_wp
      end do
   end function identity9

   !> The angle of PROG_ROT about Z relative to IAU_EARTH, and its first and
   !> second derivatives (K = 0, 1, 2) at ET: 0.3 + 2e-4 t + 5e-10 t^2.
   pure real(wp) function prog_angle(et, k)
      real(wp), intent(in) :: et  !! the epoch
      integer, intent(in) :: k  !! the derivative
      select case (k)
      case (0)
         prog_angle = 0.3_wp + 2.0e-4_wp*et + 5.0e-10_wp*et**2
      case (1)
         prog_angle = 2.0e-4_wp + 1.0e-9_wp*et
      case default
         prog_angle = 1.0e-9_wp
      end select
   end function prog_angle

   !> PROG_ROT's rotation to IAU_EARTH and its derivatives (K = 0, 1, 2).
   pure function prog_matrix(et, k) result(r)
      real(wp), intent(in) :: et  !! the epoch
      integer, intent(in) :: k  !! the derivative
      real(wp) :: r(3, 3)  !! the rotation or its derivative
      real(wp) :: c, s, w, dw
      c = cos(prog_angle(et, 0))
      s = sin(prog_angle(et, 0))
      w = prog_angle(et, 1)
      dw = prog_angle(et, 2)
      select case (k)
      case (0)
         r = reshape([c, s, 0.0_wp, -s, c, 0.0_wp, 0.0_wp, 0.0_wp, 1.0_wp], [3, 3])
      case (1)
         r = w*reshape([-s, c, 0.0_wp, -c, -s, 0.0_wp, 0.0_wp, 0.0_wp, 0.0_wp], [3, 3])
      case default
         r = dw*reshape([-s, c, 0.0_wp, -c, -s, 0.0_wp, 0.0_wp, 0.0_wp, 0.0_wp], [3, 3]) &
             + w**2*reshape([-c, -s, 0.0_wp, s, -c, 0.0_wp, 0.0_wp, 0.0_wp, 0.0_wp], [3, 3])
      end select
   end function prog_matrix

   !> PROG_ROT's 6x6 transformation to IAU_EARTH.
   subroutine prog_rot(ctx, frame, et, xform, relative, found)
      class(pepper_context), intent(inout) :: ctx  !! the context of the query
      integer(ip), intent(in) :: frame  !! the frame
      real(wp), intent(in) :: et  !! the epoch
      real(wp), intent(out) :: xform(6, 6)  !! the transformation to IAU_EARTH
      integer(ip), intent(out) :: relative  !! the frame transformed to
      logical, intent(out) :: found  !! a transformation is available
      xform = 0.0_wp
      xform(1:3, 1:3) = prog_matrix(et, 0)
      xform(4:6, 4:6) = xform(1:3, 1:3)
      xform(4:6, 1:3) = prog_matrix(et, 1)
      relative = 10013
      found = .not. ctx%failed() .and. frame /= 0
   end subroutine prog_rot

   !> PROG_ROT's 9x9 transformation to IAU_EARTH.
   subroutine prog_rot9(ctx, frame, et, xform, relative, found)
      class(pepper_context), intent(inout) :: ctx  !! the context of the query
      integer(ip), intent(in) :: frame  !! the frame
      real(wp), intent(in) :: et  !! the epoch
      real(wp), intent(out) :: xform(9, 9)  !! the transformation to IAU_EARTH
      integer(ip), intent(out) :: relative  !! the frame transformed to
      logical, intent(out) :: found  !! a transformation is available
      xform = 0.0_wp
      xform(1:3, 1:3) = prog_matrix(et, 0)
      xform(4:6, 4:6) = xform(1:3, 1:3)
      xform(7:9, 7:9) = xform(1:3, 1:3)
      xform(4:6, 1:3) = prog_matrix(et, 1)
      xform(7:9, 4:6) = 2*xform(4:6, 1:3)
      xform(7:9, 1:3) = prog_matrix(et, 2)
      relative = 10013
      found = .not. ctx%failed() .and. frame /= 0
   end subroutine prog_rot9

   !> A frame spinning about Z relative to J2000.
   subroutine spin(ctx, frame, et, xform, relative, found)
      class(pepper_context), intent(inout) :: ctx  !! the context of the query
      integer(ip), intent(in) :: frame  !! the frame
      real(wp), intent(in) :: et  !! the epoch
      real(wp), intent(out) :: xform(6, 6)  !! the transformation to J2000
      integer(ip), intent(out) :: relative  !! the frame transformed to
      logical, intent(out) :: found  !! a transformation is available
      real(wp) :: c, s
      c = cos(1.0e-4_wp*et)
      s = sin(1.0e-4_wp*et)
      xform = 0.0_wp
      xform(1:3, 1:3) = reshape([c, s, 0.0_wp, -s, c, 0.0_wp, 0.0_wp, 0.0_wp, 1.0_wp], [3, 3])
      xform(4:6, 4:6) = xform(1:3, 1:3)
      xform(4:6, 1:3) = 1.0e-4_wp*reshape([-s, c, 0.0_wp, -c, -s, 0.0_wp, 0.0_wp, 0.0_wp, 0.0_wp], [3, 3])
      relative = 1
      found = .not. ctx%failed() .and. frame /= 0
   end subroutine spin

end program test_accelerations
