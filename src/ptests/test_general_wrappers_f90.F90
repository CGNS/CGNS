!-------------------------------------------------------------------------
!This software is provided 'as-is', without any express or implied warranty.
!In no event will the authors be held liable for any damages arising from
!the use of this software.
!
!Permission is granted to anyone to use this software for any purpose,
!including commercial applications, and to alter it and redistribute it
!freely, subject to the following restrictions:
!
!1. The origin of this software must not be misrepresented; you must not
!   claim that you wrote the original software. If you use this software
!   in a product, an acknowledgment in the product documentation would be
!   appreciated but is not required.
!
!2. Altered source versions must be plainly marked as such, and must not
!   be misrepresented as being the original software.
!
!3. This notice may not be removed or altered from any source distribution.
!-------------------------------------------------------------------------
!
! Tests Fortran wrappers cgp_*_general_write_data and cgp_*_general_read_data,
! and cgp_sol_characteristic_length_write_data_f (CPEX-0045), including a rank
! that contributes no data.
!

PROGRAM test_general_wrappers
  USE mpi
  USE ISO_C_BINDING
  USE CGNS
  USE testing_utils
  IMPLICIT NONE

#include "cgnstypes_f03.h"

  INTEGER :: ierr, commsize, commrank
  INTEGER :: fn, B, Z, S, F, C, A
  INTEGER(cgsize_t) :: sizes(3)
  INTEGER(cgsize_t) :: start_pos, end_pos
  INTEGER(cgsize_t) :: npp, total_size

  ! Memory arrays with different layouts
  REAL(C_DOUBLE), ALLOCATABLE, TARGET :: coords_data(:)
  REAL(C_DOUBLE), ALLOCATABLE, TARGET :: field_data(:)
  REAL(C_DOUBLE), ALLOCATABLE, TARGET :: array_data(:)
  REAL(C_DOUBLE), ALLOCATABLE, TARGET :: read_data(:)

  ! General API parameters
  INTEGER(cgsize_t), TARGET :: f_rmin(1), f_rmax(1)  ! File space ranges
  INTEGER(cgsize_t), TARGET :: m_rmin(1), m_rmax(1)  ! Memory space ranges
  INTEGER(cgsize_t), TARGET :: m_dimvals(1)          ! Memory dimensions
  INTEGER(cgsize_t) :: m_numdim
  INTEGER(cgenum_t) :: m_type

  TYPE(C_PTR) :: data_ptr
  INTEGER :: i, test_passed
  CHARACTER(LEN=32) :: filename

  CALL MPI_Init(ierr)
  CALL MPI_Comm_size(MPI_COMM_WORLD, commsize, ierr)
  CALL MPI_Comm_rank(MPI_COMM_WORLD, commrank, ierr)

  ! Test configuration
  total_size = 100
  npp = total_size / commsize
  start_pos = commrank * npp + 1
  end_pos = start_pos + npp - 1

  ! Allocate memory arrays
  ALLOCATE(coords_data(npp))
  ALLOCATE(field_data(npp))
  ALLOCATE(array_data(npp))
  ALLOCATE(read_data(npp))

  ! Initialize data with unique values per rank
  DO i = 1, INT(npp)
     coords_data(i) = REAL(start_pos + i - 1, C_DOUBLE)
     field_data(i) = REAL(start_pos + i - 1, C_DOUBLE) * 10.0_C_DOUBLE
     array_data(i) = REAL(start_pos + i - 1, C_DOUBLE) * 100.0_C_DOUBLE
  END DO

  ! Setup CGNS file
  filename = 'test_general_wrappers.cgns'
  CALL cgp_open_f(filename, CG_MODE_WRITE, fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  ! Create base and zone
  CALL cg_base_write_f(fn, 'Base', 3, 3, B, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  sizes(1) = total_size  ! Vertex size
  sizes(2) = total_size - 1  ! Cell size
  sizes(3) = 0  ! Boundary vertex size

  CALL cg_zone_write_f(fn, B, 'Zone', sizes, CGNS_ENUMV(Unstructured), Z, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  !---------------------------------------------------------------------------
  ! Test 1: cgp_coord_general_write_data_f with scalar parameters
  !---------------------------------------------------------------------------
  IF (commrank .EQ. 0) PRINT *, 'Testing cgp_coord_general_write_data_f (scalar)...'

  CALL cgp_coord_write_f(fn, B, Z, CGNS_ENUMV(RealDouble), 'CoordinateX', C, ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_coord_write_f'
     CALL cgp_error_exit_f()
  END IF

  ! Setup general parameters
  f_rmin(1) = start_pos
  f_rmax(1) = end_pos
  m_rmin(1) = 1
  m_rmax(1) = npp
  m_dimvals(1) = npp
  m_numdim = 1
  m_type = CGNS_ENUMV(RealDouble)

  data_ptr = C_LOC(coords_data(1))

  CALL cgp_coord_general_write_data_f(fn, B, Z, C, &
       C_LOC(f_rmin(1)), C_LOC(f_rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       data_ptr, ierr)

  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_coord_general_write_data_f'
     CALL cgp_error_exit_f()
  END IF

  !---------------------------------------------------------------------------
  ! Test 2: cgp_field_general_write_data_f
  !---------------------------------------------------------------------------
  IF (commrank .EQ. 0) PRINT *, 'Testing cgp_field_general_write_data_f...'

  CALL cg_sol_write_f(fn, B, Z, 'Solution', CGNS_ENUMV(Vertex), S, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cgp_field_write_f(fn, B, Z, S, CGNS_ENUMV(RealDouble), 'Density', F, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  data_ptr = C_LOC(field_data(1))

  CALL cgp_field_general_write_data_f(fn, B, Z, S, F, &
       C_LOC(f_rmin(1)), C_LOC(f_rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       data_ptr, ierr)

  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_field_general_write_data_f'
     CALL cgp_error_exit_f()
  END IF

  !---------------------------------------------------------------------------
  ! Test 3: cgp_array_general_write_data_f
  !---------------------------------------------------------------------------
  IF (commrank .EQ. 0) PRINT *, 'Testing cgp_array_general_write_data_f...'

  CALL cg_goto_f(fn, B, ierr, 'Zone_t', Z, 'end')
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  ! Create a user-defined node to hold the array
  CALL cg_user_data_write_f('UserData', ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cg_goto_f(fn, B, ierr, 'Zone_t', Z, 'UserDefinedData_t', 1, 'end')
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cgp_array_write_f('TestArray', CGNS_ENUMV(RealDouble), 1, sizes(1:1), A, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  data_ptr = C_LOC(array_data(1))

  CALL cgp_array_general_write_data_f(A, &
       C_LOC(f_rmin(1)), C_LOC(f_rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       data_ptr, ierr)

  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_array_general_write_data_f'
     CALL cgp_error_exit_f()
  END IF

  CALL cgp_close_f(fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  ! Barrier before reading
  CALL MPI_Barrier(MPI_COMM_WORLD, ierr)

  !---------------------------------------------------------------------------
  ! Test 4: cgp_coord_general_read_data_f
  !---------------------------------------------------------------------------
  IF (commrank .EQ. 0) PRINT *, 'Testing cgp_coord_general_read_data_f...'

  CALL cgp_open_f(filename, CG_MODE_READ, fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  read_data = 0.0_C_DOUBLE
  data_ptr = C_LOC(read_data(1))

  CALL cgp_coord_general_read_data_f(fn, 1, 1, 1, &
       C_LOC(f_rmin(1)), C_LOC(f_rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       data_ptr, ierr)

  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_coord_general_read_data_f'
     CALL cgp_error_exit_f()
  END IF

  ! Verify data
  test_passed = 1
  DO i = 1, INT(npp)
     IF (.NOT. check_eq(read_data(i), coords_data(i))) THEN
        PRINT *, 'FAILED: Coord read verification at index', i, &
                 'expected', coords_data(i), 'got', read_data(i)
        test_passed = 0
        EXIT
     END IF
  END DO

  !---------------------------------------------------------------------------
  ! Test 5: cgp_field_general_read_data_f
  !---------------------------------------------------------------------------
  IF (commrank .EQ. 0) PRINT *, 'Testing cgp_field_general_read_data_f...'

  read_data = 0.0_C_DOUBLE
  data_ptr = C_LOC(read_data(1))

  CALL cgp_field_general_read_data_f(fn, 1, 1, 1, 1, &
       C_LOC(f_rmin(1)), C_LOC(f_rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       data_ptr, ierr)

  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_field_general_read_data_f'
     CALL cgp_error_exit_f()
  END IF

  ! Verify data
  DO i = 1, INT(npp)
     IF (.NOT. check_eq(read_data(i), field_data(i))) THEN
        PRINT *, 'FAILED: Field read verification at index', i, &
                 'expected', field_data(i), 'got', read_data(i)
        test_passed = 0
        EXIT
     END IF
  END DO

  !---------------------------------------------------------------------------
  ! Test 6: cgp_array_general_read_data_f
  !---------------------------------------------------------------------------
  IF (commrank .EQ. 0) PRINT *, 'Testing cgp_array_general_read_data_f...'

  CALL cg_goto_f(fn, 1, ierr, 'Zone_t', 1, 'UserDefinedData_t', 1, 'end')
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  read_data = 0.0_C_DOUBLE
  data_ptr = C_LOC(read_data(1))

  CALL cgp_array_general_read_data_f(1, &
       C_LOC(f_rmin(1)), C_LOC(f_rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       data_ptr, ierr)

  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_array_general_read_data_f'
     CALL cgp_error_exit_f()
  END IF

  ! Verify data
  DO i = 1, INT(npp)
     IF (.NOT. check_eq(read_data(i), array_data(i))) THEN
        PRINT *, 'FAILED: Array read verification at index', i, &
                 'expected', array_data(i), 'got', read_data(i)
        test_passed = 0
        EXIT
     END IF
  END DO

  CALL cgp_close_f(fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  !---------------------------------------------------------------------------
  ! Test 7: 3D rank array test with cgp_coord_general_write_data_f
  !---------------------------------------------------------------------------
  IF (commrank .EQ. 0) PRINT *, 'Testing 3D rank arrays with general wrappers...'

  CALL test_3d_arrays(commrank, commsize, test_passed)

  !---------------------------------------------------------------------------
  ! Test 8: cgp_sol_characteristic_length_write_data_f
  !---------------------------------------------------------------------------
  IF (commrank .EQ. 0) PRINT *, 'Testing cgp_sol_characteristic_length_write_data_f...'

  CALL test_charlen_write_data(commrank, commsize, test_passed)

  ! Report results
  IF (test_passed .EQ. 1) THEN
     IF (commrank .EQ. 0) THEN
        PRINT *
        PRINT *, 'SUCCESS: All Fortran general wrapper tests passed!'
     END IF
  ELSE
     PRINT *, 'FAILED: One or more tests failed on rank', commrank
     CALL MPI_Abort(MPI_COMM_WORLD, 1, ierr)
  END IF

  ! Cleanup
  DEALLOCATE(coords_data)
  DEALLOCATE(field_data)
  DEALLOCATE(array_data)
  DEALLOCATE(read_data)

  CALL MPI_Finalize(ierr)

END PROGRAM test_general_wrappers

!---------------------------------------------------------------------------
! Test subroutine for 3D rank arrays
!---------------------------------------------------------------------------
SUBROUTINE test_3d_arrays(commrank, commsize, test_passed)
  USE mpi
  USE ISO_C_BINDING
  USE CGNS
  USE testing_utils
  IMPLICIT NONE

#include "cgnstypes_f03.h"

  INTEGER, INTENT(IN) :: commrank, commsize
  INTEGER, INTENT(INOUT) :: test_passed

  ! 3D array dimensions
  INTEGER, PARAMETER :: NI = 6, NJ = 5, NK = 4
  REAL(C_DOUBLE), TARGET :: xcoord(NI, NJ, NK), ycoord(NI, NJ, NK), zcoord(NI, NJ, NK)
  REAL(C_DOUBLE), TARGET :: xread(NI, NJ, NK), yread(NI, NJ, NK), zread(NI, NJ, NK)
  REAL(C_DOUBLE), TARGET :: density(NI, NJ, NK), dread(NI, NJ, NK)

  INTEGER :: fn, B, Z, C, S, F
  INTEGER :: ierr, i, j, k
  INTEGER(cgsize_t) :: zone_size(9)
  INTEGER(cgsize_t), TARGET :: rmin(3), rmax(3), m_rmin(3), m_rmax(3), m_dimvals(3)
  INTEGER(cgsize_t) :: m_numdim
  INTEGER(cgenum_t) :: m_type
  CHARACTER(LEN=32) :: filename

  ! Initialize 3D coordinate data
  DO k = 1, NK
     DO j = 1, NJ
        DO i = 1, NI
           xcoord(i, j, k) = REAL(i - 1, C_DOUBLE)
           ycoord(i, j, k) = REAL(j - 1, C_DOUBLE)
           zcoord(i, j, k) = REAL(k - 1, C_DOUBLE)
           density(i, j, k) = REAL(i - 1 + (j - 1) * 10 + (k - 1) * 100, C_DOUBLE)
           xread(i, j, k) = 0.0_C_DOUBLE
           yread(i, j, k) = 0.0_C_DOUBLE
           zread(i, j, k) = 0.0_C_DOUBLE
           dread(i, j, k) = 0.0_C_DOUBLE
        END DO
     END DO
  END DO

  ! Zone size: [NI, NJ, NK, NI-1, NJ-1, NK-1, 0, 0, 0]
  zone_size(1) = NI
  zone_size(2) = NJ
  zone_size(3) = NK
  zone_size(4) = NI - 1
  zone_size(5) = NJ - 1
  zone_size(6) = NK - 1
  zone_size(7) = 0
  zone_size(8) = 0
  zone_size(9) = 0

  ! Memory dimensions (full 3D array)
  m_dimvals(1) = NI
  m_dimvals(2) = NJ
  m_dimvals(3) = NK
  m_numdim = 3
  m_type = CGNS_ENUMV(RealDouble)

  ! File space ranges (write full domain from all ranks)
  rmin(1) = 1
  rmin(2) = 1
  rmin(3) = 1
  rmax(1) = NI
  rmax(2) = NJ
  rmax(3) = NK

  ! Memory space ranges (use full 3D array)
  m_rmin(1) = 1
  m_rmin(2) = 1
  m_rmin(3) = 1
  m_rmax(1) = NI
  m_rmax(2) = NJ
  m_rmax(3) = NK

  ! Create CGNS file
  filename = 'test_3d_arrays.cgns'
  IF (commrank .EQ. 0) THEN
     CALL system('rm -f ' // TRIM(filename))
  END IF
  CALL MPI_Barrier(MPI_COMM_WORLD, ierr)

  CALL cgp_open_f(filename, CG_MODE_WRITE, fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  ! Create base and zone
  CALL cg_base_write_f(fn, 'Base', 3, 3, B, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cg_zone_write_f(fn, B, 'Zone', zone_size, CGNS_ENUMV(Structured), Z, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  ! Write coordinates using 3D rank arrays
  CALL cgp_coord_write_f(fn, B, Z, CGNS_ENUMV(RealDouble), 'CoordinateX', C, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cgp_coord_general_write_data_f(fn, B, Z, C, &
       C_LOC(rmin(1)), C_LOC(rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       C_LOC(xcoord(1,1,1)), ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_coord_general_write_data_f for 3D X coordinate'
     test_passed = 0
     RETURN
  END IF

  CALL cgp_coord_write_f(fn, B, Z, CGNS_ENUMV(RealDouble), 'CoordinateY', C, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cgp_coord_general_write_data_f(fn, B, Z, C, &
       C_LOC(rmin(1)), C_LOC(rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       C_LOC(ycoord(1,1,1)), ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_coord_general_write_data_f for 3D Y coordinate'
     test_passed = 0
     RETURN
  END IF

  CALL cgp_coord_write_f(fn, B, Z, CGNS_ENUMV(RealDouble), 'CoordinateZ', C, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cgp_coord_general_write_data_f(fn, B, Z, C, &
       C_LOC(rmin(1)), C_LOC(rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       C_LOC(zcoord(1,1,1)), ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_coord_general_write_data_f for 3D Z coordinate'
     test_passed = 0
     RETURN
  END IF

  ! Write field using 3D rank array
  CALL cg_sol_write_f(fn, B, Z, 'Solution', CGNS_ENUMV(Vertex), S, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cgp_field_write_f(fn, B, Z, S, CGNS_ENUMV(RealDouble), 'Density', F, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cgp_field_general_write_data_f(fn, B, Z, S, F, &
       C_LOC(rmin(1)), C_LOC(rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       C_LOC(density(1,1,1)), ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_field_general_write_data_f for 3D density field'
     test_passed = 0
     RETURN
  END IF

  CALL cgp_close_f(fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL MPI_Barrier(MPI_COMM_WORLD, ierr)

  ! Read back and verify
  CALL cgp_open_f(filename, CG_MODE_READ, fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cgp_coord_general_read_data_f(fn, 1, 1, 1, &
       C_LOC(rmin(1)), C_LOC(rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       C_LOC(xread(1,1,1)), ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_coord_general_read_data_f for 3D X coordinate'
     test_passed = 0
     RETURN
  END IF

  CALL cgp_coord_general_read_data_f(fn, 1, 1, 2, &
       C_LOC(rmin(1)), C_LOC(rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       C_LOC(yread(1,1,1)), ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_coord_general_read_data_f for 3D Y coordinate'
     test_passed = 0
     RETURN
  END IF

  CALL cgp_coord_general_read_data_f(fn, 1, 1, 3, &
       C_LOC(rmin(1)), C_LOC(rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       C_LOC(zread(1,1,1)), ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_coord_general_read_data_f for 3D Z coordinate'
     test_passed = 0
     RETURN
  END IF

  CALL cgp_field_general_read_data_f(fn, 1, 1, 1, 1, &
       C_LOC(rmin(1)), C_LOC(rmax(1)), &
       m_type, m_numdim, C_LOC(m_dimvals(1)), C_LOC(m_rmin(1)), C_LOC(m_rmax(1)), &
       C_LOC(dread(1,1,1)), ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_field_general_read_data_f for 3D density field'
     test_passed = 0
     RETURN
  END IF

  ! Verify data
  DO k = 1, NK
     DO j = 1, NJ
        DO i = 1, NI
           IF (.NOT. check_eq(xread(i, j, k), xcoord(i, j, k))) THEN
              PRINT *, 'FAILED: 3D X mismatch at [', i, ',', j, ',', k, ']'
              test_passed = 0
              RETURN
           END IF
           IF (.NOT. check_eq(yread(i, j, k), ycoord(i, j, k))) THEN
              PRINT *, 'FAILED: 3D Y mismatch at [', i, ',', j, ',', k, ']'
              test_passed = 0
              RETURN
           END IF
           IF (.NOT. check_eq(zread(i, j, k), zcoord(i, j, k))) THEN
              PRINT *, 'FAILED: 3D Z mismatch at [', i, ',', j, ',', k, ']'
              test_passed = 0
              RETURN
           END IF
           IF (.NOT. check_eq(dread(i, j, k), density(i, j, k))) THEN
              PRINT *, 'FAILED: 3D Density mismatch at [', i, ',', j, ',', k, ']'
              test_passed = 0
              RETURN
           END IF
        END DO
     END DO
  END DO

  CALL cgp_close_f(fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  IF (commrank .EQ. 0) PRINT *, '  3D rank array test passed!'

END SUBROUTINE test_3d_arrays

!---------------------------------------------------------------------------
! cgp_sol_characteristic_length_write_data_f: every rank but the last writes
! its own contiguous element range; the last rank owns nothing and omits h_e,
! which the binding passes to C as NULL.  The call is collective, so the empty
! rank must still make it.  Every rank then reads the whole array back with
! cg_sol_characteristic_length_read_f and checks all of it, including the
! ranges other ranks wrote.
!---------------------------------------------------------------------------
SUBROUTINE test_charlen_write_data(commrank, commsize, test_passed)
  USE mpi
  USE ISO_C_BINDING
  USE CGNS
  USE testing_utils
  IMPLICIT NONE

#include "cgnstypes_f03.h"

  INTEGER, INTENT(IN) :: commrank, commsize
  INTEGER, INTENT(INOUT) :: test_passed

  INTEGER, PARAMETER :: EPR = 5      ! elements per writing rank
  INTEGER, PARAMETER :: NSC = 3      ! per-axis factors (PhysDim)
  INTEGER, PARAMETER :: NVERT = 8

  INTEGER :: fn, B, Z, C, S, sec, fam, si, ierr, i, k, axis, nwriters
  INTEGER :: nscale, local_bad, total_bad
  INTEGER(cgsize_t) :: sz(3), total_elems, rmin, rmax, numElements, g
  INTEGER(cgsize_t), ALLOCATABLE :: conn(:)
  REAL(C_DOUBLE) :: coord(NVERT), h(NSC*EPR)
  REAL(C_DOUBLE), ALLOCATABLE :: back(:)
  LOGICAL :: writer
  CHARACTER(LEN=32) :: filename

  ! With one process there is no empty rank to exercise; it writes everything.
  nwriters = MAX(commsize - 1, 1)
  writer = commrank .LT. nwriters
  total_elems = INT(nwriters, cgsize_t) * EPR
  rmin = INT(commrank, cgsize_t) * EPR + 1
  rmax = rmin + EPR - 1

  DO i = 1, NVERT
     coord(i) = REAL(i - 1, C_DOUBLE)
  END DO
  ALLOCATE(conn(8 * total_elems))
  DO g = 1, 8 * total_elems
     conn(g) = MOD(g - 1, INT(NVERT, cgsize_t)) + 1
  END DO
  DO k = 1, EPR
     DO axis = 1, NSC
        h(NSC*(k-1) + axis) = charlen_value(rmin + k - 1, axis)
     END DO
  END DO

  filename = 'test_charlen_write_data_f90.cgns'
  CALL cgp_open_f(filename, CG_MODE_WRITE, fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  ! Node creation is collective with identical arguments on every rank.
  CALL cg_base_write_f(fn, 'Base', 3, 3, B, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  sz(1) = NVERT
  sz(2) = total_elems
  sz(3) = 0
  CALL cg_zone_write_f(fn, B, 'Zone', sz, CGNS_ENUMV(Unstructured), Z, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  CALL cg_coord_write_f(fn, B, Z, CGNS_ENUMV(RealDouble), 'CoordinateX', coord, C, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  CALL cg_coord_write_f(fn, B, Z, CGNS_ENUMV(RealDouble), 'CoordinateY', coord, C, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  CALL cg_coord_write_f(fn, B, Z, CGNS_ENUMV(RealDouble), 'CoordinateZ', coord, C, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  CALL cg_section_write_f(fn, B, Z, 'Hexas', CGNS_ENUMV(HEXA_8), 1_cgsize_t, &
       total_elems, 0, conn, sec, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  ! CartesianMonomialsPascal is what makes CharacteristicLength meaningful.
  CALL cg_family_write_f(fn, B, 'CartFam', fam, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  CALL cg_goto_f(fn, B, ierr, 'Zone_t', Z, 'end')
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  CALL cg_famname_write_f('CartFam', ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  CALL cg_solution_interpolation_write_f(fn, B, fam, 'Hex_P0', CGNS_ENUMV(HEXA_8), &
       0, 0, CGNS_ENUMV(CartesianMonomialsPascal), si, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cg_sol_write_f(fn, B, Z, 'FS', CGNS_ENUMV(InterpolationPoints), S, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  CALL cg_sol_interpolation_degree_write_f(fn, B, Z, S, 0, 0, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL cg_sol_characteristic_length_create_f(fn, B, Z, S, NSC, total_elems, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  ! The call under test.  The empty rank omits h_e, so ier goes by keyword.
  IF (writer) THEN
     CALL cgp_sol_characteristic_length_write_data_f(fn, B, Z, S, NSC, &
          rmin, rmax, h, ierr)
  ELSE
     CALL cgp_sol_characteristic_length_write_data_f(fn, B, Z, S, NSC, &
          0_cgsize_t, 0_cgsize_t, ier=ierr)
  END IF
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cgp_sol_characteristic_length_write_data_f on rank', commrank
     CALL cgp_error_exit_f()
  END IF

  CALL cgp_close_f(fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()
  CALL MPI_Barrier(MPI_COMM_WORLD, ierr)

  CALL cgp_open_f(filename, CG_MODE_READ, fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  local_bad = 0
  ALLOCATE(back(NSC * total_elems))
  back = -1.0_C_DOUBLE
  nscale = -1
  numElements = -1
  CALL cg_sol_characteristic_length_read_f(fn, 1, 1, 1, nscale, numElements, back, ierr)
  IF (ierr .NE. CG_OK) THEN
     PRINT *, 'FAILED: cg_sol_characteristic_length_read_f on rank', commrank
     CALL cgp_error_exit_f()
  END IF
  IF (nscale .NE. NSC .OR. numElements .NE. total_elems) THEN
     PRINT *, 'FAILED: charlen shape nscale=', nscale, ' numElements=', numElements
     local_bad = local_bad + 1
  ELSE
     ! nscale is the fast axis: element g, axis a is at (g-1)*NSC + a.
     DO g = 1, total_elems
        DO axis = 1, NSC
           IF (.NOT. check_eq(back((g-1)*NSC + axis), charlen_value(g, axis))) THEN
              IF (local_bad .LT. 10) PRINT *, 'FAILED: charlen elem', g, 'axis', axis, &
                   'expected', charlen_value(g, axis), 'got', back((g-1)*NSC + axis)
              local_bad = local_bad + 1
           END IF
        END DO
     END DO
  END IF
  DEALLOCATE(back, conn)

  CALL cgp_close_f(fn, ierr)
  IF (ierr .NE. CG_OK) CALL cgp_error_exit_f()

  CALL MPI_Allreduce(local_bad, total_bad, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD, ierr)
  IF (total_bad .NE. 0) THEN
     test_passed = 0
  ELSE IF (commrank .EQ. 0) THEN
     PRINT *, '  CharacteristicLength parallel write (one empty rank) passed!'
  END IF

CONTAINS

  ! Pure function of the global element index and axis, so any rank can
  ! evaluate it for a range it did not write.
  REAL(C_DOUBLE) FUNCTION charlen_value(gelem, ax)
    INTEGER(cgsize_t), INTENT(IN) :: gelem
    INTEGER, INTENT(IN) :: ax
    charlen_value = 1.0_C_DOUBLE + REAL(gelem, C_DOUBLE) * 0.25_C_DOUBLE &
         + REAL(ax - 1, C_DOUBLE) * 0.0625_C_DOUBLE
  END FUNCTION charlen_value

END SUBROUTINE test_charlen_write_data
