PROGRAM day_3

   USE data_loader, ONLY : &
      & load_map

   IMPLICIT NONE

   INTEGER :: &
      & i_nrows, &
      & i_ncols, &
      & j_rows, &
      & j_cols, &
      & j_size, &
      & j_drow, &
      & j_dcol, &
      & j_rot, &
      & i_nsquares

   REAL :: &
      & r_t1, &
      & r_t2

   LOGICAL, DIMENSION(:,:), ALLOCATABLE :: &
      l_map

   CHARACTER(LEN=32) :: &
      & c_filename = 'tree_map.txt'

   CALL load_map( &
      & c_filename, &
      & l_map, &
      & i_nrows, &
      & i_ncols )


   ! Without rotation

   CALL CPU_TIME(r_t1)

   i_nsquares = 0

   DO j_cols = 1, i_ncols

      DO j_rows = 1, i_nrows

         IF ( .NOT. l_map(j_rows, j_cols) ) CYCLE

         DO j_size = 1, MIN( i_ncols - j_cols, i_nrows -j_rows )

            DO j_rot = 0, MIN( j_size, j_cols) - 1

               IF ( l_map(j_rows          , j_cols          ) .AND. & ! Top left
                  & l_map(j_rows          , j_cols + j_size ) .AND. & ! Top right
                  & l_map(j_rows + j_size , j_cols + j_size ) .AND. & ! Bottom left
                  & l_map(j_rows + j_size , j_cols          ) ) THEN  ! Bottom right

                  i_nsquares = i_nsquares + 1

               END IF

            END DO

         END DO

      END DO

   END DO

   CALL CPU_TIME(r_t2)

   PRINT *, "Number of squares with rotation: ", i_nsquares
   PRINT *, "Time: ", r_t2 - r_t1

   ! Without rotation


   CALL CPU_TIME(r_t1)

   i_nsquares = 0

   DO j_cols = 1, i_ncols

      DO j_rows = 1, i_nrows

         IF ( .NOT. l_map(j_rows, j_cols) ) CYCLE

         DO j_drow = 0, MIN(j_cols - 1, i_nrows - j_rows)

            DO j_dcol = 1, MIN(i_nrows - j_rows - j_drow, i_ncols - j_cols)

               IF ( l_map(j_rows                   , j_cols                   ) .AND. & ! P1
                  & l_map(j_rows + j_drow          , j_cols          + j_dcol ) .AND. & ! P2
                  & l_map(j_rows + j_drow + j_dcol , j_cols - j_drow + j_dcol ) .AND. & ! P3
                  & l_map(j_rows          + j_dcol , j_cols - j_drow          ) ) THEN  ! P4

                  i_nsquares = i_nsquares + 1

               END IF

            END DO

         END DO

      END DO

   END DO

   CALL CPU_TIME(r_t2)

END PROGRAM day_3