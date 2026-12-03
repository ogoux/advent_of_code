PROGRAM day_2

   USE data_loader, ONLY : &
      & load_string

   IMPLICIT NONE

   INTEGER :: &
      & i_programm_size, &
      & j_waypoint, &
      & i_step_length, &
      & i_journey_length, &
      & i_max_journey_length, &
      & i_last_waypoint

   INTEGER, DIMENSION(6) :: &
      & i_waypoint_count

   INTEGER :: &
      & i_programm_ints

   CHARACTER, DIMENSION(:), ALLOCATABLE :: &
      & c_programm

   INTEGER, DIMENSION(:), ALLOCATABLE :: &
      & c_programm_ints

   CHARACTER(LEN=32) :: &
      & c_filename = 'programm.txt'

   CALL load_string( &
      & TRIM( c_filename ), &
      & c_programm, &
      & i_programm_size )

   !  Convert to ints

   ALLOCATE( c_programm_ints(i_programm_size) )

   i_waypoint_count(:) = 0

   DO j_waypoint =1, i_programm_size

      SELECT CASE (c_programm(j_waypoint))

      CASE('r')
         c_programm_ints(j_waypoint) = 1

      CASE('o')
         c_programm_ints(j_waypoint) = 2

      CASE('y')
         c_programm_ints(j_waypoint) = 3

      CASE('g')
         c_programm_ints(j_waypoint) = 4

      CASE('b')
         c_programm_ints(j_waypoint) = 5

      CASE('v')
         c_programm_ints(j_waypoint) = 6

      CASE DEFAULT
         PRINT *, "WTF"

      END SELECT

      i_waypoint_count(c_programm_ints(j_waypoint)) = i_waypoint_count(c_programm_ints(j_waypoint)) + 1

   END DO

   ! Length of base programm

   i_last_waypoint = 1
   i_journey_length = 0

   DO j_waypoint =1, i_programm_size

      i_step_length = c_programm_ints(j_waypoint) - i_last_waypoint

      IF ( i_step_length <= 0 ) i_step_length = 6 + i_step_length

      i_journey_length = i_journey_length + i_step_length

      ! PRINT *, c_programm_ints(j_waypoint), i_last_waypoint, i_step_length

      i_last_waypoint = c_programm_ints(j_waypoint)

   END DO

   PRINT *, "Current journey length", i_journey_length

   ! Length of longest programm

   PRINT *, i_waypoint_count

   i_max_journey_length = 0
   IF ( i_waypoint_count(1) > 0 ) i_max_journey_length = 6 * i_waypoint_count(1) ! r -> r

   DO j_waypoint = 6, 2, -1

      PRINT *,  j_waypoint, i_waypoint_count(j_waypoint), i_max_journey_length

      IF ( i_waypoint_count(j_waypoint) == 0 ) i_max_journey_length = &
         &                                     i_max_journey_length - 1

      IF ( i_waypoint_count(j_waypoint) > 0 )  i_max_journey_length = &
         &                                     i_max_journey_length + 5

      IF ( i_waypoint_count(j_waypoint) > 1 )  i_max_journey_length = &
         &                                     i_max_journey_length + 6 * ( i_waypoint_count(j_waypoint) -1 )

   END DO

   PRINT *, "Max journey length", i_max_journey_length

   DEALLOCATE( c_programm_ints )
   DEALLOCATE( c_programm      )

END PROGRAM day_2