MODULE data_loader

   IMPLICIT NONE

   PRIVATE

   PUBLIC :: load_data

CONTAINS

   SUBROUTINE load_data( &
      & c_filename, &
      & i_data, &
      & i_size )

      !! * Arguments

      CHARACTER(*), INTENT(IN) :: &
         & c_filename

      INTEGER, DIMENSION(:), ALLOCATABLE, INTENT(OUT) :: &
         & i_data

      !! * Local declarations

      INTEGER :: &
         & i_size, &
         & i_status, &
         & i_unit

      ! Count number of lines

      OPEN( &
         & newunit = i_unit, &
         & file    = c_filename, &
         & status = 'old', &
         & action  ='read' )

      i_size   = 0
      i_status = 0

      DO WHILE (i_status == 0)

         READ(&
             & i_unit, &
             & *, &
             & iostat = i_status)

         IF (i_status /= 0) EXIT

         i_size = i_size + 1

      END DO

      ! Read the data

      REWIND( i_unit )

      ALLOCATE( i_data(i_size) )

      READ( &
         & i_unit, &
         & * ) &
         & i_data

      CLOSE( i_unit )

      PRINT *, i_size, ' lines read in ', c_filename

   END SUBROUTINE load_data

END MODULE data_loader