MODULE data_loader

   IMPLICIT NONE

   PRIVATE

   PUBLIC :: &
      & load_int, &
      & load_string

CONTAINS

   SUBROUTINE load_int( &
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

   END SUBROUTINE load_int

   SUBROUTINE load_string( &
      & c_filename, &
      & c_data, &
      & i_size )

      !! * Arguments

      CHARACTER(*), INTENT(IN) :: &
         & c_filename

      CHARACTER, DIMENSION(:), ALLOCATABLE, INTENT(OUT) :: &
         & c_data

      INTEGER, INTENT(OUT) :: &
         & i_size

      !! * Local declarations

      INTEGER :: &
         & i_status, &
         & i_unit, &
         & j_char

      CHARACTER(LEN=1000) :: &
         & c_buffer

      ! Count number of characters

      OPEN( &
         & newunit = i_unit, &
         & file    = c_filename, &
         & status = 'old', &
         & action  ='read' )

      i_size   = 0

      READ( i_unit,'(A)') c_buffer

      i_size = LEN_TRIM(c_buffer)

      ALLOCATE( c_data(i_size) )

      DO j_char = 1, i_size

         c_data(j_char) = c_buffer(j_char:j_char)

      END DO

      CLOSE( i_unit )

      PRINT *, i_size, ' characters read in ', c_filename

   END SUBROUTINE load_string

END MODULE data_loader