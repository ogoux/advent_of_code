MODULE data_loader

   IMPLICIT NONE

   PRIVATE

   PUBLIC :: &
      & load_int, &
      & load_string, &
      & load_map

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


   SUBROUTINE load_map( &
      & c_filename, &
      & l_map, &
      & i_rows, &
      & i_cols )

      !! * Arguments

      CHARACTER(*), INTENT(IN) :: c_filename

      LOGICAL, DIMENSION(:,:), ALLOCATABLE, INTENT(OUT) :: l_map

      INTEGER, INTENT(OUT) :: i_rows, i_cols

      !! * Local declarations

      INTEGER :: &
         & i_unit, &
         & i_status, &
         & j_row, &
         & j_col

      CHARACTER(LEN=10000) :: c_buffer

      ! Count rows and columns

      OPEN( &
         & NEWUNIT = i_unit, &
         & FILE    = c_filename, &
         & STATUS  = 'OLD', &
         & ACTION  = 'READ' )

      i_rows = 0
      i_cols = 0

      DO
         READ(i_unit, '(A)', IOSTAT=i_status) c_buffer

         IF (i_status < 0) EXIT

         i_rows = i_rows + 1

         IF (i_rows == 1)  i_cols = LEN_TRIM(c_buffer)

      END DO

      ! Read and convert map

      REWIND(i_unit)

      ALLOCATE(l_map(i_rows, i_cols))

      DO j_row = 1, i_rows

         READ(i_unit, '(A)') c_buffer

         DO j_col = 1, i_cols

            SELECT CASE (c_buffer(j_col:j_col))
            CASE ('.')
               l_map(j_row,j_col) = .FALSE.
            CASE ('#')
               l_map(j_row,j_col) = .TRUE.
            CASE DEFAULT
               PRINT *, "WTF"
            END SELECT

         END DO

      END DO

      PRINT *, "Tree map has ", i_rows, " rows and ", i_cols, " columns"

      CLOSE(i_unit)

   END SUBROUTINE load_map

END MODULE data_loader