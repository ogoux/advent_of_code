PROGRAM day_1_a

   USE data_loader, ONLY : &
      & load_data

   USE advent_library, ONLY : &
      & heapsort

   IMPLICIT NONE

   !! * Local declarations

   INTEGER :: &
      & j_id, &
      & i_size, &
      & i_maxid, &
      & i_idx

   INTEGER, DIMENSION(3) :: &
      & i_bottom_idx

   INTEGER, DIMENSION(:), ALLOCATABLE :: &
      & i_id_list, &
      & i_id_count, &
      & i_idx_sort, &
      & i_non0_idx

   CHARACTER(LEN=32) :: &
      & c_filename = 'ID_list.txt'

   CALL load_data( &
      & c_filename, &
      & i_id_list, &
      & i_size )

   ! Create histogram

   i_maxid = MAXVAL( i_id_list )

   ALLOCATE( i_id_count(i_maxid) )
   ALLOCATE( i_idx_sort(i_maxid) )

   i_id_count(:) = 0

   DO j_id = 1, i_size

      i_id_count(i_id_list(j_id)) = i_id_count(i_id_list(j_id)) + 1

   END DO
   pRINT*, "Before heapsort"

   CALL heapsort( &
      & i_maxid, &
      & i_id_count, &
      & i_idx_sort )



   PRINT *, "Top 3 occurences : ", i_id_count(i_idx_sort(i_maxid)),  i_id_count(i_idx_sort(i_maxid-1)),  i_id_count(i_idx_sort(i_maxid-2))
   PRINT *, "Top 3 indices    : ", i_idx_sort(i_maxid-3),            i_idx_sort(-2) ,                    i_idx_sort(-1)
   PRINT *, "Product : ",          i_idx_sort(i_maxid-3) *           i_idx_sort(-2) *                    i_idx_sort(-1)
   i_idx = 1
   DO j_id = 1, i_maxid

      IF (i_id_count(i_idx_sort(j_id)) > 0 ) THEN

         i_bottom_idx(i_idx) = i_idx_sort(j_id)

         i_idx = i_idx + 1

      END IF

      IF (i_idx==4) EXIT

   END DO
   PRINT *
   PRINT *, "Bottom 3 occurences : ", i_id_count(i_bottom_idx(1)),  i_id_count(i_bottom_idx(2)),  i_id_count(i_bottom_idx(3))
   PRINT *, "Bottom 3 indices    : ", i_bottom_idx(1),              i_bottom_idx(2),              i_bottom_idx(3)
   PRINT *, "Product : ",             i_bottom_idx(1) *             i_bottom_idx(2) *             i_bottom_idx(3)

   DEALLOCATE( i_id_count )
   DEALLOCATE( i_idx_sort )

END PROGRAM day_1_a