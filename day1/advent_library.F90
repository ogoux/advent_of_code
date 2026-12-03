MODULE advent_library

   IMPLICIT NONE

   PRIVATE

   PUBLIC :: &
      &  heapsort
CONTAINS

   SUBROUTINE heapsort( &
      & i_size, &
      & i_array, &
      & i_sortidx )
      !-----------------------------------------------------------------------
      !!
      !!                  ***  ROUTINE heapsort  ***
      !!
      !! ** Purpose : Return the permutation i_sortidx such that i_array(i_sortidx(:)) is
      !!              in non-decreasing order
      !!
      !! ** Method  : Heap sort on the index array, O(i_size log i_size)
      !!
      !!-----------------------------------------------------------------------

      INTEGER, INTENT(IN) :: &
         & i_size                ! Number of elements

      INTEGER, DIMENSION(i_size), INTENT(IN) :: &
         & i_array              ! Keys

      INTEGER, DIMENSION(i_size), INTENT(OUT) :: &
         & i_sortidx              ! Sorting permutation

      !! * Local declarations

      INTEGER :: &
         & i_end, &          ! End of the heap
         & i_tmp, &          ! Temporary
         & jk                ! Loop index

      i_sortidx(:) = [( jk, jk = 1, i_size )]

      IF ( i_size < 2 ) RETURN

      ! Build max-heap

      DO jk = i_size / 2, 1, -1
         CALL sift_down( jk, i_size )
      END DO

      ! Move current maximum to the end, restore the heap on the remaining part

      DO i_end = i_size, 2, -1
         i_tmp = i_sortidx(1) ; i_sortidx(1) = i_sortidx(i_end) ; i_sortidx(i_end) = i_tmp
         CALL sift_down( 1, i_end - 1 )
      END DO

   CONTAINS

      SUBROUTINE sift_down( kroot, kend )

         INTEGER, INTENT(IN) :: &
            & kroot, &       ! Root of the sub-heap
            & kend           ! Last element of the heap

         INTEGER :: &
            & i_root, &      ! Current root
            & i_child, &     ! Largest child
            & i_swp          ! Temporary

         i_root = kroot

         DO
            i_child = 2 * i_root
            IF ( i_child > kend ) EXIT
            IF ( i_child < kend ) THEN
               IF ( i_array(i_sortidx(i_child+1)) > i_array(i_sortidx(i_child)) ) i_child = i_child + 1
            END IF
            IF ( i_array(i_sortidx(i_root)) >= i_array(i_sortidx(i_child)) ) EXIT
            i_swp = i_sortidx(i_root) ; i_sortidx(i_root) = i_sortidx(i_child) ; i_sortidx(i_child) = i_swp
            i_root = i_child
         END DO

      END SUBROUTINE sift_down

   END SUBROUTINE heapsort

END MODULE advent_library