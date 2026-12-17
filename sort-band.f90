!********************************
!           SORT BAND
!********************************
! This program groups frequencies 
! & group velocities of each 
! phonon mode from alamode data.
!********************************
! Last Modified: July 22, 2025.
!********************************

PROGRAM sort_band
        IMPLICIT NONE

        INTEGER :: maxrow, maxcol, j, i    
        INTEGER :: update
        REAL :: temp
        DOUBLE PRECISION, DIMENSION (:,:), ALLOCATABLE :: band, velocity
        CHARACTER(LEN=20) :: filename, name
        CHARACTER(LEN=80) :: msg 

        maxrow = 0

        !*****************PREPARE FREQUENCY DATA********************
        ! Set max column
        PRINT *, "Total numbe of phonon modes: "
        PRINT *, "(3 x number of atoms)"
        READ (*,*) maxcol
        maxcol = maxcol + 1

        ! Get file name
        WRITE (*,1000)
        1000 FORMAT ("Phonon dispersion data file name: ")
        READ (*,'(A20)') filename

        ! Open data file
        OPEN (UNIT=11, FILE=filename, STATUS='OLD', &
                ACTION='READ', IOSTAT=update, IOMSG=msg)

        ! Was Open successful?
        file1:    IF (update == 0) THEN ! Open Success
                        DO
                          READ (11,*,IOSTAT=update) temp ! Read data
                          IF (update/=0) EXIT
                          maxrow = maxrow + 1
                        END DO
                  ELSE file1         ! File open failed
                        WRITE (*,1050) TRIM(msg)
                        1050 FORMAT ('ERROR : ', A)
                  END IF file1
        
        ALLOCATE (band(maxrow,maxcol))
       
        REWIND(11)
        DO j = 1, maxrow
                READ (11,*) band(j,:)
        END DO

        CLOSE(11)
        !*********************END OF BAND JOB***********************

        !*****************PREPARE VELOCITY DATA*********************
        maxrow = 0
        
        ! Get file name
        WRITE (*,1060)
        1060 FORMAT ("Group velocity data file name: ")
        READ (*,'(A20)') filename

        ! Open data file
        OPEN (UNIT=12, FILE=filename, STATUS='OLD', &
                ACTION='READ', IOSTAT=update, IOMSG=msg)

        ! Was Open successful?
        file2:    IF (update == 0) THEN ! Open Success
                        DO
                          READ (12,*,IOSTAT=update) temp ! Read data
                          IF (update/=0) EXIT
                          maxrow = maxrow + 1
                        END DO
                  ELSE file2         ! File open failed
                        WRITE (*,1070) TRIM(msg)
                        1070 FORMAT ('ERROR : ', A)
                  END IF file2
        
        ALLOCATE (velocity(maxrow,maxcol))
       
        REWIND(12)
        DO j = 1, maxrow
                READ (12,*) velocity(j,:)
        END DO

        CLOSE(12)
        !*****************END OF VELOCITY JOB*********************

        !***********************WRITE DATA************************        
        DO j = 1, 9    
                WRITE(name,'(I3.3)') j 
                OPEN(UNIT=13, FILE='mode'//trim(name)//'.dat', STATUS='NEW', &
                        ACTION='WRITE')
                DO i = 1, maxrow
                       WRITE(13,'(3E14.6)') band(i,1), band(i,j+1), velocity(i,j)
                END DO
                CLOSE(13)
        END DO
        

        END PROGRAM sort_band
