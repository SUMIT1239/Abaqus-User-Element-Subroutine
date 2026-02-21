

	MODULE C3DELMATAX
	
		CONTAINS
	
		SUBROUTINE C3DTCMTID(TCMTID)
		
			IMPLICIT NONE
		
			INTEGER, DIMENSION(:, :), INTENT(INOUT) :: TCMTID
		
			TCMTID(:, 1) = [1, 1]
			TCMTID(:, 2) = [2, 2]
			TCMTID(:, 3) = [3, 3]
			TCMTID(:, 4) = [1, 2]
			TCMTID(:, 5) = [2, 3]
			TCMTID(:, 6) = [1, 3]
		
		
		END SUBROUTINE C3DTCMTID


		SUBROUTINE C3DVECMAT(VECA, MATA)
		
			IMPLICIT NONE
			
			REAL(KIND = 8), DIMENSION(:), INTENT(IN) :: VECA
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: MATA
			
			
			MATA(1, 1) = VECA(1)
			MATA(2, 2) = VECA(2)
			MATA(3, 3) = VECA(3)
			MATA(1, 2) = VECA(4)
			MATA(2, 3) = VECA(5)
			MATA(1, 3) = VECA(6)
			MATA(2, 1) = MATA(1, 2)
			MATA(3, 2) = MATA(2, 3)
			MATA(3, 1) = MATA(1, 3)
		
		
		END SUBROUTINE C3DVECMAT


		SUBROUTINE C3D3BY3DT(JM, DETJ)
		
			IMPLICIT NONE
		  
			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: JM
			REAL(KIND = 8), INTENT(INOUT) :: DETJ
		  
			DETJ = JM(1, 1)*(JM(2, 2)*JM(3, 3) - JM(2, 3)*JM(3, 2)) - &
				   JM(1, 2)*(JM(2, 1)*JM(3, 3) - JM(2, 3)*JM(3, 1)) + &
				   JM(1, 3)*(JM(2, 1)*JM(3, 2) - JM(2, 2)*JM(3, 1))
		  
			
		END SUBROUTINE C3D3BY3DT


		SUBROUTINE C3DEN3BY3M(MATA, ENMMATA)
		
			IMPLICIT NONE
	  
			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: MATA
	  
			REAL(KIND = 8), INTENT(INOUT) :: ENMMATA
	  
			REAL(KIND = 8) :: SQENMATA
	  
			SQENMATA =  MATA(1, 1)*MATA(1, 1) + &
						MATA(2, 2)*MATA(2, 2) + &
						MATA(3, 3)*MATA(3, 3) + &
						MATA(1, 2)*MATA(1, 2) + &
						MATA(2, 1)*MATA(2, 1) + &
						MATA(2, 3)*MATA(2, 3) + &
						MATA(3, 2)*MATA(3, 2) + &
						MATA(1, 3)*MATA(1, 3) + &
						MATA(3, 1)*MATA(3, 1)

			ENMMATA = DSQRT(SQENMATA) 
		  
		  
		END SUBROUTINE C3DEN3BY3M


		SUBROUTINE C3DDTP3BY3MAB(MATA, MATB, DTPMAB)
		  
			IMPLICIT NONE
		  
			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: MATA
			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: MATB
			
			REAL(KIND = 8), INTENT(INOUT) :: DTPMAB
		  
			DTPMAB = MATA(1, 1)*MATB(1, 1) + &
					 MATA(1, 2)*MATB(1, 2) + &
					 MATA(1, 3)*MATB(1, 3) + &
					 MATA(2, 1)*MATB(2, 1) + &
					 MATA(2, 2)*MATB(2, 2) + &
					 MATA(2, 3)*MATB(2, 3) + &
					 MATA(3, 1)*MATB(3, 1) + &
					 MATA(3, 2)*MATB(3, 2) + &
					 MATA(3, 3)*MATB(3, 3) 
		 

		END SUBROUTINE C3DDTP3BY3MAB


		SUBROUTINE C3DMATVEC(MATA, VECA)
		 
			IMPLICIT NONE

			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: MATA
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: VECA
		  
			VECA(1) = MATA(1, 1)
			VECA(2) = MATA(2, 2)
			VECA(3) = MATA(3, 3)
			VECA(4) = MATA(1, 2)
			VECA(5) = MATA(2, 3)
			VECA(6) = MATA(1, 3)
			

		END SUBROUTINE C3DMATVEC
	
	
		SUBROUTINE C3DMATIV(DM, MATA, MATDT, MATIV)
		
			IMPLICIT NONE
			
			INTEGER, INTENT(IN) :: DM
			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: MATA
			
			REAL(KIND = 8), INTENT(INOUT) :: MATDT
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: MATIV
			
			
			IF(DM == 2) THEN
			
				MATDT = MATA(1, 1)*MATA(2, 2) - MATA(1, 2)*MATA(2, 1)
				
				MATIV(1, 1) =  MATA(2, 2)/MATDT
				MATIV(1, 2) = -MATA(1, 2)/MATDT
				MATIV(2, 1) = -MATA(2, 1)/MATDT
				MATIV(2, 2) =  MATA(1, 1)/MATDT
			
			ELSE
			
				MATDT = &
				MATA(1, 1)*(MATA(2, 2)*MATA(3, 3) - MATA(2, 3)*MATA(3, 2)) - &
				MATA(1, 2)*(MATA(2, 1)*MATA(3, 3) - MATA(2, 3)*MATA(3, 1)) + &
				MATA(1, 3)*(MATA(2, 1)*MATA(3, 2) - MATA(2, 2)*MATA(3, 1))

				MATIV(1, 1) = (MATA(2, 2)*MATA(3, 3) - MATA(2, 3)*MATA(3, 2))/MATDT
				MATIV(1, 2) = (MATA(1, 3)*MATA(3, 2) - MATA(1, 2)*MATA(3, 3))/MATDT
				MATIV(1, 3) = (MATA(1, 2)*MATA(2, 3) - MATA(1, 3)*MATA(2, 2))/MATDT
				MATIV(2, 1) = (MATA(2, 3)*MATA(3, 1) - MATA(2, 1)*MATA(3, 3))/MATDT
				MATIV(2, 2) = (MATA(1, 1)*MATA(3, 3) - MATA(1, 3)*MATA(3, 1))/MATDT
				MATIV(2, 3) = (MATA(1, 3)*MATA(2, 1) - MATA(1, 1)*MATA(2, 3))/MATDT
				MATIV(3, 1) = (MATA(2, 1)*MATA(3, 2) - MATA(2, 2)*MATA(3, 1))/MATDT
				MATIV(3, 2) = (MATA(1, 2)*MATA(3, 1) - MATA(1, 1)*MATA(3, 2))/MATDT
				MATIV(3, 3) = (MATA(1, 1)*MATA(2, 2) - MATA(1, 2)*MATA(2, 1))/MATDT
			
			
			END IF
		
		
		END SUBROUTINE C3DMATIV
		
		
		SUBROUTINE C3DVNMISNM3BY3M(MATA, ENMMATA)
		
			IMPLICIT NONE
	  
			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: MATA
	  
			REAL(KIND = 8), INTENT(INOUT) :: ENMMATA
	  
			REAL(KIND = 8) :: SQENMATA
	  
			SQENMATA =  MATA(1, 1)*MATA(1, 1) + &
						MATA(2, 2)*MATA(2, 2) + &
						MATA(3, 3)*MATA(3, 3) + &
						MATA(1, 2)*MATA(1, 2) + &
						MATA(2, 1)*MATA(2, 1) + &
						MATA(2, 3)*MATA(2, 3) + &
						MATA(3, 2)*MATA(3, 2) + &
						MATA(1, 3)*MATA(1, 3) + &
						MATA(3, 1)*MATA(3, 1)

			ENMMATA = DSQRT(1.5D0*SQENMATA) 
		  
		  
		END SUBROUTINE C3DVNMISNM3BY3M
		
		
		SUBROUTINE C3DSTRNNM3BY3M(MATA, ENMMATA)
		
			IMPLICIT NONE
	  
			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: MATA
	  
			REAL(KIND = 8), INTENT(INOUT) :: ENMMATA
	  
			REAL(KIND = 8) :: SQENMATA
	  
			SQENMATA =  MATA(1, 1)*MATA(1, 1) + &
						MATA(2, 2)*MATA(2, 2) + &
						MATA(3, 3)*MATA(3, 3) + &
						MATA(1, 2)*MATA(1, 2) + &
						MATA(2, 1)*MATA(2, 1) + &
						MATA(2, 3)*MATA(2, 3) + &
						MATA(3, 2)*MATA(3, 2) + &
						MATA(1, 3)*MATA(1, 3) + &
						MATA(3, 1)*MATA(3, 1)

			ENMMATA = DSQRT((2.D0/3.D0)*SQENMATA) 
		  
		  
		END SUBROUTINE C3DSTRNNM3BY3M
		
	
	END MODULE C3DELMATAX