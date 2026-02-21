	
	
	MODULE C3DELIFAXBMAT
	
		CONTAINS
		
		
		SUBROUTINE C3DCONV3ST2ST(GBDM, L3DM, GPVNST, LGPVST)
		
			IMPLICIT NONE
			
			INTEGER, INTENT(IN) :: GBDM, L3DM
			
			REAL(KIND = 8), DIMENSION(:), INTENT(IN) :: GPVNST
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: LGPVST
			
			
			IF(GBDM == L3DM) THEN
			
				LGPVST = GPVNST
			
			ELSE
			
				LGPVST(1) = GPVNST(1)
				LGPVST(2) = GPVNST(2)
				LGPVST(3) = GPVNST(4)
			
			END IF
		
		
		
		END SUBROUTINE C3DCONV3ST2ST
		
		
		SUBROUTINE C3DCONV3TCT2TCT(GBDM, L3DM, GPMTCT, LGPMTCT)
		
			IMPLICIT NONE 
			
			INTEGER, INTENT(IN) :: GBDM, L3DM
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: GPMTCT
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: LGPMTCT
		
			
		
			IF(GBDM == L3DM) THEN
			
				LGPMTCT = GPMTCT
			
			ELSE
			
				LGPMTCT(1:2, 1:2) = GPMTCT(1:2, 1:2)
				LGPMTCT(3, 3) = GPMTCT(4, 4)
				LGPMTCT(3, 1:2) = GPMTCT(4, 1:2)
				LGPMTCT(1:2, 3) = GPMTCT(1:2, 4)
			
			END IF
		
		
		END SUBROUTINE C3DCONV3TCT2TCT
		
		
		SUBROUTINE C3DELNMST(GBDM, L3DM, GPVST, GPMST)
	
			IMPLICIT NONE
			
			INTEGER, INTENT(IN) :: GBDM, L3DM
		
			REAL(KIND = 8), DIMENSION(:), INTENT(IN) :: GPVST
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMST
			
			GPMST = 0.D0
			
			IF(GBDM == L3DM) THEN 
			
				GPMST(1, 1) = GPVST(1)
				GPMST(2, 2) = GPVST(2)
				GPMST(3, 3) = GPVST(3)
				GPMST(1, 2) = GPVST(4)
				GPMST(2, 3) = GPVST(5)
				GPMST(1, 3) = GPVST(6)
				GPMST(2, 1) = GPMST(1, 2)
				GPMST(3, 2) = GPMST(2, 3)
				GPMST(3, 1) = GPMST(1, 3)
				
				GPMST(4:6, 4:6) = GPMST(1:3, 1:3)
				GPMST(7:9, 7:9) = GPMST(1:3, 1:3)
			
			ELSE
			
				GPMST(1, 1) = GPVST(1)
				GPMST(2, 2) = GPVST(2)
				GPMST(1, 2) = GPVST(4)
				GPMST(2, 1) = GPMST(1, 2)
				
				GPMST(3:4, 3:4) = GPMST(1:2, 1:2)	
			
			END IF
	
	
		END SUBROUTINE C3DELNMST
	
	
		SUBROUTINE C3DELNMBUL(GBDM, L3DM, DFLV, UDFLV, SDMDHDX, MBL, MBNL)
							  
			IMPLICIT NONE
			
			INTEGER, INTENT(IN) :: GBDM, L3DM, DFLV
			INTEGER, INTENT(IN) :: UDFLV
			REAL(KIND = 8), DIMENSION(:, :), INTENT(IN) :: SDMDHDX
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: MBL
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: MBNL
			
			
			! IN FORTRAN SILICING IS DIFFERENT 
			! subscript_1 : subscript_2 : stride
			
			MBL = 0.D0
			MBNL = 0.D0
			
			IF(GBDM == L3DM) THEN
			
				MBL(1, 1:UDFLV:DFLV) = SDMDHDX(1, :)
				MBL(2, 2:UDFLV:DFLV) = SDMDHDX(2, :)
				MBL(3, 3:UDFLV:DFLV) = SDMDHDX(3, :)
				
				MBL(4, 1:UDFLV:DFLV) = SDMDHDX(2, :)
				MBL(4, 2:UDFLV:DFLV) = SDMDHDX(1, :)
				
				MBL(5, 2:UDFLV:DFLV) = SDMDHDX(3, :)
				MBL(5, 3:UDFLV:DFLV) = SDMDHDX(2, :)
				
				MBL(6, 1:UDFLV:DFLV) = SDMDHDX(3, :)
				MBL(6, 3:UDFLV:DFLV) = SDMDHDX(1, :)
				  
				  
				MBNL(1, 1:UDFLV:DFLV) = SDMDHDX(1, :)
				MBNL(2, 1:UDFLV:DFLV) = SDMDHDX(2, :)
				MBNL(3, 1:UDFLV:DFLV) = SDMDHDX(3, :)
				
				MBNL(4, 2:UDFLV:DFLV) = SDMDHDX(1, :)
				MBNL(5, 2:UDFLV:DFLV) = SDMDHDX(2, :)
				MBNL(6, 2:UDFLV:DFLV) = SDMDHDX(3, :)
				
				MBNL(7, 3:UDFLV:DFLV) = SDMDHDX(1, :)
				MBNL(8, 3:UDFLV:DFLV) = SDMDHDX(2, :)
				MBNL(9, 3:UDFLV:DFLV) = SDMDHDX(3, :)
		
		
			ELSE
			
				MBL(1, 1:UDFLV:DFLV) = SDMDHDX(1, :)
				MBL(2, 2:UDFLV:DFLV) = SDMDHDX(2, :)
				
				MBL(3, 1:UDFLV:DFLV) = SDMDHDX(2, :)
				MBL(3, 2:UDFLV:DFLV) = SDMDHDX(1, :)
				
				MBNL(1, 1:UDFLV:DFLV) = SDMDHDX(1, :)
				MBNL(2, 1:UDFLV:DFLV) = SDMDHDX(2, :)
				
				
				MBNL(3, 2:UDFLV:DFLV) = SDMDHDX(1, :)
				MBNL(4, 2:UDFLV:DFLV) = SDMDHDX(2, :)
				
				
			END IF
			
		END SUBROUTINE C3DELNMBUL
	
	
		
	END MODULE C3DELIFAXBMAT