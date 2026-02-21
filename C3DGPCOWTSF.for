
	
	MODULE C3DGPCOWTSF
	
		CONTAINS
		
		
		SUBROUTINE C3DGPCOWT(GBDM, ELND, ELGP, GPMCOWT)
	
			IMPLICIT NONE 
						
			INTEGER, INTENT(IN) :: GBDM
			INTEGER, INTENT(IN) :: ELND
			INTEGER, INTENT(IN) :: ELGP
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMCOWT
			
			
			IF(GBDM == 3) THEN 
			
				IF(ELGP == 1) THEN
					CALL C3DN4GPCOWT(GPMCOWT)
				ELSE IF(ELGP == 8) THEN 
					CALL C3DN8GPCOWT(GPMCOWT)
				ELSE IF (ELGP == 4) THEN
					CALL C3DN10GPCOWT(GPMCOWT)
				ELSE 
					CALL C3DN20GPCOWT(GPMCOWT)
				END IF
			
			ELSE 
			
				IF(ELGP == 1) THEN
					CALL C2DN3GPCOWT(GPMCOWT)
				ELSE IF(ELGP == 4) THEN
					CALL C2DN4GPCOWT(GPMCOWT)
				ELSE IF(ELGP == 3) THEN 
					CALL C2DN6GPCOWT(GPMCOWT)
				ELSE 
					CALL C2DN8GPCOWT(GPMCOWT)
				END IF 
			
			
			END IF 
	
	
		END SUBROUTINE C3DGPCOWT
		
		
		SUBROUTINE C3DPELSF(GBDM, ELND, IR, IS, IT, SFVH, SDMDHDR)
	
			IMPLICIT NONE
						
			INTEGER, INTENT(IN) :: GBDM, ELND
			REAL(KIND = 8), INTENT(IN) :: IR
			REAL(KIND = 8), INTENT(IN) :: IS
			REAL(KIND = 8), INTENT(IN) :: IT
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: SFVH
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SDMDHDR 
			
			IF(GBDM == 3) THEN 
			
				IF(ELND == 4) THEN
					CALL C3DN4PELSF(IR, IS, IT, SFVH, SDMDHDR)
				ELSE IF(ELND == 8) THEN
					CALL C3DN8PELSF(IR, IS, IT, SFVH, SDMDHDR)
				ELSE IF(ELND == 10) THEN
					CALL C3DN10PELSF(IR, IS, IT, SFVH, SDMDHDR)
				ELSE
					CALL C3DN20PELSF(IR, IS, IT, SFVH, SDMDHDR)
				END IF
			
			ELSE
			
				IF(ELND == 3) THEN
					CALL C2DN3PELSF(IR, IS, SFVH, SDMDHDR)
				ELSE IF(ELND == 4) THEN
					CALL C2DN4PELSF(IR, IS, SFVH, SDMDHDR)
				ELSE IF(ELND == 6) THEN
					CALL C2DN6PELSF(IR, IS, SFVH, SDMDHDR)
				ELSE 
					CALL C2DN8PELSF(IR, IS, SFVH, SDMDHDR)
				END IF 
					
			END IF 


		END SUBROUTINE C3DPELSF
		
		
		SUBROUTINE C2DN3GPCOWT(GPMCOWT)
		
			IMPLICIT NONE
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMCOWT
		
			GPMCOWT(:, 1) = [1.D0/3.D0, 1.D0/3.D0, 0.5D0]
			
			!Gauss Point Weight is 1 but 
			!but 0.5*Integrand = 0.5
		
		END SUBROUTINE C2DN3GPCOWT
		
		
		SUBROUTINE C2DN4GPCOWT(GPMCOWT)
		
			IMPLICIT NONE 
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMCOWT
			
			GPMCOWT(:, 1) = [-0.577350269189626D0, -0.577350269189626D0, 1.D0]
			GPMCOWT(:, 3) = [-0.577350269189626D0,  0.577350269189626D0, 1.D0]
			GPMCOWT(:, 2) = [ 0.577350269189626D0, -0.577350269189626D0, 1.D0]
			GPMCOWT(:, 4) = [ 0.577350269189626D0,  0.577350269189626D0, 1.D0]
			
			
		END SUBROUTINE C2DN4GPCOWT
		
		
		SUBROUTINE C2DN6GPCOWT(GPMCOWT)
		
			IMPLICIT NONE
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMCOWT
			
			GPMCOWT(:, 1) = [0.1666666666667D0, 0.1666666666667D0, 0.1666666666667D0]
			GPMCOWT(:, 2) = [0.6666666666667D0, 0.1666666666667D0, 0.1666666666667D0]
			GPMCOWT(:, 3) = [0.1666666666667D0, 0.6666666666667D0, 0.1666666666667D0]
			
			!Gauss Points Weights are 0.3333333333333 but 
			!but 0.5*Integrand = 0.1666666666667
		
		
		END SUBROUTINE C2DN6GPCOWT
		
		
		SUBROUTINE C2DN8GPCOWT(GPMCOWT)
		
			IMPLICIT NONE
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMCOWT
		
			GPMCOWT(:, 1) = [-0.774596669241483D0, -0.774596669241483D0, 0.308641975308642D0]
			GPMCOWT(:, 4) = [-0.774596669241483D0,  0.000000000000000D0, 0.493827160493827D0]
			GPMCOWT(:, 7) = [-0.774596669241483D0,  0.774596669241483D0, 0.308641975308642D0]
			GPMCOWT(:, 2) = [ 0.D0000000000000000, -0.774596669241483D0, 0.493827160493827D0]
			GPMCOWT(:, 5) = [ 0.D0000000000000000,  0.D0000000000000000, 0.790123456790124D0]
			GPMCOWT(:, 8) = [ 0.D0000000000000000,  0.774596669241483D0, 0.493827160493827D0]
			GPMCOWT(:, 3) = [ 0.774596669241483D0, -0.774596669241483D0, 0.308641975308642D0]
			GPMCOWT(:, 6) = [ 0.774596669241483D0,  0.D0000000000000000, 0.493827160493827D0]
			GPMCOWT(:, 9) = [ 0.774596669241483D0,  0.774596669241483D0, 0.308641975308642D0]
		
	
		END SUBROUTINE C2DN8GPCOWT
		
		
		
		SUBROUTINE C3DN4GPCOWT(GPMCOWT)
		
			IMPLICIT NONE

			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMCOWT
		
			GPMCOWT(:, 1) = [1.D0/3.D0, 1.D0/3.D0, 1.D0/3.D0, 1.D0/6.D0]
		
		
		END SUBROUTINE C3DN4GPCOWT
		
		
		SUBROUTINE C3DN8GPCOWT(GPMCOWT)
	
			IMPLICIT NONE

			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMCOWT 
			
			
			GPMCOWT(1, 4) = -0.577350269189626D0
			GPMCOWT(2, 4) = -0.577350269189626D0
			GPMCOWT(3, 4) = -0.577350269189626D0
			GPMCOWT(4, 4) =  1.D0
			
			GPMCOWT(1, 2) = -0.577350269189626D0
			GPMCOWT(2, 2) = -0.577350269189626D0
			GPMCOWT(3, 2) =  0.577350269189626D0
			GPMCOWT(4, 2) =  1.D0
			
			GPMCOWT(1, 3) = -0.577350269189626D0
			GPMCOWT(2, 3) =  0.577350269189626D0
			GPMCOWT(3, 3) = -0.577350269189626D0
			GPMCOWT(4, 3) =  1.D0
			
			GPMCOWT(1, 1) = -0.577350269189626D0
			GPMCOWT(2, 1) =  0.577350269189626D0
			GPMCOWT(3, 1) =  0.577350269189626D0
			GPMCOWT(4, 1) =  1.D0
			
			GPMCOWT(1, 8) =  0.577350269189626D0
			GPMCOWT(2, 8) = -0.577350269189626D0
			GPMCOWT(3, 8) = -0.577350269189626D0
			GPMCOWT(4, 8) =  1.D0
			
			GPMCOWT(1, 6) =  0.577350269189626D0
			GPMCOWT(2, 6) = -0.577350269189626D0
			GPMCOWT(3, 6) =  0.577350269189626D0
			GPMCOWT(4, 6) =  1.D0
			
			GPMCOWT(1, 7) =  0.577350269189626D0
			GPMCOWT(2, 7) =  0.577350269189626D0
			GPMCOWT(3, 7) = -0.577350269189626D0
			GPMCOWT(4, 7) =  1.D0
			
			GPMCOWT(1, 5) =  0.577350269189626D0
			GPMCOWT(2, 5) =  0.577350269189626D0
			GPMCOWT(3, 5) =  0.577350269189626D0
			GPMCOWT(4, 5) =  1.D0


		END SUBROUTINE C3DN8GPCOWT
		
		
		SUBROUTINE C3DN20GPCOWT(GPMCOWT)
	
			IMPLICIT NONE

			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMCOWT 
		
		
			GPMCOWT(:, 9) = [-0.774596669241483D0, -0.774596669241483D0, -0.774596669241483D0, 0.171467764060357D0]
			GPMCOWT(:, 6) = [-0.774596669241483D0, -0.774596669241483D0,  0.000000000000000D0, 0.274348422496571D0]
			GPMCOWT(:, 3) = [-0.774596669241483D0, -0.774596669241483D0,  0.774596669241483D0, 0.171467764060357D0]
			GPMCOWT(:, 8) = [-0.774596669241483D0,  0.000000000000000D0, -0.774596669241483D0, 0.274348422496571D0]
			GPMCOWT(:, 5) = [-0.774596669241483D0,  0.000000000000000D0,  0.000000000000000D0, 0.438957475994513D0]
			GPMCOWT(:, 2) = [-0.774596669241483D0,  0.000000000000000D0,  0.774596669241483D0, 0.274348422496571D0]
			GPMCOWT(:, 7) = [-0.774596669241483D0,  0.774596669241483D0, -0.774596669241483D0, 0.171467764060357D0]
			GPMCOWT(:, 4) = [-0.774596669241483D0,  0.774596669241483D0,  0.000000000000000D0, 0.274348422496571D0]
			GPMCOWT(:, 1) = [-0.774596669241483D0,  0.774596669241483D0,  0.774596669241483D0, 0.171467764060357D0]
		
			GPMCOWT(:, 18) = [0.000000000000000D0, -0.774596669241483D0, -0.774596669241483D0, 0.274348422496571D0]
			GPMCOWT(:, 15) = [0.000000000000000D0, -0.774596669241483D0,  0.000000000000000D0, 0.438957475994513D0]
			GPMCOWT(:, 12) = [0.000000000000000D0, -0.774596669241483D0,  0.774596669241483D0, 0.274348422496571D0]
			GPMCOWT(:, 17) = [0.000000000000000D0,  0.000000000000000D0, -0.774596669241483D0, 0.438957475994513D0]
			GPMCOWT(:, 14) = [0.000000000000000D0,  0.000000000000000D0,  0.000000000000000D0, 0.702331961591221D0]
			GPMCOWT(:, 11) = [0.000000000000000D0,  0.000000000000000D0,  0.774596669241483D0, 0.438957475994513D0]
			GPMCOWT(:, 16) = [0.000000000000000D0,  0.774596669241483D0, -0.774596669241483D0, 0.274348422496571D0]
			GPMCOWT(:, 13) = [0.000000000000000D0,  0.774596669241483D0,  0.000000000000000D0, 0.438957475994513D0]
			GPMCOWT(:, 10) = [0.000000000000000D0,  0.774596669241483D0,  0.774596669241483D0, 0.274348422496571D0]
		
		
			GPMCOWT(:, 27) = [0.774596669241483D0, -0.774596669241483D0, -0.774596669241483D0, 0.171467764060357D0]
			GPMCOWT(:, 24) = [0.774596669241483D0, -0.774596669241483D0,  0.000000000000000D0, 0.274348422496571D0]
			GPMCOWT(:, 21) = [0.774596669241483D0, -0.774596669241483D0,  0.774596669241483D0, 0.171467764060357D0]
			GPMCOWT(:, 26) = [0.774596669241483D0,  0.000000000000000D0, -0.774596669241483D0, 0.274348422496571D0]
			GPMCOWT(:, 23) = [0.774596669241483D0,  0.000000000000000D0,  0.000000000000000D0, 0.438957475994513D0]
			GPMCOWT(:, 20) = [0.774596669241483D0,  0.000000000000000D0,  0.774596669241483D0, 0.274348422496571D0]
			GPMCOWT(:, 25) = [0.774596669241483D0,  0.774596669241483D0, -0.774596669241483D0, 0.171467764060357D0]
			GPMCOWT(:, 22) = [0.774596669241483D0,  0.774596669241483D0,  0.000000000000000D0, 0.274348422496571D0]
			GPMCOWT(:, 19) = [0.774596669241483D0,  0.774596669241483D0,  0.774596669241483D0, 0.171467764060357D0]
		
		
		END SUBROUTINE C3DN20GPCOWT
		
		
		SUBROUTINE C3DN10GPCOWT(GPMCOWT)
		
			IMPLICIT NONE
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: GPMCOWT
		
			GPMCOWT(:, 1) = [0.58541020D0, 0.13819660D0, 0.13819660D0, 0.041666667D0]
			GPMCOWT(:, 2) = [0.13819660D0, 0.58541020D0, 0.13819660D0, 0.041666667D0]
			GPMCOWT(:, 3) = [0.13819660D0, 0.13819660D0, 0.58541020D0, 0.041666667D0]
			GPMCOWT(:, 4) = [0.13819660D0, 0.13819660D0, 0.13819660D0, 0.041666667D0]
    
			!Gauss point weights are 0.25 but Integrand/6 = 0.25/6 = 0.0417
		
		
		END SUBROUTINE C3DN10GPCOWT
		
		
		
		SUBROUTINE C2DN3PELSF(r, s, SFVH, SDMDHDR)
		
			IMPLICIT NONE
			
			REAL(KIND = 8), INTENT(IN) :: r
			REAL(KIND = 8), INTENT(IN) :: s
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: SFVH
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SDMDHDR 
			
			
			SFVH(1) = 1.D0 - r - s
			SFVH(2) = r
			SFVH(3) = s
			
			SDMDHDR(1, 1) = -1.D0
			SDMDHDR(1, 2) =  1.D0
			SDMDHDR(1, 3) =  0.D0
			
			SDMDHDR(2, 1) = -1.D0
			SDMDHDR(2, 2) =  0.D0
			SDMDHDR(2, 3) =  1.D0
		
		
		END SUBROUTINE C2DN3PELSF
		
	
		SUBROUTINE C2DN4PELSF(r, s, SFVH, SDMDHDR)
		
			IMPLICIT NONE
			
			REAL(KIND = 8), INTENT(IN) :: r
			REAL(KIND = 8), INTENT(IN) :: s
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: SFVH
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SDMDHDR 
			
			
			SFVH(1) =  ((r - 1.D0)*(s - 1.D0))/4.D0
			SFVH(2) = -((r + 1.D0)*(s - 1.D0))/4.D0
			SFVH(3) =  ((r + 1.D0)*(s + 1.D0))/4.D0
			SFVH(4) = -((r - 1.D0)*(s + 1.D0))/4.D0
			
			SDMDHDR(1, 1) =    s/4.D0 - 1.D0/4.D0
			SDMDHDR(1, 2) = 1.D0/4.D0 -    s/4.D0
			SDMDHDR(1, 3) =    s/4.D0 + 1.D0/4.D0
			SDMDHDR(1, 4) =   -s/4.D0 - 1.D0/4.D0
			
			SDMDHDR(2, 1) =    r/4.D0 - 1.D0/4.D0
			SDMDHDR(2, 2) =   -r/4.D0 - 1.D0/4.D0
			SDMDHDR(2, 3) =    r/4.D0 + 1.D0/4.D0
			SDMDHDR(2, 4) = 1.D0/4.D0 -    r/4.D0
		
		
		END SUBROUTINE C2DN4PELSF
		
		
		SUBROUTINE C2DN6PELSF(r, s, SFVH, SDMDHDR)
		
			IMPLICIT NONE
			
			REAL(KIND = 8), INTENT(IN) :: r
			REAL(KIND = 8), INTENT(IN) :: s
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: SFVH
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SDMDHDR
			
			
			SFVH(1) =  (2.D0*r + 2.D0*s - 1.D0)*(r + s - 1.D0)
			SFVH(2) =  r*(2.D0*r - 1.D0)
			SFVH(3) =  s*(2.D0*s - 1.D0)
			SFVH(4) = -4.D0*r*(r + s - 1.D0)
			SFVH(5) =  4.D0*r*s
			SFVH(6) = -4.D0*s*(r + s - 1.D0)
		
			SDMDHDR(1, 1) =  4.D0*r + 4.D0*s - 3.D0
			SDMDHDR(1, 2) =  4.D0*r - 1.D0
			SDMDHDR(1, 3) =  0.D0
			SDMDHDR(1, 4) =  4.D0 - 4.D0*s - 8.D0*r
			SDMDHDR(1, 5) =  4.D0*s
			SDMDHDR(1, 6) = -4.D0*s
			
			SDMDHDR(2, 1) =  4.D0*r + 4.D0*s - 3.D0
			SDMDHDR(2, 2) =  0.D0
			SDMDHDR(2, 3) =  4.D0*s - 1.D0
			SDMDHDR(2, 4) = -4.D0*r 
			SDMDHDR(2, 5) =  4.D0*r
			SDMDHDR(2, 6) =  4.D0 - 8.D0*s - 4.D0*r
		
		
		
		END SUBROUTINE C2DN6PELSF
		
		
		SUBROUTINE C2DN8PELSF(r, s, SFVH, SDMDHDR)
		
			IMPLICIT NONE
			
			REAL(KIND = 8), INTENT(IN) :: r
			REAL(KIND = 8), INTENT(IN) :: s
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: SFVH
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SDMDHDR 
			
			
			
			SFVH(1) = -((r - 1.D0)*(s - 1.D0)*(r + s + 1.D0))/4.D0
			SFVH(2) =  ((r + 1.D0)*(s - 1.D0)*(s - r + 1.D0))/4.D0
			SFVH(3) =  ((r + 1.D0)*(s + 1.D0)*(r + s - 1.D0))/4.D0
			SFVH(4) =  ((r - 1.D0)*(s + 1.D0)*(r - s + 1.D0))/4.D0
			SFVH(5) =  ((2.D0*r**2 - 2.D0)*(s - 1.D0))/4.D0
			SFVH(6) = -((2.D0*r + 2.D0)*(s**2 - 1.D0))/4.D0
			SFVH(7) = -((2.D0*r**2 - 2.D0)*(s + 1.D0))/4.D0
			SFVH(8) =  ((2.D0*r - 2.D0)*(s**2 - 1.D0))/4.D0
          
         
			SDMDHDR(1, 1) = -((r - 1.D0)*(s - 1.D0))/4.D0 - ((s - 1.D0)*(r + s + 1.D0))/4.D0
			SDMDHDR(1, 2) =  ((s - 1.D0)*(s - r + 1.D0))/4.D0 - ((r + 1.D0)*(s - 1.D0))/4.D0
			SDMDHDR(1, 3) =  ((r + 1.D0)*(s + 1.D0))/4.D0 + ((s + 1.D0)*(r + s - 1.D0))/4.D0
		    SDMDHDR(1, 4) =  ((r - 1.D0)*(s + 1.D0))/4.D0 + ((s + 1.D0)*(r - s + 1.D0))/4.D0
            SDMDHDR(1, 5) =  r*(s - 1.D0)
			SDMDHDR(1, 6) =  1.D0/2.D0 - s**2/2.D0
			SDMDHDR(1, 7) = -r*(s + 1.D0)
            SDMDHDR(1, 8) =  s**2/2.D0 - 1.D0/2.D0                        
                                     
                                      
            SDMDHDR(2, 1) = -((r - 1.D0)*(s - 1.D0))/4.D0 - ((r - 1.D0)*(r + s + 1.D0))/4.D0                      
			SDMDHDR(2, 2) =  ((r + 1.D0)*(s - 1.D0))/4.D0 + ((r + 1.D0)*(s - r + 1.D0))/4.D0
		    SDMDHDR(2, 3) =  ((r + 1.D0)*(s + 1.D0))/4.D0 + ((r + 1.D0)*(r + s - 1.D0))/4.D0
			SDMDHDR(2, 4) =  ((r - 1.D0)*(r - s + 1.D0))/4.D0 - ((r - 1.D0)*(s + 1.D0))/4.D0
			SDMDHDR(2, 5) =  r**2/2.D0 - 1.D0/2.D0
			SDMDHDR(2, 6) = -(s*(2.D0*r + 2.D0))/2.D0
            SDMDHDR(2, 7) =  1.D0/2.D0 - r**2/2.D0                        
            SDMDHDR(2, 8) =  (s*(2.D0*r - 2.D0))/2.D0                 
                                     
                                 
		END SUBROUTINE C2DN8PELSF
		
	
		SUBROUTINE C3DN4PELSF(r, s, t, SFVH, SDMDHDR)
	
			IMPLICIT NONE
			
			REAL(KIND = 8), INTENT(IN) :: r
			REAL(KIND = 8), INTENT(IN) :: s
			REAL(KIND = 8), INTENT(IN) :: t
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: SFVH
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SDMDHDR 
			
			SFVH(1) = 1.D0 - s - t - r
			SFVH(2) = r
			SFVH(3) = s
			SFVH(4) = t
			
			
			SDMDHDR(1, 1) = -1.D0
			SDMDHDR(1, 2) =  1.D0
			SDMDHDR(1, 3) =  0.D0
			SDMDHDR(1, 4) =  0.D0
			
			
			SDMDHDR(2, 1) = -1.D0
			SDMDHDR(2, 2) =  0.D0
			SDMDHDR(2, 3) =  1.D0
			SDMDHDR(2, 4) =  0.D0
			
			
			SDMDHDR(3, 1) = -1.D0
			SDMDHDR(3, 2) =  0.D0
			SDMDHDR(3, 3) =  0.D0
			SDMDHDR(3, 4) =  1.D0
	
		
		END SUBROUTINE C3DN4PELSF
			
			
		SUBROUTINE C3DN8PELSF(r, s, t, SFVH, SDMDHDR)
	
			IMPLICIT NONE
			
			REAL(KIND = 8), INTENT(IN) :: r
			REAL(KIND = 8), INTENT(IN) :: s
			REAL(KIND = 8), INTENT(IN) :: t
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: SFVH
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SDMDHDR 
			
			SFVH(1) = -((r - 1.D0)*(s + 1.D0)*(t + 1.D0))/8.D0
			SFVH(2) =  ((r - 1.D0)*(s - 1.D0)*(t + 1.D0))/8.D0
			SFVH(3) = -((r - 1.D0)*(s - 1.D0)*(t - 1.D0))/8.D0
			SFVH(4) =  ((r - 1.D0)*(s + 1.D0)*(t - 1.D0))/8.D0
			SFVH(5) =  ((r + 1.D0)*(s + 1.D0)*(t + 1.D0))/8.D0
			SFVH(6) = -((r + 1.D0)*(s - 1.D0)*(t + 1.D0))/8.D0
			SFVH(7) =  ((r + 1.D0)*(s - 1.D0)*(t - 1.D0))/8.D0
			SFVH(8) = -((r + 1.D0)*(s + 1.D0)*(t - 1.D0))/8.D0
			
			
			SDMDHDR(1, 1) = -((s + 1.D0)*(t + 1.D0))/8.D0
			SDMDHDR(1, 2) =  ((s - 1.D0)*(t + 1.D0))/8.D0
			SDMDHDR(1, 3) = -((s - 1.D0)*(t - 1.D0))/8.D0
			SDMDHDR(1, 4) =  ((s + 1.D0)*(t - 1.D0))/8.D0
			SDMDHDR(1, 5) =  ((s + 1.D0)*(t + 1.D0))/8.D0
			SDMDHDR(1, 6) = -((s - 1.D0)*(t + 1.D0))/8.D0
			SDMDHDR(1, 7) =  ((s - 1.D0)*(t - 1.D0))/8.D0
			SDMDHDR(1, 8) = -((s + 1.D0)*(t - 1.D0))/8.D0
			
			
			SDMDHDR(2, 1) = -((r - 1.D0)*(t + 1.D0))/8.D0
			SDMDHDR(2, 2) =  ((r - 1.D0)*(t + 1.D0))/8.D0
			SDMDHDR(2, 3) = -((r - 1.D0)*(t - 1.D0))/8.D0
			SDMDHDR(2, 4) =  ((r - 1.D0)*(t - 1.D0))/8.D0
			SDMDHDR(2, 5) =  ((r + 1.D0)*(t + 1.D0))/8.D0
			SDMDHDR(2, 6) = -((r + 1.D0)*(t + 1.D0))/8.D0
			SDMDHDR(2, 7) =  ((r + 1.D0)*(t - 1.D0))/8.D0
			SDMDHDR(2, 8) = -((r + 1.D0)*(t - 1.D0))/8.D0
			
			
			SDMDHDR(3, 1) = -((r - 1.D0)*(s + 1.D0))/8.D0
			SDMDHDR(3, 2) =  ((r - 1.D0)*(s - 1.D0))/8.D0
			SDMDHDR(3, 3) = -((r - 1.D0)*(s - 1.D0))/8.D0
			SDMDHDR(3, 4) =  ((r - 1.D0)*(s + 1.D0))/8.D0
			SDMDHDR(3, 5) =  ((r + 1.D0)*(s + 1.D0))/8.D0
			SDMDHDR(3, 6) = -((r + 1.D0)*(s - 1.D0))/8.D0
			SDMDHDR(3, 7) =  ((r + 1.D0)*(s - 1.D0))/8.D0
			SDMDHDR(3, 8) = -((r + 1.D0)*(s + 1.D0))/8.D0
	
		
		END SUBROUTINE C3DN8PELSF
	
	
		SUBROUTINE C3DN20PELSF(r, s, t, SFVH, SDMDHDR)
	
			IMPLICIT NONE
			
			REAL(KIND = 8), INTENT(IN) :: r
			REAL(KIND = 8), INTENT(IN) :: s
			REAL(KIND = 8), INTENT(IN) :: t
			
			REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: SFVH
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SDMDHDR
			
			
			SFVH(1) =  (r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(t + 1.D0)*(r - s - t + 2.D0)
			SFVH(2) = -(r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(t + 1.D0)*(r + s - t + 2.D0)
			SFVH(3) =  (r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(t - 1.D0)*(r + s + t + 2.D0)
			SFVH(4) = -(r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(t - 1.D0)*(r - s + t + 2.D0)
			SFVH(5) =  (r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(t + 1.D0)*(r + s + t - 2.D0)
			SFVH(6) = -(r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(t + 1.D0)*(r - s + t - 2.D0)
			SFVH(7) = -(r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(t - 1.D0)*(s - r + t + 2.D0)
			SFVH(8) = -(r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(t - 1.D0)*(r + s - t - 2.D0)
			SFVH(9) = (r/4.D0 - 1.D0/4.D0)*(s**2 - 1.D0)*(t + 1.D0)
			SFVH(10) = -(r/4.D0 - 1.D0/4.D0)*(t**2 - 1.D0)*(s - 1.D0)
			SFVH(11) = -(r/4.D0 - 1.D0/4.D0)*(s**2 - 1.D0)*(t - 1.D0)
			SFVH(12) =  (r/4.D0 - 1.D0/4.D0)*(t**2 - 1.D0)*(s + 1.D0)
			SFVH(13) = -(r/4.D0 + 1.D0/4.D0)*(s**2 - 1.D0)*(t + 1.D0)
			SFVH(14) =  (r/4.D0 + 1.D0/4.D0)*(t**2 - 1.D0)*(s - 1.D0)
			SFVH(15) =  (r/4.D0 + 1.D0/4.D0)*(s**2 - 1.D0)*(t - 1.D0)
			SFVH(16) = -(r/4.D0 + 1.D0/4.D0)*(t**2 - 1.D0)*(s + 1.D0)
			SFVH(17) = -((r**2)/4.D0 - 1.D0/4.D0)*(s + 1.D0)*(t + 1.D0)
			SFVH(18) =  ((r**2)/4.D0 - 1.D0/4.D0)*(s - 1.D0)*(t + 1.D0)
			SFVH(19) = -((r**2)/4.D0 - 1.D0/4.D0)*(s - 1.D0)*(t - 1.D0)
			SFVH(20) =  ((r**2)/4.D0 - 1.D0/4.D0)*(s + 1.D0)*(t - 1.D0)
			
			
			SDMDHDR(1, 1) =   (r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(t + 1.D0) + ((s + 1.D0)*(t + 1.D0)*(r - s - t + 2.D0))/8.D0
			SDMDHDR(1, 2) =	- ((s - 1.D0)*(t + 1.D0)*(r + s - t + 2.D0))/8.D0 - (r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(t + 1.D0)
			SDMDHDR(1, 3) =	  (r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(t - 1.D0) + ((s - 1.D0)*(t - 1.D0)*(r + s + t + 2.D0))/8.D0
			SDMDHDR(1, 4) =	- ((s + 1.D0)*(t - 1.D0)*(r - s + t + 2.D0))/8.D0 - (r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(t - 1.D0)
			SDMDHDR(1, 5) =	  (r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(t + 1.D0) + ((s + 1.D0)*(t + 1.D0)*(r + s + t - 2.D0))/8.D0
			SDMDHDR(1, 6) =	- ((s - 1.D0)*(t + 1.D0)*(r - s + t - 2.D0))/8.D0 - (r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(t + 1.D0)
			SDMDHDR(1, 7) =	  (r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(t - 1.D0) - ((s - 1.D0)*(t - 1.D0)*(s - r + t + 2.D0))/8.D0
			SDMDHDR(1, 8) =	- ((s + 1.D0)*(t - 1.D0)*(r + s - t - 2.D0))/8.D0 - (r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(t - 1.D0)
			SDMDHDR(1, 9) =   ((s**2 - 1.D0)*(t + 1.D0))/4.D0
			SDMDHDR(1, 10) = -((t**2 - 1.D0)*(s - 1.D0))/4.D0
			SDMDHDR(1, 11) = -((s**2 - 1.D0)*(t - 1.D0))/4.D0
			SDMDHDR(1, 12) =  ((t**2 - 1.D0)*(s + 1.D0))/4.D0
			SDMDHDR(1, 13) = -((s**2 - 1.D0)*(t + 1.D0))/4.D0
			SDMDHDR(1, 14) =  ((t**2 - 1.D0)*(s - 1.D0))/4.D0
			SDMDHDR(1, 15) =  ((s**2 - 1.D0)*(t - 1.D0))/4.D0
			SDMDHDR(1, 16) = -((t**2 - 1.D0)*(s + 1.D0))/4.D0
			SDMDHDR(1, 17) = -(r*(s + 1.D0)*(t + 1.D0))/2.D0
			SDMDHDR(1, 18) =  (r*(s - 1.D0)*(t + 1.D0))/2.D0
			SDMDHDR(1, 19) = -(r*(s - 1.D0)*(t - 1.D0))/2.D0
			SDMDHDR(1, 20) =  (r*(s + 1.D0)*(t - 1.D0))/2.D0
			
			
			SDMDHDR(2, 1) =   (r/8.D0 - 1.D0/8.D0)*(t + 1.D0)*(r - s - t + 2.D0) - (r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(t + 1.D0)
			SDMDHDR(2, 2) = - (r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(t + 1.D0) - (r/8.D0 - 1.D0/8.D0)*(t + 1.D0)*(r + s - t + 2.D0)
			SDMDHDR(2, 3) =   (r/8.D0 - 1.D0/8.D0)*(t - 1.D0)*(r + s + t + 2.D0) + (r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(t - 1.D0)
			SDMDHDR(2, 4) =   (r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(t - 1.D0) - (r/8.D0 - 1.D0/8.D0)*(t - 1.D0)*(r - s + t + 2.D0)
			SDMDHDR(2, 5) =   (r/8.D0 + 1.D0/8.D0)*(t + 1.D0)*(r + s + t - 2.D0) + (r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(t + 1.D0)
			SDMDHDR(2, 6) =   (r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(t + 1.D0) - (r/8.D0 + 1.D0/8.D0)*(t + 1.D0)*(r - s + t - 2.D0)
			SDMDHDR(2, 7) = - (r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(t - 1.D0) - (r/8.D0 + 1.D0/8.D0)*(t - 1.D0)*(s - r + t + 2.D0)
			SDMDHDR(2, 8) = - (r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(t - 1.D0) - (r/8.D0 + 1.D0/8.D0)*(t - 1.D0)*(r + s - t - 2.D0)
			SDMDHDR(2, 9) =    2.D0*s*(r/4.D0 - 1.D0/4.D0)*(t + 1.D0)
			SDMDHDR(2, 10) =  -(r/4.D0 - 1.D0/4.D0)*(t**2 - 1.D0)
			SDMDHDR(2, 11) =  -2.D0*s*(r/4.D0 - 1.D0/4.D0)*(t - 1.D0)
			SDMDHDR(2, 12) =   (r/4.D0 - 1.D0/4.D0)*(t**2 - 1.D0)
			SDMDHDR(2, 13) =  -2.D0*s*(r/4.D0 + 1.D0/4.D0)*(t + 1.D0)
			SDMDHDR(2, 14) =   (r/4.D0 + 1.D0/4.D0)*(t**2 - 1.D0)
			SDMDHDR(2, 15) =  2.D0*s*(r/4.D0 + 1.D0/4.D0)*(t - 1.D0)
			SDMDHDR(2, 16) =  -(r/4.D0 + 1.D0/4.D0)*(t**2 - 1.D0)
			SDMDHDR(2, 17) =  -((r**2)/4.D0 - 1.D0/4.D0)*(t + 1.D0)
			SDMDHDR(2, 18) =   ((r**2)/4.D0 - 1.D0/4.D0)*(t + 1.D0)
			SDMDHDR(2, 19) =  -((r**2)/4.D0 - 1.D0/4.D0)*(t - 1.D0)
			SDMDHDR(2, 20) =   ((r**2)/4.D0 - 1.D0/4.D0)*(t - 1.D0)
			
			
			
			SDMDHDR(3, 1) =   (r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(r - s - t + 2.D0) - (r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(t + 1.D0)
			SDMDHDR(3, 2) =   (r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(t + 1.D0) - (r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(r + s - t + 2.D0)
			SDMDHDR(3, 3) =   (r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(r + s + t + 2.D0) + (r/8.D0 - 1.D0/8.D0)*(s - 1.D0)*(t - 1.D0)
			SDMDHDR(3, 4) = - (r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(t - 1.D0) - (r/8.D0 - 1.D0/8.D0)*(s + 1.D0)*(r - s + t + 2.D0)
			SDMDHDR(3, 5) =   (r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(r + s + t - 2.D0) + (r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(t + 1.D0)
			SDMDHDR(3, 6) = - (r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(t + 1.D0) - (r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(r - s + t - 2.D0)
			SDMDHDR(3, 7) = - (r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(t - 1.D0) - (r/8.D0 + 1.D0/8.D0)*(s - 1.D0)*(s - r + t + 2.D0)
			SDMDHDR(3, 8) =   (r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(t - 1.D0) - (r/8.D0 + 1.D0/8.D0)*(s + 1.D0)*(r + s - t - 2.D0)
			SDMDHDR(3, 9) =   (r/4.D0 - 1.D0/4.D0)*(s**2 - 1.D0)
			SDMDHDR(3, 10) = -2.D0*t*(r/4.D0 - 1.D0/4.D0)*(s - 1.D0)
			SDMDHDR(3, 11) = -(r/4.D0 - 1.D0/4.D0)*(s**2 - 1.D0)
			SDMDHDR(3, 12) =  2.D0*t*(r/4.D0 - 1.D0/4.D0)*(s + 1.D0)
			SDMDHDR(3, 13) = -(r/4.D0 + 1.D0/4.D0)*(s**2 - 1.D0)
			SDMDHDR(3, 14) =  2.D0*t*(r/4.D0 + 1.D0/4.D0)*(s - 1.D0)
			SDMDHDR(3, 15) =  (r/4.D0 + 1.D0/4.D0)*(s**2 - 1.D0)
			SDMDHDR(3, 16) = -2.D0*t*(r/4.D0 + 1.D0/4.D0)*(s + 1.D0)
			SDMDHDR(3, 17) = -((r**2)/4.D0 - 1.D0/4.D0)*(s + 1.D0)
			SDMDHDR(3, 18) =  ((r**2)/4.D0 - 1.D0/4.D0)*(s - 1.D0)
			SDMDHDR(3, 19) = -((r**2)/4.D0 - 1.D0/4.D0)*(s - 1.D0)
			SDMDHDR(3, 20) =  ((r**2)/4.D0 - 1.D0/4.D0)*(s + 1.D0)

	
		END SUBROUTINE C3DN20PELSF
		
		
		SUBROUTINE C3DN10PELSF(r, s, t, SFVH, SDMDHDR)
		
		
		IMPLICIT NONE
			
		REAL(KIND = 8), INTENT(IN) :: r
		REAL(KIND = 8), INTENT(IN) :: s
		REAL(KIND = 8), INTENT(IN) :: t
			
		REAL(KIND = 8), DIMENSION(:), INTENT(INOUT) :: SFVH
		REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SDMDHDR
		
		
		SFVH(1) = (r + s + t - 1.D0)*(2.D0*r + 2.D0*s + 2.D0*t - 1.D0)
        SFVH(2) = r*(2.D0*r - 1.D0)
        SFVH(3) = s*(2.D0*s - 1.D0)
        SFVH(4) = t*(2.D0*t - 1.D0)
        SFVH(5) = -4.D0*r*(r + s + t - 1.D0)
        SFVH(6) = 4.D0*r*s
        SFVH(7) = -4.D0*s*(r + s + t - 1.D0)
        SFVH(8) = -4.D0*t*(r + s + t - 1.D0)
        SFVH(9) = 4.D0*r*t
        SFVH(10) = 4.D0*s*t

		SDMDHDR(1, 1) = 4.D0*r + 4.D0*s + 4.D0*t - 3.D0
        SDMDHDR(1, 2) = 4.D0*r - 1.D0
        SDMDHDR(1, 3) = 0.D0
        SDMDHDR(1, 4) = 0.D0
        SDMDHDR(1, 5) = 4.D0 - 4.D0*s - 4.D0*t - 8.D0*r
        SDMDHDR(1, 6) = 4.D0*s
        SDMDHDR(1, 7) = -4.D0*s
        SDMDHDR(1, 8) = -4.D0*t
        SDMDHDR(1, 9) = 4.D0*t
        SDMDHDR(1, 10) = 0.D0
		
		SDMDHDR(2, 1) = 4.D0*r + 4.D0*s + 4.D0*t - 3.D0
        SDMDHDR(2, 2) = 0.D0
        SDMDHDR(2, 3) = 4.D0*s - 1.D0
        SDMDHDR(2, 4) = 0.D0
        SDMDHDR(2, 5) = -4.D0*r
        SDMDHDR(2, 6) = 4.D0*r
        SDMDHDR(2, 7) = 4.D0 - 8.D0*s - 4.D0*t - 4.D0*r
        SDMDHDR(2, 8) = -4.D0*t
        SDMDHDR(2, 9) = 0.D0
        SDMDHDR(2, 10) = 4.D0*t
		
		SDMDHDR(3, 1) = 4.D0*r + 4.D0*s + 4.D0*t - 3.D0
        SDMDHDR(3, 2) = 0.D0
        SDMDHDR(3, 3) = 0.D0
        SDMDHDR(3, 4) = 4.D0*t - 1.D0
        SDMDHDR(3, 5) = -4.D0*r
        SDMDHDR(3, 6) = 0.D0
        SDMDHDR(3, 7) = -4.D0*s
        SDMDHDR(3, 8) = 4.D0 - 4.D0*s - 8.D0*t - 4.D0*r
        SDMDHDR(3, 9) = 4.D0*r
        SDMDHDR(3, 10) = 4.D0*s
		
		
		END SUBROUTINE C3DN10PELSF
		
		
		SUBROUTINE C3DGPTOND(GBDM, ELND, ELGP, SFMGPTOND)
		
			IMPLICIT NONE
			
			INTEGER, INTENT(IN) :: GBDM, ELND, ELGP
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SFMGPTOND
			
			IF(GBDM == 3) THEN
			
				CALL C3DN8GPTOND(GBDM, ELND, ELGP, SFMGPTOND)
			
			ELSE
			
				IF(ELND == 4) THEN
				
					CALL C2DN4GPTOND(GBDM, ELND, ELGP, SFMGPTOND)
					
				ELSE
				
					! This is for reduce integration (4 Gauss points and 8 node)
					CALL C2DN8GPTOND(GBDM, ELND, ELGP, SFMGPTOND)
				
				END IF
			
			END IF
		
		
		END SUBROUTINE C3DGPTOND
		
		
		
		SUBROUTINE C3DN8GPTOND(GBDM, ELND, ELGP, SFMGPTOND)
		
			IMPLICIT NONE 
			
			INTEGER, INTENT(IN) :: GBDM, ELND, ELGP
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SFMGPTOND
			
			INTEGER :: IND
			REAL(KIND = 8) :: r, s, t, DSQRT3
			REAL(KIND = 8), DIMENSION(:, :), ALLOCATABLE :: PELMCO
			
			! {NDV} = [SFMGPTOND]{GPV}
			! ORDER IN SFMGPTOND OF (RI, SI, TI) IS ACCORDING TO THE SIGN OF GAUSS POINTS
			! ORDER IN NDV IS ACCORDING TO THE SIGN OF NODES
		
			
			ALLOCATE(PELMCO(GBDM, ELND))
		
			PELMCO(:, 1) = [-1.D0,  1.D0,  1.D0]
			PELMCO(:, 2) = [-1.D0, -1.D0,  1.D0]
			PELMCO(:, 3) = [-1.D0, -1.D0, -1.D0]
			PELMCO(:, 4) = [-1.D0,  1.D0, -1.D0]
			PELMCO(:, 5) = [ 1.D0,  1.D0,  1.D0]
			PELMCO(:, 6) = [ 1.D0, -1.D0,  1.D0]
			PELMCO(:, 7) = [ 1.D0, -1.D0, -1.D0]
			PELMCO(:, 8) = [ 1.D0,  1.D0, -1.D0]
		
		
			DSQRT3 = DSQRT(3.D0)
			
			DO IND = 1, ELND
		
				r = DSQRT3*PELMCO(1, IND)
				s = DSQRT3*PELMCO(2, IND)
				t = DSQRT3*PELMCO(3, IND)
		
				SFMGPTOND(IND, 4) = -((r - 1.D0)*(s - 1.D0)*(t - 1.D0))/8.D0
				SFMGPTOND(IND, 2) =  ((r - 1.D0)*(s - 1.D0)*(t + 1.D0))/8.D0
				SFMGPTOND(IND, 3) =  ((r - 1.D0)*(s + 1.D0)*(t - 1.D0))/8.D0
				SFMGPTOND(IND, 1) = -((r - 1.D0)*(s + 1.D0)*(t + 1.D0))/8.D0
				SFMGPTOND(IND, 8) =  ((r + 1.D0)*(s - 1.D0)*(t - 1.D0))/8.D0
				SFMGPTOND(IND, 6) = -((r + 1.D0)*(s - 1.D0)*(t + 1.D0))/8.D0
				SFMGPTOND(IND, 7) = -((r + 1.D0)*(s + 1.D0)*(t - 1.D0))/8.D0
				SFMGPTOND(IND, 5) =  ((r + 1.D0)*(s + 1.D0)*(t + 1.D0))/8.D0
			
			END DO
		
		
			DEALLOCATE(PELMCO)
		
		
		END SUBROUTINE C3DN8GPTOND
		
		
		SUBROUTINE C2DN4GPTOND(GBDM, ELND, ELGP, SFMGPTOND)
		
			IMPLICIT NONE 
			
			INTEGER, INTENT(IN) :: GBDM, ELND, ELGP
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SFMGPTOND
			
			INTEGER :: IND
			REAL(KIND = 8) :: r, s, DSQRT3
			REAL(KIND = 8), DIMENSION(GBDM, ELND) :: PELMCO
			
			PELMCO(:, 1) = [-1.D0, -1.D0]
			PELMCO(:, 2) = [ 1.D0, -1.D0]
			PELMCO(:, 3) = [ 1.D0,  1.D0]
			PELMCO(:, 4) = [-1.D0,  1.D0]
			
			DSQRT3 = DSQRT(3.D0)
			
			DO IND = 1, ELND
    
				r = DSQRT3*PELMCO(1, IND)
				s = DSQRT3*PELMCO(2, IND)
    
				SFMGPTOND(IND, 1) =  ((r - 1.D0)*(s - 1.D0))/4.D0
				SFMGPTOND(IND, 2) = -((r + 1.D0)*(s - 1.D0))/4.D0
				SFMGPTOND(IND, 3) = -((r - 1.D0)*(s + 1.D0))/4.D0
				SFMGPTOND(IND, 4) =  ((r + 1.D0)*(s + 1.D0))/4.D0
    
			END DO
		
		
		END SUBROUTINE C2DN4GPTOND
		
		
		SUBROUTINE C2DN8GPTOND(GBDM, ELND, ELGP, SFMGPTOND)
		
			IMPLICIT NONE 
			
			INTEGER, INTENT(IN) :: GBDM, ELND, ELGP
			
			REAL(KIND = 8), DIMENSION(:, :), INTENT(INOUT) :: SFMGPTOND
			
			INTEGER :: IND
			REAL(KIND = 8) :: r, s, DSQRT3
			REAL(KIND = 8), DIMENSION(GBDM, ELND) :: PELMCO
			
			PELMCO(:, 1) = [-1.D0, -1.D0]
			PELMCO(:, 2) = [ 1.D0, -1.D0]
			PELMCO(:, 3) = [ 1.D0,  1.D0]
			PELMCO(:, 4) = [-1.D0,  1.D0]
			PELMCO(:, 5) = [ 0.D0, -1.D0]
			PELMCO(:, 6) = [ 1.D0,  0.D0]
			PELMCO(:, 7) = [ 0.D0,  1.D0]
			PELMCO(:, 8) = [-1.D0,  0.D0]
			
			DSQRT3 = DSQRT(3.D0)
			
			DO IND = 1, ELND
    
				r = DSQRT3*PELMCO(1, IND)
				s = DSQRT3*PELMCO(2, IND)
    
				SFMGPTOND(IND, 1) =  ((r - 1.D0)*(s - 1.D0))/4.D0
				SFMGPTOND(IND, 2) = -((r + 1.D0)*(s - 1.D0))/4.D0
				SFMGPTOND(IND, 3) = -((r - 1.D0)*(s + 1.D0))/4.D0
				SFMGPTOND(IND, 4) =  ((r + 1.D0)*(s + 1.D0))/4.D0
    
			END DO
		
		
		END SUBROUTINE C2DN8GPTOND
	
	
	END MODULE C3DGPCOWTSF