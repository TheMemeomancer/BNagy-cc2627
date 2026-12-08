PROGRAM IOarray
    USE Expansion 
    USE kinds, only: wp => dp
        IMPLICIT NONE
  !variables
        INTEGER,PARAMETER :: wp = selected_real_kind (p=13,r=300)
        !REAL (KIND=wp):: m,Fx,Fy,Fz !mass(kg) Fxyz(kg m s-2) 
        INTEGER :: k,l,j,    nk,p  !docycle(s),    # of steps,# of particles 
        REAL (KIND=wp):: dt !(time of one step(s)) 
        REAL (KIND=wp):: sig, eps   !LJ pot parameteres
        !REAL (KIND=wp):: 

        REAL (KIND=wp), DIMENSION (:,:), ALLOCATABLE :: mass 
        REAL (KIND=wp), DIMENSION (:,:), ALLOCATABLE :: coor
        REAL (KIND=wp), DIMENSION (:,:), ALLOCATABLE :: velo
        REAL (KIND=wp), DIMENSION (:,:), ALLOCATABLE :: Fxyz
        REAL (KIND=wp), DIMENSION (:,:), ALLOCATABLE :: Fnext

  !input
 
        OPEN (unit=11, FILE="input.txt", STATUS="old", ACTION="read")
        READ (UNIT=11, FMT=*) nk, dt  
        READ (UNIT=11, FMT=*) sig, eps
        READ (UNIT=11, FMT=*) p
     
       ALLOCATE (mass(p,1))     
       ALLOCATE (coor(p,3))
       ALLOCATE (velo(p,3))
       ALLOCATE (Fxyz(p,3))
       ALLOCATE (Fnext(p,3))

   DO l=1,p                                                            
      READ (UNIT=11, FMT=*) mass(l,1), coor(l,1:3), velo(l,1:3) !was the old matrix l = (/m,x,y,z,Vx,Vy,Vz,Fx,Fy,Fz/)
      Fxyz(l,:) = (/0,0,0/)  
   ENDDO

  CLOSE(11)
      
   !math  
   DO j=1,p
    DO k=1,nk                              
     coor(j,:) = coor(j,1:3)+(dt*velo(j,:))+((dt**2.0)*(Fxyz(j,:)/(2.0*mass(j,1))))
      
     !Fnext(j,1:3) = Fxyz(j,:)
     CALL LJpot (p,sig,eps,coor,Fnext)
     velo(j,:) = velo(j,:)+((dt/2*mass(j,1))*(Fxyz(j,:)*Fnext(j,1:3)))
     
 
    ENDDO 
   ENDDO  
     
  OPEN (unit=12, FILE="output.txt", STATUS="replace", ACTION="write")
    WRITE (UNIT=12,FMT=*) "m              | x            y               z            | Vx             Vy               Vz            |"
     DO l=1,p  
      WRITE (UNIT=12, FMT=*) "  "
      WRITE (UNIT=12, FMT='(*(G12.4))')mass(l,1),"|",coor(l,:),"|",velo(l,:),"|" 
     ENDDO
  CLOSE(12)    

  DEALLOCATE ( coor, mass, velo, Fxyz,  Fnext ) 
ENDPROGRAM
