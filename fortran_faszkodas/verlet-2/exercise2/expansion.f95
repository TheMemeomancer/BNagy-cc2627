MODULE Expansion
  IMPLICIT NONE
  USE kinds, only: wp => dp
  
  PUBLIC :: LJpot
  CONTAINS
   SUBROUTINE LJpot (p,sig,eps,coor,fnext)
  !outer variables   
    INTEGER, INTENT(IN) :: p
    REAL (KIND=wp), INTENT(IN) :: sig, eps, r, r7, r13
    REAL (KIND=wp), DIMENSION (:,:), INTENT(IN) :: coor
    REAL (KIND=wp), DIMENSION (:,:), INTENT(OUT) :: fnext
  !inner variables
    INTEGER :: j,k
    REAL (KIND=wp) :: dx,dy,dz,r,r7,r13
  !r calculation 
    DO j=1,p-1
      Do k=j+1,p
      dx = coor(j,1)-coor(k,1)
      dy = coor(j,2)-coor(k,2)
      dz = coor(j,3)-coor(k,3)

      r = SQRT(dx**2+dy**2+dz**2)
      r7 = r**7
      r13 = r**13
  !derivative of LJ pot
      fnext(j,1) = fnext(j,1) + (24*eps*((2*(sig**12)/r13)-(sig**6/r7)))*(dx/r)
      fnext(j,2) = fnext(j,2) + (24*eps*((2*(sig**12)/r13)-(sig**6/r7)))*(dy/r)
      fnext(j,3) = fnext(j,3) + (24*eps*((2*(sig**12)/r13)-(sig**6/r7)))*(dz/r)

      fnext(k,1) = fnext(k,1) - (24*eps*((2*(sig**12)/r13)-(sig**6/r7)))*(dx/r)
      fnext(k,2) = fnext(k,2) - (24*eps*((2*(sig**12)/r13)-(sig**6/r7)))*(dy/r)
      fnext(k,3) = fnext(k,3) - (24*eps*((2*(sig**12)/r13)-(sig**6/r7)))*(dz/r)    
      END DO
    END DO
   ENDSUBROUTINE LJpot


END MODULE      