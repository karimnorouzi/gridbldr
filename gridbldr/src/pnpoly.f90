! These routines  are patterned after [Franklin, 2000]
logical function in_area(iarea,px,py)  
	use gb
	implicit none   
				 
	integer :: i, iarea, cn, n
	real(dr) :: px,py, vt

    cn = 0	! the crossing number counter

	do i=0,nbn(iarea)-1                                                        
       if (((y(bn(iarea,i)) <= py) .and. (y(bn(iarea,i+1)) > py))   & ! an upward crossing
        .or.  ((y(bn(iarea,i)) > py) .and. (y(bn(iarea,i+1)) <= py)))  then ! a downward crossing
            ! compute the actual edge-ray intersect x-coordinate
            vt = (py - y(bn(iarea,i))) / (y(bn(iarea,i+1)) - y(bn(iarea,i)))
            if (px < x(bn(iarea,i)) + vt * (x(bn(iarea,i+1)) - x(bn(iarea,i)))) then ! px < intersect
                cn=cn+1   ! a valid crossing of y=P.y right of P.x
			endif
		end if
	end do

	n=mod(cn,2)
    if(n==1) then
		in_area=.true.
	else
		in_area=.false.
	endif			

end function in_area                                                               
!------------------------------------------------------------------------------------------------------
logical function in_ob(px,py)  
	use gb
	implicit none   
				 
	integer :: i, cn, n
	real(dr) :: px,py, vt

    cn = 0	! the crossing number counter

	do i=0,onbn-1                                                        
       if (((y(obn(i)) <= py) .and. (y(obn(i+1)) > py))   & ! an upward crossing
        .or.  ((y(obn(i)) > py) .and. (y(obn(i+1)) <= py)))  then ! a downward crossing
            ! compute the actual edge-ray intersect x-coordinate
            vt = (py - y(obn(i))) / (y(obn(i+1)) - y(obn(i)))
            if (px < x(obn(i)) + vt * (x(obn(i+1)) - x(obn(i)))) then ! px < intersect
                cn=cn+1   ! a valid crossing of y=P.y right of P.x
			endif
		end if
	end do

	n=mod(cn,2)
    if(n==1) then
		in_ob=.true.
	else
		in_ob=.false.
	endif			

end function in_ob                                                               

!------------------------------------------------------------------------------------------------------
logical function in_poly(npoly,polyx,polyy,px,py)  
	use gb
	implicit none   
				 
	integer :: i, cn, n, npoly
	real(dr) :: px,py, vt
	real(dr) :: polyx(npoly),polyy(npoly)

    cn = 0	! the crossing number counter

	do i=1,npoly-1                                                        
       if ((polyy(i) <= py .and. polyy(i+1) > py)   & ! an upward crossing
        .or.  (polyy(i) > py .and. polyy(i+1) <= py))  then ! a downward crossing
            ! compute the actual edge-ray intersect x-coordinate
            vt = (py - polyy(i)) / (polyy(i+1) - polyy(i))
            if (px < polyx(i) + vt * (polyx(i+1) - polyx(i))) then ! px < intersect
                cn=cn+1   ! a valid crossing of y=P.y right of P.x
			endif
		end if
	end do

	n=mod(cn,2)
    if(n==1) then
		in_poly=.true.
	else
		in_poly=.false.
	endif			

end function in_poly                                                               
!------------------------------------------------------------------------------------------------------
logical function intersect_polyline(npoly,polyx,polyy,px1,py1,px2,py2)  
	use gb
	implicit none   
				 
	integer :: i, npoly
	real(dr) :: px1,py1,px2,py2
	real(dr) :: polyx(npoly),polyy(npoly)
	real(dr) :: del, del2, rseg, rcut

	intersect_polyline=.false.

	do i=1,npoly-1
		!
		!  The following 6 lines determine if the two segments intersect
		del=(polyx(i)-polyx(i+1))*(py2-py1)-(polyy(i)-polyy(i+1))*(px2-px1)
		del2=(px1-px2)*(polyy(i+1)-polyy(i))-(py1-py2)*(polyx(i+1)-polyx(i))
		if (abs(del).gt.0.0 .and. abs(del2).gt.0.0) then
			rseg=1.-((py2-py1)*(px2-polyx(i+1))-(px2-px1)*(py2-polyy(i+1)))/del
			rcut=1.-((polyy(i+1)-polyy(i))*(polyx(i+1)-px2)-(polyx(i+1)-polyx(i))*(polyy(i+1)-py2))/del2
			if (rseg.ge.0.0  .AND. rseg.le.1.0 .AND. rcut.ge.0.0 .AND. rcut.le.1.0)    then
				intersect_polyline=.true.
			endif
		endif
	end do

end function intersect_polyline                                                               
