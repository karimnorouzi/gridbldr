!----------------------------------------------------------------------
subroutine set_first_line 
    use gb 
	implicit none     
    
	integer :: i, j, node1, node2, ncount, ntest, keep_node
	integer :: ifil, my_imenutwo
	real(dr) :: x1, y1, x2, y2, dwork, dkeep, dtest, tleng, dx, dy, cleng
	real :: val, sval, eval
	real :: v_lin

	do i=1,maxint 
        nlist(i)=0 
    enddo 
     
    !     Get connections
    call node_connections 

    abort=.false. 
    call pick_node(node1) 
    if(abort) return 
    
	call draw_node(node1,blue,sn_sz) 
    call pick_node(node2) 
    if(abort) then 
        if(check(node(node1),chosen)) then 
            call draw_node(node1,yellow,sn_sz) 
        else 
            call draw_node(node1,pale_grey,sn_sz) 
        endif 
        return 
    endif 
    call draw_node(node2,blue,sn_sz) 
     
    x1=x(node1) 
    y1=y(node1) 
    x2=x(node2) 
    y2=y(node2) 
    dwork=sqrt((x1-x2)**2+(y1-y2)**2) 
     
    !     Loop over nodes connected to node1
    ncount=1 
    nlist(ncount)=node1 
	do
		dkeep=1.e20 
		do j=1,nicon(node1) 
			ntest=icon(node1,j) 
			dtest=sqrt((x(ntest)-x2)**2+(y(ntest)-y2)**2) 
			if(dtest.lt.dkeep) then 
				keep_node=ntest 
				dkeep=dtest 
			endif 
		end do 
     
		call set(node(keep_node),chosen) 
		node1=keep_node 
		ncount=ncount+1 
		nlist(ncount)=node1 
		if(node1 == node2) exit 
	end do
     
    write(66,*) 'Nodes affected: ',ncount 
    nnlist=ncount 
     
    call IGrMoveTo(sngl(x(nlist(1))),sngl(y(nlist(1)))) 
    do j=1,nnlist 
        call IGrLineTo(sngl(x(nlist(j))),sngl(y(nlist(j)))) 
    enddo 
    if(.not. yesno('Correct nodes? ',1)) then 
        do j=1,nnlist 
            if(check(node(nlist(j)),chosen)) then 
                call draw_node(nlist(j),yellow,sn_sz) 
            else 
                call draw_node(nlist(j),pale_grey,sn_sz) 
            endif 
        enddo 
        return 
    endif 

    ifil=my_IMenuTwo  & 
    ('Uniform','Variable','Spatially distribute how? ',1,1) 

    !     Compute the boundary length for variable bc's linear interp
    if(ifil.eq.2) then 
        tleng=0.0 
        do i=2,nnlist 
            dx=x(nlist(i))-x(nlist(i-1)) 
            dy=y(nlist(i))-y(nlist(i-1)) 
            tleng=tleng+sqrt(dx**2+dy**2) 
        end do 
    endif 
    !
    if(ifil.eq.1) then 
        val=bc_1(nlist(1)) 
        call get_value('Uniform 1st-type value? ',val,frmt(nfrmt_ft)) 
        do i=1,nnlist 
            nd=nlist(i) 
            call set(node(nd),b_1st_type) 
            call clear(node(nd),b_2nd_type) 
            call clear(node(nd),b_3rd_type) 
            bc_1(nd)=val 
        end do 
    else 
        sval=bc_1(nlist(1)) 
        eval=bc_1(nlist(nnlist)) 
        call get_value('Start 1st-type value? ',sval,frmt(nfrmt_ft)) 
        call get_value('End 1st-type value? ',eval,frmt(nfrmt_ft)) 
        cleng=0.0 
        do i=1,nnlist-1 
            nd=nlist(i) 
            call set(node(nd),b_1st_type) 
            call clear(node(nd),b_2nd_type) 
            call clear(node(nd),b_3rd_type) 
            bc_1(nd)=v_lin(0.0,tleng,sval,eval,cleng) 
            dx=x(nlist(i))-x(nlist(i+1)) 
            dy=y(nlist(i))-y(nlist(i+1)) 
            cleng=cleng+sqrt(dx**2+dy**2) 
        end do 
        call set(node(nlist(nnlist)),b_1st_type) 
        call clear(node(nlist(nnlist)),b_2nd_type) 
        call clear(node(nlist(nnlist)),b_3rd_type) 
        bc_1(nlist(nnlist))=eval 
    endif 

!    write(99,*) 'node list ', nnlist 
!    do i=1,nnlist 
!        write(99,*)nlist(i) 
!    enddo 

end subroutine set_first_line                                                       
