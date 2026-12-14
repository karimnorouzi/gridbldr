 
!----------------------------------------------------------------------
subroutine elength1_input 
    use gb 
	implicit none

    external elength1_form_chk 

	integer :: kexit

    abort=.false. 
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,50,11) 
    call IFormLoad('w',formdir(:frmlen)//'elength1.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(505,eleng,frmt(nfrmt_gen)) 
    call IFormPutReal(501,stretch,frmt(nfrmt_gen)) 
    call IFormPutInteger(502,ndrop) 
    call IFormShow 
    ifinit = 505 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,elength1_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('elength.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
        call IFormGetReal(505,eleng) 
        call IFormGetReal(501,stretch) 
        call IFormGetInteger(502,ndrop) 
        call IWinClose(1) 
			exit
		end select
	end do

end subroutine elength1_input                                                       
!----------------------------------------------------------------------
subroutine elength1_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
	real :: elength_f, stretch_factor_f
	integer :: ndrop_rate_f

    select case (ifield)
	case (505)  
        call IFormGetReal(505,elength_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutDouble(505,(xmax-xmin)/25.,frmt(nfrmt_gen)) 
        else if(elength_f.le.0.) then 
            call warn_wait('Element length <= 0 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutDouble(505,(xmax-xmin)/25.,frmt(nfrmt_gen)) 
        endif 
    case (501)  
        call IFormGetReal(501,stretch_factor_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,2.0,frmt(nfrmt_gen)) 
        else if(stretch_factor_f.le.0.) then 
            call warn_wait('Stretch factor <= 0 ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,2.0,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetInteger(502,ndrop_rate_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutInteger(502,1) 
        else if(ndrop_rate_f.le.0.) then 
            call warn_wait('Node drop rate <= 0 ... will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutInteger(502,1) 
        endif 
    end select 

	if((xmax-xmin)/elength_f.gt.100.0) then 
		call warn_wait('CAUTION: X element length is small') 
	endif 

end subroutine elength1_form_chk                                                    
!----------------------------------------------------------------------
subroutine elength2_input 
    use gb 
	implicit none

    external elength2_form_chk 
	integer :: kexit

    abort=.false. 
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,50,13) 
    call IFormLoad('w',formdir(:frmlen)//'elength2.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(505,eleng,frmt(nfrmt_gen)) 
    call IFormPutReal(503,y_eleng,frmt(nfrmt_gen)) 
    call IFormPutReal(501,stretch,frmt(nfrmt_gen)) 
    call IFormPutInteger(502,ndrop) 
    call IFormShow 
    ifinit = 505 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,elength2_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('elength.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
			call IFormGetReal(505,eleng) 
			call IFormGetReal(503,y_eleng) 
			call IFormGetReal(501,stretch) 
			call IFormGetInteger(502,ndrop) 
			call IWinClose(1) 
			exit
		end select
	end do

end subroutine elength2_input                                                       
!----------------------------------------------------------------------
subroutine elength2_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
	real :: elength_f, y_elength_f, stretch_factor_f
	integer :: ndrop_rate_f

    select case (ifield)
	case (505)  
        call IFormGetReal(505,elength_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutDouble(505,(xmax-xmin)/25.,frmt(nfrmt_gen)) 
        else if(elength_f.le.0.) then 
            call warn_wait('Element length <= 0 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutDouble(505,(xmax-xmin)/25.,frmt(nfrmt_gen)) 
		end if
    case (503)  
        call IFormGetReal(505,y_elength_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutDouble(503,(xmax-xmin)/25.,frmt(nfrmt_gen)) 
        else if(y_elength_f.le.0.) then 
            call warn_wait('Element length <= 0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutDouble(503,(xmax-xmin)/25.,frmt(nfrmt_gen)) 
		end if
    case (501) 
        call IFormGetReal(501,stretch_factor_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,2.0,frmt(nfrmt_gen)) 
        else if(stretch_factor_f.le.0.) then 
            call warn_wait('Stretch factor <= 0 ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,2.0,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetInteger(502,ndrop_rate_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutInteger(502,1) 
        else if(ndrop_rate_f.le.0.) then 
            call warn_wait('Node drop rate <= 0 ... will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutInteger(502,1) 
        endif 
    end select 

	if((xmax-xmin)/elength_f.gt.100.0) then 
		call warn_wait('CAUTION: X element length is small') 
	endif 
	if((ymax-ymin)/y_elength_f.gt.100.0) then 
		call warn_wait('CAUTION: Y element length is small') 
	endif 

end subroutine elength2_form_chk                                                    
