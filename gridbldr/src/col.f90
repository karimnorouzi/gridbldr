!----------------------------------------------------------------------
subroutine read_tecplot_colormap 
    use gb 
	implicit none

	integer :: i, len, n_con_point, neq, np1, np2, jcol, nred, ngrn, nblu
	real :: frac

    character*8 old_prefix 
    character*80 line,keep 
    integer oflen 
    real cmapfrac(25),r(25),g(25),b(25) 
    character*50 entdir 
    character*1 ds 

    !     save current directory
    call IOsDirName(curdir) 
    entdir=curdir 
    ds=char(InfoOpSystem(6)) 
     
    len=IActualLength(rootdir) 
    call IOsDirChange(rootdir(:len)//ds//'cmaps') 
    call IOsDirName(curdir) 
     
     
    !     This routine reads a Tecplot colormap .MAP file and redefines the
    !     colours from 16 to 223
     
    !     Save the current prefix and length
    old_prefix=cur_prefix 
    oflen=flen 
    ext='.map' 
    call get_oldfile 
    if(abort) then 
        cur_prefix=old_prefix 
        flen=oflen 
        return 
    endif 
     
    n_con_point=0 
    call message(' Reading '//cur_prefix(:flen)//  & 
    '.MAP...Please wait ') 
    open(8,file=cur_prefix(:flen)//'.map',form='formatted') 

	do 
		read(8,'(a)',iostat=status) line 
		if(status /= 0) exit 

		if(index(line,'CONTROLPOINT').gt.0) then 
			n_con_point=n_con_point+1 
			read(8,'(a)') line 
			read(8,'(a)') line 
			neq=index(line,'=')+1 
			write(keep,'(a)') line(neq:) 
			read(keep,'(f20.0)') cmapfrac(n_con_point) 
			read(8,'(a)') line 
			read(8,'(a)') line 
			read(8,'(a)') line 
			neq=index(line,'=')+1 
			write(keep,'(a)') line(neq:) 
			read(keep,*) r(n_con_point) 
			read(8,'(a)') line 
			neq=index(line,'=')+1 
			write(keep,'(a)') line(neq:) 
			read(keep,*) g(n_con_point) 
			read(8,'(a)') line 
			neq=index(line,'=')+1 
			write(keep,'(a)') line(neq:) 
			read(keep,*) b(n_con_point) 
		endif 
    end do
     
    np1=16 
    np2=207 
    do jcol=np1,np2 
        frac=1.0-real(np2-jcol)/real(np2-np1) 
        do i=1,n_con_point-1 
            if(frac.ge.cmapfrac(i) .and. frac .le. cmapfrac(i+1)) then 
                nred=r(i+1)-(cmapfrac(i+1)-frac)/(cmapfrac(i+1)-cmapfrac(i))  & 
                *(r(i+1)-r(i)) 
                ngrn=g(i+1)-(cmapfrac(i+1)-frac)/(cmapfrac(i+1)-cmapfrac(i))  & 
                *(g(i+1)-g(i)) 
                nblu=b(i+1)-(cmapfrac(i+1)-frac)/(cmapfrac(i+1)-cmapfrac(i))  & 
                *(b(i+1)-b(i)) 
                call IGrPaletteRGB(jcol,nred,ngrn,nblu) ! colour
            endif 
        enddo 
    enddo 
     
    close(8) 
    call IWinClose(1) 
    cur_prefix=old_prefix 
    flen=oflen 
    call IOsDirChange(entdir) 

end subroutine read_tecplot_colormap                                                
!----------------------------------------------------------------------
subroutine set_colours 
    use gb 
	implicit none

    call my_default_palette 
     
    bg_flipped=.false. 
    ncol_el=13 
    ncol_nd=14 
    ncol_ndnm=5 
    ncol_elnm=1 
    ncol_segnm=9 
    ncol_ovr=3 
    ncol_tit=15 
    ncol_vec=15 
    ncol_vecn=15 
    ncol_xax=15 
    ncol_xaxl=15 
    ncol_yax=15 
    ncol_yaxl=15 
    ncol_cntr=15 
    ncol_cbar=15 
    ncol_fbar=15 
    ncol_comp=15 
    ncol_date=15 
    ncol_ob=15 
    ncol_ab=15 
    ncol_fldn=15 
    ncol_fldm=15 
    ncol_fldv=15 
    ncol_net1=15 
    ncol_net2=15 
    ncol_pname=15 
    ncol_ename=15 
    !
    if(InfoHardware(10).eq.10 .or. InfoHardware(10).eq.453  & 
    .or. InfoHardware(10).eq.454) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
        !                                                        ! colour
        NCOLR  = InfoGrScreen(30) ! # colours, current display
        ICSTEP = 256/NCOLR ! increment for pallette
        if(ncolr.eq.256) then 
            !          if(InfoHardware(10).eq.10) call IGrPaletteRGB(15,255,255,255)
            npal_s=16 
            npal_e=207 
            pale_grey=14 
            dark_grey=13 
        else if(ncolr.eq.16) then 
            npal_s=16 
            npal_e=207 
            pale_grey=14 
            dark_grey=13 
        endif 
        npal_size=abs(npal_s-npal_e)/icstep+1 
        black=0 
        red=2 
        yellow=4 
        green=6 
        cyan=48 
        blue=10 
        white=15 
        blk='bla' 
        wht='whi' 
        grn='grn' 
        blu='blu' ! 'mag'
        s_red='red' 
        ylw='yel' ! 'grn'
    endif 

end subroutine set_colours                                                          
!----------------------------------------------------------------------
subroutine my_default_palette 
    use gb 
	implicit none

	integer :: i, conpoints, n_con_point, np1, np2, jcol, nred, ngrn, nblu 
	integer :: ng1, ng2, icol, ngrey
	real :: frac

    real cmapfrac(5),r(5),g(5),b(5) 
     
    !     Colours 0 to 15 are standard
    call IGrPaletteRGB(0 ,0  ,0  ,0  ) ! black
    call IGrPaletteRGB(1 ,255,0  ,0  ) ! light red
    call IGrPaletteRGB(2 ,191,0  ,0  ) ! dark red
    call IGrPaletteRGB(3 ,255,255,0  ) ! light yellow
    call IGrPaletteRGB(4 ,191,191,0  ) ! dark yellow
    call IGrPaletteRGB(5 ,0  ,255,0  ) ! light green
    call IGrPaletteRGB(6 ,0  ,191,0  ) ! dark green
    call IGrPaletteRGB(7 ,0  ,255,255) ! light cyan
    call IGrPaletteRGB(8 ,0  ,191,191) ! dark cyan
    call IGrPaletteRGB(9 ,0  ,0  ,255) ! light blue
    call IGrPaletteRGB(10,0  ,0  ,191) ! dark blue
    call IGrPaletteRGB(11,255,0  ,255) ! light magenta
    call IGrPaletteRGB(12,191,0  ,191) ! dark magenta
    call IGrPaletteRGB(13,128,128,128) ! dark grey
    call IGrPaletteRGB(14,191,191,191) ! light grey
    call IGrPaletteRGB(15,255,255,255) ! white
     
    !     Colours 16 to 207 are Tecplot small rainbow by default
    conpoints=5 
    CMAPFRAC(1) = 0.0 
    R(1) = 0. 
    G(1) = 0. 
    B(1) = 255. 
    CMAPFRAC(2) = 0.25 
    R(2) = 0. 
    G(2) = 255. 
    B(2) = 255. 
    CMAPFRAC(3) = 0.50 
    R(3) = 0. 
    G(3) = 255. 
    B(3) = 0. 
    CMAPFRAC(4) = 0.75 
    R(4) = 255. 
    G(4) = 255. 
    B(4) = 0. 
    CMAPFRAC(5) = 1.00 
    R(5) = 255. 
    G(5) = 0. 
    B(5) = 0. 
     
    n_con_point=5 
    np1=16 
    np2=207 
    do jcol=np1,np2 
        frac=1.0-real(np2-jcol)/real(np2-np1) 
        do i=1,n_con_point-1 
            if(frac.ge.cmapfrac(i) .and. frac .le. cmapfrac(i+1)) then 
                nred=r(i+1)-(cmapfrac(i+1)-frac)/(cmapfrac(i+1)-cmapfrac(i))  & 
                *(r(i+1)-r(i)) 
                ngrn=g(i+1)-(cmapfrac(i+1)-frac)/(cmapfrac(i+1)-cmapfrac(i))  & 
                *(g(i+1)-g(i)) 
                nblu=b(i+1)-(cmapfrac(i+1)-frac)/(cmapfrac(i+1)-cmapfrac(i))  & 
                *(b(i+1)-b(i)) 
                call IGrPaletteRGB(jcol,nred,ngrn,nblu) ! colour
            endif 
        enddo 
    enddo 
     
    !     Colours 208 to 255 are greyscale white to black
    ng1=208 
    ng2=255 
    do icol=ng1,ng2 
        ngrey=int(real(ng2-icol)/real(ng2-ng1)*255) 
        call IGrPaletteRGB(icol,ngrey,ngrey,ngrey) ! greyscale
    enddo 

end subroutine my_default_palette                                                   
!----------------------------------------------------------------------
subroutine colours_menu 
    use gb 
	implicit none

	integer :: iopt
	character(21) :: option_list(25)
	option_list=(/	'Area boundaries',&
					'Colour bar', &
					'Company', &
					'Contours', & 
					'Date', &
					'Field data marker', &
					'Field data name',  & 
					'Field data value', &
					'Fill bar', &
					'Element', &
					'Element numbers',  & 
					'Element property name', &
					'Nodes', &
					'Node numbers',  & 
					'Node property name', &
					'Outer boundary', &
					'Overlays', &
					'Titles',  & 
					'Vectors', &
					'Vector name', &
					'Xaxis', &
					'Xaxis label', &
					'Yaxis',  & 
					'Yaxis label', &
					'Segment numbers' &
					/) 
     
    call IGrAreaClear 
    call IGrUnits(-3.,-3.,18.,19.) 
    call draw_palette2 

	iopt=1
	do
		call vmenu_general(option_list,25,itoolx,itooly,'Colours','ent_col.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call pick_colour('Area boundaries',ncol_ab) 
		case (2) 
			call pick_colour('Colour bar ',ncol_cbar) 
		case (3) 
			call pick_colour('Company',ncol_comp) 
		case (4) 
			call pick_colour('Contours',ncol_cntr) 
		case (5) 
			call pick_colour('Date',ncol_date) 
		case (6) 
			call pick_colour('Field data marker',ncol_fldm) 
		case (7) 
			call pick_colour('Field data name',ncol_fldn) 
		case (8) 
			call pick_colour('Field data value',ncol_fldv) 
		case (9) 
			call pick_colour('Fill bar ',ncol_fbar) 
		case (10) 
			call pick_colour('Elements',ncol_el) 
		case (11) 
			call pick_colour('Element numbers',ncol_elnm) 
		case (12) 
			call pick_colour('Element property name',ncol_ename) 
		case (13) 
			call pick_colour('Nodes',ncol_nd) 
		case (14) 
			call pick_colour('Node numbers',ncol_ndnm) 
		case (15) 
			call pick_colour('Node property name',ncol_pname) 
		case (16) 
			call pick_colour('Outer boundary',ncol_ob) 
		case (17) 
			call pick_colour('Overlay',ncol_ovr) 
		case (18) 
			call pick_colour('Titles',ncol_tit) 
		case (19) 
			call pick_colour('Vectors',ncol_vec) 
		case (20) 
			call pick_colour('Vector name',ncol_vecn) 
		case (21) 
			call pick_colour('Xaxis',ncol_xax) 
		case (22) 
			call pick_colour('Xaxis label',ncol_xaxl) 
		case (23) 
			call pick_colour('Yaxis',ncol_yax) 
		case (24) 
			call pick_colour('Yaxis label',ncol_yaxl) 
		case (25) 
			call pick_colour('Segment numbers',ncol_segnm) 
		end select
		call IGrAreaClear 
		ioldop=iopt 
    end do  

    call IWinClose(1) 
    !if(have_grid) then 
        call screen_scale 
        call do_screen_plot 
    !endif 

end subroutine colours_menu                                                         
!----------------------------------------------------------------------
subroutine draw_palette2 
    use gb 
	implicit none

	integer :: i
	real :: xpc, ypc

    call IMouseCursorHide 
    do  i=0,255,icstep                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
        xpc=mod(i,16) 
        ypc=int(i/16) 
        call IGrColourN(i) 
        call IGrFillPattern(4,0,0) 
        call IGrRectangle(xpc+.15,ypc+.15,xpc+.85,ypc+.85) 
        call IGrFillPattern(0,0,0) 
    end do 
    call IMouseCursorShow 

end subroutine draw_palette2                                                        
!----------------------------------------------------------------------
subroutine pick_colour(prompt,ncol) 
    use gb 
	implicit none

	integer :: ncol
	real :: xpc, ypc

    character*(*) prompt 
    logical :: right 
    real(dr) xm,ym 
    !
    call IGrColourN(white) 
    call IGrCharJustify('c') 
    call IGrCharSize(1.5,1.5) 
    call IGrCharOut(8.,17.,prompt) 
    !
    xpc=mod(ncol,16) 
    ypc=int(ncol/16) 
    call IGrRectangle(xpc,ypc,xpc+1.,ypc+1.) 
    call IGrColourN(ncol) 
    call IGrRectangle(xpc+.15,ypc+.15,xpc+.85,ypc+.85) 

    call mouse_read(xm,ym,right,'col_pick.mse') 
    if(right) return 
    
	if(xm.lt.0. .or. xm.gt.16) return 
    if(ym.lt.0. .or. ym.gt.16) return 

    call IMouseCursorHide 
    call IGrColourN(black) 
    call IGrRectangle(xpc,ypc,xpc+1.,ypc+1.) 
    call IGrCharOut(8.,17.,prompt) 
    call IGrColourN(ncol) 
    call IGrRectangle(xpc+.15,ypc+.15,xpc+.85,ypc+.85) 
    ncol=int(ym)*16+int(xm) 
    call IMouseCursorshow 

end subroutine pick_colour                                                          
!----------------------------------------------------------------------
subroutine col_num(cmin,cmax,ncol_total) 
    use gb 
	implicit none

	integer :: i, ncol_total, npro, mod_npro
	real :: cmax, cmin, pint

    if(ncol_total.gt.npal_size) ncol_total=npal_size 
     
    if(ncol_total.gt.1) then 
        colint=(cmax-cmin)/(ncol_total) 
        pint=real((npal_e-npal_s))/real(ncol_total-1) 
    else 
        colint=cmax-cmin 
        pint=real(npal_size) 
    endif 
     
    cm(1)=npal_s 
    col_cntr(1)=cmin 
    if(ncol_total.gt.1) then 
        if(ncol_total.gt.2) then 
            do  i=2,ncol_total-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
                npro=nint((i-1)*pint) 
                mod_npro=mod(npro,icstep) 
                if(mod_npro.gt.8) then 
                    cm(i)=npal_s+npro+icstep-mod_npro 
                else 
                    cm(i)=npal_s+npro-mod_npro 
                endif 
                col_cntr(i)=col_cntr(i-1)+colint 
            end do 
        endif 
        cm(ncol_total)=npal_e 
        i=ncol_total 
        col_cntr(ncol_total)=col_cntr(ncol_total-1)+colint 
    endif 
    col_cntr(ncol_total+1)=col_cntr(ncol_total)+colint 

end subroutine col_num                                                              
!----------------------------------------------------------------------
subroutine plot_cbar(cmin,cmax,cint,ncol_total) 
    use gb 
	implicit none


	integer :: j, ncol_total     
	real :: cmax, cmin, cint, cur_y, dy, cntr, cntr_int

    call col_num(cmin,cmax,int((cmax-cmin)/cint)) 
     
    !  Colour bar
    call IGrFillPattern(4,0,0) 
    cur_y=ycbar_min 
    dy=(ycbar_max-ycbar_min)/(int((cmax-cmin)/cint)) 
    do j=1,int((cmax-cmin)/cint)
		call IGrColourN(cm(j)) 
		call IGrRectangle(xcbar_min,cur_y,xcbar_max,cur_y+dy) 
		cur_y=cur_y+dy 
	end do     
    
	call IGrColourN(ncol_cbar) 
    call IGrCharJustify('l') 
    call IGrFillPattern(0,0,0) 
    call IGrRectangle(xcbar_min,ycbar_min,xcbar_max,ycbar_max) 
     
     
    ! temporarily consider ncol_total to be number of contour labels on bar
    cur_y=ycbar_min 
    dy=(ycbar_max-ycbar_min)/ncol_total 
     
    cntr=cmin 
    cntr_int=(cmax-cmin)/ncol_total 
     
     
    do cur_y=ycbar_min,ycbar_max,dy
		call IGrMoveTo(xcbar_min,cur_y) 
		call IGrLineTo(xcbar_max,cur_y) 
		call plabel(cntr,cbartl_x,cur_y,nfrmt_cbar,cbarl_sz,ncol_cbar) 
		cntr=cntr+cntr_int 
	end do
    call plabel(cmax,cbartl_x,ycbar_max,nfrmt_cbar,cbarl_sz,  & 
    ncol_cbar) 

end subroutine plot_cbar                                                            
!----------------------------------------------------------------------
subroutine plot_cline(cmin,cmax,cint,ncol_total) 
    use gb 
	implicit none

	integer :: j, ncol_total     
	real :: cmax, cmin, cint, cur_y, dy, cntr, cntr_int
     
    call col_num(cmin,cmax,max(1,int((cmax-cmin)/cint))) 
     
    ! Coloured contour line legand
     
    call IGrColourN(ncol_cbar) 
    call IGrCharJustify('l') 
    call IGrFillPattern(0,0,0) 
    !call IGrRectangle(xcbar_min,ycbar_min,xcbar_max,ycbar_max)
     
    cur_y=ycbar_min 
    dy=(ycbar_max-ycbar_min)/(int((cmax-cmin)/cint)) 
    do j=1,int((cmax-cmin)/cint)+1  
		call IGrColourN(cm(j)) 
		call IGrmoveto(xcbar_min,cur_y) 
		call IGrlineto(xcbar_max,cur_y) 
		cur_y=cur_y+dy 
	end do
     
    ! temporarily consider ncol_total to be number of contour labels on bar
    dy=(ycbar_max-ycbar_min)/ncol_total 
     
    cntr=cmin 
    cntr_int=(cmax-cmin)/ncol_total 
     
     
    do cur_y=ycbar_min,ycbar_max,dy  
		call plabel(cntr,cbartl_x,cur_y,nfrmt_cbar,cbarl_sz,ncol_cbar) 
		cntr=cntr+cntr_int 
	end do
    call plabel(cmax,cbartl_x,ycbar_max,nfrmt_cbar,cbarl_sz,  & 
    ncol_cbar) 

end subroutine plot_cline                                                           
!----------------------------------------------------------------------
subroutine plot_palette 
    use gb 
	implicit none

	integer :: i
	real :: xpc, xpinc, ypc, ypinc
    character*3 str 
    !
    call IMouseCursorHide 
    call IGrAreaClear 
    call IGrFillPattern(4,0,0) 
    call IGrCharJustify('c') 
    call IGrUnits(-5.,0.,18.,18.) 
    xpc=0. 
    xpinc=1.0 
    ypc=1. 
    ypinc=1.0 
    do  i=0,255,icstep                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
        call IGrColourN(i) 
        call IGrRectangle(xpc,ypc,xpc+xpinc,ypc+ypinc) 
        if(i.gt.0 .and. i.lt.240) then 
            call IGrColourN(0) 
        else 
            call IGrColourN(15) 
        endif 
        write(str,'(i3)') i 
        call IGrCharOut(xpc+.5*xpinc,ypc+.5*ypinc,str) 
        xpc=xpc+xpinc 
        if(abs(xpc-16.).lt.1.e-3) then 
            ypc=ypc+ypinc 
            xpc=0. 
        endif 
    end do 
    call plot_cpal 
    call IMouseCursorShow 

end subroutine plot_palette                                                         
!----------------------------------------------------------------------
subroutine def_palette 
    use gb 
	implicit none

	integer :: ntmp

	integer :: iopt
	character(12) :: option_list(4)
	option_list=(/	'Manual', &
					'Reverse', &
					'Greyscale', &
					'Tecplot .MAP' &
					/) 

    call plot_palette 
    
	iopt=1
	do
		call vmenu_general(option_list,4,itoolx,itooly,'Colourmap','colour.mnu',iopt) 
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			nval_min=0 
			nval_max=255 
			call get_nvalue('Palette start? ',npal_s) 
			call get_nvalue('Palette end? ',npal_e) 
		case (2) 
			ntmp=npal_e 
			npal_e=npal_s 
			npal_s=ntmp 
		case (3) 
			npal_s=210 
			npal_e=252 
		case (4) 
			call read_tecplot_colormap 
			call plot_palette 
		end select
	    call plot_cpal 
    end do  

    call IGrAreaClear 
    if(have_grid) then 
        call screen_scale 
        call do_screen_plot 
    endif 

end subroutine def_palette                                                          
!----------------------------------------------------------------------
subroutine plot_cpal 
    use gb 
	implicit none

	integer :: j
	real :: cur_y, dy
    character*3 str 
    !
    npal_size=abs(npal_s-npal_e)/icstep+1 
    if(ncol_tot.gt.npal_size) ncol_tot=npal_size 
    if(npal_s.lt.npal_e) then 
        npal_inc=icstep 
    else 
        npal_inc=-icstep 
    endif 

    !  Colour bar
    call IGrFillPattern(4,0,0) 
    call IGrColourN(black) 
    call IGrRectangle(16.2,0.0,17.2,20.0) 
    cur_y=1. 
    dy=(14.)/(npal_size) 
    call IGrColourN(white) 
    write(str,'(i3)') npal_s 
    call IGrCharOut(16.7,.5,str) 
    do  j=npal_s,npal_e,npal_inc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        call IGrColourN(j) 
        call IGrRectangle(16.2,cur_y,17.2,cur_y+dy) 
        cur_y=cur_y+dy 
    end do 
    call IGrColourN(white) 
    write(str,'(i3)') npal_e 
    call IGrCharOut(16.7,15.5,str) 

end subroutine plot_cpal                                                            
!----------------------------------------------------------------------
subroutine set_fill_params(prop,np,ncf_calc,isort) 
    use gb 
	implicit none

	integer :: i, j, ncf_calc, np, isort

    real prop(ne)  ! fred automatic array
    logical found 
    !
    !     ncf_calc is the number of bins needed to group all values
    !     cbin contains the bin number that the value falls in
    !     vbin contains the bin number value
    !     nbin contains the number of values in the bin
    !     min_freq is the
    !
    call message('Calculating fill parameters...please wait') 
    !
    i=1 
    ncf_calc=1 
    vbin(1)=prop(1) 
    cbin(1)=1 
    nbin(1)=1 
    do  i=2,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        found=.false. 
        do j=1,ncf_calc
			if(abs(prop(i)-vbin(j)).lt.1.e-37) then 
				found=.true. 
				cbin(i)=j 
				nbin(j)=nbin(j)+1 
				exit
			endif 
		end do
        if(.not. found) then 
            ncf_calc=ncf_calc+1 
            vbin(ncf_calc)=prop(i) 
            cbin(i)=ncf_calc 
            nbin(ncf_calc)=1 
        endif 
    end do 

    if(isort.eq.2) then 
        call sort_by_size_small(np,ncf_calc) 
    else if(isort.eq.3) then 
        call sort_by_size_large(np,ncf_calc) 
    else 
        call sort_by_freq(np,ncf_calc) 
    endif 

    call IWinClose(1) 

end subroutine set_fill_params                                                      
!----------------------------------------------------------------------
subroutine sort_by_freq(np,ncf_calc) 
    use gb 
	implicit none

	integer :: i, j, ncf_calc, np

    integer nas(ne),nbin_d(ne),cbin_d(ne)  ! fred automatic array
    real vbin_d(ne) 

    !     Write sorted dummy arrays
    if(ncf_calc.gt.1) then 
        call indexx2(ncf_calc,nbin,nas,ne) 
        do  i=1,ncf_calc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            nbin_d(i)=nbin(nas(ncf_calc-i+1)) 
            vbin_d(i)=vbin(nas(ncf_calc-i+1)) 
            do  j=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
                if(cbin(j).eq.nas(ncf_calc-i+1)) then 
                    cbin_d(j)=i 
                endif 
            end do 
        end do 

        !       Copy back into old arrays
        do  i=1,ncf_calc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            nbin(i)=nbin_d(i) 
            vbin(i)=vbin_d(i) 
        end do 
        do  j=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
            cbin(j)=cbin_d(j) 
        end do 
    endif 

end subroutine sort_by_freq                                                         
!----------------------------------------------------------------------
subroutine sort_by_size_small(np,ncf_calc) 
    use gb 
	implicit none

	integer :: i, j, ncf_calc, np

    integer nas(ne),nbin_d(ne),cbin_d(ne) ! fred automatic array
    real vbin_d(ne) ! fred automatic array

    !     Write sorted dummy arrays
    if(ncf_calc.gt.1) then 
        call indexx(ncf_calc,vbin,nas,ne) 
        do  i=1,ncf_calc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            nbin_d(i)=nbin(nas(i)) 
            vbin_d(i)=vbin(nas(i)) 
            do  j=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
                if(cbin(j).eq.nas(i)) then 
                    cbin_d(j)=i 
                endif 
            end do 
        end do 

        !       Copy back into old arrays
        do  i=1,ncf_calc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            nbin(i)=nbin_d(i) 
            vbin(i)=vbin_d(i) 
        end do 
        do  j=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
            cbin(j)=cbin_d(j) 
        end do 
    endif 

end subroutine sort_by_size_small                                                   
!----------------------------------------------------------------------
subroutine sort_by_size_large(np,ncf_calc) 
    use gb 
	implicit none

	integer :: i, j, ncf_calc, np

    integer nas(ne),nbin_d(ne),cbin_d(ne)  ! fred automatic array
    real vbin_d(ne)  ! fred automatic array

    !     Write sorted dummy arrays
    if(ncf_calc.gt.1) then 
        call indexx(ncf_calc,vbin,nas,ne) 
        do  i=1,ncf_calc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            nbin_d(i)=nbin(nas(ncf_calc-i+1)) 
            vbin_d(i)=vbin(nas(ncf_calc-i+1)) 
            do  j=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
                if(cbin(j).eq.nas(ncf_calc-i+1)) then 
                    cbin_d(j)=i 
                endif 
            end do 
        end do 

        !       Copy back into old arrays
        do  i=1,ncf_calc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            nbin(i)=nbin_d(i) 
            vbin(i)=vbin_d(i) 
        end do 
        do  j=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
            cbin(j)=cbin_d(j) 
        end do 
    endif 

end subroutine sort_by_size_large                                                   
!----------------------------------------------------------------------
subroutine fill_params(prop,np,ncf_calc,ncf_req,isort) 
    use gb 
	implicit none

	integer :: i, j, k, ncf_calc, np, isort, isort_old, ncf_req, ibin
	integer :: kexit

	integer, parameter :: mv_bar=36
	integer, parameter :: mv_tic=37
	integer, parameter :: sz_bar=38

    real prop(ne) ! fred automatic array
    character*30 binnam(ne),tline  ! fred automatic array
    external fill_form_chk 
    character*7 str 
    !
    call set_fill_params(prop,np,ncf_calc,isort) 
    if(ncf_req.eq.0) ncf_req=min(ncf_calc,maxcfill,npal_size) 

    isort_old=isort 
    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    do
		call IWinOpen(nwx,nwy,56,19) 
		call IFormLoad('w',formdir(:frmlen)//'fill.ifd',-1) 

		!     Display the form and set the initial default values and
		!     field to first one
		call IntegerToString(ncf_calc,str,'(i7)') 
		call IFormProtection(2,'U') 
		call IFormPutString(2,str) 
		call IFormProtection(2,'P') 
		call IntegerToString(np,str,'(i7)') 
		call IFormProtection(3,'U') 
		call IFormPutString(3,str) 
		call IFormProtection(3,'P') 
		call IFormPutInteger(501,ncf_req) 
		call IFormPutMenu(502,sort,3,isort) 
		call IFormPutInteger(503,min_freq) 
		call IFormPopUpMenu(502,3) 
		call IFormPutReal(504,fbarl_sz,frmt(nfrmt_gen)) 

		call IFormPutMenu(505,frmt,11,nfrmt_fbar) 
		call IFormPopUpMenu(505,11) 
		call IFormShow 
		ifinit = 501 

		!     Allow the user to edit the form
		do
			call IFormEditUser(ifinit,ifexit,fill_form_chk) 

			kexit=InfoInput(55) 
			
			select case (kexit)
			case (help)  
				call do_help('fill.edt') 
				ifinit = ifexit 
			
			case (escape)
				ifexit = 0 
				abort=.true. 
				call IWinClose(1) 
				return 
			
			case (mv_bar)
				call IWinClose(1) 
				call IFormGetInteger(501,ncf_req) 
				call IFormGetMenu(502,isort) 
				call IFormGetInteger(503,min_freq) 
				call IFormGetReal(504,fbarl_sz) 
				call IFormGetMenu(505,nfrmt_fbar) 
				
				call move_fbar(ncf_req) 
				
				call IWinClose(1) 
				exit 

			case (mv_tic)
				call IWinClose(1) 
				call IFormGetInteger(501,ncf_req) 
				call IFormGetMenu(502,isort) 
				call IFormGetInteger(503,min_freq) 
				call IFormGetReal(504,fbarl_sz) 
				call IFormGetMenu(505,nfrmt_fbar) 
				
				call move_fbartl(ncf_req) 
				
				call IWinClose(1) 
				exit 

			case (sz_bar)
				call IWinClose(1) 
				call IFormGetInteger(501,ncf_req) 
				call IFormGetMenu(502,isort) 
				call IFormGetInteger(503,min_freq) 
				call IFormGetReal(504,fbarl_sz) 
				call IFormGetMenu(505,nfrmt_fbar) 
				call size_fbar 

				call IWinClose(1) 
				exit 
         
			case default 
				call IWinClose(1) 
				call IFormGetInteger(501,ncf_req) 
				call IFormGetMenu(502,isort) 
				call IFormGetInteger(503,min_freq) 
				call IFormGetReal(504,fbarl_sz) 
				call IFormGetMenu(505,nfrmt_fbar) 

				if(isort.ne.isort_old) then 
					call set_fill_params(prop,np,ncf_calc,isort) 
				endif 

				!       Drop bins which have less than min_freq values
				i=1 
				do 
					if(nbin(i).lt.min_freq) then ! drop bin i
						if(i.lt.ncf_calc) then 
							do  j=i+1,ncf_calc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
								nbin(j-1)=nbin(j) 
								vbin(j-1)=vbin(j) 
							end do 
							do  k=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
								if(cbin(k).gt.i) then 
									cbin(k)=cbin(k)-1 
								else if(cbin(k).eq.i) then 
									cbin(k)=ncf_calc+1 
								endif 
							end do 
						endif 
						ncf_calc=ncf_calc-1 
					else 
						i=i+1 
					endif 
					if(i > ncf_calc) exit
				end do	 
         
				do  i=1,ncf_calc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
					write(binnam(i),'(2i7,f15.5)') i,nbin(i),vbin(i) 
					if(i.le.ncf_req) binnam(i)(1:1)='*' 
				end do 
         
				call menu_laf 
				call InMultiple('*') 
				tline='   BIN #  FREQUENCY    VALUE' 
				ibin=IMenuScroll(binnam,ncf_calc,nwx,nwy,tline,20,1,1) 
				ncf_req=0 
				do  i=1,ncf_calc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
					if(binnam(i)(1:1).eq.'*') then 
						ncf_req=ncf_req+1 
						nbin(i)=np 
					endif 
				end do 
				call InMultiple(' ') 
				return
			end select
		end do	 
	end do

end subroutine fill_params                                                          
!----------------------------------------------------------------------
subroutine fill_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield, iexitk
	integer :: ncf_req_f, min_freq_f
	real :: fbarl_sz_f

    select case (ifield)
	case (501) 
        call IFormGetInteger(501,ncf_req_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(ncf_req_f.lt.1) then 
            call warn_wait('Number of fills too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(ncf_req_f.gt.maxcfill) then 
            call warn_wait('Number of fills too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,maxcfill) 
        endif 
    case (503) 
        call IFormGetInteger(503,min_freq_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutInteger(501,1) 
        else if(min_freq_f.lt.0) then 
            call warn_wait('Minimum frequency too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        endif 
    case (504)  
        call IFormGetReal(504,fbarl_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,1.0,frmt(nfrmt_gen)) 
        else if(fbarl_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Fill bar label size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,.1,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine fill_form_chk                                                        
!----------------------------------------------------------------------
subroutine plot_fbar(nfill_tot) 
    use gb 
	implicit none

	integer :: j, nfill_tot
	real :: dy, cur_y

    call col_num(0.,1.,nfill_tot) 

    !  Legend
    call IGrCharJustify('l') 
    dy=(yfbar_max-yfbar_min)/nfill_tot 
    cur_y=yfbar_min 

    do j=1,nfill_tot 
		call IGrColourN(cm(j)) 
		call IGrFillPattern(4,0,0) 
		call IGrRectangle(xfbar_min,cur_y,  & 
		xfbar_max,cur_y+dy*0.8) 
		call IGrColourN(ncol_fbar) 
		call IGrFillPattern(0,0,0) 
		call IGrRectangle(xfbar_min,cur_y,  & 
		xfbar_max,cur_y+dy*0.8) 
		call plabel(vbin(j),fbartl_x,cur_y+dy*0.4,nfrmt_fbar,  & 
		fbarl_sz,ncol_fbar) 
		cur_y=cur_y+dy 
	end do

end subroutine plot_fbar                                                            
!----------------------------------------------------------------------
subroutine size_cbar 
    use gb 
	implicit none

	integer :: ncol_old

	real ::  x_diff, y_diff, xm, ym, xm2, ym2
     
	outer: do
		x_diff=0.0 
		y_diff=0.0 
		call IGrPlotMode('E') 
		call IGrColourN(yellow) 
		call IGrCharJustify('C') 
		call IGrFillPattern(0,0,0) 
		call IMouseCursorXYG(xcbar_min+(xcbar_max-xcbar_min)/2.,  & 
		ycbar_min+(ycbar_max-ycbar_min)/2.) 
		xm=InfoGraphics(5) 
		ym=InfoGraphics(6) 
		call IMouseCursorHide 
		call IGrRectangle(xcbar_min-x_diff,ycbar_min-y_diff,  & 
		xcbar_max+x_diff,ycbar_max+y_diff) 

		do 
			CALL InKeyEvent(KEY) 
			
			select case (key)
			
			case (f1_key) 
				call do_help('szobj.mse') 
			
			case (mouse_move)  
				call IMouseCursorHide 
				call IGrRectangle(xcbar_min-x_diff,ycbar_min-y_diff,  & 
				xcbar_max+x_diff,ycbar_max+y_diff) 
				xm2=InfoGraphics(5) 
				ym2=InfoGraphics(6) 
				x_diff=(xm2-xm) 
				y_diff=(ym2-ym) 
				call IMouseCursorHide 
				call IGrRectangle(xcbar_min-x_diff,ycbar_min-y_diff,  & 
				xcbar_max+x_diff,ycbar_max+y_diff) 
			
			case (left_mouse_down)  
				call IGrPlotMode('N') 
				ncol_old=ncol_cbar 
				ncol_cbar=black 
				call colour_bar_option 
				call IGrColourN(black) 
				call IGrFillPattern(4,0,0) 
				call IGrRectangle(xcbar_min,ycbar_min,xcbar_max,ycbar_max) 
				xcbar_min=xcbar_min-x_diff 
				xcbar_max=xcbar_max+x_diff 
				ycbar_min=ycbar_min-y_diff 
				ycbar_max=ycbar_max+y_diff 
				cbartl_x=cbartl_x+x_diff 
				ncol_cbar=ncol_old 
				call colour_bar_option 
				saved=.false. 
				cycle outer 
			
			case (right_mouse_down) 
				call IMouseCursorHide 
				call IGrRectangle(xcbar_min,ycbar_min,xcbar_max,ycbar_max) 
				call IGrPlotMode('N') 
				call colour_bar_option 
				exit outer
			
			case default
				call IGrRectangle(xcbar_min-x_diff,ycbar_min-y_diff,  & 
				xcbar_max+x_diff,ycbar_max+y_diff) 

			end select 
		end do 
	end do outer

end subroutine size_cbar                                                            
!----------------------------------------------------------------------
subroutine move_cbar 
    use gb 
	implicit none

	integer :: ncol_old
    logical :: right 
    real(dr) xm,ym,xm2,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xcbar_min+(xcbar_max-xcbar_min)/2.0 
		ym=ycbar_min+(ycbar_max-ycbar_min)/2.0 
     
		call IMouseCursorXYG(xcbar_min+(xcbar_max-xcbar_min)/2.0,  & 
		ycbar_min+(ycbar_max-ycbar_min)/2.0) 
		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if (right) return

		call IGrPlotMode('N') 
		ncol_old=ncol_cbar 
		ncol_cbar=black 
		call colour_bar_option 
		call IGrColourN(black) 
		call IGrFillPattern(4,0,0) 
		call IGrRectangle(xcbar_min,ycbar_min,xcbar_max,ycbar_max) 
		xcbar_min=xcbar_min+(xm2-xm) 
		ycbar_min=ycbar_min+(ym2-ym) 
		xcbar_max=xcbar_max+(xm2-xm) 
		ycbar_max=ycbar_max+(ym2-ym) 
		cbartl_x=cbartl_x+(xm2-xm) 
		ncol_cbar=ncol_old 
		call colour_bar_option 
		saved=.false. 
	end do

end subroutine move_cbar                                                            
!----------------------------------------------------------------------
subroutine move_cbartl 
    use gb 
	implicit none

    integer :: ncol_old
	logical :: right 
    real(dr) xm,ym,xm2

	do
		call IGrCharSize(.4,.4) 
		xm=cbartl_x 
		ym=ycbar_min 
     
		call IMouseCursorXYG(cbartl_x,ycbar_min) 

		call rubber_line_horiz(xm,ym,xm2,right,'nmove.mse') 
		if (right) return

		call IGrPlotMode('N') 
		ncol_old=ncol_cbar 
		ncol_cbar=black 
		call colour_bar_option 
		cbartl_x=cbartl_x+(xm2-xm) 
		ncol_cbar=ncol_old 
		call colour_bar_option 
		saved=.false. 
	end do

end subroutine move_cbartl                                                          
!----------------------------------------------------------------------
subroutine size_fbar 
    use gb 
	implicit none

	integer :: ncol_old
	real ::  x_diff, y_diff, xm, ym, xm2, ym2
     
	outer: do
		x_diff=0.0 
		y_diff=0.0 
		call IGrPlotMode('E') 
		call IGrColourN(yellow) 
		call IGrCharJustify('C') 
		call IGrFillPattern(0,0,0) 
		call IMouseCursorXYG(xfbar_min+(xfbar_max-xfbar_min)/2.,  & 
		yfbar_min+(yfbar_max-yfbar_min)/2.) 
		xm=InfoGraphics(5) 
		ym=InfoGraphics(6) 
		call IMouseCursorHide 
     
		call IGrRectangle(xfbar_min-x_diff,yfbar_min-y_diff,  & 
		xfbar_max+x_diff,yfbar_max+y_diff) 

		do 
			CALL InKeyEvent(KEY) 
			
			select case (key)
			
			case (f1_key) 
				call do_help('szobj.mse') 
			
			case (mouse_move)  
				call IMouseCursorHide 
				call IGrRectangle(xfbar_min-x_diff,yfbar_min-y_diff,  & 
				xfbar_max+x_diff,yfbar_max+y_diff) 
				xm2=InfoGraphics(5) 
				ym2=InfoGraphics(6) 
				x_diff=(xm2-xm) 
				y_diff=(ym2-ym) 
				call IMouseCursorHide 
				call IGrRectangle(xfbar_min-x_diff,yfbar_min-y_diff,  & 
				xfbar_max+x_diff,yfbar_max+y_diff) 

			case (left_mouse_down)  
				call IGrPlotMode('N') 
				ncol_old=ncol_fbar 
				ncol_fbar=black 
				call colour_bar_option 
				call IGrColourN(black) 
				call IGrFillPattern(4,0,0) 
				call IGrRectangle(xfbar_min,yfbar_min,xfbar_max,yfbar_max) 
				xfbar_min=xfbar_min-x_diff 
				xfbar_max=xfbar_max+x_diff 
				yfbar_min=yfbar_min-y_diff 
				yfbar_max=yfbar_max+y_diff 
				fbartl_x=fbartl_x+x_diff 
				ncol_fbar=ncol_old 
				call colour_bar_option 
				saved=.false. 
				cycle outer 

			case (right_mouse_down) 
				call IMouseCursorHide 
				call IGrRectangle(xfbar_min,yfbar_min,xfbar_max,yfbar_max) 
				call IGrPlotMode('N') 
				call colour_bar_option 
				exit outer
			
			case default
				call IGrRectangle(xfbar_min-x_diff,yfbar_min-y_diff,  & 
				xfbar_max+x_diff,yfbar_max+y_diff) 

			end select 
		end do
	end do outer

end subroutine size_fbar                                                            
!----------------------------------------------------------------------
subroutine move_fbar(ncf_req) 
    use gb 
	implicit none

	integer :: ncol_old, ncf_req
	real :: dy, cur_ymin,  cur_ymax
    logical :: right 
    real(dr) xm,ym,xm2,ym2 

	do
		call IGrCharSize(.4,.4) 
		xm=xfbar_min+(xfbar_max-xfbar_min)/2.0 
		ym=yfbar_min+(yfbar_max-yfbar_min)/2.0 
     
		dy=(yfbar_max-yfbar_min)/maxcfill 
		cur_ymin=yfbar_min+(yfbar_max-yfbar_min)/2.0-dy*ncf_req/2 
		cur_ymax=yfbar_min+(yfbar_max-yfbar_min)/2.0+dy*ncf_req/2 
     
		call IMouseCursorXYG(xfbar_min+(xfbar_max-xfbar_min)/2.0,  & 
		yfbar_min+(yfbar_max-yfbar_min)/2.0) 

		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if (right) return 

		call IGrPlotMode('N') 
		ncol_old=ncol_fbar 
		ncol_fbar=black 
		call colour_bar_option 
		call IGrColourN(black) 
		call IGrFillPattern(4,0,0) 
		call IGrRectangle(xfbar_min,cur_ymin,xfbar_max,cur_ymax) 
		xfbar_min=xfbar_min+(xm2-xm) 
		yfbar_min=yfbar_min+(ym2-ym) 
		xfbar_max=xfbar_max+(xm2-xm) 
		yfbar_max=yfbar_max+(ym2-ym) 
		fbartl_x=fbartl_x+(xm2-xm) 
		ncol_fbar=ncol_old 
		call colour_bar_option 
		saved=.false. 
    end do 

end subroutine move_fbar                                                            
!----------------------------------------------------------------------
subroutine move_fbartl(ncf_req) 
    use gb 
	implicit none

	integer :: ncol_old, ncf_req
	real :: dy

    logical :: right 
    real(dr) xm,ym,xm2

	do
		call IGrCharSize(.4,.4) 
		xm=fbartl_x 
		dy=(yfbar_max-yfbar_min)/maxcfill 
		ym=yfbar_min+(yfbar_max-yfbar_min)/2.0-dy*ncf_req/2 
     
		call IMouseCursorXYG(fbartl_x,  & 
		yfbar_min+(yfbar_max-yfbar_min)/2.0-dy*ncf_req/2) 

		call rubber_line_horiz(xm,ym,xm2,right,'nmove.mse') 
		if (right) return 

        call IGrPlotMode('N') 
        ncol_old=ncol_fbar 
        ncol_fbar=black 
        call colour_bar_option 
        fbartl_x=fbartl_x+(xm2-xm) 
        ncol_fbar=ncol_old 
        call colour_bar_option 
        saved=.false. 
    enddo 

end subroutine move_fbartl                                                          
!----------------------------------------------------------------------
subroutine set_cont_params(prop,np,cmin,cmax,cint,ncol_total) 
    use gb 
	implicit none

	integer :: i, np, ncol_total
	real :: cmin, cmax, cint 

    real prop(np)  ! fred automatic array
    !
    fmin=1.e20 
    fmax=-1.e20 
    do  i=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(prop(i).lt.fmin) fmin=prop(i) 
        if(prop(i).gt.fmax) fmax=prop(i) 
    end do 
    if(abs(fmax-fmin).gt.1.e-20) then 
        cmin=fmin 
        cmax=fmax 
        cint=(cmax-cmin)/10.0 
        ncol_total=10 
    else 
        cmin=fmin 
        cmax=cmin+1.0 
        cint=1.0 
        ncol_total=1 
    endif 

end subroutine set_cont_params                                                      
!----------------------------------------------------------------------
subroutine cont_params(prop,np,cmin,cmax,cint,ncol_total,do_con,do_col) 
    use gb 
	implicit none

	integer :: i, np, ncol_total
	real :: cmin, cmax, cint 
    real prop(np) ! fred automatic array

	integer :: kexit
	integer, parameter :: set_def=26
	integer, parameter :: mv_bar=36
	integer, parameter :: mv_tic=37
	integer, parameter :: sz_bar=38

    external contour_form_chk 
    character*20 fmt_str 
    logical do_con,do_col 
    !
    fmin=1.e20 
    fmax=-1.e20 
    do  i=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(prop(i).lt.fmin) fmin=prop(i) 
        if(prop(i).gt.fmax) fmax=prop(i) 
    end do 
    !
    abort=.false. 
    call form_laf 
    !
    !     Define a new form by reading it from a file
    do
		call IWinOpen(nwx,nwy,68,29) 
		call IFormLoad('w',formdir(:frmlen)//'contour.ifd',-1) 
		!
		!     Display the form and set the initial default values and
		!     field to first one
		call IFormProtection(8,'U') 
		call IFormPutString(8,fmt_str(fmin,nfrmt_func)) 
		call IFormProtection(8,'P') 
		call IFormProtection(10,'U') 
		call IFormPutString(10,fmt_str(fmax,nfrmt_func)) 
		call IFormProtection(10,'P') 
		if(cint.lt.1.e-20) then 
			call set_cont_params(prop,np,cmin,cmax,cint,ncol_total) 
		endif 
		call IFormPutReal(501,cmin,frmt(nfrmt_func)) 
		call IFormPutReal(502,cmax,frmt(nfrmt_func)) 
		call IFormPutReal(503,cint,frmt(nfrmt_func)) 
		!
		call IFormPutMenu(509,frmt,11,nfrmt_func) 
		call IFormPopUpMenu(509,11) 
		call IFormProtection(11,'U') 
		call IFormPutString(11,fmt_str((cmax-cmin)/cint,1)) 
		call IFormProtection(11,'P') 
		call IFormPutInteger(504,ncol_total) 
		call iplt_set(iplt,do_con) 
		call IFormPutMenu(505,yn,2,iplt) 
		call iplt_set(iplt,do_col) 
		call IFormPutMenu(508,yn,2,iplt) 
		call IFormPutReal(506,cbarl_sz,frmt(nfrmt_gen)) 
		call IFormPutMenu(507,frmt,11,nfrmt_cbar) 
		call IFormPopUpMenu(507,11) 
		call IFormShow 
		ifinit = 501 
		!
		!     Allow the user to edit the form
		do
			call IFormEditUser(ifinit,ifexit,contour_form_chk) 
			kexit=InfoInput(55) 
			
			select case (kexit)
			case (help)  
				call do_help('contour.edt') 
				ifinit = ifexit 
			case (escape)
				ifexit = 0 
				abort=.true. 
				call IWinClose(1) 
				return 
			
			case (set_def) 
				!call IWinClose(1) 
				call set_cont_params(prop,np,cmin,cmax,cint,ncol_total) 
				call IFormPutReal(501,cmin,frmt(nfrmt_func)) 
				call IFormPutReal(502,cmax,frmt(nfrmt_func)) 
				call IFormPutReal(503,cint,frmt(nfrmt_func)) 
				call IFormPutInteger(504,ncol_total) 
				call IFormShowField(501) 
				call IFormShowField(502) 
				call IFormShowField(503) 
				call IFormShowField(504) 
				ifinit = ifexit 
				!exit 

			case (mv_bar)
				call IWinClose(1) 
				call IFormGetReal(501,cmin) 
				call IFormGetReal(502,cmax) 
				call IFormGetReal(503,cint) 
				call IFormGetMenu(509,nfrmt_func) 
				call IFormGetInteger(504,ncol_total) 
				call IFormGetMenu(505,iplt) 
				call flag_set(iplt,do_con) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_col) 
				call IFormGetReal(506,cbarl_sz) 
				call IFormGetMenu(507,nfrmt_cbar) 
				
				call move_cbar 
				
				call IWinClose(1) 
				exit 
         
			case (mv_tic)
				call IWinClose(1) 
				call IFormGetReal(501,cmin) 
				call IFormGetReal(502,cmax) 
				call IFormGetReal(503,cint) 
				call IFormGetMenu(509,nfrmt_func) 
				call IFormGetInteger(504,ncol_total) 
				call IFormGetMenu(505,iplt) 
				call flag_set(iplt,do_con) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_col) 
				call IFormGetReal(506,cbarl_sz) 
				call IFormGetMenu(507,nfrmt_cbar) 
				
				call move_cbartl 
				
				call IWinClose(1) 
				exit 
         
			case (sz_bar)
				call IWinClose(1) 
				call IFormGetReal(501,cmin) 
				call IFormGetReal(502,cmax) 
				call IFormGetReal(503,cint) 
				call IFormGetMenu(509,nfrmt_func) 
				call IFormGetInteger(504,ncol_total) 
				call IFormGetMenu(505,iplt) 
				call flag_set(iplt,do_con) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_col) 
				call IFormGetReal(506,cbarl_sz) 
				call IFormGetMenu(507,nfrmt_cbar) 

				call size_cbar 

				call IWinClose(1) 
				exit 
         
			case default 
				call IWinClose(1) 
				call IFormGetReal(501,cmin) 
				call IFormGetReal(502,cmax) 
				call IFormGetReal(503,cint) 
				call IFormGetMenu(509,nfrmt_func) 
				call IFormGetInteger(504,ncol_total) 
				call IFormGetMenu(505,iplt) 
				call flag_set(iplt,do_con) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_col) 
				call IFormGetReal(506,cbarl_sz) 
				call IFormGetMenu(507,nfrmt_cbar) 
				return
			end select 
		end do
	end do

end subroutine cont_params                                                          
!----------------------------------------------------------------------
subroutine contour_form_chk(ifield,iexitk) 
    use gb 
   	implicit none

	integer :: ifield, iexitk, ncol_f
	real :: cmin_f, cmax_f, cint_f, val_int, cbarl_sz_f
	character*20 fmt_str 

	continue

    select case (ifield)
	case (501) 
        call IFormGetReal(501,cmin_f) 
        call IFormGetReal(502,cmax_f) 
        call IFormGetReal(503,cint_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,fmin,frmt(nfrmt_func)) 
        else if(cmin_f.lt.val_min) then 
            call warn_wait('Contour minimum too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_min,frmt(nfrmt_func)) 
        else if(cmin_f.gt.val_max) then 
            call warn_wait('Contour minimum too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_func)) 
        endif 
        call IFormProtection(11,'U') 
        call IFormPutString(11,fmt_str((cmax_f-cmin_f)/cint_f,1)) 
        call IFormProtection(11,'P') 
        call IFormShowField(11) 
    case (502)
        call IFormGetReal(501,cmin_f) 
        call IFormGetReal(502,cmax_f) 
        call IFormGetReal(503,cint_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,fmax,frmt(nfrmt_func)) 
        else if(cmax_f.lt.val_min) then 
            call warn_wait('Contour maximum too small...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,val_min,frmt(nfrmt_func)) 
        else if(cmax_f.gt.val_max) then 
            call warn_wait('Contour maximum too big...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,val_max,frmt(nfrmt_func)) 
        endif 
        call IFormProtection(11,'U') 
        call IFormPutString(11,fmt_str((cmax_f-cmin_f)/cint_f,1)) 
        call IFormProtection(11,'P') 
        call IFormShowField(11) 
    case (503)
        call IFormGetReal(501,cmin_f) 
        call IFormGetReal(502,cmax_f) 
        call IFormGetReal(503,cint_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,(cmin_f-cmax_f)/10.,frmt(nfrmt_func)) 
        else if(cint_f.lt.val_min) then 
            call warn_wait('Contour maximum too small...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_int,frmt(nfrmt_func)) 
        else if(cmax_f.gt.val_max) then 
            call warn_wait('Contour maximum too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_func)) 
        endif 
        call IFormProtection(11,'U') 
        call IFormPutString(11,fmt_str((cmax_f-cmin_f)/cint_f,1)) 
        call IFormProtection(11,'P') 
        call IFormShowField(11) 
    case (504)
        call IFormGetInteger(504,ncol_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=504 
            call IFormPutInteger(504,10) 
        else if(ncol_f.lt.0) then 
            call warn_wait  & 
            ('Number of colours < 0 ... will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutInteger(504,0) 
        else if(ncol_f.gt.npal_size) then 
            call warn_wait  & 
            ('Number of colours > palette size ... will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutInteger(504,npal_size) 
        endif 
   case (506)
        call IFormGetReal(506,cbarl_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=506 
            call IFormPutReal(506,1.0,frmt(nfrmt_gen)) 
        else if(cbarl_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Colour bar label size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=506 
            call IFormPutReal(506,.1,frmt(nfrmt_gen)) 
        endif 
    case (509)
        call IFormGetMenu(509,nfrmt_func)
		!nfrmt_func=nfrmt_func 
        call IFormGetReal(501,cmin_f) 
        call IFormGetReal(502,cmax_f) 
        call IFormGetReal(503,cint_f) 
        call IFormProtection(8,'U') 
        call IFormPutString(8,fmt_str(fmin,nfrmt_func)) 
        call IFormShowField(8) 
        call IFormProtection(8,'P') 
        call IFormProtection(10,'U') 
        call IFormPutString(10,fmt_str(fmax,nfrmt_func)) 
        call IFormShowField(10) 
        call IFormProtection(10,'P') 
        call IFormPutReal(501,cmin_f,frmt(nfrmt_func)) 
        call IFormShowField(501) 
        call IFormPutReal(502,cmax_f,frmt(nfrmt_func)) 
        call IFormShowField(502) 
        call IFormPutReal(503,cint_f,frmt(nfrmt_func)) 
        call IFormShowField(503) 
    end select

    if(ifield.ne.501) then 
        call IFormGetReal(501,cmin_f) 
        call IFormGetReal(502,cmax_f) 
        if(cmax_f.le.cmin_f) then 
            call warn_wait('Contour maximum <= Contour minimum') 
            iexitk=0 
            ifield=501 
            return 
        endif 
    endif 

end subroutine contour_form_chk                                                     
