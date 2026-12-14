!----------------------------------------------------------------------
subroutine set_up 
    use gb 
	implicit none

    integer :: len, iyear, month, iday
	character(30) :: hcdrv, hcorient 
    character(1) :: ds 
    character(2) :: sday, smonth 
    character(4) :: syear 
     
    !     file stuff
    open(99,file='gseg.dbg',status='unknown') 
    cur_prefix=char(0) 
    call IOsDirName(startdir) 
    call IOsVariable('GBDIR',rootdir) 
    ds=char(InfoOpSystem(6)) 
    len=IActualLength(rootdir) 
    helpdir=rootdir(:len)//ds//'help'//ds 
    hlen=IActualLength(helpdir) 
    formdir=rootdir(:len)//ds//'form'//ds 
    frmlen=IActualLength(formdir) 
     
    call IScreenModeOptions(1,100) 
    call IScreenModeOptions(2,38) 
    call IScreenOpen(rootdir(:len)//ds//'int'//ds//'interact.ini',  & 
    'G',1024,768,256) 
    !      call IScreenInit(rootdir(:len)//ds//'int'//ds//'interact.ini')
    CALL IScreenTitle('G','GRID BUILDER ') 
    !      call IGrInit('C',800,600,256)
    call set_colours 
     
     
    !     Read user modified defaults
    call user_defaults(rootdir(:len)//ds//'gridbldr.cnf') 
     
    !      call IOsVariable('INTHCD',hcdrv)
    !      call IOsVariable('INTHCO',hcorient)
    hcdrv='post' 
    hcorient='landscape' 
    if(hcdrv.eq.'HPGL' .or. hcdrv.eq.'hpgl') then 
        i_hcdrv=1 
        hce='hpg' 
        call IGrHardCopySelect(1,i_hcdrv) 
    else if(hcdrv.eq.'PS' .or. hcdrv.eq.'ps') then 
        i_hcdrv=2 
        hce='ps' 
        call IGrHardCopySelect(1,i_hcdrv) 
        call IGrHardCopyOptions(1,int(756*padj_s)) 
        call IGrHardCopyOptions(2,int(540*padj_s)) 
        call IGrHardCopyOptions(3,int(-20+72*padj_h)) 
        call IGrHardCopyOptions(4,int(-20+72*padj_v)) 
        call IGrHardCopyOptions(22,0) 
    else if(hcdrv.eq.'RAST' .or. hcdrv.eq.'rast') then 
        i_hcdrv=6 
        hce='pcx' 
        call IGrHardCopySelect(1,i_hcdrv) 
        call IGrHardCopyOptions(1,800) 
        call IGrHardCopyOptions(2,600) 
        call IGrHardCopyOptions(23,8) 
    else if(hcdrv.eq.'DXF' .or. hcdrv.eq.'dxf') then 
        i_hcdrv=8 
        hce='dxf' 
        call IGrHardCopySelect(1,i_hcdrv) 
        !        call IGrHardCopyOptions(1,800)
        !        call IGrHardCopyOptions(2,600)
        !        call IGrHardCopyOptions(23,8)
    else 
        i_hcdrv=2 
        hce='ps' 
        call IGrHardCopySelect(1,i_hcdrv) 
        call IGrHardCopyOptions(1,int(756*padj_s)) 
        call IGrHardCopyOptions(2,int(540*padj_s)) 
        call IGrHardCopyOptions(3,int(-20+72*padj_h)) 
        call IGrHardCopyOptions(4,int(-20+72*padj_v)) 
        call IGrHardCopyOptions(22,0) 
    endif 
    if(hcorient.eq.'LANDSCAPE' .or. hcorient.eq.'landscape') then 
        i_orient=1 
        call IGrHardCopyOptions(5,1) 
    else 
        i_orient=2 
        call IGrHardCopyOptions(5,0) 
    endif 
     
    call IGrArea(0.0,0.0,1.0,1.0) 
    call IGrCharSet(' ') 
    call IGrHardCopy('S') 
     
    call InPopup('ON') 
    call IWinAction('FCP') 
    call IGrInputDevice('M') 
    call IGrPlotMode('N') 
    call ICursorSize('bl') 
    call IFrameType(2) 
    sxmin=INT(InfoScreen(4)*.20) 
    sxmax=INT(InfoScreen(4)*.80) 
    pixel_x=sxmax-sxmin 
    symin=INT(InfoScreen(5)*.20) 
    symax=INT(InfoScreen(5)*.70) 
    pixel_y=symax-symin 
    call InControlKey(28,177) ! f7 - special menu
    accx=0.00001 
    accy=0.00001 
     
    entry set_up_local 
     
    !     Logical flags
    rect_in_rpt=.false. 
    plan_in_rpt=.false. 
    cross_in_rpt=.false. 
    wedg_in_rpt=.false. 
    lyr_in_rpt=.false. 
    zoomed=.false. 
    saved=.true. 
    have_grid=.false. 
     
    !     set plot flags
    do_obnd=.true. 
    do_abnd=.true. 
    do_grid=.true. 
    do_elnm=.false. 
    do_elsh=.false. 
    do_node=.false. 
    do_ndnm=.false. 
    do_segnm=.false. 
    do_title(1)=.true. 
    do_title(2)=.true. 
    do_title(3)=.false. 
    do_xaxis=.true. 
    do_xaxl=.true. 
    do_yaxis=.true. 
    do_yaxl=.true. 
    do_comp=.true. 
    do_date=.true. 
    do_chosen=.false. 
     
    do_pname=.false. 
    do_nprps=.false. 
    contours=.true. 
    fills=.false. 
    do_ncontours=.true. 
    do_ncolours=.false. 
    do_nfills=.false. 
    do_eprps=.false. 
    do_econtours=.true. 
    do_ecolours=.false. 
    do_efills=.false. 
    do_evectors=.false. 
    log_vectors=.false. 
    sc_arrows=.true. 
    do_drift=.false. 
    do_svgm=.false. 
    do_orig=.true. 
    nsvbin=10 
    svgm_type=1 
    kdrift=1 
     
    do_gendat=.false. 
     
    call IOsDate(iyear,month,iday) 
    call IntegerToString(iday,sday,'(i2)') 
    call IntegerToString(month,smonth,'(i2)') 
    call IntegerToString(iyear,syear,'(i4)') 
    date=sday//'/'//smonth//'/'//syear 
     
    val_min=-1.e+10 
    val_max=1.e+10 
    nval_min=-10000000 
    nval_max=10000000 
    nfrmt_gen=6 
    nfrmt_func=6 
    sn_sz=0.5 
     
    do_fld_marker=.true. 
    fld_marker_sz=.4 
    do_fld_value=.true. 
    fld_value_sz=.7 
    do_fld_legend=.false. 
    fld_legend_sz=1. 
     
    !     Set up dummy allocatable arrays if necessary
    have_raster=.false. 
    recalc_nicon=.true. 
    allocate(xd(1000),yd(1000),zd(1000),d_drift(1000),  & 
    d_residual(1000),stat=ialloc) 
    allocate(xo(1),yo(1),zo(1),stat=ialloc) 
     
    stretch=2.0 
    ndrop=1.0 
     
    binary_switch=.true. 

end subroutine set_up                                                               
!----------------------------------------------------------------------
subroutine launch_file 
    use gb 
	implicit none

    character*140 junk 
     
    call iosargument(1,junk) 
    call strip_prefix(junk) 
    call read_grid_batch 
    call screen_scale 
    call do_screen_plot 
    have_grid=.true. 

end subroutine launch_file                                                          
!----------------------------------------------------------------------
subroutine strip_prefix(dummy) 
    use gb 
	implicit none

    character*140 dummy 
    character*1 ds 
    integer pos1, pos2 
     
    ds=char(InfoOpSystem(6)) 
    pos2=index(dummy,'.grd')-1 
    if(pos2.gt.0) then 
        pos1=pos2-1 
        do
			if(dummy(pos1:pos1).ne.ds) then 
				pos1=pos1-1 
			else
				exit
			endif 
		end do
        cur_prefix=dummy(pos1+1:pos2) 
        flen=IActualLength(cur_prefix) 
    else 
    endif 

end subroutine strip_prefix                                                         
!----------------------------------------------------------------------
subroutine title_screen 
    use gb 
    use version 
	implicit none
     
    abort=.false. 
    call form_laf 
    call InHighlight('Bla','Cyan') 
     
    !     Define a new form by reading it from a file
    call IWinOpen(0,0,40,10) 
    call IFormLoad('w',formdir(:frmlen)//'about.ifd',-1) 
     
    !     Display the form and set the initial default values and
    !     field to first one
    !      call IFormProtection(4,'U')
    !      len=IActualLength(version_string)
    !      call IFormPutString(4,version_string(:len))
    !      call IFormProtection(4,'P')
     
    call IFormShow 
    ifinit = 5 
     
    !     Allow the user to edit the form
    call IFormEdit(ifinit,ifexit) 
     
    call iwinclose(1) 

end subroutine title_screen                                                         
