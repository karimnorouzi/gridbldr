module machine_constants
!
! Purpose: Define kind parameters for use with declaration statements
!  
!  e.g.     real(dr)    ::  var2
!           integer(di) ::  ivar2
!
! Revisions:
!    Date       Programmer        Description of change
!    --------   ------------      ---------------------  
!    06/04/00   R.G. McLaren      Original code
    implicit none
    integer, parameter :: dr=selected_real_kind(p=13,r=300)
    integer, parameter :: sr=selected_real_kind(p=6,r=30)
    integer, parameter :: di=selected_int_kind(9)
end module

module gb_a2b
!
! Purpose: Define grid builder variables and provide to all other routines
!   through use association
!
! Notes:  In all .for files, replace all occurrences of...
!
!          include 'gb_mod.f90'
!
!   with...
!
!          use gb
!
! Revisions:
!    Date       Programmer        Description of change
!    --------   ------------      ---------------------
!    03/01/01   R.G. McLaren      Original code


	use machine_constants

	real(dr),parameter    :: pi=3.14159265359

	logical,external :: yesno
	logical,external :: check

    integer :: status

	integer(di),parameter :: maxnn=310000        ! nodes
	integer(di),parameter :: maxne=2*maxnn        ! elements
	integer(di),parameter :: maxcfill=21          ! colour fills
	integer(di),parameter :: maxarea=5000        ! grid areas
	integer(di),parameter :: maxnbound=10000     ! boundary nodes
	integer(di),parameter :: maxint=5000         ! cut nodes
	integer(di),parameter :: maxprop=99        ! property files for nodes,elements

	integer(di),parameter :: maxnseg=1.7*maxne
	integer(di),parameter :: maxmat=500        ! maximum size for krig array
	integer(di),parameter :: maxcol=256        ! maximum colours
	integer(di),parameter :: maxfil=100         ! files in a menu/directory
	integer(di),parameter :: maxtds=16        ! time-dependent boundary steps
	integer(di),parameter :: maxtitles=3       ! plot titles

	integer :: nn
	real*8	:: x(maxnn)
	real*8	:: y(maxnn)
	integer :: node(maxnn)


	integer :: ne
	integer :: in(maxne,3)
	integer :: elem(maxne)
	integer :: el_area(maxne)

	! common /segs/ 
	integer :: nseg
	integer :: seg_node(maxnseg,2)
	integer :: seg_el(maxnseg,2)
	integer :: seg_area(maxnseg,2)
	integer :: seg_is(maxnseg)
	logical :: recalc_segs

	! common /grid/ 
	logical :: plan_view
	logical :: hole(0:maxarea)
	logical :: plot_area(0:maxarea)
	integer :: nb
	integer :: area
	integer :: bn(0:maxarea,0:maxnbound+1)
	integer :: nbn(0:maxarea)
	integer :: bs(0:maxarea,0:maxnbound+1)
	integer :: nbs(0:maxarea)

	integer	:: onbn ! number of nodes in outer boundary 
	integer	:: obn(0:maxarea) ! outer boundary node list

	! common /cuts/ 
	integer :: ncut
	integer :: n_int
	integer :: nsg(maxint)
	integer :: nct(maxint)
	integer :: al(maxint)
	integer :: ae(maxint)
	integer :: usne(maxint)
	integer :: usnl(maxint)
	real*8	:: xcut(maxint)
	real*8	:: ycut(maxint)
	real*8	:: xi(maxint)
	real*8	:: yi(maxint)
	real :: rc(maxint)
	real :: rs(maxint)

	! common /prop/ 
	real :: xprop
	real :: yprop
	real :: propl_sz
	real :: propl_ang
	real :: vmax
	real :: vref
	real :: vmin
	real :: vlsml
	real :: vlmax
	real :: fmin
	real :: fmax

	! common /node_prop/ 
    logical :: plt_drift
    logical :: plt_stderr
	integer :: ip
	integer :: ncol_tot
	integer :: ncfill_tot
	integer :: nfrmt_np
	integer :: isort_n
	real	:: cmin_n, cmax_n, cint_n
    real	:: nprop(maxne)
	real	:: stderr(maxne)
	real	:: drift(maxne)
	real	:: residual(maxne)
	real	:: cmin_d, cmax_d, cint_d
	real	:: cmin_s, cmax_s, cint_s


	! common /elem_prop/ 
	integer :: nfrmt_ep
	integer :: isort_e
    integer :: ecol_tot
    integer :: ecfill_tot
    integer :: cbin(maxne)
	integer :: nbin(maxne)
	real	:: cmin_e, cmax_e, cint_e
	real	:: eprop(maxne)
    real	:: vbin(maxne)

	! common /seg_prop/ 
	real	:: cmin_seg, cmax_seg, cint_seg
	integer :: nfrmt_sp
	integer :: isort_s
    integer :: scol_tot
    integer :: scfill_tot

	! common /e_vec/ 
    real	:: xvec
    real	:: yvec
    real	:: vecl_sz
    real	:: vsc_e
    real	:: asc_e
    integer :: nvx_e
    integer :: nvy_e
    integer :: nfrmt_evec
    real	:: o_xvec
    real	:: o_yvec
    real	:: evx(maxne)
	real	:: evy(maxne)


	! common /flonet/ 
    character(50)	:: cur_first_name
	character(50)	:: cur_second_name
    real :: xfirst
    real :: yfirst
    real :: hmin, hmax ,hint
    real :: xsecond
    real :: ysecond
    real :: smin, smax, sint
    real :: flo_sz
    real :: first(maxne)
	real :: stream(maxne)

	! common /bc/ 
    real	:: bnl_sz
    integer :: nfrmt_ft
    integer :: nfrmt_st
    integer :: nfrmt_tt
    real	:: bc_1(maxnn)
	real	:: bc_2(maxnn)
	real	:: bc_3(maxnn)

	! common /plot_titles/ 
	character(50) :: title(maxtitles)
	real :: xtit(maxtitles)
	real :: ytit(maxtitles)
	real :: title_sz(maxtitles)
	real :: o_xtit(maxtitles)
	real :: o_ytit(maxtitles)

	! common /plotting/ 
	character(50) :: comp_name
	character(10) :: date
	character(3)  :: hce
	integer :: i_hcdrv
	integer :: nfrmt_gen
	integer :: i_orient
	real :: xcomp
	real :: ycomp
	real :: comp_sz
	real :: xdate
	real :: ydate
	real :: date_sz
	real :: yfac
	real :: padj_s
	real :: padj_h
	real :: padj_v
	real :: sn_sz

	! common /xaxis/ 
    character(50) :: xax_label
    logical :: do_xaxis
	logical :: do_xaxl
	integer :: nfrmt_xaxtl
	real :: xstart
	real :: xend
	real :: xinc
	real :: xax_y
	real :: xaxl_x
	real :: xaxl_y
	real :: xaxl_sz
	real :: xaxtl_y
	real :: xaxtl_sz
	real :: xtic
	real :: o_xstart
	real :: o_xend
	real :: o_xinc
	real :: o_xax_y
	real :: o_xaxl_x
	real :: o_xaxl_y
	real :: o_xaxtl_y
	real :: o_xaxtl_sz
	real :: o_xtic

	! common /yaxis/ 
    character(50) :: yax_label
    logical :: do_yaxis
	logical :: do_yaxl
	integer :: nfrmt_yaxtl
	real :: ystart
	real :: yend
	real :: yinc
	real :: yax_x	
	real :: yaxl_x
	real :: yaxl_y
	real :: yaxl_sz
	real :: yaxtl_x
	real :: yaxtl_sz
	real :: ytic
	real :: o_ystart
	real :: o_yend
	real :: o_yinc
	real :: o_yax_x
	real :: o_yaxl_x
	real :: o_yaxl_y
	real :: o_yaxtl_x
	real :: o_yaxtl_sz
	real :: o_ytic

	! common /colour_contour/ 
	logical :: do_ncontours
	logical :: do_econtours
	logical :: do_ncolours
	logical :: do_ecolours
	logical :: contours
	integer :: nfrmt_cbar
	integer :: nfrmt_func
	real :: xcbar_min
	real :: ycbar_min
	real :: xcbar_max
	real :: ycbar_max
	real :: cbartl_x
	real :: o_xcbar_min
	real :: o_ycbar_min
	real :: o_xcbar_max
	real :: o_ycbar_max
	real :: o_cbartl_x
	real :: cbarl_sz

	! common /fills/ 
	logical :: do_nfills
	logical :: do_efills
	logical :: fills
	integer :: nfrmt_fbar
	real :: xfbar_min
	real :: yfbar_min
	real :: xfbar_max
	real :: yfbar_max
	real :: fbartl_x
	real :: o_xfbar_min
	real :: o_yfbar_min
	real :: o_xfbar_max
	real :: o_yfbar_max
	real :: o_fbartl_x
	real :: fbarl_sz

	! common /palette/ 
    integer :: cm(maxcol)
	real :: colint
    real :: col_cntr(maxcol)

	! common /graphic_colours/ 
	integer :: black
	integer :: pale_grey
	integer :: dark_grey
	integer :: red
	integer :: yellow
	integer :: green
	integer :: cyan
	integer :: blue
	integer :: white
	integer :: ncolr
	integer :: icstep
	integer :: npal_s
	integer :: npal_e
	integer :: npal_size
	integer :: npal_inc
	integer :: nps

	! common /text_colours/ 
	character(3) ::  blk, wht, grn, blu, s_red, ylw, cyn, mag

	! common /limits/ 
    integer :: sxmin, sxmax, symin, symax
    real(dr) :: xmin, xmax, ymin, ymax
    real :: gxmin, gxmax, gymin, gymax
    real :: o_gxmin, o_gxmax, o_gymin, o_gymax

	! common /scrn_misc/ 
    integer :: pixel_x, pixel_y
	real :: sx
	real :: tx
	real :: sy
	real :: ty
	real :: elength
	real :: y_elength
	real :: xy_ratio
	real :: scr_ratio
	real :: cx
	real :: cy

	! common /mse_params/ 
	real :: accx
	real :: accy

	! Node and element flag names and numbers
	integer(di),parameter :: chosen=0
	integer(di),parameter :: b_1st_type=1
	integer(di),parameter :: b_2nd_type=2
	integer(di),parameter :: b_3rd_type=3
	integer(di),parameter :: b_td_type=4
	integer(di),parameter :: b_output=5
	integer(di),parameter :: out_bndy=10                                               
	integer(di),parameter :: any_bndy=11                                               
	integer(di),parameter :: well=12                                                   
	integer(di),parameter :: vec_plotted=13

	! common /logic/ 
    logical :: ref_plotted
	logical :: plotted
	logical :: zoomed
	logical :: on_screen
	logical :: have_grid
	logical :: have_drift

	! common /plot_logic/ 
	logical :: do_grid
	logical :: do_elnm
	logical :: do_elsh
	logical :: do_node
	logical :: do_ndnm
	logical :: do_comp
	logical :: do_date
	logical :: do_title(3)
	logical :: do_abnd
	logical :: do_obnd
	logical :: do_fvals
	logical :: do_nprop
	logical :: do_cbar
	logical :: do_nprps
	logical :: do_eprps
	logical :: do_pname
	logical :: do_evectors
	logical :: do_chosen
	logical :: do_nodes
	logical :: do_flonet
	logical :: abort
	logical :: do_svgm
	logical :: do_evname
	logical :: log_vectors
	logical :: sc_arrows
	logical :: do_segnm
	logical :: do_segs
	logical :: do_sprps

	! common /logic_bnd/ 
	logical :: do_bplot
	logical :: do_out
	logical :: do_bnl

!   common /logic_gen/ 
	logical :: rect_in_rpt
	logical :: plan_in_rpt
	logical :: cross_in_rpt
	logical :: wedg_in_rpt
	logical :: lyr_in_rpt
	logical :: do_gendat
	logical :: do_grade
	integer :: grade_count
	integer :: ncount_grade
	real :: grade_factor


	! common /fileio/ 
	character(128) :: filnam(maxfil)
	character(128) :: ofile
	character(40)  :: dirnam(maxfil)
	character(40)   :: cur_prefix
	character(4)   :: ext
	character(50)  :: gfile
	character(50)  :: tfile
	character(50)  :: rootdir
	character(50)  :: startdir
	character(50)  :: helpdir
	character(50)  :: formdir
	character(50)  :: curdir
    logical :: do_read
	logical :: saved
	logical :: new_file
	logical :: binary_switch
	integer :: nplot
    integer :: match
    integer :: flen
	integer :: hlen
	integer :: frmlen



	integer :: nval_min
	integer :: nval_max
	integer :: nwx=1
	integer :: nwy=1
	integer :: min_freq
	real :: val_min
	real :: val_max

	! common /plan/ 
	real(dr) :: pxmin, pxmax, pymin, pymax
	real :: pelength

	! common /cross/ 
	real(dr) :: cxmin, cxmax, cymin, cymax
	real :: celength
	real :: cy_elength

	! common /rect_input/
	real(dr) :: uxmin, uxmax, uymin, uymax
	integer :: nx
	integer :: ny
    
	! common /wedge/ 
	integer :: nnarc
	integer :: nnedge
    real :: i_radius
	real :: o_radius
	real :: arc

	! common /kriging/
	logical :: do_drift
	logical :: do_orig
    integer(di),parameter :: maxnsvbin=100
	integer :: npmin
	integer :: npmax
	integer :: kdrift
	real :: xsd
	real :: ysd

	! common /svgm/ 
	integer :: nsvbin
    integer :: nzbin(maxnsvbin)
	integer :: svgm_type
	real :: var
	real :: varplus
	real :: dlag_min
	real :: dlag_max
	real :: dlag_inc
	real :: delz_min
	real :: delz_max
    real :: zavg(maxnsvbin)
	real :: davg(maxnsvbin)
	real :: lin_slope, lin_nugget, lin_sill
	real :: sph_range, sph_nugget, sph_sill
	real :: exp_range, exp_nugget, exp_sill
	real :: gau_range, gau_nugget, gau_sill
	real :: xco_var, xco_corx, xco_cory


	! common /colour_chooser/ 
	integer :: ncol_el
	integer :: ncol_nd
	integer :: ncol_ndnm
	integer :: ncol_elnm
	integer :: ncol_ovr
	integer :: ncol_tit
	integer :: ncol_vec
	integer :: ncol_vecn
	integer :: ncol_xax
	integer :: ncol_xaxl
	integer :: ncol_yax
	integer :: ncol_yaxl
	integer :: ncol_cbar
	integer :: ncol_fbar
	integer :: ncol_comp
	integer :: ncol_date
	integer :: ncol_ob
	integer :: ncol_ab
	integer :: ncol_fldm
	integer :: ncol_fldn
	integer :: ncol_fldv
	integer :: ncol_pname
	integer :: ncol_ename
	integer :: ncol_net1
	integer :: ncol_net2
	integer :: ncol_cntr
	integer :: ncol_segnm

	! common /tools/ 
	integer :: itoolx
	integer :: itooly

	! common /sccol/ 
    logical :: bg_flipped

	! module bndy_cond
    integer, parameter  :: maxbnd=99
    integer             :: nbnd                                              
    character(80)       :: bnd_file(maxbnd)                         
    character(80)       :: cur_bnd_name= 'Boundary conditions'     
    character(80)       :: cur_bnd_prefix= 'Boundary conditions'   
	! end module bndy_cond

	! module vectors
    integer, parameter  :: maxevec=99
    integer             :: nevec                   
    character(80)       :: evec_file(maxevec) 
    character(80)       :: cur_evec_name= 'Vectors'       
    character(80)       :: cur_evec_prefix= 'Vectors'     
	! end module vectors

	! module nodal_property
    integer, parameter  :: maxnprp=99           
    integer             :: nnprp                   
    character(80)       :: nprp_file(maxnprp) 
    character(80)       :: cur_nprp_name= 'Node property'       
    character(80)       :: cur_nprp_prefix= 'Node property'     

    integer, parameter  :: maxnch=99           
    integer             :: nnch                   
    character(80)       :: nch_file(maxnch) 
    character(80)       :: cur_nch_name = 'Chosen nodes'     
    character(80)       :: cur_nch_prefix = 'Chosen nodes'   
	! end module nodal_property

	! module element_property
    integer, parameter  :: maxeprp=99          
    integer             :: neprp                  
    character(80)       :: eprp_file(maxeprp) 
    character(80)       :: cur_eprp_name= 'Element property'      
    character(80)       :: cur_eprp_prefix= 'Element property'    

    integer, parameter  :: maxech=99        
    integer             :: nech             
    character(80)       :: ech_file(maxech) 
    character(80)       ::  cur_ech_name = 'Chosen elements'    
    character(80)       ::  cur_ech_prefix = 'Chosen elements'  
	! end module element_property


	! module segments
    integer, parameter  :: maxsch=99        
    integer             :: nsch             
    character(80)       :: sch_file(maxsch) 
    character(80)       :: cur_sch_name = 'Chosen segments'      
    character(80)       :: cur_sch_prefix = 'Chosen segments'    
	! end module segments

	! module files
    logical file_exists
	! end module files


	! module overlays
    real(dr), DIMENSION(:),   ALLOCATABLE :: xo          ! current x-coordinates
    real(dr), DIMENSION(:),   ALLOCATABLE :: yo          ! current y-coordinates
    real(dr), DIMENSION(:),   ALLOCATABLE :: zo          ! current z-values

    integer, parameter  :: maxovr=99       
    integer             :: novr            
    character(80)       :: ovr_file(maxovr)

    integer :: nnovr                 ! current # of overlay values
    logical :: do_ovr                ! toggle all overlays on/off
    integer :: ncol_iovr(maxovr)     ! overlay colour
    logical :: do_iovr(maxovr)       ! toggle individual overlay on/off
    character(80) :: cur_ovr_name = 'Overlay'    ! current overlay description
    character(80) :: cur_ovr_file = 'Overlay'    ! current overlay file name
	! end module overlays

	! module river_reach
    integer, DIMENSION(:),   ALLOCATABLE :: rchlist  ! node list
    real(sr), DIMENSION(:),   ALLOCATABLE :: rch_length  ! cumulative length along reach

    integer, parameter  :: maxrch=99          ! max # of reach files fred
    integer             :: nrch                  ! # of associated reach files
    character(80)       :: rch_file(maxrch) ! reach data file names
    logical :: do_rch                ! toggle all reachs on/off
    integer :: nnrch                 ! current # of reach values
    character(80) :: cur_rch_name   = 'Reach'     ! current reach description
    character(80) :: cur_rch_prefix = 'Reach'     ! current reach file prefix
	! end module river_reach

	! module hydrograph
	integer, parameter :: maxhyd=20
	integer, parameter :: maxnhyd=1000
	integer, parameter :: maxhydcon=20
    integer :: nnhyd                 ! current # of hydrographs 
	character(80),	ALLOCATABLE :: label_hyd(:) ! hydrograph label
	integer,	ALLOCATABLE		:: nnlist_hyd(:) ! # of nodes in list
    integer,	ALLOCATABLE		:: hydlist(:,:) ! hydrograph, node #
    integer,	ALLOCATABLE		:: nicon_hyd(:,:) ! hydrograph, # of contributing nodes
    integer,	ALLOCATABLE		:: icon_hyd(:,:,:) ! hydrograph, node, contributing node # 

    integer, parameter  :: maxhydfil=99          ! max # of hydrograph files fred
    integer             :: nhyd                  ! # of associated hydrograph files
    character(80)       :: hyd_file(maxhydfil) ! hydrograph data file names
    logical :: do_hyd                ! toggle all hydrographs on/off
    character(80) :: cur_hyd_name   = 'hydrograph'     ! current hydrograph description
    character(80) :: cur_hyd_prefix = 'hydrograph'     ! current hydrograph file prefix
	! end module hydrograph

	! module field_data
    integer, parameter  :: maxfld=99        
    integer             :: nfld             
    character(80)       :: fld_file(maxfld) 
    character(80)       :: cur_fld_name = 'Field data'  
    character(80)       :: cur_fld_file = 'Field data'  

    integer                               :: ndata       ! current # of field data values
    real(dr), DIMENSION(:),   ALLOCATABLE :: xd          ! current x-coordinates
    real(dr), DIMENSION(:),   ALLOCATABLE :: yd          ! current y-coordinates
    real(sr), DIMENSION(:),   ALLOCATABLE :: zd          ! current z-values
    real(sr), DIMENSION(:),   ALLOCATABLE :: d_drift     ! current calculated drifts
    real(sr), DIMENSION(:),   ALLOCATABLE :: d_residual  ! current calculated residuals


    logical  :: do_fld_marker         ! toggle markers on/off
    real(sr) :: fld_marker_sz         ! marker size

    logical  :: do_fld_value          ! toggle values on/off
    integer  :: nfrmt_fld             ! output format of field data value
    real(sr) :: fld_value_sz          ! data value size

    logical  :: do_fld_legend         ! toggle legend on/off
    real(sr) :: xfld                  ! x-coordinate of legend
    real(sr) :: yfld                  ! y-coordinate of legend
    real(sr) :: fld_legend_sz         ! legend text size
	! end module field_data

	! module hec2_data
    integer, parameter  :: maxhec2=99        
    integer             :: nhec2             
    character(80)       :: hec2_file(maxhec2)
    character(80)       :: cur_hec2_name = 'Hec2 data'    
    character(80)       :: cur_hec2_file = 'Hec2 data'    

    integer               :: nxsec     ! current # of hec2 sections
    real(dr), ALLOCATABLE :: xs(:,:)   ! local x coord of section(0 is left bank looking downstram) 
    real(dr), ALLOCATABLE :: zs(:,:)   ! local z coord of section (elevation)
    real(sr), ALLOCATABLE :: secno(:)  ! section number
    real(sr), ALLOCATABLE :: rnumst(:) ! number of points in section
    real(sr), ALLOCATABLE :: stchl(:)  ! left bank x
    real(sr), ALLOCATABLE :: stchr(:)  ! right bank x
    real(sr), ALLOCATABLE :: xlobl(:)  ! left bank reach length
    real(sr), ALLOCATABLE :: xlobr(:)  ! right bank reach length
    real(sr), ALLOCATABLE :: xlch(:)   ! reach length
    real(dr), ALLOCATABLE :: xsg(:,:)  ! global x coord of section left, channel midpoint,end
    real(dr), ALLOCATABLE :: ysg(:,:)  ! global y coord of section left, channel midpoint,end

    real(sr):: sum_xlch             ! current total hec2 reach length 
    real(sr):: rch_fac              ! current length adjustment factor

    logical do_hec2_marker         ! toggle markers on/off
    real(sr) ::   hec2_marker_sz         ! marker size

    logical do_hec2_value          ! toggle values on/off
    integer nfrmt_hec2             ! output format of hec2 data value
    real(sr) ::   hec2_value_sz          ! data value size

    logical do_hec2_legend         ! toggle legend on/off
    real(sr) ::   xhec2                  ! x-coordinate of legend
    real(sr) ::   yhec2                  ! y-coordinate of legend
    real(sr) ::   hec2_legend_sz         ! legend text size

	logical :: do_cs_elev
    logical :: do_diffdem
	! end module hec2_data

	! module dem
    integer, parameter  :: maxdem=99
    integer             :: ndem             
    character(80)       :: dem_file(maxdem) 
    character(80)       :: cur_dem_name     
    character(80)       :: cur_dem_file     

    real(sr), DIMENSION(:,:),   ALLOCATABLE :: elev    ! dem elevations
    real(sr), DIMENSION(:,:),   ALLOCATABLE :: serr    ! dem elevations
    real(dr), DIMENSION(:),   ALLOCATABLE :: demx    ! dem x-coordinates
    real(dr), DIMENSION(:),   ALLOCATABLE :: demy    ! dem y-coordinates
    integer nxdem,nydem
    real(dr) ::  vmiss
    real(sr) ::  xspc,yspc
    real(dr) :: dxmin,dymin
    real(dr) :: dxmax,dymax
    logical have_dem
	! end module dem

	! module node_conns
    integer, parameter                     :: maxnicon=40 ! node interconnections
    integer, DIMENSION(:),     ALLOCATABLE :: nicon       ! # of connections
    integer, DIMENSION(:,:),   ALLOCATABLE :: icon        ! connection list
    integer, DIMENSION(:,:,:), ALLOCATABLE :: eicon       ! element connection list
    logical recalc_nicon
	! end module node_conns

    integer :: nnlist        ! number of nodes in ordered list from tog_n_line 
    integer :: nlist(maxint) ! ordered string of nodes from tog_n_line


    integer, parameter		:: maxwel=99
    integer					:: nwel             
    character(80)			:: wel_file(maxwel) 
    character(80)			:: cur_wel_file     
							
    integer, parameter		:: maxwelln=1000
	real*8					:: well_esize                     ! target element size at well
    integer					:: nwells             
	real(dr), allocatable	:: xw(:) 
	real(dr), allocatable	:: yw(:)
    integer, allocatable	:: well_nde(:)

    integer					:: nlist_files             
    character(80)			:: list_file(maxwel) 
    character(80)			:: cur_list_file     


end module gb_a2b
