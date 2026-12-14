module params
	use machine_constants
    implicit none
	character(40) :: prefix
	integer :: l_prfx
	character(256) :: line
	logical :: do_scale
	logical :: ex
	integer :: status
	integer :: itype
	real(dr):: x1,y1,z1
	real(dr):: x2,y2,z2
	real(dr):: xu1,yu1,zu1
	real(dr):: xu2,yu2,zu2
	real(dr):: x,y,z
	real(dr):: xl0,yl0,zl0
	real(dr):: xl1,yl1,zl1
	real(dr):: xl2,yl2,zl2
	real(dr):: xl3,yl3,zl3
	real(dr):: xl4,yl4,zl4
	logical :: xlog, ylog, zlog
	logical :: coords_present
end module params



program convert
!
! Purpose: Read a dxf file and write polyline data in .ovr format for gb
!  
! Revisions:
!    Date       Programmer        Description of change
!    --------   ------------      ---------------------  
!    23/05/00   R.G. McLaren      Original code

use params

implicit none

call enter_prefix(prefix,l_prfx,56,'.dxf')

inquire(file=prefix(:l_prfx)//'.scl',exist=do_scale)
if(do_scale) then
    write(*,*) '*** Applying scaling info from '//prefix(:l_prfx)//'.scl'
    open(66,file=prefix(:l_prfx)//'.scl',status='unknown')
    read(66,*) x1,y1,z1
    read(66,*) xu1,yu1,zu1
    read(66,*) x2,y2,z2
    read(66,*) xu2,yu2,zu2
	read(66,*) xlog, ylog, zlog 

    write(*,*) 'Input file : ',prefix(:l_prfx)//'.dxf'
    write(*,*) 'Output file: ',prefix(:l_prfx)//'.ovr'
    write(*,*) ' '
    write(*,*) '*** SCALING *** '
    write(*,*) 'File x1,x2: ',x1,x2
    write(*,*) 'User x1,x2: ',xu1,xu2
    if(xlog) write(*,*) 'X-axis values converted from logarithmic --> linear'
    write(*,*) 'File y1,y2: ',y1,y2
    write(*,*) 'User y1,y2: ',yu1,yu2
    if(ylog) write(*,*) 'Y-axis values converted from logarithmic --> linear'
    write(*,*) 'File z1,z2: ',z1,z2
    write(*,*) 'User z1,z2: ',zu1,zu2
    if(zlog) write(*,*) 'Z-axis values converted from logarithmic --> linear'

    write(*,*)'   ' 
    write(*,*)'    DELETE OR RENAME FILE '//prefix(:l_prfx)//'.scl'//' FOR NO SCALING' 
    close(66)
else
    write(*,*) 'Input file : ',prefix(:l_prfx)//'.dxf'
    write(*,*) 'Output file: ',prefix(:l_prfx)//'.ovr'
    write(*,*) ' '
    write(*,*) '*** NO SCALING *** '
    write(*,*) 'To scale and transform this data create a file' 
    write(*,*) 'called '//prefix(:l_prfx)//'.scl'//' which contains:'   
    write(*,*) ' '
    write(*,*) '   x1,  y1,  z1'
    write(*,*) '   xu1, yu1, zu1'
    write(*,*) '   x2,  y2,  z2'
    write(*,*) '   xu2, yu2, zu2'
    write(*,*) '   .false.   .false.   .false.'
    write(*,*) ' '
    write(*,*) 'where, for example, x1 and x2 are two x   '
    write(*,*) 'coordinates from the .dxf file and xu1 and xu2'
    write(*,*) 'are the corresponding user x coordinates.  The  '
    write(*,*) 'values x are read and transformed by the expression: '
    write(*,*) ' '
    write(*,*) '   x=xu1+(x-x1)/(x2-x1)*(xu2-xu1)'
    write(*,*) ' '
    write(*,*) 'and the three logicals are for converting x,y,or z log axes to linear.   '
    write(*,*) 'So for example, if the first value is .true., x values would be treated as  '
    write(*,*) ' logs and converted to linear values using the expression: '
    write(*,*) ' '
    write(*,*) '    x_lin = 10**x_log'
    write(*,*) ' '
endif

open(66,file=prefix(:l_prfx)//'.ovr',status='unknown')
write(66,'(a)') 'Created by dxf2gb from '//prefix(:l_prfx)//'.dxf' 
write(66,'(a)') '.true.'
write(66,'(a)') '-999.   -999.'

read_dxf: do 
    read(56,'(a)',iostat=status) line
    if(status /= 0) exit read_dxf

    if(index(line(:10),'AcDbSpline').gt.0) then
		xl0=-1.e20
		yl0=-1.e20
		zl0=-1.e20
        read_spline: do
            read(56,'(i3)') itype
            select case (itype)
            case (0)
                write(66,'(a)') '-999.   -999.'
                exit read_spline
            case (10)
                read(56,*) xl1
                if(do_scale) call scale_x(xl1)
	            read(56,'(i3)') itype
                read(56,*) yl1
                if(do_scale) call scale_y(yl1)
	            read(56,'(i3)') itype
                read(56,*) zl1
                if(do_scale) call scale_z(zl1)
				if(abs(xl1-xl0) > 1e-5 .or. abs(yl1-yl0) > 1e-5 .or. abs(zl1-zl0) > 1e-5) then
					write(66,*) xl1,yl1,zl1
					xl0=xl1
					yl0=yl1
					zl0=zl1
				endif
            case default
				read(56,*) line
            end select
        end do read_spline
    else if(index(line(:8),'POLYLINE').gt.0) then
        read_poly: do 
            read(56,'(a)',iostat=status) line
            if(status /= 0) exit read_dxf
            if(index(line,'SEQEND').eq.0) then
                if(index(line,'AcDb2dVertex').gt.0) then
                    z=0.0
                    read_vertex: do
                        read(56,'(i3)') itype
                        select case (itype)
                        case (0)
                            write(66,*) x,y,z
                            cycle read_poly
                        case (5,6,8,62,100)
                            read(56,'(a)') line
                        case (10)
                            read(56,*) x
                            if(do_scale) call scale_x(x)
                        case (20) 
                            read(56,*) y
                            if(do_scale) call scale_y(y)
                        case (30) 
                            read(56,*) z
                            if(do_scale) call scale_z(z)
                        end select
                    end do read_vertex
                endif  
            else
                write(66,'(a)') '-999.   -999.'
                exit read_poly
            endif
        end do read_poly
    else if(index(line(:12),'AcDbPolyline').gt.0) then   ! arcview dxf from Rasheeda 
        zl1=0.0
		coords_present=.false.
        read_acdbpoly: do 
            read(56,'(i3)') itype
            select case (itype)
            case (0)
                if(coords_present) write(66,'(a)') '-999.   -999.'
                exit read_acdbpoly
            case (10)
				coords_present=.true.
                read(56,*) xl1
                if(do_scale) call scale_x(xl1)
	            read(56,'(i3)') itype
                read(56,*) yl1
                if(do_scale) call scale_y(yl1)
				write(66,*) xl1,yl1,zl1
            case default
				read(56,*) line
            end select
        end do read_acdbpoly
    else if(index(line(:12),'AcDb2dPolyline').gt.0) then   ! adobe illustrator
        zl1=0.0
		coords_present=.false.
        read_acdbpoly_ai: do 
            read(56,'(i3)') itype
            select case (itype)
            case (0)
                if(coords_present) write(66,'(a)') '-999.   -999.'
                exit read_acdbpoly_ai
            case (10)
				coords_present=.true.
                read(56,*) xl1
                if(do_scale) call scale_x(xl1)
	            read(56,'(i3)') itype
                read(56,*) yl1
                if(do_scale) call scale_y(yl1)
				write(66,*) xl1,yl1,zl1
            case default
				read(56,*) line
            end select
        end do read_acdbpoly_ai
    else if(index(line(:4),'asdfLINE').gt.0) then
        zl1=0.0
        zl2=0.0
        read_line: do
            read(56,'(i3)') itype
            select case (itype)
            case (0)
                write(66,*) xl1,yl1,zl1
                write(66,*) xl2,yl2,zl2
                write(66,'(a)') '-999.   -999.'
                exit read_line
            case (5,8,100,330)
                read(56,'(a)') line
            case (10)
                read(56,*) xl1
                if(do_scale) call scale_x(xl1)
            case (20) 
                read(56,*) yl1
                if(do_scale) call scale_y(yl1)
            case (30) 
                read(56,*) zl1
                if(do_scale) call scale_z(zl1)
            case (11)
                read(56,*) xl2
                if(do_scale) call scale_x(xl2)
            case (21) 
                read(56,*) yl2
                if(do_scale) call scale_y(yl2)
            case (31) 
                read(56,*) zl2
                if(do_scale) call scale_z(zl2)
            end select
        end do read_line
    else if(index(line(:8),'3DFACE').gt.0) then
        read(56,'(i3)') itype
        select case (itype)
        case (5)
            read(56,'(a)') line     ! toss 11 lines for acdbface
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
        case (8)
            read(56,'(a)') line     ! toss 5 lines otherwise
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
            read(56,'(a)') line
        end select
        zl1=0.0
        zl2=0.0
        read_3dface: do
            read(56,'(i3)') itype
            select case (itype)
            case (0)
                write(66,*) xl1,yl1,zl1
                write(66,*) xl2,yl2,zl2
                write(66,*) xl3,yl3,zl3
                write(66,*) xl3,yl3,zl3
                exit read_3dface
            case (10)
                read(56,*) xl1
                if(do_scale) call scale_x(xl1)
            case (20) 
                read(56,*) yl1
                if(do_scale) call scale_y(yl1)
            case (30) 
                read(56,*) zl1
                if(do_scale) call scale_z(zl1)

            case (11)
                read(56,*) xl2
                if(do_scale) call scale_x(xl2)
            case (21) 
                read(56,*) yl2
                if(do_scale) call scale_y(yl2)
            case (31) 
                read(56,*) zl2
                if(do_scale) call scale_z(zl2)

            case (12)
                read(56,*) xl3
                if(do_scale) call scale_x(xl3)
            case (22) 
                read(56,*) yl3
                if(do_scale) call scale_y(yl3)
            case (32) 
                read(56,*) zl3
                if(do_scale) call scale_z(zl3)

            case (13)
                read(56,*) xl4
                if(do_scale) call scale_x(xl4)
            case (23) 
                read(56,*) yl4
                if(do_scale) call scale_y(yl4)
            case (33) 
                read(56,*) zl4
                if(do_scale) call scale_z(zl4)
            case default
                ! do nothing
            end select
        end do read_3dface
    endif
end do read_dxf

stop
end
!----------------------------------------------------------------------
subroutine scale_x(xin)
use params
real(dr) :: xin
xin=xu1+(xin-x1)/(x2-x1)*(xu2-xu1)
if(xlog) xin=10**(xin)
end subroutine scale_x
!----------------------------------------------------------------------
subroutine scale_y(yin)
use params
real(dr) :: yin
yin=yu1+(yin-y1)/(y2-y1)*(yu2-yu1)
if(ylog) yin=10**(yin)
end subroutine scale_y
!----------------------------------------------------------------------
subroutine scale_z(zin)
use params
real(dr) :: zin
zin=zu1+(zin-z1)/(z2-z1)*(zu2-zu1)
if(zlog) zin=10**(zin)
end subroutine scale_z
!----------------------------------------------------------------------
subroutine enter_prefix(prefix,lp,nunit,ext)
logical :: batch_ex
logical :: np_ex
character(40) :: prefix
character(*) :: ext
character(10) :: dext
integer :: status

dext=ext
l_ext=index(dext,' ')+1

inquire(file='batch.pfx',exist=batch_ex)

get_prefix: do
    if(batch_ex) then
        open(nunit,file='batch.pfx',status='unknown')
        read(nunit,'(a)',iostat=status) prefix
        lp=len_trim(prefix)
        if(status /= 0 .or. lp == 0) then
            write(*,*)'ERROR READING PREFIX IN BATCH.PFX '
            write(*,*)'  Switching to interactive mode '
            write(*,*)'  Try again...'
            write(*,*)'  '
            batch_ex=.false.
            cycle get_prefix
        end if
        inquire(file=prefix(:lp)//dext(:l_ext),exist=np_ex)
        if(.not. np_ex) then
            write(*,*)'COULD NOT FIND FILE: ',prefix(:lp)//dext(:l_ext)
            write(*,*)'  Switching to interactive mode '
            write(*,*)'  Try again...'
            batch_ex=.false.
            cycle get_prefix
        else
            open(nunit,file=prefix(:lp)//dext(:l_ext),status='unknown',iostat=status)
            if(status /= 0) then
                write(*,*)'COULD NOT OPEN: ',prefix(:lp)//dext(:l_ext)
                write(*,*)'  Switching to interactive mode '
                write(*,*)'  Try again...'
                batch_ex=.false.
                close(nunit)
                cycle get_prefix
            end if
        end if

    else
        WRITE(*,*) ' Give prefix of .DXF file to be converted...'
        read(*,'(a)') prefix
        lp=len_trim(prefix)
        if(lp == 0) then
            write(*,*) 'Empty prefix - try again'
            cycle get_prefix
        end if
        inquire(file=prefix(:lp)//dext(:l_ext),exist=np_ex)
        if(.not. np_ex) then
            write(*,*)'COULD NOT FIND FILE: ',prefix(:lp)//dext(:l_ext)
            write(*,*)'  Try again..'
            cycle get_prefix
        else
            open(nunit,file=prefix(:lp)//dext(:l_ext),status='unknown',iostat=status)
            if(status /= 0) then
                write(*,*)'COULD NOT OPEN: ',prefix(:lp)//dext(:l_ext)
                write(*,*)'  Try again...'
                close(nunit)
                cycle get_prefix
            end if
        end if 
    end if 
    exit get_prefix
end do get_prefix

return
end
