program gkafit

implicit none
integer :: i
integer, parameter :: n = 10
double precision :: lambda
double precision :: T(n)
double precision :: tofc(n)
double precision :: tofh(n)
double precision :: l(n)
double precision :: S(n)
double precision :: G(2)
double precision :: num, den, res
double precision, parameter :: R = 8.314d-03
double precision :: alpha(n)

data alpha / 0.00218d+00, 0.00425d+00, 0.00639d+00, 0.00823d+00, &
             0.00969d+00, 0.01092d+00, 0.01187d+00, 0.01271d+00, &
             0.01361d+00, 0.01473d+00 /

open(unit=60,file='exp.dat',status='old')

write(*,*) 'input the value of lambda'
read(*,*) lambda
l = lambda * alpha

read(60,*) 
do i = 1, n
 read(60,*) T(i), tofc(i), tofh(i), S(i)
end do

! call the fitting subroutine
G(1) = 80.0
G(2) = 80.0
call curvefit(n,2,G,60,1.0d-04,100,1,T,tofc,tofh,l,S)

end program gkafit

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

subroutine curvefit(n,np,param,nu,tol,maxiter,iw,x,tofc,tofh,l,y)

implicit none
integer          :: n, np, nu, maxiter, iw
integer          :: i, iter, nbis, ig
double precision :: x(n), y(n)
double precision :: tofc(n), tofh(n), l(n)
double precision :: param(np), parold(np)
double precision :: corr(np), corr_max(1)
double precision :: gtd(np), gtg(np,np)
double precision :: gtginv(np,np), tol
double precision :: rootmsq, ssqnew, ssqold
logical(4)       :: lfit
double precision, external :: modfunc
double precision, dimension(:),   allocatable :: d
double precision, dimension(:,:), allocatable :: g
integer, parameter :: maxbis = 10 


write(*,*) ' ** Entering curvefit subroutine **'
write(*,*)
write(*,100) n
write(*,101) np
write(*,102) maxiter
write(*,103) tol
write(*,*)
100 format('    number of points     ',1I0)
101 format('    number of parameters ',1I0)
102 format('    max iterations       ',1I0)
103 format('    fit tolerance        ',1P,1E7.1)
 
! fill arrays with data from file
allocate ( d(n), g(n,np) )

if(iw.ge.1) write(*,10)

iter = 0
do 
nbis = 0

! form the d vector and calculate the sum
!  of the square of the residuals
ssqold = 0.0d+00
do i = 1, n
 d(i) = y(i) - modfunc(0,np,x(i),param,tofc(i),tofh(i),l(i))
 ssqold = ssqold + d(i)**2
end do

! form the g matrix
g = 0.0d+00
do i = 1, n
 do ig = 1, np
  g(i,ig) = modfunc(ig,np,x(i),param,tofc(i),tofh(i),l(i))
 end do
end do

! form gtd vector and gtg matrix
gtd = matmul(d,g)
gtg = matmul(transpose(g),g)

! find the inverse of gtg
gtginv = gtg
call invert_matrix(np,gtginv)

! find increment vector m
corr = matmul(gtginv,gtd)
 
do
! create new parameters and compute new RMS
 parold = param
 param = parold + corr
 ssqnew = 0.0d+00
 do i = 1, n
  ssqnew = ssqnew + ( y(i) - modfunc(0,np,x(i),param,tofc(i),tofh(i),l(i)) )**2
 end do  

! test for convergence; if not converged, bisect
! the correction and recompute corrected values
 if((ssqnew-ssqold).le.1.0d-04) then
  exit
 else
  nbis = nbis + 1
  if(nbis.gt.maxbis) exit
  corr = 0.5d+00 * corr
 end if
 
end do

if(iw.ge.2) write(*,200) param
200 format(' parameters: ',2e10.2)

rootmsq = sqrt(ssqold)

! check if parameter corrections are smaller than cutoff
corr_max = maxval(abs(corr))

iter = iter + 1
if(iter.gt.maxiter) stop ' too many iterations'
if(iw.ge.1) write(*,11) iter, nbis, corr_max, rootmsq
 
if(corr_max(1).lt.tol) then
 lfit = .true.
 write(*,*) ' fit successful'
 write(*,*)
 exit
end if

end do

if(lfit) then
 write(*,*) ' Final fitting parameters'
do i = 1, np
 write(*,'(1F12.6,5X,1F12.6)') param(i), corr(i)
end do
 write(*,*)
 open(unit=62,file='fit.dat',status='replace')
 write(62,*) '# x, y, y(fit)'
 do i = 1, n
  write(62,'(1F12.6,2(2X,1F12.6))') x(i), y(i), modfunc(0,np,x(i),param,tofc(i),tofh(i),l(i))
 end do
 close(62)
end if

10 format(' iteration    bisections    max |corr|   RMS residuals')
11 format(3X,1I3,12X,1I2,8X,1P,1E9.3,6X,1P,1E9.3)

write(*,*) ' ** Exiting curvefit subroutine **'
 
deallocate(d,g)

return

end subroutine curvefit

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

subroutine invert_matrix(n,A)
!
! Return the inverse of a matrix
! by finding its LU decomposition
!
implicit none
integer          :: n, info
integer          :: ipiv(n)
double precision :: A(n,n)
double precision :: work(n)

! compute LU factorization
call dgetrf(n,n,A,n,ipiv,info)
if(info.ne.0) stop 'inversion failed'

! compute the inverse using the LU factorization from dgetrf
call dgetri(n,A,n,ipiv,work,n,info)
if(info.ne.0) stop 'inversion failed'

end subroutine invert_matrix

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

double precision function modfunc(l,m,x,p,tc,th,lambda)
!
! Model function and its derivatives
! 
implicit none
integer          :: l, m, i
double precision :: num, den
double precision :: p(m), res, x
double precision :: tc, th, lambda
double precision, parameter :: R = 8.314d-03

select case(l)

case(0)
num = tc + lambda * exp(-p(1)/(R*x))
den = tc + th + lambda * ( exp(-p(1)/(R*x)) + exp(-p(2)/(R*x)) )
res = num / den

case(1)
num = lambda * ( th*exp(p(2)/(R*x)) + lambda ) *  exp((p(1)+p(2))/(R*x) ) 
den = R*x * ( (tc+th) * exp((p(1)+p(2))/(R*x)) + lambda * &
            ( exp(p(1)/(R*x)) + exp(p(2)/(R*x)) ) )**2 
res = -num / den

case(2)
num = lambda * ( lambda*exp(-p(1)/(R*x)) + tc ) *  exp(-p(2)/(R*x) )
den = R*x * ( tc + th + lambda * &
            ( exp(-p(1)/(R*x)) + exp(-p(2)/(R*x)) ) )**2 
res = num / den

end select

modfunc = res

return 

end function modfunc
