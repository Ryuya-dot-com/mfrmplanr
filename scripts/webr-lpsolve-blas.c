/* lpSolve loads libmyBLAS.so and looks up the unadorned names. Forward
   those six entry points to the Fortran BLAS shipped with the same webR. */
extern void dscal_(int *, double *, double *, int *);
extern void dcopy_(int *, double *, int *, double *, int *);
extern void daxpy_(int *, double *, double *, int *, double *, int *);
extern void dswap_(int *, double *, int *, double *, int *);
extern double ddot_(int *, double *, int *, double *, int *);
extern int idamax_(int *, double *, int *);

void dscal(int *n, double *a, double *x, int *incx) {
    dscal_(n, a, x, incx);
}
void dcopy(int *n, double *x, int *incx, double *y, int *incy) {
    dcopy_(n, x, incx, y, incy);
}
void daxpy(int *n, double *a, double *x, int *incx, double *y, int *incy) {
    daxpy_(n, a, x, incx, y, incy);
}
void dswap(int *n, double *x, int *incx, double *y, int *incy) {
    dswap_(n, x, incx, y, incy);
}
double ddot(int *n, double *x, int *incx, double *y, int *incy) {
    return ddot_(n, x, incx, y, incy);
}
int idamax(int *n, double *x, int *incx) {
    return idamax_(n, x, incx);
}
