#ifndef NSP_INC_MEX 
#define NSP_INC_MEX 

#define INTERSIZ 256

#ifdef __cplusplus
extern "C" { 
#endif 
  
#include "nsp/math.h"
#include "nsp/sciio.h"
#include "nsp/interf.h"
#ifdef  PACKAGE
  /* remove defines from config.h not to conflict with other 
   * included packages 
   */
#undef PACKAGE
#undef PACKAGE_BUGREPORT 
#undef PACKAGE_NAME
#undef PACKAGE_STRING
#undef PACKAGE_TARNAME
#undef PACKAGE_VERSION
#undef VERSION
#endif 

  /**
   * mxArray: 
   *
   * object used in mex interfaces. This is just an alias (through 
   * typedef) of #NspObject.
   */

  typedef NspObject mxArray ;
  typedef int mxLogical; /* should be int on Nsp */
  typedef char mxChar;

  typedef void mexfun(int nlhs, mxArray *plhs[], int nrhs, const mxArray *prhs[]);
  /* typedef void mexfun(int nlhs, mxArray *plhs[], int nrhs,mxArray *prhs[]); */

  typedef enum { mxREAL, mxCOMPLEX } mxComplexity; 

#ifndef __cplusplus
#ifdef MEXLIB
  /* should not be inserted when compiling suitesparse */
#endif
#endif

  typedef int boolv;

  
#ifndef true 
#define true TRUE 
#endif 
#ifndef false 
#define false FALSE
#endif 

  extern void _mxAssert(char *mess,int line,const char *file);
#define mxAssert(cond,mess) if ( !(cond) ) _mxAssert(mess,__LINE__,__FILE__) ;
  extern int nsp_mex_wrapper(Stack stack, int rhs, int opt, int lhs,mexfun *mexfunction);
  extern double *mxGetPr (const mxArray *ptr);
  extern double *mxGetPi (const mxArray *ptr);
  extern int mxGetM (const mxArray *ptr);
  extern int mxGetN (const mxArray *ptr);
  extern int mxIsString (const mxArray *ptr);
  extern int mxIsNumeric (const mxArray *ptr);
  extern int mxIsFull (const mxArray *ptr);
  extern int mxIsSparse (const mxArray *ptr);
  extern int mxIsComplex (const mxArray *ptr);
  extern double mxGetScalar (const mxArray *ptr);
  extern void mexErrMsgTxt (const char *error_msg);
  extern void mexErrMsgIdAndTxt(const char *id,const char *error_msg);
  extern void mexWarnMsgIdAndTxt(const char *id,const char *error_msg);

  extern mxArray *mxCreateFull (int m, int n, int it);
  extern mxArray *mxCreateDoubleMatrix(int m, int n,  mxComplexity it);

  /* extern void *mxCalloc (unsigned int n, unsigned int size); */
  extern void *mxCalloc (size_t n, size_t size);

  extern int mxGetString (const mxArray *ptr, char *str, int strl);
  extern void mxFreeMatrix (mxArray *ptr);
  extern void mxFree (void *ptr);
  extern int mexAtExit(void (*ExitFcn)(void));

  extern mxArray *mxCreateSparse(int m, int n, int nzmax, 
				 mxComplexity ComplexFlag);

  extern mxArray *mxCreateString(const char *string);

  extern int *mxGetJc(const mxArray *ptr);
  extern int *mxGetIr(const mxArray *ptr);
  extern boolv mxIsChar(const mxArray *ptr);

  extern int mxGetNumberOfDimensions (const mxArray *ptr);
  extern int mxGetNumberOfFields (const mxArray *ptr);
  extern int mxGetNumberOfElements(const mxArray *ptr);
  extern boolv mxIsStruct(const mxArray *ptr);
  extern mxArray *mxCreateStructMatrix(int m, int n, int nfields, const char **field_names);
  extern double mxGetInf(void);
  extern double mxGetNaN(void);
  extern double mxGetEps(void);
  extern boolv mxIsInf(double x);
  extern boolv mxIsFinite(double x);
  extern boolv mxIsNaN(double x);
  extern double mxGetScalar(const mxArray *ptr);
  extern mxArray *mxGetField (const mxArray *pa, int i,const char *fieldname);
  extern void mxSetField (mxArray *pa, int i, const char *fieldname, mxArray *value);
  extern void mexWarnMsgTxt(const char *error_msg);
  extern boolv mxIsCell (const mxArray *ptr);
  extern mxArray *mxGetCell(const mxArray *ptr, int index);
  extern void mxSetCell(mxArray *ptr, int index, mxArray *value);
  extern mxArray *mxCreateCellMatrix(int m, int n);
  extern char *mxArrayToString(const mxArray *ptr);

#define mexPrintf Sciprintf
  
#ifndef MEXLIB 
  /* typedef int NspMatrix; */
#endif 

  /* this must be done after the followind id's have 
   * been initialized 
   */

  typedef enum { mxUNKNOWN_CLASS ,
		 mxCELL_CLASS  ,
		 mxSTRUCT_CLASS,
		 mxCHAR_CLASS  ,
		 mxLOGICAL_CLASS,
		 mxDOUBLE_CLASS ,
		 mxOBJECT_CLASS ,
		 mxSPARSE_CLASS ,
		 mxSINGLE_CLASS ,
		 mxINT8_CLASS  ,
		 mxUINT8_CLASS ,
		 mxINT16_CLASS ,
		 mxUINT16_CLASS,
		 mxINT32_CLASS ,
		 mxUINT32_CLASS,
		 mxINT64_CLASS ,
		 mxUINT64_CLASS,
		 mxOPAQUE_CLASS,
		 mxFUNCTION_CLASS
  } mxClassID;

  extern mxClassID mxGetClassID(const mxArray *ptr) ;

  extern void *mxMalloc(size_t n);
  extern void mxDestroyArray(mxArray *ptr);
  extern void mxDestroyNamedArray(mxArray *ptr);

  extern mxArray *mxCreateCellArray(int ndim, const int *dims);
  extern int mxCalcSingleSubscript(const mxArray *ptr, int nsubs,const int *subs);extern const char * mxGetName(const mxArray *ptr) ;

  extern int mexPutVariable(const char *workspace, const char *var_name,mxArray *array_ptr);

  extern mxArray *mxCreateCharMatrixFromStrings(int m, const char **str);

  extern int mexCallMATLAB(int nlhs, mxArray *plhs[], int nrhs,mxArray *prhs[],const char *command_name);
#define mexCallNsp mexCallMATLAB
#define mexCallScilab mexCallMATLAB

  extern mxArray *mxDuplicateArray(const mxArray *in);
  extern void mxSetName(mxArray *array_ptr,const char *var_name);
  extern int mexPutArray( mxArray *array_ptr,const char *workspace);
  extern int mexEvalString( char *command);
  extern int *mxGetDimensions(const mxArray *ptr);
  extern int mxSetNzmax( mxArray *array_ptr,int n);
  extern int mxGetNzmax(const mxArray *array_ptr);


  extern mxArray *mxCreateScalarDouble(double value);
  extern mxArray *mxCreateDoubleScalar(double value);
  extern boolv mxIsEmpty(const mxArray *array_ptr);
  extern void mexMakeArrayPersistent(mxArray *array_ptr);
  extern mxArray *mxCreateLogicalScalar(mxLogical value);
  extern void mexMakeMemoryPersistent(void *ptr);
  extern boolv mxIsLogicalScalarTrue(const mxArray *array_ptr);
  extern void mexLock(void); 
  extern void mexUnlock(void); 
  extern boolv mexIsLocked(void);
  extern boolv mxIsLogicalScalar(const mxArray *array_ptr);
  extern boolv mxIsLogical(const mxArray *array_ptr);

  extern const char *mxGetFieldNameByNumber(const mxArray *array_ptr, 
					    int field_number);

  extern void *mxGetData(const mxArray *array_ptr);

  extern mxArray *mxCreateCharArray(int ndim, const int *dims);

  extern mxArray *mxGetFieldByNumber(const mxArray *array_ptr, int index, 
				     int field_number);

  extern int mxGetElementSize(const mxArray *array_ptr);
  extern mxChar *mxGetChars(const mxArray *array_ptr);

  extern mxLogical *mxGetLogicals(const mxArray *array_ptr);

  extern const char *mxGetClassName(const mxArray *array_ptr);

  
  extern boolv mxIsSharedArray(const mxArray *array_ptr);
  extern void mxUnshareArray(const mxArray *array_ptr);

  extern mxArray *mxCreateLogicalArray(int ndim, const int *dims);
  extern mxArray *mxCreateLogicalMatrix(int m, int n);

  extern boolv mxIsDouble(const mxArray *array_ptr);

  extern boolv mxIsInt8(const mxArray *array_ptr);
  extern boolv mxIsInt16(const mxArray *array_ptr);
  extern boolv mxIsInt32(const mxArray *array_ptr);
  extern boolv mxIsInt64(const mxArray *array_ptr);
  extern boolv mxIsUint8(const mxArray *array_ptr);
  extern boolv mxIsUint16(const mxArray *array_ptr);
  extern boolv mxIsUint32(const mxArray *array_ptr);
  extern boolv mxIsUint64(const mxArray *array_ptr);


  extern mxArray *mxCreateStructArray(int ndim, const int *dims, int nfields,
				      const char **field_names);

  extern mxArray *mexGetVariable(const char *workspace, const char *var_name);
  extern mxArray *mexGetVariablePtr(const char *workspace, const char *var_name);
  extern mxArray *mexGetArray(const char *name, const char *workspace);
  extern void mxSetLogical(mxArray *array_ptr);

  extern void mxSetData(mxArray *array_ptr, void *pr);
  extern void mxSetPr(mxArray *array_ptr, double *pr);
  extern void mxSetJc(mxArray *array_ptr, int *jc);
  extern void mxSetIr(mxArray *array_ptr,int *ir);
  extern void *mxRealloc(void *ptr, size_t size);
  extern void mxSetPi(mxArray *array_ptr, double *pi);

  typedef int mwSize; 
  typedef int mwIndex; 

  extern void mxSetN(mxArray *ptr, mwSize n);
  extern void mxSetM(mxArray *ptr, mwSize m);

  extern mxArray *mxCreateSparseLogicalMatrix(int m, int n, int nzmax);

  extern mxArray *mxCreateNumericArray(int ndim, const int *dims, 
				       mxClassID xclass,mxComplexity ComplexFlag);
  extern void mxSetFieldByNumber(mxArray *array_ptr, int index,  
				 int field_number, mxArray *value);

  extern void mxFreeSparseMtlbTriplet(const mxArray *ptr);
  extern void mxSparseMtlbTripletTonsp(const mxArray *ptr) ;

  extern void mexSetTrapFlag(int trapflag);

  extern int mexCheck(const char *str,int nbvars) ;

  extern void *mat2fort(const mxArray *ptr, int m, int n);
  extern mxArray *fort2mat(void *data,int lda, int m, int n);

#ifdef __cplusplus
}
#endif 

#endif /* NSP_MEX */




