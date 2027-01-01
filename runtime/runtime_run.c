// File: mumps/runtime/runtime_run.c
//
// module runtime - run it

/*      Copyright (c) 1999 - 2014
 *      Raymond Douglas Newman.  All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 *
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 * 3. Neither the name of Raymond Douglas Newman nor the names of the
 *    contributors may be used to endorse or promote products derived from
 *    this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDER AND CONTRIBUTORS "AS IS"
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE
 * LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 * CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 * ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF
 * THE POSSIBILITY OF SUCH DAMAGE.
 *
 */


#include <stdio.h>                              // always include
#include <stdlib.h>                             // these two
#include <sys/types.h>                          // for u_char def
#include <string.h>
#include <strings.h>
#include <ctype.h>
#include <unistd.h>				// for sleep
#include <errno.h>                              // error stuf
#include <limits.h>
#include <math.h>				// maths functions
#include <time.h>                           	// for time()
#include "mumps.h"                              // standard includes
#include "proto.h"
#include "rbuf.h"                              // standard prototypes
#include "error.h"				// standard errors
#include "opcodes.h"				// the op codes
#include "compile.h"				// for XECUTE
#include "symbol.h"				// for fast symbol stuf
#include "tp.h"				// transactions
#include "database.h"				// for gbd def

// This module is the main run-time dispatch. It starts interpreting
// at the opcode pointed to by mumpspc updating it as it goes.

extern u_char *localvar_op;

static
void* ALIGN_STRUCT(void *p_ptr, long *p_ssp)
{
  unsigned long long uptr;
  unsigned int diff;

  uptr = (unsigned long long) p_ptr;
  // 01234567
  // ..^.....
  if (uptr & (sizeof(void*) -1))
  { diff = sizeof(void*) - (uptr & (sizeof(void*) - 1));
    uptr   += diff;
    *p_ssp += diff;
  }
  return (void *) uptr;
}

extern void Bits_Init();

short run(long savasp, long savssp)		// run compiled code
{ int opc;					// current opcode
  int infor = 0;				// for flag
  int offset;					// for DO, GO, JOB offset
  short s;					// for function returns
  short t;					// for function returns
  int i;					// a handy int
  int j;					// and another
  int args;					// num arguments
  int flag;					// a random flag
  cstring *cptr;				// a cstring ptr
  cstring *ptr1 = NULL;				// a cstring ptr
  cstring *ptr2;				// a cstring ptr
  cstring *tmp;					// and another
  mvar *var;					// an mvar pointer
  mvar *var2;					// an mvar pointer
  u_char *p;					// usefull ptr
  short var_undefined = VAR_UNDEFINED;		// for CMDO undefined vars
  //chr_q rou;					// a routine name
  //chr_q tag;					// a tag name
  chr_x rou;					// a routine name
  chr_x tag;					// a tag name
  u_char ztag[MAX_NAME_BYTES+1];                // ziped tag name
  var_u *list;					// pointer to chr_q things
  rbd *rouadd;					// routine pointer
  do_frame *curframe;				// a do frame pointer
  long asp;					// copy of asp
  long ssp;					// and ssp
  u_char temp[256];				// some temp storage
  for_stack *forx;				// point at a for stack
  //chr_q *vt;					// pointer for var tab
  chr_x *vt;					// pointer for var tab
  struct ST_DATA *data;				// for direct symbol access
  int symbol_malloced;                          // symbol was malloc()-ed
  int skip2ndarg = 0;                           // skip 2nd arg in $ZSEND
  cstring *unkrou;                              // "%Unknown"
  u_char unktmp[sizeof(short)+MAX_NAME_BYTES];  // buffer for unkrou cstring
  double d;                                     // a handy double
  static int initBits = 1;                      // init ZBIT functions
  u_char jobstr[MAX_STR_LEN];                   // job command string (P.Ottis)


  unkrou = (cstring *) &unktmp;                 // setup "%Unknown" cstring
  X_set("%Unknown", &unkrou->buf[0], 8);
  unkrou->len = 8;

  if (initBits)
  { Bits_Init();
    initBits = 0;
  }

  asp = savasp;
  ssp = savssp;

  while (TRUE)					// keep going till done
  { if (ssp >= MAX_SSTK)			// check ssp
    mv1_panic("String Stack overflow in runtime!!"); // die
    if (partab.jobtab->attention)		// any attention thingys
    { s = attention();				// do it
      if (tp_level && (TPG_Conflicted() ||	// read inconsistent data
                       (s == -(ERRZ103+ERRMLAST))))
      { j = 1;					// transaction restart
	goto tp_restart;
      }
      if (s == BREAK_NOW)			// funnee debug stuf
      { if (Debug(asp, ssp, -1) == OPHALT)
        { return OPHALT;			// go away if reqd
        }
        continue;				// or start again
      }
      if (s > 0)
      { return s;				// return other than error
      }
      if ((s < 0) ||
          (partab.jobtab->error_frame >
           partab.jobtab->cur_do)) 		// if we have an error
      { savasp = partab.jobtab->dostk[partab.jobtab->cur_do].asp;
        savssp = partab.jobtab->dostk[partab.jobtab->cur_do].ssp;
        ssp = savssp;				// restore ssp
        asp = savasp;				// and asp
        infor = 0;				// cancel any for loops
        if (!partab.jobtab->error_frame)
        { partab.jobtab->error_frame = partab.jobtab->cur_do; // set $ST(-1)
          bcopy(&partab.jobtab->dostk[partab.jobtab->cur_do],
	        &partab.jobtab->dostk[STM1_FRAME],
	        sizeof(do_frame));		// save for ron
	}
	if (s == -(ERRMLAST+ERRZ51))	        // if it's a control c
	{ partab.jobtab->io = 0;                // $IO = 0
	}
	partab.jobtab->dostk[partab.jobtab->cur_do].pc = mumpspc; // save pc
        cptr = (cstring *) &sstk[ssp];          // where we will put it
	var = &partab.src_var;		        // a spare mvar
	var->volset = 0;			// local var
	var->uci = UCI_IS_LOCALVAR;		// ditto

	flag = 0;				// say no error here
	if (s)
	{ flag = Set_Error(s, ptr1, cptr);	// set $ECODE if reqd
	}

	cptr->len = 0;				// clear the cstring
        X_set("$ETRAP\0\0", &var->name.var_cu[0], 8); // $ET
        var->slen = 0;				// setup for $ETRAP
        t = ST_Get(var, cptr->buf);		// get it
	if (t < 0)
	{ t = 0;				// ignore undefined
	}
        cptr->len = t;				// save the length
        ssp = ssp + cptr->len + sizeof(short) + 1; // point past it
	p = &sstk[ssp];				// some space
	comp_ptr = p;				// call it a compile ptr

	if ((cptr->len) && (!flag))		// if there is something there
						// and no prev err at this lev
	{ source_ptr = cptr->buf; 		// where the data is
	  parse();				// compile it
	  partab.jobtab->etrap_at = partab.jobtab->cur_do; // remember current
	}
	partab.jobtab->dostk[partab.jobtab->cur_do].endlin = comp_ptr;
	if ((partab.jobtab->dostk[partab.jobtab->cur_do].type)
	  == TYPE_EXTRINSIC)
	{ *comp_ptr++ = OPSTR;			// string follows
	  *comp_ptr++ = 0;			// these were
	  *comp_ptr++ = 0;			// *((short *)comp_ptr)++ = 0
	  *comp_ptr++ = '\0';			// null terminated
	  *comp_ptr++ = CMQUITA;		// quit with arg
	}
	else if ((partab.jobtab->dostk[partab.jobtab->cur_do].type)
	  != TYPE_RUN)
	{ *comp_ptr++ = CMQUIT;			// quit without arg
	}
	*comp_ptr++ = ENDLIN;			// JIC
	*comp_ptr++ = ENDLIN;			// JIC
	i = (comp_ptr - p); 			// get the length
	ssp = ssp + i; 				// point past it
	mumpspc = p;				// new pc
	savasp = asp;
	savssp = ssp;
      }
    }

	// WHAT FOLLOWS IS THE MAIN INTERPRETER LOOP

    opc = *mumpspc++;				// get an opcode
    // fprintf(stderr, "\r\nopc=%d", opc);
    switch (opc)				// dispatch on it
    { case ENDLIN:				// end of line
	if (*mumpspc == ENDLIN)
	{ return ENDLIN;			// two in a row is end of rou
	}
	break;					// go for more
      case OPHALT:				// HALT
	CleanJob(0);				// remove all locks etc
	return OPHALT;				// all done
      case OPERROR:				// ERROR
    	ASSERT(sizeof(s) == 2);
   	bcopy(mumpspc, &s, sizeof(s));
    	mumpspc += sizeof(s);
    	ERROR(s)
	//ERROR(*((short *)mumpspc)++)		// return the error
      case OPNOT:				// unary not
	i = cstringtob((cstring *)astk[--asp]); // get the arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '0';			// assume false
	cptr->buf[1] = '\0';			// null terminate
	if (i == 0)
	{ cptr->buf[0] = '1';			// or maybe true
	}
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPENDC:				// end of command
	asp = savasp;				// restore asp
	ssp = savssp;				// and ssp
	isp = partab.jobtab->dostk[partab.jobtab->cur_do].isp; // and isp
	break;
      case JMP0:				// jump if false
    	ASSERT(sizeof(s) == 2);
    	bcopy(mumpspc, &s, sizeof(s));
    	mumpspc += sizeof(s);
	//s = *((short *)mumpspc)++;		// get the offset
	if (cstringtob((cstring *)astk[--asp]) == 0)
	{ mumpspc = mumpspc + s;		// jump if reqd
	}
	break;
      case OPIFN:				// if - no args
	partab.jobtab->commands++;		// count a command
	if (partab.jobtab->test == 0)		// check $TEST
	{ if (infor)
	  { i = 1;				// offset for standard FORs
	    if ((((for_stack *) astk[savasp-1])->type & 7) == FOR_TYP_0)
	    { i = 3;				// FOR0 is a bit different
	      ssp = savssp;
	      asp = savasp;
	    }
	    mumpspc = ((for_stack *) astk[savasp-1])->quit - i;
	  }
	  else
	  { mumpspc =
	      partab.jobtab->dostk[partab.jobtab->cur_do].endlin;
	  }
	}
	break;
      case OPIFA:				// if with args
      case OPIFI:				// if indirect
	partab.jobtab->commands++;		// count a command
	partab.jobtab->test = 1;		// set $TEST
	if (cstringtob((cstring *)astk[--asp]) == 0)
	{ partab.jobtab->test = 0;		// clear $TEST
	  if (opc == OPIFI)			// indirect
      	  { // ASSERT(sizeof(isp) == sizeof(long)); 
	    bcopy(mumpspc, &isp, sizeof(isp));	// restore the isp
            mumpspc += sizeof(isp);
	    //isp = *((int *)mumpspc)++;
          }
	  if (infor)
	  { i = 1;				// offset for standard FORs
	    if ((((for_stack *) astk[savasp-1])->type & 7) == FOR_TYP_0)
	    { i = 3;				// FOR0 is a bit different
	      ssp = savssp;
	      asp = savasp;
	    }
	    mumpspc = ((for_stack *) astk[savasp-1])->quit - i;
	  }
	  else
	  { mumpspc =
	      partab.jobtab->dostk[partab.jobtab->cur_do].endlin;
	  }
	}
	else if (opc == OPIFI)			// indirect
	{ // mumpspc += sizeof(long);           // skip the stored isp
          mumpspc += sizeof(isp);		// skip the stored isp
	}
	break;
      case OPELSE:				// else
	partab.jobtab->commands++;		// count a command
	if (partab.jobtab->test != 0)		// check $TEST
	{ if (infor)
	  { i = 1;				// offset for standard FORs
	    if ((((for_stack *) astk[savasp-1])->type & 7) == FOR_TYP_0)
	    { i = 3;				// FOR0 is a bit different
	      ssp = savssp;
	      asp = savasp;
	    }
	    mumpspc = ((for_stack *) astk[savasp-1])->quit - i;
	  }
	  else
	  { mumpspc =
	      partab.jobtab->dostk[partab.jobtab->cur_do].endlin;
	  }
	}
	break;
      case OPADD:				// add
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *)astk[--asp];
	ptr2 = (cstring *)astk[--asp];
	p = ptr2->buf;
        s = ncopy(&p, temp);
	if (s < 0) ERROR(s)
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	s = runtime_add((char *) cptr->buf, (char *) temp);
	if (s < 0) ERROR(s)
	cptr->len = s;				// save length
	ssp = ssp + s + sizeof(short) + 1;	// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;					// done

      case OPSUB:				// subtract
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	p = ptr2->buf;
        s = ncopy(&p, &temp[1]);
	if (s < 0) ERROR(s)
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	temp[0] = '-';
        s = 0;
	if ((temp[1] == '0') && (temp[2] == '\0'))
	{ s = 1;
	}
	else if (temp[1] == '-')
	{ s = 2;
	}
	s = runtime_add((char *) cptr->buf, (char *) &temp[s]);
	if (s < 0) ERROR(s)
	cptr->len = s;				// save length
	ssp = ssp + s + sizeof(short) + 1;	// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;					// done

      case OPMUL:				// multiply
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *)astk[--asp];
	ptr2 = (cstring *)astk[--asp];
	p = ptr2->buf;
        s = ncopy(&p, temp);
	if (s < 0) ERROR(s)
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	s = runtime_mul((char *) cptr->buf, (char *) temp);
	if (s < 0) ERROR(s)
	cptr->len = s;				// save length
	ssp = ssp + s + sizeof(short) + 1;	// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;					// done

      case OPDIV:				// divide
      case OPINT:				// integer divide
      case OPMOD:				// modulus
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	p = ptr2->buf;
        s = ncopy(&p, temp);
	if (s < 0) ERROR(s)
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	s = runtime_div((char *) cptr->buf, (char *) temp, opc);
	if (s < 0) ERROR(s)
	cptr->len = s;				// save length
	ssp = ssp + s + sizeof(short) + 1;	// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;					// done

      case OPPOW:				// to the power
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	p = ptr2->buf;
        s = ncopy(&p, temp);
	if (s < 0) ERROR(s)
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	s = runtime_power((char *) cptr->buf, (char *) temp);
	if (s < 0) ERROR(s)
	cptr->len = s;				// save length
	ssp = ssp + s + sizeof(short) + 1;	// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;					// done

      case OPCAT:				// concatenate
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	if ((ptr1->len + ptr2->len) > MAX_STR_LEN)
	  ERROR(-ERRM75)			// string too long

	if ( ((u_char *) ptr1 >= partab.sstk_start) && // if at or after sstk
             ((u_char *) ptr1 < partab.sstk_last) && // and before end of sstk
	     ( (mumpspc < partab.sstk_start) || (mumpspc > partab.sstk_last) ))
		// ensure the mumpspc isn't also on the string stack
	  cptr = ptr1;				// use it in place
	else
	{ cptr = (cstring *) &sstk[ssp];	// where we will put it
	  i = mcopy(ptr1->buf, cptr->buf, ptr1->len); // copy first string
	  if (i < 0) ERROR(i)			// check for error
	  cptr->len = i;			// save the length
	}
	s = mcopy(ptr2->buf, &cptr->buf[cptr->len], ptr2->len); // and the 2nd
	if (s < 0)  ERROR(s)			// check for error
	cptr->len = cptr->len + s;		// save the length
	ssp = ssp + cptr->len + sizeof(short) + 1; // point past it (sort of)
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case OPPLUS:				// unary pl
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *) astk[--asp];		// get source string ptr
	p = ptr1->buf;				// ptr for ncopy to play with
	s = ncopy(&p, cptr->buf);		// make a number
	cptr->len = s;				// save the length
	ssp = ssp + s + sizeof(short) + 1;	// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case OPMINUS:				// unary minus
	cptr = (cstring *) &sstk[ssp + 1];	// where we will put it
	ptr1 = (cstring *) astk[--asp];		// get source string ptr
	p = ptr1->buf;				// ptr for ncopy to play with
	s = ncopy(&p, cptr->buf);		// make a number
	if ((s > 1) || (cptr->buf[0] != '0'))	// if it's not zero
	{ if (cptr->buf[0] == '-')		// if there is a minus there
	  { s--;				// decrement count
	    cptr = (cstring *) ((u_char *) cptr + 1); // move up
	  }
	  else					// we need one
	  { s++;				// increment count
	    cptr = (cstring *) ((u_char *) cptr - 1); // move down
	    cptr->buf[0] = '-';			// stick in the minus
	  }
	}
	cptr->len = s;				// save the length
	ssp = ssp + s + sizeof(short) + 2;	// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPEQL:				// equals
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '0';			// assume false
	cptr->buf[1] = '\0';			// null terminate
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	if (ptr1->len == ptr2->len)		// if same length
	  if (bcmp( ptr1->buf, ptr2->buf, ptr1->len) == 0)
	    cptr->buf[0] = '1';			// they are the same
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPLES:				// less than
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	p = ptr2->buf;
        s = ncopy(&p, temp);
	if (s < 0) ERROR(s)
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	cptr->len = 1;				// the count
	cptr->buf[0] = runtime_comp((char *) cptr->buf, (char *) temp) ? '1' : '0'; //
	cptr->buf[1] = '\0';			// null terminate
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPGTR:				// greater than
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	p = ptr2->buf;
        s = ncopy(&p, temp);
	if (s < 0) ERROR(s)
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	cptr->len = 1;				// the count
	cptr->buf[0] = runtime_comp((char *) temp, (char *) cptr->buf) ? '1' : '0'; //
	cptr->buf[1] = '\0';			// null terminate
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPAND:				// and
	i = cstringtob((cstring *)astk[--asp]); // get second arg
	j = cstringtob((cstring *)astk[--asp]); // get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '0';			// assume false
	cptr->buf[1] = '\0';			// null terminate
	if ((i != 0) && (j != 0))
	  cptr->buf[0] = '1';			// result true
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPIOR:				// or
	i = cstringtob((cstring *)astk[--asp]); // get second arg
	j = cstringtob((cstring *)astk[--asp]); // get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '0';			// assume false
	cptr->buf[1] = '\0';			// null terminate
	if ((i != 0) || (j != 0))
	  cptr->buf[0] = '1';			// result true
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPCON:				// contains
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	i = Dfind3x(ptr1, ptr2, 1);		// check it
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = (i == 0) ? '0' : '1';	// store the result
	cptr->buf[1] = '\0';			// null terminate
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPFOL:				// follows
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '0';			// assume false
	cptr->buf[1] = '\0';			// null terminate
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	s = ptr1->len;				// length of first string
	if (s > ptr2->len) s = ptr2->len;	// get the smallest
	i = memcmp(ptr1->buf, ptr2->buf, s);	// compare them
	if (i > 0) cptr->buf[0] = '1';		// true
	if ((i == 0) && (ptr2->len < ptr1->len))
	  cptr->buf[0] = '1';			// also true
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPSAF:				// sorts after
	ptr2 = (cstring *) &sstk[ssp];		// where we put the second arg
	s = UTIL_Key_Build((cstring *) astk[--asp],
			   ptr2->buf);		// make a key out of it
	if (s < 0) ERROR(s)			// check for error
	ptr2->len = s;				// save the length
	ssp = ssp + s + sizeof(short) + 1;	// move ssp along
	ptr1 = (cstring *) &sstk[ssp];		// where we put the first arg
	s = UTIL_Key_Build((cstring *) astk[--asp],
			   ptr1->buf);		// make a key out of it
	if (s < 0) ERROR(s)			// check for error
	ptr1->len = s;				// save the length
	ssp = ssp + s + sizeof(short) + 1;	// move ssp along
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '1';			// assume true
	cptr->buf[1] = '\0';			// null terminate
	s = ptr1->len;				// length of first string
	if (s < ptr2->len) s = ptr2->len;	// get the smallest
	i = memcmp(ptr1->buf, ptr2->buf, s);	// compare them
	if (i <= 0) cptr->buf[0] = '0';		// false
	if ((i == 0) && (ptr2->buf > ptr1->buf))
	  cptr->buf[0] = '0';			// also false
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPPAT:				// pattern matches
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	s = patmat(ptr1, ptr2);			// do it
	if (s < 0) ERROR(s)			// check for error
	cptr->len = 1;				// the count
	cptr->buf[0] = '0' + s;			// s is either 1 or 0
	cptr->buf[1] = '\0';			// null terminate
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPHANG:				// hang
        LB_Clear(); RB_Floor();				// clear local buffers
	partab.jobtab->commands++;		// count a command
	d = cstringtod((cstring *)astk[--asp]); // get the arg
	s = DGP_Barrier();			// don't sleep on updates
	if (s < 0) ERROR(s)
	if (d < 0.001)				// less than 1ms
	{ SchedYield();				// give up slice
	  break;				// done
	}
	if (!isfinite(d) || d > UINT_MAX / 1000.0) ERROR(-ERRM28)
	i = MSleep((u_int)(1000 * d));		// sleep for d millisecs
	break;					// done

      case OPNEQL:				// not equals
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '1';			// assume true
	cptr->buf[1] = '\0';			// null terminate
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	if (ptr1->len == ptr2->len)		// if same length
	  if (bcmp( ptr1->buf, ptr2->buf, ptr1->len) == 0)
	    cptr->buf[0] = '0';			// they are not the same
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPNLES:				// not less than
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	p = ptr2->buf;
        s = ncopy(&p, temp);
	if (s < 0) ERROR(s)
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	cptr->len = 1;				// the count
	cptr->buf[0] = !runtime_comp((char *) cptr->buf, (char *) temp) ? '1' : '0'; //
	cptr->buf[1] = '\0';			// null terminate
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPNGTR:				// not greater than
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	p = ptr2->buf;
        s = ncopy(&p, temp);
	if (s < 0) ERROR(s)
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	cptr->len = 1;				// the count
	cptr->buf[0] = !runtime_comp((char *) temp, (char *) cptr->buf) ? '1' : '0'; //
	cptr->buf[1] = '\0';			// null terminate
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPNAND:				// nand
	i = cstringtob((cstring *)astk[--asp]); // get second arg
	j = cstringtob((cstring *)astk[--asp]); // get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '1';			// assume true
	cptr->buf[1] = '\0';			// null terminate
	if ((i != 0) && (j != 0))
	  cptr->buf[0] = '0';			// result false
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPNIOR:				// nor
	i = cstringtob((cstring *)astk[--asp]); // get second arg
	j = cstringtob((cstring *)astk[--asp]); // get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '1';			// assume true
	cptr->buf[1] = '\0';			// null terminate
	if ((i != 0) || (j != 0))
	  cptr->buf[0] = '0';			// result false
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPNCON:				// not contains
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	i = Dfind3x(ptr1, ptr2, 1);		// check it
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = (i == 0) ? '1' : '0';	// store the result
	cptr->buf[1] = '\0';			// null terminate
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPNFOL:				// not follows
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '1';			// assume true
	cptr->buf[1] = '\0';			// null terminate
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	s = ptr1->len;				// length of first string
	if (s > ptr2->len) s = ptr2->len;	// get the smallest
	i = memcmp(ptr1->buf, ptr2->buf, s);	// compare them
	if (i > 0) cptr->buf[0] = '0';		// false
	if ((i == 0) && (ptr2->len < ptr1->len))
	  cptr->buf[0] = '0';			// also false
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPNSAF:				// not sorts after
	ptr2 = (cstring *) &sstk[ssp];		// where we put the second arg
	s = UTIL_Key_Build((cstring *) astk[--asp],
			   ptr2->buf);		// make a key out of it
	if (s < 0) ERROR(s)			// check for error
	ptr2->len = s;				// save the length
	ssp = ssp + s + sizeof(short) + 1;	// move ssp along
	ptr1 = (cstring *) &sstk[ssp];		// where we put the first arg
	s = UTIL_Key_Build((cstring *) astk[--asp],
			   ptr1->buf);		// make a key out of it
	if (s < 0) ERROR(s)			// check for error
	ptr1->len = s;				// save the length
	ssp = ssp + s + sizeof(short) + 1;	// move ssp along
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '0';			// assume false
	cptr->buf[1] = '\0';			// null terminate
	s = ptr1->len;				// length of first string
	if (s < ptr2->len) s = ptr2->len;	// get the smallest
	i = memcmp(ptr1->buf, ptr2->buf, s);	// compare them
	if (i <= 0) cptr->buf[0] = '1';		// true
	if ((i == 0) && (ptr2->buf > ptr1->buf))
	  cptr->buf[0] = '1';			// also true
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case OPNPAT:				// notpattern matches
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	s = patmat(ptr1, ptr2);			// do it
	if (s < 0) ERROR(s)			// check for error
	cptr->len = 1;				// the count
	cptr->buf[0] = '0' + (!s);		// s is either 1 or 0
	cptr->buf[1] = '\0';			// null terminate
	ssp = ssp + sizeof(short) + 2;		// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case CMSET:				// set from within ()
	partab.jobtab->commands++;		// count a command
	var = (mvar *) astk[--asp];		// the destination
	ptr1 = (cstring *) astk[asp-1];		// source - leave asp alone
	if (var->uci == UCI_IS_LOCALVAR) 	// if it's local
	{ if (var->name.var_cu[0] == '$')
	    s = Vset(var, ptr1);		// do a special variable
	  else
	    s = ST_Set(var, ptr1);		// do it - local
	}
	else if (var->name.var_cu[0] == '$') 	// ssvn?
	  s = SS_Set(var, ptr1);		// do it - ssvn
	else
	{ bcopy( var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + var->slen);	        // update naked
	  s = DB_Set(var, ptr1);		// do it - global
	}
	if (s < 0) ERROR(s)			// complain on error
	break;

      case CMSETE:				// set $E() - 3 args
      case CMSETP:				// set $P() - 4 args
      case CMSETLIR:
      case CMSETLI:                             // set $LI() - 3 args
	partab.jobtab->commands++;		// count a command
	p = &sstk[ssp];				// some workspace
	j = cstringtoi((cstring *) astk[--asp]); // second numeric arg
	i = cstringtoi((cstring *) astk[--asp]); // first numeric arg
	if ((i > MAX_STR_LEN) || (j > MAX_STR_LEN))
                ERROR(-ERRM75) // check for too long
	ptr1 = NULL;				// SET $EXTRACT
	if (opc == CMSETP)
	{ ptr1 = (cstring *) astk[--asp];	// $PIECE delimiter
          if (((ptr1->len)*i > MAX_STR_LEN ) || ((ptr1->len)*j > MAX_STR_LEN))
            ERROR(-ERRM75)
	}
        else if (opc == CMSETLI || opc == CMSETLIR)
        { if (i < -1 || j < -1)
            ERROR(-(ERRMLAST+ERRZ74));
        }
	var = (mvar *) astk[--asp];		// the variable
	cptr = (cstring *) astk[asp-1];		// source - leave asp alone
	if (var->name.var_cu[0] == '$')		// can't do that
	  ERROR(-ERRM8)				// complain
	if (opc == CMSETP)			// need a delimiter?
	  s = DSetpiece(p, cptr, var, ptr1, i, j); // do a SET $P
	else if (opc == CMSETE)
	  s = DSetextract(p, cptr, var,	i, j);	// do a SET $E
        else                                    // must be a SET $LI
	  s = DSetlist(p, cptr, var, i, j, opc == CMSETLI && j == -1);	// do a SET $LI
	if (s < 0) ERROR(s)			// complain on error
	break;

      case OPNAKED:				// reset naked pointer
	var = (mvar *) astk[asp-1];		// get the variable
	if ((var->uci != UCI_IS_LOCALVAR) &&
	    (var->name.var_cu[0] != '$'))	// a real global
	{ bcopy( var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + var->slen);	        // update naked
	}
	break;					// done

      case CMFLUSH:				// flush typeahead
	SQ_Flush();				// doit
	break;					// and quit
      case CMREADS:				// read star
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
	var = (mvar *) astk[--asp];		// get the variable
	s = SQ_ReadStar(&i, -1);		// read it in
        if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf, i); 	// convert to string
	if (var->uci == UCI_IS_LOCALVAR)	// if it's local
	  s = ST_Set(var, cptr);		// do it - local
	else if (var->name.var_cu[0] == '$') 	// ssvn?
	  s = SS_Set(var, cptr);		// do it - ssvn
	else
	{ bcopy( var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + var->slen);	        // update naked
	  s = DB_Set(var, cptr);		// do it - global
	}
	if (s < 0) ERROR(s)			// complain on error
	break;
      case CMREADST:				// read star with timeout
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
	j = cstringtoi((cstring *)astk[--asp]); // get timeout
	var = (mvar *) astk[--asp];		// get the variable
	if (j < 0)				// check for negative
	{ j = 0;				// set to zero
	}
	s = SQ_ReadStar(&i, j);			// read it in
        if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf, i); 	// convert to string
	if (var->uci == UCI_IS_LOCALVAR)	// if it's local
	  s = ST_Set(var, cptr);		// do it - local
	else if (var->name.var_cu[0] == '$') 	// ssvn?
	  s = SS_Set(var, cptr);		// do it - ssvn
	else
	{ bcopy( var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + var->slen);	        // update naked
	  s = DB_Set(var, cptr);		// do it - global
	}
	if (s < 0) ERROR(s)			// complain on error
	break;
      case CMREAD:				// read
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
	var = (mvar *) astk[--asp];		// get the variable
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = SQ_Read(cptr->buf, -1, -1);		// read it in
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	if (var->uci == UCI_IS_LOCALVAR)	// if it's local
	  s = ST_Set(var, cptr);		// do it - local
	else if (var->name.var_cu[0] == '$') 	// ssvn?
	  s = SS_Set(var, cptr);		// do it - ssvn
	else
	{ bcopy( var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + var->slen);	        // update naked
	  s = DB_Set(var, cptr);		// do it - global
	}
	if (s < 0) ERROR(s)			// complain on error
	break;
      case CMREADT:				// read with timeout
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
	j = cstringtoi((cstring *)astk[--asp]); // get timeout
	if (j < 0)				// check for negative
	{ j = 0;				// set to zero
	}
	var = (mvar *) astk[--asp];		// get the variable
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = SQ_Read(cptr->buf, j, -1);		// read it in
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	if (var->uci == UCI_IS_LOCALVAR)	// if it's local
	  s = ST_Set(var, cptr);		// do it - local
	else if (var->name.var_cu[0] == '$') 	// ssvn?
	  s = SS_Set(var, cptr);		// do it - ssvn
	else
	{ bcopy( var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + var->slen);	        // update naked
	  s = DB_Set(var, cptr);		// do it - global
	}
	if (s < 0) ERROR(s)			// complain on error
	break;
      case CMREADC:				// read with count
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
	i = cstringtoi((cstring *)astk[--asp]); // get count
	var = (mvar *) astk[--asp];		// get the variable
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = SQ_Read(cptr->buf, -1, i);		// read it in
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	if (var->uci == UCI_IS_LOCALVAR)	// if it's local
	  s = ST_Set(var, cptr);		// do it - local
	else if (var->name.var_cu[0] == '$') 	// ssvn?
	  s = SS_Set(var, cptr);		// do it - ssvn
	else
	{ bcopy( var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + var->slen);	        // update naked
	  s = DB_Set(var, cptr);		// do it - global
	}
	if (s < 0) ERROR(s)			// complain on error
	break;
      case CMREADCT:				// read with count & timeout
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
	j = cstringtoi((cstring *)astk[--asp]); // get timeout
	i = cstringtoi((cstring *)astk[--asp]); // get count
	var = (mvar *) astk[--asp];		// get the variable
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = SQ_Read(cptr->buf, j, i);		// read it in
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	if (var->uci == UCI_IS_LOCALVAR)	// if it's local
	  s = ST_Set(var, cptr);		// do it - local
	else if (var->name.var_cu[0] == '$') // ssvn?
	  s = SS_Set(var, cptr);		// do it - ssvn
	else
	{ bcopy( var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + var->slen);	        // update naked
	  s = DB_Set(var, cptr);		// do it - global	
	}
	if (s < 0) ERROR(s)			// complain on error
	break;

      case CMWRTST:				// write star
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
	i = cstringtoi((cstring *)astk[--asp]);	// get the argument
	s = SQ_WriteStar((u_char) i);		// do it
        if (s < 0) ERROR(s)			// complain on error
        break;
      case CMWRTNL:                             // write !
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
        s = SQ_WriteFormat(SQ_LF);              // do it
        if (s < 0) ERROR(s)			// complain on error
        break;
      case CMWRTFF:                             // write #
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
        s = SQ_WriteFormat(SQ_FF);              // do it
        if (s < 0) ERROR(s)			// complain on error
        break;
      case CMWRTAB:                             // write ?expr
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
        i = cstringtoi((cstring *)astk[--asp]); // get the value
	if (i < 1)				// ingore junk
	{ break;
	}
        s = SQ_WriteFormat(i);                  // do it
        if (s < 0) ERROR(s)			// complain on error
        break;
      case CMWRTEX:                             // write expr
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before any I/O
	if (s < 0) ERROR(s)
        s = SQ_Write((cstring *)astk[--asp]);   // do it
        if (s < 0) ERROR(s)			// complain on error
        break;
      case CMUSE:				// use (args) ch, a1, a2, ...
	partab.jobtab->commands++;		// count a command
	//rou = 0;				// clear this
	X_Clear(rou);				// clear this
	args = (int) *mumpspc++;		// number of args
	ptr1 = (cstring *) NULL;		// default to nothing
	ptr2 = (cstring *) NULL;		// default to nothing
	i = 0;					// other parameters
	while (args)				// for each argument
	{ tmp = (cstring *) astk[--asp];	// get an argument
	  args--;				// count it
	  if (strncasecmp((const char *) tmp->buf, "terminator=", 11) == 0)
	  { ptr1 = (cstring *) &sstk[ssp];	// where we will put it
	    ptr1->len = mcopy(&tmp->buf[11], ptr1->buf, tmp->len - 11);
	    if (ptr1->len < 0) ERROR(ptr1->len) // die on error
	  }
	  else if (strncasecmp((const char *) tmp->buf, "output=", 7) == 0)
	  { ptr2 = (cstring *) &sstk[ssp+256];	// where we will put it
	    ptr2->len = mcopy(&tmp->buf[7], ptr2->buf, tmp->len - 7);
	    if (ptr2->len < 0) ERROR(ptr2->len) // die on error
	  }
	  else if (strncasecmp((const char *) tmp->buf, "escape", 6) == 0)
	    i |= SQ_USE_ESCAPE;
	  else if (strncasecmp((const char *) tmp->buf, "noescape", 8) == 0)
	    i |= SQ_USE_NOESCAPE;
	  else if (strncasecmp((const char *) tmp->buf, "echo", 4) == 0)
	    i |= SQ_USE_ECHO;
	  else if (strncasecmp((const char *) tmp->buf, "noecho", 6) == 0)
	    i |= SQ_USE_NOECHO;
	  else if (strncasecmp((const char *) tmp->buf, "disconnect", 10) == 0)
	    i |= SQ_USE_DISCON;
	  else if (strncasecmp((const char *) tmp->buf, "delete=none", 11) == 0)
	    i |= SQ_USE_DELNONE;
	  else if (strncasecmp((const char *) tmp->buf, "delete=back", 11) == 0)
	    i |= SQ_USE_DEL8;
	  else if (strncasecmp((const char *) tmp->buf, "delete=delete", 13) == 0)
	    i |= SQ_USE_DEL127;
	  else if (strncasecmp((const char *) tmp->buf, "delete=both", 11) == 0)
	    i |= SQ_USE_DELBOTH;
	  else if (strncasecmp((const char *) tmp->buf, "controlc", 8) == 0)
	    i |= SQ_CONTROLC;
	  else if (strncasecmp((const char *) tmp->buf, "nocontrolc", 10) == 0)
	    i |= SQ_NOCONTROLC;
	  else if (strncasecmp((const char *) tmp->buf, "controlt", 8) == 0)
	    i |= SQ_CONTROLT;
	  else if (strncasecmp((const char *) tmp->buf, "nocontrolt", 10) == 0)
	    i |= SQ_NOCONTROLT;
	  else if (strncasecmp((const char *) tmp->buf, "namespace=", 10) == 0)
	  { p = &tmp->buf[10];			// point past the =
	    for (j = 0; j < MAX_NAME_BYTES; j++)// scan the remainder
	    { if (!p[j]) break;			// quit when done
	      if ((!j) && (p[j] != '%') && (!isalpha(p[j])))
		ERROR(-ERRM36)			// complain if invalid
	      if ((j) && (!isalnum(p[j])))
		ERROR(-ERRM36)			// complain if invalid
	      ((u_char *)&rou)[j] = p[j];	// copy one char
	    }
	  }
	  else ERROR(-(ERRMLAST+ERRZ13))	// else error
	}
	j = cstringtoi((cstring *)astk[--asp]); // finally get chan#
	s = SQ_Use ( j, ptr1, ptr2, i );	// doit
        if (s < 0) ERROR(s)			// complain on error
	//if (rou != 0)				// if a routine was sepcified
	//{ partab.jobtab->seqio[partab.jobtab->io].namespace.var_qu = rou;
	if (!X_Empty(rou))			// if a routine was sepcified
	{ partab.jobtab->seqio[partab.jobtab->io].nmspace.var_xu = rou;
	}
        break;
      case CMOPEN:				// open, ch, p1, p2, to, mnspc
	partab.jobtab->commands++;		// count a command
	//rou = 0;				// clear this
	X_Clear(rou);				// clear this
	cptr = (cstring *) astk[--asp];		// get the namespace
	i = cstringtoi((cstring *)astk[--asp]); // get the timeout
	ptr2 = (cstring *) astk[--asp];		// get second string ptr
	ptr1 = (cstring *) astk[--asp];		// get first string ptr
	j = cstringtoi((cstring *)astk[--asp]); // get the ch#
	s = SQ_Open(j, ptr1, ptr2, i);		// doit
        if (s < 0) ERROR(s)			// complain on error
	if ((cptr->len) && (strncasecmp((const char *) cptr->buf, "namespace=", 10) == 0))
	{ p = &cptr->buf[10];			// point past the =
          for (i = 0; i < MAX_NAME_BYTES; i++)  // scan the remainder
          { if (!p[i]) break;                   // quit when done
            if ((!i) && (p[i] != '%') && (!isalpha(p[i])))
              ERROR(-ERRM36)                    // complain if invalid
            if ((i) && (!isalnum(p[i])))
              ERROR(-ERRM36)                    // complain if invalid
            ((u_char *)&rou)[i] = p[i];         // copy one char
          }
	}
	//partab.jobtab->seqio[partab.jobtab->io].namespace.var_qu = rou;
        partab.jobtab->seqio[j].nmspace.var_xu = rou;
	break;					// done
      case CMCLOSE:				// close chanel
	partab.jobtab->commands++;		// count a command
	j = cstringtoi((cstring *)astk[--asp]); // get the ch#
	s = SQ_Close(j);			// do it
        if (s < 0) ERROR(s)			// complain on error
	break;					// done

      case OPSTR:				// string follows in line
	astk[asp++] = mumpspc;			// store the address
	mumpspc = mumpspc +
		  ((cstring *)mumpspc)->len +
		  sizeof(short) + 1;		// point past the string
	break;
      case OPVAR:				// var name
        // fprintf(stderr,"\r\nOPVAR");
	s = buildmvar(&partab.src_var, 0, asp); // build mvar from the code
        if (s < 0) ERROR(s)			// complain on error
	asp = s;				// restore returned asp
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	if (partab.src_var.uci == UCI_IS_LOCALVAR)
	  s = ST_Get(&partab.src_var, cptr->buf); // do it - local
	else if (partab.src_var.name.var_cu[0] == '$') // ssvn?
	  s = SS_Get(&partab.src_var, cptr->buf); // do it - ssvn
	else
	{ bcopy( &partab.src_var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + partab.src_var.slen);     // update naked
	  s = LDB_Get(&partab.src_var, cptr->buf);// do it - global
	}
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + s + sizeof(short) + 1;	// point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case OPMVAR:				// build mvar on the sstk
      case OPMVARN:				// build mvar (null subs OK)
      case OPMVARF:				// build mvar on the sstk
        // fprintf(stderr,"\r\nOPMVARx: opc=%d",opc);
	var = (mvar *) ALIGN_STRUCT(&sstk[ssp], &ssp); // where we will put it XXX
	s = buildmvar(var, (opc == OPMVARN), asp); // build (chk null OK)
        if (s < 0) ERROR(s)			// complain on error
	asp = s;				// restore returned asp
	astk[asp++] = (u_char *) var;		// stack it
	if (opc == OPMVARF)			// if reqd
	  ssp = ssp + sizeof(mvar);		// allow maximum size
	else					// else 'normal' mvar
	  ssp = ssp + var->slen + MVAR_SIZE;
	break;

      case INDEVAL:				// eval name indirection
						// comp as: expr INDEVAL
	cptr = (cstring *) astk[--asp];		// get string to eval
	if INDSNOK(cptr->len) ERROR(-(ERRZ58+ERRMLAST)) // too much indirection
        // fprintf(stderr, "\r\n--- INDEVAL: [%s]", cptr->buf);
	source_ptr = cptr->buf;			// what to compile
	comp_ptr = &istk[isp];			// where it goes
	eval();					// attempt to compile it
	if (*source_ptr != '\0')		// must point at end of var
	  ERROR(-(ERRZ57+ERRMLAST))		// complain
	if INDANOK(comp_ptr) ERROR(-(ERRZ58+ERRMLAST)) // too much indirection
	*comp_ptr++ = INDREST;			// restore things
    	// ASSERT(sizeof(comp_ptr) == sizeof(long));
    	bcopy(&isp, comp_ptr, sizeof(isp));	// the isp to restore
    	comp_ptr += sizeof(isp);
	//*((int *)comp_ptr)++ = isp;
    	// ASSERT(sizeof(comp_ptr) == sizeof(long));
    	bcopy(&mumpspc, comp_ptr, sizeof(mumpspc));// and the mumpspc
    	comp_ptr += sizeof(mumpspc);
	//*((u_char **)comp_ptr)++ = mumpspc;
	mumpspc = &istk[isp];			// what we are going to do
	isp = (comp_ptr - &istk[isp]) + isp;	// adjust isp
	break;					// go do it

      case INDMVAR:				// bld mvar from @...@(...)
      case INDMVARN:				// ditto, null OK
      case INDMVARF:				// ditto, full size
	cptr = (cstring *) astk[--asp];		// get string to eval
	if INDSNOK(cptr->len) ERROR(-(ERRZ58+ERRMLAST)) // too much indirection
        // fprintf(stderr, "\r\n--- INDMVARx: [%s] opc=%d ---", cptr->buf, opc);
	source_ptr = cptr->buf;			// what to compile
	comp_ptr = &istk[isp];			// where it goes
        if ('@' == *source_ptr)
        { // fprintf(stderr,"\r\nINDMVARx: eval() branch");
          atom();
          if (INDEVAL == *(comp_ptr - 1))
          { // fprintf(stderr, "\r\nwas INDEVAL");
            *(comp_ptr - 1) = opc;
          }
          else if (localvar_op)
          { // fprintf(stderr, "\r\nwas localvar_op");
            *localvar_op = OPMVAR + opc - INDMVAR;
          }
        }
        else
        { // fprintf(stderr,"\r\nINDMVARx: localvar() branch");
          s = localvar();
	  if (s < 0) ERROR(s)			// complain on error
	  istk[isp + s] = OPMVAR + opc - INDMVAR; // change to OPMVAR
        }
#if 0
	s = localvar();				// compile it
	if (s < 0) ERROR(s)			// complain on error
	istk[isp + s] = OPMVAR;			// change to OPMVAR
	if (opc == INDMVARN)			// if null ok
	  istk[isp + s] = OPMVARN;		// change to OPMVARN
	if (opc == INDMVARF)			// full size?
	  istk[isp + s] = OPMVARF;		// change to OPMVARF
#endif
	if (*source_ptr != '\0')		// must point at end of var
	  ERROR(-(ERRZ57+ERRMLAST))		// complain
	if INDANOK(comp_ptr) ERROR(-(ERRZ58+ERRMLAST)) // too much indirection
	*comp_ptr++ = INDREST;			// restore things
    	// ASSERT(sizeof(comp_ptr) == sizeof(long));
    	bcopy(&isp, comp_ptr, sizeof(isp));	// the isp to restore
    	comp_ptr += sizeof(isp);
	//*((int *)comp_ptr)++ = isp;
    	// ASSERT(sizeof(comp_ptr) == sizeof(long));
    	bcopy(&mumpspc, comp_ptr, sizeof(mumpspc));// and the mumpspc
    	comp_ptr += sizeof(mumpspc);
	//*((u_char **)comp_ptr)++ = mumpspc;
	mumpspc = &istk[isp];			// what we are going to do
	isp = (comp_ptr - &istk[isp]) + isp;	// adjust isp
	break;

      case OPDUPASP:				// duplicate top of astk[]
	astk[asp] = astk[asp-1];		// duplicate it
	asp++;					// point past
	break;					// and continue

      case OPBRK0:				// Break now
	partab.jobtab->commands++;		// count a command
	s = Debug(savasp, savssp, 1);		// go for it
	if (s < 0) ERROR(s)			// complain on error
        if (s == OPHALT) return OPHALT;
	break;					// and exit
      case OPBRKN:				// modify breakpoints
	partab.jobtab->commands++;		// count a command
	ptr1 = (cstring *) astk[--asp];		// get the string
	if (ptr1->len == 0)
	{ Debug_off();				// turn it off
	  break;				// continue
	}
	s = Debug_on(ptr1);			// turn it on
	if (s < 0) ERROR(s)			// complain on error
	break;					// continue

// *************** Start of special variables ***************
      case VARD:				// $DEVICE
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = SQ_Device(cptr->buf);		// do it in seqio
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VAREC:				// $EC[ODE]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Vecode(cptr->buf);			// get the info
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARES:				// $ES[TACK],
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf,
	            (partab.jobtab->cur_do -
	             partab.jobtab->dostk[partab.jobtab->cur_do].estack ));
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARET:				// $ET[RAP]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Vetrap(cptr->buf);			// get the info
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARH:				// $H[OROLOG]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Vhorolog(cptr->buf);		// get the info
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARI:				// $I[O]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf, partab.jobtab->io); // return count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARJ:				// $J[OB]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf,
                    (partab.jobtab - shm_jobs) + 1); // return it
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARK:				// $K[EY]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Vkey(cptr->buf);			// get the info
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARP:				// $P[RINCIPAL]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 1;				// the count
	cptr->buf[0] = '0';			// always zero
	cptr->buf[1] = '\0';			// null terminate
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARQ:				// $Q[UIT]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->buf[0] = '0';
        if (partab.jobtab->dostk[partab.jobtab->cur_do].type == TYPE_EXTRINSIC)
	{ cptr->buf[0] = '1';
	}
	cptr->buf[1] = '\0';
	cptr->len = 1;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARR:				// $R[EFERENCE]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Vreference(cptr->buf);		// get the info
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARS:				// $S[TORAGE]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf, (int) ST_Storage());
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARST:				// $ST[ACK]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf, partab.jobtab->cur_do); // return size
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARSY:				// $SY[STEM]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Vsystem(cptr->buf);			// get the info
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VART:				// $T[EST]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->buf[0] = '0';			// assume zero
	if (partab.jobtab->test != 0)		// but, if true
	{ cptr->buf[0] = '1';			// it's a one
	}
	cptr->buf[1] = '\0';
	cptr->len = 1;
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARX:				// $X
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Vx(cptr->buf);			// get the info
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARY:				// $Y
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Vy(cptr->buf);			// get the info
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARZH:				// $ZH[OROLOG]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Vzhorolog(cptr->buf);		// get the info
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
// *************** Start of functions ***************
      case FUNA1:				// $A[SCII] 1 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dascii1(cptr->buf, (cstring *)astk[--asp]); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNA2:				// $A[SCII] 2 arg
	i = cstringtoi((cstring *)astk[--asp]); // get second arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dascii2(cptr->buf, (cstring *)astk[--asp], i); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNC:				// $C[HARACTER]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 0;				// clear the count
	args = *mumpspc++;			// get arg count
	for (i = 0; i < args; i++)
	{ s = Dchar(&cptr->buf[cptr->len],
		    cstringtoi((cstring *)astk[asp-args+i])); // doit
	  cptr->len = cptr->len + s;		// add the count
	}
	asp = asp - args;			// remove the args
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUND:				// $D[ATA]
	var = (mvar *) astk[--asp];		// get the variable pointer
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Ddata(cptr->buf, var);		// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUND2:				// $D[ATA] 2 arg
	var2 = (mvar *) astk[--asp];		// get arg 2
	var = (mvar *) astk[--asp];		// get the variable pointer
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Ddata2(cptr->buf, var, var2);	// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNE1:				// $E[XTRACT] 1 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dextract(cptr->buf, (cstring *)astk[--asp], 1, 1); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNE2:				// $E[XTRACT] 2 arg
	i = cstringtoi((cstring *)astk[--asp]); // get second arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dextract(cptr->buf, (cstring *)astk[--asp], i, i); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNE3:				// $E[XTRACT] 3 arg
	j = cstringtoi((cstring *)astk[--asp]); // get third arg
	i = cstringtoi((cstring *)astk[--asp]); // get second arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dextract(cptr->buf, (cstring *)astk[--asp], i, j); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNF2:				// $F[IND] 2 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *) astk[--asp];		// get arg 2
	s = Dfind2(cptr->buf, (cstring *)astk[--asp], ptr1); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNF3:				// $F[IND] 3 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	i = cstringtoi((cstring *)astk[--asp]); // get third arg
	ptr1 = (cstring *) astk[--asp];		// get arg 2
	s = Dfind3(cptr->buf, (cstring *)astk[--asp], ptr1, i); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNFN2:				// $FN[UMBER] 2 arg
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	cptr = (cstring *)astk[--asp];
	p = cptr->buf;
	ptr1 = (cstring *) &sstk[ssp];
	s = ncopy(&p, ptr1->buf);		// convert to canonic number
        if (s < 0) ERROR(s)			// complain on error
	ptr1->len = s;
	ssp = ssp + sizeof(short) + ptr1->len + 1; // point past it
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dfnumber2(cptr->buf, ptr1, ptr2);	// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNFN3:				// $FN[UMBER] 3 arg
	i = cstringtoi((cstring *)astk[--asp]); // get third arg
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	cptr = (cstring *)astk[--asp];
	p = cptr->buf;
	ptr1 = (cstring *) &sstk[ssp];
	s = ncopy(&p, ptr1->buf);		// convert to canonic number
        if (s < 0) ERROR(s)			// complain on error
	ptr1->len = s;
	ssp = ssp + sizeof(short) + ptr1->len + 1; // point past it
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dfnumber3(cptr->buf, ptr1, ptr2, i); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNG1:				// $G[ET] 1 arg
	var = (mvar *) astk[--asp];		// get the variable pointer
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dget1(cptr->buf, var);		// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNG2:				// $G[ET] 2 arg
	ptr1 = (cstring *)astk[--asp];		// get arg 2
	var = (mvar *) astk[--asp]; 		// get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dget2(cptr->buf, var, ptr1);	// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNZBSTR1:                           // $ZBITSTR 1 arg form
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	i = cstringtoi((cstring *)astk[--asp]); // get arg
        s = Dzbitstr(cptr->buf, i);             // doit
        if (s < 0) ERROR(s)			// complain on error
        cptr->buf[s] = 0;
        cptr->len = s;                          // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBSTR2:                           // $ZBITSTR 2 args form
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	j = cstringtob((cstring *)astk[--asp]); // get arg 2
	i = cstringtoi((cstring *)astk[--asp]); // get arg
        s = Dzbitstr2(cptr->buf, i, j);         // doit
        if (s < 0) ERROR(s)			// complain on error
        cptr->buf[s] = 0;
        cptr->len = s;                          // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBLEN:                            // $ZBITLEN
	ptr1 = (cstring *)astk[--asp];
        i = Dzbitlen(ptr1);                     // doit
        if (i < 0) ERROR(i)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, i);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBCNT:                            // $ZBITCOUNT
	ptr1 = (cstring *)astk[--asp];
        i = Dzbitcount(ptr1);                   // doit
        if (i < 0) ERROR(i)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, i);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBGET:                            // $ZBITGET
	i = cstringtoi((cstring *)astk[--asp]); // get arg 2
	ptr1 = (cstring *)astk[--asp];
        s = Dzbitget(ptr1, i);                  // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, s);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBSET:                            // $ZBITSET
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	j = cstringtob((cstring *)astk[--asp]); // get arg 3
	i = cstringtoi((cstring *)astk[--asp]); // get arg 2
	ptr1 = (cstring *)astk[--asp];
        s = Dzbitset(cptr->buf, ptr1, i, j);    // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->buf[s] = 0;
        cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBFND3:                           // $ZBITFIND 3 args form
	j = cstringtoi((cstring *)astk[--asp]); // get arg 3
	i = cstringtob((cstring *)astk[--asp]); // get arg 2
	ptr1 = (cstring *)astk[--asp];
	i = Dzbitfind3(ptr1, i, j);             // doit
        if (i < 0) ERROR(i)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, i);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBFND2:                           // $ZBITFIND 2 args form
	i = cstringtob((cstring *)astk[--asp]); // get arg 2
	ptr1 = (cstring *)astk[--asp];
	i = Dzbitfind2(ptr1, i);                // doit
        if (i < 0) ERROR(i)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, i);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBNOT:                            // $ZBITNOT
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *)astk[--asp];
	s = Dzbitnot(cptr->buf, ptr1);          // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->buf[s] = 0;
        cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBAND:                            // $ZBITAND
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	s = Dzbitand(cptr->buf, ptr1, ptr2);    // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->buf[s] = 0;
        cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBOR:                             // $ZBITOR
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	s = Dzbitor(cptr->buf, ptr1, ptr2);     // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->buf[s] = 0;
        cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZBXOR:                            // $ZBITXOR
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr2 = (cstring *)astk[--asp];
	ptr1 = (cstring *)astk[--asp];
	s = Dzbitxor(cptr->buf, ptr1, ptr2);    // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->buf[s] = 0;
        cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNZINC1:				// $ZINCR[EMENT] 1 arg
	var = (mvar *) astk[--asp];		// get the variable pointer
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dzincrement1(cptr, var);	        // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->buf[s] = 0;
        cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNZINC2:				// $ZINCR[EMENT] 2 arg
	ptr1 = (cstring *)astk[--asp];		// get arg 2
	var = (mvar *) astk[--asp]; 		// get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dzincrement2(cptr, var, ptr1);	// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->buf[s] = 0;
        cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNLI1:                              // $LIST 1 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *)astk[--asp];
        s = Dlist(cptr->buf, ptr1);             // doit
        if (s < 0) ERROR(s)			// complain on error
        cptr->buf[s] = 0;
        cptr->len = s;                          // the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLI2:                              // $LIST 2 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        i = cstringtoi((cstring *)astk[--asp]); // get arg 2
	ptr1 = (cstring *)astk[--asp];
        s = Dlist2(cptr->buf, ptr1, i);         // doit
        if (s < 0) ERROR(s)			// complain on error
        cptr->buf[s] = 0;
        cptr->len = s;                          // the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLI3:                              // $LIST 3 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        j = cstringtoi((cstring *)astk[--asp]); // get arg 3
        i = cstringtoi((cstring *)astk[--asp]); // get arg 2
	ptr1 = (cstring *)astk[--asp];
        s = Dlist3(cptr->buf, ptr1, i, j);      // doit
        if (s < 0) ERROR(s)			// complain on error
        cptr->buf[s] = 0;
        cptr->len = s;                          // the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLB:                               // $LISTBUILD
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = 0;				// clear the count
	args = *mumpspc++;			// get arg count
	for (i = 0; i < args; i++)
	{ ptr1 = (cstring *)astk[asp-args+i];
          j = ptr1->len == VAR_UNDEFINED ? 2 : ptr1->len + (ptr1->len < 128 ? 1 : 2);
          if (cptr->len + j > MAX_STR_LEN) ERROR(-ERRM75)
          s = Dlistbuild(&cptr->buf[cptr->len],
		    (cstring *)astk[asp-args+i]); // doit
          if ((0 > s) || (cptr->len + s > MAX_STR_LEN))
            ERROR(-ERRM75)
	  cptr->len = cptr->len + s;		// add the count
	}
	cptr->buf[cptr->len] = 0;
	asp = asp - args;			// remove the args
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNLG1:                              // $LISTGET 1 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *)astk[--asp];
        s = Dlistget(cptr->buf, ptr1);          // doit
        if (s < 0) ERROR(s)			// complain on error
        cptr->buf[s] = 0;
        cptr->len = s;                          // the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLG2:                              // $LISTGET 2 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        i = cstringtoi((cstring *)astk[--asp]); // get arg 2
	ptr1 = (cstring *)astk[--asp];
        s = Dlistget2(cptr->buf, ptr1, i);      // doit
        if (s < 0) ERROR(s)			// complain on error
        cptr->buf[s] = 0;
        cptr->len = s;                          // the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLG3:                              // $LISTGET 3 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        ptr2 = (cstring *)astk[--asp];          // get arg 3
        i = cstringtoi((cstring *)astk[--asp]); // get arg 2
	ptr1 = (cstring *)astk[--asp];
        s = Dlistget3(cptr->buf, ptr1, i, ptr2);// doit
        if (s < 0) ERROR(s)			// complain on error
        cptr->buf[s] = 0;
        cptr->len = s;                          // the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLF2:                              // $LISTFIND 2 arg
	ptr2 = (cstring *)astk[--asp];          // get arg 2
	ptr1 = (cstring *)astk[--asp];
        s = Dlistfind2(ptr1, ptr2);             // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, s);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLF3:                              // $LISTFIND 3 arg
        i = cstringtoi((cstring *)astk[--asp]); // get arg 3
	ptr2 = (cstring *)astk[--asp];          // get arg 2
	ptr1 = (cstring *)astk[--asp];
        s = Dlistfind3(ptr1, ptr2, i);          // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, s);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLD1:                              // $LISTDATA 1 arg
	ptr1 = (cstring *)astk[--asp];
        s = Dlistdata(ptr1);                    // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, s);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLD2:                              // $LISTDATA 2 arg
        i = cstringtoi((cstring *)astk[--asp]); // get arg 2
	ptr1 = (cstring *)astk[--asp];
        s = Dlistdata2(ptr1, i);                // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, s);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;
      case FUNLL:                               // $LISTLENGTH
	ptr1 = (cstring *)astk[--asp];
        s = Dlistlength(ptr1);                  // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        cptr->len = itocstring(cptr->buf, s);   // convert to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
        break;

      case FUNJ2:				// $J[USTIFY] 2 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	i = cstringtoi((cstring *)astk[--asp]); // get second arg
	s = Djustify2(cptr->buf, (cstring *)astk[--asp], i); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case FUNJ3:				// $J[USTIFY] 3 arg
	j = cstringtoi((cstring *)astk[--asp]); // get third arg
	i = cstringtoi((cstring *)astk[--asp]); // get second arg
	cptr = (cstring *)astk[--asp];
	p = cptr->buf;
	ptr1 = (cstring *) &sstk[ssp];
	s = ncopy(&p, ptr1->buf);		// convert to canonic number
        if (s < 0) ERROR(s)			// complain on error
	ptr1->len = s;
	ssp = ssp + sizeof(short) + ptr1->len + 1; // point past it
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Djustify3(cptr->buf, ptr1, i, j); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case FUNL1:				// $L[ENGTH] 1 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dlength1(cptr->buf, (cstring *)astk[--asp]); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNL2:				// $L[ENGTH] 2 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *) astk[--asp];		// get arg 2
	s = Dlength2(cptr->buf, (cstring *)astk[--asp], ptr1); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNNA1:				// $NA[ME] 1 arg
	var = (mvar *) astk[--asp];		// get the variable pointer
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dname1(cptr->buf, var); 		// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNNA2:				// $NA[ME] 1 arg
	i = cstringtoi((cstring *)astk[--asp]); // get second arg
	var = (mvar *) astk[--asp]; 		// get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dname2(cptr->buf, var, i); 		// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNO1:				// $O[RDER] 1 arg
	var = (mvar *) astk[--asp]; 		// get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dorder1(cptr->buf, var); 		// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNO2:				// $O[RDER] 2 arg
	i = cstringtoi((cstring *)astk[--asp]); // get second arg
	var = (mvar *) astk[--asp]; 		// get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dorder2(cptr->buf, var, i); 	// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNO3:				// $O[RDER] 3 arg
	var2 = (mvar *) astk[--asp]; 		// get third arg
	i = cstringtoi((cstring *)astk[--asp]); // get second arg
	var = (mvar *) astk[--asp]; 		// get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dorder3(cptr->buf, var, i, var2); 	// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNP2:				// $P[IECE] 2 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *) astk[--asp];		// get arg 2
	s = Dpiece2(cptr->buf, (cstring *)astk[--asp], ptr1); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNP3:				// $P[IECE] 3 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	i = cstringtoi((cstring *)astk[--asp]); // get third arg
	ptr1 = (cstring *) astk[--asp];		// get arg 2
	s = Dpiece3(cptr->buf, (cstring *)astk[--asp], ptr1, i); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNP4:				// $P[IECE] 4 arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	j = cstringtoi((cstring *)astk[--asp]); // get fourth arg
	i = cstringtoi((cstring *)astk[--asp]); // get third arg
	ptr1 = (cstring *) astk[--asp];		// get arg 2
	s = Dpiece4(cptr->buf, (cstring *)astk[--asp], ptr1, i, j); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNQL:				// $QL[ENGTH]
	cptr = (cstring *) astk[--asp];		// the argument
	var = (mvar *) ALIGN_STRUCT(&sstk[ssp], &ssp); // some space XXX
	s = UTIL_MvarFromCStr(cptr, var);	// convert to an mvar
	if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) var;			// where the answer goes
	cptr->len = itocstring(cptr->buf, s);	// the subs count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNQS:				// $QS[UBSCRIPT]
	j = cstringtoi((cstring *)astk[--asp]); // get second arg
	if (j < -1) ERROR(-(ERRMLAST+ERRZ12))	// can't do that
	ptr1 = (cstring *) astk[--asp];		// the first argument
	var = (mvar *) ALIGN_STRUCT(&sstk[ssp], &ssp); // some space XXX
	s = UTIL_MvarFromCStr(ptr1, var);	// convert to an mvar
	if (s < 0) ERROR(s)			// complain on error
	ssp = ssp + MVAR_SIZE + var->slen;      // protect the mvar
	cptr = (cstring *) &sstk[ssp];		// where the answer goes
	astk[asp++] = (u_char *) cptr;		// stack it
	if (j == -1)				// "environment" reqd
	{ if ((var->uci == UCI_IS_LOCALVAR) ||	// if it's local
	      (var->uci == 0)) 			// or no uci there
	  { cptr->len = 0;			// length 0
	    cptr->buf[0] = '\0';		// null terminated
	    ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	    break;				// done
	  }
	  i = 0;				// clear the counter
	  if (var->volset)			// vol specified ?
	  { 					// NEED VOLSET CHECKS LATER
	    if (var->volset != 1) ERROR(-ERRM26) // not there
	    list = &SHM_GET(shm_vols[0]->vollab_ref)->volnam; // point at vol name
	    for (args = 0; args < MAX_NAME_BYTES; args++)// use a random int
	    { if (list->var_cu[args] == 0) break; // quit on null
	      cptr->buf[i++] = list->var_cu[args]; // copy a character
	    }
	    cptr->buf[i++] = ',';		// add the comma
	  }					// end volset processing
	  list = &SHM_GET(shm_vols[0]->vollab_ref)->uci[var->uci - 1].name; // ucitab
	  for (args = 0; args < MAX_NAME_BYTES; args++)	// use a random int
	  { if (list->var_cu[args] == 0) break; // quit on null
	    cptr->buf[i++] = list->var_cu[args]; // copy a character
	  }
	  cptr->buf[i] = '\0';			// null terminate
	  cptr->len = i;			// the length
	  ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	  break;
	}					// end environment stuff
	if (j == 0)				// the name?
	{ for (i = 0; i < MAX_NAME_BYTES; i++)	// max MAX_NAME_BYTES chars
	  { if (var->name.var_cu[i] == '\0') break; // done
	    cptr->buf[i] = var->name.var_cu[i];	// copy a character
	  }
	  cptr->buf[i] = '\0';			// null terminate
	  cptr->len = i;			// save the length
	  ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	  break;				// done
	}
	if (j > s)				// no such subscript?
	{ cptr->len = 0;			// length 0
	  cptr->buf[0] = '\0';			// null terminated
	  ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	  break;				// done
	}
	args = 0;				// clear ky index
	while (j)				// look for the subscript
	{ i = 0;				// don't do the rabit's ears
	  s = UTIL_Key_Extract( &var->key[args], // get key from here
				cptr->buf,	// to this string
				&i);		// return key bytes used
	  args = args + i;			// add key bytes used
	  --j;					// decrement subscript count
	}
	cptr->len = s;				// store the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	break;
      case FUNQ1:				// $Q[UERY] 1 arg
      case FUNQ2:				// $Q[UERY] 2 arg
      case FUNQ3:                               // $Q[UERY] 3 arg
	i = 1;					// default direction
        if (opc == FUNQ3)                       // if 3 arg form
          var2 = (mvar *) astk[--asp];          // get third arg
	if ((opc == FUNQ3) || (opc == FUNQ2))	// if 2 arg form
	  i = cstringtoi((cstring *)astk[--asp]); // get second arg
	var = (mvar *) astk[--asp]; 		// get first arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
        if (opc == FUNQ3)
	  s = Dquery3(cptr->buf, var, i, var2);	// doit
        else
	  s = Dquery2(cptr->buf, var, i); 	// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNR:				// $R[ANDOM]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	i = cstringtoi((cstring *)astk[--asp]); // get arg
	s = Drandom(cptr->buf, i); 		// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNRE:				// $RE[VERSE]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dreverse(cptr->buf, (cstring *)astk[--asp]); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNST1:				// $ST[ACK] - 1 arg
	i = cstringtoi((cstring *)astk[--asp]); // get arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dstack1(cptr->buf, i);		// do it
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNST2:				// $ST[ACK] - 2 arg
	ptr1 = (cstring *) astk[--asp];		// get arg 2
	i = cstringtoi((cstring *)astk[--asp]); // get arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dstack2(cptr->buf, i, ptr1);	// do it
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNT:				// $T[EXT]
	ptr1 = (cstring *) astk[--asp];		// get the arg
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dtext(cptr->buf, ptr1);		// do it
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNTR2:				// $TR[ANSLATE] 2 arg
	ptr1 = (cstring *) astk[--asp];		// get arg 2
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dtranslate2(cptr->buf,
			(cstring *)astk[--asp],
			ptr1);			// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNTR3:				// $TR[ANSLATE] 3 arg
	ptr2 = (cstring *) astk[--asp];		// get arg 3
	ptr1 = (cstring *) astk[--asp];		// get arg 2
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dtranslate3(cptr->buf,
			(cstring *)astk[--asp],
			ptr1, ptr2);		// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case FUNV2:				// $V[IEW] - 2 arg
      case FUNV3:				// $V[IEW] - 3 arg
      case FUNV4:				// $V[IEW] - 4 arg
	ptr1 = NULL;				// default type to write
	j = 1;					// default size to 1 byte
	if (opc == FUNV4)
	  ptr1 = (cstring *) astk[--asp];	// get write data
	if ((opc == FUNV3) || (opc == FUNV4))
	  j = cstringtoi((cstring *) astk[--asp]); // get size
	i = cstringtoi((cstring *) astk[--asp]); // get location
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Dview(cptr->buf, cstringtoi((cstring *) astk[--asp]),
	    i, j, ptr1);			// doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// the count
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

// *************** End of functions ***************
      case CMVIEW:				// VIEW command
	partab.jobtab->commands++;		// count a command
	args = *mumpspc++;			// get arg count
	if (args == 2)				// only form currently
	{ j = cstringtoi((cstring *) astk[--asp]); // get arg 2 (block)
	  i = cstringtoi((cstring *) astk[--asp]); // get arg 1 (vol)
	  if (i > -1) ERROR(-(ERRMLAST+ERRZ63))	// junk
	  i = -i;				// negate i
	  if (i > MAX_VOL) ERROR(-(ERRMLAST+ERRZ63)) // junk
	  if (j > -1)				// a release or get?
	  { if (SHM_GET(partab.jobtab->view_ref[i - 1]) != NULL) // anything there?
            { s =DB_ViewRel(i, SHM_GET(partab.jobtab->view_ref[i - 1])); // yes - release it
              if (s < 0) ERROR(s)               // failed? then die
            }
	    SHM_SET(partab.jobtab->view_ref[i - 1], NULL);	// say it's released
	    if (j == 0) break;			// done if release
	    SHM_SET(partab.jobtab->view_ref[i - 1],
	      DB_ViewGet(i, j));			// get another block
	    if (SHM_GET(partab.jobtab->view_ref[i - 1]) == NULL) // failed?
	      ERROR(-(ERRMLAST+ERRZ63))		// die
	    break;				// and exit
	  }
	  j = -j;				// negate block number
	  if (SHM_GET(partab.jobtab->view_ref[i - 1]) == NULL) // do we have a block?
	    ERROR(-(ERRMLAST+ERRZ63))		// no - die
	  if (SHM_GET(partab.jobtab->view_ref[i - 1])->block != j)
	    ERROR(-(ERRMLAST+ERRZ63))		// wrong block - die
	  s = DB_ViewPut(i, SHM_GET(partab.jobtab->view_ref[i - 1])); // mark for write
          if (s < 0) ERROR(s)                   // failed? then die
	  SHM_SET(partab.jobtab->view_ref[i - 1], NULL);	// say it's released
	  break;				// and exit
	}
	ERROR(-(ERRMLAST+ERRZ63))		// general VIEW error

      case CMMERGE:				// merge 1 var from next
	partab.jobtab->commands++;		// count a command
	var = (mvar *) astk[--asp];		// get the dest mvar ptr
	var2 = (mvar *) astk[--asp];		// get the source mvar ptr

	// Note: The above two mvars have been pre-expanded to
	//	 maximum size (ie. sizeof(mvar)).

	if (var->name.var_cu[0] == '$') 	// dest is ssvn
	{ if (toupper(var->name.var_cu[1]) != 'R')
	    ERROR(-ERRM29)			// must be ^$R()
          i = var->volset;                      // check volume
          if (0 == i)                           // no VOL?
          { i = partab.jobtab->rvol;            //   use ROUTINE_VOL
          }
          if (shm_vols[i - 1]->local_name[0])// cannot compile
            ERROR(-(ERRMLAST+ERRZ84))           //  on remote volume
	  j = Compile_Routine(var,		// compile this routine
			      var2,		// from here
			      &sstk[ssp]);	// use this temp space
	  cptr = Err_CString();                 // the errmsg if any
          cptr->buf[cptr->len] = '\0';          // trailing null
          memcpy(partab.compmsg, cptr,          // save errmsg
                sizeof(short) + cptr->len + 1);
	  if (j < 0) ERROR(j)			// give up on error
	  break;
	}

	if (var2->name.var_cu[0] == '$') 	// source is ssvn
	  ERROR(-ERRM29)			// can't do that (except above)

	s = Ddata(temp, var2);			// see if source exists
	if (s < 0) ERROR(s)			// complain if krap
	if (temp[0] == '0') break;		// quit if nosuch

	cptr = (cstring *) &sstk[ssp];		// somewhere to put this
	if (var2->uci == UCI_IS_LOCALVAR)
	  s = ST_Get(var2, cptr->buf);		// get this one local
	else
	  s = DB_Get(var2, cptr->buf);		// get this one global
	if ((s < 0) && (s != -ERRM6) && (s != -ERRM7))
	  ERROR(s)				// error other than UNDEF
	if (s >= 0)				// was defined
	{ cptr->len = s;			// save the length
	  if (var->uci == UCI_IS_LOCALVAR)
	    s = ST_Set(var, cptr);		// set local
	  else
	    s = DB_Set(var, cptr);		// set local
	  if (s < 0) ERROR(s)			// die on error
	}

	i = var->slen;				// dest key size
	j = var2->slen;				// source key size
	bcopy(var2->key, temp, j);		// save source key
	while (TRUE)				// all of them
	{ if (var2->uci == UCI_IS_LOCALVAR)
	    s = ST_QueryD(var2, cptr->buf);	// get next local
	  else
	    s = DB_QueryD(var2, cptr->buf);	// get next global
	  if (s == -(ERRMLAST+ERRZ55)) break;	// done (ran out)
	  if (s < 0) ERROR(s)			// die on error
	  if (bcmp(var2->key, temp, j)) break;	// all done
	  cptr->len = s;			// save the length
	  bcopy(&var2->key[j],			// from end of src key
		&var->key[i],			// to end of dest key
		var2->slen - j);		// this many bytes
	  if ((i + var2->slen - j) > 255)
	    ERROR(-(ERRMLAST+ERRZ2))		// complain if too big
	  var->slen = i + var2->slen - j;	// get the length of the new
	  if (var->uci == UCI_IS_LOCALVAR)
	    s = ST_Set(var, cptr);		// set local
	  else
	    s = DB_Set(var, cptr);		// set global
	  if (s < 0) ERROR(s)			// die on error
	}
	break;					// end of merge

      case CMDOWRT:				// from a WRITE /...
      case CMDOTAG:				// DO tag in this rou
      case CMDOROU:				// DO routine (no tag)
      case CMDORT:				// DO routine, tag
      case CMDORTO:				// DO routine, tag, off
      case CMDON:				// DO - no arguments
      case FUNZSE:                              // $ZSEND(oref,tag,[,arg1...])
	partab.jobtab->commands++;		// count a command
	offset = 0;				// clear offset
        symbol_malloced = 0;                    // clear malloc flag
	//tag = 0;				// clear tag
	X_Clear(tag);				// clear tag
	if (opc == CMDOWRT)
	//{ rou = partab.jobtab->seqio[partab.jobtab->io].namespace.var_qu;
	{ rou = partab.jobtab->seqio[partab.jobtab->io].nmspace.var_xu;
	}
	else
	//{ rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_qu;
	{ rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_xu;
						// default to current routine
	  if ((opc == CMDOROU ) || (opc == CMDORT) || (opc == CMDORTO))
      	  { ASSERT(sizeof(rou) == MAX_NAME_BYTES);
	    mumpspc += X_take(mumpspc, &rou);   // XXX
	    // bcopy(mumpspc, &rou, sizeof(rou));	// get routine name
            // mumpspc += sizeof(rou);
	    //rou = *((chr_q *)mumpspc)++;
          }
	  //if ((opc == CMDORTO) && (rou == 0))	// could be zero from this op
	  //{ rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_qu;
	  if ((opc == CMDORTO) && X_Empty(rou))	// could be zero from this op
	  { rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_xu;
	  }					// reset to current
	}
	if ((opc == CMDOTAG ) || (opc == CMDORT)
	   || (opc == CMDORTO) || (opc == CMDOWRT))
	{  ASSERT(sizeof(tag) == MAX_NAME_BYTES);
      	   mumpspc += X_take(mumpspc, &tag);    // XXX
      	   // bcopy(mumpspc, &tag, sizeof(tag));	// get tag name
      	   // mumpspc += sizeof(tag);
      	   //tag = *((chr_q *)mumpspc)++;
	}
	if (opc == CMDORTO)			// if there is one
	{ if (!(systab->historic & HISTORIC_OFFOK)) // if not permitted
	  { ERROR(-(ERRMLAST+ERRZ70))		// complain
	  }
      	  ASSERT(sizeof(s) == 2);
          bcopy(mumpspc, &s, sizeof(s));	// get the offset
          mumpspc += sizeof(s);
          offset = s;
	  //offset = *((short *)mumpspc)++;
	}
	args = 0;				// asume no args
	if (opc != CMDON)			// if not argless type
	  args = *mumpspc++;			// get the arg count

        skip2ndarg = 0;                         // assume don't skip 2nd arg
        if (opc == FUNZSE)                      // $ZSEND
        { j = 0;
          ptr1 = ptr2 = NULL;
          // fprintf(stderr,"args=%d\r\n",args & 127);
	  for (i = (args & 127) - 2; i >=0; --i)// for each supplied arg
	  { cptr = (cstring *) astk[asp - ++j];	// get data ptr
            //fprintf(stderr,"cptr=%p cptr->len=%d\r\n",cptr,cptr?cptr->len:-1);
	    if (cptr == NULL)			// reference ?
	    { p = astk[asp - ++j];		// the data pointer
	      cptr = (cstring *) astk[asp - ++j];// get real data ptr
              cptr = (cstring *) &((ST_data *)p)->dbc;
	    }
                 if (1 == i) ptr2 = cptr;       // get entry ref
            else if (0 == i) ptr1 = cptr;       // get OREF
	  }
          // fprintf(stderr,"ptr1=%p ptr2=%p\r\n",ptr1,ptr2);
          if (!ptr1 || !ptr2) ERROR(-(ERRMLAST+ERRZ74));
          s = Ddispatch(ptr1, ptr2, &rou, &tag); // runtime dispatch
          if (s < 0)                            // if error
          { ERROR(s)                            //   complain
          }
          if (_X_NE(&rou, (chr_x *) &unkrou->buf[0]))// not %Unknown ?
          { skip2ndarg = 1;                     //   call tag^rou(obj,arg1...)
          }
          else                        // call %Unknown^rou(obj,entry[,arg1...])
          { s = Ddispatch(ptr1, unkrou, &rou, &tag);
            if (s < 0)                          // if error
            { ERROR(s)                          //   complain
            }
          }                           
        }
        // fprintf(stderr,"rou=%s tag=%s\r\n", &rou, &tag); fflush(stderr);

	//if (((args) || (!tag)) && (offset))	// can't do that
	if (((args) || (X_Empty(tag))) && (offset))	// can't do that
	{ ERROR(-ERRM20)
	}
	if ((partab.jobtab->cur_do + 1) >= MAX_DO_FRAMES)
	  ERROR(-(ERRZ7+ERRMLAST))		// too many
	//if ((rou == 0) && (opc != CMDON))	// check for nosuch
	if (X_Empty(rou) && (opc != CMDON))	// check for nosuch
	  for (i = partab.jobtab->cur_do - 1; i > 0; i--)
	    //if (partab.jobtab->dostk[i].rounam.var_qu != 0)
	    //{ rou = partab.jobtab->dostk[i].rounam.var_qu;
	    if (!X_Empty(partab.jobtab->dostk[i].rounam.var_xu))
	    { rou = partab.jobtab->dostk[i].rounam.var_xu;
	      break;
	    }
	//if (rou == 0)				// check for nosuch
	if (X_Empty(rou))			// check for nosuch
	  ERROR(-ERRM13)			// give up
	partab.jobtab->dostk[partab.jobtab->cur_do].pc =
	  mumpspc;				// save current pc
	partab.jobtab->cur_do++;		// increment do level
	curframe = &partab.jobtab->dostk[partab.jobtab->cur_do]; // point at it
	rouadd = NULL;				// clear rouadd
	for (i = partab.jobtab->cur_do-1; i > 0; i--)
	  //if ((rou == partab.jobtab->dostk[i].rounam.var_qu) &&
	  if (X_EQ(rou, partab.jobtab->dostk[i].rounam.var_xu) &&
	      (partab.jobtab->ruci == partab.jobtab->dostk[i].uci) &&
	      (partab.jobtab->rvol == partab.jobtab->dostk[i].vol))
	  { bcopy( &partab.jobtab->dostk[i], curframe, sizeof(do_frame));
	    curframe->flags = 0;		// flag no attach etc
	    rouadd = (rbd *) SHM_GET(partab.jobtab->dostk[i].routine_ref); // setup rou addr
	    break;				// copy and exit
	  }
	if (rouadd == NULL)			// if the above failed
	{ rouadd = Routine_Attach(rou);		// attach to it
	  if (rouadd == NULL)			// check for nosuch
	  { partab.jobtab->cur_do--;		// back to original frame
            fprintf(stderr, "Routine_Attach: ERRM13");
            fflush(stderr);
	    ERROR(-ERRM13)			// give up
	  }
	  if (rouadd == ((rbd *)(-1)))		// no space
	  { partab.jobtab->cur_do--;		// back to original frame
	    ERROR(-(ERRZ52+ERRMLAST))		// give up
	  }
	  if (rouadd == ((rbd *)(-2)))		// wrong version
	  { partab.jobtab->cur_do--;		// back to original frame
	    ERROR(-(ERRZ59+ERRMLAST))		// give up
	  }
	  SHM_SET(curframe->routine_ref, (u_char *) rouadd); // save address
	  curframe->symbol = NULL;		// symbol table
	  //curframe->rounam.var_qu = rou;	// routine name
	  curframe->rounam.var_xu = rou;	// routine name
	  curframe->vol = partab.jobtab->rvol;	// current volset
	  curframe->uci = partab.jobtab->ruci;	// current uci
	  curframe->flags = DO_FLAG_ATT;	// flag an attach
	}					// end get new one
	if (infor)				// if in a for loop
	{ curframe->flags |= DO_FLAG_FOR;	// remember that
	  infor = 0;				// and clear the for flag
	}
	curframe->pc =
	  &((u_char *)rouadd)[rouadd->code];	// save start pc
	//if (tag != 0)				// tag specified ?
	if (!X_Empty(tag))			// tag specified ?
        { uint32_t h, tag_len;
          tag_len = X_put(&tag, ztag);          // compress tag
          j = 0;                                // setup j as a flag
          h = FNV1aHash(tag_len-1, &ztag[1]) % rouadd->num_tags;
          for (i = 0; i < rouadd->num_tags; i++) // scan the tags
          { if (X_ZEQ(rbd_tag_name(rouadd, h), ztag)) // found it
            { curframe->pc = curframe->pc + rbd_tag_code(rouadd, h);
                                                // addjust pc
              j = 1;                            // flag ok
              break;                            // and exit
            }
            if (++h == rouadd->num_tags) h = 0;
          }

	  if (j == 0)				// if that didn't work
	  { partab.jobtab->cur_do--;		// back to original frame
	    ERROR(-ERRM13)			// give up
	  }
	  while (offset)			// if there is an offset
	  { i = 0;				// clear this
	    if (*curframe->pc == LOADARG)	// if args
	    { i = *curframe->pc + 1;		// point at LINENUM
	    }
	    if (curframe->pc[i] != LINENUM)	// check this
	    { partab.jobtab->cur_do--;		// back to original frame
	      ERROR(-ERRM13)			// fail
	    }
	    curframe->pc = &curframe->pc[i + 3]; // point at offset
	    i = *(u_short *) curframe->pc;	// get it
	    curframe->pc = &curframe->pc[i + 1]; // point at next line
	    offset--;				// decrement the offset
	  }					// end offset junk
	}
	curframe->newtab = NULL;		// where news go
	curframe->estack = 
	  partab.jobtab->dostk[partab.jobtab->cur_do - 1].estack;
	curframe->line_num = 1;			// current routine line#
	curframe->type = (args & 128) ?
                      TYPE_EXTRINSIC : TYPE_DO; // how we got here
	curframe->level = 0;			// no dots
	if (opc == CMDON)			// argless do?
	{ curframe->level = 
	    partab.jobtab->dostk[partab.jobtab->cur_do - 1].level + 1;
	  curframe->pc =
	    partab.jobtab->dostk[partab.jobtab->cur_do - 1].endlin;

	  p = curframe->pc;			// the new pc
	  if (!*p) p++;				// skip possible eol
	  if (*p == LINENUM)
	  { p += ((sizeof(short) * 2) + 1);
	  }
	  if (*p != CHKDOTS)
	  { partab.jobtab->cur_do--;		// back to original frame
	    mumpspc = partab.jobtab->dostk[partab.jobtab->cur_do].pc;
	    break;
	  }
	}
	if ((curframe->symbol == NULL) &&	// need symbol space?
	    (rouadd->num_vars))			// any vars?
	{ curframe->symbol = 
	    mv1malloc(rouadd->num_vars * sizeof(short)); // symbol index space
	  // SHOULD FREE() THIS IN THE ERRORS THAT FOLLOW !!!
          symbol_malloced = 1;
	  for (i = 0; i < rouadd->num_vars; i++) // for each one
	    curframe->symbol[i] = -1;		// mark not setup
	}
	mumpspc = curframe->pc;			// get the new pc
	args &= 127;				// clear $$ bit of count
	if (args > 0)		                // check for args
	{ if (*mumpspc++ != LOADARG)		// any there?
	  { if (symbol_malloced)
	    { mv1free(curframe->symbol);
	      curframe->symbol = NULL;
	    }
	    partab.jobtab->cur_do--;		// point back
	    s = -ERRM58;		        // complain: too many params
	    if (*--mumpspc == OPERROR)		// if an error there
	    { mumpspc++;			// point back at error
	      s = (*(short *)mumpspc);		// get it
	    }
	    ERROR(s)				// complain
	  }
	  j = *mumpspc++;			// number of them
          // fprintf(stderr,"args=%d j=%d\r\n",args,j);
	  if ((args - skip2ndarg - 1) > j)	// too many supplied?
	  { if (symbol_malloced)
	    { mv1free(curframe->symbol);
	      curframe->symbol = NULL;
	    }
	    partab.jobtab->cur_do--;		// point back
	    ERROR(-ERRM58)			// complain: too few params
	  }
	  list = (var_u *) ALIGN_STRUCT(&sstk[ssp], &ssp); // where we put this XXX
	  for (i = 0; i < j; i++)		// for each arg
	  //{ vt = (chr_q *) (((u_char *) rouadd) + rouadd->var_tbl);
	  //  list[i].var_qu = vt[mumpspc[i]];    // get the var name
	  { vt = (chr_x *) (((u_char *) rouadd) + rouadd->var_tbl);
	    list[i].var_xu = vt[mumpspc[i]];    // get the var name
	  }
	  s = ST_New(j, list); 			// new them
	  if (s < 0)
	  { if (symbol_malloced)
	    { mv1free(curframe->symbol);
	      curframe->symbol = NULL;
	    }
	    partab.jobtab->cur_do--;		// point back
            ERROR(s)			        // complain on error
          }
	  var = (mvar *) ALIGN_STRUCT(&sstk[ssp], &ssp); // get some space XXX
	  //var->name.var_qu = 0;		// clear the name
	  X_Clear(var->name.var_xu);		// clear the name
	  var->uci = UCI_IS_LOCALVAR;		// all locals
	  var->slen = 0;			// no subscripts
	  s = 0;				// clear error flag
	  for (i = args-2; i >=0; --i)		// for each supplied arg
	  { s = i;                              // index is i
            if ((skip2ndarg) && (i > 1)) s--;   // $ZSEND 0->0,1 skip,2->1,...
            var->volset = mumpspc[s] + 1;	// get the index
	    cptr = (cstring *) astk[--asp];	// get data ptr
	    if (cptr != NULL)			// normal data type?
	    { if ((skip2ndarg) && (i == 1))     // $ZSEND skip 2nd arg
                continue;
              if (cptr->len != VAR_UNDEFINED)
	      { s = ST_Set(var, cptr); 		// set it
	        if (s < 0)
	        { if (symbol_malloced)
	          { mv1free(curframe->symbol);
	            curframe->symbol = NULL;
	          }
	          partab.jobtab->cur_do--;	// point back
                  break;		        // exit on error
                }
	      }
	    }
	    else				// must be by reference
	    { p = astk[--asp];			// the data pointer
	      cptr = (cstring *) astk[--asp];	// get real data ptr
              if ((skip2ndarg) && (i == 1))     // $ZSEND skip 2nd arg
                continue;
	      var->name = ((mvar *) cptr)->name; // copy the name
	      s = ST_ConData(var, p);		// connect them
	      if (s < 0) 
	      { if (symbol_malloced)
	        { mv1free(curframe->symbol);
	          curframe->symbol = NULL;
	        }
	        partab.jobtab->cur_do--;	// point back
                break;			        // exit on error
              }
	      //var->name.var_qu = 0;		// clear the name for more
	      X_Clear(var->name.var_xu);	// clear the name for more
	    }
	  }
	  if (s < 0)
          { if (symbol_malloced)
	    { mv1free(curframe->symbol);
	      curframe->symbol = NULL;
	    }
	    partab.jobtab->cur_do--;	        // point back
            ERROR(s)			        // exit on error
          }
	  mumpspc = mumpspc + j;		// skip args
	}
	if ((curframe->type & TYPE_EXTRINSIC) || // if it's extrinsic
	    (curframe->level))			// or argless do
	{ curframe->flags &= ~DO_FLAG_TEST;	// clear test bit
	  curframe->flags |= partab.jobtab->test; // set $TEST
	}
	p = mumpspc;				// the new pc
	if (!*p) p++;				// skip possible eol
	if (*p++ == LINENUM)
	  curframe->line_num = *((short *)p);	// store the line number
	curframe->savasp = savasp;		// save
	curframe->savssp = savssp;		// save
	curframe->asp = asp;			// save
	curframe->ssp = ssp;			// save
	curframe->isp = isp;			// and indirect stack ptr
	savasp = asp;				// use these in
	savssp = ssp;				//  the subrou
	break;					// return to interp

      case CMJOBTAG:				// JOB tag in this rou
      case CMJOBROU:				// JOB routine (no tag)
      case CMJOBRT:				// JOB routine, tag
      case CMJOBRTO:				// JOB routine, tag, off
	partab.jobtab->commands++;		// count a command
	offset = 0;				// clear offset
	//rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_qu;
	rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_xu;
						// default to current routine
	//tag = 0;				// clear tag
	X_Clear(tag);				// clear tag
	if ((opc == CMJOBROU ) || (opc == CMJOBRT) || (opc == CMJOBRTO))
     	{ ASSERT(sizeof(rou) == MAX_NAME_BYTES);
      	  mumpspc += X_take(mumpspc, &rou);	// XXX
      	  // bcopy(mumpspc, &rou, sizeof(rou));	// get routine name
      	  // mumpspc += sizeof(rou);
	  //rou = *((chr_q *)mumpspc)++;
    	}
	//if ((opc == CMJOBRTO) && (rou == 0))	// could be zero from this op
	//{ rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_qu;
	if ((opc == CMJOBRTO) && X_Empty(rou))	// could be zero from this op
	{ rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_xu;
	}					// reset to current
	if ((opc == CMJOBTAG ) || (opc == CMJOBRT) || (opc == CMJOBRTO))
    	{ ASSERT(sizeof(tag) == MAX_NAME_BYTES);
    	  mumpspc += X_take(mumpspc, &tag);	// XXX
    	  // bcopy(mumpspc, &tag, sizeof(tag));	// get tag name
    	  // mumpspc += sizeof(tag);
	  //tag = *((chr_q *)mumpspc)++;
    	}
	j = -1;					// timeout (if any)
	if (opc == CMJOBRTO)			// if there is one
	{ if (!(systab->historic & HISTORIC_OFFOK)) // if not permitted
	  { ERROR(-(ERRMLAST+ERRZ70))		// complain
	  }
      	  ASSERT(sizeof(s) == 2);
    	  bcopy(mumpspc, &s, sizeof(s));	// get the offset
    	  mumpspc += sizeof(s);
    	  offset = s;
	  //offset = *((short *)mumpspc)++;
	}
	args = *mumpspc++;			// get argument count
	if (args & 128)				// timeout specified ?
	{ j = cstringtoi((cstring *) astk[--asp]); // get the timeout
	  args &= 127;				// clear timeout flag
	  partab.jobtab->test = 1;		// ALWAYS WORKS ???
	}
        // D tag+offset^routine("arg1",...,"argN")
        i = 31 + 1 + 31 + 1 + 31;               // check arg length
        if (args)
        { i += 1 + 2 * args + (args - 1) + 1;   // parens + quotes + commas
          for (j = args - 1; j > 0; --j)	// for each arg
	  { cptr = (cstring *) astk[asp - j];	// get the arg
	    i += cptr->len;                     // sum the length
          }
        }
        i++;                                    // trailing zero
        if (i > MAX_STR_LEN)                    // should fit in cstring
          ERROR(-ERRM75);
	s = DGP_Barrier();			// JOB may rely on them
	if (s < 0) ERROR(s)
	i = ForkIt(0);				// fork with no file table
	if (i > 0) break;			// check for ok (parent)
	if (i == 0) ERROR(-(ERRMLAST+ERRZLAST+errno)) // die on error
	i = 0;					// jobstr ptr
	jobstr[i++] = 'D';			// pretend it's a DO
	jobstr[i++] = ' ';			// and a space
	list = (var_u *) &tag;			// point at the tag
	j = 0;					// clear pointer
	while ((list->var_cu[j] != 0) && (j < MAX_NAME_BYTES))
	  jobstr[i++] = list->var_cu[j++];	// copy it
	if (offset)				// if we have an offset
	{ jobstr[i++] = '+';			// add the plus
	  i += itocstring(&jobstr[i], offset);	// and the number
	}
	jobstr[i++] = '^';			// the ^
	list = (var_u *) &rou;			// point at the rou
	j = 0;					// clear pointer
	while ((list->var_cu[j] != 0) && (j < MAX_NAME_BYTES))
	  jobstr[i++] = list->var_cu[j++];	// copy it
	if (args)
	{ jobstr[i++] = '(';			// an open bracket
	  for (j = args - 1; j > 0; --j)	// for each arg
	  { jobstr[i++] = '"';			// quote it
	    cptr = (cstring *) astk[asp - j];	// get the arg
	    bcopy(cptr->buf, &jobstr[i], cptr->len); // copy the arg
	    i = i + cptr->len;			// count it
	    jobstr[i++] = '"';			// close the quote
	    jobstr[i++] = ',';			// add a comma
	  }
	  --i;					// backup over last comma
	  jobstr[i++] = ')';			// the close bracket
	}
	jobstr[i] = '\0';			// null terminate it
        bcopy(&jobstr[0], &sstk[0], i + 1);     // move jobstr[] to string stack
	return JOBIT;				// get it going

      case CMGOTAG:				// GOTO tag in this rou
      case CMGOROU:				// GOTO routine (no tag)
      case CMGORT:				// GOTO routine, tag
      case CMGORTO:				// GOTO routine, tag, off
	partab.jobtab->commands++;		// count a command
	while (infor)				// if in a for
	{ forx = (for_stack *) astk[--asp];	// get current
	  infor = forx->type & FOR_NESTED;	// any more?
	  ssp = ((u_char *) forx - sstk);	// reset string stack
	  savssp = ssp;				// save that
	  savasp = asp;				// and that
	}
	offset = 0;				// clear offset
	//rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_qu;
	rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_xu;
						// default to current routine
	//tag = 0;				// clear tag
	X_Clear(tag);				// clear tag
	if ((opc == CMGOROU ) || (opc == CMGORT) || (opc == CMGORTO))
    	{ ASSERT(sizeof(rou) == MAX_NAME_BYTES);
    	  mumpspc += X_take(mumpspc, &rou);	// XXX
    	  // bcopy(mumpspc, &rou, sizeof(rou));	// get routine name
    	  // mumpspc += sizeof(rou);
	  //rou = *((chr_q *)mumpspc)++;
    	}
	//if ((opc == CMGORTO) && (rou == 0))	// could be zero from this op
	if ((opc == CMGORTO) && X_Empty(rou))	// could be zero from this op
	//{ rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_qu;
	{ rou = partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_xu;
	}					// reset to current
	if ((opc == CMGOTAG ) || (opc == CMGORT) || (opc == CMGORTO))
    	{ ASSERT(sizeof(tag) == MAX_NAME_BYTES);
    	  mumpspc += X_take(mumpspc, &tag);	// XXX
    	  // bcopy(mumpspc, &tag, sizeof(tag));	// get tag name
    	  // mumpspc += sizeof(tag);
	  //tag = *((chr_q *)mumpspc)++;
    	}
	if (opc == CMGORTO)			// if there is one
	{ if (!(systab->historic & HISTORIC_OFFOK)) // if not permitted
	  { ERROR(-(ERRMLAST+ERRZ70))		// complain
	  }
    	  ASSERT(sizeof(s) == 2);
    	  bcopy(mumpspc, &s, sizeof(s));	// get the offset
    	  mumpspc += sizeof(s);
     	  offset = s;
	  //offset = *((short *)mumpspc)++;
	}
	//if ((!tag) && (offset))		// can't do that
	if (X_Empty(tag) && (offset))		// can't do that
	{ ERROR(-ERRM20)
	}
	curframe = &partab.jobtab->dostk[partab.jobtab->cur_do]; // point at it
	rouadd = NULL;				// clear rouadd
	//if (rou == 0)				// check for nosuch (Xecute)
	if (X_Empty(rou))			// check for nosuch (Xecute)
	  for (i = partab.jobtab->cur_do - 1; i > 0; i--)
	    //if (partab.jobtab->dostk[i].rounam.var_qu != 0)
	    //{ rou = partab.jobtab->dostk[i].rounam.var_qu;
	    if (!X_Empty(partab.jobtab->dostk[i].rounam.var_xu))
	    { rou = partab.jobtab->dostk[i].rounam.var_xu;
	      break;
	    }
	//if (rou == 0)				// check for nosuch
	if (X_Empty(rou))			// check for nosuch
	  ERROR(-ERRM13)			// give up
	//if ((rou != partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_qu)
	if (X_NE(rou, partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_xu)
	  && (partab.jobtab->dostk[partab.jobtab->cur_do].level))
	  ERROR(-ERRM14)			// can't GOTO from ....
	if (TP_AtStartFrame() &&		// a restart needs this routine
	    X_NE(rou, partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_xu))
	  ERROR(-(ERRZ101+ERRMLAST))
	for (i = partab.jobtab->cur_do; i > 0; i--)
	  //if ((rou == partab.jobtab->dostk[i].rounam.var_qu) &&
	  if (X_EQ(rou, partab.jobtab->dostk[i].rounam.var_xu) &&
	      (partab.jobtab->ruci == partab.jobtab->dostk[i].uci) &&
	      (partab.jobtab->rvol == partab.jobtab->dostk[i].vol))
	  { rouadd = (rbd *) SHM_GET(partab.jobtab->dostk[i].routine_ref); // remember rou
	    if (i != partab.jobtab->cur_do)
	    { if (curframe->flags & DO_FLAG_ATT) // if current was an attach
	      { ST_SymDet(((rbd *) SHM_GET(curframe->routine_ref))->num_vars,
	                  curframe->symbol); 	// detach symbols
                Routine_Detach((rbd *) SHM_GET(curframe->routine_ref)); // detach it
	      }
	      SHM_SET(curframe->routine_ref, (u_char *) rouadd); // where the routine is
	      curframe->symbol = partab.jobtab->dostk[i].symbol; // same symb
	      //curframe->rounam.var_qu = rou;		// the routine name
	      curframe->rounam.var_xu = rou;		// the routine name
	      curframe->vol = partab.jobtab->rvol;
	      curframe->uci = partab.jobtab->ruci;
	      curframe->flags &= ~DO_FLAG_ATT;	// flag no attach not same frame
	    }
	    break;				// setup attach and exit
	  }
	if (rouadd == NULL)			// if the above failed
	{ rouadd = Routine_Attach(rou);		// attach to it
	  if (rouadd == NULL)			// check for nosuch
	    ERROR(-ERRM13)			// give up
	  if (rouadd == ((rbd *)(-1)))		// no space
	    ERROR(-(ERRZ52+ERRMLAST))		// give up
	  if (rouadd == ((rbd *)(-2)))		// wrong version
	    ERROR(-(ERRZ59+ERRMLAST))		// give up
	  if (curframe->flags & DO_FLAG_ATT)	// if current was an attach
	  { ST_SymDet(((rbd *) SHM_GET(curframe->routine_ref))->num_vars,
	              curframe->symbol); 	// detach symbols
	    Routine_Detach((rbd *) SHM_GET(curframe->routine_ref)); // detach it
	  }
	  SHM_SET(curframe->routine_ref, (u_char *) rouadd); // save address
	  curframe->symbol = NULL;		// symbol table
	  //curframe->rounam.var_qu = rou;	// routine name
	  curframe->rounam.var_xu = rou;	// routine name
	  curframe->vol = partab.jobtab->rvol;	// current volset
	  curframe->uci = partab.jobtab->ruci;	// current uci
	  curframe->flags |= DO_FLAG_ATT;	// flag an attach
	}					// end get new one
	curframe->pc =
	  &((u_char *)rouadd)[rouadd->code];	// save start pc
	//if (tag != 0)				// tag specified ?
	if (!X_Empty(tag))			// tag specified ?
        { uint32_t h, tag_len;
          tag_len = X_put(&tag, ztag);          // zip tag
          j = 0;                                // setup j as a flag
          h = FNV1aHash(tag_len-1, &ztag[1]) % rouadd->num_tags;
          for (i = 0; i < rouadd->num_tags; i++) // scan the tags
          { if (X_ZEQ(rbd_tag_name(rouadd, h), ztag))// found it
            { curframe->pc = curframe->pc + rbd_tag_code(rouadd, h);
                                                // addjust pc
              j = 1;                            // flag ok
              break;                            // and exit
            }
            if (++h == rouadd->num_tags) h = 0;
          }
	  if (j == 0)				// if that didn't work
	    ERROR(-ERRM13)			// give up
	  while (offset)			// if there is an offset
	  { i = 0;				// clear this
	    if (*curframe->pc == LOADARG)	// if args
	    { i = *curframe->pc + 1;		// point at LINENUM
	    }
	    if (curframe->pc[i] != LINENUM)	// check this
	    { ERROR(-ERRM13)			// fail
	    }
	    curframe->pc = &curframe->pc[i + 3]; // point at offset
	    i = *(u_short *) curframe->pc;	// get it
	    curframe->pc = &curframe->pc[i + 1]; // point at next line
	    offset--;				// decrement the offset
	  }					// end offset junk
	}
	curframe->line_num = 1;			// current routine line#
	p = curframe->pc;			// the new pc
	if (*p++ == LINENUM)
	{ ASSERT(sizeof(s) == 2);
    	  bcopy(p, &s, sizeof(s));
    	  p += sizeof(s) ;			// XXX see below
    	  curframe->line_num = s;
    	  //*((short *)p)++;			// store the line number
	  p += sizeof(short);			// point past the offset
	}
	i = 0;					// assume no dots here
	if (*p++ == CHKDOTS)			// dots here?
	  i = *p;				// get number of dots
	if (curframe->level != i)		// different dots?
	  ERROR(-ERRM14)			// complain
		// FOR DOTS STILL NEED TO CHECK DOTS AND NEW ROUTINE
		// AND LESSER DOTS BETWEEN SOURCE AND DESTINATION

	if ((curframe->symbol == NULL) &&	// need symbol space?
	    (rouadd->num_vars))			// any vars?
	{ curframe->symbol = 
	    mv1malloc(rouadd->num_vars * sizeof(short)); // symbol index space
	  for (i = 0; i < rouadd->num_vars; i++) // for each one
	    curframe->symbol[i] = -1;		// mark not setup
	}
	mumpspc = curframe->pc;			// get the new pc
	break;					// return to interp

      case CMXECUT:				// XECUTE
	partab.jobtab->commands++;		// count a command
	tmp = (cstring *) astk[--asp];		// get the arg
	source_ptr = tmp->buf;			// the data part
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	comp_ptr = cptr->buf;			// the data part
	parse();				// compile it
	*comp_ptr++ = CMQUIT;			// quit from the execute
	*comp_ptr++ = ENDLIN;			// JIC
	*comp_ptr++ = ENDLIN;			// JIC
	cptr->len = (short) (comp_ptr - cptr->buf); // get the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	if ((partab.jobtab->cur_do + 1) >= MAX_DO_FRAMES)
	  ERROR(-(ERRMLAST+ERRZ8))		// too many
	partab.jobtab->dostk[partab.jobtab->cur_do].pc = mumpspc;
	partab.jobtab->cur_do++;		// increment do frame
	mumpspc = cptr->buf;			// new pc
	SHM_SET(partab.jobtab->dostk[partab.jobtab->cur_do].routine_ref, tmp->buf);
	partab.jobtab->dostk[partab.jobtab->cur_do].pc = mumpspc;
	partab.jobtab->dostk[partab.jobtab->cur_do].symbol = NULL;
	partab.jobtab->dostk[partab.jobtab->cur_do].newtab = NULL;
	partab.jobtab->dostk[partab.jobtab->cur_do].endlin =
	  mumpspc + cptr->len - 4;
	//partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_qu = 0;
	X_Clear(partab.jobtab->dostk[partab.jobtab->cur_do].rounam.var_xu);
	partab.jobtab->dostk[partab.jobtab->cur_do].vol = partab.jobtab->vol;
	partab.jobtab->dostk[partab.jobtab->cur_do].uci = partab.jobtab->uci;
	partab.jobtab->dostk[partab.jobtab->cur_do].line_num = 0;
	partab.jobtab->dostk[partab.jobtab->cur_do].type = TYPE_XECUTE;
	partab.jobtab->dostk[partab.jobtab->cur_do].level = 0;
	partab.jobtab->dostk[partab.jobtab->cur_do].estack =
	  partab.jobtab->dostk[partab.jobtab->cur_do - 1].estack;
	partab.jobtab->dostk[partab.jobtab->cur_do].flags = 0;
	partab.jobtab->dostk[partab.jobtab->cur_do].savasp = savasp;
	partab.jobtab->dostk[partab.jobtab->cur_do].savssp = savssp;
	partab.jobtab->dostk[partab.jobtab->cur_do].asp = asp;
	partab.jobtab->dostk[partab.jobtab->cur_do].ssp = ssp;
	partab.jobtab->dostk[partab.jobtab->cur_do].isp = isp;
	savasp = asp;
	savssp = ssp;
	if (infor)
	{ partab.jobtab->dostk[partab.jobtab->cur_do].flags |= DO_FLAG_FOR;
	  infor = 0;
	}
	break;					// return to interp

      case CHKDOTS:				// check current level
	i = *mumpspc++;				// get number of dots
	if (i == partab.jobtab->dostk[partab.jobtab->cur_do].level)
	  break;				// same, just continue
	if (i > partab.jobtab->dostk[partab.jobtab->cur_do].level)
	{ mumpspc = partab.jobtab->dostk[partab.jobtab->cur_do].endlin;
	  break;				// greater than current, cont
	}
	opc = CMQUIT;				// pretend it was QUIT
	partab.jobtab->commands--;		// don't count the command
						// and fall through
      case CMQUIT:				// QUIT no args
      case CMQUITA:				// QUIT with args
	partab.jobtab->commands++;		// count a command
	if (infor)				// quit from a for?
	{ if (opc == CMQUITA)			// did it have an arg
	    ERROR(-ERRM16)			// complain
	  asp = savasp;
	  forx = (for_stack *) astk[--asp];	// get the frame
	  infor = forx->type & FOR_NESTED;	// check nesting
	  mumpspc = forx->quit;			// new pc
	  ssp = ((u_char *) forx - sstk);	// reset string stack
	  savssp = ssp;				// needs to be better
	  savasp = asp;				// needs to be better
	  break;				// and continue
	}
	curframe = &partab.jobtab->dostk[partab.jobtab->cur_do]; // point at it
	if ((curframe->type == TYPE_RUN) ||
	    (curframe->type == TYPE_JOB))
	{ if (opc == CMQUIT) return opc;	// return the quit
	  return (cstringtoi((cstring *) astk[--asp])
	  	  | BREAK_QN); 			// tell it how many
	}
	if ((curframe->type == TYPE_EXTRINSIC) && // was it a $$?
	    (opc == CMQUIT))			// and a normal QUIT
	  ERROR(-ERRM17)			// complain
	if ((curframe->type != TYPE_EXTRINSIC) && // was it NOT a $$?
	    (opc != CMQUIT))			// and a QUIT with arg
	  ERROR(-ERRM16)			// complain
	if (TP_AtStartFrame())			// leaving the TSTART frame?
	{ TP_Rollback();			// the transaction is gone
	  if (!partab.jobtab->error_frame)	// and not by an error
	    ERROR(-(ERRZ101+ERRMLAST))
	}
	if (curframe->newtab != NULL)		// any news there?
	  ST_Restore((ST_newtab *) curframe->newtab); // restore them

	infor = curframe->flags & DO_FLAG_FOR;	// reset for flag if reqd
	if (curframe->flags & DO_FLAG_ATT) 	// if we attached
	{ if (curframe->symbol != NULL)		// had some vars?
	    ST_SymDet(((rbd *) SHM_GET(curframe->routine_ref))->num_vars,
	              curframe->symbol);	// detach symbols
	  Routine_Detach((rbd *) SHM_GET(curframe->routine_ref)); // detach routine
	}
	cptr = NULL;				// shut up the c compiler
	if (opc == CMQUITA)			// if there was an arg
	  cptr = (cstring *) astk[--asp];	// pick it up
	savasp = curframe->savasp;
	savssp = curframe->savssp;
	asp = curframe->asp;
	ssp = curframe->ssp;
	isp = curframe->isp;
	if (opc == CMQUITA)			// if there was an arg
	{ ptr1 = (cstring *) &sstk[ssp];	// where we will put it
	  bcopy(cptr, ptr1, cptr->len + sizeof(short) + 1); // copy it
	  ssp = ssp + ptr1->len + sizeof(short) + 1; // protect it
	  astk[asp++] = (u_char *) ptr1;	// save the address
	}
	if ((curframe->type == TYPE_EXTRINSIC) || // if it's extrinsic
	    (curframe->level))			// or argless do
	  partab.jobtab->test = (curframe->flags & DO_FLAG_TEST); // set $TEST
	mumpspc = partab.jobtab->dostk[--partab.jobtab->cur_do].pc;
	if ((partab.jobtab->error_frame > partab.jobtab->cur_do) &&
	    (partab.jobtab->cur_do < partab.jobtab->etrap_at))
	  ERROR(0)				// drop into error again
	break;

      case CMTSTART:				// TSTART
	LB_Clear(); RB_Floor();				// clear local buffers
	partab.jobtab->commands++;		// count a command
	s = TP_Start(asp, ssp, savasp, savssp, infor, mumpspc);
	if (s < 0) ERROR(s)
	break;

      case CMTCOMMIT:				// TCOMMIT
	LB_Clear(); RB_Floor();
	partab.jobtab->commands++;
	s = TP_Commit();
	if (s < 0) ERROR(s)
	if (s == 0) break;			// committed
	j = 1;					// validation failed: restart
	goto tp_restart;

      case CMTROLLB:				// TROLLBACK
      case CMTROLLBA:				// TROLLBACK n
	LB_Clear(); RB_Floor();
	partab.jobtab->commands++;
	i = 0;					// all of them
	if (opc == CMTROLLBA)
	  i = cstringtoi((cstring *) astk[--asp]); // level
	if (!tp_level) ERROR(-(ERRZ98+ERRMLAST))
	if (i < 0)				// levels to drop
	{ i += tp_level;
	  if (i < 0) ERROR(-(ERRZ102+ERRMLAST))
	}
	else if (i >= tp_level) ERROR(-(ERRZ102+ERRMLAST))
	s = TP_RollbackTo(i);
	if (s < 0) ERROR(s)
	break;

      case CMTRESTART:				// TRESTART
	LB_Clear(); RB_Floor();
	partab.jobtab->commands++;
	if (!tp_level) ERROR(-(ERRZ98+ERRMLAST))
	j = 0;					// asked for
tp_restart:
	RB_Floor();				// read the remote blocks again
	s = TP_Restart(j, &asp, &ssp, &savasp, &savssp, &infor, &mumpspc);
	if (s < 0) ERROR(s)
	break;

      case VARTL:				// $TL[EVEL]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf, tp_level);
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case VARTR:				// $TR[ESTART]
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf, tp_restarts);
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case CMLCKU:				// un LOCK all
        LB_Clear(); RB_Floor();
	partab.jobtab->commands++;		// count a command
	s = DGP_Barrier();			// updates before release
	if (s < 0) ERROR(s)
	LCK_Remove(0);				// doit
	break;					// and exit
      case CMLCK:				// LOCK #args()
      case CMLCKP:				// LOCK + #args()
      case CMLCKM:				// LOCK - #args()
        LB_Clear(); RB_Floor();				// clear local buffers
	partab.jobtab->commands++;		// count a command
	j = cstringtoi((cstring *) astk[--asp]); // get the timeout
	args = *mumpspc++;			// get arg count
	p = &sstk[ssp];				// where it goes
	if ((long) p & 1) p++;			// ensure even
	cptr = (cstring *) p;			// for function call
	for (i = 0; i < args; i++)		// for each arg
	{ s = UTIL_mvartolock((mvar *) astk[--asp], p + sizeof(short));
	  if (s < 0) ERROR(s)			// check for error
	  *((short *)p) = s;			// save the size
          // dumpCStr("mvartolock", (cstring*)p);
	  p = p + s + sizeof(short) + sizeof(char);// add the length, count null
	  if ((long) p & 1) p++;		// ensure even
	}
	if (opc == CMLCK)
	  s = LCK_Old(args, cptr, j, 0);	// old style lock
	else if (opc == CMLCKP)
	  s = LCK_Add(args, cptr, j, 0);	// lock plus
	else
	  s = LCK_Sub(args, cptr, 0);		// lock minus
	if (s < 0) ERROR(s)			// check for error
	break;					// keep trucking

      case CMNEW:				// new variables
      case CMNEWB:				// exclusive new variables
	partab.jobtab->commands++;		// count a command
	cptr = NULL;				// flag for $ETRAP
	list = (var_u *) ALIGN_STRUCT(&sstk[ssp], &ssp); // where we put this XXX
	flag = *mumpspc++;			// get arg count
	args = 0;				// for the calls
	for (i = 0; i < flag; i++)		// for each arg
	{ var = (mvar *) astk[--asp];		// get next from list
	  //list[args++].var_qu = var->name.var_qu; // get each name
	  //if (list[args - 1].var_qu == 0)	// an index type?
	  list[args++].var_xu = var->name.var_xu; // get each name
	  if (X_Empty(list[args - 1].var_xu))	// an index type?
	  { rouadd =
	     (rbd *) (SHM_GET(partab.jobtab->dostk[partab.jobtab->cur_do].routine_ref));
	    //vt = (chr_q *) (((u_char *) rouadd) + rouadd->var_tbl);
	    //list[args - 1].var_qu = vt[var->volset - 1]; // get the var name
	    vt = (chr_x *) (((u_char *) rouadd) + rouadd->var_tbl);
	    list[args - 1].var_xu = vt[var->volset - 1]; // get the var name
	  }
	  if (var->slen)			// any subscripts
	    ERROR(-(ERRMLAST+ERRZ13))		// not permitted
	  if (var->uci != UCI_IS_LOCALVAR) 	// local?
	    ERROR(-(ERRMLAST+ERRZ13))		// not permitted
	  if (var->name.var_cu[0] == '$') 	// special var?
	  { if (opc != CMNEW) ERROR(-ERRM8)	// can't do that
	    if ((strncasecmp((const char *) &var->name.var_cu[0], "$et\0", 4) == 0) ||
	        (strncasecmp((const char *) &var->name.var_cu[0], "$etrap\0", 7) == 0))
	    { X_set("$ETRAP\0\0", &var->name.var_cu[0], 8);
	      //list[args - 1].var_qu = var->name.var_qu; // ensure list OK
	      list[args - 1].var_xu = var->name.var_xu; // ensure list OK
	      s = ST_GetAdd(var, &cptr);	// get address of current value
	      if (s < 1) cptr = NULL;		// ignore junk
	    }
	    else
	      if ((strncasecmp((const char *) &var->name.var_cu[0], "$es\0", 4) == 0) ||
	          (strncasecmp((const char *) &var->name.var_cu[0], "$estack\0", 8) == 0))
	    { partab.jobtab->dostk[partab.jobtab->cur_do].estack =
		partab.jobtab->cur_do;		// set new estack value
	      --args;				// decrease arg count
	    }
	    else ERROR(-ERRM8)			// can't do that
	  }
	}
	if ((args == 0) && (flag))		// in case it was a NEW $ES
	{ break;
	}
	if (opc == CMNEW) s = ST_New(args, list); // a new
	else s = ST_NewAll(args, list);		// or a new except
	if (s < 0) ERROR(s)			// complain on error
	if (cptr != NULL)			// need to restore $ETRAP?
	{ var = (mvar *) ALIGN_STRUCT(&sstk[ssp], &ssp); // where to put this XXX
	  X_set("$ETRAP\0\0", &var->name.var_cu[0], 8);
	  var->uci = UCI_IS_LOCALVAR;		// local
	  var->volset = 0;
	  var->slen = 0;			// no subscripts
	  s = ST_Set(var, cptr);		// set it back
	  if (s < 0) ERROR(s)			// complain on error
	}
	break;

      case CMKILL:				// kill 1 var
      case CMKVAL:
      case CMKSUBS:
        j = CMKVAL  == opc ? KILL_VAL :         // calc. flags
            CMKSUBS == opc ? KILL_SUBS : KILL_ALL;
	partab.jobtab->commands++;		// count a command
	var = (mvar *)astk[--asp];		// get the var
	if (var->uci == UCI_IS_LOCALVAR) 	// if it's local
	{ if (var->name.var_cu[0] == '$')
	    ERROR(-ERRM8)			// can't do that
	  s = ST_KillEx(var, j);		// do it - local
	}
	else if (var->name.var_cu[0] == '$') 	// ssvn?
        { if (CMKILL != opc)
            ERROR(-ERRM29); 
          s = SS_Kill(var);			// do it - ssvn
        }
	else
	{ bcopy(var, &(partab.jobtab->last_ref),
	    MVAR_SIZE + var->slen);	        // update naked
	    s = DB_KillEx(var, j);		// do it - global
	}
	if (s < 0) ERROR(s)			// complain on error
	break;
      case CMKILLB:				// kill but()
      case CMKVALB:
      case CMKSUBSB:
        j = CMKVALB == opc ? KILL_VAL :         // calc. flags
            CMKSUBSB == opc ? KILL_SUBS : KILL_ALL;
	partab.jobtab->commands++;		// count a command
	list = (var_u *) ALIGN_STRUCT(&sstk[ssp], &ssp); // where we put this XXX
	args = *mumpspc++;			// get arg count
	for (i = 0; i < args; i++)		// for each arg
	{ var = (mvar *) astk[--asp];		// point at mvar
	  if (var->uci != UCI_IS_LOCALVAR)	// local?
	    ERROR(-(ERRMLAST+ERRZ13))		// not permitted
	  if (var->slen)			// any subscripts
	    ERROR(-(ERRMLAST+ERRZ13))		// not permitted
	  if (var->volset)			// index type?
	  { rouadd = (rbd *)
	      (SHM_GET(partab.jobtab->dostk[partab.jobtab->cur_do].routine_ref));
	    //vt = (chr_q *) (((u_char *) rouadd) + rouadd->var_tbl);
	    vt = (chr_x *) (((u_char *) rouadd) + rouadd->var_tbl);
	    					// point at var table
	    //var->name.var_qu = vt[var->volset - 1];    // get the var name
	    var->name.var_xu = vt[var->volset - 1];    // get the var name
	  }
	  //list[i].var_qu = var->name.var_qu;	// get the name
	  list[i].var_xu = var->name.var_xu;	// get the name
	}
	s = ST_KillAllEx(args, list, j);	// do it in symbol
	if (s < 0) ERROR(s)			// complain on error
	break;

      case NEWBREF:				// push a null on astk[] etc.
	var = (mvar *) astk[asp - 1];		// point at previous mvar
	if (var->uci != UCI_IS_LOCALVAR)	// local?
	  ERROR(-(ERRMLAST+ERRZ13))		// not permitted
	if (var->slen)				// any subscripts
	  ERROR(-(ERRMLAST+ERRZ13))		// not permitted
	if (var->volset)                         // reuse the routine's slot
	  s = ST_LocateIdx(var->volset - 1);
	else
	  s = ST_Create(&var->name.var_xu);
	if (s < 0) ERROR(s)			// die on error
	if (var->volset)                         // argument outlives this frame
	{ var->name = symtab[s].varnam;
	  var->volset = 0;
	}
	if (symtab[s].data == ST_DATA_NULL)	// if data block undef
	{ symtab[s].data = mv1malloc(DTMINSIZ);	// allocate some mem
	  if (symtab[s].data == NULL) ERROR(-(ERRZ56+ERRMLAST)) // no memory
	  bzero(symtab[s].data, DTMINSIZ);	// clear it
	  symtab[s].data->attach = 1;		// this one attached
	  symtab[s].data->dbc = VAR_UNDEFINED;	// say undefined
	  ST_TpCreated(s);			// transactions
	}
	astk[asp++] = (u_char *) symtab[s].data; // save the address
	astk[asp++] = NULL;			// store a null
	break;

      case VARUNDF:				// setup undefined pointer
	astk[asp++] = (u_char *) &var_undefined;
	break;

      case LINENUM:				// set current line number
  	ASSERT (sizeof(s) == 2);
  	bcopy(mumpspc, &s, sizeof(s));
  	mumpspc += sizeof(s);
	partab.jobtab->dostk[partab.jobtab->cur_do].line_num = s;
	//*((short *)mumpspc)++;		// store the line number
  	ASSERT (sizeof(s) == 2);
  	bcopy(mumpspc, &s, sizeof(s));
	partab.jobtab->dostk[partab.jobtab->cur_do].endlin = mumpspc + s;
  	mumpspc += sizeof(s);
      	//*((short *)mumpspc)++;	// store the line number
	if (partab.debug < 0)			// in debug?
	{ s = Debug(savasp, savssp, 0);		// do it
	  if (s == OPHALT) return s;		// halt if reqd
	  if (s < 0) ERROR(s)			// complain if reqd
	}
	break;					// and continue

      case LOADARG:				// illegal in line
	if (partab.jobtab->dostk[partab.jobtab->cur_do].level) // if dots
	{ i = *mumpspc + 1;			// get args + arg count
	  if (mumpspc[i] == LINENUM)		// if a LINENUM
	  { i += ((sizeof(short) * 2) + 1);	// skip that
	    { if (mumpspc[i] == CHKDOTS)	// if that's a CHKDOTS
	      mumpspc = &mumpspc[i];		// point at it
	      break;				// and quit
	    }
	  }
	}
	ERROR(-ERRM11)				// complain
      case JMP:					// Jump
    	ASSERT(sizeof(s) == 2);
    	bcopy(mumpspc, &s, sizeof(s));
    	mumpspc += sizeof(s);
	//s = *((short *)mumpspc)++;		// get the offset
	mumpspc = mumpspc + s;			// jump
	break;
      case CMFOR0:				// argless FOR
	partab.jobtab->commands++;		// count a command
	forx = (for_stack *) ALIGN_STRUCT(&sstk[ssp], &ssp); // where to put for stuf XXX
	ssp = ssp + sizeof(for_stack);		// protect it
	astk[asp++] = (u_char *) forx;		// save the address
	savasp = asp;				// protect these
	savssp = ssp;				// needs to be better
	forx->type = FOR_TYP_0;			// save type
	if (infor)
	{ forx->type |= FOR_NESTED;		// check for nesting
	}
    	ASSERT(sizeof(s) == 2);
    	bcopy(mumpspc, &s, sizeof(s));
    	mumpspc += sizeof(s);
	//s = *((short *)mumpspc)++;		// get the offset
	forx->quit = mumpspc + s;		// save the new address
	infor = 1;				// say in a for loop
	break;					// and keep trucking

      case CMFOR1:				// for with 1 arg
	cptr = (cstring *)astk[--asp];		// the value
	forx = (for_stack *) astk[asp-1];	// the for info
	forx->type = (forx->type & ~15) | FOR_TYP_1; // set type
	s = forx->svar;				// get syment
	if (s == -1)				// mvar type
	{ s = ST_Set(forx->var, cptr);		// set it
	}
	else
	{ s = ST_SymSet(s, cptr);		// or this way
	}
	if (s < 0) ERROR(s)			// check error
	if (mumpspc == forx->startpc)		// out of arguments
	{ forx->nxtarg = NULL;			// flag it
	}
	else
	{ forx->nxtarg = mumpspc;		// next one
	  mumpspc = forx->startpc;		// set the pc
	}
	break;					// and go do it

      case CMFOR2:				// for with 2 args
	forx = (for_stack *) astk[asp-3];	// the for info
	forx->type = (forx->type & ~15) | FOR_TYP_2; // set type
	forx->increment = (u_char *) &sstk[ssp]; // where we will put it
	cptr = (cstring *)astk[--asp];		// point at the incr
	p = cptr->buf;
	s = ncopy(&p, forx->increment);		// copy numerically
	if (s < 0) ERROR(s)
	ssp += s + 2;				// cover it
	savssp = ssp;
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *)astk[--asp];		// point at the start value
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);		// copy numerically
	if (s < 0) ERROR(s)
	cptr->len = s;				// start value now in cptr
	ssp += s + 4;
	s = forx->svar;				// get syment
	if (s == -1)				// mvar type
	{ s = ST_Set(forx->var, cptr);	// set it
	}
	else
	{ s = ST_SymSet(s, cptr);		// or this way
	}
	if (s < 0) ERROR(s)			// check error
	if (mumpspc == forx->startpc)		// out of arguments
	{ forx->nxtarg = NULL;			// flag it
	}
	else
	{ forx->nxtarg = mumpspc;		// next one
	  mumpspc = forx->startpc;		// set the pc
	}
	break;					// go do it

      case CMFOR3:				// for with 3 args
	forx = (for_stack *) astk[asp-4];	// the for info
	forx->type = (forx->type & ~15) | FOR_TYP_3; // set type
	forx->done = (u_char *) &sstk[ssp];	// where we will put it
	cptr = (cstring *)astk[--asp];		// point at final value
	p = cptr->buf;
	s = ncopy(&p, forx->done);		// copy numerically
	if (s < 0) ERROR(s)
	ssp += s + 2;				// cover it
	forx->increment = (u_char *) &sstk[ssp]; // where we will put it
	cptr = (cstring *)astk[--asp];		// point at the incr
	p = cptr->buf;
	s = ncopy(&p, forx->increment);		// copy numerically
	if (s < 0) ERROR(s)
	ssp += s + 2;				// cover it
	savssp = ssp;
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	ptr1 = (cstring *)astk[--asp];		// point at the start value
	p = ptr1->buf;
	s = ncopy(&p, cptr->buf);		// copy numerically
	if (s < 0) ERROR(s)
	cptr->len = s;				// start value now in cptr
	s = forx->svar;				// get syment
	if (s == -1)				// mvar type
	{ s = ST_Set(forx->var, cptr);		// set it
	}
	else
	{ s = ST_SymSet(s, cptr);		// or this way
	}
	if (s < 0) ERROR(s)			// check error
	if (mumpspc == forx->startpc)		// out of arguments
	{ forx->nxtarg = NULL;			// flag it
	}
	else
	{ forx->nxtarg = mumpspc;		// next one
	  mumpspc = forx->startpc;		// set the pc
	}

	if (forx->increment[0] == '-')		// going backwards?
	{ i = runtime_comp((char *) cptr->buf, (char *) forx->done); // past limit
	}
	else
	{ i = runtime_comp((char *) forx->done, (char *) cptr->buf); // past limit forwards
	}

	if (i)					// all done?
	{ mumpspc = forx->nxtarg;		// get address of next bit
	  if (mumpspc != NULL) break;
	  mumpspc = forx->quit;			// quit address
	  infor = forx->type & FOR_NESTED;	// reset infor
	  --asp;				// decrement address stack
	  ssp = ((u_char *) forx) - sstk;	// and string pointer
	  savasp = asp;
	  savssp = ssp;
	}
	break;					// go do it

      case CMFORSET:				// setup FOR code
	partab.jobtab->commands++;		// count a command
	i = *mumpspc;				// get var type
	var = NULL;				// clear var address
	if (i == TYPVARIDX)			// index type?
	{ mumpspc++;				// skip type
	  i = *mumpspc++;			// get var idx
	  s = ST_LocateIdx(i);                   // attach once, use cached slot
	  if (s < 0) ERROR(s)
	}
	else
	{ var = (mvar *) ALIGN_STRUCT(&sstk[ssp], &ssp); // somewhere to put it XXX
          s = buildmvar(var, 0, asp);		// build it
	  if (s < 0) ERROR(s)			// check it
	  asp = s;				// restore returned asp
	  if (var->uci != UCI_IS_LOCALVAR)	// not a local?
	    ERROR(-(ERRMLAST+ERRZ13))		// must be local
	  ssp = ssp + var->slen + MVAR_SIZE;
	  s = -1;				// flag var type
	}
	forx = (for_stack *) ALIGN_STRUCT(&sstk[ssp], &ssp); // where to put for stuf XXX
	ssp = ssp + sizeof(for_stack);		// protect it
	astk[asp++] = (u_char *) forx;		// save the address
	savasp = asp;				// protect these
	savssp = ssp;				// needs to be better
	forx->type = FOR_TYP_0;			// save type (none yet)
	if (infor) forx->type |= FOR_NESTED;	// check for nesting
	forx->svar = s;				// save syment
	forx->var = var;			// or mvar address
    	ASSERT(sizeof(s) == 2);
    	bcopy(mumpspc, &s, sizeof(s));
    	mumpspc += sizeof(s);
	//s = *((short *)mumpspc)++;		// get the offset
	forx->startpc = mumpspc + s;		// save the new address
    	ASSERT(sizeof(s) == 2);
    	bcopy(mumpspc, &s, sizeof(s));
    	mumpspc += sizeof(s);
	//s = *((short *)mumpspc)++;		// get the offset
	forx->quit = mumpspc + s;		// save the new address
	infor = 1;				// say in a for loop
	break;					// and keep trucking

      case CMFOREND:				// Jump
	forx = (for_stack *) astk[savasp-1];	// get for frame addr
	if ((forx->type & 7) == FOR_TYP_1)	// single arg?
	{ mumpspc = forx->nxtarg;		// get address of next bit
	  if (mumpspc != NULL) break;
	  mumpspc = forx->quit;			// quit address
	  infor = forx->type & FOR_NESTED;	// reset infor
	  --savasp;				// decrement address stack
	  savssp = ((u_char *) forx - sstk);	// reset string stack
	  ssp = savssp;
	  asp = savasp;
	  break;				// and exit
	}

	s = forx->svar;				// syment

	if (s == -1)				// mvar type?
	{ s = ST_GetAdd(forx->var, &ptr1);	// get index
	    if (s == -ERRM6) ERROR(-ERRM15)	// complain
	    if (s < 0) ERROR(s)			// or this way
	}
	else
	{ data = symtab[s].data;		// get data block address
	  if (data == NULL) ERROR(-ERRM15)	// complain if missing
	  if (data->dbc == VAR_UNDEFINED)
	    ERROR(-ERRM15)			// complain if missing
	  ptr1 = (cstring *) &data->dbc;	// point at it
	}	
	p = ptr1->buf;				// point at the data
	cptr = (cstring *) &sstk[ssp];		// some space
	s = ncopy(&p, cptr->buf);
	if (s < 0) ERROR(s)
	strcpy((char *) temp, (char *) forx->increment);
	s = runtime_add((char *) cptr->buf, (char *) temp);	// increment the index
	if (s < 0) ERROR(s)
	cptr->len = s;

	if ((forx->type & 7) == FOR_TYP_3)	// three arg type
	{ if (forx->increment[0] == '-')	// going backwards?
	  { i = runtime_comp((char *) cptr->buf, (char *) forx->done); // past limit
	  }
	  else
	  { i = runtime_comp((char *) forx->done, (char *) cptr->buf); // past limit forwards
	  }

	  if (i)				// all done?
	  { mumpspc = forx->nxtarg;		// get address of next bit
	    if (mumpspc != NULL) break;
	    mumpspc = forx->quit;		// quit address
	    infor = forx->type & FOR_NESTED;	// reset infor
	    --savasp;				// decrement address stack
	    savssp = ((u_char *) forx - sstk);	// reset string stack
	    ssp = savssp;
	    asp = savasp;
	    break;				// and exit
	  }
	}
	s = forx->svar;				// syment
	if (s == -1)				// mvar type
	{ s = ST_Set(forx->var, cptr);		// set it back
	  if (s < 0) ERROR(s)			// complain on error
	}
	else					// smart type
	{ s = ST_SymSet(s, cptr);		// set it this way
	  if (s < 0) ERROR(s)			// complain on error
	}
	mumpspc = forx->startpc;		// point at code again
	break;					// and go do it

      case OPNOP:				// NOP
	break;					// do nothing

// ************** Indirection stuff **************
      case INDREST:				// restore isp and mumpspc
    	// ASSERT (sizeof(isp) == sizeof(long));
    	bcopy(mumpspc, &isp, sizeof(isp));
    	mumpspc += sizeof(isp);
	//isp = *((int *)mumpspc)++;		// restore the isp
    	// ASSERT(sizeof(mumpspc) == sizeof(long));
    	bcopy(mumpspc, &mumpspc, sizeof(mumpspc));
	//mumpspc = *((u_char **)mumpspc);	// and the mumpspc
	break;					// continue

      case INDCLOS:				// CLOSE indirect
      case INDDO:				// DO indirect
      case INDGO:				// GOTO indirect
      case INDHANG:				// HANG indirection
      case INDIF:				// IF indirection
      case INDJOB:				// JOB indirection
      case INDKILL:				// KILL indirection
      case INDLOCK:				// LOCK indirection
      case INDMERG:				// MERGE indirection
      case INDNEW:				// NEW indirection
      case INDOPEN:				// OPEN indirection
      case INDREAD:				// READ indirection
      case INDSET:				// SET indirection
      case INDUSE:				// USE indirection
      case INDWRIT:				// WRITE indirection
      case INDXEC:				// XECUTE indirection
	partab.jobtab->commands++;		// count a command
	cptr = (cstring *) astk[--asp];		// get string to eval
	if INDSNOK(cptr->len) ERROR(-(ERRZ58+ERRMLAST)) // too much indirection
	source_ptr = cptr->buf;			// what to compile
	comp_ptr = &istk[isp];			// where it goes
	switch (opc)				// dispatch on opc
	{ case INDCLOS:				// CLOSE
	    parse_close();
	    break;
	  case INDDO:				// DO
	    parse_do(1);
	    break;
	  case INDGO:				// GOTO
	    parse_goto(1);
	    break;
	  case INDHANG:				// HANG
	    parse_hang();
	    break;
	  case INDIF:				// IF
	    parse_if(isp);			// pass the isp to restore
	    break;
	  case INDJOB:				// JOB
	    parse_job(1);
	    break;
	  case INDKILL:				// KILL
	    parse_kill(*mumpspc++);             //   supply stored CMK variant
	    break;
	  case INDLOCK:				// LOCK
	    parse_lock();
	    break;
	  case INDMERG:				// MERGE
	    parse_merge();
	    break;
	  case INDNEW:				// NEW
	    parse_new();
	    break;
	  case INDOPEN:				// OPEN
	    parse_open();
	    break;
	  case INDREAD:				// READ
	    parse_read();
	    break;
	  case INDSET:				// SET
	    parse_set();
	    break;
	  case INDUSE:				// USE
	    parse_use();
	    break;
	  case INDWRIT:				// WRITE
	    parse_write();
	    break;
	  case INDXEC:				// XECUTE
	    parse_xecute();
	    break;
	}
	if (*source_ptr != '\0')		// must point at end of var
	  ERROR(-(ERRZ57+ERRMLAST))		// complain
	if INDANOK(comp_ptr) ERROR(-(ERRZ58+ERRMLAST)) // too much indirection
	*comp_ptr++ = INDREST;			// restore things
    	// ASSERT (sizeof(comp_ptr) == sizeof(long));
    	bcopy(&isp, comp_ptr, sizeof(isp));	// the isp to restore
    	comp_ptr += sizeof(isp);
	//*((int *)comp_ptr)++ = isp;
    	// ASSERT (sizeof(comp_ptr) == sizeof(long));
    	bcopy(&mumpspc, comp_ptr, sizeof(mumpspc));// and the mumpspc
    	comp_ptr += sizeof(mumpspc);
	//*((u_char **)comp_ptr)++ = mumpspc;
	mumpspc = &istk[isp];			// what we are going to do
	isp = (comp_ptr - &istk[isp]) + isp;	// adjust isp
	break;					// go do it


// *************** Start of xcalls ***************
      case XCCOMP:				// Xcall $&%COMPRESS()
	j = cstringtoi((cstring *)astk[--asp]); // get second arg
	ptr1 = (cstring *) astk[--asp];		// the first argument
	if ((j & 15) < 1) ERROR(-(ERRMLAST+ERRZ64)) // range check
	var = &partab.jobtab->last_ref;		// use this so all can see it
	s = UTIL_MvarFromCStr(ptr1, var);	// convert to an mvar
	if (s < 0) ERROR(s)			// complain on error
	s = DB_Compress(var, j);		// do it
	if (s < 0) ERROR(s)			// complain on error
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	cptr->len = itocstring(cptr->buf, s); 	// convert return to string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

//    case XCSIG:				// Xcall $&%SIGNAL()
//	done elsewhere

      case XCHOST:				// Xcall $&%HOST()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_host((char *)cptr->buf, ptr1, ptr2);  // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case XCFILE:				// Xcall $&%FILE()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_file((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case XCWAIT:				// Xcall $&%WAIT()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_wait((char *)cptr->buf, ptr1, ptr2);  // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case XCDEBUG:				// Xcall $&DEBUG()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_debug((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      case XCDIR:				// Xcall $&%DIRECTORY()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_directory((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCERR:				// Xcall $&%ERRMSG()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_errmsg((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCOPC:				// Xcall $&%OPCOM()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_opcom((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCSIG:				// Xcall $&%SIGNAL()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_signal((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCSPA:				// Xcall $&%SPAWN()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_spawn((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCVER:				// Xcall $&%VERSION()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_version((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCZWR:				// Xcall $&%ZWRITE()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_zwrite((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCE:					// Xcall $&E()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_e((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCPAS:				// Xcall $&PASCHK()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_paschk((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCV:					// Xcall $&V()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_v((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCX:					// Xcall $&X()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_x((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCXRSM:				// Xcall $&XRSM()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_xrsm((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCSETENV:				// Xcall $&%SETENV()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_setenv((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCGETENV:				// Xcall $&%GETENV()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_getenv((char *)cptr->buf, ptr1, ptr2); // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;
      case XCROUCHK:				// Xcall $&%ROUCHK()
	ptr2 = (cstring *) astk[--asp];		// get arg 2 (ignored)
	ptr1 = (cstring *) astk[--asp];		// get arg 1
        var2 = (mvar *) ALIGN_STRUCT(&sstk[ssp], &ssp); // some space XXX
        var2->nsubs = 255;
        ssp = ssp + sizeof(mvar);		// cover it
        X_set("$ROUTINE", &var2->name.var_cu, 8); // ^$R
	var2->volset = partab.jobtab->rvol;	// the volume
	var2->uci = partab.jobtab->ruci;	// and the uci
	s = UTIL_Key_BuildEx(var2, ptr1, &var2->key[0]); // build the key
	if (s < 0) ERROR(s)			// give up on error
	var2->slen = s;				// save the length
	i = Compile_Routine((mvar *) NULL,	// don't compile a routine
			    var2,		// check this one
			    &sstk[ssp]);	// use this temp space
	if (i < 0) ERROR(i)			// give up on error
	cptr = Err_CString();                   // compiler msgs
        cptr->buf[cptr->len] = '\0';            // trailing null
        memcpy(&sstk[ssp], cptr, sizeof(short) + cptr->len + 1);
        cptr = (cstring *) &sstk[ssp];
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;					// and exit

      case XCFORK:				// $&%FORK()
	ptr2 = (cstring *) astk[--asp];		// get arg 2 (ignored)
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_fork((char *)cptr->buf, ptr1, ptr2);	// do it
	if (s < 0) ERROR(s)			// give up on error
	cptr->len = s;				// save length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;					// done

      case XCIC:				// $&%IC()
	j = cstringtoi((cstring *) astk[--asp]); // get arg 2 (type)
	i = cstringtoi((cstring *) astk[--asp]); // get arg 1 (vol)
	if ((i > MAX_VOL) || (i < 1))
	  ERROR(-ERRM26)			// out of range
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = DB_ic(i, j);			// do it
	if (s < 0) ERROR(s)			// give up on error
	cptr->len = itocstring(cptr->buf, s);	// make a string
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;					// done

      case XCLEHMER:				// Xcall $&LEHMER()
	ptr2 = (cstring *) astk[--asp];		// get arg 2
	ptr1 = (cstring *) astk[--asp];		// get arg 1
	cptr = (cstring *) &sstk[ssp];		// where we will put it
	s = Xcall_lehmer((char *)cptr->buf, ptr1, ptr2);  // doit
        if (s < 0) ERROR(s)			// complain on error
	cptr->len = s;				// save the length
	ssp = ssp + sizeof(short) + cptr->len + 1; // point past it
	astk[asp++] = (u_char *) cptr;		// stack it
	break;

      default:					// can't happen
	ERROR(-(ERRMLAST+ERRZ14))		// i hope
    }						// end of switch(opc)  
  }						// end main while loop
}

// vim:ts=8:sw=8:et
