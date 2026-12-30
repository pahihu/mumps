// File: mumps/util/util_lock.c
//
// module database - Lock Utilities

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
 
// 10 July 2009 - minor fix to Dump_lt() routine - rdn


#include <stdio.h>                              // always include
#include <stdlib.h>                             // these two
#include <string.h>                             // for memcpy/memcmp
#include <strings.h>
#include <sys/types.h>                          // for u_char def
#include "mumps.h"                              // standard includes
#include "proto.h"                              // standard prototypes
#include "error.h"                              // errors
#include "compile.h"                            // for rbd definition
#include <unistd.h>                             // for sleep
#include <time.h>                               // for time functions
#include <sys/ipc.h>                            // semaphore stuff
#include <sys/sem.h>                            // semaphore stuff
#include <arpa/inet.h>				// for ntoh() stuff

#include "database.h"
#include "dgp.h"				// DGP protocol
#include "dgp_database.h"			// remote VOL stuff

#define LOCKTAB_VAR_SIZE   (sizeof(var_u) + (2 * sizeof(u_char)))

#define LCK_SLEEP            1

static
short LCK_HasRemote(int count, cstring *list, u_char *remote_vols)
{ int done, pos, size;
  int lvol, luci;
  cstring *current;
  short vol_count;
  
  // fprintf(stderr, "LCK_HasRemote: begin, count=%d\r\n", count); fflush(stderr);
  vol_count = 0;
  for (pos = 0; pos < MAX_VOL; pos++)
    remote_vols[pos] = 0;

  pos = 0;
  done = 0;
  while (done < count)                          // while more to do
  { current = (cstring *) &((u_char *)list)[pos]; // extract this entry
    // fprintf(stderr, "current->len=%d\r\n", current->len); fflush(stderr);
    luci = current->buf[1];
    if (luci != UCI_IS_LOCALVAR)
    { lvol = current->buf[0];
      // fprintf(stderr, "lvol=%d\r\n", lvol); fflush(stderr);
      if (shm_vols[lvol-1]->local_name[0])	// remote VOL ?
      { if (0 == remote_vols[lvol-1])		// not marked yet ?
          vol_count++;				//   count it
        remote_vols[lvol-1] = 1;		// mark volume
      }
    }
    size = sizeof(short) + current->len + sizeof(char); // calc length of entry
    if (size & 1) size += 1;                    // pad to even boundary
    pos = pos + size;                           // find next start pos
    done++;                                     // number done + 1
  }                                             // successful
  // fprintf(stderr, "LCK_HasRemote: done\r\n"); fflush(stderr);
  return vol_count;
}


short LCK_CopyRemote(int count,			// no. of LOCKs
                     cstring *list, 		// LOCKs
		     int local_vol, 		// local VOL filter
		     cstring *remote_list)	// return list
{ int done;					// processing done ?
  int pos;					// list read position
  int size;					// size of current entry
  int lvol, luci;				// LOCK UCI & VOL
  cstring *current;				// current lock entry
  short remote_count;				// no. of remote LOCK entries
  int docpy;					// do copy

  remote_list->len = 0;				// remote list empty
  remote_count = 0;				// no. of remote entries zero
  pos = 0;					// start read pos
  done = 0;					// processing not done
  while (done < count)                          // while more to do
  { current = (cstring *) &((u_char *)list)[pos]; // extract this entry
    luci = current->buf[1];			// lock UCI
    docpy = 0;					// assume don't copy
    if (luci != UCI_IS_LOCALVAR)
    { lvol = current->buf[0];			// lock VOL
      if (shm_vols[lvol-1]->local_name[0])	// remote VOL ?
      { docpy = local_vol == lvol;		//   filter by input param
      }
    }
    size = sizeof(short) + current->len + sizeof(char); // calc length of entry
    if (size & 1) size += 1;                    // pad to even boundary
    if (docpy)					// if copy entry
    { bcopy(&((u_char *) list)[pos], 
	    &remote_list->buf[remote_list->len], size);
      remote_list->len += size;			//   incr. remote list size
      remote_count++;				//   incr. no. of remote LOCKs
    }
    pos = pos + size;                           // find next start pos
    done++;                                     // number done + 1
  }                                             // successful
  return remote_count;
}


short LCK_StringToLock(int count, const cstring *list, cstring *out)
{ int done, pos, size;				// input positions
  int outpos, outsize;				// output positions
  const cstring *current;			// current cstring entry
  cstring *entry;				// output entry
  short current_len;				// length of current cstring
  short s;					// status
  mvar var;

  outpos = 0;
  pos = 0;
  done = 0;
  while (done < count)
  { current = (const cstring *) &((u_char *)list)[pos];
    current_len = ntohs(current->len);		// cvt to host fmt
    entry = (cstring *) &((u_char *)out)[outpos];
    // fprintf(stderr, "LCK_StringToLock: %s\n", &current->buf[0]); fflush(stderr);
    s = UTIL_MvarFromCStr(current, &var);
    if (s < 0) return s;
    s = UTIL_mvartolock(&var, &entry->buf[0]);
    if (s < 0) return s;
    entry->len = s;
    outsize = sizeof(short) + s + sizeof(char); // count null
    if (outsize & 1) outsize++;
    outpos += outsize;

    size = sizeof(short) + current_len + sizeof(char);
    if (size & 1) size++;
    pos += size;
    done++;
  }
  return outsize;
}


short LCK_LockToString(int count, const cstring *list, u_char *out)
{ int done, pos, size;
  int lvol, luci;
  cstring *current, *ptr;			// input and output cstrings
  short outpos;					// output position
  label_block *label;				// remote VOL label
  int slen;					// key length
  short s;					// status
  u_char *str;					// output string
  short p;					// position in str[]
  
  outpos = 0;
  pos = 0;
  done = 0;
  while (done < count)                          // while more to do
  { current = (cstring *) &((u_char *)list)[pos]; // extract this entry
    ptr     = (cstring *) &out[outpos];
    luci = current->buf[1];
    lvol = current->buf[0];

    ASSERT(luci != UCI_IS_LOCALVAR);		// check global var
    ASSERT(shm_vols[lvol-1]->local_name[0]);	// check remote VOL

    label = SHM_GET(shm_vols[lvol-1]->vollab_ref);

    str = &ptr->buf[0];				// begin building string
    p = 0;
    str[p++] = '^';
    str[p++] = '[';
    str[p++] = '"';
    p += UTIL_Cat_VarU(str + p, &label->uci[luci-1].name); // UCI name
    str[p++] = '"';
    str[p++] = ',';
    str[p++] = '"';
    p += UTIL_Cat_VarU(str + p, &label->volnam);// VOL name
    str[p++] = '"';
    str[p++] = ']';
    p += UTIL_Cat_VarU(str + p, (var_u *)&current->buf[2]); // var name

    // keys
    slen = current->len - sizeof(short) - sizeof(chr_x);
    // fprintf(stderr, "LCK_LockToString: slen=%d\r\n", slen);
    if (slen)					// has keys ?
    { // NB. lock entry has no slen, but UTIL_String_Key() requires it
      u_char old = current->buf[sizeof(chr_x) + 1];
      current->buf[sizeof(chr_x) + 1] = slen;
      s = UTIL_String_Key(&current->buf[sizeof(chr_x) + 1], 
			  str + p, MAX_SUBSCRIPTS);
      current->buf[sizeof(chr_x) + 1] = old;
      // NB. null terminates the string, but s does not includes it!
      if (s < 0) return s;
      p += s;
    }
    ptr->len = htons(p);			// length is w/o null
    p = sizeof(short) + p + sizeof(char);	// count null
    if (p & 1) p++;				// align out to even
    // fprintf(stderr,"LOCK entry: (%s)\r\n", str); fflush(stderr);
    outpos += p;				// next output pos
   
    size = sizeof(short) + current->len + sizeof(char); // calc length of entry
    if (size & 1) size += 1;                    // pad to even boundary
    pos += size;                           	// find next start pos
    done++;                                     // number done + 1
  }                                             // successful
  return outpos;
}

//****************************************************************
short UTIL_String_Lock( locktab *var,         	// address of lock entry
                        u_char *str)            // locn of dest string
{ int i;                                        // for loops
  int p = 0;                                    // string pointer
  int slen;                                     // subscript length
  u_char save;                                  // stuffing with struct
  uci_tab up;                                   // ptr to uci tab
  u_char *vp;                                   // ptr to vol name

  if (var->uci != UCI_IS_LOCALVAR)              // if it's a global var
  { str[p++] = '^';                             // lead off with the caret
    str[p++] = '[';                             // open bracket
    str[p++] = '"';                             // a leading quote
    up = SHM_GET(shm_vols[var->vol - 1]->vollab_ref)->uci[var->uci - 1]; // uci pointer
    for (i=0; i<MAX_NAME_BYTES; i++)            // for each possible character
    { if (up.name.var_cu[i] == '\0') break;     // done if we hit a null
      str[p++] = up.name.var_cu[i];             // copy the character
    }
    str[p++] = '"';                             // a trailing quote
    str[p++] = ',';                             // comma
    str[p++] = '"';                             // start quote for vol
    vp = SHM_GET(shm_vols[var->vol - 1]->vollab_ref)->volnam.var_cu; // point at name
    for (i=0; i<MAX_NAME_BYTES; i++)            // for each possible character
    { if (vp[i] == '\0') break;                 // done if we hit a null
      str[p++] = vp[i];                         // copy the character
    }
    str[p++] = '"';                             // a trailing quote
    str[p++] = ']';                             // closing bracket
  }                                             // end global specific stuf

  for (i = 0; i < MAX_NAME_BYTES; i++)          // now the name
  { if (var->name.var_cu[i] == '\0') break;     // quit when done
    str[p++] = var->name.var_cu[i];             // copy a byte
  }

  slen = var->byte_count - LOCKTAB_VAR_SIZE;    // subs len

  if (slen != 0)                                // if there are subscripts
  { save = var->name.var_cu[MAX_NAME_BYTES-1];  // save that value
    var->name.var_cu[MAX_NAME_BYTES-1] = (u_char) slen;// put len there for call
    i = UTIL_String_Key(&var->name.var_cu[MAX_NAME_BYTES-1], //do the subscripts
	&str[p], 255);
    var->name.var_cu[MAX_NAME_BYTES-1] = save;  // restore saved value
    if (i < 0) return i;                        // quit on error
    p = p + i;                                  // add to length
  }
  str[p] = '\0';                                // null terminate
  return (short) p;                             // return the length
}

//****************************************************************

short UTIL_mvartolock( mvar *var, u_char *buf)	// convert mvar to string
{ int i;                                        // a handy int
  //chr_q *vt;                                  // var table pointer
  chr_x *vt;                                    // var table pointer
  rbd *p;                                       // a handy pointer
  mvar srcvar;                                  // for trantab lookup

  if (var->uci == UCI_IS_LOCALVAR)              // if local
  { if (var->volset)                            // if index type
    { p = (rbd *) (SHM_GET(partab.jobtab->dostk[partab.jobtab->cur_do].routine_ref));
      //vt = (chr_q *) (((u_char *) p) + p->var_tbl); // point at var table
      //*((chr_q *) &buf[2]) = vt[var->volset - 1]; // get the var name
      vt = (chr_x *) (((u_char *) p) + p->var_tbl); // point at var table
      *((chr_x *) &buf[2]) = vt[var->volset - 1]; // get the var name
    }                                           // end index type
    else                                        // non index type
    //{ *((chr_q *) &buf[2]) = var->name.var_qu;// copy name
    { *((chr_x *) &buf[2]) = var->name.var_xu;	// copy name
    }
    //bcopy(&var->key[0], &buf[2 + sizeof(chr_q)], var->slen); // copy key
    //i = var->slen + sizeof(chr_q) + 2;          // how big it is
    bcopy(&var->key[0], &buf[2 + sizeof(chr_x)], var->slen); // copy key
    i = var->slen + sizeof(chr_x) + 2;          // how big it is
    buf[1] = UCI_IS_LOCALVAR;                   // setup as local
    buf[0] = 0;                                 // no vol set
    buf[i] = '\0';                              // ensure null terminated
    return (short) i;                           // return the length
  }                                             // end of local var code

  if (var->name.var_cu[0] == '$')               // ssvn?
  { i = SS_Norm(var);                           // normalize it
    if (i < 0) return (short)i;                 // quit on error
  }
  buf[0] = var->volset;                         // copy volset
  buf[1] = var->uci;                            // copy uci
  //*((chr_q *) &buf[2]) = var->name.var_qu;    // copy varname
  *((chr_x *) &buf[2]) = var->name.var_xu;      // copy varname
  if (!buf[0])                                  // if no volset
  { buf[0] = partab.jobtab->lvol;               // default
  }
  if (!buf[1])                                  // if no uci
  { if (var->name.var_cu[0] == '%')             // if % var
    { buf[1] = 1;                               // MGR
      buf[0] = 1;
    }
    else
    { buf[1] = partab.jobtab->luci;             // default
    }
  }
  if ((var->volset == 0)                        // no vol or uci
        && (var->uci == 0)
        && (systab->tt.ntab))                   // trantab lookup
  { srcvar.volset = buf[0];
    srcvar.uci = buf[1];
    srcvar.name.var_xu = var->name.var_xu;
    i = UTIL_TTFind(&systab->tt, &srcvar, &srcvar);
    if (i < 0)                                  // found?
    { buf[0] = srcvar.volset;                   // copy this
      buf[1] = srcvar.uci;                      // and this
      *((chr_x *) &buf[2]) = srcvar.name.var_xu; // and this
    }
  }                                             // end trantab lookup
  //bcopy(&var->key[0], &buf[sizeof(chr_q) + 2], var->slen); // copy key
  //i = var->slen + sizeof(chr_q) + 2;            // how big it is
  // fprintf(stderr, "LCK_mvartolock: slen=%d\r\n", var->slen);
  bcopy(&var->key[0], &buf[sizeof(chr_x) + 2], var->slen); // copy key
  i = var->slen + sizeof(chr_x) + 2;            // how big it is
  buf[i] = '\0';                                // ensure null terminated
  return (short) i;                             // return the length
}

//****************************************************************

short LCK_Combine(locktab *ptr)
{ locktab *next;                                // a handy pointer

  if (ptr == NULL) mv1_panic("Null pointer passed to LCK_Combine()");

  while (TRUE)
  { next = (locktab *) (((u_char *) (ptr)) + ptr->size); // where next
    if (((char *) next) >= 
        (((char *) SHM_GET(systab->lockstart_ref)) + systab->locksize))
      break;                                    // quit when done
    if (next != SHM_GET(ptr->fwd_link_ref)) break;           // quit if next not free
    if (next->job > -1)
      mv1_panic("Attempt to combine non-free in LCK_Combine()");
    ptr->size += SHM_GET(ptr->fwd_link_ref)->size;           // increment the new free space
    SHM_SET(ptr->fwd_link_ref, SHM_GET(next->fwd_link_ref));             // new block now points correct
  }                                             // prev block/this block merge
  return 0;                                     // finished OK
}                                               // end function LCK_Combine()

//****************************************************************
// Note, ptr has been removed from the lockhead list when we get here
//
short LCK_Free(locktab *ptr)
{ 
  locktab *currptr;
  locktab *prevptr = NULL;                      // handy ptr

  if (ptr == NULL)
    mv1_panic("Null pointer passed to LCK_Free()");// die

  currptr = SHM_GET(systab->lockfree_ref);                   // start here
  if (ptr < currptr)                            // freeing at start of mem sect
  { SHM_SET(ptr->fwd_link_ref, currptr);                    // this block becomes new
    SHM_SET(systab->lockfree_ref, ptr);                     // head of free list
    return LCK_Combine(SHM_GET(systab->lockfree_ref));       // see if we can combine the 2
  }

  while ((currptr != NULL) && (ptr > currptr)) // while more to look at
  { prevptr = currptr;                          // save current to prev
    currptr = SHM_GET(currptr->fwd_link_ref);                // move on
  }
  SHM_SET(ptr->fwd_link_ref, currptr);                      // point at next or NULL
  SHM_SET(prevptr->fwd_link_ref, ptr);                      // link us in here
  return LCK_Combine(prevptr);                  // see if we can combine the 2
}

//****************************************************************

locktab *LCK_Insert(int size)	// go thru share section for chunk of size
                                // returns ptr to free space
{ locktab *free_curr = NULL;                    // locktab traverse ptr
  locktab *free_prev = NULL;                    // prev locktab ptr
  locktab *ptr = NULL;                          // pointer to free spc
  locktab *p = NULL;                            // handy ptr
  locktab *prevptr = NULL;                      // another handy ptr
  int ret = systab->locksize + 1;               // size comparitor
  free_curr = SHM_GET(systab->lockfree_ref);                 // start here

  while (free_curr != NULL)                     // while more locktabs
  {
    if ((free_curr->size < ret) && (free_curr->size > size)) // if this space
    { ptr = free_curr;                          // more appropriate
      prevptr = free_prev;                      // save to previous
      ret = free_curr->size;                    // than last space, use
    }                                           // this one instead
    free_prev = free_curr;                      // save prev ptr
    free_curr = SHM_GET(free_curr->fwd_link_ref);            // check next one
  }                                             // end while
  if ((ptr == NULL) || (ret == (systab->locksize + 1))) // if neither has chgd
  { 	return NULL;                            // no space available
  }                                             // and try again
  else                                          // if both changed
  {	// **** the 64 on the next line will be # defined shortly
    if ((size + 64) < ptr->size)                // if way too big
    { p = (locktab *) ((u_char *) ptr + size);	// setup for new block
      SHM_SET(p->fwd_link_ref, SHM_GET(ptr->fwd_link_ref));              // point it at same
      p->size = ptr->size - size;               // init the size
      p->job = -1;                              // mark as free
      p->lock_count = 0;                        // initialise
      p->byte_count = 0;                        // these two also
      if (prevptr == NULL) SHM_SET(systab->lockfree_ref, p); // new head of freelist
      else SHM_SET(prevptr->fwd_link_ref, p);               // else link as usual

      ptr->size = size;                         // set this NOW
    }                                           // end if way too big
    else                                        // size just right
    { if (prevptr == NULL) SHM_SET(systab->lockfree_ref, SHM_GET(ptr->fwd_link_ref)); // link here
      else SHM_SET(prevptr->fwd_link_ref, SHM_GET(ptr->fwd_link_ref));	// or here
    }                                           // end else size OK
    return ptr;                                 // tell them where
  }                                             // end else get some space
  return NULL;                                  // finished NO SPACE
}                                               // end LCK_Insert

//****************************************************************


short LCK_Order(cstring *ent, u_char *buf, int dir) // get next/prev entry
{ locktab *lptr;                                // locktab entry we are doing
  locktab *plptr;                               // previous locktab entry
  int i;                                        // a handy int
  short s;                                      // for functions
  short x;                                      // for SEM's

  x = SemOp(SEM_LOCK, -1);                      // read lock SEM_LOCK
  if (x < 0) return x;                          // return error

  lptr = SHM_GET(systab->lockhead_ref);                      // get the list head
  plptr = NULL;                                 // init previous ptr
  while (lptr != NULL)                          // while more locktabs
  { i = ent->len;                               // length of entry
    if (i > lptr->byte_count) i = lptr->byte_count; // but if locktab is less
    s = memcmp(ent->buf, &lptr->vol, i);        // compare them
    if ((s == 0) && (lptr->byte_count != ent->len)) // if first part the same
    { s = 1;                                    // assume passed in greater
      if (lptr->byte_count > ent->len) s = -1;	// no - other way
    }                                           // end if first part the same
    if ((dir > 0) && (s < 0)) break;            // found in fwd direction
    if ((dir < 0) && (s <= 0))                  // found in the back direction
    { lptr = plptr;                             // point at previous
      break;                                    // and quit
    }                                           // end if found in back dir
    plptr = lptr;                               // remember that one
    lptr = SHM_GET(lptr->fwd_link_ref);                      // get the next one
  }                                             // end while more locktabs
  if ((dir < 0) && (lptr == NULL)) lptr = plptr; // adjust for last on ,-1)
  buf[0] = '\0';                                // null terminate
  s = 0;                                        // return value
  if (lptr != NULL)                             // got something ?
    s = UTIL_String_Lock(lptr, buf);            // convert it
  x = SemOp(SEM_LOCK, 1);                       // release SEM_LOCK
  return s;                                     // and return
}

//****************************************************************

short LCK_Get(cstring *ent, u_char *buf)        // get job#,lock_count
{ locktab *lptr;                                // locktab entry we are doing
  int i;                                        // a handy int
  short s = 0;                                  // return value
  short x;                                      // for SEM's
  buf[0] = '\0';                                // JIC

  x = SemOp(SEM_LOCK, -1);                      // read lock SEM_LOCK
  if (x < 0) return x;                          // return the error

  lptr = SHM_GET(systab->lockhead_ref);                      // init current locktab pointer
  i = ent->len;                                 // get length of supplied entry
  while (lptr != NULL)                          // while more lock tabs
  { if ((i == lptr->byte_count)	&&              // if bytes counts match
        (bcmp(ent->buf, &lptr->vol, i) == 0))	// is there a match ?
    { s = itocstring(buf, lptr->job);           // cvt job to str
      buf[s++] = ',';                           // copy in comma
      s = s + itocstring(&buf[s], lptr->lock_count); // cvt count to str
      break;                                    // found it
    }                                           // end if exact match
    lptr = SHM_GET(lptr->fwd_link_ref);                      // get next
  }                                             // end while more lock tabs
  x = SemOp(SEM_LOCK, 1);                       // release SEM_LOCK
  return s;                                     // return the count
}                                               // end function LCK_Get()

//****************************************************************

short LCK_Kill(cstring *ent)                    // remove an entry
{
 locktab *lptr;                                 // locktab entry we are doing
  locktab *plptr;                               // previous locktab entry
  int i;                                        // a handy int

  lptr = SHM_GET(systab->lockhead_ref);                      // init current locktab pointer
  plptr = NULL;                                 // init prev locktab pointer
  i = ent->len;                                 // get length of supplied entry
  while (lptr != NULL)                          // while more lock tabs
  { if (i == lptr->byte_count)                  // if bytes counts match
    { if (bcmp(ent->buf, &lptr->vol, i) == 0)	// is there a match ?
      { if (plptr == NULL)                      // killing head of lock tabs
        { SHM_SET(systab->lockhead_ref, SHM_GET(lptr->fwd_link_ref));	// bypass it
	  lptr->job = -1;                           // flag it as free
          LCK_Free(lptr);                       // add to the free list
          break;                                // finished OK
        }                                       // end if killing head of locks
        if ((plptr != NULL) && (lptr != NULL))	// killing mid list
        { SHM_SET(plptr->fwd_link_ref, SHM_GET(lptr->fwd_link_ref));     // bypass it
          lptr->job = -1;                       // flag it as free
          LCK_Free(lptr);                       // add to the free list
          break;                                // finished OK
        }                                       // end killing mid list
      }                                         // end if match
    }                                           // end if byte counts match

    plptr = lptr;                               // make current, previous
    lptr = SHM_GET(lptr->fwd_link_ref);                      // check next locktab
  }                                             // end while more lock tabs

  return 0;                                     // finished OK
}                                               // end function LCK_Kill()

//****************************************************************

void LCK_Remove(int job)                        // remove all locks for a job
{ locktab *lptr;                                // locktab entry we are doing
  locktab *plptr;                               // previous locktab entry
  short x;                                      // for SEM's
  int i;					// handy int

  if (!job) job = MV1_PID + 1; 			// current job

  // NB. a system message received from another system must not be passed
  //     on: two systems which mount each other would send it back and forth
  if ((job <= MAX_JOB) ||                       // local job ?
      (DGP_SYSJOB == job))                      //   OR this system shuts down
  { for (i = 0; i < MAX_VOL; i++)		// for each VOL
    { if (SHM_GET(shm_vols[i]->vollab_ref) == NULL)	// break if not mounted
        break;
      if (shm_vols[i]->local_name[0])	// remote VOL ?
      { DGP_UnLock(i, job);			//   remove remote LOCKs
      }
    }
  }

  x = SemOp(SEM_LOCK, -systab->maxjob);         // write lock SEM_LOCK
  if (x < 0) return;                            // return on error

  lptr = SHM_GET(systab->lockhead_ref);                      // init current locktab pointer
  plptr = NULL;                                 // init prev locktab pointer
  while (lptr != NULL)                          // while more lock tabs
  { if ((lptr->job == job) ||                   // if we own it
        ((255 == DGP_SYSID(job)) && 		//   OR system shutdown
         (DGP_SYSID(lptr->job) == (job&255))))	//   AND same system ID
    { if (plptr == NULL)                        // remove top node
      { SHM_SET(systab->lockhead_ref, SHM_GET(lptr->fwd_link_ref));      // link in new head lock node
        lptr->job = -1;                         // flag it as free
        LCK_Free(lptr);                         // add to the free list
        lptr = SHM_GET(systab->lockhead_ref);                // point at next
        plptr = NULL;                           // prev ptr still NULL
      }                                         // end if removing top node
      if ((plptr != NULL) && (lptr != NULL))	// if both ptrs defined
      { SHM_SET(plptr->fwd_link_ref, SHM_GET(lptr->fwd_link_ref));       // bypass it
        lptr->job = -1;                         // flag it as free
        LCK_Free(lptr);                         // add to the free list
        lptr = SHM_GET(plptr->fwd_link_ref);                 // point at next
      }                                         // end if both pointers defined
    }                                           // end if job numbers match
    else                                        // byte counts don't match
    { plptr = lptr;                             // make current, previous
      lptr = SHM_GET(lptr->fwd_link_ref);                    // check next locktab
    }                                           // end else job numbers !=
  }                                             // end while more lock tabs
  x = SemOp(SEM_LOCK, systab->maxjob);          // unlock SEM_LOCK
  return;                                       // return
}                                               // end function LCK_Remove()

//****************************************************************

void LCK_RemoveVOL(int volume)                  // remove all locks for a volume
{ locktab *lptr;                                // locktab entry we are doing
  locktab *plptr;                               // previous locktab entry
  short x;                                      // for SEM's

  ASSERT((0 < volume) && (volume <= MAX_VOL));
  if (NULL == SHM_GET(shm_vols[volume-1]->vollab_ref))	// not mounted ?
    return;					// just return

  x = SemOp(SEM_LOCK, -systab->maxjob);         // write lock SEM_LOCK
  if (x < 0) return;                            // return on error

  lptr = SHM_GET(systab->lockhead_ref);                      // init current locktab pointer
  plptr = NULL;                                 // init prev locktab pointer
  while (lptr != NULL)                          // while more lock tabs
  { if (lptr->vol == volume)                    // if we own it
    { systab->dgpSTART[lptr->job - 1] = 1;	// send RESTART to job
      if (plptr == NULL)                        // remove top node
      { SHM_SET(systab->lockhead_ref, SHM_GET(lptr->fwd_link_ref));      // link in new head lock node
        lptr->job = -1;                         // flag it as free
        LCK_Free(lptr);                         // add to the free list
        lptr = SHM_GET(systab->lockhead_ref);                // point at next
        plptr = NULL;                           // prev ptr still NULL
      }                                         // end if removing top node
      if ((plptr != NULL) && (lptr != NULL))	// if both ptrs defined
      { SHM_SET(plptr->fwd_link_ref, SHM_GET(lptr->fwd_link_ref));       // bypass it
        lptr->job = -1;                         // flag it as free
        LCK_Free(lptr);                         // add to the free list
        lptr = SHM_GET(plptr->fwd_link_ref);                 // point at next
      }                                         // end if both pointers defined
    }                                           // end if job numbers match
    else                                        // byte counts don't match
    { plptr = lptr;                             // make current, previous
      lptr = SHM_GET(lptr->fwd_link_ref);                    // check next locktab
    }                                           // end else job numbers !=
  }                                             // end while more lock tabs
  x = SemOp(SEM_LOCK, systab->maxjob);          // unlock SEM_LOCK
  return;                                       // return
}                                               // end function LCK_Remove()

//****************************************************************

short LCK_Old(int count, cstring *list, int to, int job)// old style lock
{ short s;

  if (!job)
  { s = DGP_Barrier();                          // updates before release
    if (s < 0) return s;
  }
  LCK_Remove(job);                             	// remove all locks for job

  if (partab.jobtab->trap & (SIG_CC | SIG_QUIT | SIG_TERM | SIG_STOP)) // quit
    return -(ERRMLAST+ERRZ51);

  if (count < 1) return 0;                      // just return if none
  return LCK_Add(count, list, to, job);         // add all locks in list
}                                               // end function LCK_Old()

//------------------------------------------------------------------------------
// A LOCK spanning several systems is taken system by system, in system ID
// order, the local system in its own place. All systems use the same order,
// so two such LOCKs cannot each hold what the other waits for.
//
static short LCK_AddP(int p_count, cstring *list, int p_to, int job);
static short LCK_SubP(int count, cstring *list, int job);

typedef struct __LCKSYSTEM__ {
    int sysid;                                          // system ID
    const char *url;                                    // server URL, or ""
    int hostlen;                                        //   without port
    int vol;                                            // a VOL of it, -1 local
} lcksystem;

static
int LCK_CmpSystem(const lcksystem *a, const lcksystem *b)
{ int i;

  if (a->sysid != b->sysid) return a->sysid - b->sysid;
  // IDs should be unique; if not, keep different hosts apart
  i = strncmp(a->url, b->url, a->hostlen < b->hostlen ? a->hostlen : b->hostlen);
  return i ? i : a->hostlen - b->hostlen;
}

// The system owning a VOL (-1: this one)
static
lcksystem LCK_System(int vol)
{ lcksystem s = { systab->dgpID, "", 0, -1 };
  const char *p;

  if (vol >= 0)
  { s.vol = vol;
    s.sysid = shm_vols[vol]->remote_sysid;
    s.url = shm_vols[vol]->file_name;
    p = strrchr(s.url, ':');                            // drop port, VOL name
    s.hostlen = p ? p - s.url : (int) strlen(s.url);
  }
  return s;
}

// Copy the entries of a LOCK list which belong to system sys
static
int LCK_CopySystem(int count, const cstring *list, const lcksystem *sys,
                   cstring *out)
{ int done, pos = 0, outpos = 0, size, vol, n = 0;
  const cstring *current;
  lcksystem s;

  for (done = 0; done < count; done++)
  { current = (const cstring *) &((const u_char *) list)[pos];
    vol = -1;
    if ((current->buf[1] != UCI_IS_LOCALVAR) &&
        shm_vols[current->buf[0] - 1]->local_name[0])   // remote VOL ?
      vol = current->buf[0] - 1;
    size = sizeof(short) + current->len + sizeof(char);
    if (size & 1) size++;
    s = LCK_System(vol);
    if (0 == LCK_CmpSystem(&s, sys))
    { bcopy(current, &out->buf[outpos], size);
      outpos += size;
      n++;
    }
    pos += size;
  }
  out->len = outpos;
  return n;
}

// LOCK + where some of the names are on remote systems
static
short LCK_AddOrdered(int count, cstring *list, u_char *remote_vols, int to,
                     int job)
{ lcksystem sys[MAX_VOL + 1];                           // in locking order
  lcksystem s;
  cstring part;                                         // LOCKs of one system
  cstring *locks = (cstring *) &part.buf[0];            //   its entries
  int nsys = 0;
  int i, j, k, n, left;
  short r;
  time_t deadline = MTIME(0) + to;

  for (i = -1; i < MAX_VOL; i++)                        // insertion sort
  { if ((i >= 0) && !remote_vols[i]) continue;
    s = LCK_System(i);
    if ((i < 0) && !LCK_CopySystem(count, list, &s, &part)) continue;
    for (j = 0; (j < nsys) && (LCK_CmpSystem(&sys[j], &s) < 0); j++);
    if ((j < nsys) && (0 == LCK_CmpSystem(&sys[j], &s))) continue;
    for (k = nsys++; k > j; k--) sys[k] = sys[k-1];
    sys[j] = s;
  }

  for (i = 0; i < nsys; i++)
  { n = LCK_CopySystem(count, list, &sys[i], &part);
    left = to;                                          // timeout remaining
    if (to > 0)
    { left = deadline - MTIME(0);
      if (left < 0) left = 0;
    }
    r = LCK_AddP(n, locks, left, job);                  // local LOCKs
    if (r < 0) goto Undo;
    if ((left > -1) && !partab.jobtab->test) goto Undo;
    if (sys[i].vol < 0) continue;
    // NB. DGP_LockAdd returns the remote $TEST, or an error
    r = DGP_LockAdd(sys[i].vol, n, &part, job);
    if (r <= 0)
    { LCK_SubP(n, locks, job);
      goto Undo;
    }
  }
  return 0;

Undo:                                                   // release the others
  for (j = 0; j < i; j++)
  { n = LCK_CopySystem(count, list, &sys[j], &part);
    LCK_SubP(n, locks, job);
    if (sys[j].vol >= 0)
      (void) DGP_LockSub(sys[j].vol, n, &part, job);
  }
  partab.jobtab->test = 0;
  return (r < 0) ? r : 0;
}

//****************************************************************

typedef struct _lck_add {
  int _pass;
  int _count;
  int _to;
  int _done;
  int _tryagain;
  time_t _currtime;
  time_t _strttime;
  short _x;
  locktab *_lptr;
  cstring *_current;
} lck_add_ctx;

#define pass      pctx->_pass
#define count     pctx->_count
#define to        pctx->_to
#define done      pctx->_done
#define tryagain  pctx->_tryagain
#define currtime  pctx->_currtime
#define strttime  pctx->_strttime
#define x         pctx->_x
#define lptr      pctx->_lptr
#define current	  pctx->_current

static
int failed(lck_add_ctx *pctx)                 	// common code
{ u_char lvol, luci;				// lock VOL,UCI
  done = count + 1;                           	// begin again from scratch

  if (to == 0)                                	// if no timeout
      tryagain = 0;                           	// flag as if timeout expired

  if (to > 0)                                   // if timeout value specified
  { currtime = MTIME(0);                      	// get current time
    if (strttime + to < currtime) tryagain = 0; // flag if time expired
  }                                           	// end if timeout specified

  if (tryagain == 1)
  { if (0 == (pass & 3))
    { lvol = current->buf[0];			// get lock VOL,UCI
      luci = current->buf[1];
      if (luci != UCI_IS_LOCALVAR)		// check if local var
      { shm_vols[lvol-1]->stats.lckwait++; 	// update stats
      }
    }
    x = SemOp(SEM_LOCK, systab->maxjob);      	// unlock SEM_LOCK
    if (pass & 3)
      SchedYield();
    else
    { MSleep(LCK_SLEEP);
    }
    pass++;
  }
        
  if (tryagain == 0)
      partab.jobtab->test = 0;                	// flag failure to lock

  if (partab.jobtab->attention)
  { if (partab.jobtab->trap & (SIG_CC | SIG_QUIT | SIG_TERM | SIG_STOP))
    { if (tryagain == 0)
        x = SemOp(SEM_LOCK, systab->maxjob);	// unlock SEM_LOCK
      return -(ERRMLAST+ERRZ51);
    }
  }
  lptr = NULL;
  return 0;
}

static unsigned char printable(unsigned char ch)
{
  return (31 < ch) && (ch < 128) ? ch : '.';
}

void dumpCStr(char *msg, cstring *cstr)
{ int i;
  fprintf(stderr,"=== %s ===\r\n", msg);
  fprintf(stderr,"len = %d\r\n", cstr->len);
  fprintf(stderr,"buf =");
  for (i = 0; i < cstr->len; i++)
  {  u_char ch = cstr->buf[i];
     u_char p  = printable(ch);
     if (p == '.')
       fprintf(stderr, " %02X", ch);
     else
       fprintf(stderr, "  %c", p);
  }
  fprintf(stderr,"\r\n");
}

static
short LCK_AddP(int p_count, cstring *list, int p_to, int job) // lock plus
{
  // cstring *current = list;                   // temp cstring
  cstring *tempc;                               // temp cstring
  int pos = 0;                                  // position indicator
  int size = 0;                                 // size of entry count
  //int done = 0;                               // done counter
  int removedone = 0;                           // flag
  int posr = 0;                                 // position in *list
  int toremove = 0;                             // number of vars to remove
  //int tryagain = 1;                           // retry flag
  //locktab *lptr;                              // locktab we are working on
  locktab *plptr;                               // previous locktab
  locktab *nlptr;                               // new locktab
  //time_t strttime;                            // timeout var
  //time_t currtime;                            // timeout var
  int i;                                        // handy int
  int reqd;                                     // space reqd for lock
  //short x;                                    // for SEM's
  lck_add_ctx ctx,*pctx;

  // dumpCStr("LCK_AddP: list", list);

  if (!job) job = MV1_PID + 1;			// current job

  ctx._pass = 0;
  ctx._count = p_count;
  ctx._to = p_to;
  pctx = &ctx;
  current = list;
  done = 0;
  tryagain = 1;

 // strttime = time((time_t *) NULL);              // save op start time
 strttime = MTIME(0);                           // save op start time
 while (tryagain)                               // while we should give it a go
 {tryagain = 0;                                 // reset retry flag
  if (to > -1)
    partab.jobtab->test = 1;                    // flag successful locking
  done = 0;                                     // init
  size = 0;                                     // these
  pos = 0;                                      // now
  x = SemOp(SEM_LOCK, -systab->maxjob);         // write lock SEM_LOCK
  if (x < 0) return x;                          // return the error
       
  while ((done < count) && (tryagain == 0))     // while more to do
  { current = (cstring *) &((u_char *)list)[pos]; // extract this entry
    // dumpCStr("LCK_AddP: arg", current);
    reqd = sizeof(short)*2 + sizeof(int)*2 + sizeof(locktab *) + current->len;
                
    if (reqd & 7) reqd = (reqd & ~7) + 8;       // round up to 8 byte boundary
    lptr = SHM_GET(systab->lockhead_ref);                    // start at first locktab
    plptr = NULL;                               // init previous pointer
    if (lptr == NULL)                           // add first lock
    { SHM_SET(SHM_GET(systab->lockfree_ref)->fwd_link_ref, NULL);        // make sure JIC
      nlptr = LCK_Insert(reqd);                 // try and get some space
      if (nlptr == NULL)
      { tryagain = 1;                           // set retry flag
        toremove = done;                        // save this value
        removedone = 0;                         // init this counter
        posr = 0;                               // init position indicator
        size = 0;                               // reset size for safety
        while (removedone < toremove)           // while more removals to do
        { LCK_Kill((cstring *) &((u_char *)list)[posr]); // rem entry at posr
          tempc = (cstring *) &((u_char *)list)[posr]; // extract this entry
          size = sizeof(short) + tempc->len + sizeof(char); // find size
          if (size & 1) size++;                 // ensure even
          posr += size;                         // posr to start of next entry
          removedone++;                         // increment removal counter
        }                                       // end while when no more to do

        if (failed(pctx)) return -(ERRMLAST+ERRZ51);
      }
      else
      {
        nlptr->job = job; 			// init job number
        nlptr->lock_count = 1;                  // init lock count
        nlptr->byte_count = current->len;       // init data length
        bcopy(current->buf, &nlptr->vol, current->len); // copy in data
        SHM_SET(nlptr->fwd_link_ref, SHM_GET(systab->lockhead_ref));     // link it in sorted order
        SHM_SET(systab->lockhead_ref, nlptr);               // link it in sorted order
      }
    }                                           // end if first lock
    while (lptr != NULL)                        // while more locktabs to see
    { i = current->len;                         // get the length of this one
      if (lptr->byte_count < i) i = lptr->byte_count; // find shortest length
      while ((lptr != NULL) &&                  // while more to look
             (memcmp(current->buf, &lptr->vol, i) > 0)) // until found or past
      { plptr = lptr;                           // save current to previous
        lptr = SHM_GET(lptr->fwd_link_ref);                  // get next locktab
        if (lptr == NULL) break;                // run out of locktabs
        i = current->len;                       // get length of this one
        if (lptr->byte_count < i) i = lptr->byte_count; // find shortest length
      }                                         // end while more/found/past
      if ((lptr != NULL) && (memcmp(current->buf, &lptr->vol, i) == 0))
      {                                         // exists as sub/exact/superset
        if (lptr->job == job) 			// we MUST own
        { while ((lptr != NULL) &&              // more to look at
                 (memcmp(current->buf, &lptr->vol, i) == 0) && // still matches
                 (lptr->byte_count < current->len) // length is less
                )
          { plptr = lptr;
            lptr = SHM_GET(lptr->fwd_link_ref);              // have a look at next one
            if (lptr == NULL) break;            // run out of locktabs
            i = current->len;                   // get length
            if (lptr->byte_count < i) i = lptr->byte_count; // get shortest
          }                                     // end while conditions true
          if (lptr != NULL)                     // if lptr defined
          { if (memcmp(current->buf, &lptr->vol, i) == 0) // if data matches
            { if (lptr->byte_count == current->len) // if exact length match
              { lptr->lock_count++;             // increment the lock count
                lptr = NULL;                    // NULLIFY the ptr, finished
              }                                 // end if exact match
              else                              // gone past it
              { nlptr = LCK_Insert(reqd);       // get some space
                if (nlptr == NULL)
                { tryagain = 1;                 // set retry flag
                  toremove = done;              // save this value
                  removedone = 0;               // init this counter
                  posr = 0;                     // init position indicator
                  size = 0;                     // reset size for safety
                  while (removedone < toremove)	// while more removals to do
                  { LCK_Kill((cstring *) &((u_char *)list)[posr]); // rem entry
                    tempc = (cstring *) &((u_char *)list)[posr]; // extract
                    size = sizeof(short) + tempc->len + sizeof(char); // size
                    if (size & 1) size++;       // ensure even
                    posr += size;               // posr to start of next entry
                    removedone++;               // increment removal counter
                  }                             // end while when no more to do
                  if (failed(pctx)) return -(ERRMLAST+ERRZ51);
                }
                else
                {
                  nlptr->job = job; 		// job#
                  nlptr->lock_count = 1;	// init lock count
                  nlptr->byte_count = current->len; // length of data
                  bcopy(current->buf, &nlptr->vol, current->len); // copy data
                  if (plptr != NULL)            // not inserting at list head
                    SHM_SET(plptr->fwd_link_ref, nlptr);	// link it in this way
                  else				// inserting at list head
                    SHM_SET(systab->lockhead_ref, nlptr);	// so link it in this way
                  SHM_SET(nlptr->fwd_link_ref, lptr);		// link it in
                  lptr = NULL;                  // NULLIFY ptr, finished entry
                }
              }                                 // end else gone past it
            }                                   // end if match to shorter len
            else                                // memcmp no longer == 0
            { nlptr = LCK_Insert(reqd);         // get some space
              if (nlptr == NULL)
              { tryagain = 1;                   // set retry flag
                toremove = done;                // save this value
                removedone = 0;                 // init this counter
                posr = 0;                       // init position indicator
                size = 0;                       // reset size for safety
                while (removedone < toremove)	// while more removals to do
                { LCK_Kill((cstring *) &((u_char *)list)[posr]); // rem entry at posr
                  tempc = (cstring *) &((u_char *)list)[posr]; // extract this entry
                  size = sizeof(short) + tempc->len + sizeof(char); // find size
                  if (size & 1) size++;         // ensure even
                  posr += size;                 // posr to start of next entry
                  removedone++;                 // increment removal counter
                }                               // end while when no more to do
                if (failed(pctx)) return -(ERRMLAST+ERRZ51);
              }
              else
              {
                nlptr->job = job; 		// init job
                nlptr->lock_count = 1;          // init lock count
                nlptr->byte_count = current->len; // length of data
                bcopy(current->buf, &nlptr->vol, current->len); // copy data
                SHM_SET(plptr->fwd_link_ref, nlptr);		// link it in
                SHM_SET(nlptr->fwd_link_ref, lptr);         // link it in
                lptr = NULL;                    // NULLIFY ptr, finished entry
              }
            }                                   // end else memcmp no longer 0
          }                                     // end if lptr defined
          else
          {
            nlptr = LCK_Insert(reqd);           // get some space
            if (nlptr == NULL)
            { tryagain = 1;                     // set retry flag
              toremove = done;                  // save this value
              removedone = 0;                   // init this counter
              posr = 0;                         // init position indicator
              size = 0;                         // reset size for safety
              while (removedone < toremove)		// while more removals to do
              { LCK_Kill((cstring *) &((u_char *)list)[posr]); // rem entry at posr
                tempc = (cstring *) &((u_char *)list)[posr]; // extract this entry
                size = sizeof(short) + tempc->len + sizeof(char); // find size
                if (size & 1) size++;           // ensure even
                posr += size;                   // posr to start of next entry
                removedone++;                   // increment removal counter
              }                                 // end while when no more to do
              if (failed(pctx)) return -(ERRMLAST+ERRZ51);
            }
            else
            {
              nlptr->job = job; 		// job no.
              nlptr->lock_count = 1;            // init lock count
              nlptr->byte_count = current->len; // length of data
              bcopy(current->buf, &nlptr->vol, current->len); // copy data
              SHM_SET(plptr->fwd_link_ref, nlptr);          // link it in
              SHM_SET(nlptr->fwd_link_ref, lptr);           // link it in
              lptr = NULL;                      // NULLIFY ptr, finished entry
            }
          }                                     // end else, lptr not defined
        }                                       // end if we own it
        else                                    // we dont own it
        {                                       // remove all locks thus far
          tryagain = 1;                         // set retry flag
          toremove = done;                      // save this value
          removedone = 0;                       // init this counter
          posr = 0;                             // init position indicator
          size = 0;                             // reset size for safety
          while (removedone < toremove)         // while more removals to do
          { LCK_Kill((cstring *) &((u_char *)list)[posr]); // rem entry at posr
            tempc = (cstring *) &((u_char *)list)[posr]; // extract this entry
            size = sizeof(short) + tempc->len + sizeof(char); // find size
            if (size & 1) size++;               // ensure even
            posr += size;                       // posr to start of next entry
            removedone++;                       // increment removal counter
          }                                     // end while when no more to do
          if (failed(pctx)) return -(ERRMLAST+ERRZ51);
        }                                       // end else we dont own it
      }                                         // end if exists in super/sub
      else                                      // doesn't exist
      { if ((lptr != NULL) && (memcmp(current->buf, &lptr->vol, i) < 0))
        { nlptr = LCK_Insert(reqd);             // try get some space
          if (nlptr == NULL)
          { tryagain = 1;                       // set retry flag
            toremove = done;                    // save this value
            removedone = 0;                     // init this counter
            posr = 0;                           // init position indicator
            size = 0;                           // reset size for safety
            while (removedone < toremove)		// while more removals to do
            { LCK_Kill((cstring *) &((u_char *)list)[posr]); // rem entry at posr
              tempc = (cstring *) &((u_char *)list)[posr]; // extract this entry
              size = sizeof(short) + tempc->len + sizeof(char); // find size
              if (size & 1) size++;             // ensure even
              posr += size;                     // posr to start of next entry
              removedone++;                     // increment removal counter
            }                                   // end while when no more to do
            if (failed(pctx)) return -(ERRMLAST+ERRZ51);
          }
          else
          {
            nlptr->job = job; 			// init job no.
            nlptr->lock_count = 1;              // init lock count
            nlptr->byte_count = current->len;	// length of data
            bcopy(current->buf, &nlptr->vol, current->len); // copy the data
            SHM_SET(nlptr->fwd_link_ref, lptr);             // link it in
            lptr = NULL;                        // NULLIFY ptr, finished entry
            if (plptr == NULL)                  // insert as new top node
            { SHM_SET(systab->lockhead_ref, nlptr);         // link this way
            }                                   // end if insert as new top node
            else                                // insert mid list
            { SHM_SET(plptr->fwd_link_ref, nlptr);          // or link this way
            }                                   // end else insert mid list
          }
        }                                       // end if match result greater
        else                                    // add to end of list 
        { if (lptr == NULL)                     // run out of locktabs
          { nlptr = LCK_Insert(reqd);           // get some space
            if (nlptr == NULL)
            { tryagain = 1;                     // set retry flag
              toremove = done;                  // save this value
              removedone = 0;                   // init this counter
              posr = 0;                         // init position indicator
              size = 0;                         // reset size for safety
              while (removedone < toremove)		// while more removals to do
              { LCK_Kill((cstring *) &((u_char *)list)[posr]); // rem entry at posr
                tempc = (cstring *) &((u_char *)list)[posr]; // extract this entry
                size = sizeof(short) + tempc->len + sizeof(char); // find size
                if (size & 1) size++;           // ensure even
                posr += size;                   // posr to start of next entry
                removedone++;                   // increment removal counter
              }                                 // end while when no more to do
              if (failed(pctx)) return -(ERRMLAST+ERRZ51);
            }
            else
            {
              nlptr->job = job; 		// init job
              nlptr->lock_count = 1;            // init lock count
              nlptr->byte_count = current->len;	// length of data
              bcopy(current->buf, &nlptr->vol, current->len); // copy data
              SHM_SET(nlptr->fwd_link_ref, lptr);           // link it in
              lptr = NULL;                      // NULLIFY ptr, finished entry
              if (plptr == NULL)                // insert as new top node
              { SHM_SET(systab->lockhead_ref, nlptr);		// link it in this way
              }                                 // end if new top node
              else                              // insert mid list
              { SHM_SET(plptr->fwd_link_ref, nlptr);		// or link it in this way
              }                                 // end else insert mid list
            }
          }                                     // end if run out of locktabs
        }                                       // end else add to end of list
      }                                         // end else not already in
    }                                           // end while lptr not null
    if (tryagain == 0)
    { size = sizeof(short) + current->len + sizeof(char); // calc len of entry
      if (size & 1) size += 1;                  // pad to even boundary
      pos = pos + size;                         // find next start pos
      done++;                                   // number done + 1
    }
  }                                             // end while more to do
 }                                              // end while try again
    
 x = SemOp(SEM_LOCK, systab->maxjob);           // unlock SEM_LOCK
      
 return 0;                                      // finished OK
}                                               // end function LCK_Add()

#undef pass
#undef count
#undef to
#undef done
#undef tryagain
#undef currtime
#undef strttime
#undef x
#undef lptr
#undef current
             
static short LCK_SubP(int count, cstring *list, int job);

short LCK_Add(int count, cstring *list, int to, int job) // lock plus
{ u_char remote_vols[MAX_VOL];                          // remote VOLs flags

  if (!job) job = MV1_PID + 1;                          // current job
  if ((job <= MAX_JOB) &&                               // local job ?
      LCK_HasRemote(count, list, remote_vols))          //   and remote LOCKs ?
    return LCK_AddOrdered(count, list, remote_vols, to, job);
  return LCK_AddP(count, list, to, job);
}

//****************************************************************

static
short LCK_SubP(int count, cstring *list, int job)// lock minus
{
  int r = -1;                                   // return value
  int i;                                        // a handy int
  int pos = 0;                                  // position in *list
  int size;                                     // size of entry in *list
  int done = 0;                                 // number of entries completed
  cstring *current;                             // temp cstring
  locktab *lptr;                                // locktab pointer
  locktab *plptr;                               // previous locktab pointer
  short x;                                      // for SEM's

  if (!job) job = MV1_PID + 1;			// current job

  x = SemOp(SEM_LOCK, -systab->maxjob);         // write lock SEM_LOCK
  if (x < 0) return x;                          // return the error

  while (done < count)                          // while more to do
  { 
    current = (cstring *) &((u_char *)list)[pos]; // extract this entry
    lptr = SHM_GET(systab->lockhead_ref);                    // start at first locktab
    plptr = NULL;                               // init previous pointer
    while (lptr != NULL)                        // while more locktabs to see
    { i = current->len;                         // get the length of this one
      if (lptr->byte_count < i) i = lptr->byte_count; // find shortest length
      while ((lptr != NULL) &&                  // while more locktabs do
             (memcmp(current->buf, &lptr->vol, i) > 0)) // until found or past
      { plptr = lptr;                           // save current to previous
        lptr = SHM_GET(lptr->fwd_link_ref);                  // get next locktab
        if (lptr == NULL) break;                // if we run out, stop
        i = current->len;                       // get length of this one
        if (lptr->byte_count < i) i = lptr->byte_count; // find shortest length
      }                                         // end while not found/past
      if ((lptr != NULL) && (memcmp(current->buf, &lptr->vol, i) == 0))
      {                                         // in sub/exact/superset form
        if (lptr->job == job) 			// we MUST own
        { while ((lptr != NULL) &&              // more to see
                 (memcmp(current->buf, &lptr->vol, i) == 0) && // 1st bit match
                 (lptr->byte_count < current->len) // length is smaller
                )                               // while those things
          { lptr = SHM_GET(lptr->fwd_link_ref);              // look at next one
            if (lptr == NULL) break;            // run out of locktabs, stop
            i = current->len;                   // save length
            if (lptr->byte_count < i) i = lptr->byte_count; // get shorter one
          }                                     // end while
          if (lptr != NULL)                     // if lptr still defined
          { if (memcmp(current->buf, &lptr->vol, i) == 0) // first bit matches
            { if (lptr->byte_count == current->len)	// exact match
              { lptr->lock_count--;             // decrement the lockcount
                if (lptr->lock_count <= 0)      // if becomes un-wanted
                { r = LCK_Kill(current);        // Kill it
                  lptr = SHM_GET(lptr->fwd_link_ref);        // NULLIFY ptr, finished entry
                }                               // end if kill-able
                else lptr = SHM_GET(lptr->fwd_link_ref);     // NULLIFY ptr, finished entry
              }                                 // end if exact match
              else lptr = SHM_GET(lptr->fwd_link_ref);       // NULLIFY ptr, finished entry
            }                                   // end if entries match length
            else lptr = SHM_GET(lptr->fwd_link_ref);         // NULLIFY ptr, finished entry
          }                                     // end if still point at lock
        }                                       // end if we own it
        else lptr = SHM_GET(lptr->fwd_link_ref);             // NULLIFY ptr, finished entry
      }                                         // end if we match to length
      else
      { if (lptr != NULL) lptr = SHM_GET(lptr->fwd_link_ref); // NULLIFY ptr, finished entry
      }
    }                                           // end while more locktabs
    size = sizeof(short) + current->len + sizeof(char); // calc length of entry
    if (size & 1) size += 1;                    // pad to even boundary
    pos = pos + size;                           // find next start pos
    done++;                                     // number done + 1
  }                                             // successful
  x = SemOp(SEM_LOCK, systab->maxjob);          // unlock SEM_LOCK
  return 0;                                     // finished OK
}                                               // end function LCK_Sub()


short LCK_Sub(int count, cstring *list, int job)// lock minus
{ short s;
  short r;
  cstring remote_list;				// remote locks
  int remote_count;				// no. of remote locks
  u_char remote_vols[MAX_VOL];
  int i;					// handy ints

  if (!job)
  { s = DGP_Barrier();                          // updates before release
    if (s < 0) return s;
  }
  if (!job) job = MV1_PID + 1;			// current job

  s = LCK_SubP(count, list, job);		// remove LOCKs
  if ((job <= MAX_JOB) &&
      LCK_HasRemote(count, list, remote_vols))	// has remote VOLs ?
  { for (i = 0; i < MAX_VOL; i++)		// for each remote VOL
    { if (0 == remote_vols[i]) continue;	// no remote LOCKs, skip
      remote_count = LCK_CopyRemote(count, list,// copy remote LOCKs
                                    i + 1,
				    &remote_list);
      r = DGP_LockSub(i, remote_count, &remote_list, job);// remove remote LOCKs
      if ((r < 0) && (s >= 0)) s = r;                   // report the first error
    }
  }
  return s;
}

//****************************************************************
void Dump_lt()
{
  locktab *lptr;                                // locktab pointer
  short x;  
  u_char keystr[300];
  u_char workstr[300];

  x = SemOp(SEM_LOCK, -systab->maxjob);         // write lock SEM_LOCK
  if (x < 0) return;                            // return the error


  lptr = (locktab *) SHM_GET(systab->lockstart_ref);
  
  printf("Dump of Lockspace starting at %#lx\r\n", (u_long)lptr);
  printf("Lock Head starts at %#lx\r\n", (u_long)SHM_GET(systab->lockhead_ref));
  printf("Lock Free starts at %#lx\r\n", (u_long)SHM_GET(systab->lockfree_ref));
  printf("Lptr           Fwd_link       Size    Job  Lcnt Bcnt Vol  Uci   Var  Key\r\n");

  while (lptr != NULL)
  { keystr[0] = '\0';
    if ( lptr->byte_count > LOCKTAB_VAR_SIZE)
    { workstr[0] = lptr->byte_count-LOCKTAB_VAR_SIZE;
      bcopy( lptr->key, &workstr[1], workstr[0] );
      x = UTIL_String_Key( workstr, keystr, 255 );
      if (x < 0)
      { sprintf( (char *) keystr, " ERROR: %d", x );
      }
    }
    printf("%#14lx %#14lx %5d   %4d %4d %4d %4d %4d  %s%s\r\n",
           (u_long)lptr, (u_long)SHM_GET(lptr->fwd_link_ref),
           lptr->size, lptr->job, lptr->lock_count, lptr->byte_count,
           lptr->vol, lptr->uci, lptr->name.var_cu, keystr);
    lptr = (locktab *) (((u_char *) lptr) + lptr->size);
    if ((u_char *) lptr >= ((u_char *) SHM_GET(systab->lockstart_ref)) + systab->locksize)
    { break;
    }
  }
  x = SemOp(SEM_LOCK, systab->maxjob);		// unlock SEM_LOCK
  return;					// finished OK
}
