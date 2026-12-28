// File: mumps/util/util_trantab.c
//
// module database - TRANTAB Utilities

/*      Copyright (c) 2023
 *      Andras Pahi.  All rights reserved.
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

#include <stdint.h>
#include <string.h>

#include <stdio.h>                              // always include 
#include <stdlib.h>                             // these two
#include <sys/types.h>                          // for u_char def
#include "mumps.h"                              // standard includes
#include "proto.h"                              // standard prototypes

extern systab_struct *systab;                   // for TranVAR

//------------------------------------------------------------------------------
// Function: gethash
// Descript: Calculate FNV1a hash of var, JUST the name (no UCI/VOL)
// Input(s): Pointer to mvar
// Return:   unsigned 32bit hash value
//

static
uint32_t gethash(var_u *var)
{ return FNV1aHash(sizeof(var_u), (u_char *) var);
}


//------------------------------------------------------------------------------
// Function: UTIL_TTFindIdx
// Descript: Find the given var in the TRANTAB
// Input(s): Pointer to TRANTAB
//           Pointer to src mvar
//           Flag to enable empty UCI matching
// Return:  <0 - var found in TRANTAB, updated dst var
//          >0 - routine spec
//           0 - var not found
//

short UTIL_TTFindIdx(trantab *tt, mvar *src)
{ int i, j, x;                                          // handy ints
  int plain = -1;                                       // unqualified match
  uint32_t h;                                           // hash value
  size_t matchlen;                                      // matching name length

  x = (h = gethash(&src->name)) & TRANTAB_HASH_MASK;    // calc. hash index
  for (i = 0; tt->hash[x].tti && i < MAX_TRANTAB_HASH; i++)
  { if (h == tt->hash[x].from_h)                        // same hash
    { // from_global          ^GLO matches ANY  ^[UCI,VOL]GLO
      // from_global ^[UCI,VOL]GLO matches ONLY ^[UCI,VOL]GLO
      matchlen = sizeof(var_u) + (tt->hash[x].from_uci ? 2 : 0);
      if (0 == bcmp(src, &tt->hash[x].from_global, matchlen)) // if a match
      { j = tt->hash[x].tti - 1;                        // check trantab[] index
        if (tt->hash[x].from_uci)                       // [UCI,VOL] entry
        { plain = j;                                    //   wins over ^GLO
          break;
        }
        plain = j;                                      // keep looking
      }
    }
    x = (x + 1) & TRANTAB_HASH_MASK;                    // next hash entry
  }
  if (plain < 0)
    return 0;                                           // not found
  if (0 == tt->tab[plain].to_vol)
    return (plain + 1);                                 // flag routine proc
  return -(plain + 1);                                  // flag as found
}


//------------------------------------------------------------------------------
// Function: findexact
// Descript: Find the entry whose source name, VOL and UCI are all equal
// Input(s): Pointer to TRANTAB
//           Pointer to src mvar
// Return:   tab[] index, -1 if not found
//

static
int findexact(trantab *tt, mvar *src)
{ int i, x;                                             // handy ints
  uint32_t h;                                           // hash value

  x = (h = gethash(&src->name)) & TRANTAB_HASH_MASK;    // calc. hash index
  for (i = 0; tt->hash[x].tti && i < MAX_TRANTAB_HASH; i++)
  { if ((h == tt->hash[x].from_h) &&                    // same hash
        (0 == bcmp(src, &tt->hash[x].from_global, sizeof(var_u) + 2)))
      return tt->hash[x].tti - 1;
    x = (x + 1) & TRANTAB_HASH_MASK;                    // next hash entry
  }
  return -1;
}


//------------------------------------------------------------------------------
// Function: UTIL_TTFind
// Descript: System TRANTAB lookup, update dst var. src carries the VOL and
//           UCI of the reference: ^[UCI,VOL]VAR is looked up first and then,
//           only when ^$SYSTEM("TRANVAR") is set, plain ^VAR.
//           Replica TRANTABs use UTIL_TTFindIdx() instead.
// Input(s): Pointer to TRANTAB
//           Pointer to src mvar
//           Pointer to dst mvar
// Return:  <0 - var found in TRANTAB, updated dst var
//          >0 - routine spec
//           0 - var not found
//

short UTIL_TTFind(trantab *tt, mvar *src, mvar *dst)
{ int i;                                                // handy int
  mvar plain;                                           // ^VAR without UCI,VOL

  i = findexact(tt, src);
  if ((i < 0) && systab->TranVAR)                       // translate as ^VAR?
  { plain.name = src->name;
    plain.volset = 0;
    plain.uci = 0;
    i = findexact(tt, &plain);
  }
  if (i < 0)
    return 0;                                           // not found
  if (0 == tt->tab[i].to_vol)
    return (i + 1);                                     // routine spec
  bcopy(&tt->tab[i].to_global, dst, sizeof(var_u) + 2);
  return -(i + 1);
}


//------------------------------------------------------------------------------
// Function: addhash
// Descript: Add the ith entry in TRANTAB, to the hash
// Input(s): Pointer to TRANTAB
//           Index to add/update
// Return:
//

static
void addhash(trantab *tt, int i)                        // add entry to hash
{ int j, x;                                             // handy ints
  uint32_t h;                                           // hash value
  var_u *var;                                           // pointer to var_u

  if (0 == tt->tab[i].to_uci)                           // empty?
    return;                                             //   done

  var = &tt->tab[i].from_global;
  h = gethash(var);                                     // calc. hash value
  x = h & TRANTAB_HASH_MASK;                            // initial index
  for (j = 0; tt->hash[x].tti && j < MAX_TRANTAB_HASH; j++)
  { if (h == tt->hash[x].from_h)                        // same hash
    { if (0 == bcmp(var, &tt->hash[x].from_global,      // same name,
                                sizeof(var_u) + 2))     //   VOL and UCI
      { tt->hash[x].tti = i + 1;                        // update entry
        return;                                         // done
      }
    }
    x = (x + 1) & TRANTAB_HASH_MASK;                    // next hash entry
  }
  if (0 == tt->hash[x].tti)                             // empty slot?
  { tt->hash[x].tti = i + 1;                            // add entry
    tt->hash[x].from_h = h;                             // update hash
    bcopy(var, &tt->hash[x].from_global,                // and from_global
                                sizeof(var_u) + 2);
  }
}


//------------------------------------------------------------------------------
// Function: UTIL_TTAdd
// Descript: Add the given entry to TRANTAB, rehash TRANTAB
// Input(s): Pointer to TRANTAB
//           Index to add/update
//           Pointer to TRANTAB entry
// Return:
//

void UTIL_TTAdd(trantab *tt, int i, ttentry *elt)
{ while( SemOp( SEM_SYS, -systab->maxjob))
    ;
  bcopy(elt, &tt->tab[i], sizeof(ttentry));             // add entry to TRANTAB
  tt->tab[i].from_h = gethash(&elt->from_global);       // calc. hash value
  if (i + 1 > tt->ntab)                                 // after ntab?
    tt->ntab = i + 1;                                   //   update it
  addhash(tt, i);
  SemOp( SEM_SYS, systab->maxjob);
}


//------------------------------------------------------------------------------
// Function: rehash
// Descript: Rehash TRANTAB entries
// Input(s): Pointer to TRANTAB
// Return:
//

static
void  rehash(trantab *tt)                               // rehash entries
{ int i;                                                // handy int

  bzero(&tt->hash[0], sizeof(tt->hash));                // clear hash
  for (i = 0; i < tt->ntab; i++)
    addhash(tt, i);                                     // add entry to hash
}


//------------------------------------------------------------------------------
// Function: UTIL_TTDelete
// Descript: Delete the ith entry in TRANTAB, update hash
// Input(s): Pointer to TRANTAB
//           Index to delete
// Return:
//

void UTIL_TTDelete(trantab *tt, int i)
{ if (0 != tt->tab[i].to_uci)                           // not empty?
  { while (SemOp( SEM_SYS, -systab->maxjob))
      ;
    bzero(&tt->tab[i], sizeof(ttentry));                //   clear entry
    tt->ntab = 0;                                       // clear it
    for (i = MAX_TRANTAB; i; i--)
    { if (0 != tt->tab[i - 1].to_uci)                   // not empty?
      { tt->ntab = i;                                   //   update ntab
        break;                                          //   highest used
      }
    }
    rehash(tt);                                         // rehash TRANTAB
    SemOp( SEM_SYS, systab->maxjob);
  }
}

