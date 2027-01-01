// File: mumps/init/init_start.c
//
// module MUMPS - startup code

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


#include <stdio.h>                      // always include
#include <stdlib.h>                     // these two
#include <sys/types.h>                  // for u_char def
#include <string.h>                     // string controls always handy
#include <strings.h>
#include <ctype.h>                      // this is handy too
#include <sys/param.h>                  // for realpath() function
#include <errno.h>                      // error stuf
#include <fcntl.h>                      // file stuff
#include <time.h>                       // for time(0)
#include <unistd.h>                     // database access
#include <sys/ipc.h>                    // shared memory
#include <sys/shm.h>                    // shared memory
#include <sys/sem.h>                    // semaphores
#include <sys/stat.h>                   // stat
#include <sys/time.h>			// for gettimeofday()
#include "mumps.h"                      // standard includes
#include "proto.h"
#include "tp.h"
#include "rbuf.h"                      // standard includes
#include "database.h"                   // database includes
#include "dgp.h"
#include "dgp_sender.h"			// DGP stuff

#if defined(linux) || defined(__CYGWIN__)
union semun {
        int val;                        /* value for SETVAL */
        struct semid_ds *buf;           /* buffer for IPC_STAT, IPC_SET */
        unsigned short int *array;      /* array for GETALL, SETALL */
        struct seminfo *__buf;          /* buffer for IPC_INFO */
};
#endif                                  //linux

#if defined(__CYGWIN__)
#define IPC_R    000400  /* read permission */
#define IPC_W    000200  /* write/alter permission */
#define	SHM_R	(IPC_R)
#define	SHM_W	(IPC_W)
#endif


extern int rwlock_init();
void Routine_Init();                            // proto for routine setup

//****************************************************************************
// Init an environment
//
int INIT_Start( char *file,                     // database
                int jobs,                       // number of jobs
                int gmb,                        // mb of global buf
                int rmb,                        // mb of routine buf
                int addmb,                      // mb of additional buf
                int jkb,                        // kb of jrn buf
		int netdaemons,			// no of network daemons
		int sysid,			// system ID
		char *srvurl,			// server URL
		int srvport,			// server port
                int srvsndto,                   // server send timeout
                int rcmb)                       // remote cache MB, -1 default
{ int dbfd;                                     // database file descriptor
  int hbuf[SIZEOF_LABEL_BLOCK/sizeof(int)];     // header buffer
  int i;                                        // usefull int
  int n_gbd;                                    // number of gbd
  size_t addoff;                                // offset for add buff
  size_t rbsize = 0, rboff = 0;                 // remote block cache
  int indx;                                     // loop control
  key_t shar_mem_key;                           // memory "key"
  int shar_mem_id;                              // memory id
  int sem_id;					// semaphore id
  u_short sem_val[SEM_MAX];			// to init them
  union semun semvals;				// for a ptr to sem_val
  size_t share_size;                            // size of share (bytes)
  size_t locksize;				// size of locktab
  size_t sjlt_size;                             // size of systab+jobtab+locktab
  size_t volset_size;                           // size of volset struct (bytes)
  size_t pagesize;                              // system pagesize (bytes)
  struct shmid_ds sbuf;				// for shmctl
  char fullpathvol[MAXPATHLEN];			// full pathname of vol file
  gbd *gptr;					// a gbd pointer
  u_char *ptr;					// and a byte one
  label_block *labelblock;			// label block pointer
  int syncjrn;                                  // sync jrn buf
  int minjkb;                                   // min JRN buf size
  int netjobs;					// #jobs inc. network daemons
  int numcpu;                                   // number of CPUs

  // The daemons forked below close the DGP sockets first. partab is zeroed,
  // and 0 is a socket; nanomsg aborts on macOS if it was never initialised.
  for (i = 0; i < MAX_VOL; i++)
  { partab.dgp_sock[i] = -1;
  }
#ifdef MV1_DGP
  for (i = 0; i < MAX_REPLICAS; i++)
  { partab.dgp_repl[i] = DGP_REPL_DISCONNECTED;
  }
#endif

  if (!sysid)					// system ID not specified ?
  { struct timeval tv;
    gettimeofday(&tv, NULL);
    sysid = 1 + (tv.tv_usec % 254);		//   select random value
  }

  if ((sysid < 1) || (sysid > 254))
  { fprintf(stderr, "Invalid system ID %d - must be 1 to 254\n", sysid);
    return(EINVAL);                             // exit with error
  }

  if (1 == jobs) netdaemons = 0;		// single user: do NOT start net

  if ((netdaemons < 0) || (netdaemons > MAX_NET_DAEMONS))
  { fprintf(stderr, "Invalid number of network daemons %d - must be 0 to %d\n", 
		netdaemons, MAX_NET_DAEMONS);
    return(EINVAL);                             // exit with error
  }

  if (netdaemons)				// check params for net daemons
  { if (0 == strlen(srvurl))
      strcpy(srvurl, "tcp://127.0.0.1");

    if (-1 == srvport)
      srvport = 1966;

    if ((srvport < 0) || (srvport > 65535))
    { fprintf(stderr, "Invalid server port %d - must be 0 to 65535\n", srvport);
      return(EINVAL);                           // exit with error
    }
    if (srvsndto < -1)
    { fprintf(stderr,"Invalid server send timeout %d - must be -1 to ...\n", srvsndto);
      return(EINVAL);
    }
  } else {					// no net daemons
    strcpy(srvurl, "");				//   clear params
    srvport = -1;
  }

  if (jobs + netdaemons > MAX_JOB)
    jobs = MAX_JOB - netdaemons;
  netjobs = jobs + netdaemons;			// #jobs incl. network daemons

  if ((jobs < 1)||(jobs > MAX_JOB))            // check number of jobs
  { fprintf(stderr, "Invalid number of jobs %d - must be 1 to %d\n", jobs, MAX_JOB);
    return(EINVAL);                             // exit with error
  }
  pagesize = getpagesize();                     // get sys pagesize (bytes)
  if (rmb == 0) rmb = jobs/8;                   // pick a default
  if (rmb < 1) rmb = 1;                         // but at least 1mb
  if (gmb == 0) gmb = netjobs/2;    		// default global buffers
  if (gmb < 1) gmb = 1;                         // but at least 1mb
  locksize = netjobs * LOCKTAB_SIZE;		// what we need for locktab
  locksize = (((locksize - 1) / pagesize) + 1) * pagesize; // round up

  dbfd = OpenFile(file, O_RDWR);                // open the database read/write
  if (dbfd < 1)                                 // if that failed
  { fprintf( stderr,
             "Open of database %s failed\n - %s\n", // complain
             file,                              // what we tried
             strerror(errno));                  // what was returned
    return(errno);                              // exit with error
  }                                             // end file create test
  i = read(dbfd, hbuf, SIZEOF_LABEL_BLOCK);     // read label block
  if (i < SIZEOF_LABEL_BLOCK)                   // in case of error
  { fprintf( stderr, "Read of label block failed\n - %s\n", // complain
            strerror(errno));                   // what was returned
    return(errno);                              // exit with error
  }

  labelblock = (label_block *) hbuf;		// point label block at it
  if (labelblock->db_ver != DB_VER)		// if we need to upgrade
  { fprintf(stderr,
	 "Database is version %04x, image requires version %04x - start failed!!\n",
	 labelblock->db_ver, DB_VER);
      return (-1);
  }						// end upgrade proceedure
  if (labelblock->magic != MUMPS_MAGIC)
  { fprintf( stderr, "Invalid MUMPS database (wrong magic) - start failed!!\n");
    return (-1);
  }

  shar_mem_key = ftok(file, MUMPS_SYSTEM);      // get a unique key
  if (shar_mem_key == -1)                       // die on error
  { fprintf( stderr, "Unable to access database file %s - %s\n", file,
            strerror(errno));                   // give an error
    return(errno);                              // and return with error
  }
  shar_mem_id = shmget(shar_mem_key, 0, 0);     // attach to existing share
  if (shar_mem_id != -1)			// check to see if it's there
  { fprintf(stderr, "Environment is already initialized.\n");
    return (EEXIST);				// exit with error
  }

  n_gbd  = (gmb * MBYTE) / hbuf[3];		// number of gbd
  while (n_gbd < MIN_GBD)			// if not enough
  { gmb++;					// increase it
    n_gbd = (gmb * MBYTE) / hbuf[3];		// number of gbd
  }

  syncjrn = 1;                                  // buffer flush w/ sync
  if (jkb < 0)                                  // if negative
  { syncjrn = 0;                                //   then disable sync
    jkb   = -jkb;
  }
  minjkb = ((MIN(hbuf[3], MAX_STR_LEN) + sizeof(jrnrec)) * MIN_JRNREC) / 1024;
  if (minjkb > jkb)
  { jkb = minjkb;
  }
  jkb *= 1024;
  jkb = (((jkb - 1) / pagesize) + 1) * pagesize;
  jkb /= 1024;

  numcpu = 1;                                   // default #cores
#if defined(__linux) || defined(__APPLE__)
  numcpu = sysconf(_SC_NPROCESSORS_ONLN);       // detect #cores
  if (numcpu < 0)
    numcpu = 1;
#endif

  if (sysid) printf("Starting system ID=%d (%dcores)\n", sysid, numcpu);
  printf( "Creating share for %d jobs (%dmb) with %dmb routine space,\n",
        jobs, sizeof(jobtab_t) * netjobs / 1024 / 1024, rmb);
  printf( "%dmb (%d) global buffers, %dkb label/map space\n", gmb,
  	   n_gbd, hbuf[2]/1024);
  printf( "and %lukb for locktab.\n", (u_long) (locksize/1024));
  if (jkb) printf("With %dkb of journal buffer (%s flush).\n",
                        jkb, syncjrn ? "sync" : "async");
  if (addmb > 0) printf("With %d MB of additional buffer.\n", addmb);
  if (netdaemons > 0)
  { printf("With %d network daemon(s) listening on %s",
			netdaemons, DGP_GetServerURL(srvurl, srvport));
    if (netdaemons > 1) printf("-%d", srvport + netdaemons - 1);
    printf("\n");
  }

  for (i = 0; i < SEM_MAX; i++)                 // setup for sem init
#ifdef MV1_SHSEM
    sem_val[i] = 0;
#else
    sem_val[i] = jobs;
#endif
  semvals.array = sem_val;

  sjlt_size = sizeof(systab_struct)		// size of Systab
            + (sizeof(jobtab_t) * netjobs)	// size of JOBTAB
            + locksize;				// size of LOCKTAB

  sjlt_size = (((sjlt_size - 1) / pagesize) + 1) * pagesize; // round up
  volset_size = MAX_VOL * sizeof(vol_def)	// size of VOL_DEF
	      + hbuf[2]				// size of head and map block
              + (hbuf[2] - SIZEOF_LABEL_BLOCK)	// size of change map
	      + (n_gbd * sizeof(struct GBD))	// the gbd
              + (gmb * MBYTE)		  	// mb of global buffers
              + hbuf[3]			       	// size of block (zero block)
              + jkb * KBYTE                     // size of JRN buf
	      + (sizeof(u_int) * (netjobs))	// size of last_blk_used[]
              + (sizeof(u_int) * (netjobs))     // size of last_idx_used[]
              + (sizeof(u_int) * (netjobs))     // size of last_blk_written[]
              + (rmb * MBYTE);                  // mb of routine buffers
  volset_size = (((volset_size - 1) / pagesize) + 1) * pagesize; // round up
  share_size = sjlt_size + volset_size;         // shared memory size
#ifdef MV1_DGP
  if (rcmb < 0) rcmb = RB_DEF_MB;                   // remote block cache
  if (rcmb > RB_MAX_MB)
  { fprintf(stderr, "Invalid remote cache size %d MB (0..%d)\n", rcmb, RB_MAX_MB);
    return EINVAL;
  }
  rbsize = (size_t) rcmb * 1024 * 1024;
#else
  if (rcmb > 0)
  { fprintf(stderr, "-c needs a binary with DGP\n");
    return EINVAL;
  }
#endif
  rbsize = (rbsize + pagesize - 1) / pagesize * pagesize;
  rboff = share_size;
  share_size = share_size + rbsize;
  addoff = share_size;                              // where add buff starts
  share_size = share_size + ( addmb * MBYTE );      // and the additional
  printf("Share total size %d MB.\n", (share_size + MBYTE - 1) / MBYTE);

  shar_mem_id = shmget(shar_mem_key,
                       share_size,
                       (SHM_R|SHM_W|(SHM_R>>3)
                        |(SHM_W>>3)|IPC_CREAT)); // create share memory
  if (shar_mem_id == -1)                        // die on error
  { fprintf( stderr, "Unable to create shared memory section - %s\n",
            strerror(errno));                   // give an error
#if defined (__APPLE__) || defined(__FreeBSD__) || defined(__NetBSD__)
	if (errno == EINVAL)
#if defined(__APPLE__)
		fprintf(stderr, "\tIncrease kern.sysv.shmmax\n");
#else
		fprintf(stderr, "\tIncrease kern.ipc.shmmaxpgs\n");
#endif
	else if (errno == ENOMEM)
		fprintf(stderr, "\tInsufficient shared memory remaining\n");
#endif
    return(errno);                              // and return with error
  }
  sem_id = semget(shar_mem_key, SEM_MAX,	// Use SMH_ not SEM_ as
                  (SHM_R|SHM_W|(SHM_R>>3)	// linux needs that
                  |(SHM_W>>3)|IPC_CREAT)); 	// create semaphores
  if (sem_id < 0)
  { fprintf( stderr, "Unable to create semaphore set - %s\n",
            strerror(errno));                   // give an error
    i = shmctl(shar_mem_id, (IPC_RMID), &sbuf); // remove the share
    return(errno);                              // and return with error
  }
  i = semctl(sem_id, 0, SETALL, semvals);	// clear the values
  if (i < 0)					// check for error
  { fprintf( stderr, "Unable to clear semaphores - %s\n",
            strerror(errno));                   // give an error
    i = shmctl(shar_mem_id, (IPC_RMID), &sbuf); // remove the share
    i = semctl(sem_id, 0, (IPC_RMID), NULL);	// and the semaphores
    return(errno);                              // and return with error
  }
  
  systab = UTIL_MapShare(shar_mem_id); // map it
  if (systab == (void *)-1) 	                // die on error
  { fprintf( stderr, "Unable to attach to systab correctly\n"); // give error
    fprintf( stderr, "error may be: %s\n", strerror(errno)); // give error
    i = shmctl(shar_mem_id, (IPC_RMID), &sbuf); // remove the share
    i = semctl(sem_id, 0, (IPC_RMID), NULL);	// and the semaphores
    return(1);                                  // and return with error
  }

  fprintf( stderr, "Systab attached at %lx\n", (u_long) systab);

  bzero(systab, share_size);			// zot the lot
  systab->shm_abi = UTIL_ShmABI();
  systab->vol_offset = sjlt_size;               // locate volume descriptors

  shm_jobs =                              // setup jobtab pointer
     (jobtab_t *)((void *)systab + sizeof(systab_struct));
  systab->maxjob = jobs;                        // save max jobs
  systab->start_user = getuid();		// remember who started this
  systab->precision = DEFAULT_PREC;		// decimal precision
  systab->ZMinSpace = DEFAULT_ZMINSPACE;        // Min. Space for Compress()
  systab->ZotData = 0;                          // Kill zeroes data blocks
  systab->TranVAR = 0;                          // also translate ^VAR
  systab->ZMaxRestTime = DEFAULT_MAXRESTTIME;	// Daemon rest time
  systab->ZRestTime = systab->ZMaxRestTime;
  systab->dgpID = sysid;			// system ID
  strcpy((char*) systab->dgpURL, srvurl);	// server URL
  systab->dgpPORT = srvport;			// server base port
  systab->dgpSNDTO = srvsndto;                  // server send timeout
  systab->tpMAXRESTARTS = TP_MAXRESTARTS;
  systab->dgpRCVTO = DGP_DEF_RECVTO;            // client recv timeout
  systab->dgpLINKID = -1;                       // no DGP link process
  systab->dgpBATCH = DGP_BATCH_MAX;             // requests in a message
  systab->dgpWINDOW = DGP_WINDOW_DEF;           // messages under way
  systab->dgpLOCKTO = 0;			// default LOCK timeout
  systab->dgpRESTART = time(0) + DGP_RESTARTTO + 1;// DGP RESTART phase timeout
  systab->dgpROUAGE = 60;                       // remote routine age
  systab->dgpREPCLNTO = DGP_DEF_REPCLNTO;	// default repl.client timeout
  systab->dgpREPSRVTO = -1;                     // default repl.server timeout
  for (i = 0; i < MAX_JOB; i++)			// clear DGP table
    systab->dgpSTART[i] = 0;
  systab->locbufTO = 0;				// disable local buffers
  if (rbsize)
  { systab->rbuf_off = rboff;
    RB_Create((char *) systab + rboff, rbsize);
  }
  systab->compidxloc = DEFAULT_IDXLOC;          // compile indexed locals

  SHM_SET(systab->lockstart_ref,				// locktab
    (void *)((void *)shm_jobs + (sizeof(jobtab_t)*netjobs)));
  systab->locksize = locksize;			// the size
  SHM_SET(systab->lockhead_ref, NULL);			// no locks currently
  SHM_SET(systab->lockfree_ref, (locktab *) SHM_GET(systab->lockstart_ref)); // free space
  SHM_SET(SHM_GET(systab->lockfree_ref)->fwd_link_ref, NULL);		// only one
  SHM_GET(systab->lockfree_ref)->size = locksize;		// the whole space
  SHM_GET(systab->lockfree_ref)->job = -1;			// means free
  systab->addoff = addoff;                      // Add buffer offset
  systab->addsize = addmb * MBYTE;              // and size in bytes
  systab->numcpu2 = 2 * numcpu;                 // number of CPUs x 2

  for (i = 0; i < MAX_VOL; i++)                 // foreach vol[]
    shm_vols[i] = (vol_def *) ((void *)systab + sjlt_size
                                        + i * sizeof(vol_def));
						                        // volume set memory

  SHM_SET(shm_vols[0]->vollab_ref,
    (label_block *) ((void *)shm_vols[0] + MAX_VOL * sizeof(vol_def)));
						// and point to label blk

  SHM_SET(shm_vols[0]->map_ref,
    //(void*)((void *)shm_vols[0]->vollab + sizeof(label_block));
    (void*)((void *)SHM_GET(shm_vols[0]->vollab_ref) + SIZEOF_LABEL_BLOCK));
						// and point to map
  SHM_SET(shm_vols[0]->first_free_ref, SHM_GET(shm_vols[0]->map_ref));	// init first free

  SHM_SET(shm_vols[0]->chgmap_ref,			// change map
    (u_char *)((void *)SHM_GET(shm_vols[0]->vollab_ref) + hbuf[2]));

  SHM_SET(shm_vols[0]->gbd_head_ref,			// gbds
    (gbd *) ((void *)SHM_GET(shm_vols[0]->vollab_ref) +
		hbuf[2] + 			// label blk + map
		hbuf[2] - SIZEOF_LABEL_BLOCK));	// change map
  shm_vols[0]->num_gbd = n_gbd;		// number of gbds

  SHM_SET(shm_vols[0]->global_buf_ref,
    (void *) &SHM_GET(shm_vols[0]->gbd_head_ref)[n_gbd]);  //glob buffs
  SHM_SET(shm_vols[0]->zero_block_ref,
    (void *) &(((u_char *)SHM_GET(shm_vols[0]->global_buf_ref))[gmb*MBYTE]));
						// pointer to zero blk

  SHM_SET(shm_vols[0]->jrnbuf_ref,                      // JRN buf
    (void *)((void *)SHM_GET(shm_vols[0]->zero_block_ref) + hbuf[3]));
  shm_vols[0]->jrnbufcap  = jkb * KBYTE;     // the size
  shm_vols[0]->jrnbufsize = 0;               // buffer empty
  shm_vols[0]->syncjrn    = syncjrn;         // sync flag

  SHM_SET(shm_vols[0]->last_blk_used_ref,               // setup last_blk_used[]
    (void *) ((void*)SHM_GET(shm_vols[0]->jrnbuf_ref) + jkb * KBYTE));
  SHM_SET(shm_vols[0]->last_idx_used_ref,               // setup last_idx_used[]
    (void *) ((void*)SHM_GET(shm_vols[0]->last_blk_used_ref) + sizeof(u_int)*netjobs));
  SHM_SET(shm_vols[0]->last_blk_written_ref,            // setup last_blk_written[]
    (void *) ((void*)SHM_GET(shm_vols[0]->last_idx_used_ref) + sizeof(u_int)*netjobs));

  SHM_SET(shm_vols[0]->rbd_head_ref,                    //rbds
    (void *) ((void*)SHM_GET(shm_vols[0]->last_blk_written_ref) + sizeof(u_int)*netjobs));
  SHM_SET(shm_vols[0]->rbd_end_ref, ((void *)systab
	+ share_size - systab->addsize)); 	// end of share

  shm_vols[0]->shm_id = shar_mem_id;		// set up share id
  systab->sem_id = sem_id;			// set up semaphore id
  shm_vols[0]->map_dirty_flag = 0;		// clear dirty map flag
  shm_vols[0]->hash_start = 0;               // start searching here
  shm_vols[0]->volset_size = volset_size;    // save vol_def size
  shm_vols[0]->gmb         = gmb;            // global bufffer cache in MB
  shm_vols[0]->jkb         = jkb;            // jrn buffer cache in KB
  shm_vols[0]->gbsync      = DEFAULT_GBSYNC; // global buffer sync in sec

  bzero(semtab, sizeof(semtab));

  if ( (realpath( file, fullpathvol) ) )	// get full path
    { if (strlen(fullpathvol) < VOL_FILENAME_MAX) // if can fit in our struct
        { strcpy( shm_vols[0]->file_name, 	// copy this full path into
		  fullpathvol );		// the vol_def structure
        }					// end if path will fit
      else						// otherwise
        { i = VOL_FILENAME_MAX - strlen(fullpathvol);	// copy as much as
          strcpy( shm_vols[0]->file_name,		// is possible, thats
		  &fullpathvol[i] );			// the best we can do
        }						// end length testing
    }							// end realpath worked
  else						// otherwise there was an error
    { i = shmdt(systab);			// detach the shared mem
      i = shmctl(shar_mem_id, (IPC_RMID), &sbuf); // remove the share
      i = semctl(sem_id, 0, (IPC_RMID), NULL);	// and the semaphores
      return(errno);				// exit with error
    }

  i = shmctl(shar_mem_id, (IPC_STAT), &sbuf);	// get status for later
  i = lseek(dbfd, 0, SEEK_SET);			// re-point at start of file
  i = read(dbfd, SHM_GET(shm_vols[0]->vollab_ref), hbuf[2]); // read label & map block
  if (i < hbuf[2])                              // in case of error
  { fprintf( stderr, "Read of label/map block failed\n - %s\n", //complain
            strerror(errno));                   // what was returned
    i = shmdt(systab);                     // detach the shared mem
    i = shmctl(shar_mem_id, (IPC_RMID), &sbuf);	// remove the share
    i = semctl(sem_id, 0, (IPC_RMID), NULL);	// and the semaphores
    return(errno);                              // exit with error
  }

  // Block versions come from the TX id of the label (TX_Set()). After a crash,
  // and also if one hit a label which was not rewritten since the mount, blocks
  // on disk may carry versions above it: never issue one of them twice.
  SHM_GET(shm_vols[0]->vollab_ref)->txid += TX_MOUNT_SKIP;
  shm_vols[0]->map_dirty_flag |= VOLLAB_DIRTY;	// map needs writing

  if (SHM_GET(shm_vols[0]->vollab_ref)->clean == 0)	// if not a clean dismount
  { fprintf(stderr, "WARNING: Volume was not dismounted properly!\n");
    shm_vols[0]->upto = 1;			// mark for cleaning
    systab->crashed = 1;                        // remember, for journal
  }
  else
  { SHM_GET(shm_vols[0]->vollab_ref)->clean = 0;		// mark as mounted, was 1
    shm_vols[0]->map_dirty_flag |= VOLLAB_DIRTY; // and map needs writing
  }
  // On disk before the first block version is issued, so that a crash cannot
  // make the next mount start from the old TX id again. Also says "mounted".
  if (WriteLabel(dbfd, SHM_GET(shm_vols[0]->vollab_ref), hbuf[2]) < 0)
  { fprintf(stderr, "Write of label/map block failed\n - %s\n", strerror(errno));
    i = shmdt(systab);                     // detach the shared mem
    i = shmctl(shar_mem_id, (IPC_RMID), &sbuf);	// remove the share
    i = semctl(sem_id, 0, (IPC_RMID), NULL);	// and the semaphores
    return(errno);                              // exit with error
  }
  jobs = jobs/DAEMONS;                          // number of daemons
  if (jobs < MIN_DAEMONS) jobs = MIN_DAEMONS;   // minimum of MIN_DAEMONS
  if (jobs > MAX_DAEMONS) jobs = MAX_DAEMONS;	// and the max
  shm_vols[0]->num_of_daemons = jobs;	// initalise this
  shm_vols[0]->num_of_net_daemons = netdaemons;

  curr_lock = 0;                                // clear lock on globals
#ifdef MV1_SHSEM
  for (i = 0; i < SEM_GLOBAL; i++)              // init shared IPC
    LatchInit(&systab->shsem[i]);
  for (i = 0; i < MAX_VOL; i++)
    RWLockInit(&systab->glorw[i], systab->maxjob);
#endif

  volnum = 1;

#ifdef MV1_CKIT
  ck_ring_init(&shm_vols[volnum-1]->dirtyQ, NUM_DIRTY);
  ck_ring_init(&shm_vols[volnum-1]->garbQ,  NUM_GARB);
#endif

  while (SemOp( SEM_WD, WRITE));		// lock WD
  for (indx=0; indx<jobs + netdaemons; indx++)	// for each required daemon
  { i = indx >= jobs				// start each daemon (volume 1)
	?  Net_Daemon(indx, volnum) 		// network daemon
	:  DB_Daemon(indx, volnum);		// write daemon
    if (i != 0)                                 // in case of error
    { fprintf( stderr, "**** Died on error - %s ***\n\n", // complain
              strerror(errno));                 // what was returned
      i = shmdt(systab);                        // detach the shared mem
      i = shmctl(shar_mem_id, (IPC_RMID), &sbuf);// remove the share
      i = semctl(sem_id, 0, (IPC_RMID), NULL);	// and the semaphores
      return(errno);                            // exit with error
    }
  }                                             // all daemons started
  if (systab->maxjob == 1)			// if in single user mode
  { fprintf(stderr, "WARNING: Single user, journaling not started.\n");
  }
  else if ((SHM_GET(shm_vols[0]->vollab_ref)->journal_requested) &&
           (SHM_GET(shm_vols[0]->vollab_ref)->journal_file[0]))
  { while (SemOp( SEM_GLOBAL, WRITE));		// lock GLOBAL
    OpenJournal(0, 1);
    if (SHM_GET(shm_vols[0]->vollab_ref)->journal_available)// available ?
      shm_vols[0]->jnl_seq = 1;		//   start jnl sequence
    if ((systab->crashed) &&                    // unclean shutdown: records
        (SHM_GET(shm_vols[0]->vollab_ref)->journal_available)) // may have been lost
    { jrnrec jj;
      jj.action = JRN_GAP;
      jj.time = MTIME(0);
      jj.uci = 0;
      DoJournal(&jj, NULL);
      FlushJournal(0, 0, 1);
    }
    SemOp( SEM_GLOBAL, -WRITE);			// unlock global
  }						// end journal stuff
  
#ifdef MV1_DGP
  systab->repl_epoch = ((long long) time(0) << 20) ^ (monotonic_time() & 0xFFFFF);
  if (jobs > 1)                                 // for OPTIONAL replicas
    ReplSender_Start();
#endif

  SemOp( SEM_WD, -WRITE);			// release WD lock

  gptr = SHM_GET(shm_vols[0]->gbd_head_ref); 		// get start of gbds
  ptr = (u_char *) SHM_GET(shm_vols[0]->global_buf_ref);	// get start of Globuff
  for (i = 0; i < shm_vols[0]->num_gbd; i++)	// for each GBD
  { SHM_SET(gptr[i].mem_ref, (struct DB_BLOCK *) ptr);	// point at block
    ptr += SHM_GET(shm_vols[0]->vollab_ref)->block_size;	// point at next
    if (i < (shm_vols[0]->num_gbd - 1))	// all but the last
    { SHM_SET(gptr[i].next_ref, &gptr[i+1]);		// link to next
    }
    else					// the last
    { SHM_SET(gptr[i].next_ref, NULL);			// end of list
    }
    SHM_SET(shm_vols[0]->gbd_hash_ref[ GBD_HASH ], gptr); // head of free list
    SHM_SET(gptr[i].prev_ref, NULL);                        // no prev in free list
    gptr[i].hash = GBD_HASH;                    // store hash
    gptr[i].vol = 0;                            // vol[] index
  }						// end setup gbds

  Routine_Init();				// and the routine junk
  __atomic_store_n(&systab->shm_magic, SHM_MAGIC, __ATOMIC_RELEASE);
  i = shmdt(systab);                            // detach the shared mem
  i = close(dbfd);                              // close the database
  printf( "MUMPS environment initialized.\n");  // say something
  return (0);                                   // indicate success
}
