//---- LGPL --------------------------------------------------------------------
//
// Copyright (C)  Stichting Deltares, 2011-2026.
//
// This library is free software; you can redistribute it and/or
// modify it under the terms of the GNU Lesser General Public
// License as published by the Free Software Foundation version 2.1.
//
// This library is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
// Lesser General Public License for more details.
//
// You should have received a copy of the GNU Lesser General Public
// License along with this library; if not, see <http://www.gnu.org/licenses/>.
//
// contact: delft3d.support@deltares.nl
// Stichting Deltares
// P.O. Box 177
// 2600 MH Delft, The Netherlands
//
// All indications and logos of, and references to, "Delft3D" and "Deltares"
// are registered trademarks of Stichting Deltares, and remain the property of
// Stichting Deltares. All rights reserved.
//
//------------------------------------------------------------------------------
// $Id$
// $HeadURL$
/*/--description----------------------------------------------------------------- */
/* */
/* Module: sems.cpp  (DELFT3D-FLOW DD) */
/* */
/* Semaphores for file-io */
/* */
/*/--pseudo code and references-------------------------------------------------- */
/* */
/* Stef.Hummel@deltares.nl */
/* Dec '99 */
/* */
/* Remove all misuse of Hydra Executive semaphore routines */
/* Irv.Elshoff@deltares.nl */
/* 22 may 03 */
/* */
/*/------------------------------------------------------------------------------- */

/*
 * INCLUDE FILES AND DEFINITIONS
 */

#include <mutex>

/*
 * C-functions called from fortran
 */

#if defined(__linux__)
    #include "config.h"
    #define STDCALL /* nothing */
    #define PSEMINIT FC_FUNC(pseminit, PSEMINIT)
    #define VSEMINIT FC_FUNC(vseminit, VSEMINIT)
    #define PSEMLUN FC_FUNC(psemlun, PSEMLUN)
    #define VSEMLUN FC_FUNC(vsemlun, VSEMLUN)
    #define PSEMNEFIS FC_FUNC(psemnefis, PSEMNEFIS)
    #define VSEMNEFIS FC_FUNC(vsemnefis, VSEMNEFIS)
    #define PSEMFINISH FC_FUNC(psemfinish, PSEMFINISH)
    #define VSEMFINISH FC_FUNC(vsemfinish, VSEMFINISH)
#else
    /* WIN32 */
    #define STDCALL /* nothing */
    #define PSEMINIT PSEMINIT
    #define VSEMINIT VSEMINIT
    #define PSEMLUN PSEMLUN
    #define VSEMLUN VSEMLUN
    #define PSEMNEFIS PSEMNEFIS
    #define VSEMNEFIS VSEMNEFIS
    #define PSEMFINISH PSEMFINISH
    #define VSEMFINISH VSEMFINISH
#endif

/*
 * Functions Declaration
 */

#if defined(__cplusplus)
extern "C" {
#endif

void STDCALL PSEMINIT(void);
void STDCALL VSEMINIT(void);
void STDCALL PSEMLUN(void);
void STDCALL VSEMLUN(void);
void STDCALL PSEMNEFIS(void);
void STDCALL VSEMNEFIS(void);
void STDCALL PSEMFINISH(void);
void STDCALL VSEMFINISH(void);

#if defined(__cplusplus)
}
#endif

/*
 * Global variables
 */

namespace
{
// Naming follows Dijkstra's semaphore operations: P (proberen, "try") acquires and
// V (verhogen, "increase") releases. Technically these are not semaphores but plain
// (binary, non-counting) mutexes: PSEM* locks and VSEM* unlocks.
// The P and V calls of a pair are executed by the same thread, as std::mutex requires.
// The mutexes are intentionally never destroyed: error paths in Delft3D4 can leave a
// mutex locked, and destroying a locked std::mutex during process exit is undefined.
std::mutex& inimutex = *new std::mutex;
std::mutex& nfsmutex = *new std::mutex;
std::mutex& lunmutex = *new std::mutex;
std::mutex& finmutex = *new std::mutex;
} // namespace

void STDCALL PSEMINIT(void) /* Initialize   */ { inimutex.lock(); }
void STDCALL VSEMINIT(void) { inimutex.unlock(); }

void STDCALL PSEMLUN(void) /* New Lun      */ { lunmutex.lock(); }
void STDCALL VSEMLUN(void) { lunmutex.unlock(); }

void STDCALL PSEMNEFIS(void) /* Nefis put/get r/c/l/i*/ { nfsmutex.lock(); }
void STDCALL VSEMNEFIS(void) { nfsmutex.unlock(); }

void STDCALL PSEMFINISH(void) /* Finish up */ { finmutex.lock(); }
void STDCALL VSEMFINISH(void) { finmutex.unlock(); }
