/* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. */

/* Helpers for Lwt's own stubs. This header is not installed. */

#ifndef __LWT_UNIX_INTERNAL_H
#define __LWT_UNIX_INTERNAL_H

#include "lwt_unix.h"

/* Raises Unix.Unix_error (ENOENT, FUNC, ARG) if the OCaml string ARG
   contains a NUL byte, as the Unix library does. Without this check, C
   would see ARG truncated at its first NUL byte. */
#define LWT_UNIX_CHECK_STRING(FUNC, ARG)   \
    if (! caml_string_is_c_safe(ARG))      \
        unix_error(ENOENT, #FUNC, ARG)

#endif /* __LWT_UNIX_INTERNAL_H */
