;;; -*- Gerbil -*-
;;; SPDX-FileCopyrightText: 2026 tao3k team and Contributors
;;; SPDX-License-Identifier: Apache-2.0 AND LGPL-2.1-or-later

(import (only-in :clan/poo/object .def .o)
        (only-in "./types.ss" UnparseScopeContract)
        (only-in "./objects.ss" Unparse.))
(export Unparse)

(.def Unparse
  identity: 'unparse
  core: (.o scope-contract: UnparseScopeContract exports: Unparse.)
  features: (.o))
