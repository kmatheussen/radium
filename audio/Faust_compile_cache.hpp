/* Copyright 2026 Kjetil S. Matheussen

This program is free software; you can redistribute it and/or
modify it under the terms of the GNU General Public License
as published by the Free Software Foundation; either version 2
of the License, or (at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program; if not, write to the Free Software
Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA  02111-1307, USA. */

#pragma once

#include <QString>

#include <string>

class llvm_dsp_factory;
class interpreter_dsp_factory;
struct MyQTemporaryDir;

QString FAUST_cache_key(const QString &code,
                        const QString &options,
                        const QString &radium_path,
                        bool use_interpreter,
                        int optlevel,
                        int sample_rate,
                        const QString &target);

QString FAUST_cache_path(const QString &key, bool use_interpreter);
bool FAUST_cache_is_enabled(void);
void FAUST_cache_clear(void);

MyQTemporaryDir *FAUST_cache_read_svg(const QString &key, QString &error_message);
bool FAUST_cache_write_svg(const QString &key, const MyQTemporaryDir *svg_dir);

#if !defined(WITHOUT_LLVM_IN_FAUST_DEV)
llvm_dsp_factory *FAUST_cache_read_llvm(const QString &key,
                                       const QString &target,
                                       int optlevel,
                                       std::string &error_message);
bool FAUST_cache_write_llvm(const QString &key, llvm_dsp_factory *factory);
#endif

interpreter_dsp_factory *FAUST_cache_read_interpreter(const QString &key,
                                                      std::string &error_message);
bool FAUST_cache_write_interpreter(const QString &key, interpreter_dsp_factory *factory);
