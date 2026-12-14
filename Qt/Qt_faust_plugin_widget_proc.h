#pragma once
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

#include "../api/s7_types.h"

// Defined in Qt/Qt_faust_plugin_widget_callbacks.h.
// Starts a Faust Dev 2 LLM generation for the Faust widget belonging to
// 'patch_id'. 'as_instrument' selects the widget's "Instr." mode instead of
// "FX". The caller must have created the Faust Dev 2 patch already.
extern bool FAUSTWIDGET_generate(instrument_t patch_id, const char *instruction, bool as_instrument);
extern bool FAUSTWIDGET_is_llm_generating(instrument_t patch_id);
