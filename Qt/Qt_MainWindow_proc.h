/* Copyright 2012 Kjetil S. Matheussen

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

class QWidget;

#if defined(FOR_WINDOWS)
void OS_WINDOWS_init_taskbar_identity(void);
void OS_WINDOWS_set_taskbar_window_properties(QWidget *window);
#endif

#ifdef QFONT_H

extern QFont g_initial_editor_font;
#endif

void add_upper_left_widget(struct Tracker_Windows *tvisual);

void SetupMainWindow(void);

// Reserves empty space above the transport bar when the main window is full
// screen on a mac display with a notch that would otherwise cover it.
void update_transport_bar_notch_gap(void);

// Rechecks the notch gap above the transport bar whenever the widget holding
// the transport bar is moved or resized.
void install_transport_bar_notch_gap_updater(QWidget *widget);

// Brings the main window to the front and makes it the key window again
// (also activates the Radium application on macOS). Used when another
// program, such as the Pd GUI Tcl/Tk process, has hidden its windows while
// being frontmost.
void GFX_activate_main_window(void);

//extern LANGSPEC void Qt_DisableAllWidgets(QWidget *not_me);
//extern LANGSPEC void Qt_EnableAllWidgets(void);

