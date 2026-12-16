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


#if defined(__GNUC__) && !defined(__clang__)
#  include "../Qt/Qt_precompiled.hpp"
#endif

#include <math.h>

#include <qwidget.h>
#include <qcolor.h>
#include <qapplication.h>
#include <qpalette.h>
#include <qcombobox.h>
#include <qmenubar.h>
#include <qmenu.h>
#include <QMap>
#include <QVector>
#include <QDir>
#include <QByteArray>
#include <QCryptographicHash>
#include <QPushButton>
#include <QSplitter>
#include <QTabWidget>
#include <QLabel>

#include "qcolordialog.h"
#include <qtimer.h>
#include <qfile.h>

#if __GNUC__ >= 5
#  pragma GCC diagnostic push
#  pragma GCC diagnostic ignored "-Wsuggest-override"
#endif

#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wshorten-64-to-32"

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wfloat-equal"
#include <faust/gui/QTUI.h>
#pragma GCC diagnostic pop

#pragma clang diagnostic pop

#if __GNUC__ >= 5
#  pragma GCC diagnostic pop
#endif


#include "../common/nsmtracker.h"
#include "FocusSniffers.h"

#ifdef USE_QT3
#include <qobjectlist.h>
#endif

#include "EditorWidget.h"
#include "Qt_mix_colors.h"
#include "Qt_instruments_proc.h"

#include "../common/settings_proc.h"
#include "../common/windows_proc.h"
#include "../common/OS_settings_proc.h"
#include "../common/OS_disk_proc.h"

#include "../mixergui/QM_MixerWidget.h"

#include "../embedded_scheme/s7extra_proc.h"

#include "../api/api_gui_proc.h"
#include "../api/api_proc.h"
#include "../api/api_various_proc.h"

#include "../common/hashmap_proc.h"


#include "Qt_colors_proc.h"



namespace{
  struct ColorConfig{
    enum ColorNums num;
    const char *config_name;
    const char *display_name;
    bool is_separator;
  };

}

static const ColorConfig g_colorconfig[] = {
  {GUI_SEPARATOR, "", "General", true},
  {BUTTONS_SEPARATOR, "", "Buttons", true},
  {SCROLLBAR_SEPARATOR, "", "Scrollbars", true},
  {SLIDER_SEPARATOR, "", "Sliders", true},
  {TABS_SEPARATOR, "", "Tabs", true},
  {AUDIO_SEPARATOR, "", "Audio", true},
  {EDITOR_SEPARATOR, "", "Editor", true},
  {AUTOMATION_SEPARATOR, "", "Automation", true},
  {INSTRUMENT_SEPARATOR, "", "Instruments", true},
  {MIXER_SEPARATOR, "", "Mixer", true},
  {SEQUENCER_SEPARATOR, "", "Sequencer / Playlist", true},
  //{_SEPARATOR, "", "", true},
  //{_SEPARATOR, "", "", true},

  {LABEL_COLOR_NUM,      "labels",  "Labels", false},
  
  {LOW_EDITOR_BACKGROUND_COLOR_NUM, "low_editor_background",  "Low Editor background", false},
  {TEXT_COLOR_NUM,      "color1",  "Text", false},
  {WAVEFORM_COLOR_NUM,                   "color2",  "Waveform", false},
  {AUTOMATION1_COLOR_NUM,                   "color3",  "Automation 1", false},
  {AUTOMATION2_COLOR_NUM,                   "color4",  "Automation 2", false},
  {VELOCITY1_COLOR_NUM,                   "color5",  "Note background color 1", false},
  {VELOCITY2_COLOR_NUM,                   "color6",  "Note background color 2", false},
  {CURSOR_EDIT_ON_COLOR_NUM,                   "color7",  "Cursor, edit ON", false},
  {INSTRUMENT_NAME_COLOR_NUM,                   "color8",  "Instrument name", false},
  {LOW_BACKGROUND_COLOR_NUM,                   "low_background",  "Low Background", false},
  {AUTOMATION3_COLOR_NUM,                  "color10", "Automation 3", false},
  {HIGH_BACKGROUND_COLOR_NUM,                  "high_background", "High Background", false},
  {MENU_TEXT_COLOR_NUM,                  "menu_text", "Menu text", false},
  {MENU_KEYBINDING_TEXT_COLOR_NUM,                  "menu_keybinding_text", "Menu keybinding text", false},
  {MENU_BACKGROUND_COLOR_NUM,                  "menu_background", "Menu background", false},
  {MENU_ENTRY_BACKGROUND_COLOR_NUM,                  "menu_entry_background", "Menu entry background", false},
  {MENU_CURRENT_ENTRY_COLOR_NUM,                  "menu_current_entry", "Menu current entry", false},
  {MENU_SEARCH_COLOR_NUM,                  "menu_search_color", "Menu search color", false},
  {EDITOR_SLIDERS_COLOR_NUM,                  "color12", "Editor sliders", false},
  {TRACK_SLIDER_COLOR_NUM,     "track_slider", "Track slider (bottom of editor)", false},
  {LINE_SLIDER_COLOR_NUM,     "line_slider", "Line slider (left of editor)", false},
  
  {BUTTONS_COLOR_NUM,                  "button_v2", "Buttons", false},
  {BUTTONS_PRESSED_COLOR_NUM,                  "button_pressed_v2", "Buttons pressed", false},
  //{BUTTONS_NOT_ENABLED_COLOR_NUM,                  "button_not_enabled", "Buttons not enabled", false},
  {CHECK_BOX_SELECTED_COLOR_NUM,  "check_box_selected_v2",   "Selected check box", false},
  {CHECK_BOX_UNSELECTED_COLOR_NUM,  "check_box_unselected_v2",   "Unselected check box", false},
  //{CHECK_BOX_NOT_ENABLED_COLOR_NUM,  "check_box_not_enabled",   "Check box not enabled", false},

  {BUTTONS_TEXT_COLOR_NUM,                  "buttons_text", "Button Text", false},

  {POLYPHONIC_INPUT_COLOR_NUM,  "polyphonic_input",   "Polyphonic input", false},
  {EDIT_MODE_COLOR_NUM,  "edit_mode",   "Edit mode", false},

  {PORTAMENTO_NOTE_TEXT_COLOR_NUM,                  "color14", "Portamento note text", false},
  {PORTAMENTO_END_NOTE_TEXT_COLOR_NUM,                  "portamento_end_note_text", "Portamento end note text", false},
  {VELOCITY_TEXT_COLOR_NUM,     "velocity_text", "Velocity text, first", false},
  {MIDDLE_VELOCITY_TEXT_COLOR_NUM,     "velocity_text_middle", "Velocity text, middle", false},
  {LAST_VELOCITY_TEXT_COLOR_NUM,     "velocity_text_last", "Velocity text, last", false},
   
  {HIGH_EDITOR_BACKGROUND_COLOR_NUM,                  "high_editor", "High Editor background", false},
  {EDITOR_GRAYED_OUT_COLOR_NUM,                  "editor_grayed_out", "Grayed out editor", false},
  {SCROLLBAR_COLOR_NUM,                  "scroll_bar_v2", "Scroll bar", false},
  {SCROLLBAR_BACKGROUND_COLOR_NUM,                  "scroll_bar_background_v2", "Scroll bar background", false},

  {KEYBOARD_FOCUS_BORDER_COLOR_NUM,                  "keyboard_focus_border", "Keyboard Focus Border", false},
  {ALTERNATIVE_LABEL_COLOR_NUM,                  "dialog_help_text", "Dialog Help Text", false},

  {SOUNDFONT_COLOR_NUM,         "soundfont",          "Browser: Soundfont", false},
  {SOUNDFILE_COLOR_NUM,         "soundfile",          "Browser: Sound file", false},
  {CURRENT_SOUNDFILE_COLOR_NUM, "current_soundfile",  "Current sound file", false},
  {INSTRUMENT_LLM_BACKGROUND_COLOR_NUM, "instrument_llm_background", "Instrument LLM background color", false},
      
  {SLIDER1_COLOR_NUM,           "slider1",            "Slider 1", false},
  {SLIDER2_COLOR_NUM,           "slider2",            "Slider 2", false},
  {SLIDER_BACKGROUND_COLOR_NUM,  "slider_background",  "Slider background", false},
  {SLIDER_DISABLED_COLOR_NUM,   "slider_disabled",    "Slider disabled", false},
  {SLIDER_TEXT_COLOR_NUM,       "slider_text",        "Slider Text", false},
  {SLIDER_POINTER_COLOR_NUM,       "slider_pointer",        "Slider pointer", false},
  {SLIDER_RECORDING_COLOR_NUM,  "slider_recording",   "Slider recording", false},

  {TAB_SELECTED_COLOR_NUM,  "tab_selected",   "Selected tab", false},
  {TAB_UNSELECTED_COLOR_NUM,  "tab_unselected",   "Unselected tab", false},

  {PEAKS_COLOR_NUM,             "peaks",                    "Peaks < 0dB", false},
  {PEAKS_0DB_COLOR_NUM,         "peaks0db",                 "Peaks 0dB - 4dB", false},
  {PEAKS_4DB_COLOR_NUM,         "peaks4db",                 "Peaks > 4dB", false},

  {PIANONOTE_COLOR_NUM,         "pianonote",                "Pianoroll note", false},
  {PIANONOTE_SELECTED_COLOR_NUM,         "pianonote_selected",                "Pianoroll selected note", false},

  {AUTOMATION4_COLOR_NUM,                   "automation4",  "Automation 4", false},
  {AUTOMATION5_COLOR_NUM,                   "automation5",  "Automation 5", false},
  {AUTOMATION6_COLOR_NUM,                   "automation6",  "Automation 6", false},
  {AUTOMATION7_COLOR_NUM,                   "automation7",  "Automation 7", false},
  {AUTOMATION8_COLOR_NUM,                   "automation8",  "Automation 8", false},  
  //{AUTOMATION_INDICATOR_COLOR_NUM,          "automation_indicator", "Automation indicator", false},

  {TRACK_SEPARATOR1_COLOR_NUM,              "track_separator1", "Track separator 1", false},
  {TRACK_SEPARATOR2A_COLOR_NUM,             "track_separator2_darkened", "Track separator 2 left part", false},
  {TRACK_SEPARATOR2B_COLOR_NUM,             "track_separator2",  "Track separator 2 right part", false},

  {BAR_TEXT_COLOR_NUM,                      "bar_text", "Bar text", false},
  {CURRENT_BEAT_TEXT_COLOR_NUM,     "current_beat_text",  "Current Beat text", false},
  {CURRENT_BEAT_RANGE_COLOR_NUM,    "current_beat_range",  "Current Beat range", false},

  {ZOOMLINE_TEXT_COLOR_NUM1, "zoomline_text1", "Zoom line 1", false},
  {ZOOMLINE_TEXT_COLOR_NUM2, "zoomline_text2", "Zoom line 2", false},
  {ZOOMLINE_TEXT_COLOR_NUM3, "zoomline_text3", "Zoom line 3", false},
  {ZOOMLINE_TEXT_COLOR_NUM4, "zoomline_text4", "Zoom line 4", false},
  {ZOOMLINE_TEXT_COLOR_NUM5, "zoomline_text5", "Zoom line 5", false},
  {ZOOMLINE_TEXT_COLOR_NUM6, "zoomline_text6", "Zoom line 6", false},
  {ZOOMLINE_TEXT_COLOR_NUM7, "zoomline_text7", "Zoom line 7", false},

  {TEMPOGRAPH_COLOR_NUM, "tempograph", "Tempo graph", false},
  {TEMPO_MULTIPLIER_SLIDER_COLOR_NUM, "tempo_multiplier_slider", "Tempo multiplier slider", false},
  {TEMPO_MULTIPLIER_SLIDER_TEXT_COLOR_NUM, "tempo_multiplier_slider_text", "Tempo multiplier slider text", false},
  
  {RANGE_COLOR_NUM, "range", "Range", false},
  {PITCH_LINE_COLOR_NUM, "pitchlines", "Pitch change lines", false},

  {PIANOROLL_OCTAVE_COLOR_NUM, "pianoroll_octave", "Pianoroll octave", false},
  {PIANOROLL_NOTE_NAME_COLOR_NUM, "pianoroll_note_name", "Pianoroll note names", false},
  {PIANOROLL_NOTE_BORDER_COLOR_NUM, "pianoroll_note_border", "Pianoroll note border", false},
  
  {CURSOR_EDIT_OFF_COLOR_NUM,     "cursor_edit_off",  "Cursor, edit OFF", false},
  {CURSOR_BORDER_COLOR_NUM,     "cursor_border",  "Cursor border current column border", false},
  {CURSOR_CURR_COLUMN_BORDER_COLOR_NUM,     "cursor_curr_column_border",  "Cursor, current column border", false},
  {PLAY_CURSOR_COLOR_NUM,     "play_cursor_edit_off",  "Play cursor", false},

  {NOTE_EVENT_INDICATOR_COLOR_NUM, "note_event_indicator",  "Note event indicator", false},
  {NOTE_EVENT_INDICATOR_BORDER_COLOR_NUM, "note_event_indicator_border",  "Note event indicator border", false},

  {MIXER_BACKGROUND_COLOR_NUM, "mixer_background", "Modular Mixer: Background", false},
  {MIXER_TEXT_COLOR_NUM, "mixer_text_color", "Modular Mixer: Object text", false},
  {MIXER_BORDER_COLOR_NUM, "mixer_border_color", "Modular Mixer: Object border", false},
  
  {MIXER_EVENT_CONNECTION_COLOR_NUM, "mixer_event_connection_color", "Modular Mixer: Event connection", false},
  {MIXER_AUDIO_CONNECTION_COLOR_NUM, "mixer_audio_connection_color", "Modular Mixer: Audio connection", false},
  {MIXER_AUDIO_PORT_COLOR_NUM, "mixer_audio_port_color", "Modular Mixer: Audio connection port", false},
  {MIXER_SLOT_INDICATOR_COLOR_NUM, "mixer_slot_indicator", "Modular Mixer: Current slot", false},
  
  {MIXER_AUTOSUSPENSION_COLOR_NUM, "mixer_autosuspension_color", "Modular Mixer: Auto-suspension mixer object", false},
  //{MIXER_SELECTED_OBJECT_COLOR_NUM, "mixer_selected_object_color_num", "Mixer: Selected sound object", false},
  {MIXER_CURRENT_OBJECT_BORDER_COLOR_NUM, "mixer_current_object_border_color_num", "Modular Mixer: Current object border", false},
  {MIXER_SELECTED_OBJECT_BORDER_COLOR_NUM, "mixer_selected_object_border_color_num", "Modular Mixer: Selected object border", false},
  {MIXERSTRIPS_CURRENT_INSTRUMENT_BORDER_COLOR_NUM, "mixerstrips_selected_object_color_num", "Mixer Strips: Current instrument border", false},

  
  {PLAYLIST_CURRENT_ENTRIES_BORDER_COLOR_NUM, "playlist_current_entries_border", "Playlist/blocklist current entry border", false},
  
  {SEQUENCER_EDITOR_SEQTRACKS_BACKGROUND_COLOR_NUM, "sequencer_editor_seqtrack", "Editor seqtrack header", false},
  
  {INSTRUMENT_BUS_DEFAULT_COLOR_NUM, "default_bus_color", "Default Bus", false},
  {SEQTRACK_INSTRUMENT_DEFAULT_COLOR_NUM, "default_seqtrack_instrument_color", "Default Seqtrack instrument", false},

  {SEQUENCER_CURRTRACK_BORDER_COLOR_NUM, "sequencer_currtrack_border_color", "Sequencer current track border", false},
  {SEQUENCER_CURR_SEQBLOCK_BORDER_COLOR_NUM, "sequencer_curr_seqblock_border_color", "Sequencer current seqblock border", false},
  {SEQUENCER_LANES_BACKGROUND_COLOR_NUM, "sequencer_background_color", "Sequencer lanes background", false},
  {SEQTRACKS_BACKGROUND_COLOR_NUM, "seqtracks_background_color", "Seqtracks background", false},
  {SEQUENCER_BORDER_COLOR_NUM, "sequencer_border_color", "Sequencer border", false},
  {SEQUENCER_TEXT_COLOR_NUM, "sequencer_text_color", "Sequencer text", false},
  {SEQUENCER_TEXT_CURRENT_BLOCK_COLOR_NUM, "sequencer_text_current_block_color", "Sequencer text color, current block", false},
  {SEQUENCER_NOTE_COLOR_NUM, "sequencer_note_color", "Sequencer note", false},
  {SEQUENCER_NOTE_START_COLOR_NUM, "sequencer_note_start_color", "Sequencer note start", false},

  {SEQUENCER_CURR_ENTRY_BORDER_COLOR_NUM, "sequencer_curr_entry_border_color", "Sequencer current list entry border", false},

  {SEQUENCER_BLOCK_BACKGROUND_COLOR_NUM, "sequencer_block_background_color", "Sequencer block background", false},
  {SEQUENCER_BLOCK_MULTISELECT_BACKGROUND_COLOR_NUM, "sequencer_multiselect_block_background_color", "Sequencer block multiselected background", false},
  {SEQUENCER_BLOCK_BORDER_COLOR_NUM, "sequencer_block_border_color", "Sequencer block border", false},
  {SEQUENCER_BLOCK_BAR_COLOR_NUM, "sequencer_block_bar_color", "Sequencer block bar", false},
  {SEQUENCER_BLOCK_BEAT_COLOR_NUM, "sequencer_block_beat_color", "Sequencer block beat", false},
  {SEQUENCER_BLOCK_SELECTED_COLOR_NUM, "sequencer_block_selected_color", "Sequencer block selected", false},
  {SEQUENCER_BLOCK_AUDIO_FILE_BACKGROUND_COLOR_NUM, "sequencer_block_audio_file_background_color", "Sequencer: Audio file background", false},
  {SEQUENCER_BLOCK_FADE_BOX_COLOR_NUM, "sequencer_block_fade_box_color", "Seqblock fade box", false},
  {SEQUENCER_BLOCK_INTERIOR_BOX_COLOR_NUM, "sequencer_block_interior_box_color", "Seqblock interior box", false},
  {SEQUENCER_BLOCK_SPEED_BOX_COLOR_NUM, "sequencer_block_speed_box_color", "Seqblock speed box", false},
  {SEQUENCER_BLOCK_STRETCH_BOX_COLOR_NUM, "sequencer_block_stretch_box_color", "Seqblock stretch box", false},
  {SEQUENCER_WAVEFORM_COLOR_NUM, "sequencer_waveform_color", "Sequencer: Waveform", false},
  {SEQUENCER_WAVEFORM_BORDER_COLOR_NUM, "sequencer_waveform_border_color", "Sequencer: Waveform border", false},

  {SEQUENCER_GRID_COLOR_NUM, "sequencer_grid_color", "Sequencer grid", false},
  {SEQUENCER_TRACK_BORDER1_COLOR_NUM, "sequencer_track_border1_color", "Sequencer track border color (first)", false},
  {SEQUENCER_TRACK_BORDER2_COLOR_NUM, "sequencer_track_border2_color", "Sequencer track border", false},
  {SEQUENCER_CURSOR_COLOR_NUM, "sequencer_cursor_color", "Sequencer cursor", false},
  {SEQUENCER_TIMELINE_BACKGROUND_COLOR_NUM, "sequencer_timeline_background_color", "Sequencer timeline background", false},
  {SEQUENCER_TIMELINE_ARROW_COLOR_NUM, "sequencer_tinmeline_arrow_color", "Sequencer timeline arrow", false},
  {SEQUENCER_NAVIGATOR_HANDLER_COLOR_NUM, "sequencer_navigator_handler_color", "Sequencer navigator handler", false},
  {SEQUENCER_NAVIGATOR_GRAYOUT_COLOR_NUM, "sequencer_navigator_grayout_color", "Sequencer navigator gray out", false},
  {SEQUENCER_TEMPO_AUTOMATION_COLOR_NUM, "sequencer_tempo_automation_color", "Sequencer tempo automation", false},
  {SEQUENCER_MARKER_COLOR_NUM, "sequencer_marker_color", "Sequencer marker", false},

  {TRANSPORT_BAR_BACKGROUND_COLOR_NUM, "transport_bar_background", "Transport bar background", false},
  {TRANSPORT_BAR_BUTTON_BACKGROUND_COLOR_NUM, "transport_bar_button_background", "Transport bar button background", false},
  {TRANSPORT_BAR_BUTTON_FOREGROUND_COLOR_NUM, "transport_bar_button_foreground", "Transport bar button foreground", false},
  
  {END_CONFIG_COLOR_NUM, NULL, NULL, false}
};

extern struct Root *root;

static QApplication *application;
//static QColor *system_color=NULL;
//static QColor *button_color=NULL;
static bool override_default_qt_colors=true;

static QColor *g_note_colors;

__attribute__((constructor)) static void initialize_g_note_colors(void) {
  g_note_colors = new QColor[128];
}


#if 0
#define NUM_NOTE_COLOR_CONF 4
static const int note_color_conf[NUM_NOTE_COLOR_CONF+1][2] = { // [NO_STATIC_ARRAY_WARNING]
  {128*0,                     1},
  {128*1/NUM_NOTE_COLOR_CONF, 5},
  {128*2/NUM_NOTE_COLOR_CONF, 6},
  {128*3/NUM_NOTE_COLOR_CONF, 4},
  {128*4/NUM_NOTE_COLOR_CONF, 2},
};
#endif

#if 0
#define NUM_NOTE_COLOR_CONF 9
static const int note_color_conf[NUM_NOTE_COLOR_CONF+1][2] = { // [NO_STATIC_ARRAY_WARNING]
  {128*0,1},
  {128*1/NUM_NOTE_COLOR_CONF,2},
  {128*2/NUM_NOTE_COLOR_CONF,3},
  {128*3/NUM_NOTE_COLOR_CONF,4},
  {128*4/NUM_NOTE_COLOR_CONF,5},
  {128*5/NUM_NOTE_COLOR_CONF,6},
  {128*6/NUM_NOTE_COLOR_CONF,8},
  {128*7/NUM_NOTE_COLOR_CONF,12},
  {128*8/NUM_NOTE_COLOR_CONF,13},
  {128*9/NUM_NOTE_COLOR_CONF,14}
};
#endif

#define NUM_NOTE_COLOR_CONF 6
static const int note_color_conf[NUM_NOTE_COLOR_CONF+1][2] = { // [NO_STATIC_ARRAY_WARNING]
  {0,PEAKS_0DB_COLOR_NUM},
  {24,PEAKS_4DB_COLOR_NUM},
  {48,PEAKS_0DB_COLOR_NUM},
  {72,PEAKS_4DB_COLOR_NUM},
  {96,WAVEFORM_COLOR_NUM},
  {120,TEXT_COLOR_NUM},
  {128,INSTRUMENT_NAME_COLOR_NUM}
};

static void configure_note_colors(void){
  for(int i=0;i<NUM_NOTE_COLOR_CONF;i++){
    QColor start_color = get_custom_qcolor(note_color_conf[i][1]);
    QColor end_color = get_custom_qcolor(note_color_conf[i+1][1]);
    int start_note = note_color_conf[i][0];
    int end_note = note_color_conf[i+1][0];

    if(start_note<64)
      start_color = get_qcolor(TEXT_COLOR_NUM);
    else
      end_color = get_qcolor(WAVEFORM_COLOR_NUM);

    for(int note=start_note;note<end_note;note++){
      //printf("setting %d (%d-%d) to %d %d %f\n",note,start_note,end_note,note_color_conf[i][1], note_color_conf[i+1][1], (float)(note-start_note)/(end_note-start_note));
      g_note_colors[note] = mix_colors(end_color, start_color, (float)(note-start_note)/(end_note-start_note));
    }
  }
}

unsigned int GFX_mix_colors(unsigned int c1, unsigned int c2, float how_much){
  return mix_colors(QColor(c1), QColor(c2), how_much).rgb();
}

namespace{
  struct MyColorDialog : public QColorDialog {
    Q_OBJECT;
    
public:

    radium::ProtectedS7Extra<func_t*> _callback;
    QColor _initial_color;
    
    MyColorDialog(QWidget *parent, func_t *callback, const char *initial_color)
      : QColorDialog(parent)
      , _callback(callback, "colordialog_callback")
      , _initial_color(initial_color)
    {
      setAttribute(Qt::WA_DeleteOnClose);
      set_window_flags(this, radium::NOT_MODAL);
      
      setOption(QColorDialog::DontUseNativeDialog, true);
      setOption(QColorDialog::ShowAlphaChannel, true);

      setCurrentColor(_initial_color);
      
      connect(this, SIGNAL(currentColorChanged(const QColor &)), this, SLOT(color_changed(const QColor &)));

      updateGeometry();
      moveWindowToCentre(this);
    }
    
    ~MyColorDialog(){
      printf("  MyColorDialog deleted\n");
    }

    bool event(QEvent *e) override{
      if (e->type() == QEvent::WindowActivate) {
        printf("Activated\n");
        obtain_keyboard_focus_without_greying(); // don't want to gray editor when we configure a color that might be displayed in it.
      } else if (e->type() == QEvent::WindowDeactivate) {
        release_keyboard_focus(); // don't want to gray editor when we configure a color that might be displayed in it.
        printf("Deactivate\n");
      }
      
      return QColorDialog::event(e);        
    }
        
    void done(int result) override{
      if (result==QDialog::Rejected)
        S7CALL(void_charpointer, _callback.v, _initial_color.name(QColor::HexArgb).toUtf8().constData());

      release_keyboard_focus();

      QColorDialog::done(result);
    }


  public slots:
    void color_changed(const QColor &col){
      printf("Color changed\n");
      S7CALL(void_charpointer,_callback.v, col.name(QColor::HexArgb).toUtf8().constData());
    }
  };
}


void GFX_color_dialog(const char *initial_color, int64_t parentguinum, func_t *callback){
  MyColorDialog *color_dialog = new MyColorDialog(API_gui_get_parentwidget(NULL, parentguinum), callback, initial_color);

  safeShow(color_dialog);
  
  #if 0
  int ret = safeExec(&color_dialog, true);  

  if (ret==QDialog::Rejected){
    
    S7CALL(void_charpointer,callback, initial_color);
    //return talloc_strdup(initial_color);
    
  }
    
  //return talloc_strdup(color_dialog.currentColor().name(QColor::HexArgb).toUtf8().constData());
  #endif
}

unsigned int GFX_get_color(enum ColorNums colornum){
  return get_qcolor(colornum).rgb();
}

unsigned int GFX_get_color_from_colorname(const char *colorname){
#if DEBUG_COLORS
  return GFX_MakeRandomColor();
#endif
  
  QColor color(colorname);
  return color.rgb();
}

const char *GFX_get_colorname_from_color(unsigned int colornum){
#if DEBUG_COLORS
  return talloc_strdup(QColor(GFX_MakeRandomColor()).name(QColor::HexArgb).toUtf8());
#endif
  
  QColor color(colornum);
  return talloc_strdup(color.name(QColor::HexArgb).toUtf8());
}

QHash<int, QColor> custom_colors;
static const int first_custom_colornum = 1024; // just start somewhere.

// Algorithm from http://martin.ankerl.com/2009/12/09/how-to-create-random-colors-programmatically/
static QColor get_next_color(void){
  const double golden_ratio_conjugate = 0.618033988749895;
  static double h = 0.5;

  QColor color;

#if 1
  //color.setHsvF(h, 0.9, 0.95);
  if (h > 0.135 && h < 0.470) {
    float middle = 0.33; //(0.470 + 0.135) / 2.0;
    float distance = fabs(h-middle);
    float saturation = scale(distance, 0, middle, 0.3, 0.9);  // don't want too green/yellow-ish color
    float value = scale(distance, 0, middle, 0.6, 0.9);  // don't want too green/yellow-ish color
                             
    color.setHsvF(h, saturation, value);
  } else if (h > 0.77) {
    float middle = 0.77;
    float distance = fabs(h-middle);
    float saturation = scale(distance, 0, middle, 0.6, 0.9);  // don't want too purplish color
    float value = scale(distance, 0, middle, 0.6, 0.9);  // don't want too purplish color
                             
    color.setHsvF(h, saturation, value);
  } else if (h > 0.66) {
    float middle = 0.66;
    float distance = fabs(h-middle);
    float saturation = scale(distance, 0, middle, 0.7, 0.9);  // don't want too bluish color
    float value = scale(distance, 0, middle, 0.7, 0.9);  // don't want too bluish color
                             
    color.setHsvF(h, saturation, value);
  } else
#endif
    color.setHsvF(h, 0.9, 0.95);

  h += golden_ratio_conjugate;
  h = fmod(h, 1.0);

  return color;
}

unsigned int GFX_MakeRandomColor(void){//int blendcolornum, float blendfactor){
  QColor color = get_next_color().darker();//mix_colors(get_next_color(), get_qcolor(blendcolornum), blendfactor);
  //QColor color = mix_colors(get_next_color(), get_qcolor(HIGH_EDITOR_BACKGROUND_COLOR_NUM), 0.12f);
  return color.rgb();
}

unsigned int GFX_MakeRandomBlockColor(void){
  //return GFX_MakeRandomColor();
  
  QColor color = get_next_color().lighter(125);
  return color.rgb();  
}
  
// if colornum==-1, create new color
int GFX_MakeRandomCustomColor(int colornum){
  static int num_colors = first_custom_colornum;

  if (colornum==-1)
    colornum = num_colors++;

  //custom_colors[colornum] = get_next_color(); //mix_colors(QColor(qrand()%100, qrand()%105, qrand()%255), get_qcolor(HIGH_EDITOR_BACKGROUND_COLOR_NUM), 0.14f);
  custom_colors[colornum] = mix_colors(get_next_color(), get_qcolor(HIGH_EDITOR_BACKGROUND_COLOR_NUM), 0.12f);

  return colornum;
}


/*
static bool is_configurable_color(enum ColorNums colornum){
  if (colornum==BLACK_COLOR_NUM)
    return false;
  if (colornum==WHITE_COLOR_NUM)
    return false;
  if (colornum==RED_COLOR_NUM)
    return false;

  return true;
}
*/


bool has_qcolor(int colornum){
  int i=0;
  while(g_colorconfig[i].num != END_CONFIG_COLOR_NUM){
    if (g_colorconfig[i].num==colornum)
      return g_colorconfig[i].is_separator==false;
    i++;
  }

  return false;
}

bool is_qcolor_separator(int colornum){
  int i=0;
  while(g_colorconfig[i].num != END_CONFIG_COLOR_NUM){
    if (g_colorconfig[i].num==colornum)
      return g_colorconfig[i].is_separator==true;
    i++;
  }

  return false;
}

static const ColorConfig get_color_config(enum ColorNums colornum){
  int i=0;
  while(g_colorconfig[i].num != END_CONFIG_COLOR_NUM){
    if (g_colorconfig[i].num==colornum)
      return g_colorconfig[i];
    i++;
  }

  RError("Unknown color %d", colornum);
  return g_colorconfig[0];
}

const char *get_color_display_name(enum ColorNums colornum){
  return get_color_config(colornum).display_name;
}

/*
static int get_colornum(const char *color_config_name){
  for(int i=0;i<END_CONFIG_COLOR_NUM;i++){
    if (is_configurable_color(i))
      if (!strcmp(color_config_name, get_color_config_name(i)))
        return i;
  }

  RError("Unknown color config name %s", color_config_name);
  return -1;
}
*/

static QColor **g_config_colors;

__attribute__((constructor)) static void initialize_g_config_colors(void) {
	g_config_colors = (QColor**)calloc(END_CONFIG_COLOR_NUM, sizeof(QColor*));
}
  

static void clear_config_color(enum ColorNums num){
  delete g_config_colors[num];
  g_config_colors[num] = NULL;
}

static void clear_config_colors(void){
  for(int i=START_CONFIG_COLOR_NUM;i<END_CONFIG_COLOR_NUM;i++)
    clear_config_color((enum ColorNums)i);
}

static void ensure_active_configuration_loaded(void); // defined below

static QColor get_config_qcolor(enum ColorNums colornum){
  ensure_active_configuration_loaded();

  if (g_config_colors[colornum]!=NULL)
    return *g_config_colors[colornum];

  // Should only happen if the program's color_configuration_Default file is missing or invalid.
  if(g_is_starting_up) {
    static bool has_shown_startup_error = false;
    if (has_shown_startup_error == false){
      GFX_Message(NULL, "Could not find color \"%s\". Your color configuration is not valid. Try deleting the color_configuration_* files in your home directory and start Radium again.", get_color_config(colornum).config_name);
      has_shown_startup_error = true;
    }
    return QColor(generateNewColor(1.0));
  }

  RWarning("Unable to find color \"%s\" in the color configurations", get_color_config(colornum).config_name);

  QColor ret;  
  return ret;
}


static QColor get_qcolor_really(enum ColorNums colornum){
  static QColor black(1,1,1);//"black");
  static QColor white(254,254,254);//"black");
  static QColor red("red");

  //if(colornum < 16)
  //  return editor->colors[colornum];
  //  RError("Unknown color. Very strange %d", (int)colornum);
  
  if (colornum < END_CONFIG_COLOR_NUM)
    return get_config_qcolor(colornum);

  if (colornum==BLACK_COLOR_NUM)
    return black;
  
  if (colornum==WHITE_COLOR_NUM)
    return white;

  if (colornum==RED_COLOR_NUM)
    return red;
  
  RError("Unknown color. Very strange %d", (int)colornum);
  return white;
}

QColor get_custom_qcolor(int colornum){
  if (colornum < END_ALL_COLOR_NUMS)
    return get_qcolor_really((enum ColorNums)colornum);
  
  if(colornum >= first_custom_colornum)
    return custom_colors[colornum];

  if(colornum > 16+128){
    RError("Illegal colornum: %d",colornum);
    colornum = colornum % (128+16);
  }

  colornum -= 16;

  static bool note_colors_configured = false;
  if(note_colors_configured==false){
    configure_note_colors();
    note_colors_configured=true;
  }

  return g_note_colors[colornum];  
}

QColor get_qcolor(enum ColorNums colornum){
#if DEBUG_COLORS
  return GFX_MakeRandomColor();
#endif
  
  return get_custom_qcolor((int)colornum);
}

QColor get_config_qcolor(QString colorname){
  static bool has_inited = false;

  static QHash<QString,enum ColorNums> s_colors; // Can't we store QColors as values here? (no, because then it doesn't work adjusting colors after startup)

  if (has_inited==false){
    int i=0;
    for(;;){
      const ColorConfig &config = g_colorconfig[i];
      if(config.num == END_CONFIG_COLOR_NUM)
        break;
      s_colors[config.config_name] = config.num;
      i++;
    }
    has_inited = true;
  }

  static QHash<QString, QColor> s_error_colors;
  
  if (s_colors.contains(colorname))
    return get_qcolor_really(s_colors[colorname]);
  else {
    auto ret = QColor(colorname);
    if (!ret.isValid()){
      
      if (s_error_colors.contains(colorname))
        return s_error_colors[colorname];
      
      // Store a valid color for this colorname to avoid the same error message popping up again. (only need to see the error once)
      s_error_colors[colorname] = get_next_color().name(QColor::HexArgb);
    }
    return ret;
  }
}

static bool is_llm_widget(QWidget *widget){
  for(QWidget *w = widget ; w != NULL ; w = w->parentWidget())
    if (w->objectName() == "llm_fx_tune_widget" || w->objectName() == "llm_main_widget")
      return true;

  return false;
}

static void updatePalette(EditorWidget *my_widget, QWidget *widget, QPalette &pal){

  /*
  if(system_color==NULL){
    system_color=new QColor(SETTINGS_read_string("system_color","#d2d0d5"));
    SETTINGS_write_string("system_color",system_color->name(QColor::HexArgb));
  }
  */
  /*
  if(button_color==NULL){
    button_color=new QColor(SETTINGS_read_string("button_v2_color","#c1f1e3"));
    SETTINGS_write_string("button_v2_color",button_color->name(QColor::HexArgb));
  }
  */
  if(override_default_qt_colors==false){
    //qapplication->setPalette(t.palette());

    //my_widget->setPalette( QApplication::palette( my_widget ) );
    return;
  }

  // Background
  {

    //QColor c(0xe5, 0xe5, 0xe5);
    QColor c = get_qcolor(LOW_BACKGROUND_COLOR_NUM); //(*system_color);
    QColor b = get_qcolor(HIGH_BACKGROUND_COLOR_NUM); //(*system_color);

    if(dynamic_cast<QComboBox*>(widget)!=NULL){
      c = get_qcolor(BUTTONS_COLOR_NUM);
#if 0
      c = mix_colors(c.lighter(70),QColor(98,59,33),0.55);//editor->colors[colnum].lighter(52);
      c.setAlpha(76);
#endif
    }

    if(dynamic_cast<QMenuBar*>(widget)!=NULL || dynamic_cast<QMenu*>(widget)!=NULL){
      b = get_qcolor(MENU_BACKGROUND_COLOR_NUM);
      c = b;
      if(dynamic_cast<QMenu*>(widget)!=NULL)
        c = b.darker(108);
    }

    pal.setColor( QPalette::Active, QPalette::Window, b);
    pal.setColor( QPalette::Inactive, QPalette::Window, b);
    pal.setColor( QPalette::Disabled, QPalette::Window, b.lighter(95));

    pal.setColor( QPalette::Active, QPalette::Button, c);
    pal.setColor( QPalette::Inactive, QPalette::Button, c);
    pal.setColor( QPalette::Disabled, QPalette::Button, c.lighter(80));

    pal.setColor(QPalette::Active, QPalette::Base, c);
    pal.setColor(QPalette::Inactive, QPalette::Base, c);
    pal.setColor(QPalette::Disabled, QPalette::Base, c.lighter(80));

    if (is_llm_widget(widget)){
      const QColor llm_background = get_qcolor(INSTRUMENT_LLM_BACKGROUND_COLOR_NUM);

      pal.setColor(QPalette::Active, QPalette::Window, llm_background);
      pal.setColor(QPalette::Inactive, QPalette::Window, llm_background);
      pal.setColor(QPalette::Disabled, QPalette::Window, llm_background.lighter(95));

      pal.setColor(QPalette::Active, QPalette::Base, llm_background);
      pal.setColor(QPalette::Inactive, QPalette::Base, llm_background);
      pal.setColor(QPalette::Disabled, QPalette::Base, llm_background.lighter(80));
    }

    if (dynamic_cast<QMenu*>(widget)!=NULL)
      pal.setBrush(QPalette::Highlight, (const QBrush&)QBrush(get_qcolor(MENU_CURRENT_ENTRY_COLOR_NUM)));
    else
      pal.setBrush(QPalette::Highlight, (const QBrush&)QBrush(b.lighter(85)));

    pal.setColor(QPalette::Disabled, QPalette::Light, c.lighter(80));

    //pal.setBrush((QPalette::ColorGroup)QPalette::Button, QPalette::Highlight, (const QBrush&)QBrush(b.light(95)));
    //pal.setBrush(QPalette::Highlight, QPalette::Button, QBrush(c.light(80)));
    //pal.setBrush(QPalette::Highlight, QPalette::Base, QBrush(c.light(80)));


#if 0
    pal.setColor(QPalette::Active, QPalette::Window, c);
    pal.setColor(QPalette::Inactive, QPalette::Window, c);
    pal.setColor(QPalette::Disabled, QPalette::Window, c.lighter(80));
#endif

#if 0
    pal.setColor(QPalette::Active, QPalette::BrightText, c);
    pal.setColor(QPalette::Inactive, QPalette::BrightText, c);
    pal.setColor(QPalette::Disabled, QPalette::BrightText, c.lighter(80));
#endif

  }

  // Foreground, text, etc. (everything blackish)
  {
    QColor c = get_qcolor(TEXT_COLOR_NUM);
    //QColor black(QColor("black"));
    c.setAlpha(180);
    //black.setAlpha(108);

    pal.setColor(QPalette::Active, QPalette::WindowText, c);
    pal.setColor(QPalette::Inactive, QPalette::WindowText, c.lighter(93));
    pal.setColor(QPalette::Disabled, QPalette::WindowText, c.lighter(80));

    pal.setColor(QPalette::Active, QPalette::WindowText, c);
    pal.setColor(QPalette::Inactive, QPalette::WindowText, c.lighter(93));
    pal.setColor(QPalette::Disabled, QPalette::WindowText, c.lighter(80));

    pal.setColor(QPalette::Active, QPalette::ButtonText, c);
    pal.setColor(QPalette::Inactive, QPalette::ButtonText, c.lighter(93));
    pal.setColor(QPalette::Disabled, QPalette::ButtonText, c.lighter(80));

    pal.setColor(QPalette::Active, QPalette::ButtonText, c);
    pal.setColor(QPalette::Inactive, QPalette::ButtonText, c.lighter(93));
    pal.setColor(QPalette::Disabled, QPalette::ButtonText, c.lighter(80));

    pal.setColor(QPalette::Active, QPalette::Text, c);
    pal.setColor(QPalette::Inactive, QPalette::Text, c.lighter(90));
    pal.setColor(QPalette::Disabled, QPalette::Text, c.lighter(80));

    pal.setColor(QPalette::Active, QPalette::HighlightedText, c.lighter(100));
    pal.setColor(QPalette::Inactive, QPalette::HighlightedText, c.lighter(90));
    pal.setColor(QPalette::Disabled, QPalette::HighlightedText, c.lighter(80));

    pal.setColor(QPalette::Active, QPalette::Text, c);
    pal.setColor(QPalette::Inactive, QPalette::Text, c.lighter(90));
    pal.setColor(QPalette::Disabled, QPalette::Text, c.lighter(80));
  }
}

static QPalette sys_palette;

static void updateWidget(EditorWidget *my_widget,QWidget *widget){
  QPalette pal(widget->palette());

  updatePalette(my_widget,widget,pal);

  if(override_default_qt_colors)
    widget->setPalette(pal);
  else
    widget->setPalette(sys_palette);

  //printf("Calling update() 3\n");
  widget->update();
  
  //QFont font=QFont("Bitstream Vera Sans Mono",4);
  //widget->setFont(QApplication::font());
}

static void updateApplication(EditorWidget *my_widget,QApplication *app){
  QPalette pal(app->palette());
  updatePalette(my_widget,NULL,pal);
  app->setPalette(pal);
}

static void updateAll(EditorWidget *my_widget, QWidget *widget){
#if defined(WITH_FAUST)
  if (dynamic_cast<QsciScintilla*>(widget) != NULL)
    return;
#endif
  
  if (dynamic_cast<QTGUI*>(widget) != NULL)
    return;

  configure_note_colors();

  updateWidget(my_widget, widget);

#if 0
  if(widget->objectName () == "view"){
    widget->setStyleSheet(QString::fromUtf8("background-color: qlineargradient(spread:reflect, x1:0, y1:0, x2:0.38, y2:1, stop:0 rgba(111, 131, 111, 22), stop:1 rgba(255, 255, 255, 43));"));
  }
#endif

#if 0
  widget->setStyleSheet(QString::fromUtf8("color: qlineargradient(spread:reflect, x1:0, y1:0, x2:0.38, y2:1, stop:0 rgba(0, 3, 0, 155), stop:1 rgba(5, 5, 5, 175));"));
#endif

  const QList<QObject*> list = widget->children();
  if(list.empty()==true)
    return;

  for (int i = 0; i < list.size(); ++i) {
    QWidget *widget = dynamic_cast<QWidget*>(list.at(i));
    if(widget!=NULL)
      updateAll(my_widget,widget);
  }
}

static void updateAll(EditorWidget *my_widget){
  foreach (QWidget *widget, QApplication::allWidgets())
    updateWidget(my_widget, widget);

  //updateAll(my_widget,application->mainWidget());
  updateApplication(my_widget,application);
}

static void update_label_colors(QObject *object, QString old_color, QString new_color){
  if (object != NULL){

    QLabel *label = dynamic_cast<QLabel*>(object);

    if (label != NULL) {
      QString text = label->text();
      text = text.replace("color:" + old_color, "color:" + new_color);
      label->setText(text);
    }

    for(auto *c : object->children())
      update_label_colors(c, old_color, new_color);
    
  }
}

static inline void update_label_colors(QString new_color){
  static QString old_color("#000000");

  printf("   OLD: %s. NEW: %s\n", old_color.toUtf8().constData(), new_color.toUtf8().constData());

  if (new_color == old_color)
    return;

  foreach (QWidget *widget, QApplication::allWidgets())
    update_label_colors(widget, old_color, new_color);

  old_color = new_color;
}

void setWidgetColors(QWidget *widget){
  struct Tracker_Windows *window = root->song->tracker_windows;
  EditorWidget *my_widget = static_cast<EditorWidget*>(window->os_visual.widget);
  updateAll(my_widget,widget);
}

void setMenuColors(QWidget *widget)
{
	QPalette pal(widget->palette());

	updatePalette(NULL, widget, pal);

	widget->setPalette(pal);
	widget->update();
}

void setApplicationColors(QApplication *app){
  EditorWidget *my_widget = root==NULL ? NULL : root->song==NULL ? NULL : static_cast<EditorWidget*>(root->song->tracker_windows->os_visual.widget);

  override_default_qt_colors = SETTINGS_read_bool("override_default_qt_colors",true);

#if 1
  static bool first_run = true;
  if(first_run==true){
    sys_palette = QApplication::palette();
    SETTINGS_write_bool("override_default_qt_colors",override_default_qt_colors);
    first_run=false;
  }
#endif
  printf("here\n");
  application = app;
  if(my_widget==NULL)
    updateApplication(my_widget,app);
  else
    updateAll(my_widget);  
}


static void setColor(enum ColorNums num, const QRgb &rgb){
  R_ASSERT_RETURN_IF_FALSE(num<END_CONFIG_COLOR_NUM);

  GL_lock();{

#if USE_GTK_VISUAL
    GTK_SetColor(num,qRed(rgb),qGreen(rgb),qBlue(rgb));
#endif

    if (g_config_colors[num]==NULL)
      get_config_qcolor(num);

    g_config_colors[num]->setRgba(rgb);

    /*
    if(num==LOW_BACKGROUND_COLOR_NUM)
      system_color->setRgb(rgb);
    */
    /*
    else if(num==HIGH_BACKGROUND_COLOR_NUM)
      button_color->setRgb(rgb);
    */
  }GL_unlock();
}


void GFX_SetBrightness(struct Tracker_Windows *tvisual, float how_much){
  EditorWidget *editorwidget=(EditorWidget *)tvisual->os_visual.widget;
  if(g_is_starting_up)
    return;
  return;
#if 0
  float threshold = QColor(SETTINGS_read_string(talloc_format("color%d",15),"#d0d5d0")).valueF();
  
  for(int i=0;i<15;i++){
    QColor color = QColor(SETTINGS_read_string(talloc_format("color%d",i),"#d0d5d0"));
      
    //QColor color = editorwidget->colors[i];
    float value = color.valueF();
    if (value > threshold)
      color = color.lighter(scale(how_much, 0, 1, 0, 200));
    else
      color = color.darker(scale(how_much, 0, 1, 0, 200));

    if (i!=11)
      setColor((enum ColorNums)i, color.rgba());
    printf("value for %d: %f\n",i,value);
    //color.setLightntess(lightness
  }
#else
  
  how_much = scale(how_much,0,1,-1,1);

  for(int i=0;i<16;i++){
    QColor color = QColor(SETTINGS_read_string(talloc_format("color%d",i),"#d0d5d0"));

    float h,s,v,a;
    color.getHsvF(&h,&s,&v,&a);

    float value = R_BOUNDARIES(0,v+how_much,1);
    color.setHsvF(h, s, value, a);
    
    //QColor color = editorwidget->colors[i];
    setColor((enum ColorNums)i, color.rgba());
    
    printf("value for %d: %f. s: %f, how_much: %f\n",i,value,s,how_much);
    //color.setLightntess(lightness
  }
#endif
  
  updateAll(editorwidget);
  tvisual->must_redraw = true;
}

void GFX_reload_qt_stylesheets(bool only_for_testing)
{
	int darker = 150; // Push buttons are painted in a gradient color, which makes them a little bit lighter than the background-color overall. We compensate for this by darkening the background color a little bit.

	// qApp->setStyleSheet is really slow.
	// Check if we really need to call it.

	static QString cached_buttons_text;
	static QString cached_buttons;
	static QString cached_buttons_pressed;
	static QString cached_high_background;
	static QString cached_low_background;
	static QString cached_label;
  
	QString buttons_text = get_qcolor(BUTTONS_TEXT_COLOR_NUM).name(QColor::HexArgb);
	QString buttons = get_qcolor(BUTTONS_COLOR_NUM).name(QColor::HexArgb);
	QString buttons_pressed = get_qcolor(BUTTONS_PRESSED_COLOR_NUM).name(QColor::HexArgb);
	QString high_background = get_qcolor(HIGH_BACKGROUND_COLOR_NUM).name(QColor::HexArgb);
	QString low_background = get_qcolor(LOW_BACKGROUND_COLOR_NUM).name(QColor::HexArgb);
	QString label = get_qcolor(LABEL_COLOR_NUM).name(QColor::HexArgb);

	const bool high_background_has_changed = cached_high_background != high_background;
	const bool low_background_has_changed = cached_low_background != low_background;
	const bool stylesheets_have_changed =
		cached_buttons_text != buttons_text
		|| cached_buttons != buttons
		|| cached_buttons_pressed != buttons_pressed
		|| high_background_has_changed
		|| low_background_has_changed
		|| cached_label != label;

	QString pushbutton_sheet = "QPushButton{"
		"  color: " + get_qcolor(BUTTONS_TEXT_COLOR_NUM).name(QColor::HexArgb) + ";" +
		"  background-color: " + get_qcolor(BUTTONS_COLOR_NUM).darker(darker).name(QColor::HexArgb) + ";" +
		"}" +
		"QPushButton:pressed{ background-color: " + get_qcolor(BUTTONS_PRESSED_COLOR_NUM).darker(darker).name(QColor::HexArgb) + ";}" +
		"QPushButton:disabled{ background-color: " + mix_colors(QColor("#808080"), get_qcolor(BUTTONS_PRESSED_COLOR_NUM).darker(darker), 0.5).name(QColor::HexArgb) + ";}" +
		"QPushButton:hover{ background-color: " + get_qcolor(BUTTONS_COLOR_NUM).lighter(100).name(QColor::HexArgb) + ";}";

	QString splitter_sheet = "QSplitter::handle{background-color: " + get_qcolor(HIGH_BACKGROUND_COLOR_NUM).darker(110).name(QColor::HexArgb) + ";}";

	QString tabwidget_sheet = "QTabWidget::pane { border: 0; background: " + get_qcolor(LOW_BACKGROUND_COLOR_NUM).name(QColor::HexArgb) + "}";

	QString label_sheet = "QLabel { color: " + get_qcolor(LABEL_COLOR_NUM).name(QColor::HexArgb) + "}";

	QString instrument_arrow_sheet =
		"QLabel#browserArrow, QLabel#controlsArrow, QLabel#arrow2, QLabel#arrow3, QLabel#arrow7, QLabel#mixerstripArrow {"
		" color: #ff686e54; border: 1px solid #ff686e54; border-radius: 3px; }"
		"QLabel#arrow4, QLabel#arrow5, QLabel#arrow6, QLabel#arrow8, QLabel#arrow9, QLabel#arrow10 {"
		" color: #ff686e54; }"
		"QLabel#browserArrow:disabled, QLabel#controlsArrow:disabled, QLabel#arrow2:disabled,"
		"QLabel#arrow3:disabled, QLabel#arrow7:disabled, QLabel#mixerstripArrow:disabled,"
		"QLabel#arrow4:disabled, QLabel#arrow5:disabled,"
		"QLabel#arrow6:disabled, QLabel#arrow8:disabled, QLabel#arrow9:disabled, QLabel#arrow10:disabled {"
		" color: #ff6a6864; border-color: #ff6a6864; }";

	static bool s_has_applied_initial_stylesheet = false;
	static bool s_has_called_with_testing = false;
	bool show_progress = true;

	if (only_for_testing == false)
	{
		if (s_has_applied_initial_stylesheet == false)
		{
			s_has_applied_initial_stylesheet = true;
			s_has_called_with_testing = false;
			show_progress = false;
		}
		else
		{
			// Only apply the application stylesheet if the realtime preview
			// has left widget-level stylesheets behind, or if a color used by
			// the stylesheets has actually changed.
			if (s_has_called_with_testing == false && stylesheets_have_changed == false)
				return;

			s_has_called_with_testing = false;
		}
	}
	else
	{
		if (stylesheets_have_changed == false)
			return;

		s_has_called_with_testing = true;
	}

	cached_buttons_text = buttons_text;
	cached_buttons = buttons;
	cached_buttons_pressed = buttons_pressed;
	cached_high_background = high_background;
	cached_low_background = low_background;
	cached_label = label;

	if (only_for_testing == false)
	{
		QString full_sheet = pushbutton_sheet + splitter_sheet + tabwidget_sheet + label_sheet + instrument_arrow_sheet
			+ DISK_file_to_qstring(OS_get_full_program_file_path("stylesheet.css"));

		if (show_progress)
			GFX_OpenProgress("Applying stylesheet colors...");
		//QThread::msleep(2000);
		qApp->setStyleSheet(full_sheet);
		//QThread::msleep(5000);
		if (show_progress)
			GFX_CloseProgress();

		// Setting the app stylesheet replaces the application palette with
		// one where the Disabled group is identical to the Active group, so
		// widgets created after this would not look different when disabled.
		// Re-apply the palette to restore the distinct Disabled colors.
		if (application != NULL)
			updateApplication(NULL, application);

		return;
	}

	foreach(QWidget *widget, QApplication::allWidgets())
	{
		if (QPushButton *w = qobject_cast<QPushButton*>(widget)) // [NO_IF_=_WARNING]
		{
			if (w->isVisible())
				w->setStyleSheet(pushbutton_sheet);
		}
		else if (QSplitter *w = qobject_cast<QSplitter*>(widget)) // [NO_IF_=_WARNING]
		{
			if (high_background_has_changed && w->isVisible())
				w->setStyleSheet(splitter_sheet);
		}
		else if (QTabWidget *w = qobject_cast<QTabWidget*>(widget)) // [NO_IF_=_WARNING]
		{
			if (low_background_has_changed && w->isVisible())
				w->setStyleSheet(tabwidget_sheet);
		}
		else if (QLabel *w = qobject_cast<QLabel*>(widget)) // [NO_IF_=_WARNING]
		{
			if (w->isVisible())
				w->setStyleSheet(label_sheet + instrument_arrow_sheet);
		}
	}
}

void testColorInRealtime(enum ColorNums num, QColor color)
{
  R_ASSERT_RETURN_IF_FALSE(num<END_CONFIG_COLOR_NUM);

  //printf("  alpha2: %d\n",color.alpha());
  
  struct Tracker_Windows *window = root->song->tracker_windows;
  EditorWidget *my_widget=(EditorWidget *)window->os_visual.widget;

  setColor(num,color.rgba());

  if (num==MIXER_BACKGROUND_COLOR_NUM) {
    
    get_scene(g_mixer_widget)->setBackgroundBrush(color);
  
  } else {
    
    if (num==ALTERNATIVE_LABEL_COLOR_NUM)
      update_label_colors(color.name(QColor::HexArgb));
    else
      updateAll(my_widget);

    //if (num==HIGH_BACKGROUND_COLOR_NUM || num==LOW_BACKGROUND_COLOR_NUM || num==BUTTONS_COLOR_NUM || num==BUTTONS_PRESSED_COLOR_NUM || num==BUTTONS_TEXT_COLOR_NUM || num==LABEL_COLOR_NUM){
    //  GFX_reload_qt_stylesheets(true);
    //}

    GFX_update_current_instrument_widget();

    window->must_redraw = true;
  }
}

#include "Qt_Main_proc.h"

// Workaround, expose events are not sent when the qcolor dialog blocks it. Only necessary when using the GTK visual.
// Qt only calls qapplication->processEvents() (somehow), and not gtk_main_iteration_do(), so we do that manually here.
class Scoped_GTK_EventHandler_Timer : public QTimer{
  Q_OBJECT

public:
  Scoped_GTK_EventHandler_Timer(){
#if USE_GTK_VISUAL
    connect( this, SIGNAL(timeout()), this, SLOT(call_GTK_HandleEvents()));
    start( 10, FALSE );
#endif
  }
public slots:
  void call_GTK_HandleEvents(){
#if USE_GTK_VISUAL
    GTK_HandleEvents();
    //Qt_EventHandler();
#endif
  }
};

#include "mQt_colors.cpp"

//////////////////////////
// Color configurations //
//////////////////////////

namespace
{
static const char *get_color_snapshot_key(enum ColorNums colornum)
{
	const char *config_name = get_color_config(colornum).config_name;

	if (config_name == NULL || config_name[0] == '\0')
		return NULL;

	return talloc_format("color_%s", config_name);
}

// Colors added after snapshots started storing colors by name (see below) don't exist in
// legacy snapshots, so they are deferred (skipped) when reproducing the legacy enum order.
static int get_legacy_color_pass(enum ColorNums colornum)
{
	if (colornum == MENU_BACKGROUND_COLOR_NUM)
		return 1; // Was appended at the end back then.

	if (colornum == MENU_ENTRY_BACKGROUND_COLOR_NUM)
		return 2; // Added later, so it comes after MENU_BACKGROUND_COLOR_NUM.

	if (colornum == MENU_CURRENT_ENTRY_COLOR_NUM)
		return 2; // Added later, comes after MENU_ENTRY_BACKGROUND_COLOR_NUM.

	if (colornum == MENU_SEARCH_COLOR_NUM)
		return 2; // Added later, comes after MENU_CURRENT_ENTRY_COLOR_NUM.

	if (colornum == POLYPHONIC_INPUT_COLOR_NUM)
		return 2; // Added later, comes after all legacy colors.

	if (colornum == EDIT_MODE_COLOR_NUM)
		return 2; // Added later, comes after all legacy colors.

	if (colornum == INSTRUMENT_LLM_BACKGROUND_COLOR_NUM)
		return 3; // Added later, must not shift the legacy enum order.

	return 0;
}

// Snapshots written before colors were stored by name (Radium 8.1.54 and earlier) store colors
// by enum value. Colors added after that have been moved into the middle of the enum, but they
// sat at the end back then, so walking the current enum with those colors deferred to the end
// reproduces the old enum order.
static enum ColorNums get_colornum_from_legacy_color_num(int legacy_num)
{
	int num = -1;

	for(int pass = 0 ; pass < 3 ; pass++)
	{
		for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
		{
			if (get_legacy_color_pass((enum ColorNums)i) != pass)
				continue;

			num++;

			if (num == legacy_num)
				return (enum ColorNums)i;
		}
	}

	return ILLEGAL_COLOR_NUM;
}

struct ColorConfigSnapshot
{
	QString name;
	
	QVector<QColor> colors;
	float instrument_brightness;
	float instrument_saturation;
	float instrument_brightness_in_editor;
	float instrument_saturation_in_editor;
	float block_brightness;
	float block_saturation;
	float amount_of_gradient;

	// True when the configuration has been changed in memory and must be written
	// to disk. Cleared after the file has been successfully written.
	bool is_dirty = false;

	// True when only colors/sliders that differ from the shipped default are stored.
	// The "Default" configuration uses this format, so that changed shipped defaults
	// are used for every color the user hasn't changed.
	bool is_delta = false;

	// True when the file contains the corresponding slider value. Used by delta
	// snapshots, where an absent slider means "use the shipped default".
	bool has_instrument_brightness = false;
	bool has_instrument_saturation = false;
	bool has_instrument_brightness_in_editor = false;
	bool has_instrument_saturation_in_editor = false;
	bool has_block_brightness = false;
	bool has_block_saturation = false;
	bool has_amount_of_gradient = false;

	ColorConfigSnapshot(void)
		: instrument_brightness(-1.0f)
		, instrument_saturation(-1.0f)
		, instrument_brightness_in_editor(-1.0f)
		, instrument_saturation_in_editor(-1.0f)
		, block_brightness(-1.0f)
		, block_saturation(-1.0f)
		, amount_of_gradient(-1.0f)
	{
	}

	ColorConfigSnapshot(const hash_t *state)
		: ColorConfigSnapshot()
	{
		if (state == NULL)
			return;

		if (HASH_has_key(state, "name"))
			name = HASH_get_qstring(state, "name");

		colors = QVector<QColor>(END_CONFIG_COLOR_NUM);

		// A delta file written by a newer Radium cannot be interpreted here.
		// Leave the slider values at the "use program default" sentinel and
		// let the normal missing-color handling fall back to the defaults.
		if (HASH_has_key(state, "is_delta") && HASH_get_bool(state, "is_delta"))
			return;

		bool found_color_with_name_key = false;

		for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
		{
			const char *key = get_color_snapshot_key((enum ColorNums)i);

			if (key != NULL && HASH_has_key(state, key))
			{
				const char *val = HASH_get_chars(state, key);
				if (val != NULL && val[0] != '\0')
				{
					colors[i] = QColor(val);
					found_color_with_name_key = true;
				}
			}
		}

		if (found_color_with_name_key == false)
		{
			// Snapshot written before colors were stored by name (Radium 8.1.54 and earlier).
			for(int legacy_num = 1 ; legacy_num < END_CONFIG_COLOR_NUM ; legacy_num++)
			{
				const char *key = talloc_format("color_%d", legacy_num);

				if (HASH_has_key(state, key))
				{
					const char *val = HASH_get_chars(state, key);
					if (val != NULL && val[0] != '\0')
					{
						enum ColorNums colornum = get_colornum_from_legacy_color_num(legacy_num);

						if (colornum != ILLEGAL_COLOR_NUM)
							colors[colornum] = QColor(val);
					}
				}
			}
		}

		is_delta = HASH_has_key(state, "is_delta") && HASH_get_bool(state, "is_delta");

		has_instrument_brightness = HASH_has_key(state, "instrument_brightness");
		if (has_instrument_brightness)
			instrument_brightness = HASH_get_float(state, "instrument_brightness");

		has_instrument_saturation = HASH_has_key(state, "instrument_saturation");
		if (has_instrument_saturation)
			instrument_saturation = HASH_get_float(state, "instrument_saturation");

		has_instrument_brightness_in_editor = HASH_has_key(state, "instrument_brightness_in_editor");
		if (has_instrument_brightness_in_editor)
			instrument_brightness_in_editor = HASH_get_float(state, "instrument_brightness_in_editor");

		has_instrument_saturation_in_editor = HASH_has_key(state, "instrument_saturation_in_editor");
		if (has_instrument_saturation_in_editor)
			instrument_saturation_in_editor = HASH_get_float(state, "instrument_saturation_in_editor");

		has_block_brightness = HASH_has_key(state, "block_brightness");
		if (has_block_brightness)
			block_brightness = HASH_get_float(state, "block_brightness");

		has_block_saturation = HASH_has_key(state, "block_saturation");
		if (has_block_saturation)
			block_saturation = HASH_get_float(state, "block_saturation");

		has_amount_of_gradient = HASH_has_key(state, "amount_of_gradient");
		if (has_amount_of_gradient)
			amount_of_gradient = HASH_get_float(state, "amount_of_gradient");
	}


	ColorConfigSnapshot(disk_t *file)
		: ColorConfigSnapshot(HASH_load(file))
	{
	}

	ColorConfigSnapshot(filepath_t wfilename)
	{
		disk_t *file = DISK_open_for_reading(wfilename);

		if (file != NULL)
		{
			*this = ColorConfigSnapshot(file);
			DISK_close_and_delete(file);
		}
		else
		{
			*this = ColorConfigSnapshot();
		}
	}
	
	hash_t *getState(const ColorConfigSnapshot *program_default) const
	{
		hash_t *hash = HASH_create(END_CONFIG_COLOR_NUM + 9);

		HASH_put_qstring(hash, "name", name);
		HASH_put_bool(hash, "is_delta", is_delta);

		for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
		{
			if (i >= colors.size() || colors[i].isValid() == false)
				continue;

			// Delta snapshots only store colors that differ from the shipped default.
			if (is_delta
			    && program_default != NULL
			    && i < program_default->colors.size()
			    && program_default->colors[i].isValid()
			    && colors[i].rgba() == program_default->colors[i].rgba())
				continue;

			const char *key = get_color_snapshot_key((enum ColorNums)i);

			if (key != NULL)
				HASH_put_chars(hash, key, colors[i].name(QColor::HexArgb).toUtf8().constData());
		}

		// Delta snapshots only store slider values that differ from the shipped default.
		if (!is_delta || program_default == NULL || !program_default->has_instrument_brightness || !equal_floats(instrument_brightness, program_default->instrument_brightness))
			HASH_put_float(hash, "instrument_brightness", instrument_brightness);

		if (!is_delta || program_default == NULL || !program_default->has_instrument_saturation || !equal_floats(instrument_saturation, program_default->instrument_saturation))
			HASH_put_float(hash, "instrument_saturation", instrument_saturation);

		if (!is_delta || program_default == NULL || !program_default->has_instrument_brightness_in_editor || !equal_floats(instrument_brightness_in_editor, program_default->instrument_brightness_in_editor))
			HASH_put_float(hash, "instrument_brightness_in_editor", instrument_brightness_in_editor);

		if (!is_delta || program_default == NULL || !program_default->has_instrument_saturation_in_editor || !equal_floats(instrument_saturation_in_editor, program_default->instrument_saturation_in_editor))
			HASH_put_float(hash, "instrument_saturation_in_editor", instrument_saturation_in_editor);

		if (!is_delta || program_default == NULL || !program_default->has_block_brightness || !equal_floats(block_brightness, program_default->block_brightness))
			HASH_put_float(hash, "block_brightness", block_brightness);

		if (!is_delta || program_default == NULL || !program_default->has_block_saturation || !equal_floats(block_saturation, program_default->block_saturation))
			HASH_put_float(hash, "block_saturation", block_saturation);

		if (!is_delta || program_default == NULL || !program_default->has_amount_of_gradient || !equal_floats(amount_of_gradient, program_default->amount_of_gradient))
			HASH_put_float(hash, "amount_of_gradient", amount_of_gradient);

		return hash;
	}

	// Identifies the colors and the slider values in a configuration. Used to detect
	// whether the user has modified a configuration that was installed by the program.
	QString getSignature(void) const
	{
		QByteArray data;

		for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
		{
			if (i < colors.size() && colors[i].isValid())
				data += colors[i].name(QColor::HexArgb).toUtf8();

			data += ';';
		}

		data += QByteArray::number((double)instrument_brightness, 'g', 16) + ';';
		data += QByteArray::number((double)instrument_saturation, 'g', 16) + ';';
		data += QByteArray::number((double)instrument_brightness_in_editor, 'g', 16) + ';';
		data += QByteArray::number((double)instrument_saturation_in_editor, 'g', 16) + ';';
		data += QByteArray::number((double)block_brightness, 'g', 16) + ';';
		data += QByteArray::number((double)block_saturation, 'g', 16) + ';';
		data += QByteArray::number((double)amount_of_gradient, 'g', 16);

		return QString::fromLatin1(QCryptographicHash::hash(data, QCryptographicHash::Sha1).toHex());
	}

	bool saveState(disk_t *disk, const ColorConfigSnapshot *program_default)
	{
		hash_t *state = getState(program_default);

		if (HASH_save(state, disk) == false)
		{
			showAsyncMessage("Failed to save color configuration");
			return false;
		}

		return true;
	}

	// Returns true if the file was successfully written.
	bool saveState(filepath_t wfilename, const ColorConfigSnapshot *program_default)
	{
		disk_t *file = DISK_open_for_writing(wfilename);

		if (file == NULL)
		{
			showAsyncMessage("Failed to open file for writing color configuration");
			return false;
		}

		bool ret = saveState(file, program_default);

		if (DISK_close_and_delete(file) == false)
			ret = false;

		return ret;
	}
};
} // anon. namespace

static QMap<QString, ColorConfigSnapshot> g_color_configurations;
static QString g_current_configuration_name;
static bool g_color_configurations_initialized = false;

// Also set in bin/config.
#define RADIUM_COLOR_VERSION "8.2.52"

static ColorConfigSnapshot g_program_default_configuration;
static bool g_active_configuration_loaded = false;

static filepath_t get_configuration_filename(const QString &name){
  return appendFilePaths(getConfigPath(),
                         getPath(qUtf8Printable(QString("color_configuration_")
                                                + legalizeFilename(qUtf8Printable(name)))));
}

// Installs a color configuration that ships with the program into the user's
// configuration directory. If overwrite is false, it's only installed if the
// user doesn't already have a configuration with that name.
static void install_shipped_color_configuration(const char *shipped_name, const char *dest_name, bool overwrite)
{
  filepath_t dest_filename = get_configuration_filename(dest_name);

  if (overwrite==false && DISK_file_exists(dest_filename))
    return;

  filepath_t shipped_filename = OS_get_full_program_file_path(shipped_name);

  if (DISK_file_exists(shipped_filename)==false)
    return;

  ColorConfigSnapshot snap(shipped_filename);
  snap.name = dest_name;
  snap.saveState(dest_filename, &g_program_default_configuration);
}

static void ensure_color_configurations_initialized(void)
{
  if (g_color_configurations_initialized == false)
  {
    install_shipped_color_configuration("color_configuration_Old", "Old", false);
    install_shipped_color_configuration("color_configuration_Default", "Default", false);

    QDir dir(QString::fromStdWString((getConfigPath()).id));
    QStringList filters;
    filters << "color_configuration_*";
    QStringList files = dir.entryList(filters, QDir::Files, QDir::Name);

    if (files.isEmpty())
    {
      ColorConfigSnapshot snap;
      snap.name = "Default";
      snap.colors = QVector<QColor>(END_CONFIG_COLOR_NUM);
			snap.is_dirty = true; // No file on disk yet.
      g_color_configurations[snap.name] = snap;
      g_current_configuration_name = snap.name;
    }
    else
    {
      for(const QString &filename : files)
      {
        filepath_t wfilename = make_filepath(STRING_create(dir.absoluteFilePath(filename)));
        ColorConfigSnapshot snap(wfilename);

        if (snap.name.isEmpty())
        {
          R_ASSERT_NON_RELEASE(false);
          snap.name = filename.mid(strlen("color_configuration_"));
        }
        else
        {
          QString expected_filename = QString("color_configuration_") + legalizeFilename(qUtf8Printable(snap.name));

          if (filename != expected_filename)
            continue;
        }

        g_color_configurations[snap.name] = snap;
      }

      if (g_color_configurations.contains("Default"))
        g_current_configuration_name = "Default";
      else
        g_current_configuration_name = g_color_configurations.begin().key();
    }

    {
      const char *saved = SETTINGS_read_string("current_color_configuration", "");
      if (saved[0] != '\0' && g_color_configurations.contains(saved))
        g_current_configuration_name = saved;
    }

    g_color_configurations_initialized = true;
  }
}

static void load_program_default_configuration(void)
{
  filepath_t filename = OS_get_full_program_file_path("color_configuration_Default");
  ColorConfigSnapshot snap(filename);

  if (snap.colors.size()==0){
    if (g_color_configurations.contains("Default"))
      snap = g_color_configurations["Default"];
    snap.name = "Default";
  }

  g_program_default_configuration = snap;
}

static bool snapshots_are_equal(const ColorConfigSnapshot &a, const ColorConfigSnapshot &b);

// Saves the current editor colors into the configuration named "name" in memory.
// Does nothing if the configuration already contains those values.
static void save_current_to_configuration(const QString &name)
{
	ColorConfigSnapshot state;
	state.name = name;
	state.colors.resize(END_CONFIG_COLOR_NUM);

	// The "Default" configuration only stores colors/sliders that differ from the
	// shipped default. Other configurations are full snapshots.
	state.is_delta = (name == "Default");

	for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
	{
		if (g_config_colors[i] != NULL)
			state.colors[i] = *g_config_colors[i];
		else if (g_program_default_configuration.colors.size() > i && g_program_default_configuration.colors[i].isValid())
			state.colors[i] = g_program_default_configuration.colors[i];
	}

	state.instrument_brightness = getInstrumentBrightness();
	state.instrument_saturation = getInstrumentSaturation();
	state.instrument_brightness_in_editor = getInstrumentBrightnessInEditor();
	state.instrument_saturation_in_editor = getInstrumentSaturationInEditor();
	state.block_brightness = getBlockBrightness();
	state.block_saturation = getBlockSaturation();
	state.amount_of_gradient = getAmountOfGradient();

	// The in-memory snapshot always has complete values, even when only the
	// differences are written to disk.
	state.has_instrument_brightness = true;
	state.has_instrument_saturation = true;
	state.has_instrument_brightness_in_editor = true;
	state.has_instrument_saturation_in_editor = true;
	state.has_block_brightness = true;
	state.has_block_saturation = true;
	state.has_amount_of_gradient = true;

	QMap<QString, ColorConfigSnapshot>::iterator it = g_color_configurations.find(name);

	if (it == g_color_configurations.end())
	{
		state.is_dirty = true;
		g_color_configurations[name] = state;
	}
	else if (snapshots_are_equal(it.value(), state) == false)
	{
		state.is_dirty = true;
		it.value() = state;
	}

	// If the contents are equal, the existing entry is kept as-is, including a
	// possible pending dirty flag.
}

static void write_current_configuration_name_to_settings(void)
{
  SETTINGS_write_string("current_color_configuration", g_current_configuration_name.toUtf8().constData());
}

static void load_configuration(const QString &name)
{
  clear_config_colors();

  // Start with the program default palette, then overlay the selected configuration.
  // This way, colors missing from older configurations still get a value.
  for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
    if (g_program_default_configuration.colors.size() > i && g_program_default_configuration.colors[i].isValid())
      g_config_colors[i] = new QColor(g_program_default_configuration.colors[i]);

  setInstrumentBrightness(g_program_default_configuration.instrument_brightness);
  setInstrumentSaturation(g_program_default_configuration.instrument_saturation);
  setInstrumentBrightnessInEditor(g_program_default_configuration.instrument_brightness_in_editor);
  setInstrumentSaturationInEditor(g_program_default_configuration.instrument_saturation_in_editor);
  setBlockBrightness(g_program_default_configuration.block_brightness);
  setBlockSaturation(g_program_default_configuration.block_saturation);
  setAmountOfGradient(g_program_default_configuration.amount_of_gradient);

  if (g_color_configurations.contains(name))
  {
    const ColorConfigSnapshot &src = g_color_configurations[name];

    for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
    {
      if (i < src.colors.size() && src.colors[i].isValid())
      {
        if (g_config_colors[i] == NULL)
          g_config_colors[i] = new QColor(src.colors[i]);
        else
          *g_config_colors[i] = src.colors[i];
      }
    }

    if (src.has_instrument_brightness)
      setInstrumentBrightness(src.instrument_brightness);
    if (src.has_instrument_saturation)
      setInstrumentSaturation(src.instrument_saturation);
    if (src.has_instrument_brightness_in_editor)
      setInstrumentBrightnessInEditor(src.instrument_brightness_in_editor);
    if (src.has_instrument_saturation_in_editor)
      setInstrumentSaturationInEditor(src.instrument_saturation_in_editor);
    if (src.has_block_brightness)
      setBlockBrightness(src.block_brightness);
    if (src.has_block_saturation)
      setBlockSaturation(src.block_saturation);
    if (src.has_amount_of_gradient)
      setAmountOfGradient(src.amount_of_gradient);
  }
}

// Values that these colors have had in previous shipped color_configuration_Default
// files. Used only when converting an old full "Default" snapshot to a delta snapshot.
// Do not add new values here; this list only covers the period before the delta format.
static const struct { enum ColorNums colornum; const char *color; } g_old_default_colors[] = {
  {CHECK_BOX_UNSELECTED_COLOR_NUM, "#ff2f473a"},
  {CHECK_BOX_UNSELECTED_COLOR_NUM, "#ff2e4337"},

  {VELOCITY1_COLOR_NUM, "#ff1b080c"},
  {VELOCITY1_COLOR_NUM, "#ff5a3734"},
  {VELOCITY1_COLOR_NUM, "#ff3b3c53"},

  {VELOCITY2_COLOR_NUM, "#ff6b88b4"},
  {VELOCITY2_COLOR_NUM, "#ff919eb4"},

  {HIGH_BACKGROUND_COLOR_NUM, "#ff323c3f"},
  {HIGH_BACKGROUND_COLOR_NUM, "#ff212828"},

  {HIGH_EDITOR_BACKGROUND_COLOR_NUM, "#ff415349"},
  {HIGH_EDITOR_BACKGROUND_COLOR_NUM, "#ff495351"},
  {HIGH_EDITOR_BACKGROUND_COLOR_NUM, "#ff455350"},

  {LOW_BACKGROUND_COLOR_NUM, "#ff495259"},
  {LOW_BACKGROUND_COLOR_NUM, "#ff394951"},

  {LOW_EDITOR_BACKGROUND_COLOR_NUM, "#ff575b5d"},
  {LOW_EDITOR_BACKGROUND_COLOR_NUM, "#ff465155"},

  {MENU_BACKGROUND_COLOR_NUM, "#ff3c4c50"},
  {MENU_BACKGROUND_COLOR_NUM, "#ff0d2542"},
  {MENU_BACKGROUND_COLOR_NUM, "#ff153d6b"},

  {MENU_ENTRY_BACKGROUND_COLOR_NUM, "#ff3f5054"},
  {MENU_ENTRY_BACKGROUND_COLOR_NUM, "#ff102f53"},
  {MENU_ENTRY_BACKGROUND_COLOR_NUM, "#ff153d6b"},

  {MIXER_BACKGROUND_COLOR_NUM, "#ff4f575d"},
  {MIXER_BACKGROUND_COLOR_NUM, "#ff46575b"},

  {POLYPHONIC_INPUT_COLOR_NUM, "#ffb35a00"},
  {POLYPHONIC_INPUT_COLOR_NUM, "#ff023512"},

  {SEQTRACKS_BACKGROUND_COLOR_NUM, "#ff3a4844"},
  {SEQTRACKS_BACKGROUND_COLOR_NUM, "#ff2c3c3f"},

  {SOUNDFILE_COLOR_NUM, "#ff0000a7"},
  {SOUNDFILE_COLOR_NUM, "#fffff705"},
};

static bool is_old_default_color(enum ColorNums colornum, const QColor &color)
{
  for(auto &old : g_old_default_colors)
    if (old.colornum == colornum && color.rgba() == QColor(old.color).rgba())
      return true;

  return false;
}

static bool color_equals_program_default(enum ColorNums colornum, const QColor &color)
{
  if (g_program_default_configuration.colors.size() <= (int)colornum)
    return false;

  const QColor &default_color = g_program_default_configuration.colors[colornum];

  return default_color.isValid() && color.rgba() == default_color.rgba();
}

// Converts an old full "Default" snapshot to a delta snapshot that only stores
// the colors/sliders the user has actually changed. Colors that match the current
// or a previous shipped default are dropped, so they follow future default changes.
static void convert_default_configuration_to_overrides(void)
{
  if (g_color_configurations.contains("Default")==false)
    return;

  ColorConfigSnapshot &snapshot = g_color_configurations["Default"];

  if (snapshot.is_delta)
    return;

  for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
  {
    if (i >= snapshot.colors.size() || snapshot.colors[i].isValid()==false)
      continue;

    if (color_equals_program_default((enum ColorNums)i, snapshot.colors[i])
        || is_old_default_color((enum ColorNums)i, snapshot.colors[i]))
      snapshot.colors[i] = QColor();
  }

  snapshot.is_delta = true;
  snapshot.is_dirty = true; // The file must be written as a delta even if no color changed.

  if (snapshot.saveState(get_configuration_filename("Default"), &g_program_default_configuration))
    snapshot.is_dirty = false;
}

// Fills colors/sliders that a delta snapshot doesn't store with the shipped default,
// turning it into a complete snapshot. Used when a configuration is copied, renamed,
// or stored as "Old" during a version migration.
static void materialize_color_configuration(ColorConfigSnapshot &snapshot)
{
  if (snapshot.colors.size() < END_CONFIG_COLOR_NUM)
    snapshot.colors.resize(END_CONFIG_COLOR_NUM);

  for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
    if (snapshot.colors[i].isValid()==false
        && g_program_default_configuration.colors.size() > i
        && g_program_default_configuration.colors[i].isValid())
      snapshot.colors[i] = g_program_default_configuration.colors[i];

  if (snapshot.has_instrument_brightness==false){
    snapshot.instrument_brightness = g_program_default_configuration.instrument_brightness;
    snapshot.has_instrument_brightness = true;
  }

  if (snapshot.has_instrument_saturation==false){
    snapshot.instrument_saturation = g_program_default_configuration.instrument_saturation;
    snapshot.has_instrument_saturation = true;
  }

  if (snapshot.has_instrument_brightness_in_editor==false){
    snapshot.instrument_brightness_in_editor = g_program_default_configuration.instrument_brightness_in_editor;
    snapshot.has_instrument_brightness_in_editor = true;
  }

  if (snapshot.has_instrument_saturation_in_editor==false){
    snapshot.instrument_saturation_in_editor = g_program_default_configuration.instrument_saturation_in_editor;
    snapshot.has_instrument_saturation_in_editor = true;
  }

  if (snapshot.has_block_brightness==false){
    snapshot.block_brightness = g_program_default_configuration.block_brightness;
    snapshot.has_block_brightness = true;
  }

  if (snapshot.has_block_saturation==false){
    snapshot.block_saturation = g_program_default_configuration.block_saturation;
    snapshot.has_block_saturation = true;
  }

  if (snapshot.has_amount_of_gradient==false){
    snapshot.amount_of_gradient = g_program_default_configuration.amount_of_gradient;
    snapshot.has_amount_of_gradient = true;
  }

  snapshot.is_delta = false;
}

static void ensure_active_configuration_loaded(void)
{
  if (g_active_configuration_loaded)
    return;

  g_active_configuration_loaded = true;

  ensure_color_configurations_initialized();
  load_program_default_configuration();
  convert_default_configuration_to_overrides();
  load_configuration(g_current_configuration_name);
}

// Reads a value from a legacy ~/.radium/colors file.
static QHash<QString, QString> read_legacy_colors_file(void)
{
  QHash<QString, QString> ret;

  filepath_t filename = appendFilePaths(getConfigPath(), getPath("colors"));

  if (DISK_file_exists(filename)==false)
    return ret;

  QString content = DISK_file_to_qstring(filename);

  for(QString line : content.split('\n')){
    line = line.trimmed();
    if (line.isEmpty() || line.startsWith('#'))
      continue;
    int pos = line.indexOf('=');
    if (pos < 0)
      continue;
    ret[line.left(pos).trimmed()] = line.mid(pos+1).trimmed();
  }

  return ret;
}

static bool snapshots_are_equal(const ColorConfigSnapshot &a, const ColorConfigSnapshot &b)
{
  if (a.colors.size() != b.colors.size())
    return false;

  for(int i=0 ; i<a.colors.size() ; i++)
    if (a.colors[i] != b.colors[i])
      return false;

  return equal_floats(a.instrument_brightness, b.instrument_brightness)
    && equal_floats(a.instrument_saturation, b.instrument_saturation)
    && equal_floats(a.instrument_brightness_in_editor, b.instrument_brightness_in_editor)
    && equal_floats(a.instrument_saturation_in_editor, b.instrument_saturation_in_editor)
    && equal_floats(a.block_brightness, b.block_brightness)
    && equal_floats(a.block_saturation, b.block_saturation)
    && equal_floats(a.amount_of_gradient, b.amount_of_gradient);
}

// The signature stored in the settings identifies the shipped default palette that
// the user's "Default" configuration is based on. It's written when the default is
// installed or first seen.
static QString get_installed_default_color_signature(void)
{
  return SETTINGS_read_string("installed_default_color_signature", "");
}

static void write_installed_default_color_signature(void)
{
  if (g_program_default_configuration.colors.size()==0)
    return;

  const QString signature = g_program_default_configuration.getSignature();

  if (signature != get_installed_default_color_signature())
    SETTINGS_write_string("installed_default_color_signature", signature);
}

// The shipped default palette can change without RADIUM_COLOR_VERSION being bumped
// (e.g. for minor color adjustments). Replace the user's "Default" configuration in
// that case, but only if it hasn't been modified since it was installed. If the user
// has changed any color or slider, the configuration is left alone.
static void refresh_unmodified_default_configuration(void)
{
  if (g_program_default_configuration.colors.size()==0)
    return;

  if (g_color_configurations.contains("Default")==false)
    return;

  // Delta configurations store only user overrides. Shipped defaults are applied
  // automatically, so there is nothing to replace.
  if (g_color_configurations["Default"].is_delta)
    return;

  const QString shipped_signature = g_program_default_configuration.getSignature();
  const QString user_signature = g_color_configurations["Default"].getSignature();

  if (user_signature == shipped_signature)
    return; // Already up to date.

  const QString installed_signature = get_installed_default_color_signature();

  if (installed_signature.isEmpty() || user_signature != installed_signature)
    return; // The user has modified the configuration. Leave it alone.

  install_shipped_color_configuration("color_configuration_Default", "Default", true);

  ColorConfigSnapshot snap(get_configuration_filename("Default"));
  if (snap.colors.size() > 0){
    snap.name = "Default";
    g_color_configurations["Default"] = snap;
  }
}

// The default menu colors have changed. Update the "Default" configuration too
// if the user hasn't changed these colors, even if other colors have been
// modified.
static bool migrate_menu_color(ColorConfigSnapshot &snapshot, enum ColorNums colornum, const char *old_default_color)
{
	if (g_program_default_configuration.colors.size() <= (int)colornum)
		return false;

	if (g_program_default_configuration.colors[colornum].isValid()==false)
		return false;

	if (snapshot.colors.size() <= (int)colornum)
		return false;

	const QColor old_color(old_default_color);

	if (snapshot.colors[colornum].rgba() != old_color.rgba())
		return false;

	snapshot.colors[colornum] = g_program_default_configuration.colors[colornum];

	return true;
}

static void migrate_menu_colors(void)
{
	if (g_color_configurations.contains("Default")==false)
		return;

	// Delta configurations already follow the shipped defaults for all colors
	// the user hasn't changed.
	if (g_color_configurations["Default"].is_delta)
		return;

	// Only do this once. installed_default_color_signature is updated to the
	// new shipped signature later in GFX_InitColorsAndMigrate(), so a user who
	// deliberately selects an old color afterwards won't have it overwritten
	// again at the next startup.
	if (get_installed_default_color_signature() == g_program_default_configuration.getSignature())
		return;

	ColorConfigSnapshot &snapshot = g_color_configurations["Default"];

	bool changed = migrate_menu_color(snapshot, MENU_BACKGROUND_COLOR_NUM, "#ff0d2542");
	changed |= migrate_menu_color(snapshot, MENU_ENTRY_BACKGROUND_COLOR_NUM, "#ff102f53");

	if (changed==false)
		return;

	snapshot.is_dirty = true;

	// Save immediately. GFX_SaveAllColorConfigurations() is normally only called
	// later, for example when the preferences dialog is closed.
	if (snapshot.saveState(get_configuration_filename("Default"), &g_program_default_configuration))
		snapshot.is_dirty = false;
}

// The color configurations have changed. Save the colors the user had before the
// change as the configuration "Previous", rotate the current Default to "Old",
// install the program's new Default configuration, and make it current.
static void migrate_to_new_color_configurations(void)
{
  // If the user has no legacy colors file, the old default colors are used.
  load_configuration("Old");

  QHash<QString, QString> legacy = read_legacy_colors_file();

  if (legacy.isEmpty()==false)
  {
    for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
    {
      if (is_qcolor_separator(i))
        continue;

      QString key = get_color_config((enum ColorNums)i).config_name;

      if (key.isEmpty())
        continue;

      if (key.contains("color")==false)
        key += "_color";

      QString val = legacy.value(key);

      if (val.isEmpty())
        continue;

      QColor color(val);

      if (color.isValid()==false)
        continue;

      if (g_config_colors[i] == NULL)
        g_config_colors[i] = new QColor(color);
      else
        *g_config_colors[i] = color;
    }

    struct { const char *key; void (*setter)(float); } sliders[] = {
      {"color_instrument_brightness_v2", setInstrumentBrightness},
      {"color_instrument_saturation_v2", setInstrumentSaturation},
      {"color_instrument_brightness_in_editor_v2", setInstrumentBrightnessInEditor},
      {"color_instrument_saturation_in_editor_v2", setInstrumentSaturationInEditor},
      {"color_block_brightness_v2", setBlockBrightness},
      {"color_block_saturation_v2", setBlockSaturation},
      {"color_amount_gradient", setAmountOfGradient},
    };

    for(auto &slider : sliders)
      if (legacy.contains(slider.key))
        slider.setter(legacy.value(slider.key).toFloat());

    // These settings used to be stored in the colors file.
    const char *settings[] = {"override_default_qt_colors", "colored_tracks"};
    for(auto key : settings)
      if (legacy.contains(key))
        SETTINGS_write_string(key, legacy.value(key));
  }

  if (g_color_configurations.contains("Previous")==false)
    save_current_to_configuration("Previous");

  // Rotate the current Default to Old. The shipped Old configuration (installed by
  // ensure_color_configurations_initialized) is already in place if the user has no
  // Default configuration of his own.
  if (g_color_configurations.contains("Default"))
  {
    ColorConfigSnapshot materialized = g_color_configurations["Default"];
    materialize_color_configuration(materialized);

    if (snapshots_are_equal(materialized, g_program_default_configuration)==false)
    {
      g_color_configurations["Old"] = materialized;
      g_color_configurations["Old"].name = "Old";
    }
  }

  // Install the new default configuration.
  install_shipped_color_configuration("color_configuration_Default", "Default", true);

  {
    filepath_t default_filename = get_configuration_filename("Default");
    ColorConfigSnapshot snap(default_filename);
    if (snap.colors.size() > 0){
      snap.name = "Default";
      g_color_configurations["Default"] = snap;
    }
  }

  // Files from the old, temporary, migration scheme.
  g_color_configurations.remove("New");
  g_color_configurations.remove("__checkpoint");
  QFile::remove(QString::fromStdWString(get_configuration_filename("New").id));
  QFile::remove(QString::fromStdWString(get_configuration_filename("__checkpoint").id));

  // The legacy colors file is no longer used.
  filepath_t legacy_filename = appendFilePaths(getConfigPath(), getPath("colors"));
  if (DISK_file_exists(legacy_filename))
  {
    filepath_t legacy_old_filename = appendFilePaths(getConfigPath(), getPath("colors_old"));
    QFile::remove(QString::fromStdWString(legacy_old_filename.id));
    QFile::rename(QString::fromStdWString(legacy_filename.id), QString::fromStdWString(legacy_old_filename.id));
  }

  g_current_configuration_name = "Default";
  write_current_configuration_name_to_settings();

  g_active_configuration_loaded = true;
  load_configuration("Default");

	// Mark every configuration as dirty so that all files are written, also
	// those that are still in the old color_<number> format.
	for(auto &snapshot : g_color_configurations)
		snapshot.is_dirty = true;

  GFX_SaveAllColorConfigurations();

  SETTINGS_write_string("last_color_version", RADIUM_COLOR_VERSION);
}

// Must be called before the first color is used. Returns true if the colors were
// migrated, in which case the caller should tell the user.
bool GFX_InitColorsAndMigrate(void)
{
  ensure_color_configurations_initialized();
  load_program_default_configuration();

  if (strcmp(SETTINGS_read_string("last_color_version","0.0"), RADIUM_COLOR_VERSION) != 0)
  {
    migrate_to_new_color_configurations();
    convert_default_configuration_to_overrides();
    write_installed_default_color_signature();
    return true;
  }

  convert_default_configuration_to_overrides();
  refresh_unmodified_default_configuration();
  migrate_menu_colors();
  write_installed_default_color_signature();

  g_active_configuration_loaded = true;
  load_configuration(g_current_configuration_name);

  return false;
}

QVector<QString> GFX_GetColorConfigurationNames(void)
{
  ensure_color_configurations_initialized();

  QVector<QString> names;
  names.reserve(g_color_configurations.size());

  QMapIterator<QString, ColorConfigSnapshot> it(g_color_configurations);
  while(it.hasNext()){
    it.next();
    if (it.key() != "__checkpoint")
      names.push_back(it.key());
  }

  return names;
}

QString GFX_GetCurrentColorConfigurationName(void){
  ensure_color_configurations_initialized();

  return g_current_configuration_name;
}

void GFX_RenameColorConfiguration(const QString &old_name, const QString &new_name)
{
  ensure_color_configurations_initialized();

  if (g_color_configurations.contains(old_name)==false)
    return;

  if (g_color_configurations.contains(new_name))
    return;

  filepath_t old_filename = get_configuration_filename(old_name);
  filepath_t new_filename = get_configuration_filename(new_name);

  g_color_configurations[new_name] = g_color_configurations[old_name];
  g_color_configurations.remove(old_name);

  // Make sure a copied "Default" delta snapshot becomes a complete theme.
  materialize_color_configuration(g_color_configurations[new_name]);

  g_color_configurations[new_name].name = new_name;
	g_color_configurations[new_name].is_dirty = true; // The file still contains the old name.

  if (DISK_file_exists(old_filename))
  {
    QFile::remove(QString::fromStdWString(new_filename.id));
    QFile::rename(QString::fromStdWString(old_filename.id), QString::fromStdWString(new_filename.id));
  }
  
  if (g_current_configuration_name == old_name)
  {
    g_current_configuration_name = new_name;
    write_current_configuration_name_to_settings();
  }
}

void GFX_NewColorConfiguration(const QString &name)
{
  ensure_color_configurations_initialized();

  if (g_color_configurations.contains(name))
    return;

  save_current_to_configuration(g_current_configuration_name);

  g_color_configurations[name] = g_color_configurations[g_current_configuration_name];

  // The new configuration is a complete theme, not an override set.
  materialize_color_configuration(g_color_configurations[name]);

  g_color_configurations[name].name = name;
	g_color_configurations[name].is_dirty = true; // The configuration has no file on disk yet.
  
  g_current_configuration_name = name;
  write_current_configuration_name_to_settings();
}

void GFX_DeleteColorConfiguration(const QString &name)
{
  ensure_color_configurations_initialized();

  if (g_color_configurations.size() <= 1)
    return;

  if (g_color_configurations.contains(name)==false)
    return;

  g_color_configurations.remove(name);

  filepath_t filename = get_configuration_filename(name);
  if (DISK_file_exists(filename))
    QFile::remove(QString::fromStdWString(filename.id));

  if (g_current_configuration_name == name)
  {
    if (g_color_configurations.contains("Default"))
      g_current_configuration_name = "Default";
    else
      g_current_configuration_name = g_color_configurations.begin().key();

    write_current_configuration_name_to_settings();
  }
}

void GFX_SetColorConfiguration(const QString &name)
{
  ensure_color_configurations_initialized();

  if (g_color_configurations.contains(name)==false)
    return;

  if (g_current_configuration_name == name)
    return;

  save_current_to_configuration(g_current_configuration_name);

  g_current_configuration_name = name;
  write_current_configuration_name_to_settings();

  load_configuration(name);

  struct Tracker_Windows *window = root->song->tracker_windows;
  EditorWidget *editorwidget = static_cast<EditorWidget*>(window->os_visual.widget);

  updateAll(editorwidget);
  GFX_update_current_instrument_widget();
  GFX_reload_qt_stylesheets(true);
  window->must_redraw = true;
}

// Writes the configurations that have been changed in memory (dirty) to disk.
// Configurations that haven't been changed are left alone, including their
// modification time.
void GFX_SaveAllColorConfigurations(void)
{
	ensure_color_configurations_initialized();

	save_current_to_configuration(g_current_configuration_name);

	for(QMap<QString, ColorConfigSnapshot>::iterator it = g_color_configurations.begin() ; it != g_color_configurations.end() ; it++)
	{
		if (it.key() == "__checkpoint")
			continue;

		if (it.value().is_dirty == false)
			continue;

		if (it.value().saveState(get_configuration_filename(it.key()), &g_program_default_configuration))
			it.value().is_dirty = false;
	}
}

void GFX_StoreCheckpoint(void)
{
  ensure_color_configurations_initialized();

  save_current_to_configuration(g_current_configuration_name);

  g_color_configurations["__checkpoint"] = g_color_configurations[g_current_configuration_name];
  g_color_configurations["__checkpoint"].name = "__checkpoint";
  materialize_color_configuration(g_color_configurations["__checkpoint"]);
}

void GFX_RevertAllToCheckpoint(void)
{
  ensure_color_configurations_initialized();

  if (g_color_configurations.contains("__checkpoint")==false)
    return;

  save_current_to_configuration(g_current_configuration_name);

  load_configuration("__checkpoint");

  struct Tracker_Windows *window = root->song->tracker_windows;
  EditorWidget *editorwidget = static_cast<EditorWidget*>(window->os_visual.widget);

  updateAll(editorwidget);
  GFX_update_current_instrument_widget();
  GFX_reload_qt_stylesheets(true);
  window->must_redraw = true;
}

void GFX_RevertColorFromCheckpoint(enum ColorNums colornum)
{
  ensure_color_configurations_initialized();

  if (g_color_configurations.contains("__checkpoint")==false)
    return;

  const QVector<QColor> &colors = g_color_configurations["__checkpoint"].colors;

  if (colornum >= colors.size())
    return;

  if (colors[colornum].isValid())
    testColorInRealtime(colornum, colors[colornum]);
}

void GFX_SetDefaultColor(enum ColorNums colornum)
{
  if (has_qcolor(colornum)==false)
    return;

  ensure_active_configuration_loaded();

  if (g_program_default_configuration.colors.size() > colornum && g_program_default_configuration.colors[colornum].isValid())
    testColorInRealtime(colornum, g_program_default_configuration.colors[colornum]);
}

void GFX_SetDefaultColors1(struct Tracker_Windows *tvisual){
  ensure_active_configuration_loaded();

  for(int i = START_CONFIG_COLOR_NUM ; i < END_CONFIG_COLOR_NUM ; i++)
  {
    if (is_qcolor_separator(i))
      continue;

    if (i < g_program_default_configuration.colors.size() && g_program_default_configuration.colors[i].isValid())
    {
      QColor color = g_program_default_configuration.colors[i];

      if (g_config_colors[i] == NULL)
        g_config_colors[i] = new QColor(color);
      else
        *g_config_colors[i] = color;
    }
  }

  setInstrumentBrightness(g_program_default_configuration.instrument_brightness);
  setInstrumentSaturation(g_program_default_configuration.instrument_saturation);
  setInstrumentBrightnessInEditor(g_program_default_configuration.instrument_brightness_in_editor);
  setInstrumentSaturationInEditor(g_program_default_configuration.instrument_saturation_in_editor);
  setBlockBrightness(g_program_default_configuration.block_brightness);
  setBlockSaturation(g_program_default_configuration.block_saturation);
  setAmountOfGradient(g_program_default_configuration.amount_of_gradient);

  EditorWidget *editorwidget = static_cast<EditorWidget*>(tvisual->os_visual.widget);

  updateAll(editorwidget);
  GFX_update_current_instrument_widget();
  GFX_reload_qt_stylesheets(true);
  tvisual->must_redraw = true;
}

float GFX_GetDefaultInstrumentBrightness(void){
  ensure_active_configuration_loaded();
  return g_program_default_configuration.instrument_brightness;
}

float GFX_GetDefaultInstrumentSaturation(void){
  ensure_active_configuration_loaded();
  return g_program_default_configuration.instrument_saturation;
}

float GFX_GetDefaultInstrumentBrightnessInEditor(void){
  ensure_active_configuration_loaded();
  return g_program_default_configuration.instrument_brightness_in_editor;
}

float GFX_GetDefaultInstrumentSaturationInEditor(void){
  ensure_active_configuration_loaded();
  return g_program_default_configuration.instrument_saturation_in_editor;
}

float GFX_GetDefaultBlockBrightness(void){
  ensure_active_configuration_loaded();
  return g_program_default_configuration.block_brightness;
}

float GFX_GetDefaultBlockSaturation(void){
  ensure_active_configuration_loaded();
  return g_program_default_configuration.block_saturation;
}

float GFX_GetDefaultAmountOfGradient(void){
  ensure_active_configuration_loaded();
  return g_program_default_configuration.amount_of_gradient;
}
