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

#ifndef QT_MYQCHECKBOX_H
#define QT_MYQCHECKBOX_H

#include <cmath>
#include <functional>

#include <QCheckBox>
#include <QMouseEvent>
#include <QString>
#include <QStringList>
#include <QPainter>

//#include "../Qt/EditorWidget.h"

#include "helpers.h"


#include "../common/instruments_proc.h"
#include "../common/vector_proc.h"
#include "../audio/SoundPlugin.h"
#include "../audio/SoundPlugin_proc.h"
#include "../audio/Pd_plugin_proc.h"
#include "../audio/Modulator_plugin_proc.h"

#include "../embedded_scheme/s7extra_proc.h"

#include "Qt_instruments_proc.h"

#include "../audio/undo_audio_effect_proc.h"
#include "../common/undo_patchvoice_proc.h"
#include "../api/api_gui_proc.h"
#include "../api/api_proc.h"

#include "Qt_mix_colors.h"

#ifdef COMPILING_RADIUM
extern struct Root *root;
#else
extern QColor *g_colors;
#endif


struct MyQCheckBox_OnlyCustomPainting : public QCheckBox{
  radium::GcHolder<struct Patch> _patch;
  bool _is_patchvoice_onoff_button = false;
  int _patchvoicenum = 0;
  int _effect_num = 0;
  bool _is_implicitly_on = false;

  MyQCheckBox_OnlyCustomPainting ( QWidget * parent = 0 )
    : QCheckBox(parent)
  {
    init();
  }
  MyQCheckBox_OnlyCustomPainting ( const QString & text, QWidget * parent = 0)
    : QCheckBox(text,parent)
  {
    init();
  }

  void init(void){
    setMouseTracking(true);
    _selected_color = "check_box_selected_v2";
    init_attention_timer();
  }
  
  QString vertical_text;

  // Used instead of the global "Selected check box" color when non-empty.
  QString _selected_color;
  radium::GcHolder<const wchar_t> _selected_color_to_draw;

  // Set to false for checkboxes that are clickable but represent something
  // that is currently disabled/impossible, e.g. a bus send that would create
  // a feedback loop. Such checkboxes should not show the hover highlight.
  bool _show_hover_highlight = true;

  // Have to do this. Just overriding the paintEvent makes mouse partly stop working.
  void mousePressEvent ( QMouseEvent * event ) override {
    setChecked(!isChecked());    
  }

  //QColor _background_color = get_qcolor(BUTTONS_COLOR_NUM);

  std::function<void(bool)> _hovered_callback;

  int x1_border = 1;
  int x2_border = 1;
  int y1_border = 1;
  int y2_border = 1;

  bool _always_gradient_when_checked = false;
  
  bool _is_hovered = false;
  bool _is_popup_hovered = false;
      
  bool _popup_menu_is_visible = false;

  bool _show_enabled_marker = true;

  // This is the bypass checkbox. Use black text and the bypass color when checked.
  bool _is_bypass = false;

  // Subtle pulsing highlight for a checkbox that should draw attention while
  // it is in its inactive state (used by the LLM button while the terminal
  // is hidden).
  bool _attention = false;
  int _attention_phase = 0;
  QTimer _attention_timer;

  // Optional sequence of SVG files to cycle through while attention is on.
  QStringList _attention_icon_sequence;
  int _attention_icon_sequence_index = 0;

  void init_attention_timer(void){
    _attention_timer.setInterval(80);

    // The timeout can already be queued when the widget is being hidden or
    // deleted. Guard both the object lifetime and the attention state before
    // touching any member data.
    IsAlive is_alive(this);
    QObject::connect(&_attention_timer, &QTimer::timeout, this, [this, is_alive](){
      if (is_alive == NULL)
        return;

      if (!_attention || !isVisible())
        return;

      _attention_phase = (_attention_phase + 1) % 40;

      if ((_attention_phase % 4) == 0 && _attention_icon_sequence.isEmpty() == false){
        _attention_icon_sequence_index = (_attention_icon_sequence_index + 1) % _attention_icon_sequence.size();
        setText(_attention_icon_sequence[_attention_icon_sequence_index]);
      }

      update();
    });
  }

  void set_attention_icon_sequence(const QStringList &sequence){
    _attention_icon_sequence = sequence;
    _attention_icon_sequence_index = 0;

    if (_attention && _attention_icon_sequence.isEmpty() == false)
      setText(_attention_icon_sequence[0]);
  }

  void update_attention_timer(void){
    if (_attention && isVisible())
      _attention_timer.start();
    else
      _attention_timer.stop();
  }

  void set_attention(bool attention){
    if (_attention == attention)
      return;

    _attention = attention;
    _attention_phase = 0;
    _attention_icon_sequence_index = 0;

    if (_attention && _attention_icon_sequence.isEmpty() == false)
      setText(_attention_icon_sequence[0]);

    update_attention_timer();
    update();
  }

  void showEvent(QShowEvent *event) override {
    QCheckBox::showEvent(event);
    update_attention_timer();
  }

  void hideEvent(QHideEvent *event) override {
    QCheckBox::hideEvent(event);
    update_attention_timer();
  }
  
  void enterEvent(QEnterEvent *event) override {
    if (_hovered_callback) {
      _hovered_callback(true);
    } else if (_patch.data() != NULL){
      _is_popup_hovered = true;
      if(_patch->instrument==get_audio_instrument())
        GFX_SetStatusBar(talloc_format("\"%s\" (right-click for options)", getInstrumentEffectName(_effect_num, _patch->id)));
    }
    const bool was_hovered = _is_hovered;
    _is_hovered = isEnabled() && _show_hover_highlight;
    if (_is_hovered != was_hovered)
      update();
  }

  void leaveEvent(QEvent *event) override {
    if (_hovered_callback) {
      _hovered_callback(false);
    } else if (_patch.data() != NULL){
      if(_popup_menu_is_visible==false){
        _is_popup_hovered = false;
        update();
      }
      GFX_SetStatusBar("");
    }
    _is_hovered = false;
    update();
  }


  radium::GcHolder<const wchar_t> _text_to_draw;
  
  void paintEvent ( QPaintEvent * ev ) override {
    TRACK_PAINT();
    
    QPainter p(this);

    p.setRenderHints(QPainter::Antialiasing,true);
    
    if(text().startsWith("V ")){
      vertical_text = text().right(text().size()-2);
      setText("");
    }

    QString text2 = vertical_text!="" ? vertical_text : text();
      
    if(_patch.data()!=NULL && _patch->patchdata != NULL && _is_patchvoice_onoff_button==false)
      text2 = get_parameter_prepend_text(_patch.data(), _effect_num) + text2;

    API_run_custom_gui_paint_function(this,
                                      &p, &ev->region(),
                                      [this,text2](){

                                        if (_text_to_draw.data()==NULL || QString::fromWCharArray(_text_to_draw.data())!=text2)
                                          _text_to_draw.set(STRING_create(text2));

                                        if (_selected_color_to_draw.data()==NULL || QString::fromWCharArray(_selected_color_to_draw.data())!=_selected_color)
                                          _selected_color_to_draw.set(STRING_create(_selected_color));

                                        S7EXTRA_GET_FUNC(draw_checkbox_func, "draw-button");

                                        bool do_gradient = false;

                                        if(_is_hovered && isEnabled()) {
                                          
                                          do_gradient = true;

                                        } else if (_always_gradient_when_checked && isChecked()) {
                                          
                                          do_gradient = true;
                                          
                                        } else if (text2.isEmpty()){
                                          
                                          do_gradient = false;
                                          
                                        } else if (isChecked()){
                                          
                                          if (text2.isEmpty())
                                            do_gradient = false;
                                          
                                          else if (_show_enabled_marker)
                                            do_gradient = true;
                                          
                                        }
                                        
                                        s7extra_applyFunc_void_varargs(draw_checkbox_func,
                                                                       DYN_create_int(API_get_gui_from_widget(this)),
                                                                       DYN_create_string_dont_copy(_text_to_draw.data()),
                                                                       DYN_create_bool(isChecked()),
                                                                       DYN_create_int(x1_border),
                                                                       DYN_create_int(y1_border),
                                                                       DYN_create_int(width()-x2_border),
                                                                       DYN_create_int(height()-y2_border),
                                                                       
                                                                       DYN_create_symbol_dont_copy(":background-color"),
                                                                       DYN_create_string_dont_copy(L"check_box_unselected_v2"),

                                                                       DYN_create_symbol_dont_copy(":selected-color"),
                                                                       DYN_create_string_dont_copy(_selected_color_to_draw.data()),

                                                                       DYN_create_symbol_dont_copy(":is-hovering"),
                                                                       DYN_create_bool(_is_hovered && isEnabled()),
                                                                       
                                                                       DYN_create_symbol_dont_copy(":is-enabled"),
                                                                       DYN_create_bool(isEnabled()),

                                                                       DYN_create_symbol_dont_copy(":text-color"),
                                                                       DYN_create_string_dont_copy(_is_bypass && isChecked() ? L"black" : L"buttons_text"),

                                                                       DYN_create_symbol_dont_copy(":mutesolo-type"),
                                                                       _is_bypass ? DYN_create_symbol_dont_copy("bypass") : DYN_create_bool(false),

                                                                       DYN_create_symbol_dont_copy(":prepend-checked-marker"),
                                                                       DYN_create_bool(_show_enabled_marker),
                                                                       
                                                                       DYN_create_symbol_dont_copy(":vertical-text"),
                                                                       DYN_create_bool(!vertical_text.isEmpty()),
                                                                       
                                                                       DYN_create_symbol_dont_copy(":gradient-background"),
                                                                       DYN_create_bool(do_gradient),

                                                                       DYN_create_symbol_dont_copy(":paint-implicit-border"),
                                                                       DYN_create_bool(_is_implicitly_on),
                                                                       
//DYN_create_bool(!_is_hovered && !isChecked() && _show_enabled_marker && !text2.isEmpty()),
                                                                       
                                                                       g_uninitialized_dyn);
                                      });

    if (_attention && !isChecked() && isEnabled()) {
      const double pulse = (std::sin(_attention_phase * 2.0 * 3.14159265358979323846 / 40.0) + 1.0) / 2.0;
      const int alpha = 20 + (int)(pulse * 90.0);
      p.setPen(QPen(QColor(255, 214, 0, alpha), 1.2));
      p.setBrush(Qt::NoBrush);
      p.drawRoundedRect(QRectF(rect()).adjusted(1.0, 1.0, -1.0, -1.0), 3.0, 3.0);
    }
  }

  
};

struct MyQCheckBox : public MyQCheckBox_OnlyCustomPainting, public radium::MouseCycleFix {
  bool _has_mouse = false;
  bool _add_undo_when_clicked = true;
  bool _is_a_pd_slider = false;

  MyQCheckBox ( QWidget * parent = 0 ) : MyQCheckBox_OnlyCustomPainting(parent) {}
  MyQCheckBox ( const QString & text, QWidget * parent = 0) : MyQCheckBox_OnlyCustomPainting(text,parent) {}

  Qt::MouseButton _last_pressed_button = Qt::NoButton;

  std::function<void(void)> _show_popup_menu;
  
  void contextMenuEvent(QContextMenuEvent *event) override {
    if (_show_popup_menu) {
      _show_popup_menu();
    } else
      MyQCheckBox_OnlyCustomPainting::contextMenuEvent(event);
  }

  void set_unhovered_when_popupmenu_is_closed(int64_t guinum){
    if(_popup_menu_is_visible){
      if(false==gui_isOpen(guinum)){
        _popup_menu_is_visible=false;
        _is_popup_hovered = false;
        update();
      }else{
        IsAlive is_alive(this);
        QTimer::singleShot(50, [is_alive, this, guinum](){
            if (is_alive)
              set_unhovered_when_popupmenu_is_closed(guinum);
          });
      }
    }
  }

  bool fix_mousePressEvent(radium::MouseCycleEvent &event) override {

    _is_hovered = isEnabled() && _show_hover_highlight;
    
    _last_pressed_button = event.button();

    if(_patch.data()!=NULL && _patch->instrument==get_audio_instrument() && _patch->patchdata == NULL) // temp fix
      return true;

    if (event.button() == Qt::LeftButton){

      //setSliderDown(true);    
#ifdef COMPILING_RADIUM
      if (_add_undo_when_clicked){
        if(_is_patchvoice_onoff_button==true)
          ADD_UNDO(PatchVoice_CurrPos(_patch.data(), _patchvoicenum));
        else if(_patch.data()!=NULL  && _patch->instrument==get_audio_instrument())
          ADD_UNDO(AudioEffect_CurrPos(_patch.data(), _effect_num, AE_NO_FLAGS));
      }
#endif
      //handle_mouse_event(event);
      _has_mouse = true;
      printf("Got it %p %d. Checked: %d\n",_patch.data(),_effect_num,!isChecked());
      setChecked(!isChecked());

    }else{
      
      if (_is_patchvoice_onoff_button==true)
        return true;

      //printf("patch: %p, patchdata: %p\n",_patch,_patch==NULL?NULL:_patch->patchdata);
      if(_patch.data()==NULL || _patch->instrument!=get_audio_instrument() || _patch->patchdata == NULL) {
        emit clicked();//rightClicked();
        return true;
      }
      
      event.accept();

      if (event.button() == Qt::BackButton || shiftPressed()) {

        SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
        
        PLUGIN_reset_one_effect(plugin,_effect_num);
        GFX_update_instrument_widget(_patch.data());
        
      } else {
      
#ifdef COMPILING_RADIUM
        
        if (_patch->instrument==get_audio_instrument()) {
          
          SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;

          _popup_menu_is_visible = true;

          dyn_t ret = S7CALL2(dyn_dyn_charpointer,"FROM_C-show-effect-popup-menu", DYN_create_instrument(_patch->id), PLUGIN_get_effect_name(plugin, _effect_num));
          if (ret.type==INT_TYPE){
            set_unhovered_when_popupmenu_is_closed(ret.int_number);
          }

        }

#endif // COMPILING_RADIUM

      }

    }

    return true;
  }

  void fix_mouseMoveEvent(radium::MouseCycleEvent &qmouseevent) override {
    auto *event = qmouseevent.get_qtevent();
    if (event)
      MyQCheckBox_OnlyCustomPainting::mouseMoveEvent(event);
  }
  
  bool fix_mouseReleaseEvent(radium::MouseCycleEvent &event) override{
    _is_hovered = false;
    
    auto *qevent = event.get_qtevent();
    
    if (qevent != NULL)
      MyQCheckBox_OnlyCustomPainting::mouseReleaseEvent(qevent);

    update();

    return true;
  }
  
  MOUSE_CYCLE_CALLBACKS_FOR_QT;

  
#if 0  //unable to make this work. Using the "clicked" signal instead.
 signals:
  
  void rightClicked(){
    printf("Right clicked\n");
  }
#endif
  
};


#endif // QT_MYQCHECKBOX_H
