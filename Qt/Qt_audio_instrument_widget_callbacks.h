#pragma once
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


#include "../common/sequencer_proc.h"

#include "../audio/SoundPlugin_proc.h"
#include "../audio/SoundPluginRegistry_proc.h"

#include "../api/api_gui_proc.h"
#include "../api/api_proc.h"

#include <algorithm>

#include <QTimer>
#include <QPainter>

#include "Qt_colors_proc.h"

#include "Qt_MyQScrollBar.hpp"

/*
class Pd_Plugin_widget;
class Audio_instrument_wigdet;
static Pd_Plugin_widget *AUDIOWIDGET_get_pd_plugin_widget(Audio_instrument_widget *audio_instrument_widget);
*/

#include "uQt_audio_instrument_widget.h"

#include "Qt_instruments_proc.h"

#include "mQt_sample_requester_widget_callbacks.h"
#include "mQt_plugin_widget_callbacks.h"
#include "mQt_compressor_widget_callbacks.h"

#include "../mixergui/QM_chip.h"
#include "../audio/Bus_plugins_proc.h"


//extern void BottomBar_set_system_audio_instrument_widget_and_patch(Ui::Audio_instrument_widget *system_audio_instrument_widget, struct Patch *patch);


namespace{
// A small status light in the two narrow section headers. The headers stay
// visible when the compressor/equalizer body is hidden, so the light shows
// whether the section is enabled even when its controls are not visible.
class Section_enabled_indicator : public QWidget
{
	QColor _on_color;
	bool _is_on = false;
	bool _is_bypassed = false;
	QString _tooltip;

public:
	Section_enabled_indicator(QWidget *parent = NULL)
		: QWidget(parent)
	{
		const QFontMetrics fm(QApplication::font());
		setFixedHeight(std::max(8, (fm.height() + 1) / 2));
		setSizePolicy(QSizePolicy::Expanding, QSizePolicy::Fixed);
	}

	void set_state(bool is_on, bool is_bypassed, const QColor &on_color, const QString &tooltip)
	{
		if (_is_on == is_on && _is_bypassed == is_bypassed && _on_color == on_color && _tooltip == tooltip)
			return;

		_is_on = is_on;
		_is_bypassed = is_bypassed;
		_on_color = on_color;
		_tooltip = tooltip;
		setToolTip(_tooltip);
		update();
	}

	void paintEvent(QPaintEvent *event) override
	{
		TRACK_PAINT();

		QPainter p(this);
		p.setRenderHint(QPainter::Antialiasing, true);

		const qreal margin = 1.0 * g_gfx_scale;
		const qreal diameter = std::min(width(), height()) - 2.0 * margin;
		if (diameter <= 0.0)
			return;

		const QRectF rect((width() - diameter) / 2.0,
		                  (height() - diameter) / 2.0,
		                  diameter,
		                  diameter);

		if (_is_on)
		{
			QColor color = _on_color;
			if (_is_bypassed)
				color.setAlphaF(color.alphaF() * 0.35);

			p.setPen(Qt::NoPen);
			p.setBrush(color);
			p.drawEllipse(rect);
		}
		else
		{
			QColor color = get_qcolor(BUTTONS_TEXT_COLOR_NUM);
			color.setAlphaF(0.45);

			p.setPen(QPen(color, std::max(1.0, 1.0 * g_gfx_scale)));
			p.setBrush(Qt::NoBrush);
			p.drawEllipse(rect.adjusted(0.5, 0.5, -0.5, -0.5));
		}
	}
};

  
class Audio_instrument_widget : public QWidget, public Ui::Audio_instrument_widget{
  Q_OBJECT;

public:

  int _is_updating = 0;
  
  radium::GcHolder<struct Patch> _patch;

  Patch_widget *_patch_widget;
  Plugin_widget *_plugin_widget;
  
  Sample_requester_widget *_sample_requester_widget;
  Compressor_widget *_comp_widget;
  Section_enabled_indicator *_compressor_enabled_indicator;
  Section_enabled_indicator *_equalizer_enabled_indicator;

  int64_t _mixerstrip_guinum = -1;

  SizeType _size_type;
  SizeType _size_type_before_hidden;
  //bool _was_large_before_hidden;

  static void set_arrow_style(QWidget *arrow, bool set_size_policy=true){
    QPalette palette2;

    QBrush brush1(QColor(106, 104, 100, 255));
    brush1.setStyle(Qt::SolidPattern);

    QBrush brush3(QColor(85, 85, 0, 255));
    //QBrush brush3(QColor(0, 107, 156, 255));
    brush3.setStyle(Qt::SolidPattern);
    palette2.setBrush(QPalette::Active, QPalette::WindowText, brush3);
    palette2.setBrush(QPalette::Inactive, QPalette::WindowText, brush3);
    palette2.setBrush(QPalette::Disabled, QPalette::WindowText, brush1);
    palette2.setBrush(QPalette::Active, QPalette::Text, brush3);
    palette2.setBrush(QPalette::Inactive, QPalette::Text, brush3);
    palette2.setBrush(QPalette::Disabled, QPalette::Text, brush1);
    arrow->setPalette(palette2);
    //static_cast<QLabel*>(arrow)->setText("gakk");

#if 1
    if(set_size_policy){
      QSizePolicy sizePolicy4(QSizePolicy::Fixed, QSizePolicy::Fixed);
      sizePolicy4.setHorizontalStretch(0);
      sizePolicy4.setVerticalStretch(0);
      sizePolicy4.setHeightForWidth(arrow->sizePolicy().hasHeightForWidth());
      arrow->setSizePolicy(sizePolicy4);

      //arrow->setFrameShape(QFrame::Box);
    }
#endif
  }


 Audio_instrument_widget(QWidget *parent,struct Patch *patch)
    : QWidget(parent)
    , _patch(patch)
    , _plugin_widget(NULL)
    , _sample_requester_widget(NULL)
    , _compressor_enabled_indicator(NULL)
    , _equalizer_enabled_indicator(NULL)
      //, _is_large(false)
    , _size_type(SIZETYPE_NORMAL) //patch->widget_height_type)
    , _size_type_before_hidden(patch->widget_height_type)
  {
    radium::ScopedGeneration scoped_update(_is_updating);

    _ab_checkbox_width=gui_textWidth("12", -1) * 3 / 2;
    
    setupUi(this);    

    // Place the status lights below the arrows, above the vertical text.
    _compressor_enabled_indicator = new Section_enabled_indicator(compressorWidget);
    verticalLayout_15->insertWidget(verticalLayout_15->indexOf(show_compressor), _compressor_enabled_indicator);

    _equalizer_enabled_indicator = new Section_enabled_indicator(equalizerWidget);
    verticalLayout_16->insertWidget(verticalLayout_16->indexOf(show_equalizer), _equalizer_enabled_indicator);

    scrollArea->setHorizontalScrollBar(new Qt_MyQScrollBar(Qt::Horizontal));
    scrollArea->setVerticalScrollBar(new Qt_MyQScrollBar(Qt::Vertical));

    time_of_last_minheight_inc.start();

    solo_button->_add_undo_when_clicked = false;
    bypass_button->_add_undo_when_clicked = false;
    
    /*
    {
      //QFontMetrics fm(font());
      _ab_checkbox_width = ab_reset_button->width(); //fm.width("A") * 4;
      ab_reset_button->setMinimumWidth(_ab_checkbox_width);
      ab_reset_button->setMaximumWidth(_ab_checkbox_width);
    }
    */

    ab_reset_button->setText("reset.svg");
    
    /*
    right_part_layout->setStretch(0,2);
    right_part_layout->setStretch(1,9);
    */
    
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;

    _patch_widget = new Patch_widget(this,patch);
    voiceBox_layout->insertWidget(0,_patch_widget, 1);

    // The instrument selection button is normally placed in the patch
    // section header, where it stays visible also when the patch is hidden.
    patchSectionLayout->insertWidget(0, _patch_widget->select_instrument);
    //if(false && plugin->type->play_note==NULL)
    //  _patch_widget->voices_widget->setDisabled(true);

    SLIDERPAINTER_set_string(input_volume_slider->_painter, "In");
    SLIDERPAINTER_set_string(volume_slider->_painter, "Volume");
    SLIDERPAINTER_set_string(output_volume_slider->_painter, "Out");
    SLIDERPAINTER_set_string(panning_slider->_painter, "Panning");
    //velocity_slider->_painter, "Edit vel.";

    SLIDERPAINTER_set_string(drywet_slider->_painter, "Dry/Wet");
    SLIDERPAINTER_set_string(bus1_slider->_painter, "Reverb");
    SLIDERPAINTER_set_string(bus2_slider->_painter, "Chorus");
    SLIDERPAINTER_set_string(bus3_slider->_painter, "Aux 1");
    SLIDERPAINTER_set_string(bus4_slider->_painter, "Aux 2");
    SLIDERPAINTER_set_string(bus5_slider->_painter, "Aux 3");

    /*
    if(!strcmp(plugin->type->type_name,"Jack") && !strcmp(plugin->type->name,"System Out")){
      _i_am_system_out = true;
      BottomBar_set_system_audio_instrument_widget_and_patch(this, _patch.data());
    }
    */
    
#if 0
    if(plugin->type->num_inputs==0){
      drywet_slider->setDisabled(true);
      effects_onoff->setDisabled(true);
    }

    if(plugin->type->num_inputs==0){
      input_volume_slider->setDisabled(true);
      input_volume_onoff->setDisabled(true);
    }
#endif

    if(plugin->type->num_outputs==0){
      filters_widget->setDisabled(true);
      outputs_body_widget->setDisabled(true);
    }

    if(plugin->type->num_outputs<2){
      panning_onoff->setDisabled(true);
      panning_slider->setDisabled(true);
      rightdelay_onoff->setDisabled(true);
      rightdelay_slider->setDisabled(true);
    }

#if 0
    //instrument->effects_frame->addWidget(PluginWidget_create(NULL, plugin), 0, 3, 2, 1);
    _plugin_widget=PluginWidget_create(NULL, _patch.data());
    if(_plugin_widget->_param_widgets.size() > 0){
      delete(pipe_label);
      pipe_label = NULL;
    }
#else
    _plugin_widget = new Plugin_widget(this,_patch.data());

    delete(pipe_label);
    pipe_label = NULL;
#endif

    // Place the controls to the right of the "Controls Visible" column.
    effects_layout->insertWidget(effects_layout->indexOf(controlsWidget) + 1, _plugin_widget);
    _plugin_widget->setVisible(plugin->show_controls_gui);
    spacer_holder->setVisible(!plugin->show_controls_gui);
    

    if(plugin->type==PR_get_plugin_type_by_name(NULL, "Sample Player","Sample Player") || plugin->type==PR_get_plugin_type_by_name(NULL, "Sample Player","Click") || plugin->type==PR_get_plugin_type_by_name(NULL, "FluidSynth","FluidSynth")){
      _sample_requester_widget = new Sample_requester_widget(this, _patch_widget->name_widget, _plugin_widget->sample_name_label, _patch.data());
      // Place the browser to the right of the "Browser Visible" column.
      effects_layout->insertWidget(effects_layout->indexOf(browserWidget) + 1, _sample_requester_widget);
      //show_browser->setFixedWidth(browserArrow->width());

      /*
      QLabel *arrow = new QLabel("=>",this);
      arrow->setFrameShape(QFrame::Box);

      set_arrow_style(arrow);

      effects_layout->insertWidget(3, arrow, 0, Qt::AlignTop);
      arrow->show();
      */

      //MyQCheckBox *checkbox = new MyQCheckBox("hello", this);
      //effects_layout->

    } else
      browserWidget->hide();

    // Add compressor
    {
      _comp_widget = new Compressor_widget(patch, this);
      _comp_widget->setMinimumWidth(150 * g_gfx_scale);
      effects_layout->insertWidget(effects_layout->indexOf(equalizerWidget), _comp_widget);

      // these widgets are only used in the standalone version
      _comp_widget->load_button->hide();
      _comp_widget->save_button->hide();
      _comp_widget->radium_url->hide();
      _comp_widget->bypass->hide();

      GL_lock(); {
        _comp_widget->show();
        _comp_widget->setVisible(plugin->show_compressor_gui);
      }GL_unlock();
    }

    
    filters_widget->setVisible(plugin->show_equalizer_gui);


    // Adjust output widget widths
    {
      QFontMetrics fm(QApplication::font());
      //QRect r =fm.boundingRect(SLIDERPAINTER_get_string(_painter));
      int width = fm.boundingRect("Dry: 100% Wet: 0% Gak").width() + 10;
      lowpass_freq_slider->setMinimumWidth(width);
      highpass_freq_slider->setMinimumWidth(width);
      drywet_slider->setMinimumWidth(width);
    }


#if 0
    if(plugin->type->num_inputs==0){
      input_volume_layout->setDisabled(true);
    }
#endif


    // set the scroll bar itself to size 10.
    //    scrollArea->horizontalScrollBar()->setFixedHeight(10);
#ifdef USE_QT5
    //scrollArea->verticalScrollBar()->hide();
#endif
    
    updateWidgets();
    setupPeakAndAutomationStuff();


    {
      instrument_t id = _patch->id;
      pitch_type_button->_show_popup_menu = [id](){
        struct Patch *patch = PATCH_get_from_id(id);
        if (patch != NULL){
          SoundPlugin *plugin = (SoundPlugin*)patch->patchdata;
          if (plugin != NULL)
            S7CALL2(dyn_dyn_charpointer,"FROM_C-show-effect-popup-menu", DYN_create_instrument(id), PLUGIN_get_effect_name(plugin, plugin->type->num_effects + EFFNUM_PITCH_TYPE));
        }
      };
    }

    ab_reset_button->_show_popup_menu = [](){
      S7CALL2(void_int,"FROM_C-reset-instrument-a/b-popup-menu", 0);
    };
    
    ab0->_show_popup_menu = [](){
      S7CALL2(void_int,"FROM_C-select-instrument-a/b-popup-menu", 0);
    };
    ab1->_show_popup_menu = [](){
      S7CALL2(void_int,"FROM_C-select-instrument-a/b-popup-menu", 1);
    };
    ab2->_show_popup_menu = [](){
      S7CALL2(void_int,"FROM_C-select-instrument-a/b-popup-menu", 2);
    };
    ab3->_show_popup_menu = [](){
      S7CALL2(void_int,"FROM_C-select-instrument-a/b-popup-menu", 3);
    };
    ab4->_show_popup_menu = [](){
      S7CALL2(void_int,"FROM_C-select-instrument-a/b-popup-menu", 4);
    };
    ab5->_show_popup_menu = [](){
      S7CALL2(void_int,"FROM_C-select-instrument-a/b-popup-menu", 5);
    };
    ab6->_show_popup_menu = [](){
      S7CALL2(void_int,"FROM_C-select-instrument-a/b-popup-menu", 6);
    };
    ab7->_show_popup_menu = [](){
      S7CALL2(void_int,"FROM_C-select-instrument-a/b-popup-menu", 7);
    };

  }

  void enterEvent(QEnterEvent *event) override{
    setCursor(Qt::ArrowCursor);
  }
  
  void prepare_for_deletion(void){
    close_mixer_strip();
    _comp_widget->prepare_for_deletion();
    _plugin_widget->prepare_for_deletion();
  }

  ~Audio_instrument_widget(){
    if(_size_type != SIZETYPE_NORMAL)
      change_height(SIZETYPE_NORMAL);

    prepare_for_deletion();
  }
     
  MyQSlider *get_system_slider(int system_effect){
    switch(system_effect){

    case EFFNUM_INPUT_VOLUME:
      return input_volume_slider; 
    case EFFNUM_VOLUME:
      return volume_slider; 
    case EFFNUM_OUTPUT_VOLUME:
      return output_volume_slider;

    case EFFNUM_BUS1:
      return bus1_slider; 
    case EFFNUM_BUS2:
      return bus2_slider; 
    case EFFNUM_BUS3:
      return bus3_slider; 
    case EFFNUM_BUS4:
      return bus4_slider; 
    case EFFNUM_BUS5:
      return bus5_slider; 

    case EFFNUM_DRYWET:
      return drywet_slider; 

    case EFFNUM_PAN:
      return panning_slider; 

    case EFFNUM_LOWPASS_FREQ:
      return lowpass_freq_slider; 

    case EFFNUM_HIGHPASS_FREQ:
      return highpass_freq_slider; 

    case EFFNUM_EQ1_FREQ:
      return eq1_freq_slider; 
    case EFFNUM_EQ1_GAIN:
      return eq1_gain_slider; 

    case EFFNUM_EQ2_FREQ:
      return eq2_freq_slider; 
    case EFFNUM_EQ2_GAIN:
      return eq2_gain_slider; 

    case EFFNUM_LOWSHELF_FREQ:
      return lowshelf_freq_slider; 
    case EFFNUM_LOWSHELF_GAIN:
      return lowshelf_gain_slider; 

    case EFFNUM_HIGHSHELF_FREQ:
      return highshelf_freq_slider; 
    case EFFNUM_HIGHSHELF_GAIN:
      return highshelf_gain_slider; 

    case EFFNUM_DELAY_TIME:
      return rightdelay_slider; 

    case EFFNUM_PITCH_PITCH:
      return pitch_slider; 

    default:
      return NULL;
    }
  }

  MyQCheckBox *get_system_checkbox(int system_effect){
    switch(system_effect){
    case EFFNUM_INPUT_VOLUME_ONOFF:
      return input_volume_onoff;
    case EFFNUM_VOLUME_ONOFF:
      return mute_button;
    case EFFNUM_OUTPUT_VOLUME_ONOFF:
      return output_volume_onoff;
    case EFFNUM_PAN_ONOFF:
      return panning_onoff;
    case EFFNUM_EFFECTS_ONOFF:
      return bypass_button;
    case EFFNUM_SOLO_ONOFF:
      return solo_button;
    case EFFNUM_LOWPASS_ONOFF:
      return lowpass_onoff;
    case EFFNUM_HIGHPASS_ONOFF:
      return highpass_onoff;

    case EFFNUM_EQ1_ONOFF:
      return eq1_onoff;
    case EFFNUM_EQ2_ONOFF:
      return eq2_onoff;
    case EFFNUM_LOWSHELF_ONOFF:
      return lowshelf_onoff;
    case EFFNUM_HIGHSHELF_ONOFF:
      return highshelf_onoff;

    case EFFNUM_DELAY_ONOFF:
      return rightdelay_onoff;

    default:
      return NULL;
    }
  }

  void updateSliderString(int system_effect){
    MyQSlider *slider = get_system_slider(system_effect);
    if(slider==NULL)
      return;

    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + system_effect;

    SLIDERPAINTER_set_recording_color(slider->_painter, PLUGIN_is_recording_automation(plugin, effect_num));
    
    QString p = get_parameter_prepend_text(_patch.data(), effect_num);
    
    char buf[64]={0};
    PLUGIN_get_display_value_string(plugin, effect_num, buf, 64);
    if(system_effect==EFFNUM_DRYWET)
      SLIDERPAINTER_set_string(slider->_painter, p + QString(buf));
    else if(system_effect==EFFNUM_BUS1)
      SLIDERPAINTER_set_string(slider->_painter, p + QString(BUS_get_bus_name(0)) + ": " + QString(buf));
    else if(system_effect==EFFNUM_BUS2)
      SLIDERPAINTER_set_string(slider->_painter, p + QString(BUS_get_bus_name(1)) + ": " + QString(buf));
    else if(system_effect==EFFNUM_BUS3)
      SLIDERPAINTER_set_string(slider->_painter, p + QString(BUS_get_bus_name(2)) + ": " + QString(buf));
    else if(system_effect==EFFNUM_BUS4)
      SLIDERPAINTER_set_string(slider->_painter, p + QString(BUS_get_bus_name(3)) + ": " + QString(buf));
    else if(system_effect==EFFNUM_BUS5)
      SLIDERPAINTER_set_string(slider->_painter, p + QString(BUS_get_bus_name(4)) + ": " + QString(buf));
    else {
      SLIDERPAINTER_set_string(slider->_painter, p + QString(PLUGIN_get_effect_name(plugin, effect_num)+strlen("System ")) + ": " + QString(buf));
    }
      
    slider->update();
  }

  void updateSlider(int system_effect){
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + system_effect;

    MyQSlider* slider = get_system_slider(system_effect);
    float value = PLUGIN_get_effect_value(plugin, effect_num, VALUE_FROM_STORAGE);
    //printf("            %s, value: %f\n",PLUGIN_get_effect_name(plugin, effect_num), value);
    slider->setValue(value * 10000);

    updateSliderString(system_effect);
  }

  void updateChecked(QAbstractButton* checkwidget, int system_effect){
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;

    int effect_num = type->num_effects + system_effect;

    bool val = PLUGIN_get_effect_value(plugin,effect_num, VALUE_FROM_PLUGIN) >= 0.5f;

    if(system_effect==EFFNUM_VOLUME_ONOFF || system_effect==EFFNUM_EFFECTS_ONOFF)
      checkwidget->setChecked(!val);
    else
      checkwidget->setChecked(val);

    //printf("     Update Checked %d\n", checkwidget==mute_button);
    if (checkwidget==mute_button){
      if (PATCH_get_from_id(_patch->id)==NULL) // happens during initialization.
        mute_button->_is_implicitly_on = false;
      else
        mute_button->_is_implicitly_on = instrumentIsImplicitlyMuted(_patch->id);
    }
    
    if (checkwidget==solo_button){
      if (PATCH_get_from_id(_patch->id)==NULL) // happens during initialization.
        solo_button->_is_implicitly_on = false;
      else
        solo_button->_is_implicitly_on = instrumentIsImplicitlySoloed(_patch->id);
    }
    
    if(system_effect==EFFNUM_INPUT_VOLUME_ONOFF)
      input_volume_slider->setEnabled(val);
    //if(system_effect==EFFNUM_VOLUME_ONOFF)
    //  volume_slider->setEnabled(val);
    if(system_effect==EFFNUM_OUTPUT_VOLUME_ONOFF)
      output_volume_slider->setEnabled(val);
    if(system_effect==EFFNUM_LOWPASS_ONOFF)
      lowpass_freq_slider->setEnabled(val);
    if(system_effect==EFFNUM_HIGHPASS_ONOFF)
      highpass_freq_slider->setEnabled(val);
    if(system_effect==EFFNUM_EQ1_ONOFF){
      eq1_freq_slider->setEnabled(val);
      eq1_gain_slider->setEnabled(val);
    }
    if(system_effect==EFFNUM_EQ2_ONOFF){
      eq2_freq_slider->setEnabled(val);
      eq2_gain_slider->setEnabled(val);
    }
    if(system_effect==EFFNUM_LOWSHELF_ONOFF){
      lowshelf_freq_slider->setEnabled(val);
      lowshelf_gain_slider->setEnabled(val);
    }
    if(system_effect==EFFNUM_HIGHSHELF_ONOFF){
      highshelf_freq_slider->setEnabled(val);
      highshelf_gain_slider->setEnabled(val);
    }

    if(system_effect==EFFNUM_DELAY_ONOFF){
      rightdelay_slider->setEnabled(val);
    }
  }

  void updateBusChecked(MyQCheckBox* checkwidget, QSlider* bus_slider, SoundProducer *bus, bool update_hover_highlight){
    if(bus==NULL){
      R_ASSERT_NON_RELEASE(g_is_loading);
      return;
    }

    struct Patch *from = _patch.data();
    if (from==NULL)
      return;
    
    if(instrumentIsOpen(from->id)==false) // happens when creating new instrument.
      return;
    
    struct Patch *to = const_cast<Patch*>(SP_get_plugin(bus)->patch);
    if (to==NULL)
      return;

    if(instrumentIsOpenAndAudio(from->id)==false){
      R_ASSERT_NON_RELEASE(false);
      return;
    }
    
    if(instrumentIsOpenAndAudio(to->id)==false){
      R_ASSERT_NON_RELEASE(false);
      return;
    }
    
    bool are_connected = MW_are_connected(from, to);

    if (update_hover_highlight){
      // Do not show the hover highlight if this send can not be connected, but
      // keep the checkbox enabled so that clicking it explains why.
      checkwidget->_show_hover_highlight = are_connected || CONNECTION_can_connect(from, to);
    }

    checkwidget->setChecked(are_connected);
    bus_slider->setEnabled(are_connected);

    // Keep the checkbox clickable even if the send can not be connected. If
    // it would create a feedback loop, set_bus_value() refuses the connection
    // and tells the user why.
    checkwidget->setEnabled(true);
  }

  void updateBusCheckboxes(bool update_hover_highlight){
    Buses buses = MIXER_get_buses();
    updateBusChecked(bus1_onoff, bus1_slider, buses.bus1, update_hover_highlight);
    updateBusChecked(bus2_onoff, bus2_slider, buses.bus2, update_hover_highlight);
    updateBusChecked(bus3_onoff, bus3_slider, buses.bus3, update_hover_highlight);
    updateBusChecked(bus4_onoff, bus4_slider, buses.bus4, update_hover_highlight);
    updateBusChecked(bus5_onoff, bus5_slider, buses.bus5, update_hover_highlight);
  }
    
  QElapsedTimer time_of_last_minheight_inc;
  QElapsedTimer _bus_hover_highlight_timer;
  int number_of_minheight_incs = 0;
  
  void call_regularly_for_painters(void){
    
    //SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;

    if (_plugin_widget->isVisible())
      _plugin_widget->calledRegularlyByParent();
    
    callSystemSliderpainterUpdateCallbacks();
    
    if (_comp_widget->isVisible())
      _comp_widget->calledRegularlyByParent();

    update_section_enabled_indicators();
  }

  void adjust_height_to_fit_content(void){
    // Only the normal small instrument widget is auto-sized. Half/Full mode
    // and the mixer set the height explicitly.
    if (_size_type != SIZETYPE_NORMAL || instrumentInMixer())
      return;

    QScrollBar *scrollbar = scrollArea->verticalScrollBar();

    // maximum() is the number of pixels the content overflows the viewport.
    // Adding it to the current height makes all content fit in one step.
    if (!scrollbar->isVisible() || scrollbar->maximum() <= 0)
      return;

    const int curr_height = height();
    if (curr_height <= 0)
      return;

    int new_minimum_height = curr_height + scrollbar->maximum() + 1;

    const int max_height = window()->height();
    if (max_height > 0 && new_minimum_height > max_height)
      new_minimum_height = max_height;

    if (new_minimum_height <= minimumHeight())
      return;

    printf("  **UP** MINIMIZING UP to %d\n", new_minimum_height);
    setMinimumHeight(new_minimum_height);
    time_of_last_minheight_inc.restart();
    number_of_minheight_incs++;
  }

  void calledRegularlyByParent(void){
    
    //printf("hello %p\n", this);

    {
      bool update_hover_highlight = !_bus_hover_highlight_timer.isValid() || _bus_hover_highlight_timer.elapsed() > 250;
      if (update_hover_highlight)
        _bus_hover_highlight_timer.restart();

      radium::ScopedGeneration scoped_update(_is_updating);
      updateBusCheckboxes(update_hover_highlight);
    }

    if (_size_type == SIZETYPE_HALF && !instrumentInMixer())
      set_half_height();
    
    adjust_height_to_fit_content();
  }

  void callSystemSliderpainterUpdateCallbacks(void){
    
    for(int system_effect=0 ; system_effect<NUM_SYSTEM_EFFECTS ; system_effect++){
      MyQSlider *slider = get_system_slider(system_effect);
      if (slider != NULL) // effect can be a checkbox.
        slider->calledRegularlyByParent();
    }

  }

  void setupPeakAndAutomationStuff(void){
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;

    // peaks
    
    int num_inputs = type->num_inputs;
    int num_outputs = type->num_outputs;

    if(num_outputs>0){
      SLIDERPAINTER_set_peak_value_pointers(volume_slider->_painter, num_outputs, plugin->volume_peaks.decaying_dbs, true);

      SLIDERPAINTER_set_peak_value_pointers(output_volume_slider->_painter, num_outputs, plugin->output_volume_peaks.decaying_dbs, true);

      SLIDERPAINTER_set_peak_value_pointers(bus1_slider->_painter,2, plugin->bus0_volume_peaks.decaying_dbs, true);
      SLIDERPAINTER_set_peak_value_pointers(bus2_slider->_painter,2, plugin->bus1_volume_peaks.decaying_dbs, true);
      SLIDERPAINTER_set_peak_value_pointers(bus3_slider->_painter,2, plugin->bus2_volume_peaks.decaying_dbs, true);
      SLIDERPAINTER_set_peak_value_pointers(bus4_slider->_painter,2, plugin->bus3_volume_peaks.decaying_dbs, true);
      SLIDERPAINTER_set_peak_value_pointers(bus5_slider->_painter,2, plugin->bus4_volume_peaks.decaying_dbs, true);
    }

    if(num_inputs>0)
      SLIDERPAINTER_set_peak_value_pointers(input_volume_slider->_painter, num_inputs, plugin->input_volume_peaks.decaying_dbs, true);
    else if (num_outputs>0)
      SLIDERPAINTER_set_peak_value_pointers(input_volume_slider->_painter, num_outputs, plugin->input_volume_peaks.decaying_dbs, true);

    // automation

    for(int system_effect=0 ; system_effect<NUM_SYSTEM_EFFECTS ; system_effect++){
      int effect_num = type->num_effects + system_effect;
      
      MyQSlider *slider = get_system_slider(system_effect);
      if (slider != NULL) // effect can be a checkbox.
        SLIDERPAINTER_set_automation_value_pointer(slider->_painter, get_effect_color(plugin, effect_num), &plugin->slider_automation_values[effect_num]);
    }

#if 0
    PluginWidget *plugin_widget = NULL;

    if (_plugin_widget->_plugin_widget != NULL)
      plugin_widget = _plugin_widget->_plugin_widget;

#ifdef WITH_FAUST_DEV
    else if (_plugin_widget->_faust_plugin_widget != NULL)
      plugin_widget = _plugin_widget->_faust_plugin_widget->_plugin_widget;
#endif

    //if (plugin_widget != NULL)
    //  plugin_widget->set_automation_value_pointers(plugin);
#endif
    
    if (_plugin_widget->_pd_plugin_widget != NULL){

      for(unsigned int i=0; i<_plugin_widget->_pd_plugin_widget->_controllers.size(); i++) {
        Pd_Controller_widget *c = _plugin_widget->_pd_plugin_widget->_controllers[i];

        MyQSlider *slider = c->value_slider;
        if (slider != NULL){
          int effect_num = slider->_effect_num;
          SLIDERPAINTER_set_automation_value_pointer(slider->_painter, get_effect_color(plugin, effect_num), &plugin->slider_automation_values[effect_num]);
        }
      }
    }
  }

  // Show or hide everything to the left of the "Controls Visible" column.
  // The patch section's own show/hide button stays visible.
  void update_patch_section_visibility(void)
  {
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin == NULL)
      return;

    // Half/Full mode hides these widgets itself. Do not bring them back here.
    if (_size_type != SIZETYPE_NORMAL)
      return;

    const bool show_patch = plugin->show_patch_gui;
    const int controls_index = effects_layout->indexOf(controlsWidget);

    for (int i = 0; i < controls_index; i++)
    {
      QWidget *widget = effects_layout->itemAt(i)->widget();
      if (widget == NULL || widget == patchSectionWidget)
        continue;

      bool widget_is_visible = show_patch;

      if (widget == browserWidget)
        widget_is_visible = show_patch && _sample_requester_widget != NULL;
      else if (widget == _sample_requester_widget)
        widget_is_visible = show_patch && plugin->show_browser_gui;

      widget->setVisible(widget_is_visible);
    }

    // The plugin widget is placed to the right of the "Controls Visible"
    // column, so it is not covered by the loop above.
    _plugin_widget->setVisible(show_patch && plugin->show_controls_gui);

    // Keep an expanding spacer available when the plugin widget is hidden,
    // either because "Controls Visible" is off or because the patch is hidden.
    spacer_holder->setVisible(!plugin->show_controls_gui || !show_patch);
  }

  // Show or hide the output section body. The narrow header column with the
  // "Visible" checkbox stays visible so the section can be expanded again.
  void update_outputs_visibility(void)
  {
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin == NULL)
      return;

    // Half/Full mode hides the outputs widget itself. Do not bring anything
    // back here; updateWidgets() is called again when returning to normal mode.
    if (_size_type != SIZETYPE_NORMAL)
      return;

    const bool is_visible = plugin->show_outputs_gui;
    outputs_body_widget->setVisible(is_visible);

    QFontMetrics fm(QApplication::font());
    const int fontheight = fm.height() + 3;
    const int max_width = fm.boundingRect("   Dry: 46%. Wet: 54%").width() * 1.3;

    if (is_visible) {
      outputs_widget->setMinimumWidth(max_width);
      outputs_widget->setMaximumWidth(max_width);
    } else {
      const int collapsed_width = fontheight + gridLayout->horizontalSpacing();
      outputs_widget->setMinimumWidth(collapsed_width);
      outputs_widget->setMaximumWidth(collapsed_width);
    }
  }

  void update_section_enabled_indicators(void)
  {
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin == NULL || plugin->type == NULL)
      return;

    const SoundPluginType *type = plugin->type;
    const int num_effects = type->num_effects;
    const bool bypassed = is_bypassed(plugin);

    const bool compressor_on = PLUGIN_get_effect_value(plugin, num_effects + EFFNUM_COMP_ONOFF, VALUE_FROM_PLUGIN) >= 0.5f;
    const QColor compressor_color = get_qcolor(get_effect_color(plugin, num_effects + EFFNUM_COMP_ONOFF));

    QString compressor_tooltip;
    if (!compressor_on)
      compressor_tooltip = "Compressor is disabled";
    else if (bypassed)
      compressor_tooltip = "Compressor is enabled (the instrument is bypassed)";
    else
      compressor_tooltip = "Compressor is enabled";

    _compressor_enabled_indicator->set_state(compressor_on, bypassed, compressor_color, compressor_tooltip);

    const int eq_onoff_effects[] = {
      EFFNUM_LOWPASS_ONOFF,
      EFFNUM_HIGHPASS_ONOFF,
      EFFNUM_EQ1_ONOFF,
      EFFNUM_EQ2_ONOFF,
      EFFNUM_LOWSHELF_ONOFF,
      EFFNUM_HIGHSHELF_ONOFF
    };

    int num_active_bands = 0;
    for (int system_effect : eq_onoff_effects)
    {
      if (PLUGIN_get_effect_value(plugin, num_effects + system_effect, VALUE_FROM_PLUGIN) >= 0.5f)
        num_active_bands++;
    }

    const bool equalizer_on = num_active_bands > 0;
    // Keep the equalizer light blue, distinct from the compressor light and
    // from the per-band automation colors.
    const QColor equalizer_color = get_qcolor(AUTOMATION4_COLOR_NUM);

    QString equalizer_tooltip;
    if (!equalizer_on)
      equalizer_tooltip = "Equalizer is disabled";
    else
    {
      equalizer_tooltip = QString("Equalizer is enabled (%1 active band%2)")
        .arg(num_active_bands)
        .arg(num_active_bands == 1 ? "" : "s");
      if (bypassed)
        equalizer_tooltip += " (the instrument is bypassed)";
    }

    _equalizer_enabled_indicator->set_state(equalizer_on, bypassed, equalizer_color, equalizer_tooltip);
  }

  void updateWidgets(void){
    radium::ScopedGeneration scoped_update(_is_updating);
    
    //printf("updateWidgets %s\n", _patch->name);

    update_section_enabled_indicators();
    set_arrow_style(controlsArrow, false);
    set_arrow_style(arrow2, false);
    set_arrow_style(arrow3);
    set_arrow_style(arrow4);
    set_arrow_style(arrow5);
    set_arrow_style(arrow6);
    set_arrow_style(arrow8);
    set_arrow_style(arrow9);
    set_arrow_style(arrow10);
    set_arrow_style(arrow7, false);
    set_arrow_style(browserArrow, false);
    set_arrow_style(mixerstripArrow, false);
    if(pipe_label!=NULL)
      set_arrow_style(pipe_label,false);

    QFontMetrics fm(QApplication::font());
    int fontheight = fm.height() + 3;

    patchSectionWidget->setFixedWidth(fontheight);
    browserWidget->setFixedWidth(fontheight);
    controlsWidget->setFixedWidth(fontheight);
    compressorWidget->setFixedWidth(fontheight);
    equalizerWidget->setFixedWidth(fontheight);
    mixerstripWidget->setFixedWidth(fontheight);
    arrow3->setFixedWidth(fontheight);
    show_outputs->setFixedWidth(fontheight);
    gridLayout->setColumnMinimumWidth(0, fontheight);

    _compressor_enabled_indicator->setFixedHeight(std::max(8, fontheight / 2));
    _equalizer_enabled_indicator->setFixedHeight(std::max(8, fontheight / 2));
    
    /*
    show_compressor->setFixedWidth(fontheight);
    show_equalizer->setFixedWidth(fontheight);
    show_browser->setFixedWidth(fontheight);
    show_controls->setFixedWidth(fontheight);
    */
    /*
    show_compressor->setFixedWidth(controlsArrow->width());
    show_equalizer->setFixedWidth(controlsArrow->width());
    show_browser->setFixedWidth(browserArrow->width());
    show_controls->setFixedWidth(controlsArrow->width());
    */
    

    updateSlider(EFFNUM_BUS1);
    updateSlider(EFFNUM_BUS2);
    updateSlider(EFFNUM_BUS3);
    updateSlider(EFFNUM_BUS4);
    updateSlider(EFFNUM_BUS5);
    updateSlider(EFFNUM_DRYWET);
    updateSlider(EFFNUM_INPUT_VOLUME);
    updateSlider(EFFNUM_VOLUME);
    updateSlider(EFFNUM_OUTPUT_VOLUME);
    updateSlider(EFFNUM_PAN);

    updateSlider(EFFNUM_LOWPASS_FREQ);
    updateSlider(EFFNUM_HIGHPASS_FREQ);
    updateSlider(EFFNUM_EQ1_FREQ);
    updateSlider(EFFNUM_EQ1_GAIN);
    updateSlider(EFFNUM_EQ2_FREQ);
    updateSlider(EFFNUM_EQ2_GAIN);
    updateSlider(EFFNUM_LOWSHELF_FREQ);
    updateSlider(EFFNUM_LOWSHELF_GAIN);
    updateSlider(EFFNUM_HIGHSHELF_FREQ);
    updateSlider(EFFNUM_HIGHSHELF_GAIN);
    updateSlider(EFFNUM_DELAY_TIME);
    updateSlider(EFFNUM_PITCH_PITCH);

    updateChecked(input_volume_onoff, EFFNUM_INPUT_VOLUME_ONOFF);
    updateChecked(mute_button, EFFNUM_VOLUME_ONOFF);
    updateChecked(output_volume_onoff, EFFNUM_OUTPUT_VOLUME_ONOFF);

    updateBusCheckboxes(true);
    
    updateChecked(panning_onoff, EFFNUM_PAN_ONOFF);
    updateChecked(bypass_button, EFFNUM_EFFECTS_ONOFF);
    updateChecked(solo_button, EFFNUM_SOLO_ONOFF);

    updateChecked(lowpass_onoff, EFFNUM_LOWPASS_ONOFF);
    updateChecked(highpass_onoff, EFFNUM_HIGHPASS_ONOFF);
    updateChecked(eq1_onoff, EFFNUM_EQ1_ONOFF);
    updateChecked(eq2_onoff, EFFNUM_EQ2_ONOFF);
    updateChecked(lowshelf_onoff, EFFNUM_LOWSHELF_ONOFF);
    updateChecked(highshelf_onoff, EFFNUM_HIGHSHELF_ONOFF);
    updateChecked(rightdelay_onoff, EFFNUM_DELAY_ONOFF);

    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;

    for(int system_effect=EFFNUM_INPUT_VOLUME;system_effect<NUM_SYSTEM_EFFECTS;system_effect++){
      MyQSlider *slider = get_system_slider(system_effect);
      if(slider!=NULL){
        int effect_num = type->num_effects + system_effect;
        slider->_effect_num = effect_num;
        slider->_patch.set(_patch.data());
      }

      MyQCheckBox *checkbox = get_system_checkbox(system_effect);
      if(checkbox!=NULL){
        int effect_num = type->num_effects + system_effect;
        checkbox->_effect_num = effect_num;
        checkbox->_patch.set(_patch.data());
      }

      if(slider!=NULL && checkbox!=NULL)
        RError("weird");
    }

    update_all_ab_buttons();

#if 0 //ndef RELEASE
    static int checknum;
    //    PLAYER_lock();
    fprintf(stderr,"\n\n     STARTING CHECK %d\n",checknum);
        
    const radium::Vector2<SoundProducer*> *org_all_sp = MIXER_get_all_SoundProducers();
    //void *elements1=org_all_sp->elements;
    int size = org_all_sp->size();
    QVector<SoundProducer*> sps;

    for(int n=0;n<size;n++)
      //    for (auto *sp : *all_sp)
      sps.push_back(org_all_sp->at(n));//[n]);//->elements[n]);

    for(int i = 0 ; i < 50000 ; i ++){
      const radium::Vector2<SoundProducer*> *all_sp = MIXER_get_all_SoundProducers();
      //void *elements2=all_sp->elements;
      R_ASSERT(all_sp->size() == size);
      
      for(int n=0;n<size;n++){
        SoundProducer *sp1 = sps[n];
        //SoundProducer *sp2 = all_sp->at(n);//[n];//((SoundProducer**)elements1)[n];//org_all_sp->elements[n];
        SoundProducer *sp2 = all_sp->elements[n];//at(n);//[n];//((SoundProducer**)elements1)[n];//org_all_sp->elements[n];
        if (sp1 != sp2){
          SoundPlugin *p1 = SP_get_plugin(sp1);
          SoundPlugin *p2 = SP_get_plugin(sp2);
          fprintf(stderr,"org_all_sp: %p, all_sp: %p, sp1: %p, sp2: %p. plug1: %s, plug2: %s\n",sp1,sp2,sp1,sp2,p1==NULL?"(null)":p1->patch->name,p2==NULL?"(null)":p2->patch->name);
          abort();
        }
        R_ASSERT(sps[n]==all_sp->at(n));//elements[n]);
      }
      
      //SP_get_SoundProducer(plugin);
    }
    fprintf(stderr,"\n\n     FINISHING CHECK %d\n",checknum++);
    //    PLAYER_unlock();
#endif
    
    //int num_inputs = type->num_inputs;
    int num_outputs = type->num_outputs;

    if(num_outputs>0){
      bool effects_are_on = ATOMIC_GET(plugin->effects_are_on);

      // In Half/Full mode, don't disable any widgets when the instrument
      // is bypassed.
      const bool enable_widgets = effects_are_on || _size_type != SIZETYPE_NORMAL;
      
      input_volume_layout->setEnabled(enable_widgets);
      
      if(plugin->type->num_inputs>0)
        _plugin_widget->setEnabled(enable_widgets);
      
      filters_widget->setEnabled(enable_widgets);
      
      volume_widget->setEnabled(enable_widgets);

      pitch_slider->setEnabled(plugin->pitch_type!=SPT_DISABLED);
      
      if (root->song->include_pan_and_dry_in_wet_signal){
        bool pan_is_on = enable_widgets && PLUGIN_get_effect_value(plugin, type->num_effects + EFFNUM_PAN_ONOFF, VALUE_FROM_PLUGIN) >= 0.5f;
        bool width_is_on = enable_widgets && PLUGIN_get_effect_value(plugin, type->num_effects + EFFNUM_DELAY_ONOFF, VALUE_FROM_PLUGIN) >= 0.5f;
        
        panning_slider->setEnabled(pan_is_on);
        rightdelay_slider->setEnabled(width_is_on);

        panning_onoff->setEnabled(enable_widgets);
        rightdelay_onoff->setEnabled(enable_widgets);
      }
      
      drywet_slider->setEnabled(enable_widgets);
    }

    _comp_widget->update_gui();

    show_patch->setChecked(plugin->show_patch_gui);
    show_browser->setChecked(plugin->show_browser_gui);
    show_controls->setChecked(plugin->show_controls_gui);
    show_equalizer->setChecked(plugin->show_equalizer_gui);
    show_compressor->setChecked(plugin->show_compressor_gui);
    show_mixer_strip->setChecked(plugin->show_mixer_strip_gui);
    show_outputs->setChecked(plugin->show_outputs_gui);

    update_mixer_strip(plugin->show_mixer_strip_gui);
    update_patch_section_visibility();
    update_outputs_visibility();

    switch(plugin->pitch_type){
      case SPT_DISABLED:
        pitch_type_button->setText("");
        break;
        
      case SPT_ONLY_LEFT:
        pitch_type_button->setText("L");
        break;
        
      case SPT_ONLY_RIGHT:
        pitch_type_button->setText("R");
        break;
        
      case SPT_ALL_CHANNELS:
        pitch_type_button->setText("A");
        break;
        
      case SPT_INVERTED_CHANNELS:
        pitch_type_button->setText("I");
        break;
    }

    {
      pitch_type_button->setMinimumWidth(rightdelay_onoff->width());
      pitch_type_button->setMaximumWidth(rightdelay_onoff->width());
    }

    {
      QFontMetrics fm(QApplication::font());
      int max_width = fm.boundingRect("   Eq2 F.: 20000.0 Hz").width() * 1.3;
      filters_widget->setMaximumWidth(max_width);
      filters_widget->setMinimumWidth(max_width);
    }
    
    _patch_widget->updateWidgets();

    if(_sample_requester_widget != NULL){
      _sample_requester_widget->updateWidgets();
    }

    update();
  }

  void set_plugin_value(int sliderval, int system_effect){
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + system_effect;

    if (_is_updating==0)
      PLUGIN_set_effect_value(plugin, -1, effect_num, sliderval/10000.0f, STORE_VALUE, FX_single, EFFECT_FORMAT_SCALED);

    updateSliderString(system_effect);
  }

  bool set_bus_value(SoundProducer *bus, bool val){
    if (_is_updating > 0)
      return true;

    if (bus==NULL){
      R_ASSERT_NON_RELEASE(g_is_starting_up);
      return false;
    }

    struct Patch *from = _patch.data();
    struct Patch *to = const_cast<Patch*>(SP_get_plugin(bus)->patch);

    if (from==NULL || to==NULL){
      R_ASSERT_NON_RELEASE(false);
      return false;
    }

    if (val && !CONNECTION_can_connect(from, to)) {
      showAsyncMessage(talloc_format("Can not send audio from \"%s\" to \"%s\" because it would create a feedback loop.", from->name, to->name));
      return false;
    }

    ADD_UNDO(MixerConnections_CurrPos());
    
    if (val) {
      MW_connect(from, to, ConnectionType::IS_SEND);

      if (!MW_are_connected(from, to)) {
        showAsyncMessage(talloc_format("Can not send audio from \"%s\" to \"%s\".", from->name, to->name));
        return false;
      }
    } else {
      MW_disconnect(from, to);
    }

    return true;
  }

  void handle_bus_onoff(QAbstractButton *checkbox, QSlider *slider, SoundProducer *bus, bool val){
    if (set_bus_value(bus, val)) {
      slider->setEnabled(val);
    } else {
      QSignalBlocker blocker(checkbox);
      checkbox->setChecked(false);
      slider->setEnabled(false);
    }
  }
  
private:

  void close_mixer_strip(void){
    if (_mixerstrip_guinum >= 0){
      int64_t guinum = _mixerstrip_guinum;
      _mixerstrip_guinum = -1;
      if (gui_isOpen(guinum))
        gui_close(guinum);
    }
  }

  void update_mixer_strip(bool should_be_visible){
    if (should_be_visible){
      if (_mixerstrip_guinum < 0 || !gui_isOpen(_mixerstrip_guinum)){
        _mixerstrip_guinum = -1;

        if (instrumentIsOpenAndAudio(_patch->id)){
          int strip_height = height();
          if (strip_height < 100)
            strip_height = 400;

          int64_t guinum = MIXERSTRIP_create_instrument_widget(_patch->id, 100 * g_gfx_scale, strip_height);
          if (guinum >= 0){
            QWidget *mixer_strip_widget = API_gui_get_widget(guinum);
            if (mixer_strip_widget != NULL){
              mixer_strip_layout->addWidget(mixer_strip_widget);
              _mixerstrip_guinum = guinum;
            }else{
              gui_close(guinum);
            }
          }
        }
      }

      if (_mixerstrip_guinum >= 0)
        mixer_strip_container->setVisible(_size_type == SIZETYPE_NORMAL);
      else
        mixer_strip_container->hide();

    }else{
      close_mixer_strip();
      mixer_strip_container->hide();
    }
  }

  QVector<QWidget*> hidden_widgets;
  int height_before_large;
  int minimum_height_before_large = -1;
  bool _is_hiding = false;

  void set_half_height(void){
    setFixedHeight(g_main_window->height() / 2);
  }

  // enable for faust and multiband
  void show_large(SizeType new_size_type){
    printf("show_large\n");

    R_ASSERT_RETURN_IF_FALSE(new_size_type!=_size_type);
    R_ASSERT_RETURN_IF_FALSE(new_size_type!=SIZETYPE_NORMAL);

    if (_size_type==SIZETYPE_NORMAL){
      hidden_widgets.clear();

      height_before_large = height();

      // Remember the normal-mode minimum height, so we can go straight back
      // to it when leaving Half/Full mode. Do not overwrite a valid stored
      // value with the temporary minimum used while the widget is hidden.
      if (minimum_height_before_large <= 0 || minimumHeight() > 10)
        minimum_height_before_large = minimumHeight();
      
      for (int i = 0; i < effects_layout->count(); ++i){
        QWidget *widget = effects_layout->itemAt(i)->widget();
        if (widget != NULL){
          if (widget != _plugin_widget && widget != _sample_requester_widget && widget->isVisible()){
            widget->hide();
            hidden_widgets.push_back(widget);
        }
        }
      }
    }

    if (instrumentInMixer())
      MW_instrument_widget_set_size(this, _size_type, new_size_type);

    if (new_size_type==SIZETYPE_HALF) {

      if (!instrumentInMixer())
        set_half_height();
      
    } else {
      setMinimumHeight(0);
      setMaximumHeight(16777214);//g_main_window->height());
    }

    // Move the mute/solo/bypass buttons into the plugin widget header,
    // right next to the "Random" button, so they remain available in
    // Half/Full mode where the outputs widget (their normal place) is
    // hidden. Inserting in order is idempotent, so this also works when
    // switching between Half and Full mode.
    {
      QHBoxLayout *header_layout = _plugin_widget->horizontalLayout_2;

      // Move the instrument selection button (normally placed in the patch
      // section header) to the left edge of the plugin widget header, since
      // the patch section is hidden in Half/Full mode. Use a fixed index so
      // the order is idempotent when switching directly between Half and
      // Full mode.
      header_layout->insertWidget(0, _patch_widget->select_instrument);
      _patch_widget->select_instrument->show();

      // The instrument name input widget is normally placed in the patch
      // section header as well. Move it next to the selection button so that
      // the instrument name can still be seen and edited in Half/Full mode.
      header_layout->insertWidget(1, _patch_widget->name_widget);
      _patch_widget->name_widget->show();

      // The plugin widget header is much wider than the patch section header,
      // so limit the name input to the width of 32 characters.
      {
        constexpr int num_name_chars = 32;
        const QFontMetrics fm(_patch_widget->name_widget->font());
        _patch_widget->name_widget->setMaximumWidth(fm.horizontalAdvance('9') * num_name_chars + 10);
      }

      const int pos = header_layout->indexOf(_plugin_widget->random100_button) + 1;

      header_layout->insertWidget(pos, mute_button);
      header_layout->insertWidget(pos + 1, solo_button);
      header_layout->insertWidget(pos + 2, bypass_button);

      mute_button->show();
      solo_button->show();
      bypass_button->show();
    }

    _size_type = new_size_type;

    // Refresh the enabled states of all widgets: in Half/Full mode no
    // widgets are disabled by bypass, so if the instrument was bypassed
    // while in normal mode, everything must be re-enabled now.
    updateWidgets();
  }

  void show_small(void){
    printf("show_small\n");

    R_ASSERT_RETURN_IF_FALSE(_size_type!=SIZETYPE_NORMAL);

    if (instrumentInMixer())
      MW_instrument_widget_set_size(this, _size_type, SIZETYPE_NORMAL);
    
    _size_type = SIZETYPE_NORMAL;

    if (!_is_hiding && minimum_height_before_large > 0) {
      setMinimumHeight(minimum_height_before_large);
      minimum_height_before_large = -1;
    } else {
      setMinimumHeight(10);
    }
    setMaximumHeight(16777214);
    //resize(width(), height_before_large);
    
    for (auto *widget : hidden_widgets)
      widget->show();
    
    hidden_widgets.clear();

    // Move the mute/solo/bypass buttons back to their normal place in the
    // outputs widget. (They become visible again when the outputs widget
    // was re-shown by the loop above.)
    {
      // Move the instrument selection button back to the patch section header.
      patchSectionLayout->insertWidget(0, _patch_widget->select_instrument);
      _patch_widget->select_instrument->show();

      // Move the instrument name input widget back to the patch section header.
      _patch_widget->horizontalLayout->insertWidget(
          _patch_widget->horizontalLayout->indexOf(_patch_widget->through_onoff),
          _patch_widget->name_widget);
      _patch_widget->name_widget->show();

      // Remove the Half/Full mode width limitation. In normal mode the patch
      // section header itself determines the width.
      _patch_widget->name_widget->setMaximumWidth(QWIDGETSIZE_MAX);

      horizontalLayout_8->insertWidget(0, mute_button);
      horizontalLayout_8->insertWidget(1, solo_button);
      horizontalLayout_8->insertWidget(2, bypass_button);
    }

    // Refresh the enabled states of all widgets (in normal mode bypass
    // disables the effect widgets again).
    updateWidgets();
  }

  void hide_non_instrument_widgets(void){
    /*
    GFX_HideEditor();
    GFX_HideMixer();
    GFX_PlayListWindowToBack();
    */
    if (instrumentInMixer()){
      MW_hide_non_instrument_widgets();
    } else {
      hideUpperPartOfMainWindow();
    }

    MW_disable_include_instrument_checkbox();
  }

  void show_non_instrument_widgets(void){

    if (instrumentInMixer()){
      MW_show_non_instrument_widgets();
    } else {
      showUpperPartOfMainWindow();
    }

    MW_enable_include_instrument_checkbox();
    
    /*
    GFX_ShowEditor();
    GFX_ShowMixer();
    GFX_PlayListWindowToFront();
    */
  }

  
public:

  // Note: May be called from the destructor (new_size_type=SIZETYPE_NORMAL when called from the destructor)
  void change_height(SizeType new_size_type)
  {
    if (new_size_type==_size_type)
    {
      // The faust plugin widget keeps its own size state, and its hide/show
      // events are suppressed while loading, so it can get out of sync with
      // this widget. Keep it in sync even when we early-return.
#ifdef WITH_FAUST_DEV
      if (_plugin_widget->_faust_plugin_widget != NULL)
        _plugin_widget->_faust_plugin_widget->change_height(new_size_type);
#endif
      return;
    }

    if(isVisible())
      _patch->widget_height_type = new_size_type;
    
    if (new_size_type==SIZETYPE_FULL)
      hide_non_instrument_widgets();    
    else if (_size_type == SIZETYPE_FULL)
      show_non_instrument_widgets();

    if (new_size_type==SIZETYPE_NORMAL)
      SEQUENCER_show_because_instrument_widget_is_large();
    else {
      if (!instrumentInMixer())
        SEQUENCER_hide_because_instrument_widget_is_large();
    }
    
    if (new_size_type==SIZETYPE_NORMAL)
      show_small();
    else
      show_large(new_size_type);
    
#ifdef WITH_FAUST_DEV
    if (_plugin_widget->_faust_plugin_widget != NULL)
      _plugin_widget->_faust_plugin_widget->change_height(new_size_type);
#endif

    if (new_size_type==SIZETYPE_NORMAL && !instrumentInMixer())
      S7CALL2(void_void,"FROM_C-minimize-lowertab");
  }

  void hideEvent(QHideEvent * event) override
  {
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin != NULL)
      ATOMIC_SET(plugin->is_visible, false);

    _size_type_before_hidden = _size_type;
    
    if(_size_type != SIZETYPE_NORMAL)
    {
      // Only overwrite the saved size type if the widget was actually in
      // Half or Full mode. If the widget is hidden while still in normal
      // mode (for instance while loading a song), the saved state must be
      // kept so that half/full mode is entered the next time the widget is
      // shown.
      _patch->widget_height_type = _size_type;
      _is_hiding = true;
      change_height(SIZETYPE_NORMAL);
      _is_hiding = false;
      //show_small();  // If not, all instrument widgets will have large height.
    }
  }
  
  void showEvent(QShowEvent * event) override
  {
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin != NULL)
      ATOMIC_SET(plugin->is_visible, true);
    
    // Restore the saved size type. The saved patch state is authoritative
    // since _size_type_before_hidden can be clobbered by a hide event that
    // happens before half/full mode has ever been entered (for instance
    // while loading a song).
    const SizeType restore_type = _patch->widget_height_type != SIZETYPE_NORMAL
                                    ? _patch->widget_height_type
                                    : _size_type_before_hidden;
    
    if (restore_type != SIZETYPE_NORMAL)
      change_height(restore_type);
    else if (!instrumentInMixer())
      S7CALL2(void_void,"FROM_C-minimize-lowertab");

    // Start the height auto-fit immediately instead of waiting for the next
    // Instruments_widget timer tick. Defer it so the layout has been updated.
    QTimer::singleShot(0, this, [this]{
      if (isVisible())
        adjust_height_to_fit_content();
    });

    //      show_large();
  }


  void update_all_ab_buttons(void){
    radium::ScopedGeneration scoped_update(_is_updating);

    ab_reset_button->setMinimumWidth(_ab_checkbox_width);
    ab_reset_button->setMaximumWidth(_ab_checkbox_width);

    update_ab_button(ab0, 0);
    update_ab_button(ab1, 1);
    update_ab_button(ab2, 2);
    update_ab_button(ab3, 3);
    update_ab_button(ab4, 4);
    update_ab_button(ab5, 5);
    update_ab_button(ab6, 6);
    update_ab_button(ab7, 7);
    
    if(_plugin_widget != NULL)
      _plugin_widget->update_ab_buttons();
  }

  int _ab_checkbox_width = -1;

  void update_ab_button(MyQCheckBox *checkbox, int num){
    radium::ScopedGeneration scoped_update(_is_updating);
    
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    checkbox->_show_enabled_marker = false;
    
    QString c = QString("ABCDEFGH"[num]);

    bool is_selected=plugin->curr_ab_num==num || plugin->ab_is_valid[num];
    
    if (is_selected)
      checkbox->setText(c+"*");
    else
      checkbox->setText(c);

    /*
    if (!is_selected && _ab_checkbox_width==-1){
      checkbox->adjustSize();
      _ab_checkbox_width = checkbox->width();
    }
    */
    
    checkbox->setMinimumWidth(_ab_checkbox_width);
    checkbox->setMaximumWidth(_ab_checkbox_width);
  }

  MyQCheckBox *get_ab_checkbox(int num){
    if (num<0 || num >= 8){
      R_ASSERT(false);
      num=0;
    }
    MyQCheckBox *array[] = {ab0,ab1,ab2,ab3,ab4,ab5,ab6,ab7};
    return array[num];
  }
  
  bool arrgh = false;
  
  void ab_pressed(int num, bool val){
    if (_is_updating > 0)
      return;
    
    MyQCheckBox *checkbox = get_ab_checkbox(num);
    
    if (arrgh==false) {

      arrgh=true;
      
      //printf("   AB_PRESSED. Num: %d. Val: %d\n", num, val);

      if (val==true){

        SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
        if (plugin==NULL) return;
        
        PLUGIN_change_ab(plugin, num);

        if (_plugin_widget != NULL){
          _plugin_widget->_ignore_checkbox_stateChanged = true; { // Note to Qt developers: 'setChecked' should have an optional arguments whether to send signal to callbacks.
            
            _plugin_widget->ab_a->setChecked(num==0);
            _plugin_widget->ab_b->setChecked(num==1);
            /*          
                        ab0->setChecked(num==0);
                        ab1->setChecked(num==1);
                        ab2->setChecked(num==2);
                        ab3->setChecked(num==3);
                        ab4->setChecked(num==4);
                        ab5->setChecked(num==5);
                        ab6->setChecked(num==6);
                        ab7->setChecked(num==7);
            */
          }_plugin_widget->_ignore_checkbox_stateChanged = false;      
        }
        
      }

      update_ab_button(checkbox, num);

      arrgh=false;
    }
    
  }

public slots:

  void on_ab_reset_button_clicked(){
    if (_is_updating > 0)
      return;
    
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    PLUGIN_reset_ab(plugin,-1);
    update_all_ab_buttons();
  }

  void on_ab0_toggled(bool val){ab_pressed(0, val);}
  void on_ab1_toggled(bool val){ab_pressed(1, val);}
  void on_ab2_toggled(bool val){ab_pressed(2, val);}
  void on_ab3_toggled(bool val){ab_pressed(3, val);}
  void on_ab4_toggled(bool val){ab_pressed(4, val);}
  void on_ab5_toggled(bool val){ab_pressed(5, val);}
  void on_ab6_toggled(bool val){ab_pressed(6, val);}
  void on_ab7_toggled(bool val){ab_pressed(7, val);}
  
  
  
#if 0
  void on_arrow1_toggled(bool val){
    _plugin_widget->setVisible(val);
  }

  void on_arrow2_toggled(bool val){
    filters_widget->setVisible(val);
  }

  void on_arrow3_toggled(bool val){
    outputs_widget1->setVisible(val);
    outputs_widget2->setVisible(val);
  }
#endif

  void on_show_browser_toggled(bool val){
    if (_is_updating > 0)
      return;
    
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + EFFNUM_BROWSER_SHOW_GUI;
    PLUGIN_set_effect_value(plugin, -1, effect_num, val==true?1.0:0.0, STORE_VALUE, FX_single, EFFECT_FORMAT_SCALED);
    update_patch_section_visibility();
  }

  void on_show_patch_toggled(bool val){
    if (_is_updating > 0)
      return;
    
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + EFFNUM_PATCH_SHOW_GUI;
    PLUGIN_set_effect_value(plugin, -1, effect_num, val==true?1.0:0.0, STORE_VALUE, FX_single, EFFECT_FORMAT_SCALED);
    update_patch_section_visibility();
  }

  void on_show_outputs_toggled(bool val){
    if (_is_updating > 0)
      return;

    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;

    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + EFFNUM_OUTPUTS_SHOW_GUI;
    PLUGIN_set_effect_value(plugin, -1, effect_num, val==true?1.0:0.0, STORE_VALUE, FX_single, EFFECT_FORMAT_SCALED);
    update_outputs_visibility();
  }

  void on_show_controls_toggled(bool val){
    if (_is_updating > 0)
      return;
    
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + EFFNUM_CONTROLS_SHOW_GUI;
    PLUGIN_set_effect_value(plugin, -1, effect_num, val==true?1.0:0.0, STORE_VALUE, FX_single, EFFECT_FORMAT_SCALED);
    update_patch_section_visibility();
  }

  void on_show_equalizer_toggled(bool val){
    if (_is_updating > 0)
      return;
    
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + EFFNUM_EQ_SHOW_GUI;
    PLUGIN_set_effect_value(plugin, -1, effect_num, val==true?1.0:0.0, STORE_VALUE, FX_single, EFFECT_FORMAT_SCALED);
    filters_widget->setVisible(val);
  }

  void on_show_compressor_toggled(bool val){
    if (_is_updating > 0)
      return;
    
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + EFFNUM_COMP_SHOW_GUI;
    PLUGIN_set_effect_value(plugin, -1, effect_num, val==true?1.0:0.0, STORE_VALUE, FX_single, EFFECT_FORMAT_SCALED);
    _comp_widget->setVisible(val);
  }

  void on_show_mixer_strip_toggled(bool val){
    if (_is_updating > 0)
      return;

    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;

    const SoundPluginType *type = plugin->type;
    int effect_num = type->num_effects + EFFNUM_MIXER_STRIP_SHOW_GUI;
    PLUGIN_set_effect_value(plugin, -1, effect_num, val==true?1.0:0.0, STORE_VALUE, FX_single, EFFECT_FORMAT_SCALED);
    update_mixer_strip(val);
  }

  void on_input_volume_onoff_toggled(bool val){
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_INPUT_VOLUME_ONOFF);
    input_volume_slider->setEnabled(val);
  }

  void on_mute_button_toggled(bool val){
    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;

    set_plugin_value(val==false ? 10000 : 0, EFFNUM_VOLUME_ONOFF);
    //volume_slider->setEnabled(!val);
    CHIP_update(plugin);
  }

  void on_output_volume_onoff_toggled(bool val){
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_OUTPUT_VOLUME_ONOFF);
    output_volume_slider->setEnabled(val);
  }

  
  void on_bus1_onoff_toggled(bool val){
    handle_bus_onoff(bus1_onoff, bus1_slider, MIXER_get_buses().bus1, val);
  }
  void on_bus2_onoff_toggled(bool val){
    handle_bus_onoff(bus2_onoff, bus2_slider, MIXER_get_buses().bus2, val);
  }
  void on_bus3_onoff_toggled(bool val){
    handle_bus_onoff(bus3_onoff, bus3_slider, MIXER_get_buses().bus3, val);
  }
  void on_bus4_onoff_toggled(bool val){
    handle_bus_onoff(bus4_onoff, bus4_slider, MIXER_get_buses().bus4, val);
  }
  void on_bus5_onoff_toggled(bool val){
    handle_bus_onoff(bus5_onoff, bus5_slider, MIXER_get_buses().bus5, val);
  }

  
  void on_bus1_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_BUS1);
  }
  void on_bus2_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_BUS2);
  }
  void on_bus3_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_BUS3);
  }
  void on_bus4_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_BUS4);
  }
  void on_bus5_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_BUS5);
  }

  // effects onoff / dry_wet

  void on_bypass_button_toggled(bool val){
    if(_is_updating==0)
      setInstrumentBypass(val, _patch->id);
  }

  void on_solo_button_toggled(bool val){
    if(_is_updating==0)
      setInstrumentSolo(val, _patch->id);
  }

  void on_drywet_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_DRYWET);
  }

  void on_input_volume_slider_valueChanged(int val){
    if (_is_updating > 0)
      return;
    
    if(_patch->patchdata != NULL) { // temp fix
      set_plugin_value(val, EFFNUM_INPUT_VOLUME);

      if (GFX_OS_patch_is_system_out(_patch.data()))
        OS_GFX_SetVolume(val);

      CHIP_update((SoundPlugin*)_patch->patchdata);
    }
  }

  void on_volume_slider_valueChanged(int val){
    if (_is_updating > 0)
      return;

    SoundPlugin *plugin = (SoundPlugin*)_patch->patchdata;
    if (plugin==NULL) return;
    
    set_plugin_value(val, EFFNUM_VOLUME);
    CHIP_update(plugin);
  }

  void on_output_volume_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_OUTPUT_VOLUME);
  }

  // lowpass 
  void on_lowpass_onoff_toggled(bool val){
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_LOWPASS_ONOFF);
    lowpass_freq_slider->setEnabled(val);
  }

  void on_lowpass_freq_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_LOWPASS_FREQ);
  }

  // highpass 
  void on_highpass_onoff_toggled(bool val){
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_HIGHPASS_ONOFF);
    highpass_freq_slider->setEnabled(val);
  }

  void on_highpass_freq_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_HIGHPASS_FREQ);
  }

  // eq1
  void on_eq1_onoff_toggled(bool val){
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_EQ1_ONOFF);
    eq1_freq_slider->setEnabled(val);
    eq1_gain_slider->setEnabled(val);
  }

  void on_eq1_freq_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_EQ1_FREQ);
  }

  void on_eq1_gain_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_EQ1_GAIN);
  }

  // eq2
  void on_eq2_onoff_toggled(bool val){
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_EQ2_ONOFF);
    eq2_freq_slider->setEnabled(val);
    eq2_gain_slider->setEnabled(val);
  }

  void on_eq2_freq_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_EQ2_FREQ);
  }

  void on_eq2_gain_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_EQ2_GAIN);
  }

  // lowshelf
  void on_lowshelf_onoff_toggled(bool val){
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_LOWSHELF_ONOFF);
    lowshelf_freq_slider->setEnabled(val);
    lowshelf_gain_slider->setEnabled(val);
  }

  void on_lowshelf_freq_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_LOWSHELF_FREQ);
  }

  void on_lowshelf_gain_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_LOWSHELF_GAIN);
  }

  // highshelf
  void on_highshelf_onoff_toggled(bool val){
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_HIGHSHELF_ONOFF);
    highshelf_freq_slider->setEnabled(val);
    highshelf_gain_slider->setEnabled(val);
  }

  void on_highshelf_freq_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_HIGHSHELF_FREQ);
  }

  void on_highshelf_gain_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_HIGHSHELF_GAIN);
  }

  // rightdelay
  void on_rightdelay_onoff_toggled(bool val){
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_DELAY_ONOFF);
    rightdelay_slider->setEnabled(val);
  }

  void on_rightdelay_slider_valueChanged(int val){
    set_plugin_value(val, EFFNUM_DELAY_TIME);
  }

  void on_pitch_type_button_pressed(void){
    S7CALL2(void_instrument,"FROM_C-pitch_type_button-pressed", _patch->id);
  }
  
  void on_pitch_slider_valueChanged(int val){
    //set_plugin_value(val==0.5 ? 0 : 10000, EFFNUM_PITCH_TYPE);
    set_plugin_value(val, EFFNUM_PITCH_PITCH);
  }

  // Volume

#if 0
  // Velocity

  void on_velocity_slider_valueChanged(int val)
  {
    _patch->standardvel = val*MAX_VELOCITY/10000;
  }
#endif


#if 0
  void on_velocity_onoff_stateChanged( int val)
  {
    if (val==Qt::Checked){
      velocity_slider->setEnabled(true);
      velocity_spin->setEnabled(true);;
    }else if(val==Qt::Unchecked){
      velocity_slider->setEnabled(false);
      velocity_spin->setEnabled(false);
    }
  }
#endif

  // Panning

  void on_panning_slider_valueChanged( int val)
  {
    set_plugin_value(val, EFFNUM_PAN);
  }

  void on_panning_onoff_toggled(bool val)
  {
    set_plugin_value(val==true ? 10000 : 0, EFFNUM_PAN_ONOFF);
    panning_slider->setEnabled(val);
  }
};

}

 
/*
static Pd_Plugin_widget *AUDIOWIDGET_get_pd_plugin_widget(Audio_instrument_widget *audio_instrument_widget){
  return audio_instrument_widget->_plugin_widget->_pd_plugin_widget;
}
*/

#ifdef WITH_FAUST_DEV
static Faust_Plugin_widget *AUDIOWIDGET_get_faust_plugin_widget(Audio_instrument_widget *audio_instrument_widget){
  return audio_instrument_widget->_plugin_widget->_faust_plugin_widget;
}
#endif

Sample_requester_widget *AUDIOWIDGET_get_sample_requester_widget(struct Patch *patch){
  return get_audio_instrument_widget(patch)->_sample_requester_widget;
}

void AUDIOWIDGET_change_height(struct Patch *patch, SizeType type){
  get_audio_instrument_widget(patch)->change_height(type);
}

void AUDIOWIDGET_toggle_size_type(struct Patch *patch, SizeType type){
  Audio_instrument_widget *w = get_audio_instrument_widget(patch);

  if (w==NULL || w->_plugin_widget==NULL)
    return;

  if (type==SIZETYPE_HALF)
    w->_plugin_widget->half_checkbox->setChecked(!w->_plugin_widget->half_checkbox->isChecked());

  else if (type==SIZETYPE_FULL)
    w->_plugin_widget->max_checkbox->setChecked(!w->_plugin_widget->max_checkbox->isChecked());
}

/*
SizeType AUDIOWIDGET_get_size_type(struct Patch *patch){
  return get_audio_instrument_widget(patch)->_size_type;
}
*/

void AUDIOWIDGET_set_ab(struct Patch *patch, int ab_num){
  auto *w = get_audio_instrument_widget(patch);

  switch(ab_num){
    case 0: w->ab0->setChecked(true); break;
    case 1: w->ab1->setChecked(true); break;
    case 2: w->ab2->setChecked(true); break;
    case 3: w->ab3->setChecked(true); break;
    case 4: w->ab4->setChecked(true); break;
    case 5: w->ab5->setChecked(true); break;
    case 6: w->ab6->setChecked(true); break;
    case 7: w->ab7->setChecked(true); break;
  }
}

void AUDIOWIDGET_redraw_ab(struct Patch *patch){
  get_audio_instrument_widget(patch)->update_all_ab_buttons();
}
  
#if 0
void AUDIOWIDGET_show_large(struct Patch *patch){
  get_audio_instrument_widget(patch)->show_large();
}

void AUDIOWIDGET_show_small(struct Patch *patch){
  get_audio_instrument_widget(patch)->show_small();
}
#endif

