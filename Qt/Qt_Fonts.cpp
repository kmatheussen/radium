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

#if USE_QT_VISUAL

#include <math.h>

#include <qfontdialog.h>
#include <qapplication.h>
#include <QTextStream>

#if defined(FOR_MACOSX) && __has_include(<QtGui/private/qfont_p.h>)
#include <QtGui/private/qfont_p.h>
#include <QtGui/private/qfontengine_p.h>
#include <typeinfo>
#include <cxxabi.h>
#endif

#include "../config/config.h"

#include "../common/nsmtracker.h"
#include "../common/settings_proc.h"
#include "../common/wblocks_proc.h"
#include "../common/OS_settings_proc.h"

#include "../embedded_scheme/s7extra_proc.h"

#include "EditorWidget.h"
#include "Qt_PopupMenu_proc.h"

#include "../OpenGL/GfxElements.h"
#include "../OpenGL/Render_proc.h"

#include "Qt_Fonts_proc.h"

static bool can_fit(const QFont &font, const QString &text, int flags, int width, int height){
    
  QFontMetrics fm(font);

  // Not an optimization. Seems like this test sometimes returns true even if the code below returns false.
  if (fm.boundingRect(text).width() < width && fm.height() < height)
    return true;

  QRect rect = fm.boundingRect(0, 0, width, height, flags, text);

  if (rect.width() >= width){
    return false;
  }
  
  if (rect.height() >= height){
    return false;
  }

  return true;
}

QFont GFX_getFittingFont(const QString &text, int flags, int width, int height){
#if 0
  using IntPair = QPair<int, int>;
  using ThreeInts = QPair<int, IntPair>;

  using Key = QPair<QString, ThreeInts>;
  
  const Key key = Key(text,ThreeInts(flags, IntPair(width,height)));
#else
  using Key = QString;

  Key key;

  QTextStream(&key) << width << "/" << height << "/" << flags << ":" << text;
#endif
  
  static QHash<Key, QFont> s_cache;

  static QFont s_font;

  if (s_font != qApp->font()){
    
    s_font = qApp->font();
    s_cache.clear();
    
  } else {

    auto it = s_cache.constFind(key);
    
    if (it != s_cache.constEnd())
      return it.value();

  }
  
  int pointSize = s_font.pointSize();

  QFont the_font(s_font);

  //return the_font;
  
  for(int size = pointSize; size > 3; size--){
    if(size != pointSize)
      the_font.setPointSize(size);

    if (can_fit(the_font, text, flags, width, height))
      break;
  }

  s_cache[key] = the_font;

  //printf("Another fitting for %s: %d / %d / %d\n", text.toUtf8().constData(), flags, width, height);
  
  return the_font;
}

static QString split_text_by_lineshift(QString text, int num_splits, int num_possible_splits){
  if (num_splits==0)
    return text;
  
  const QChar space(' ');
  const int size = text.size();

  double inc = (double)num_possible_splits / (1.0 + num_splits);

  for(double fpos = floor(inc) ; fpos < num_possible_splits ; fpos += inc){
    int pos = round(fpos);

    int pos2 = 0;
    for(int i=0;i<size;i++){
      if (text.at(i) == space){
        if(pos2==pos){
          text = text.replace(i, 1, "\n");
          break;
        }
        pos2++;
      }
    }    
  }

  return text;
}

static QString getFittingText_raw(const QFont &font, const QString &text, const int flags, bool wrap_lines, const int width, const int height){

  if (can_fit(font, text, flags, width, height))
    return text;

  int n = 1;

  QString org(text);
  QString ret = org;


  // Wrap manually. Qt::TextWrapAnywhere behaves weird.
  if (wrap_lines){
    int max_possible_lineshifts = text.count(" ");

    QFontMetrics fm(font);
    QRectF rect = fm.boundingRect(0, 0, width, height, flags, QString(org).replace("\n", " "));
    
    int max_num_lineshifts = R_MIN(max_possible_lineshifts, height / ceil(rect.height()));
    
    for(int i = 1 ; i < max_num_lineshifts ; i++){
      ret = split_text_by_lineshift(org, i, max_possible_lineshifts);
      //printf(" Split %d: -%s-\n", i, ret.toUtf8().constData());
      if (can_fit(font, ret, flags, width, height))
        return ret;
    }

    org = ret;
  }
  
  int safety = 1000;

  do{
    if (n>=text.size()+1)
      break;
    
    if ((safety--)==0){
      printf("org: -%s-. ret: -%s-. n: %d\n", text.toUtf8().constData(), ret.toUtf8().constData(), n);
#if !defined(RELEASE)
      abort();
#endif
      break;
    }
    
    ret = QString(org).remove(text.size()-n,n) + "..";
    if (ret.size()==2)
      break;

    //printf("org: \"%s\". ret: \"%s\". n: %d\n", text.toUtf8().constData(), ret.toUtf8().constData(), n);

    n++;
    
  }while(false==can_fit(font, ret, flags, width, height));
  
  return ret;
}

QString GFX_getFittingText(const QFont &font, const QString &text, const int flags, bool wrap_lines, const int width, const int height){
  using Key = QPair<QFont,QString>;

  static QHash<Key,QString> s_cache;

  Key key = Key(font, QString::number(flags) + "/" + QString::number(width) + "/" + QString::number(height) + (wrap_lines ? "/" : ":") + text);

  auto it = s_cache.constFind(key);

  if (it != s_cache.constEnd())
    return it.value();

  QString ret = getFittingText_raw(font, text, flags, wrap_lines, width, height);

  s_cache.insert(key, ret);

  return ret;
}

void setFontValues(struct Tracker_Windows *tvisual){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;


#if !USE_OPENGL    
  editor->cursorbuffer_painter->setFont(editor->font);
  //editor->paintbuffer_painter->setFont(editor->font);
#endif
  
  GE_set_font(editor->font);

  const QFont &font = editor->font;

  QFont hinted_font(font);
  hinted_font.setHintingPreference(QFont::PreferFullHinting);
  QFontMetrics fm(hinted_font);

  tvisual->fontwidth      = fm.horizontalAdvance("#") + 1;
  tvisual->org_fontheight = fm.height() - 2;
  tvisual->fontheight     = tvisual->org_fontheight;

  tvisual->must_redraw = true;
}

static void updateAllFonts(QObject *object, const QFont &old_font, const QFont &new_font){
  if(object != NULL){

    QWidget *widget = qobject_cast<QWidget*>(object);

    bool is_font_dialog = widget!=NULL && qobject_cast<QFontDialog*>(widget->window())!=NULL;
  
    if (!is_font_dialog){
      //      if (widget!=NULL && widget->font()==old_font){
      if(widget!=NULL){
        widget->setFont(new_font);
        widget->update();
      }
    }

    for(auto *c : object->children())
      updateAllFonts(c, old_font, new_font);
  }
}

void GFX_SetSystemFont(QFont font){
  QFont old_font = QApplication::font();
  
  QApplication::setFont(font);
  qApp->setFont(font);

  //printf("Raw font name: \"%s\". family name: %s, style: %s\n",font.rawName().toUtf8().constData(),font.family().toUtf8().constData(),font.styleName().toUtf8().constData());

  {
    QFont write_font = font;
#if 0 //FOR_MACOSX
    font.setPointSize(font.pointSize()*72.0/96.0); // macs have dpi of 72, while linux and mac have 96.
#endif    
    SETTINGS_write_string("system_font_qt6",write_font.toString());
  }
  
  SETTINGS_write_string("system_font_style",font.styleName()); // toString doesn't seem to cover this.

  {
    struct Tracker_Windows *tvisual = root->song->tracker_windows;
    const QFont &font2=QApplication::font();
    QFontMetrics fm(font2);
    tvisual->systemfontheight=fm.height();
  }

  foreach (QWidget *widget, QApplication::allWidgets()) {
    updateAllFonts(widget, old_font, font);
    //widget->update();
  }

  GFX_clear_menu_cache();
  
  remakeMixerStrips(make_instrument(-1));

  S7CALL2(void_void,"FROM_C-minimize-lowertab");
}

void GFX_SetSystemFont(const char *fontdescr){
  QFont font;
  font.fromString(fontdescr);
  GFX_SetSystemFont(font);
}

const char *GFX_GetSystemFont(void){
  return talloc_strdup(qApp->font().toString().toUtf8().constData());
}

static void save_editor_font_to_config(struct Tracker_Windows *tvisual){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  SETTINGS_write_string("font_qt6",editor->font.toString().toUtf8().constData());
  SETTINGS_write_string("font_style",editor->font.styleName()); // toString doesn't seem to cover this.
}

void GFX_SetEditorFont(const char *fontdescr){
  struct Tracker_Windows *tvisual = root->song->tracker_windows;
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  QFont font;
  font.fromString(fontdescr);
  editor->font = font;
  setFontValues(tvisual);
  save_editor_font_to_config(tvisual);
  UpdateAllWBlockWidths(tvisual);
  GL_create(tvisual);
}

const char *GFX_GetEditorFont(void){
  struct Tracker_Windows *tvisual = root->song->tracker_windows;
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  return talloc_strdup(editor->font.toString().toUtf8().constData());
}

void GFX_ConfigSystemFont(void){
  obtain_keyboard_focus();
  QFont font = QFontDialog::getFont( 0, QApplication::font());
  release_keyboard_focus();

  GFX_SetSystemFont(font);
}


static char *GFX_SelectEditFont(struct Tracker_Windows *tvisual){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  obtain_keyboard_focus();
  editor->font = QFontDialog::getFont( 0, editor->font ) ;
  release_keyboard_focus();
  //editor->setFont(editor->font);

  //printf("Raw font name: \"%s\"\n",editor->font.rawName().toUtf8().constData());

  setFontValues(tvisual);
  UpdateAllWBlockWidths(tvisual);
  
  //SETTINGS_write_string("font_style",editor->font.styleName().toUtf8().constData()); // toString doesn't seem to cover this. (arrgh, there's a billion bugs in qt when it comes to font styles)
  return talloc_strdup((char*)editor->font.toString().toUtf8().constData());
}

void GFX_ConfigFonts(struct Tracker_Windows *tvisual){
  GFX_SelectEditFont(tvisual);
  save_editor_font_to_config(tvisual);
}

void GFX_ResetFontSize(struct Tracker_Windows *tvisual)
{
	QFont font(DEFAULT_EDITOR_FONT_FAMILY, DEFAULT_EDITOR_FONT_SIZE, DEFAULT_EDITOR_FONT_WEIGHT);

	{
		QString fontstring = SETTINGS_read_qstring("font_qt6","");
		if (fontstring != "")
			font.fromString(fontstring);
	}

  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  editor->font.setPointSize(font.pointSize());

  setFontValues(tvisual);
  UpdateAllWBlockWidths(tvisual);
}

void GFX_IncFontSize(struct Tracker_Windows *tvisual, int pixels){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  if(false && editor->font.pixelSize()!=-1){
    // not used
    editor->font.setPixelSize(editor->font.pixelSize()+pixels);
  }else{
    int org_size = editor->font.pointSize();
    for(int i=1;i<100;i++){
      int new_font_size = org_size+(i*pixels);
      if(new_font_size<2)
        return;
      editor->font.setPointSize(new_font_size);
      if(editor->font.pointSize() != org_size)
        goto exit;
    }
    for(float i=1;i<100;i++){
      editor->font.setPointSize(org_size+((float)pixels/i));
      if(editor->font.pointSize()!=org_size)
        goto exit;
    }
  }
 exit:
  setFontValues(tvisual);
  UpdateAllWBlockWidths(tvisual);
}

void GFX_SetDefaultFont(struct Tracker_Windows *tvisual){
  QFont font(DEFAULT_EDITOR_FONT_FAMILY, DEFAULT_EDITOR_FONT_SIZE, DEFAULT_EDITOR_FONT_WEIGHT);

#if 0
  SETTINGS_set_custom_configfile(OS_get_full_program_file_path("config"));
  {
    QString fontstring = SETTINGS_read_qstring("font_qt6","");

    font.fromString(fontstring);
#if 0 //FOR_MACOSX
    font.setPointSize(font.pointSize()*96.0/72.0); // macs have dpi of 72, while linux and windows have 96.
#endif

    if(SETTINGS_read_qstring("font_style","")!="")
      font.setStyleName(SETTINGS_read_qstring("font_style",""));

  }
  SETTINGS_unset_custom_configfile();
#endif
  
  SETTINGS_write_string("font_qt6",font.toString());
  SETTINGS_write_string("font_style",font.styleName()); // toString doesn't seem to cover this.


  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  editor->font = font;
  //editor->setFont(editor->font);
  setFontValues(tvisual);
  UpdateAllWBlockWidths(tvisual);
}

void GFX_SetDefaultSystemFont(struct Tracker_Windows *tvisual){
  QFont font;

  //SETTINGS_set_custom_configfile(OS_get_full_program_file_path("config"));
  {
	  QFont font = QFont(DEFAULT_SYSTEM_FONT_FAMILY, DEFAULT_SYSTEM_FONT_SIZE, DEFAULT_SYSTEM_FONT_WEIGHT);

#if 0
	  //QString fontstring = SETTINGS_read_qstring("system_font_qt6","");
#  if defined(FOR_WINDOWS)
	  fontstring = fontstring.replace("Lato Black", "Lato");
#  endif
	  font.fromString(fontstring);
#endif

	  
#if 0 //FOR_MACOSX
    font.setPointSize(font.pointSize()*96.0/72.0); // macs have dpi of 72, while linux and windows have 96.
#endif

    if(SETTINGS_read_qstring("system_font_style","")!="")
      font.setStyleName(SETTINGS_read_qstring("system_font_style",""));

  }
  //SETTINGS_unset_custom_configfile();

  GFX_SetSystemFont(font);
}

int GFX_get_text_width(struct Tracker_Windows *tvisual, const char *text){
  //EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  const QFontMetrics fn = QFontMetrics(QApplication::font()); //editor->font);
  return fn.boundingRect(text).width();
}

static bool does_text_fit(const QFontMetrics &fn, const QString &text, int pos, int max_width){
  return fn.boundingRect(text.right(text.size()-pos)).width() <= max_width;
}

static int average(int min, int max){
  return (1+min+max)/2;
}

// binary search
static int find_text_length(const QFontMetrics &fn, const QString &text, int max_width, int min, int max){
  if(max<=min)
    return min;

  int mid = average(min,max);

  if(does_text_fit(fn, text, mid, max_width))
    return find_text_length(fn, text, max_width, mid, max);
  else
    return find_text_length(fn, text, max_width, min, mid-1);
}

int GFX_get_num_characters(struct Tracker_Windows *tvisual, const char *text, int max_width){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  const QFontMetrics fn = QFontMetrics(editor->font);
  int len = (int)strlen(text);
  QString string(text);

  //printf("width: %d / %d / %d\n",fn.width(string,len), fn.width(string,len/2), max_width);

  if(does_text_fit(fn, string, len, max_width))
    return len;
  else
    return find_text_length(fn, string, max_width, 0, len-1);
}

// Print the class name of the font engine Qt actually uses. Qt has no public API for this,
// so we go through the private QFontPrivate/QFontEngine headers (RTTI gives the exact class name).
void GFX_logFontEngine(void)
{
#if defined(FOR_MACOSX) && __has_include(<QtGui/private/qfont_p.h>)
	QFontEngine *engine = QFontPrivate::get(QApplication::font())->engineForScript(QChar::Script_Common);
	if (engine == NULL)
	{
		printf("Font engine: none\n");
		return;
	}

	// The font database wraps the real engine in a QFontEngineMulti (for font fallback).
	if (engine->type() == QFontEngine::Multi)
		engine = static_cast<QFontEngineMulti*>(engine)->engine(0);

	int status = 0;
	char *name = abi::__cxa_demangle(typeid(*engine).name(), NULL, NULL, &status);
	printf("Font engine: %s\n", status == 0 ? name : "(unknown)");
	free(name);
#else
	printf("Font engine: unknown (Qt private headers not available)\n");
#endif
}

#endif // USE_QT_VISUAL
