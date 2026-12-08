/* Copyright 2003 Kjetil S. Matheussen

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

#define __STDC_FORMAT_MACROS 1

#include "../common/includepython.h"

#include <inttypes.h>

#include <QString>

#include <unistd.h> // Must be placed after includepyton/api_proc to avoid compilation error.

#if defined(FOR_WINDOWS)
#  ifndef NOMINMAX
#    define NOMINMAX
#  endif
#  include <windows.h>
#  include <QCoreApplication>
#  include <QDir>
#  include <QFileInfo>
#  include <shellapi.h>
#  include <shobjidl.h>
#  include <propsys.h>
#  include <propkey.h>
#  include <propvarutil.h>
#endif

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wnull-dereference"
#include <QApplication>
//#include <QSplitter>
#include <QCloseEvent>
#pragma GCC diagnostic pop

#include <QWindow>
#include <QStatusBar>
#include <QMenuBar>
#include <QMenu>
#include <QUrl>
#include <QMimeData>

#include <QAction>
#include <QHBoxLayout>
#include <QKeyEvent>
#include <QMouseEvent>

#include "../config/config.h"

#if USE_GTK_VISUAL
#  ifdef __linux__
#    if USE_QT3
#      include "qtxembed-1.3-free/src/qtxembed.h"
#    endif
#    if USE_QT4
#      include <QX11EmbedContainer>
#      define EditorWidgetParent QX11EmbedContainer
#    endif
#  else
#    if FOR_MACOSX
//#      include  <QMacNativeWidget>
//#      define EditorWidgetParent QMacNativeWidget 
#      define EditorWidgetParent QWidget
#    else
#      define EditorWidgetParent QWidget
#    endif
#  endif
   EditorWidgetParent *g_embed_container;
#endif // USE_GTK_VISUAL

#if defined(FOR_WINDOWS) && USE_GTK_VISUAL
#  include <windows.h>
static HWND gtk_hwnd = NULL;
#endif

#include <QString>

#include <initializer_list>
#include <string>
#include <vector>

#include "EditorWidget.h"
#include "../mixergui/QM_MixerWidget.h"
#include "../common/threading.h"

#if USE_GTK_VISUAL
#  include "../GTK/GTK_visual_proc.h"
#endif

#include "../common/cursor_updown_proc.h"
#include "../common/OS_string_proc.h"
#include "../common/disk_load_proc.h"

#include "Qt_colors_proc.h"
#include "Qt_Menues_proc.h"
#include "Qt_PopupMenu_proc.h"
#include "FileRequester.hpp"

#if defined(FOR_MACOSX) && defined(USE_QT6)
#include "../macosx/cocoa_Helpers_proc.h"
#endif

#if USE_QT_VISUAL
#  include "Qt_Fonts_proc.h"
#endif

#include "../common/settings_proc.h"
#include "../common/eventreciever_proc.h"
#include "../common/OS_settings_proc.h"

#include "../audio/SoundPlugin.h"
#include "../audio/SoundPluginRegistry_proc.h"
#include "../audio/Sampler_plugin_proc.h"

#include "Qt_MyQLabel.h"
#include "Qt_MyQSlider.h"
#include "Qt_MyQCheckBox.h"
#include "Qt_PresetBrowser.h"
#include "Qt_SaveRestoreWindows_proc.h"
#include "Qt_Bs_edit_proc.h"
#include "../embedded_scheme/scheme_proc.h"

class Bottom_bar_widget;
static QVector<Bottom_bar_widget*> g_bottom_bars; // need to be defined here since it's used by the upperleft widget.

#include "mQt_bottom_bar_widget_callbacks.h"
#include "mQt_upperleft_widget_callbacks.h"
#include "../OpenGL/Widget_proc.h"

#include "../api/api_proc.h"


#include <QMainWindow>
#include "Qt_MainWindow_proc.h"


QVector<QWidget*> g_static_toplevel_widgets;

/*
struct MyQMenuBar : QMenuBar {
  void hideEvent (QHideEvent * event_){
    QMenuBar::hideEvent(event_);
    set_editor_focus();
  }                                    
};
*/

bool g_user_interaction_enabled = true;
extern bool doquit;

#if USE_GTK_VISUAL

#if FOR_WINDOWS
static bool sat=false;
#endif

class MyEditorWidgetParent : public EditorWidgetParent{
  //Q_OBJECT;

public:
  MyEditorWidgetParent(QWidget *widget)
    : EditorWidgetParent(widget)
  {
#if USE_QT3
    setWFlags(Qt::WStaticContents | Qt::WResizeNoErase | Qt::WRepaintNoErase | Qt::WNoAutoErase);
#endif
  }
  void paintEvent( QPaintEvent *e ) override {
    TRACK_PAINT();
    
    //printf("got emb paint event %p\n",gtk_hwnd);
    // Shouldn't we call the super method here?
    EditorWidgetParent::paintEvent(e);

#if 1
#if FOR_WINDOWS
    if(gtk_hwnd!=NULL && sat==false){
      //SetParent((HWND)gtk_hwnd,(HWND)g_embed_container->nativeParentWidget());
      SetParent((HWND)gtk_hwnd,g_embed_container->winId());
      // printf("Trying: %p\n",SetParent((HWND)gtk_hwnd,g_embed_container->effectiveWinId()));
      sat=true;
    }
    //MoveWindow(gtk_hwnd, 0, 0, 600,600,true);
#endif
#endif

  }
};
#endif


void GFX_PositionUpperLeftArea(struct Tracker_Windows *tvisual, struct WBlocks *wblock){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  editor->upperleft_widget->position(tvisual, wblock);
}

void GFX_UpdateUpperLeft(struct Tracker_Windows *tvisual, struct WBlocks *wblock){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  editor->upperleft_widget->updateWidgets(wblock);
}

void add_upper_left_widget(struct Tracker_Windows *tvisual){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  //editor->upperleft_widget = new Upperleft_widget(editor->header_widget);
  safe_set_parent(editor->upperleft_widget, editor->header_widget, ShowAssertionOrThrowAPIException::SHOW_ASSERTION);
  editor->upperleft_widget->move(0,0);
}

EditorWidget::EditorWidget(QWidget *parent, const char *name )
  //: QFrame( parent, name, Qt::WStaticContents | Qt::WResizeNoErase | Qt::WRepaintNoErase | Qt::WNoAutoErase )
//: QWidget( parent)
    //: QWidget( parent, name) //, Qt::WStaticContents | Qt::WResizeNoErase | Qt::WRepaintNoErase | Qt::WNoAutoErase )
    //: EditorWidgetParent( parent, name) //, Qt::WStaticContents | Qt::WResizeNoErase | Qt::WRepaintNoErase | Qt::WNoAutoErase )
#if USE_QT_VISUAL && !USE_OPENGL
  , paintbuffer(NULL)
  , cursorbuffer(NULL)
  , paintbuffer_painter(NULL)
  , cursorbuffer_painter(NULL)
#endif

#if USE_OPENGL
  : gl_widget(NULL)
#else    
  , qpa(256)
#endif
{
#if USE_QT_VISUAL && !USE_OPENGL
  this->paintbuffer=NULL;
#endif

  //setAttribute(Qt::WA_StaticContents, true);

  upperleft_widget = new Upperleft_widget; //(this);

  /*
  upperleft_widget->move(0,0);
  */

  /*
  header_widget = API_gui_get_widget(S7CALL2(int_void, "FROM_C-create-editor-track-headers-gui"));

  editor_layout_widget->layout()->addWidget(header_widget);

  add_upper_left_widget(window);
  */
  
#if USE_GTK_VISUAL
  if(sizeof(int64_t) < sizeof(WId))
    abort();

  if(g_embed_container==NULL){
    //g_embed_container = this;
    g_embed_container = new MyEditorWidgetParent(this);
    //g_embed_container = new EditorWidgetParent(this);
    g_embed_container->setBackgroundMode(Qt::NoBackground);
    //g_embed_container->show();

    //g_embed_container->setSizePolicy(QSizePolicy::Maximum,QSizePolicy::Maximum);

    //msleep(1*1000);

    //GTK_CreateVisual(g_embed_container->winId());

    // g_embed_container is not visible now (it's complicated), but by calling embed(), the gdk widget still shows up, for some reason.
    // Don't know if this is an okay workaround (or why it even is a workaround). Going to clean up this mess later, hopefully.
#if USE_QT3
    g_embed_container->embed(GTK_CreateVisual(g_embed_container->winId()),true);
#endif

#if __linux__
#if USE_QT4
    g_embed_container->show();
    if(0) //getenv("KDE_FULL_SESSION")!=NULL)
      g_embed_container->embedClient(GTK_CreateVisual(g_embed_container->winId()));
    else
      GTK_CreateVisual(g_embed_container->winId());
#endif
#endif

#if FOR_WINDOWS
    gtk_hwnd = (HWND)GTK_CreateVisual(g_embed_container->winId());
    //gtk_hwnd = (HWND)GTK_CreateVisual(g_embed_container->nativeParentWidget());
    //gtk_hwnd = (HWND)GTK_CreateVisual(g_embed_container->effectiveWinId());
    g_embed_container->show();
#endif

#if FOR_MACOSX
    //g_embed_container->show();
    //g_embed_container->show();
    GTK_CreateVisual((void*)g_embed_container->winId());
    //gtk_hwnd = (HWND)GTK_CreateVisual(g_embed_container->nativeParentWidget());
    //gtk_hwnd = (HWND)GTK_CreateVisual(g_embed_container->effectiveWinId());
#endif

    //g_embed_container->grabKeyboard();

    //g_embed_container->moveInputToProxy();

    //g_embed_container->show();

    //msleep(1*1000);
#if 1
    int width=800;
    int height=800;
    g_embed_container->resize(width,height);
    GTK_SetSize(width,height);
#endif

#if 1
#if FOR_WINDOWS
    g_embed_container->show();
    //SetParent((HWND)gtk_hwnd,g_embed_container->winId());
    //SetParent((HWND)gtk_hwnd,g_embed_container->effectiveWinId());
    //SetParent(g_embed_container->winId(),(HWND)gtk_hwnd);
#endif
#endif

  }
#endif // USE_GTK_VISUAL

  //setEditorColors(this);

#if USE_QT_VISUAL
  //this->setMouseTracking(true);
  //g_embed_container->setMouseTracking(true);
#endif

#if 0
  //this->setFrameStyle(QFrame::Raised );
  this->setFrameStyle(QFrame::Sunken );
  this->setFrameShape(QFrame::Panel);
  this->setLineWidth(2);
#endif
}

EditorWidget::~EditorWidget()
{
}



EditorWidget *g_editor = NULL;

#if 1
// dangerous stuff
extern "C" void grabKeyboard(void);
void grabKeyboard(void){
  //g_embed_container->grabKeyboard();
  //g_editor->main_window->grabKeyboard();
  //abort(); // This function should not be used.
  // GL_lock is needed when using intel gfx driver to avoid crash caused by opening two opengl contexts simultaneously from two threads.
  /*
  GL_lock();{
    g_editor->setFocus();
  }GL_unlock();
  */
}


/*
static bool widgets_are_disabled = false;
void Qt_DisableAllWidgets(QWidget *not_me){
  widgets_are_disabled = true;
#if USE_GTK_REQTYPE
  g_editor->main_window->setEnabled(false);
#endif
#if USE_QT_REQTYPE
  g_editor->main_window->menuWidget()->setEnabled(false);
  for(int i=0;i<g_editor->ysplitter->count();i++)
    if(g_editor->ysplitter->widget(i) != g_editor && g_editor->ysplitter->widget(i)!=not_me)
      g_editor->ysplitter->widget(i)->setEnabled(false);
#endif
}
void Qt_EnableAllWidgets(void){
  //g_embed_container->grabKeyboard();
  g_editor->main_window->setEnabled(true);
#if USE_QT_REQTYPE
  g_editor->main_window->menuWidget()->setEnabled(true);
  for(int i=0;i<g_editor->ysplitter->count();i++)
    g_editor->ysplitter->widget(i)->setEnabled(true);
#endif

  widgets_are_disabled = false;
}
*/

#endif


bool GFX_EditorIsVisible(void){
  return !g_editor->editor_layout_widget->isHidden();
}

// The grow widget is only needed to make the lower tabs use all horizontal
// space when neither the editor nor the mixer is visible. When the mixer is
// visible, it should get the space instead. Otherwise Qt gives the space
// freed up by a hidden editor to the grow widget, leaving an empty gap to the
// right of the mixer.
void GFX_update_main_x_splitter_grow_widget(void){
  if (g_editor==NULL || g_editor->xsplitter_grow_widget==NULL)
    return;

  bool mixer_is_in_xsplitter = g_mixer_widget != NULL && get_qwidget(g_mixer_widget)->parentWidget()==g_editor->xsplitter;
  bool mixer_takes_available_space = mixer_is_in_xsplitter && !get_qwidget(g_mixer_widget)->isHidden();

  g_editor->xsplitter_grow_widget->setVisible(!GFX_EditorIsVisible() && !mixer_takes_available_space);
}

// A hidden splitter child normally gets zero width, but the splitter layout can
// be left with the old allocation (showing up as an empty gray pane) when the
// mixer is shown and hidden before the layout has settled. Re-run the splitter
// and editor layout explicitly, and recalculate the editor track coordinates so
// the editor track headers are rebuilt for the new editor width.
void GFX_refresh_editor_layout_after_main_x_splitter_change(void){
	if (g_editor == NULL)
		return;

	if (g_editor->xsplitter != NULL)
		g_editor->xsplitter->refresh();

	if (g_editor->editor_layout_widget != NULL) {
		QLayout *layout = g_editor->editor_layout_widget->layout();
		if (layout != NULL)
			layout->activate();
	}

	if (g_editor->header_widget != NULL)
		g_editor->header_widget->updateGeometry();

	if (root != NULL && root->song != NULL && root->song->tracker_windows != NULL) {
		calculateNewWindowWidthAndHeight(root->song->tracker_windows);
		root->song->tracker_windows->must_redraw = true;
	}
}

void GFX_ShowEditor(void){
  if (sequencerInFullMode() && !sequencerInWindow()){
    setSequencerInFullMode(false);    
  }
  
  GL_lock();{
    setEditorKeyboardFocus(true);
    g_editor->editor_layout_widget->show();
  }GL_unlock();

  set_editor_focus();
  GFX_update_main_x_splitter_grow_widget();
}

void GFX_HideEditor(void){
  g_editor->editor_layout_widget->hide();
  set_editor_focus();
  FOCUSFRAMES_set_focus_best_guess();
  GFX_update_main_x_splitter_grow_widget();
}

void GFX_showHideEditor(void){
  bool must_show = false;
  
  if (sequencerInFullMode() && !sequencerInWindow()){
    setSequencerInFullMode(false);
    must_show = true;

    /*
  } else if (editorIsVisible(-1) && !editorHasKeyboardFocus()) {
    
    setEditorKeyboardFocus(true);
    return;
    */
    
  }

  
  GL_lock();{
    if(g_editor->editor_layout_widget->isHidden()){
      setEditorKeyboardFocus(true);
      g_editor->editor_layout_widget->show();
    }else{
      if (must_show==false) {
        g_editor->editor_layout_widget->hide();
        FOCUSFRAMES_set_focus_best_guess();
      } else {
        setEditorKeyboardFocus(true);
      }
    }
  }GL_unlock();
  
  set_editor_focus();
  GFX_update_main_x_splitter_grow_widget();
}

static int get_track_from_x(float x){
  if (x < 0 || x < getEditorX1(-1) || x>=getEditorX2(-1))
    return -1;

  int num_tracks = getNumTracks(-1);
  for(int i=0;i<num_tracks;i++){
    if( x >= getTrackX1(i,-1,-1) && x < getTrackX2(i,-1,-1))
      return i;
  }

  return -1;
}

void handleDropEvent(QString filename, float x){
  struct Tracker_Windows *window=static_cast<struct Tracker_Windows*>(root->song->tracker_windows);

  RETURN_IF_DATA_IS_INACCESSIBLE();

  QMainWindow *main_window = static_cast<QMainWindow*>(root->song->tracker_windows->os_visual.main_window);
  int spaceBeforeEditor = main_window->geometry().x();

  QWidget* presetFrame = getPresetBrowserWidgetFrame();
  if (presetFrame->isVisible())
    spaceBeforeEditor += presetFrame->width() * 2;

  if (g_mixerstripparent->isVisible() && SETTINGS_read_bool("show_mixer_strip_on_left_side", true))
    spaceBeforeEditor += g_mixerstripparent->width() * 2;

  int tracknum = get_track_from_x(x - spaceBeforeEditor);
  instrument_t instrument_id = make_instrument(-1);

  UNDO_OPEN();{
    
    if (filename.endsWith(".rad"))
      LoadSong_CurrPos(window, make_filepath(filename));
    
    else if (filename.endsWith(".rec"))
      instrument_id = createAudioInstrumentFromPreset(make_filepath(filename), NULL, 0, 0, true, true);
    
    else if (filename.endsWith(".mrec"))
      instrument_id = createAudioInstrumentFromPreset(make_filepath(filename), NULL, 0, 0, true, true);
    
    else if (file_could_be_a_sample(filename) || filename.endsWith(".sf2")){
      struct Patch *patch = PATCH_create_audio("Sample Player", "Sample Player", NULL, NULL, true, true, 0, 0);
      instrument_id = patch->id;
      SoundPlugin *plugin = (SoundPlugin*)patch->patchdata;
      SAMPLER_set_new_sample(plugin, make_filepath(filename), 0);
      Sample_requester_widget *w = AUDIOWIDGET_get_sample_requester_widget(patch);
      if (w==NULL)
        R_ASSERT(false);
      else
        SAMPLEREQUESTER_set_path(w, QFileInfo(filename).absoluteDir().absolutePath());
    }
    
    if (instrument_id.id != -1) {
      autopositionInstrument(instrument_id);
      connectAudioInstrumentToMainPipe(instrument_id);
      
      if (tracknum != -1)
        setInstrumentForTrack(instrument_id, tracknum, -1, -1);

      GFX_update_instrument_patch_gui(PATCH_get_from_id(instrument_id), true);
    }

  }UNDO_CLOSE();
}



namespace{
class MyQMenuBar : public QMenuBar
{
public:
  MyQMenuBar() : QMenuBar(0)
  {
    setMenuColors(this);
  }

protected:
  // When the main menu is split over two menu bars (full screen on a mac
  // with a notch), keyboard navigation should move from the last menu in the
  // left menu bar to the first menu in the right menu bar (and vice versa),
  // instead of wrapping around within the same menu bar.
  void keyPressEvent(QKeyEvent *event) override
  {
    int key = event->key();

    //printf("  MyQMenuBar::keyPressEvent. key: %d. this_is_left: %d. active: %s. popup: %d\n", key, this==g_main_menu_bar, activeAction()==NULL ? "(null)" : activeAction()->text().toUtf8().constData(), QApplication::activePopupWidget()!=NULL);

    QAction *current = activeAction();

    // A resize of the menu bar (e.g. the layout changes made when entering
    // full screen) calls QMenuBarPrivate::updateGeometries, which clears
    // currentAction even while a popup menu is open. If that happened,
    // keyboard navigation stops working until the mouse is clicked. Recover
    // the current action from the open popup in that case.
    if (current==NULL && (key==Qt::Key_Right || key==Qt::Key_Left) && QApplication::activePopupWidget()!=NULL)
    {
      QAction *popup_action = static_cast<QMenu*>(QApplication::activePopupWidget())->menuAction();

      if (popup_action!=NULL && actions().contains(popup_action))
      {
        setActiveAction(popup_action);
        current = popup_action;
      }
    }

    if ((key==Qt::Key_Right || key==Qt::Key_Left) && g_main_menu_bar_right!=NULL)
    {
      if (current != NULL)
      {
        QVector<QAction*> my_actions = actions();
        int index = my_actions.indexOf(current);

        bool at_right_edge = (index==my_actions.size()-1 && key==Qt::Key_Right);
        bool at_left_edge = (index==0 && key==Qt::Key_Left);

        if (at_right_edge || at_left_edge)
        {
          QMenuBar *target_bar = (this==g_main_menu_bar) ? g_main_menu_bar_right : g_main_menu_bar;
          QVector<QAction*> target_actions = target_bar->actions();

          if (!target_actions.isEmpty())
          {
            QAction *target_action = (key==Qt::Key_Right) ? target_actions.first() : target_actions.last();
            QRect rect = target_bar->actionGeometry(target_action);

            //printf("    switch: target %s. rect: %d %d %d %d. valid: %d. popup_mode: %d\n", target_action->text().toUtf8().constData(), rect.x(), rect.y(), rect.width(), rect.height(), rect.isValid(), QApplication::activePopupWidget()!=NULL);

            if (rect.isValid())
            {
              if (QApplication::activePopupWidget()!=NULL)
              {
                // A popup is open on this menu bar. Reset this menu bar (this
                // also closes its popup), and open the target menu's popup.
                setActiveAction(NULL);
                if (current->menu()!=NULL)
                  current->menu()->hide();
                target_bar->setActiveAction(target_action);
              }
              else
              {
                // Highlight mode. Move the highlight to the target action
                // without opening any popup menu. (setActiveAction would open
                // the popup.)
                QMouseEvent *eve = new QMouseEvent(QEvent::MouseMove, rect.center(), target_bar->mapToGlobal(rect.center()), Qt::NoButton, Qt::NoButton, Qt::NoModifier);
                QApplication::postEvent(target_bar, eve);
              }

              target_bar->setFocus();
              event->accept();
              return;
            }
          }
        }
      }
    }

    QMenuBar::keyPressEvent(event);
  }

  void mouseMoveEvent(QMouseEvent *event) override
  {
    //printf("    mouseMoveEvent. this_is_left: %d. pos: %d %d\n", this==g_main_menu_bar, (int)event->position().x(), (int)event->position().y());
    QMenuBar::mouseMoveEvent(event);
    //printf("      after mouseMoveEvent. active: %s\n", activeAction()==NULL ? "(null)" : activeAction()->text().toUtf8().constData());
  }
};

class MyQMainWindow : public QWidget{
  //Q_OBJECT;

public:
  MyQMainWindow(){
    setAcceptDrops(true);
#if FOR_MACOSX
    setWindowFlags(windowFlags () | Qt::WindowFullscreenButtonHint); // F11 doesn't work in sierra. Setting this flag probably doesn't work though.
#endif
    raise();
    activateWindow();
  }

  void closeEvent(QCloseEvent *ce) override{
    CancelMaybeNavigateMenus();
    ce->ignore();
    quit();
    if(doquit==true) 
      saveWindowsState(this);
  }

#if 0
  // Want the wheel to work from everywhere. (actually we don't want that)
  void wheelEvent(QWheelEvent *qwheelevent) override {
    if(g_is_starting_up==true)
      return;
    printf("Got wheel event\n");
    g_editor->wheelEvent(qwheelevent);
  }
#endif

  void dragEnterEvent(QDragEnterEvent *e) override {
    CancelMaybeNavigateMenus();
    e->acceptProposedAction();
  }

  /*
  void keyPressEvent(QKeyEvent *event) override{
    printf("Press. Auto: %d. %d %d\n", event->isAutoRepeat(),event->nativeScanCode(), event->nativeVirtualKey() );
  }
  
  void keyReleaseEvent(QKeyEvent *event) override{
    printf("Release. Auto: %d. %d %d\n", event->isAutoRepeat(),event->nativeScanCode(), event->nativeVirtualKey() );
  }
  */

  void moveEvent(QMoveEvent *event) override {
    CancelMaybeNavigateMenus();
  }

  void resizeEvent(QResizeEvent *event) override {
    //printf("RESIZE\n");
    CancelMaybeNavigateMenus();

    if (TIME_get_ms() < 10000){

      // Schedule it to run a little bit later. Changing window configuration from a resize event is asking for trouble.
      QTimer::singleShot(50, []{
          
          // Sometimes sequencer is not minimized after startup. Maybe this will help.
          S7CALL2(void_bool,"FROM_C-minimize-lowertab", true);

        });
    }
  }

  void changeEvent(QEvent *e) override {
    if (e->type()==QEvent::WindowStateChange) {
      QWindowStateChangeEvent *event = static_cast<QWindowStateChangeEvent*>(e);
      
      auto oldstate = event->oldState();
      auto newstate = this->windowState();

      /*
      printf("GOTIT. Oldstate: %d. Nostate: %d. Newstate: %d. Maxstate: %d\n",
             (int)oldstate,
             (int)Qt::WindowNoState,
             (int)newstate,
             (int)Qt::WindowMaximized
             );
      */
      
      if (oldstate==Qt::WindowNoState && (newstate==Qt::WindowMaximized || newstate==Qt::WindowFullScreen)) {
        QTimer::singleShot(10,[]{ 
            S7CALL2(void_bool,"FROM_C-minimize-lowertab", true);
          });
      }
    }
  }
  
  void dropEvent(QDropEvent *event) override {
    printf("Got drop event\n");
    CancelMaybeNavigateMenus();
    if (event->mimeData()->hasUrls()){
      foreach (QUrl url, event->mimeData()->urls()){
        printf(" Filepath: -%s-\n",url.toLocalFile().toUtf8().constData());          
        QString filename = url.toLocalFile();
        handleDropEvent(filename, event->position().x());
      }
    }
  }

};
}

QFont g_initial_editor_font;

QWidget *g_main_window = NULL;

#if defined(FOR_WINDOWS)
static const wchar_t *g_windows_app_user_model_id = L"KjetilMatheussen.Radium";

static QString get_windows_launcher_path(void)
{
	const QString bin_dir = QCoreApplication::applicationDirPath();
	const QString launcher_path = QDir::cleanPath(bin_dir + QStringLiteral("/../radium.exe"));

	if (QFileInfo::exists(launcher_path))
		return launcher_path;

	return QCoreApplication::applicationFilePath();
}

static void set_windows_class_icon(HWND hwnd)
{
	const HICON big_icon = (HICON)LoadImageW(GetModuleHandleW(NULL),
						 MAKEINTRESOURCEW(256),
						 IMAGE_ICON,
						 GetSystemMetrics(SM_CXICON),
						 GetSystemMetrics(SM_CYICON),
						 LR_SHARED);
	const HICON small_icon = (HICON)LoadImageW(GetModuleHandleW(NULL),
						   MAKEINTRESOURCEW(256),
						   IMAGE_ICON,
						   GetSystemMetrics(SM_CXSMICON),
						   GetSystemMetrics(SM_CYSMICON),
						   LR_SHARED);

	if (big_icon != NULL)
		SetClassLongPtrW(hwnd, GCLP_HICON, (LONG_PTR)big_icon);

	if (small_icon != NULL)
		SetClassLongPtrW(hwnd, GCLP_HICONSM, (LONG_PTR)small_icon);
}

void OS_WINDOWS_init_taskbar_identity(void)
{
	SetCurrentProcessExplicitAppUserModelID(g_windows_app_user_model_id);
}

void OS_WINDOWS_set_taskbar_window_properties(QWidget *window)
{
	if (window == NULL)
		return;

	HWND hwnd = (HWND)window->winId();
	if (hwnd == NULL)
		return;

	set_windows_class_icon(hwnd);

	IPropertyStore *store = NULL;
	if (FAILED(SHGetPropertyStoreForWindow(hwnd, IID_IPropertyStore, (void**)&store)) || store == NULL)
		return;

	const QString launcher_path = get_windows_launcher_path();
	const QString native_launcher_path = QDir::toNativeSeparators(launcher_path);
	const QString relaunch_command = QStringLiteral("\"") + native_launcher_path + QStringLiteral("\"");
	// icons/resfile.rc gives the dog icon resource ID 256. A negative resource
	// ID makes Windows load it as an executable resource instead of treating
	// the number as an icon index.
	const QString relaunch_icon = native_launcher_path + QStringLiteral(",-256");

	auto set_string = [store](const PROPERTYKEY &key, const QString &value)
	{
		PROPVARIANT propvariant;
		PropVariantInit(&propvariant);

		const HRESULT result = InitPropVariantFromString(reinterpret_cast<const wchar_t *>(value.utf16()), &propvariant);
		if (SUCCEEDED(result))
		{
			store->SetValue(key, propvariant);
			PropVariantClear(&propvariant);
		}
	};

	set_string(PKEY_AppUserModel_ID, QStringLiteral("KjetilMatheussen.Radium"));
	set_string(PKEY_AppUserModel_RelaunchCommand, relaunch_command);
	set_string(PKEY_AppUserModel_RelaunchIconResource, relaunch_icon);

	store->Commit();
	store->Release();
}
#endif // FOR_WINDOWS

static QWidget *g_menu_bar_notch_gap_widget = NULL; // Empty area reserved where the notch is placed in the main menu bar when the window is full screen on a mac with a notch.

#if defined(FOR_MACOSX) && defined(USE_QT6)

static void move_all_menu_actions_to_left_menu_bar(void)
{
  QVector<QAction*> actions = g_main_menu_bar_right->actions();
  for(QAction *action : actions)
  {
    g_main_menu_bar_right->removeAction(action);
    g_main_menu_bar->addAction(action);
  }
}

// Called when entering/leaving full screen. If the window is full screen on a
// mac display with a notch, all menus that would end up under the notch are
// moved to the right menu bar, and an empty area the size of the notch is
// reserved in the main menu bar between the two menu bars.
void update_main_menu_notch_gap(bool window_is_fullscreen)
{
  if (g_main_menu_bar_right==NULL || g_menu_bar_notch_gap_widget==NULL)
    return;

  move_all_menu_actions_to_left_menu_bar();
  g_menu_bar_notch_gap_widget->setFixedWidth(0);

  if (window_is_fullscreen==false)
    return;

  int x1, y1, x2, y2;
  if (OS_OSX_get_notch_rect((void*)g_main_window->winId(), x1, y1, x2, y2)==false)
    return;

  int bar_left = g_main_menu_bar->mapToGlobal(QPoint(0,0)).x();
  int gap_start = x1 - bar_left;
  int gap_end = x2 - bar_left;

  static int retry_num = 0;

  QVector<QAction*> actions = g_main_menu_bar->actions();
  QVector<QAction*> actions_to_move;
  int left_bar_width = 0;
  bool move_rest = false;

  for(QAction *action : actions)
  {
    QRect rect = g_main_menu_bar->actionGeometry(action);
    if (rect.width() <= 0)
    {
      // Menu bar has not been laid out yet. Try again a little bit later.
      if (retry_num < 20)
      {
        retry_num++;
        QTimer::singleShot(0, []{
            update_main_menu_notch_gap(true);
          });
      }
      return;
    }

    if (move_rest==false && rect.right() >= gap_start)
      move_rest = true;

    if (move_rest==true)
      actions_to_move.push_back(action);
    else
      left_bar_width = rect.right();
  }

  retry_num = 0;

  for(QAction *action : actions_to_move)
  {
    g_main_menu_bar->removeAction(action);
    g_main_menu_bar_right->addAction(action);
  }

  g_menu_bar_notch_gap_widget->setFixedWidth(R_MAX(0, gap_end - left_bar_width));
}

// Called when entering/leaving full screen, and when the main menu bar is
// shown/hidden. If the window is full screen on a mac display with a notch,
// and the transport bar (which is placed at the top of the blocklist/playlist
// panel) is under the notch, ask the scheme code to reserve empty space above
// it so that it is painted below the notch.
void update_transport_bar_notch_gap(void)
{
  if (g_main_window==NULL || g_main_menu_bar==NULL || g_main_menu_bar_right==NULL || g_scheme_has_inited2==false)
    return;

  int gap = 0;

  int x1, y1, x2, y2;

  if (OS_OSX_window_is_fullscreen((void*)g_main_window->winId())
      && OS_OSX_get_notch_rect((void*)g_main_window->winId(), x1, y1, x2, y2))
  {
    QWidget *panel = BS_get();
    if (panel != NULL)
    {
      QPoint panel_global = panel->mapToGlobal(QPoint(0,0));
      int panel_x1 = panel_global.x();
      int panel_x2 = panel_x1 + panel->width();

      // The blocklist/playlist panel starts right below the main menu bar.
      // Calculate its top position from the menu bar instead of from the
      // widget geometry, since the layout might not have been updated yet
      // when the menu bar has just been shown or hidden.
      int panel_y1 = 0;
      if (GFX_MenuVisible(NULL))
        panel_y1 = R_MAX(g_main_menu_bar->sizeHint().height(),
                         g_main_menu_bar_right->sizeHint().height());

      bool overlap = panel_x1 < x2 && panel_x2 > x1;
      if (overlap && panel_y1 < y2)
        gap = y2 - panel_y1;
    }
  }

  S7CALL2(void_int, "FROM_C-set-transport-bar-top-gap", gap);
}

static bool g_transport_bar_notch_gap_update_is_scheduled = false;

// Recheck the notch gap when the transport bar is moved or resized, for
// example when the splitters are dragged. This can change whether the
// transport bar is placed under the notch.
class Transport_bar_notch_gap_updater : public QObject
{
public:
  Transport_bar_notch_gap_updater(QWidget *parent)
    : QObject(parent)
  {
  }

  bool eventFilter(QObject *watched, QEvent *event) override
  {
    if (event->type()==QEvent::Move || event->type()==QEvent::Resize)
    {
      if (g_transport_bar_notch_gap_update_is_scheduled==false)
      {
        g_transport_bar_notch_gap_update_is_scheduled = true;
        QTimer::singleShot(0, []{
          g_transport_bar_notch_gap_update_is_scheduled = false;
          update_transport_bar_notch_gap();
        });
      }
    }

    return false;
  }
};

void install_transport_bar_notch_gap_updater(QWidget *widget)
{
  widget->installEventFilter(new Transport_bar_notch_gap_updater(widget));
}

#else

void update_main_menu_notch_gap(bool window_is_fullscreen)
{
  // No-op on platforms without a notch.
}

void update_transport_bar_notch_gap(void)
{
  // No-op on platforms without a notch.
}

void install_transport_bar_notch_gap_updater(QWidget *widget)
{
  // No-op on platforms without a notch.
}

#endif

void SetupMainWindow(void){

  //QMainWindow *main_window = new QMainWindow(NULL, "Radium", Qt::WStyle_Customize | Qt::WStyle_NoBorder);// | Qt::WStyle_Dialog);
  MyQMainWindow *main_window = new MyQMainWindow();//NULL, "Radium");
  g_main_window = main_window;
  g_static_toplevel_widgets.push_back(main_window);


  //QWidget *central_widget = new QWidget(main_window);
  QVBoxLayout *mainLayout = new QVBoxLayout;
  mainLayout->setSpacing(0);
  mainLayout->setContentsMargins(0,0,0,0);
  main_window->setLayout(mainLayout);
  
  //main_window->installEventFilter(main_window);
  
#ifdef USE_QT4
  //main_window->setAttribute(Qt::WA_PaintOnScreen);
  //main_window->setAttribute(Qt::WA_OpaquePaintEvent);
  //main_window->setAttribute(Qt::WA_NoSystemBackground);
  //main_window->setBackgroundMode(Qt::NoBackground);
#endif

#ifdef USE_QT3
  main_window->setBackgroundMode(Qt::NoBackground);
#endif

  //QPalette pal = QPalette(main_window->palette());
  //pal.setColor( QPalette::Active, QColorGroup::Background, Qt::green);
  //pal.setColor(main_window->backgroundRole(), Qt::blue);
  //main_window->setPalette(pal);
  //main_window->menuBar()->setPalette(pal);

  EditorWidget *editor=new EditorWidget(main_window,"name");
#if USE_QT_VISUAL
  // GL_lock is needed when using intel gfx driver to avoid crash caused by opening two opengl contexts simultaneously from two threads.
  /*
  GL_lock();{
    editor->setFocus(); // Lots of trouble with focus with the qt_visual backend.
  }GL_unlock();
  */
#endif

#ifdef USE_QT4
#if USE_GTK_VISUAL
  editor->setAttribute(Qt::WA_PaintOnScreen);
#endif
#if USE_QT_VISUAL //&& !defined(__linux__)  // double buffer actually improves performance on linux. Still not as good as gtk though.
  //editor->setAttribute(Qt::WA_PaintOnScreen);
#endif

  /*
  editor->setAcceptDrops(true);
                 
  editor->setAutoFillBackground(true);
  */
  
  //#if USE_OPENGL
    // editor->setAttribute(Qt::WA_PaintOnScreen);
  //#endif

  //editor->setAttribute(Qt::WA_PaintOnScreen);

  // These two doesn't provide any optimization any more since most things are drawn using OpenGL.
  // But the reason the two lines are commented away is because glClear()/glClearColor doesn't quite work on OSX unless the background is actually clear.
  // We might experience less or more flicker though.
  //

#if !defined(FOR_MACOSX) // Yes, we definitely experienced more flicker. Turn ON unless running OSX.
  //editor->setAttribute(Qt::WA_OpaquePaintEvent);
  //  editor->setAttribute(Qt::WA_NoSystemBackground); // This one doesn't seem to make a difference though.
#else
  //  #error "Check if colors work if enabling \"editor->setAttribute(Qt::WA_OpaquePaintEvent);\" above."
#endif
  
#endif
  editor->main_window = main_window;

#ifdef USE_QT3
  main_window->setBackgroundMode(Qt::NoBackground);
#endif

  main_window->resize(1024,550);
  
  //editor->setMinimumWidth(550);
  //editor->setMinimumHeight(100);

  main_window->setWindowTitle("Radium editor window");


  //main_window->statusBar()->showMessage( "Ready", 2000 );

#if 1
  {
    //QStatusBar *status_bar = main_window->statusBar();
    auto *bottom_bar = static_cast<Bottom_bar_widget*>(BottomBar_create(main_window, true, true));
    mainLayout->addWidget(bottom_bar, 0); // stretch = 1;

    auto *hamburger_button = bottom_bar->_hamburger_button;
    GFX_set_hamburger_button(hamburger_button); // So that the popup can be opened with left alt.

    // If the main menu bar is hidden, and the main menus have never been opened, draw the
    // hamburger button with a pulsing highlight and show a hint pointing at it. This is to
    // make new (and older) users discover that the program has menus.
    if (hamburger_button != NULL
        && SETTINGS_read_bool("show_main_menu_bar", DEFAULT_SHOW_MAIN_MENU_BAR)==false
        && SETTINGS_read_bool("main_menu_popup_has_been_opened", false)==false)
    {
      hamburger_button->set_attention(true);

      QTimer::singleShot(1500, hamburger_button, [hamburger_button](){
        if (SETTINGS_read_bool("main_menu_popup_has_been_opened", false)==false
            && SETTINGS_read_bool("show_main_menu_bar", DEFAULT_SHOW_MAIN_MENU_BAR)==false
            && hamburger_button->isVisible())
        {
          const QPoint pos = hamburger_button->mapToGlobal(QPoint(0, 0));
          QToolTip::showText(pos - QPoint(0, 6),
                             "Open the main menus here. You can also press left alt.",
                             hamburger_button,
                             hamburger_button->rect(),
                             12000);
        }
      });
    }
    //bottom_bar->show();
    //main_window->statusBar()->addWidget(bottom_bar, 1, true);
    //editor->status_labels.push_back(bottom_bar->status_label);
    //main_window->statusBar()->setFrameStyle(QFrame::NoFrame);

  }
#else
  {
    QStatusBar *status_bar = main_window->statusBar();
    editor->status_label = new QLabel(status_bar);//"");
    editor->status_label->setFrameStyle(QFrame::Sunken);
    //editor->status_frame->
    status_bar->addWidget(editor->status_label, 1, true);
  }
#endif

  
  QApplication::instance()->setAttribute(Qt::AA_DontUseNativeMenuBar);

  QMenuBar *menubar = new MyQMenuBar();
  initMenues(menubar);
  menubar->setNativeMenuBar(false);

  g_main_menu_bar_right = new MyQMenuBar();
  g_main_menu_bar_right->setNativeMenuBar(false);

  g_menu_bar_notch_gap_widget = new QWidget;
  g_menu_bar_notch_gap_widget->setFixedWidth(0);

  QWidget *menubar_container = new QWidget;
  QHBoxLayout *menubar_layout = new QHBoxLayout(menubar_container);
  menubar_layout->setSpacing(0);
  menubar_layout->setContentsMargins(0, 0, 0, 0);

  menubar_layout->addWidget(menubar, 0);
  menubar_layout->addWidget(g_menu_bar_notch_gap_widget, 0);
  menubar_layout->addWidget(g_main_menu_bar_right, 0);

  mainLayout->insertWidget(0, menubar_container, 0); // position 0, stretch 1.

  if (SETTINGS_read_bool("show_main_menu_bar", DEFAULT_SHOW_MAIN_MENU_BAR)==false)
    GFX_HideMenu(NULL);

  
#if 0
#if FOR_MACOSX
  //qt_mac_set_native_menubar(false);
  //menubar->show();
  main_window->setMenuBar(menubar);
  
#else
  //QMenuBar *menubar = new MyQMenuBar();
  initMenues(main_window->menuBar());
  //main_window->setMenuBar(menubar);
  main_window->menuBar()->show();
  main_window->menuBar()->setNativeMenuBar(false);
#endif
#endif
  
#if USE_QT_VISUAL

  {
    bool custom_config_set = false;
    QFont font = QFont(DEFAULT_EDITOR_FONT_FAMILY, DEFAULT_EDITOR_FONT_SIZE, DEFAULT_EDITOR_FONT_WEIGHT);

    const char *fontstring = SETTINGS_read_string("font_qt6",NULL);
    if(fontstring!=NULL)
	{
		font.fromString(fontstring);
	}
	
#if 0 //QString serialization doesn't seem to be portable across OS-es in qt6.
	{
      SETTINGS_set_custom_configfile(OS_get_full_program_file_path(L"config"));
      fontstring = SETTINGS_read_string("font_qt6",NULL);
      R_ASSERT(fontstring != NULL);
      custom_config_set = true;
    }	
#endif // 0

#if 0 //FOR_MACOSX
    if (custom_config_set==true)
      font.setPointSize(font.pointSize()*96.0/72.0); // macs have dpi of 72, while linux and windows have 96.
#endif

    if(SETTINGS_read_string("font_style",NULL)!=NULL)
      font.setStyleName(SETTINGS_read_string("font_style",NULL));

    editor->font = font;

	g_initial_editor_font = font;
	
    if (custom_config_set==true){
      SETTINGS_unset_custom_configfile();
    }

    //editor->font->setStyleHint(QFont::TypeWriter);
    //editor->font->setFixedPitch(false);
  }


#if !USE_OPENGL
  editor->init_buffers();
#endif
  
#endif // USE_QT_VISUAL

  g_editor = editor;
}

// Brings the main window to the front and makes it the key window again.
// Note: On macOS, raise() is what activates the application (Qt calls
// [NSApp activateIgnoringOtherApps:YES] from QCocoaWindow::raise);
// activateWindow() alone only makes the window the key window.
void GFX_activate_main_window(void)
{
	if (g_main_window==NULL || g_main_window->isVisible()==false)
		return;

	g_main_window->raise();
	g_main_window->activateWindow();
	if (g_main_window->windowHandle() != NULL)
		g_main_window->windowHandle()->requestActivate();
}

void GFX_SetMinimumWindowWidth(struct Tracker_Windows *tvisual, int width){
#if 0
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
  editor->setMinimumWidth(width);
#endif
}


void GFX_SetWindowTitle(struct Tracker_Windows *tvisual,const wchar_t *title){
  QWidget *main_window = (QWidget *)tvisual->os_visual.main_window;
  main_window->setWindowTitle(STRING_get_qstring(title));
}

#include <QToolTip>

static int64_t g_status_bar_id=0;
static bool g_program_is_shutting_down = false;

static void set_status_bar_text(const char *title){
  static int s_len_last_title = 10;
  static char *s_last_title=(char*)calloc(1, s_len_last_title + 2);

  if (strcmp(s_last_title, title)){
    
    //printf("SETTIKNG text -%s-. Before: -%s-\n", title, last_title);
    
    //EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;
    for(auto *bottom_bar : g_bottom_bars){      
      bottom_bar->status_label->setText(title);
    }

    int len = strlen(title);
    
    if (len > s_len_last_title){
      s_last_title = (char*)malloc(len+2);
      s_len_last_title = len;
    }
    
    strcpy(s_last_title, title);
  }
}

int64_t GFX_SetStatusBar(const char *title){
  //QMainWindow *main_window = (QMainWindow *)tvisual->os_visual.main_window;
  //main_window->statusBar()->message(title);

  // When shutting down, the "Program is shutting down" message must not be
  // overwritten by, for example, a focus-out handler calling this function
  // with an empty string.
  if (g_program_is_shutting_down)
    return ++g_status_bar_id;

  set_status_bar_text(title);
  
  //QToolTip::showText(QCursor::pos(),title,NULL,QRect());

  return ++g_status_bar_id;
}

void GFX_RemoveStatusbarText(int64_t id){
  if (g_program_is_shutting_down)
    return;

  if (id==g_status_bar_id)
    set_status_bar_text("");
}

void GFX_ShowProgramIsShuttingDown(void){
  if (g_program_is_shutting_down)
    return;

  g_program_is_shutting_down = true;

  set_status_bar_text("Program is shutting down");

  // There is no event loop left to paint the labels, so paint them right away.
  for(auto *bottom_bar : g_bottom_bars)
    bottom_bar->status_label->repaint();

  static const char *prefix = "Shutting down... - ";

  // Use allWidgets instead of topLevelWidgets: some windows, such as the
  // mixer window, are real top-level windows but have the main window as
  // their Qt parent (transient windows), and are therefore not returned by
  // topLevelWidgets().
  for (QWidget *widget : QApplication::allWidgets()){
    if (widget->isVisible()==false || widget->isWindow()==false)
      continue;

    // Don't change the title of popup menus, tooltips, etc.
    const Qt::WindowType window_type = widget->windowType();
    if (window_type != Qt::Window && window_type != Qt::Dialog && window_type != Qt::Tool)
      continue;

    QString title = widget->windowTitle();
    if (title.isEmpty())
      title = QCoreApplication::applicationName(); // The title Qt displays when windowTitle() is empty.

    if (title.isEmpty())
      widget->setWindowTitle("Shutting down...");
    else
      widget->setWindowTitle(QString(prefix) + title);
  }
}

void GFX_DisablePainting(void){
  g_main_window->setUpdatesEnabled(false);
}

void GFX_EnablePainting(void){
  g_main_window->setUpdatesEnabled(true);
}



filepath_t GFX_GetLoadFileName(
                                     struct Tracker_Windows *tvisual,
                                     ReqType reqtype,
                                     const char *seltext,
                                     const filepath_t wdir,
                                     const char *postfixes,
                                     const char *type,
                                     bool program_state_is_valid
){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;

  R_ASSERT_RETURN_IF_FALSE2(g_radium_runs_custom_exec==false, createIllegalFilepath());

  QString dir = isIllegalFilepath(wdir) ? "" : QString::fromWCharArray(wdir.id);
  
  filepath_t filename = radium::FileRequester(editor->editor_layout_widget,
                                              seltext,
                                              dir,
                                              type,
                                              postfixes,
                                              true
                                              ).get_filename(program_state_is_valid);
  
  if(isIllegalFilepath(filename) || STRING_equals(filename.id, ""))
    return createIllegalFilepath();

  return filename;
}

filepath_t GFX_GetSaveFileName(
                               struct Tracker_Windows *tvisual,
                               ReqType reqtype,
                               const char *seltext,
                               const filepath_t wdir,
                               const char *postfixes,
                               const char *type,
                               const char *default_suffix,
                               bool program_state_is_valid
                               ){
  EditorWidget *editor=(EditorWidget *)tvisual->os_visual.widget;

  R_ASSERT_RETURN_IF_FALSE2(g_radium_runs_custom_exec==false, createIllegalFilepath());

  QString dir = isIllegalFilepath(wdir) ? "" : QString::fromWCharArray(wdir.id);
  
  filepath_t filename = radium::FileRequester(editor->editor_layout_widget,
                                              seltext,
                                              dir,
                                              type,
                                              postfixes,
                                              false,
                                              default_suffix
                                              ).get_filename(program_state_is_valid);

  if(isIllegalFilepath(filename) || STRING_equals(filename.id, ""))
    return createIllegalFilepath();

  return filename;
}

static QVector<QPointer<QWidget>> g_modal_widgets;

static void remove_null_and_nonmodal_widgets(void){
  QVector<QPointer<QWidget>> new_modal_widgets;

  for(QPointer<QWidget> &w : g_modal_widgets){
    QWidget *widget = w.data();
    if (widget != NULL){
      if (widget->isModal()==true){
        new_modal_widgets.push_back(w);
      }
    }
  }

  g_modal_widgets = new_modal_widgets;
}

void register_modal_qwidget(QWidget *widget){
#if !defined(RELEASE)
  R_ASSERT_RETURN_IF_FALSE(widget->isModal());
#endif

  //R_ASSERT_NON_RELEASE(!a_modal_widget_is_open());

  remove_null_and_nonmodal_widgets();

  for(auto &w : g_modal_widgets){
    if (w.data()==widget){
      R_ASSERT_NON_RELEASE(false);
      return;
    }
  }

  g_modal_widgets.push_back(QPointer<QWidget>(widget));
}

bool a_modal_widget_is_open(void){
  remove_null_and_nonmodal_widgets();

  for(auto &w : g_modal_widgets){
    auto *w2 = w.data();
    if (w2==NULL)
      R_ASSERT(false);
    else
      if (w2->isVisible())
        return true;
  }

  return false;
}


static double g_last_time = -1;
static double g_ignore_until = -1;

bool GFX_Message_ignore_questionmark(void){
  return TIME_get_ms() <= g_ignore_until;
}

bool GFX_Message_ask_ignore_question_questionmark(void){
  return (TIME_get_ms() - g_last_time) < 2000;
}

void GFX_Message_call_after_showing(bool clicked_ignore){
  g_last_time = TIME_get_ms();
  
  if (clicked_ignore)
    g_ignore_until = g_last_time + 2000;
}

static int show_gfx_message(vector_t *buttons, bool program_state_is_valid, QString message){
  R_ASSERT(THREADING_is_main_thread());

  if (buttons==NULL && GFX_Message_ignore_questionmark())
    return 0;

  ScopedQPointer<MyQMessageBox> msgBox(MyQMessageBox::create(true));

  QFont font = msgBox->font();
  font.setBold(false);
  msgBox->setFont(font);
  
  msgBox->setText(message);

  QString wait_message = "Ignore messages for two seconds";

  
  if(buttons==NULL){

    msgBox->setStandardButtons(QMessageBox::Ok);

    if (GFX_Message_ask_ignore_question_questionmark())
      msgBox->addButton(wait_message, QMessageBox::AcceptRole);  

  } else {

    QPushButton *last_button = NULL;

    VECTOR_FOR_EACH(const char *,button_text,buttons){
      last_button = msgBox->addButton(button_text, QMessageBox::AcceptRole);
    }END_VECTOR_FOR_EACH;

    R_ASSERT(last_button != NULL);
    msgBox->setDefaultButton(last_button);
  }

  
  //msgBox->move(QCursor::pos());
#if PUT_ON_TOP
  RememberGeometryQDialog::num_open_dialogs++;
#endif

  adjustSizeAndMoveWindowToCentre(msgBox);
  
  {
    safeExec(msgBox, program_state_is_valid);
  }
  
#if PUT_ON_TOP
  RememberGeometryQDialog::num_open_dialogs--;
#endif
  
  if (msgBox==NULL) // Theoretically, msgBox could have been deleted while calling exec(). (It is deleted if the parent is deleted, and the parent could basically be any widget)
    return -1;
  
  QAbstractButton *clicked_button = msgBox->clickedButton();

  if (buttons != NULL) {
    if (clicked_button != NULL) {
      for(int i=0;i<buttons->num_elements;i++)
        if(QString((char*)buttons->elements[i])==clicked_button->text()) // This will probably fail if that buggy KDE library is loaded.
          return i;

      for(int i=0;i<buttons->num_elements;i++)
        if(QString((char*)buttons->elements[i]).contains(clicked_button->text())) // Workaround for buggy KDE library. Not a good workaround though.
          return i;
    }

    fprintf(stderr,"******************** \n\n\n\n  ******************* \n\n\n ******** Somethings not working in GFX_Message *************** \n\n\n");

  } else {

    bool clicked_ignore = clicked_button != NULL && clicked_button->text().contains(wait_message);
    GFX_Message_call_after_showing(clicked_ignore);
  
  }

  return 0;
}

bool g_force_regular_gfx_message = false;

static DEFINE_ATOMIC(bool, g_is_showing_message) = false;

int GFX_Message2_internal(vector_t *buttons, bool program_state_is_valid, const char *fmt,...){
  ATOMIC_SET(g_is_showing_message, true);
  
  bool is_main_thread = THREADING_is_main_thread();
  bool has_player_lock = PLAYER_current_thread_has_lock();
  
  if (buttons!=NULL){
    R_ASSERT(is_main_thread);
    R_ASSERT(!has_player_lock);
  }
  
  char message[1000];
  va_list argp;
  
  va_start(argp,fmt);
  /*	vfprintf(stderr,fmt,argp); */
  vsnprintf(message,998,fmt,argp);
  va_end(argp);

  R_ASSERT_NON_RELEASE(g_radium_runs_custom_exec==false);

#if !defined(RELEASE)
  if (g_user_interaction_enabled==false){
    if (is_main_thread){
      const char *message2 = talloc_format("  TESTING. show_gfx_message: %s. Num buttons: %d. Autoreturning false.\n", message, buttons==NULL ? 0 : buttons->num_elements);
      addMessage(message2);
      puts(message2);
      ATOMIC_SET(g_is_showing_message, false);
      return 0;
    }
  }
#endif

    
  if (is_main_thread && has_player_lock==false)
    EVENTLOG_add_event(talloc_strdup(message));

  int ret;
  
  if (g_force_regular_gfx_message || safe_to_run_exec())
	  ret = show_gfx_message(buttons, program_state_is_valid, QString(message));
  else
	  ret = SYSTEM_show_message_menu(buttons, message); // Note: Always ends up here if not on main thread since safe_to_run_exec() returns false if not on main thread.
  
  ATOMIC_SET(g_is_showing_message, false);
  return ret;
}

// Can only be called from the main thread. Shows a non-modal message box and
// returns immediately. See the declaration in OS_visual_input.h for details.
void GFX_Message_async(const char *message, std::initializer_list<const char*> buttons, std::function<void(const std::string&)> callback)
{
	R_ASSERT_RETURN_IF_FALSE(THREADING_is_main_thread());

	MyQMessageBox *msgBox = MyQMessageBox::create(false);
	msgBox->setAttribute(Qt::WA_DeleteOnClose);
	set_window_flags(msgBox, radium::NOT_MODAL);

	msgBox->setText(message);

	std::vector<std::string> button_texts;

	if (buttons.size() == 0)
	{
		msgBox->setStandardButtons(QMessageBox::Ok);
		button_texts.push_back("OK");
	}
	else
	{
		for (const char *button_text : buttons)
		{
			button_texts.push_back(button_text);
			msgBox->addButton(button_text, QMessageBox::AcceptRole);
		}
	}

	adjustSizeAndMoveWindowToCentre(msgBox);

	QObject::connect(msgBox, &QMessageBox::finished, msgBox, [msgBox, button_texts, callback](int)
		{
			std::string selection = GFX_MESSAGE_CLOSED;

			QAbstractButton *clicked_button = msgBox->clickedButton();

			if (clicked_button != NULL)
			{
				for (int i = 0 ; i < (int)button_texts.size() ; i++)
				{
					QString button_text = QString::fromStdString(button_texts[i]);

					if (clicked_button->text() == button_text)
					{
						selection = button_texts[i];
						break;
					}
				}

				if (selection == GFX_MESSAGE_CLOSED) // Workaround for buggy KDE library.
				{
					for (int i = 0 ; i < (int)button_texts.size() ; i++)
					{
						QString button_text = QString::fromStdString(button_texts[i]);

						if (clicked_button->text().contains(button_text))
						{
							selection = button_texts[i];
							break;
						}
					}
				}
			}

			if (callback)
				callback(selection);
		});

	safeShow(msgBox);
}

// Note: Can be called from any thread
bool GFX_is_showing_message(void){
  return ATOMIC_GET(g_is_showing_message);
}

void GFX_addMessage_internal(const char *message){
  addMessage(message);
}


/*
static QMessageBox *progressBox = NULL;

void GFX_OpenProgress(const char *message){
  delete progressBox;

  progressBox = new QMessageBox(g_editor);
  progressBox->setStandardButtons(0);
  progressBox->setText(QString(message) + "             \n            \n              \n                \n               \n");
  safeShow(progressBox);
  for(int i=0; i < 1000 ; i++){
    progressBox->repaint();
    QCoreApplication::processEvents(QEventLoop::ExcludeUserInputEvents);
    msleep(1);
  }
}

void GFX_ShowProgressMessage(const char *message){
  if (progressBox == NULL)
    GFX_OpenProgress("...");

  progressBox->setInformativeText(message);
  progressBox->repaint();
  QCoreApplication::processEvents(QEventLoop::ExcludeUserInputEvents);
}

void GFX_CloseProgress(void){
  delete progressBox;
  progressBox = NULL;
}
*/

const char *GFX_qVersion(void){
  return talloc_format("%s: %s", qVersion(), QSysInfo::buildAbi().toUtf8().constData());
}


#if 0  
void GFX_showChanceHelpWindow(void){
    static MyQMessageBox *msgBox = new MyQMessageBox;
        
    msgBox->setText("Chance text");
    msgBox->setInformativeText(
                               QString(talloc_format("<pre><span class=\"inner-pre\" style=\"font-size: %dpx\">", QApplication::font().pointSize()*2)) +
                               "Chance text lets you set the probability for this note or pitch to play.\n"
                               "\n"
                               "Chance text format: \"xx\", where\n"
                               "\n"
                               "  0 = lowest chance, ff = highest chance. (hex format)\n"
                               "\n"
                               "Examples:\n"
                               "\n"
                               "  xx = 80: 50% chance of this note playing\n"
                               "  xx =  0: 0% chance of this note playing\n"
                               "  xx = ff: 255/256 chance of this note playing\n"
                               "\n"
                               "To remove a chance text (to make sure the note is always played), press DEL.\n"
                               "\n"
                               "To control the chance of individual voices in the note duplicator,\n"
                               "you can automate the \"System Chance 1\", \"System Chance 2\", etc. effects instead.\n"
                               "(Note that the value \"ff\" is interpreted as 256 when automating the chance\n"
                               "of individual voices in the note duplicator so you don't have to worry about\n"
                               "the voices not always playing.)\n"
                               "\n"                               
                               "</scan></pre>"                               
                               );
    msgBox->setStandardButtons(QMessageBox::Ok);

    msgBox->setModal(false);
     
    safeShowOrExec(msgBox);
}
#endif

