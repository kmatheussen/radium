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


#include <math.h>


#include <QSpinBox>
#include <QLineEdit>
#include <QTextEdit>
#include <QListWidget>
#include <QTableWidgetItem>
#include <QKeyEvent>
#include <QComboBox>
#include <QTreeView>
//#include <QFileDialog>

#include "helpers.h"

#include "../OpenGL/Widget_proc.h"


#define MakeFocusSnifferClass(Class)                                    \
  class FocusSniffer##Class : public GL_PauseCaller, public Class {      \
  public:                                                               \
  bool dontsniff;                                                       \
  FocusSniffer##Class(QWidget *parent_ = NULL, const char *name = "gakk")       \
  : Class(parent_),dontsniff(false)                                     \
    {                                                                   \
    }                                                                   \
  void focusInEvent ( QFocusEvent *e ) override {                       \
    printf("  FOCUS IN\n");                                             \
    if(dontsniff==false)                                                \
      obtain_keyboard_focus_from_widget(this);                          \
    GL_lock();                                                          \
    Class::focusInEvent(e);                                             \
    GL_unlock();                                                        \
  }                                                                     \
  void focusOutEvent ( QFocusEvent *e ) override {                      \
    printf("  FOCUS OUT\n");                                             \
    if(dontsniff==false) {                                              \
      release_keyboard_focus_from_widget(this);                         \
    }                                                                   \
    GL_lock();                                                          \
    Class::focusOutEvent(e);                                            \
    GL_unlock();                                                        \
  }                                                                     \
  void hideEvent (QHideEvent * event_) override {                       \
    if(dontsniff==false) {                                              \
      release_keyboard_focus_from_widget(this);                         \
    }                                                                   \
    Class::hideEvent(event_);                                            \
  }                                                                     \
  void keyPressEvent ( QKeyEvent * event_ ) override {                  \
    if(event_->key()==Qt::Key_Escape){                                   \
      GL_lock();                                                        \
      clearFocus();                                                     \
      GL_unlock();                                                      \
    }                                                                   \
    Class::keyPressEvent(event_);                                        \
  }                                                                     \
  }                                                    



//MakeFocusSnifferClass(QSpinBox);
//MakeFocusSnifferClass(QDoubleSpinBox);
MakeFocusSnifferClass(QLineEdit);
MakeFocusSnifferClass(QTreeView);
//MakeFocusSnifferClass(QComboBox);
//MakeFocusSnifferClass(QFileDialog);
//MakeFocusSnifferClass(QTextEdit);
//MakeFocusSnifferClass(QListWidget);


#if defined(__GNUC__) && __GNUC__ >= 5
#  pragma GCC diagnostic push
#  pragma GCC diagnostic ignored "-Wsuggest-override"
#endif
#include <Qsci/qscilexer.h>
#include <Qsci/qsciscintilla.h>  // <--- Much trouble. Any qt4 alternatives?
#if defined(__GNUC__) && __GNUC__ >= 5
#  pragma GCC diagnostic pop
#endif


class FocusSnifferQsciScintilla : public GL_PauseCaller, public QsciScintilla{
  public:                                                               
  bool dontsniff;
  int zoomguess;
  FocusSnifferQsciScintilla(QWidget *parent_, const char *name = "gakk")  
    : QsciScintilla(parent_),dontsniff(false)
    , zoomguess(0)
    {
    }

  void focusInEvent ( QFocusEvent *e ) override {                                 
    printf("Got focusInEvent\n");
    if(dontsniff==false)
      obtain_keyboard_focus_without_greying_from_widget(this);
    GL_lock();
    QsciScintilla::focusInEvent(e);                                             
    GL_unlock();
  }                                                                     
  void focusOutEvent ( QFocusEvent *e ) override {                                
    printf("Got focusOutEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    GL_lock();
    QsciScintilla::focusOutEvent(e);                                            
    GL_unlock();
  }                                                                     
  void hideEvent (QHideEvent * event_) override {
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                 
    QsciScintilla::hideEvent(event_);          
  }
  void enterEvent(QEnterEvent *event) override {
    setFocus();
    QsciScintilla::enterEvent(event);
  }
  void leaveEvent(QEvent *event) override {
    clearFocus();
    QsciScintilla::leaveEvent(event);
  }
};

class FocusSnifferQTextEdit : public GL_PauseCaller, public QTextEdit{
  public:                                                               
  bool dontsniff;                                                       
  FocusSnifferQTextEdit(QWidget *parent_ = NULL, const char *name = "gakk")  
   : QTextEdit(parent_),dontsniff(false)                                     
    {                                                                   
    }
  void wheelEvent(QWheelEvent *event_) override {                  
    if (event_->modifiers() & Qt::ControlModifier){                
      if (event_->angleDelta().y() > 0)                                     
        zoomIn(1);                                                      
      else                                                              
        zoomOut(1);                                                     
    } else {
      QTextEdit::wheelEvent(event_);
      //set_editor_focus();
    }
  }
  void keyPressEvent ( QKeyEvent * event_ ) override {
    if(event_->key()==Qt::Key_Escape)
      set_editor_focus();
    else
      QTextEdit::keyPressEvent(event_);
  }
  void focusInEvent ( QFocusEvent *e ) override {                                 
    printf("Got focusInEvent\n");
    if(dontsniff==false)
      obtain_keyboard_focus_from_widget(this);
    GL_lock();
    QTextEdit::focusInEvent(e);                                             
    GL_unlock();
  }                                                                     
  void focusOutEvent ( QFocusEvent *e ) override {                                
    printf("Got focusOutEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    GL_lock();
    QTextEdit::focusOutEvent(e);                                            
    GL_unlock();
  }                                                                     
  void hideEvent (QHideEvent * event_) override {
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                 
    QTextEdit::hideEvent(event_);          
  }                                   
};

class FocusSnifferQSpinBox : public GL_PauseCaller, public QSpinBox{
  public:                                                               
  bool dontsniff;

  std::function<void(void)> _show_popup_menu;
  QString _statusbar_text;
    
  FocusSnifferQSpinBox(QWidget *parent_ = NULL, const char *name = "gakk")  
    : QSpinBox(parent_),dontsniff(false)                                     
  {                                                                   
  }
  
  void contextMenuEvent(QContextMenuEvent *event) override {
    if (_show_popup_menu) {
      _show_popup_menu();
    } else
      QSpinBox::contextMenuEvent(event);
  }
  
  void focusInEvent ( QFocusEvent *e ) override {                                 
    printf("Got focusInEvent\n");
    if(dontsniff==false)
      obtain_keyboard_focus_from_widget(this);
    GL_lock();
    QSpinBox::focusInEvent(e);                                             
    GL_unlock();
  }
  
  void focusOutEvent ( QFocusEvent *e ) override {                                
    printf("Got focusOutEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    GL_lock();
    QSpinBox::focusOutEvent(e);                                            
    GL_unlock();
  }
  
  void hideEvent (QHideEvent * event_) override {
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                 
    QSpinBox::hideEvent(event_);          
  }

  void enterEvent(QEnterEvent *event) override {
    if (_statusbar_text != "")
      GFX_SetStatusBar(_statusbar_text.toUtf8().constData());
  }

  void leaveEvent(QEvent *event) override {
    if (_statusbar_text != "")
      GFX_SetStatusBar("");
  }

  void keyPressEvent ( QKeyEvent * event_ ) override {                             
    if(event_->key()==Qt::Key_Escape){                                   
      GL_lock();                                                        
      clearFocus();                                                     
      GL_unlock();                                                      
    }                                                                   
    QSpinBox::keyPressEvent(event_);                                        
  }
  
  void 	wheelEvent ( QWheelEvent * event_ ) override {
    printf("Got wheel event\n");
    QSpinBox::wheelEvent(event_);
    set_editor_focus(); 
  }
};

class FocusSnifferQDoubleSpinBox : public GL_PauseCaller, public QDoubleSpinBox{
  public:                                                               
  bool dontsniff;

  std::function<void(void)> _show_popup_menu;
  QString _statusbar_text;
  
  FocusSnifferQDoubleSpinBox(QWidget *parent_ = NULL, const char *name = "gakk")  
   : QDoubleSpinBox(parent_),dontsniff(false)                                     
  {                                                                   
  }
  
  void contextMenuEvent(QContextMenuEvent *event) override {
    if (_show_popup_menu) {
      _show_popup_menu();
    } else
      QDoubleSpinBox::contextMenuEvent(event);
  }
  
  void focusInEvent ( QFocusEvent *e ) override {                                 
    printf("Got focusInEvent\n");
    if(dontsniff==false)
      obtain_keyboard_focus_from_widget(this);
    GL_lock();
    QDoubleSpinBox::focusInEvent(e);                                             
    GL_unlock();
  }                                                                     
  void focusOutEvent ( QFocusEvent *e ) override {                                
    printf("Got focusOutEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    GL_lock();
    QDoubleSpinBox::focusOutEvent(e);                                            
    GL_unlock();
  }                                                                     
  void hideEvent ( QHideEvent *e ) override {                                
    //printf("Got hideEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    QDoubleSpinBox::hideEvent(e);                                            
  }                                                                     
  void keyPressEvent ( QKeyEvent * event_ ) override {                             
    if(event_->key()==Qt::Key_Escape){                                   
      GL_lock();                                                        
      clearFocus();                                                     
      GL_unlock();                                                      
    }                                                                   
    QDoubleSpinBox::keyPressEvent(event_);                                        
  }                                                                     
  void enterEvent(QEnterEvent *event) override {
    if (_statusbar_text != "")
      GFX_SetStatusBar(_statusbar_text.toUtf8().constData());
  }

  void leaveEvent(QEvent *event) override {
    if (_statusbar_text != "")
      GFX_SetStatusBar("");
  }
  void 	wheelEvent ( QWheelEvent * event_ ) override {
    printf("Got wheel event\n");
    QDoubleSpinBox::wheelEvent(event_);
    set_editor_focus(); 
  }
};

class FocusSnifferQListWidget : public GL_PauseCaller, public QListWidget{
 public:                                                               
  bool dontsniff;                                                       
 FocusSnifferQListWidget(QWidget *parent_, const char *name = "gakk")  
   : QListWidget(parent_),dontsniff(false)                                     
    {                                                                   
    }                                                                   
  void focusInEvent ( QFocusEvent *e ) override {                                 
    printf("Got focusInEvent\n");
    if(dontsniff==false)
      obtain_keyboard_focus_from_widget(this);
    GL_lock();
    QListWidget::focusInEvent(e);                                             
    GL_unlock();
  }                                                                     
  void focusOutEvent ( QFocusEvent *e ) override {                                
    printf("Got focusOutEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    GL_lock();
    QListWidget::focusOutEvent(e);                                            
    GL_unlock();
  }                                                                     
  void hideEvent ( QHideEvent *e ) override {                                
    //printf("Got hideEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    QListWidget::hideEvent(e);                                            
  }                                                                     
  void keyPressEvent ( QKeyEvent * event_ ) override {                             
    if(event_->key()==Qt::Key_Escape){                                   
      GL_lock();                                                        
      clearFocus();                                                     
      GL_unlock();                                                      
    }                                                                   
    QListWidget::keyPressEvent(event_);                                        
  }                                                                     
};


class FocusSnifferQComboBox : public GL_PauseCaller, public QComboBox{
 public:                                                               
  bool dontsniff;                                                       
 FocusSnifferQComboBox(QWidget *parent_, const char *name = "gakk")  
   : QComboBox(parent_),dontsniff(true)                                     
    {                                                                   
    }                                                                   
  void focusInEvent ( QFocusEvent *e ) override {                                 
    printf("combo Got focusInEvent\n");
    if(dontsniff==false)
      obtain_keyboard_focus_from_widget(this);
    GL_lock();
    QComboBox::focusInEvent(e);                                             
    GL_unlock();
  }                                                                     
  void focusOutEvent ( QFocusEvent *e ) override {                                
    printf("combo Got focusOutEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    GL_lock();
    QComboBox::focusOutEvent(e);                                            
    GL_unlock();
    set_editor_focus();
  }                                                                     
  void hideEvent ( QHideEvent *e ) override {                                
    //printf("Got hideEvent\n");
    const bool had_focus = hasFocus();
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    QComboBox::hideEvent(e);
    if (had_focus)
      set_editor_focus();
  }                                                                     
  void keyPressEvent ( QKeyEvent * event_ ) override {                             
    if(event_->key()==Qt::Key_Escape){                                   
      GL_lock();                                                        
      clearFocus();
      set_editor_focus();
      GL_unlock();                                                      
    }                                                                   
    QComboBox::keyPressEvent(event_);                                        
  }                                                                     
};

#if 0
class FocusSnifferQFileDialog : public GL_PauseCaller, public QFileDialog{
 public:                                                               
  bool dontsniff;                                                       
 FocusSnifferQComboBox(QWidget *parent_, const char *name = "gakk")  
   : QFuile(parent_),dontsniff(true)                                     
    {                                                                   
    }                                                                   
  void focusInEvent ( QFocusEvent *e ) override {                                 
    printf("combo Got focusInEvent\n");
    if(dontsniff==false)
      obtain_keyboard_focus_from_widget(this);
    GL_lock();
    QComboBox::focusInEvent(e);                                             
    GL_unlock();
  }                                                                     
  void focusOutEvent ( QFocusEvent *e ) override {                                
    printf("combo Got focusOutEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    GL_lock();
    QComboBox::focusOutEvent(e);                                            
    GL_unlock();
    set_editor_focus();
  }                                                                     
  void hideEvent ( QHideEvent *e ) override {                                
    //printf("Got hideEvent\n");
    const bool had_focus = hasFocus();
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }                                                                   
    QComboBox::hideEvent(e);
    if (had_focus)
      set_editor_focus();
  }                                                                     
  void keyPressEvent ( QKeyEvent * event_ ) override {                             
    if(event_->key()==Qt::Key_Escape){                                   
      GL_lock();                                                        
      clearFocus();
      set_editor_focus();
      GL_unlock();                                                      
    }                                                                   
    QComboBox::keyPressEvent(event_);                                        
  }                                                                     
};
#endif

#if 0
class FocusSnifferQTableWidget : public QTableWidget{
  public:                                                               
  bool dontsniff;                                                       
 FocusSnifferQTableWidget(QWidget *parent_, const char *name = "gakk")  
   : QTableWidget(parent_),dontsniff(false)                                     
    {                                                                   
    }                                                                   
  void focusInEvent ( QFocusEvent *e ) override {                                 
    printf("Got focusInEvent\n");
    if(dontsniff==false)
      obtain_keyboard_focus_from_widget(this);
    GL_lock();
    QTableWidget::focusInEvent(e);                                             
    GL_unlock();
  }                                                                     
  void focusOutEvent ( QFocusEvent *e ) override {                                
    printf("Got focusOutEvent\n");
    if(dontsniff==false) {
      release_keyboard_focus_from_widget(this);
    }    
    GL_lock();                                                               
    QTableWidget::focusOutEvent(e);                                            
    GL_unlock();
  }                                                                     
};
                                                    

#define FocusSnifferQTableWidgetItem QTableWidgetItem


#endif

