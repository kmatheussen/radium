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

#include <QEvent>
#include <QFontDatabase>
#include <QFontMetrics>
#include <QFrame>
#include <QHash>
#include <QHBoxLayout>
#include <QKeyEvent>
#include <QLabel>
#include <QMenu>
#include <QPlainTextEdit>
#include <QPushButton>
#include <QScrollBar>
#include <QShortcut>
#include <QTextCharFormat>
#include <QTextCursor>
#include <QTextOption>
#include <QTimer>
#include <QToolButton>
#include <QVBoxLayout>
#include <QWidget>

#include <functional>
#include <memory>
#include <utility>

#include "FocusSniffers.h"
#include "Qt_colors_proc.h"
#include "Qt_MyQButton.h"

#include "../common/OS_visual_input.h"

#include "LLM_main_session.hpp"
#include "LLM_prompt_history.hpp"
#include "LLM_settings_dialog.hpp"


// Settings key for the main-window prompt history.
static const char *LLM_MAIN_PROMPT_HISTORY_SETTINGS_KEY = "main_llm_prompt_history";


// The main window's LLM prompt, shown in a panel to the right of the editor:
// a scrollable transcript above a prompt row. The LLM can propose Scheme code,
// which is shown in the transcript and run only after the user confirms it.
class LLM_main_widget : public QWidget
{
public:
	explicit LLM_main_widget(QWidget *parent = NULL)
		: QWidget(parent)
	{
		setObjectName("llm_main_widget");
		setAutoFillBackground(true);

		_prompt_history = radium::llm::load_prompt_history(LLM_MAIN_PROMPT_HISTORY_SETTINGS_KEY);

		_prompt_format.setFontWeight(QFont::Bold);
		_question_format.setFontWeight(QFont::Bold);
		_status_format.setFontWeight(QFont::Bold);
		_error_format.setForeground(QColor(200, 60, 60));
		_code_format.setFont(QFontDatabase::systemFont(QFontDatabase::FixedFont));

		// No margins and no frame: the terminal uses the full width of the
		// panel.
		QVBoxLayout *main_layout = new QVBoxLayout(this);
		main_layout->setContentsMargins(0, 0, 0, 0);
		main_layout->setSpacing(0);

		QFrame *frame = new QFrame(this);
		frame->setFrameShape(QFrame::NoFrame);
		frame->setFrameShadow(QFrame::Plain);
		frame->setLineWidth(0);
		frame->setAutoFillBackground(true);
		main_layout->addWidget(frame);

		QVBoxLayout *frame_layout = new QVBoxLayout(frame);
		frame_layout->setContentsMargins(0, 0, 0, 0);
		frame_layout->setSpacing(0);

		_transcript = new QPlainTextEdit(frame);
		_transcript->setReadOnly(true);
		_transcript->setFrameShape(QFrame::NoFrame);
		_transcript->setLineWrapMode(QPlainTextEdit::WidgetWidth);
		_transcript->setWordWrapMode(QTextOption::WrapAtWordBoundaryOrAnywhere);
		_transcript->setHorizontalScrollBarPolicy(Qt::ScrollBarAlwaysOff);
		_transcript->setVerticalScrollBarPolicy(Qt::ScrollBarAsNeeded);
		_transcript->setTextInteractionFlags(Qt::TextSelectableByMouse | Qt::TextSelectableByKeyboard);
		_transcript->setSizePolicy(QSizePolicy::Expanding, QSizePolicy::Expanding);
		_transcript->setMinimumWidth(0);
		_transcript->setMinimumHeight(40);
		_transcript->setPlaceholderText("The conversation with the LLM will appear here.");
		frame_layout->addWidget(_transcript, 1);

		_confirmation_widget = new QWidget(frame);
		QHBoxLayout *confirmation_layout = new QHBoxLayout(_confirmation_widget);
		confirmation_layout->setContentsMargins(0, 0, 0, 0);
		confirmation_layout->setSpacing(2);

		_confirmation_label = new QLabel(_confirmation_widget);
		_confirmation_label->setWordWrap(true);
		confirmation_layout->addWidget(_confirmation_label, 1);

		_confirm_yes_button = new QPushButton("Yes", _confirmation_widget);
		confirmation_layout->addWidget(_confirm_yes_button);

		_confirm_no_button = new QPushButton("No", _confirmation_widget);
		confirmation_layout->addWidget(_confirm_no_button);

		frame_layout->addWidget(_confirmation_widget);
		_confirmation_widget->hide();

		_controls_widget = new QWidget(frame);
		QHBoxLayout *controls_layout = new QHBoxLayout(_controls_widget);
		controls_layout->setContentsMargins(0, 0, 0, 0);
		controls_layout->setSpacing(2);

		_menu_button = new MyQButton(frame);
		_menu_button->setText(QString::fromUtf8("\xe2\x98\xb0")); // ☰
		_menu_button->_statusbar_text = "Menu";
		_menu_button->setPopupMode(QToolButton::InstantPopup);
		// MyQButton draws its box one pixel inside the widget by default, which
		// would make the menu button look smaller than the Ask/Cancel buttons
		// next to it. Let it fill the whole widget instead.
		_menu_button->x1_border = 0;
		_menu_button->x2_border = 0;
		_menu_button->y1_border = 0;
		_menu_button->y2_border = 0;
		{
			QMenu *menu = new QMenu(_menu_button);

			menu->addAction("New", this, [this]()
			{
				_transcript->clear();
				if (_session)
					_session->clear_history();
			});
			menu->addAction("LLM Settings", this, [this]()
			{
				radium::llm::show_settings_dialog(this, radium::llm::LLMTask::Main);
			});

			_menu_button->setMenu(menu);
		}

		_prompt_marker = new QLabel(">", frame);
		{
			QFont marker_font = _prompt_marker->font();
			marker_font.setBold(true);
			_prompt_marker->setFont(marker_font);

			// Blend the prompt marker with the transcript/input background.
			_prompt_marker->setAutoFillBackground(true);
			QPalette marker_palette = _prompt_marker->palette();
			marker_palette.setColor(QPalette::Window, marker_palette.color(QPalette::Base));
			_prompt_marker->setPalette(marker_palette);
		}
		controls_layout->addWidget(_menu_button);
		controls_layout->addWidget(_prompt_marker);

		_prompt_edit = new FocusSnifferQLineEdit(frame);
		_prompt_edit->setFrame(false);
		// Rounded corners, like the buttons next to it. The background color is
		// left to the palette set by setWidgetColors(), so it follows palette and
		// theme changes without a color stylesheet.
		_prompt_edit->setStyleSheet("QLineEdit { border: 0; border-radius: 4px; }");
		_prompt_edit->setPlaceholderText("Ask the LLM...");
		_prompt_edit->installEventFilter(this);
		controls_layout->addWidget(_prompt_edit, 1);

		_ask_button = new QPushButton("Ask", frame);
		controls_layout->addWidget(_ask_button);

		_cancel_button = new QPushButton("Cancel", frame);
		_cancel_button->setEnabled(false);
		controls_layout->addWidget(_cancel_button);

		frame_layout->addWidget(_controls_widget);

		QObject::connect(_ask_button, &QPushButton::clicked, [this](){ submit_prompt(); });
		QObject::connect(_cancel_button, &QPushButton::clicked, [this](){ if (_session) _session->cancel(); });
		QObject::connect(_prompt_edit, &QLineEdit::returnPressed, [this](){ submit_prompt(); });
		QObject::connect(_prompt_edit, &QLineEdit::textChanged, [this](){ update_ask_button(); });
		QObject::connect(_confirm_yes_button, &QPushButton::clicked, [this](){ answer_confirmation(true); });
		QObject::connect(_confirm_no_button, &QPushButton::clicked, [this](){ answer_confirmation(false); });

		set_statusbar_text(_transcript, "Conversation with the LLM. Scroll to see previous replies; click and drag to select text.");
		set_statusbar_text(_prompt_marker, "Prompt");
		set_statusbar_text(_prompt_edit, "Ask the LLM to explain or change something in Radium. It can inspect and control Radium with Scheme code, which you confirm before it runs.");
		set_statusbar_text(_ask_button, "Ask the LLM");
		set_statusbar_text(_cancel_button, "Cancel the active LLM request");
		set_statusbar_text(_confirm_yes_button, "Run the Scheme code above.");
		set_statusbar_text(_confirm_no_button, "Do not run the Scheme code above.");

		_escape_shortcut = new QShortcut(QKeySequence(Qt::Key_Escape), this);
		_escape_shortcut->setContext(Qt::WindowShortcut);
		_escape_shortcut->setEnabled(false);
		QObject::connect(_escape_shortcut, &QShortcut::activated, [this](){ answer_confirmation(false); });

		_confirmation_timer = new QTimer(this);
		_confirmation_timer->setInterval(80);
		QObject::connect(_confirmation_timer, &QTimer::timeout, [this](){ ensure_confirmation_keyboard_focus(); });

		// Applies the current palette to the terminal. updatePalette() gives
		// widgets inside this widget the configured LLM background color, so a
		// later global updateAll() updates it without using a stylesheet.
		setWidgetColors(this);

		_session = std::make_unique<radium::llm::MainLLMSession>(radium::llm::MainLLMSessionHost{
			[this](const QString &text){ append_terminal_text(text, _status_format); },
			[this](const QString &text){ append_terminal_text("Error: " + text, _error_format); },
			[this](const QString &code){ append_terminal_text("\nScheme code:\n" + code, _code_format); },
			[this](const QString &result){ append_terminal_text("\nScheme result:\n" + result, _code_format); },
			[this](bool busy){ set_busy(busy); },
			[this](const QString &question, std::function<void(bool)> callback){ return ask_confirmation(question, std::move(callback)); },
		});

		update_ask_button();
		update_control_row_heights();
	}

	~LLM_main_widget() override
	{
		if (_session)
			_session->shutdown();
		if (_confirmation_timer != NULL)
			_confirmation_timer->stop();
		set_confirmation_keyboard_focus(false);
	}

protected:
	bool eventFilter(QObject *watched, QEvent *event) override
	{
		if (event->type() == QEvent::Enter)
		{
			const QString text = _statusbar_texts.value(watched);
			if (!text.isEmpty())
				GFX_SetStatusBar(text.toUtf8().constData());
		}
		else if (event->type() == QEvent::Leave)
		{
			if (!_statusbar_texts.value(watched).isEmpty())
				GFX_SetStatusBar("");
		}

		if (event->type() == QEvent::KeyPress && watched == _prompt_edit)
		{
			QKeyEvent *key_event = static_cast<QKeyEvent*>(event);
			if (key_event->key() == Qt::Key_Up)
			{
				navigate_prompt_history(true);
				return true;
			}
			if (key_event->key() == Qt::Key_Down)
			{
				navigate_prompt_history(false);
				return true;
			}
		}

		if (event->type() == QEvent::KeyPress && watched == _transcript)
		{
			QKeyEvent *key_event = static_cast<QKeyEvent*>(event);
			if (key_event->key() == Qt::Key_Escape)
			{
				if (_confirmation_pending)
					answer_confirmation(false);
				else
					_prompt_edit->setFocus();
				return true;
			}
		}

		return QWidget::eventFilter(watched, event);
	}

	void changeEvent(QEvent *event) override
	{
		if (event->type() == QEvent::FontChange)
			update_control_row_heights();

		QWidget::changeEvent(event);
	}

private:
	void set_statusbar_text(QWidget *widget, const QString &text)
	{
		if (widget == NULL)
			return;

		widget->setToolTip("");
		_statusbar_texts.insert(widget, text);
		widget->installEventFilter(this);
	}

	void submit_prompt(void)
	{
		const QString prompt = _prompt_edit->text().trimmed();
		if (prompt.isEmpty() || _busy || _confirmation_pending || _session == NULL)
			return;

		append_terminal_text("> " + prompt, _prompt_format);
		remember_prompt(prompt);
		_prompt_edit->clear();
		_prompt_history_index = -1;
		_session->ask(prompt);
	}

	void remember_prompt(const QString &prompt)
	{
		// Reload the stored list and merge, since other Radium instances or
		// prompts from earlier runs may have changed it.
		QStringList history = radium::llm::load_prompt_history(LLM_MAIN_PROMPT_HISTORY_SETTINGS_KEY);
		for (const QString &entry : _prompt_history)
			if (!history.contains(entry))
				history.append(entry);
		if (history.isEmpty() || history.last() != prompt)
			history.append(prompt);
		while (history.size() > radium::llm::LLM_PROMPT_HISTORY_MAX_SIZE)
			history.removeFirst();
		radium::llm::save_prompt_history(LLM_MAIN_PROMPT_HISTORY_SETTINGS_KEY, history);
		_prompt_history = history;
		_prompt_history_index = -1;
	}

	void navigate_prompt_history(bool up)
	{
		if (_prompt_history.isEmpty())
			return;

		if (up)
		{
			if (_prompt_history_index == -1)
				_prompt_history_index = _prompt_history.size() - 1;
			else if (_prompt_history_index > 0)
				_prompt_history_index--;
		}
		else
		{
			if (_prompt_history_index == -1)
				return;
			_prompt_history_index++;
			if (_prompt_history_index >= _prompt_history.size())
				_prompt_history_index = -1;
		}

		if (_prompt_history_index == -1)
			_prompt_edit->setText("");
		else
			_prompt_edit->setText(_prompt_history.at(_prompt_history_index));
	}

	bool ask_confirmation(const QString &question, std::function<void(bool)> callback)
	{
		if (_confirmation_pending)
			return false;

		append_terminal_text(question, _question_format);
		_confirmation_callback = std::move(callback);
		_confirmation_pending = true;
		_confirmation_label->setText(question);
		update_controls();
		ensure_confirmation_keyboard_focus();
		_confirmation_timer->start();
		return true;
	}

	void answer_confirmation(bool yes)
	{
		if (!_confirmation_pending)
			return;

		_confirmation_pending = false;
		_confirmation_timer->stop();
		set_confirmation_keyboard_focus(false);

		std::function<void(bool)> callback = std::move(_confirmation_callback);
		_confirmation_callback = nullptr;

		update_controls();

		if (callback)
			callback(yes);

		if (!_busy && !_confirmation_pending)
			focus_prompt_if_visible();
	}

	void ensure_confirmation_keyboard_focus(void)
	{
		if (!_confirmation_pending || !isVisible())
			return;

		_confirmation_keyboard_focus_obtained = true;
		if (!_confirm_yes_button->hasFocus() && !_confirm_no_button->hasFocus())
			_confirm_yes_button->setFocus(Qt::OtherFocusReason);
		obtain_keyboard_focus();
	}

	void set_confirmation_keyboard_focus(bool active)
	{
		if (active == _confirmation_keyboard_focus_obtained)
			return;

		_confirmation_keyboard_focus_obtained = active;
		if (active)
			obtain_keyboard_focus();
		else
			release_keyboard_focus();
	}

	void set_busy(bool busy)
	{
		_busy = busy;
		update_controls();
		if (!busy)
			focus_prompt_if_visible();
	}

	void update_ask_button(void)
	{
		_ask_button->setEnabled(!_busy && !_confirmation_pending && !_prompt_edit->text().trimmed().isEmpty());
	}

	void update_controls(void)
	{
		const bool pending = _confirmation_pending;

		_controls_widget->setVisible(!pending);
		_confirmation_widget->setVisible(pending);
		_escape_shortcut->setEnabled(pending);

		update_ask_button();
		_prompt_edit->setEnabled(!_busy && !pending);
		_cancel_button->setEnabled(_busy);

		if (pending)
		{
			ensure_confirmation_keyboard_focus();
			_confirmation_timer->start();
		}
		else
		{
			_confirmation_timer->stop();
			set_confirmation_keyboard_focus(false);
		}
	}

	void focus_prompt_if_visible(void)
	{
		if (_prompt_edit == NULL || !isVisible() || _confirmation_pending || _busy)
			return;

		_controls_widget->setVisible(true);
		_prompt_edit->setFocus(Qt::OtherFocusReason);
		obtain_keyboard_focus();
	}

	// Appends one conversation entry to the terminal. The entries wrap at
	// the widget width, so neither the text nor the widget can widen the
	// main window.
	void append_terminal_text(const QString &text, const QTextCharFormat &format)
	{
		QScrollBar *scroll_bar = _transcript->verticalScrollBar();
		const bool was_at_bottom = scroll_bar->value() >= scroll_bar->maximum() - 2;

		QTextCursor cursor(_transcript->document());
		cursor.movePosition(QTextCursor::End);
		if (!_transcript->document()->isEmpty())
			cursor.insertBlock();

		const QStringList lines = text.split('\n');
		for (int i = 0; i < lines.size(); i++)
		{
			if (i > 0)
				cursor.insertBlock();
			cursor.insertText(lines.at(i), format);
		}

		if (was_at_bottom)
			QTimer::singleShot(0, this, [this]()
			{
				QScrollBar *bar = _transcript->verticalScrollBar();
				bar->setValue(bar->maximum());
			});
	}

	// Every widget in the prompt and confirmation rows must have the same
	// top and bottom. Qt's frameless QLineEdit and the QToolButton-based menu
	// button get a smaller height hint than a QPushButton, so the tallest hint
	// is applied to all of them. Doing it on FontChange keeps the rows aligned
	// when the font (and with it the button height) changes.
	void update_control_row_heights(void)
	{
		QWidget *const widgets[] = {
			_prompt_marker,
			_prompt_edit,
			_ask_button,
			_cancel_button,
			_menu_button,
			_confirm_yes_button,
			_confirm_no_button,
		};

		int height = 0;
		for (QWidget *widget : widgets)
			if (widget != NULL && widget->sizeHint().height() > height)
				height = widget->sizeHint().height();

		if (height <= 0)
			return;

		for (QWidget *widget : widgets)
			if (widget != NULL)
				widget->setFixedHeight(height);
	}

	MyQButton *_menu_button = NULL;
	QWidget *_controls_widget = NULL;
	QWidget *_confirmation_widget = NULL;
	QLabel *_prompt_marker = NULL;
	QLabel *_confirmation_label = NULL;
	QPlainTextEdit *_transcript = NULL;
	FocusSnifferQLineEdit *_prompt_edit = NULL;
	QPushButton *_ask_button = NULL;
	QPushButton *_cancel_button = NULL;
	QPushButton *_confirm_yes_button = NULL;
	QPushButton *_confirm_no_button = NULL;
	QShortcut *_escape_shortcut = NULL;
	QTimer *_confirmation_timer = NULL;

	std::unique_ptr<radium::llm::MainLLMSession> _session;

	QTextCharFormat _prompt_format;
	QTextCharFormat _question_format;
	QTextCharFormat _status_format;
	QTextCharFormat _error_format;
	QTextCharFormat _code_format;

	bool _busy = false;
	bool _confirmation_pending = false;
	bool _confirmation_keyboard_focus_obtained = false;
	std::function<void(bool)> _confirmation_callback;
	QHash<QObject*, QString> _statusbar_texts;
	QStringList _prompt_history;
	int _prompt_history_index = -1;
};
