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

#include <QColor>
#include <QComboBox>
#include <QDialog>
#include <QDialogButtonBox>
#include <QFont>
#include <QFrame>
#include <QGroupBox>
#include <QHBoxLayout>
#include <QLabel>
#include <QLineEdit>
#include <QMessageBox>
#include <QPalette>
#include <QPushButton>
#include <QShortcut>
#include <QSignalBlocker>
#include <QVBoxLayout>

#include <algorithm>

#include "FocusSniffers.h"
#include "Qt_mix_colors.h"
#include "LLM_client.hpp"
#include "LLM_settings_store.hpp"
#include "../common/settings_proc.h"


namespace radium
{
namespace llm
{

// The New/Rename account dialogs need FocusSnifferQLineEdit: Radium's global
// keyboard handling otherwise consumes the key presses and the plain
// QLineEdit never receives them.
static inline QString ask_for_account_name(QWidget *parent, const QString &title, const QString &initial)
{
    QDialog dialog(parent);
    dialog.setWindowTitle(title);
    dialog.setMinimumWidth(320);

    QVBoxLayout *layout = new QVBoxLayout(&dialog);
    FocusSnifferQLineEdit *edit = new FocusSnifferQLineEdit;
    edit->setText(initial);

    layout->addWidget(new QLabel("Name:"));
    layout->addWidget(edit);

    QDialogButtonBox *buttons = new QDialogButtonBox(QDialogButtonBox::Ok | QDialogButtonBox::Cancel);
    layout->addWidget(buttons);
    QObject::connect(buttons, &QDialogButtonBox::accepted, &dialog, &QDialog::accept);
    QObject::connect(buttons, &QDialogButtonBox::rejected, &dialog, &QDialog::reject);
    QObject::connect(edit, &QLineEdit::returnPressed, &dialog, &QDialog::accept);
    {
      QShortcut *escape = new QShortcut(QKeySequence(Qt::Key_Escape), &dialog);
      QObject::connect(escape, &QShortcut::activated, &dialog, &QDialog::reject);
    }

    edit->setFocus();
    edit->selectAll();

    if (dialog.exec() != QDialog::Accepted)
      return QString();

    return edit->text().trimmed();
}

static inline bool ask_for_new_account(QWidget *parent,
                                       const QVector<LLMConnection> &connections,
                                       const QString &editing_connection_id,
                                       LLMConnection *result)
{
    const LLMConfig config = get_dialog_config();
    const QVector<LLMProviderPreset> presets = provider_presets();

    QDialog dialog(parent);
    dialog.setWindowTitle("New provider account");
    dialog.setMinimumWidth(360);

    QVBoxLayout *layout = new QVBoxLayout(&dialog);

    FocusSnifferQComboBox *preset_combo = new FocusSnifferQComboBox(NULL);
    preset_combo->addItem("Current settings", -1);
    for (int i = 0; i < presets.size(); i++)
      preset_combo->addItem(presets[i].label, i);

    FocusSnifferQLineEdit *name_edit = new FocusSnifferQLineEdit;

    layout->addWidget(new QLabel("Preset:"));
    layout->addWidget(preset_combo);
    layout->addWidget(new QLabel("Name:"));
    layout->addWidget(name_edit);

    QDialogButtonBox *buttons = new QDialogButtonBox(QDialogButtonBox::Ok | QDialogButtonBox::Cancel);
    layout->addWidget(buttons);
    QObject::connect(buttons, &QDialogButtonBox::accepted, &dialog, &QDialog::accept);
    QObject::connect(buttons, &QDialogButtonBox::rejected, &dialog, &QDialog::reject);
    {
      QShortcut *escape = new QShortcut(QKeySequence(Qt::Key_Escape), &dialog);
      QObject::connect(escape, &QShortcut::activated, &dialog, &QDialog::reject);
    }

    auto suggested_name = [connections, editing_connection_id, preset_combo, presets, config]() -> QString
    {
      const int preset_index = preset_combo->currentData().toInt();
      if (preset_index >= 0)
        return unique_connection_name(connections, presets[preset_index].label);

      const int editing_index = index_of_connection(connections, editing_connection_id);
      const QString base_url = editing_index >= 0 ? connections[editing_index].base_url : config.base_url;
      return unique_connection_name(connections, default_connection_name(base_url));
    };
    QObject::connect(preset_combo, static_cast<void (QComboBox::*)(int)>(&QComboBox::currentIndexChanged),
                     [name_edit, suggested_name](int)
    {
      name_edit->setText(suggested_name());
      name_edit->selectAll();
      // Let the user replace the suggestion by typing immediately.
      name_edit->setFocus();
    });
    name_edit->setText(suggested_name());
    name_edit->selectAll();
    name_edit->setFocus();

    if (dialog.exec() != QDialog::Accepted)
      return false;

    LLMConnection connection;
    connection.id = new_connection_id();

    const int preset_index = preset_combo->currentData().toInt();
    if (preset_index >= 0)
    {
      connection.base_url = presets[preset_index].base_url;
      connection.recent_models.push_back(presets[preset_index].model);
    }
    else
    {
      const int editing_index = index_of_connection(connections, editing_connection_id);
      if (editing_index >= 0)
      {
        const LLMConnection &editing = connections[editing_index];
        connection.base_url = editing.base_url;
        connection.api_key = editing.api_key;
        connection.recent_models = editing.recent_models;
      }
      else
      {
        connection.base_url = config.base_url;
        connection.api_key = config.api_key;
      }
      if (connection.recent_models.isEmpty())
        connection.recent_models.push_back(config.model);
    }
    connection.name = unique_connection_name(connections, name_edit->text());

    *result = connection;
    return true;
}

// The provider account editor, shown as the LLM tab in Preferences.
class LLM_provider_accounts_widget : public QWidget
{
public:
  LLM_provider_accounts_widget(QWidget *parent = NULL)
    : QWidget(parent)
  {
    build_ui();
    refresh();
  }

  void refresh(void)
  {
    _connections = read_connections();

    {
      const QSignalBlocker blocker(_connection_combo);
      _connection_combo->clear();
      if (_connections.isEmpty())
      {
        _connection_combo->addItem("(no accounts)", QString(""));
        _editing_connection_id.clear();
      }
      else
      {
        for (const LLMConnection &connection : _connections)
          _connection_combo->addItem(connection.name, connection.id);

        int index = index_of_connection(_connections, _editing_connection_id);
        if (index < 0)
        {
          index = 0;
          _editing_connection_id = _connections[0].id;
        }
        _connection_combo->setCurrentIndex(index);
      }
    }

    const int index = index_of_connection(_connections, _editing_connection_id);
    {
      const QSignalBlocker url_blocker(_url_edit);
      const QSignalBlocker key_blocker(_key_edit);
      if (index >= 0)
      {
        _url_edit->setText(_connections[index].base_url);
        _key_edit->setText(_connections[index].api_key);
      }
      else
      {
        _url_edit->clear();
        _key_edit->clear();
      }
    }

    const bool has_connection = index >= 0;
    _connection_combo->setEnabled(!_connections.isEmpty());
    _account_group->setTitle(has_connection ? QString("Settings for \"%1\":").arg(_connections[index].name) : QString("...Provider settings:"));
    _account_group->setEnabled(has_connection);
    _url_edit->setEnabled(has_connection);
    _key_edit->setEnabled(has_connection);
    _rename_button->setEnabled(has_connection);
    _delete_button->setEnabled(has_connection);
  }

private:
  QVector<LLMConnection> _connections;
  QString _editing_connection_id;

  FocusSnifferQComboBox *_connection_combo = NULL;
  QGroupBox *_account_group = NULL;
  FocusSnifferQLineEdit *_url_edit = NULL;
  FocusSnifferQLineEdit *_key_edit = NULL;
  QPushButton *_rename_button = NULL;
  QPushButton *_delete_button = NULL;

  void build_ui(void)
  {
    _editing_connection_id = SETTINGS_read_qstring("llm_default_connection", "");

    QVBoxLayout *layout = new QVBoxLayout(this);

    QLabel *heading = new QLabel("Provider accounts (shared by all LLM features)");
    {
      QFont font = heading->font();
      font.setBold(true);
      heading->setFont(font);
    }
    layout->addWidget(heading);

    auto add_separator = [layout]()
    {
      QFrame *line = new QFrame;
      line->setFrameShadow(QFrame::Plain);
      line->setLineWidth(1);
      line->setMidLineWidth(0);
      line->setFrameShape(QFrame::HLine);
      // The separator lines in qt4_preferences.ui use WindowText 121. Use the
      // same color so this line has the same visual weight as the others.
      QPalette line_palette = line->palette();
      line_palette.setColor(QPalette::WindowText, QColor(121, 121, 121));
      line->setPalette(line_palette);
      layout->addWidget(line);
    };

    add_separator();

    QLabel *hint = new QLabel("Accounts:");
    hint->setWordWrap(true);
    layout->addWidget(hint);

    _connection_combo = new FocusSnifferQComboBox(this);
    QPushButton *new_button = new QPushButton("New...");
    _rename_button = new QPushButton("Rename...");
    _delete_button = new QPushButton("Delete");

    QHBoxLayout *connection_row = new QHBoxLayout;
    connection_row->addWidget(_connection_combo, 1);
    connection_row->addWidget(new_button);
    connection_row->addWidget(_rename_button);
    connection_row->addWidget(_delete_button);
    layout->addLayout(connection_row);

    add_separator();

    _account_group = new QGroupBox("...Provider settings:");
    QVBoxLayout *account_layout = new QVBoxLayout(_account_group);

    _url_edit = new FocusSnifferQLineEdit(this);
    _key_edit = new FocusSnifferQLineEdit(this);
    _key_edit->setEchoMode(QLineEdit::Password);
    _key_edit->setToolTip("The API key for this account. Free mode uses the hosted relay and needs no key.");

    QLabel *url_label = new QLabel("Base URL:");
    QLabel *key_label = new QLabel("API key:");
    account_layout->addWidget(url_label);
    account_layout->addWidget(_url_edit);
    account_layout->addWidget(key_label);
    account_layout->addWidget(_key_edit);
    layout->addWidget(_account_group);
    layout->addStretch();

    {
      const QColor active_text = palette().color(QPalette::Active, QPalette::Text);
      const QColor active_base = palette().color(QPalette::Active, QPalette::Base);
      const QColor active_window = palette().color(QPalette::Active, QPalette::Window);
      const QColor disabled_text = mix_colors(active_text, active_base, 0.5);
      const QColor disabled_base = mix_colors(active_base, active_window, 0.5);

      auto set_disabled_look = [disabled_text, disabled_base](QWidget *w)
      {
        QPalette pal = w->palette();
        pal.setColor(QPalette::Disabled, QPalette::Text, disabled_text);
        pal.setColor(QPalette::Disabled, QPalette::WindowText, disabled_text);
        pal.setColor(QPalette::Disabled, QPalette::ButtonText, disabled_text);
        pal.setColor(QPalette::Disabled, QPalette::Base, disabled_base);
        pal.setColor(QPalette::Disabled, QPalette::Button, disabled_base);
        pal.setColor(QPalette::Disabled, QPalette::Window, disabled_base);
        w->setPalette(pal);
      };

      set_disabled_look(_connection_combo);
      set_disabled_look(_account_group);
      set_disabled_look(url_label);
      set_disabled_look(_url_edit);
      set_disabled_look(key_label);
      set_disabled_look(_key_edit);
      set_disabled_look(_rename_button);
      set_disabled_look(_delete_button);
    }

    QObject::connect(_connection_combo, static_cast<void (QComboBox::*)(int)>(&QComboBox::currentIndexChanged),
                     [this](int index)
    {
      if (index < 0 || index >= _connections.size())
        return;
      _editing_connection_id = _connection_combo->itemData(index).toString();
      refresh();
    });

    QObject::connect(_url_edit, &QLineEdit::textEdited, [this](const QString &text)
    {
      const int index = index_of_connection(_connections, _editing_connection_id);
      if (index < 0)
        return;
      _connections[index].base_url = text.trimmed();
      write_connections(_connections);
    });
    QObject::connect(_key_edit, &QLineEdit::textEdited, [this](const QString &text)
    {
      const int index = index_of_connection(_connections, _editing_connection_id);
      if (index < 0)
        return;
      _connections[index].api_key = text.trimmed();
      write_connections(_connections);
    });

    QObject::connect(new_button, &QPushButton::released, [this]()
    {
      LLMConnection connection;
      if (!ask_for_new_account(this, _connections, _editing_connection_id, &connection))
        return;
      _connections.push_back(connection);
      write_connections(_connections);
      _editing_connection_id = connection.id;
      refresh();
    });

    QObject::connect(_rename_button, &QPushButton::released, [this]()
    {
      const int index = index_of_connection(_connections, _editing_connection_id);
      if (index < 0)
        return;

      const QString new_name = ask_for_account_name(this, "Rename provider account", _connections[index].name);
      if (new_name.isEmpty() || new_name == _connections[index].name)
        return;

      for (int i = 0; i < _connections.size(); i++)
      {
        if (i != index && _connections[i].name.compare(new_name, Qt::CaseInsensitive) == 0)
        {
          QMessageBox::information(this, "Rename provider account",
                                   QString("There is already an account named \"%1\".").arg(new_name));
          return;
        }
      }

      _connections[index].name = new_name;
      write_connections(_connections);
      refresh();
    });

    QObject::connect(_delete_button, &QPushButton::released, [this]()
    {
      const int index = index_of_connection(_connections, _editing_connection_id);
      if (index < 0)
        return;

      if (QMessageBox::question(this, "Delete provider account",
                                QString("Delete the account \"%1\"?\n\nThe stored API key is removed.").arg(_connections[index].name),
                                QMessageBox::Yes | QMessageBox::No, QMessageBox::No) != QMessageBox::Yes)
        return;

      const QString deleted_id = _connections[index].id;
      _connections.remove(index);
      write_connections(_connections);
      clear_connection_references(deleted_id);

      _editing_connection_id = _connections.isEmpty()
                               ? QString()
                               : _connections[std::min(index, (int)_connections.size() - 1)].id;
      refresh();
    });
  }
};

} // namespace llm
} // namespace radium
