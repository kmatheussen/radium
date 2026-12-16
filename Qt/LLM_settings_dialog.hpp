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
#include <QEvent>
#include <QFont>
#include <QGroupBox>
#include <QHBoxLayout>
#include <QHash>
#include <QLabel>
#include <QLineEdit>
#include <QPalette>
#include <QPointer>
#include <QPushButton>
#include <QSet>
#include <QSignalBlocker>
#include <QSpinBox>
#include <QVBoxLayout>

#include <memory>
#include <functional>

#include "helpers.h"
#include "FocusSniffers.h"
#include "Qt_mix_colors.h"
#include "LLM_client.hpp"
#include "LLM_settings_store.hpp"
#include "../common/settings_proc.h"


namespace radium
{
namespace llm
{

// Refreshes the settings dialog when it becomes active again, for example
// after the user has changed provider accounts in Preferences.
class LLM_refresh_on_activate : public QObject
{
public:
  std::function<void()> callback;

  LLM_refresh_on_activate(QObject *parent, std::function<void()> callback_)
    : QObject(parent)
    , callback(std::move(callback_))
  {
  }

  bool eventFilter(QObject *watched, QEvent *event) override
  {
    if (event->type() == QEvent::WindowActivate)
      callback();
    return QObject::eventFilter(watched, event);
  }
};

// Adds server-reported models to the model combo without changing the current
// selection. Ollama reports the default tag as "model:latest"; it accepts the
// short "model" name too, so show that and avoid duplicating the recent-model
// entry.
static inline void add_available_models_to_combo(QComboBox *combo,
                                                 const QStringList &models,
                                                 const QString &base_url)
{
	const QSignalBlocker blocker(combo);
	const QString current_text = combo->currentText();

	QSet<QString> existing;
	for (int i = 0; i < combo->count(); i++)
	  existing.insert(combo->itemText(i).trimmed().toLower());

	const bool is_ollama = base_url.contains(QStringLiteral(":11434"));
	for (QString model : models)
	{
		model = model.trimmed();
		if (is_ollama && model.endsWith(QStringLiteral(":latest")))
		  model.chop(QStringLiteral(":latest").size());
		if (model.isEmpty())
		  continue;
		if (existing.contains(model.toLower()))
		  continue;
		combo->addItem(model);
		existing.insert(model.toLower());
	}

	// Adding the first item to an empty combo selects it and would replace the
	// model the user had typed. Restore the previous text/selection.
	const int index = combo->findText(current_text);
	if (index >= 0)
	  combo->setCurrentIndex(index);
	else
	{
	  combo->setCurrentIndex(-1);
	  combo->setEditText(current_text);
	}
}

// The LLM settings dialog for one feature. Provider accounts are shared
// (managed in Preferences -> LLM), but each feature has its own model,
// thinking effort and reasoning cut-offs.
static inline void show_settings_dialog(QWidget *parent, LLMTask task)
{
    if (task == LLMTask::Default)
      task = LLMTask::FaustDev2;

    ensure_settings_migrated();

    // Give this feature its own settings from the start. A feature that has
    // never been configured before now copies the current effective values,
    // so opening the dialog does not change any behavior.
    {
      const LLMResolvedSettings current = read_resolved_settings(task);
      SETTINGS_write_bool(task_key(task, "inherit").toUtf8().constData(), false);
      SETTINGS_write_string(task_key(task, "mode"), current.mode);
      SETTINGS_write_string(task_key(task, "connection"), current.connection_id);
      SETTINGS_write_string(task_key(task, "model"), current.model);
      SETTINGS_write_string(task_key(task, "reasoning_effort"), current.reasoning_effort);
      SETTINGS_write_int(task_key(task, "reasoning_cutoff_high").toUtf8().constData(), current.reasoning_cutoff_high);
      SETTINGS_write_int(task_key(task, "reasoning_cutoff_low").toUtf8().constData(), current.reasoning_cutoff_low);
    }

    const bool is_faust = task == LLMTask::FaustDev2;

    const char *task_name =
      task == LLMTask::FaustDev2 ? "Faust Dev 2"
      : task == LLMTask::FxTune ? "Effect tuning"
      : "Main assistant";

    RememberGeometryQDialog *dialog = new RememberGeometryQDialog(parent, radium::NOT_MODAL);
    dialog->setAttribute(Qt::WA_DeleteOnClose);
    dialog->setWindowTitle(QString("LLM settings — ") + task_name);

    QVBoxLayout *layout = new QVBoxLayout(dialog);

    auto add_row = [](QVBoxLayout *row_layout, const char *label, QWidget *edit)
    {
      row_layout->addWidget(new QLabel(label));
      row_layout->addWidget(edit);
    };

    auto make_model_combo = []() -> FocusSnifferQComboBox *
    {
      FocusSnifferQComboBox *combo = new FocusSnifferQComboBox(NULL);
      combo->setEditable(true);
      combo->setInsertPolicy(QComboBox::NoInsert);
      combo->setLineEdit(new FocusSnifferQLineEdit);
      combo->setToolTip("The model id. The dropdown lists models recently used with the selected provider account and the models reported by the provider.");
      combo->lineEdit()->setToolTip(combo->toolTip());
      return combo;
    };

    auto state = std::make_shared<QVector<LLMConnection>>(read_connections());
    // Model lists fetched from the providers during this dialog's lifetime,
    // keyed by connection id/URL/key so editing an account forces a refetch.
    auto available_models = std::make_shared<QHash<QString, QStringList>>();
    auto fetching_models = std::make_shared<QSet<QString>>();
    auto models_cache_key = [](const LLMConnection *connection) -> QString
    {
      if (connection == NULL)
        return QString();
      return connection->id + QChar(0x1f) + connection->base_url + QChar(0x1f) + connection->api_key;
    };

    FocusSnifferQComboBox *provider_combo = new FocusSnifferQComboBox(NULL);
    provider_combo->setToolTip("The provider account used by this feature. Free uses Radium's hosted relay and needs no API key.");
    QPushButton *manage_button = new QPushButton("Manage providers...");
    manage_button->setToolTip("Add, edit, rename or delete provider accounts in Preferences.");

    QHBoxLayout *provider_row = new QHBoxLayout;
    provider_row->addWidget(provider_combo, 1);
    provider_row->addWidget(manage_button);
    layout->addWidget(new QLabel("Provider:"));
    layout->addLayout(provider_row);

    FocusSnifferQComboBox *model_combo = make_model_combo();
    add_row(layout, "Model:", model_combo);

    FocusSnifferQComboBox *effort_combo = new FocusSnifferQComboBox(NULL);
    effort_combo->addItem("Off (fastest)", QString("off"));
    effort_combo->addItem("Low", QString("low"));
    effort_combo->addItem("High (most careful)", QString("high"));
    effort_combo->setToolTip("How much the model 'thinks' before generating code. "
                             "Off is fastest. High is most careful (the reasoning is printed to stdout). "
                             "Applies to DeepSeek and to OpenAI reasoning models (gpt-5 / o-series); "
                             "other providers always respond directly and ignore this setting.");
    add_row(layout, "Thinking effort:", effort_combo);

    QGroupBox *advanced_group = new QGroupBox("Advanced");
    QVBoxLayout *advanced_layout = new QVBoxLayout(advanced_group);

    QGroupBox *cutoff_group = new QGroupBox("Reasoning cut-offs");
    QVBoxLayout *cutoff_layout = new QVBoxLayout(cutoff_group);

    QLabel *cutoff_high_label = new QLabel("Reasoning cut-off, high effort (chars):");
    cutoff_layout->addWidget(cutoff_high_label);
    FocusSnifferQSpinBox *cutoff_high = new FocusSnifferQSpinBox;
    cutoff_high->setRange(1000, 100000);
    cutoff_high->setToolTip("High thinking effort: a request that streams more reasoning characters than this without producing any code is aborted and retried at a lower thinking effort.");
    cutoff_layout->addWidget(cutoff_high);

    QLabel *cutoff_low_label = new QLabel("Reasoning cut-off, low effort (chars):");
    cutoff_layout->addWidget(cutoff_low_label);
    FocusSnifferQSpinBox *cutoff_low = new FocusSnifferQSpinBox;
    cutoff_low->setRange(1000, 100000);
    cutoff_low->setToolTip("Low thinking effort: a request that streams more reasoning characters than this without producing any code is aborted and retried with thinking off.");
    cutoff_layout->addWidget(cutoff_low);
    advanced_layout->addWidget(cutoff_group);

    QGroupBox *faust_group = new QGroupBox("Faust Dev 2 only");
    QVBoxLayout *faust_layout = new QVBoxLayout(faust_group);

    QLabel *max_fixes_label = new QLabel("Max compile fix attempts:");
    faust_layout->addWidget(max_fixes_label);
    FocusSnifferQSpinBox *max_fixes = new FocusSnifferQSpinBox;
    max_fixes->setRange(0, 10);
    max_fixes->setToolTip("How many times to ask the LLM to fix a compile error before giving up (0 = never).");
    faust_layout->addWidget(max_fixes);

    QLabel *library_context_label = new QLabel("Library context:");
    faust_layout->addWidget(library_context_label);
    FocusSnifferQComboBox *library_context = new FocusSnifferQComboBox(NULL);
    library_context->addItem("Off", QString("off"));
    library_context->addItem("Compact (recommended)", QString("compact"));
    library_context->addItem("Full", QString("full"));
    library_context->setToolTip("Include the Faust library symbol table in the prompt. "
                                "Compact lists only the commonly used modules (~half the size, faster/cheaper). "
                                "Full lists everything. Either way the exact definitions of the functions in your code are added.");
    faust_layout->addWidget(library_context);
    advanced_layout->addWidget(faust_group);
    faust_group->setVisible(is_faust);

    layout->addWidget(advanced_group);

    QPushButton *ok_button = new QPushButton("OK");
    layout->addWidget(ok_button);

    // In Free mode some widgets are locked. The app stylesheet clobbers the
    // palette's Disabled group, so give these widgets a visibly grayed-out
    // Disabled group from the current theme.
    {
      const QColor active_text = dialog->palette().color(QPalette::Active, QPalette::Text);
      const QColor active_base = dialog->palette().color(QPalette::Active, QPalette::Base);
      const QColor active_window = dialog->palette().color(QPalette::Active, QPalette::Window);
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

      set_disabled_look(model_combo);
      set_disabled_look(model_combo->lineEdit());
      set_disabled_look(effort_combo);

      set_disabled_look(cutoff_group);
      set_disabled_look(cutoff_high_label);
      set_disabled_look(cutoff_high);
      set_disabled_look(cutoff_low_label);
      set_disabled_look(cutoff_low);

      set_disabled_look(faust_group);
      set_disabled_look(max_fixes_label);
      set_disabled_look(max_fixes);
      set_disabled_look(library_context_label);
      set_disabled_look(library_context);
    }

    auto populate_model_combo = [](FocusSnifferQComboBox *combo, const LLMConnection *connection, const QString &model)
    {
      const QSignalBlocker blocker(combo);
      combo->clear();
      if (connection != NULL)
      {
        for (const QString &recent_model : connection->recent_models)
          combo->addItem(recent_model);
      }

      const int index = combo->findText(model);
      if (index >= 0)
        combo->setCurrentIndex(index);
      else
        combo->setEditText(model);
    };

    auto refresh_main = [state, task, is_faust, provider_combo, model_combo, effort_combo,
                         cutoff_group, cutoff_high, cutoff_low,
                         faust_group, max_fixes, library_context, populate_model_combo,
                         available_models, models_cache_key]()
    {
      *state = read_connections();

      const LLMResolvedSettings settings = read_resolved_settings(task);
      const LLMResolvedSettings faust_settings = read_resolved_settings(LLMTask::FaustDev2);
      const LLMConnection *connection = find_connection_by_id(*state, settings.connection_id);

      {
        const QSignalBlocker blocker(provider_combo);
        provider_combo->clear();
        provider_combo->addItem("Free (Radium relay)", QString(""));
        for (const LLMConnection &c : *state)
          provider_combo->addItem(c.name, c.id);

        int index = 0;
        if (settings.mode == "custom")
        {
          const int connection_index = index_of_connection(*state, settings.connection_id);
          if (connection_index >= 0)
            index = connection_index + 1;
        }
        provider_combo->setCurrentIndex(index);
      }

      const bool free_mode = settings.mode == "free";
      populate_model_combo(model_combo, connection, free_mode ? default_model() : settings.model);
      if (connection != NULL)
      {
        const QString cache_key = models_cache_key(connection);
        if (available_models->contains(cache_key))
          add_available_models_to_combo(model_combo, available_models->value(cache_key), connection->base_url);
      }

      {
        const QSignalBlocker blocker(effort_combo);
        const QString effort = free_mode ? QString("off") : settings.reasoning_effort;
        const int index = effort_combo->findData(effort);
        effort_combo->setCurrentIndex(index >= 0 ? index : 0);
      }

      {
        const QSignalBlocker high_blocker(cutoff_high);
        const QSignalBlocker low_blocker(cutoff_low);
        cutoff_high->setValue(settings.reasoning_cutoff_high);
        cutoff_low->setValue(settings.reasoning_cutoff_low);
      }

      {
        const QSignalBlocker fixes_blocker(max_fixes);
        max_fixes->setValue(faust_settings.max_fixes);
      }
      {
        const QSignalBlocker library_blocker(library_context);
        const int library_index = library_context->findData(faust_settings.library_context);
        library_context->setCurrentIndex(library_index >= 0 ? library_index : 1);
      }

      model_combo->setEnabled(!free_mode);
      effort_combo->setEnabled(!free_mode);

      const bool deepseek = free_mode
                            || connection == NULL
                            || connection->base_url.contains("deepseek", Qt::CaseInsensitive);
      cutoff_group->setEnabled(deepseek);
      faust_group->setEnabled(is_faust);
    };

    // Adds the selected provider's own model list to the dropdown. Runs once
    // per connection per dialog (and again if the account URL/key changes).
    auto refresh_models = [task, provider_combo, model_combo, available_models, fetching_models, models_cache_key]()
    {
      const LLMResolvedSettings settings = read_resolved_settings(task);
      if (settings.mode != "custom")
        return;

      const QVector<LLMConnection> connections = read_connections();
      const LLMConnection *connection = find_connection_by_id(connections, settings.connection_id);
      if (connection == NULL || connection->base_url.trimmed().isEmpty())
        return;

      const QString cache_key = models_cache_key(connection);
      if (available_models->contains(cache_key))
      {
        add_available_models_to_combo(model_combo, available_models->value(cache_key), connection->base_url);
        return;
      }
      if (fetching_models->contains(cache_key))
        return;
      fetching_models->insert(cache_key);

      QPointer<FocusSnifferQComboBox> provider_guard(provider_combo);
      QPointer<FocusSnifferQComboBox> model_guard(model_combo);
      const QString connection_id = connection->id;
      const QString base_url = connection->base_url;

      fetch_available_models(base_url, connection->api_key,
        [available_models, fetching_models, cache_key, connection_id, base_url, provider_guard, model_guard](QStringList models)
        {
          fetching_models->remove(cache_key);
          if (models.isEmpty())
            return;
          available_models->insert(cache_key, models);
          if (provider_guard.isNull() || model_guard.isNull())
            return;
          if (provider_guard->currentData().toString() != connection_id)
            return;
          add_available_models_to_combo(model_guard.data(), models, base_url);
        });
    };

    QObject::connect(provider_combo, static_cast<void (QComboBox::*)(int)>(&QComboBox::currentIndexChanged),
                     [state, task, provider_combo, model_combo, refresh_main, refresh_models](int index)
    {
      const LLMResolvedSettings previous = read_resolved_settings(task);
      if (previous.mode == "custom")
      {
        remember_connection_model(*state, previous.connection_id, model_combo->currentText());
        write_connections(*state);
      }

      if (index <= 0)
      {
        SETTINGS_write_string(task_key(task, "mode"), "free");
      }
      else
      {
        const QString connection_id = provider_combo->itemData(index).toString();
        SETTINGS_write_string(task_key(task, "mode"), "custom");
        SETTINGS_write_string(task_key(task, "connection"), connection_id);

        const LLMConnection *connection = find_connection_by_id(*state, connection_id);
        const QString model = (connection != NULL && !connection->recent_models.isEmpty())
                              ? connection->recent_models.first()
                              : SETTINGS_read_qstring(task_key(task, "model"), default_model());
        SETTINGS_write_string(task_key(task, "model"), model);
      }

      refresh_main();
      refresh_models();
    });

    QObject::connect(model_combo, &QComboBox::editTextChanged, [task](const QString &text)
    {
      SETTINGS_write_string(task_key(task, "model"), text.trimmed());
    });
    QObject::connect(model_combo->lineEdit(), &QLineEdit::editingFinished, [state, task, model_combo]()
    {
      const LLMResolvedSettings settings = read_resolved_settings(task);
      if (settings.mode != "custom")
        return;
      remember_connection_model(*state, settings.connection_id, model_combo->currentText());
      write_connections(*state);
    });

    QObject::connect(effort_combo, static_cast<void (QComboBox::*)(int)>(&QComboBox::currentIndexChanged),
                     [task, effort_combo](int index)
    {
      if (index >= 0)
        SETTINGS_write_string(task_key(task, "reasoning_effort"), effort_combo->itemData(index).toString());
    });

    QObject::connect(cutoff_high, &QSpinBox::valueChanged, [task](int value)
    {
      SETTINGS_write_int(task_key(task, "reasoning_cutoff_high").toUtf8().constData(), value);
    });
    QObject::connect(cutoff_low, &QSpinBox::valueChanged, [task](int value)
    {
      SETTINGS_write_int(task_key(task, "reasoning_cutoff_low").toUtf8().constData(), value);
    });

    QObject::connect(max_fixes, &QSpinBox::valueChanged, [](int value)
    {
      SETTINGS_write_int("llm_faust_max_fixes", value);
    });
    QObject::connect(library_context, static_cast<void (QComboBox::*)(int)>(&QComboBox::currentIndexChanged),
                     [library_context](int index)
    {
      if (index >= 0)
        SETTINGS_write_string("llm_faust_library_context", library_context->itemData(index).toString());
    });

    QObject::connect(manage_button, &QPushButton::released, [refresh_main, refresh_models]()
    {
      PREFERENCES_open_llm();
      refresh_main();
      refresh_models();
    });

    QObject::connect(ok_button, &QPushButton::released, [dialog]()
    {
      dialog->close();
    });

    refresh_main();
    refresh_models();

    LLM_refresh_on_activate *refresher = new LLM_refresh_on_activate(dialog, [refresh_main, refresh_models]()
    {
      refresh_main();
      refresh_models();
    });
    dialog->installEventFilter(refresher);

    dialog->show();
    dialog->raise();
    dialog->activateWindow();
}

} // namespace llm
} // namespace radium
