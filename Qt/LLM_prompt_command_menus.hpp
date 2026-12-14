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

#include <QByteArray>
#include <QPoint>
#include <QPointer>
#include <QSet>
#include <QString>
#include <QStringList>
#include <QUrl>
#include <QVector>
#include <QWidget>

#include <functional>
#include <utility>

#include "../common/OS_visual_input.h"
#include "../common/vector_proc.h"
#include "Qt_PopupMenu_proc.h"
#include "LLM_client.hpp"
#include "LLM_prompt_commands.hpp"
#include "LLM_settings_store.hpp"


namespace radium
{
namespace llm
{

static inline QString llm_thinking_effort_label(const QString &effort)
{
	if (effort == QStringLiteral("off"))
		return QStringLiteral("Off (fastest)");
	if (effort == QStringLiteral("low"))
		return QStringLiteral("Low");
	if (effort == QStringLiteral("high"))
		return QStringLiteral("High (most careful)");
	return effort;
}

static inline bool llm_is_ollama_base_url(const QString &base_url)
{
	const QUrl url(base_url);
	return url.port() == 11434 || url.host().contains(QStringLiteral("ollama"), Qt::CaseInsensitive);
}

static inline void llm_add_prompt_model_candidate(QStringList &models,
                                                  QSet<QString> &seen,
                                                  QString model,
                                                  const QString &base_url)
{
	model = model.trimmed();
	if (model.isEmpty())
		return;

	if (llm_is_ollama_base_url(base_url) && model.endsWith(QStringLiteral(":latest")))
		model.chop(QStringLiteral(":latest").size());
	if (model.isEmpty())
		return;

	const QString key = model.toLower();
	if (seen.contains(key))
		return;

	seen.insert(key);
	models.append(model);
}

struct LLMPromptMenuItem
{
	QString text;  // May start with Radium menu prefixes like [check on] or [check off].
	QString value;
};

// Shows one of Radium's own popup menus (Qt/Qt_PopupMenu.cpp), positioned
// just below the prompt entry.
static inline void llm_show_radium_popup_menu(QWidget *anchor,
                                              const QVector<LLMPromptMenuItem> &items,
                                              std::function<void(const QString &value)> on_selected)
{
	if (items.isEmpty())
		return;

	QStringList values;
	values.reserve(items.size());

	QVector<QByteArray> utf8;
	utf8.reserve(items.size());
	for (const LLMPromptMenuItem &item : items)
	{
		utf8.append(item.text.toUtf8());
		values.append(item.value);
	}

	vector_t entries = VECTOR_create(utf8.size());
	for (int i = 0; i < utf8.size(); i++)
		entries.elements[i] = (void*)utf8.at(i).constData();

	if (anchor != NULL && anchor->isVisible())
	{
		const QPoint position = anchor->mapToGlobal(QPoint(0, anchor->height()));
		GFX_set_pending_popup_position(position.x(), position.y(), false);
	}

	QPointer<QWidget> guard(anchor);
	GFX_Menu3(entries, [guard, values, on_selected](int index, bool onoff)
	{
		if (guard.isNull())
			return;
		if (index < 0 || index >= values.size())
			return;

		const QString value = values.at(index);
		if (value.isEmpty())
			return;

		guard->setFocus(Qt::OtherFocusReason);
		if (on_selected)
			on_selected(value);
	});
}

static inline void llm_apply_task_model(LLMTask task, const QString &model)
{
	if (model.trimmed().isEmpty())
		return;

	if (task != LLMTask::Default)
		set_task_inherits_default(task, false);
	SETTINGS_write_string(task_key(task, "model"), model.trimmed());
}

static inline void llm_apply_task_thinking_effort(LLMTask task, const QString &effort)
{
	const QString validated = validated_effort(effort, read_resolved_settings(task).reasoning_effort);

	if (task != LLMTask::Default)
		set_task_inherits_default(task, false);
	SETTINGS_write_string(task_key(task, "reasoning_effort"), validated);
}

// Applies a provider selection to 'task'. An empty connection_id selects Free
// mode. Switching to a custom provider uses its most recent model when it has
// one, matching the settings dialog.
static inline bool llm_apply_task_provider(LLMTask task, const QString &connection_id)
{
	const LLMResolvedSettings current = read_resolved_settings(task);

	if (task != LLMTask::Default)
		set_task_inherits_default(task, false);

	if (connection_id.isEmpty())
	{
		SETTINGS_write_string(task_key(task, "mode"), "free");
		return true;
	}

	const QVector<LLMConnection> connections = read_connections();
	const LLMConnection *connection = find_connection_by_id(connections, connection_id);
	if (connection == NULL)
		return false;

	SETTINGS_write_string(task_key(task, "mode"), "custom");
	SETTINGS_write_string(task_key(task, "connection"), connection_id);

	QString model = connection->recent_models.isEmpty() ? current.model : connection->recent_models.first();
	if (model.trimmed().isEmpty())
		model = default_model();
	SETTINGS_write_string(task_key(task, "model"), model.trimmed());

	return true;
}

// Shows a popup menu with the models available to 'task'. The current model,
// the connection's recently used models, and (for custom providers) the
// provider's fetched model list are offered. Free mode has a fixed relay model.
static inline void llm_show_models_menu(QWidget *anchor,
                                        LLMTask task,
                                        std::function<void(const QString &text)> show_status,
                                        std::function<void(const QString &selected_model)> on_selected)
{
	QPointer<QWidget> guard(anchor);
	if (guard.isNull())
		return;

	ensure_settings_migrated();

	const LLMConfig config = get_config(task);
	const LLMResolvedSettings settings = read_resolved_settings(task);
	const QVector<LLMConnection> connections = read_connections();
	const LLMConnection *connection = find_connection_by_id(connections, settings.connection_id);

	const bool free_mode = config.mode == "free" || connection == NULL;
	const QString connection_id = connection != NULL ? connection->id : QString();
	const QString base_url = connection != NULL ? connection->base_url : QString();
	const QString api_key = connection != NULL ? connection->api_key : QString();
	const QStringList recent_models = connection != NULL ? connection->recent_models : QStringList();

	auto show_menu = [guard, task, config, free_mode, connection_id, base_url, recent_models, on_selected](QStringList fetched_models)
	{
		if (guard.isNull() || !guard->isVisible())
			return;

		QVector<LLMPromptMenuItem> items;

		if (free_mode)
		{
			items.append(LLMPromptMenuItem{
				QStringLiteral("[check on]Free (Radium relay): ") + config.model,
				config.model,
			});
			llm_show_radium_popup_menu(guard.data(), items, [config, on_selected](const QString &model)
			{
				if (on_selected)
					on_selected(config.model);
			});
			return;
		}

		QStringList models;
		QSet<QString> seen;
		llm_add_prompt_model_candidate(models, seen, config.model, base_url);
		for (const QString &recent_model : recent_models)
			llm_add_prompt_model_candidate(models, seen, recent_model, base_url);
		for (const QString &fetched_model : fetched_models)
			llm_add_prompt_model_candidate(models, seen, fetched_model, base_url);

		for (const QString &model : models)
		{
			const bool is_current = model == config.model;
			items.append(LLMPromptMenuItem{
				QString(is_current ? QStringLiteral("[check on]") : QStringLiteral("[check off]")) + model,
				model,
			});
		}

		llm_show_radium_popup_menu(guard.data(), items, [task, connection_id, on_selected](const QString &selected)
		{
			if (selected.isEmpty())
				return;

			llm_apply_task_model(task, selected);
			if (!connection_id.isEmpty())
			{
				QVector<LLMConnection> latest_connections = read_connections();
				remember_connection_model(latest_connections, connection_id, selected);
				write_connections(latest_connections);
			}

			if (on_selected)
				on_selected(selected);
		});
	};

	if (!free_mode && !base_url.trimmed().isEmpty())
	{
		if (show_status)
			show_status(QStringLiteral("Fetching models..."));
		fetch_available_models(base_url, api_key, [guard, show_menu, show_status](QStringList models) mutable
		{
			if (guard.isNull())
				return;
			if (show_status)
				show_status(QStringLiteral("Choose a model."));
			show_menu(std::move(models));
		});
	}
	else
	{
		show_menu(QStringList());
	}
}

// Shows a popup menu for the provider account. Selecting a provider changes
// the provider (and, for a custom provider, its most recent model) for 'task'.
static inline void llm_show_providers_menu(QWidget *anchor,
                                           LLMTask task,
                                           std::function<void(const QString &selected_provider)> on_selected)
{
	QPointer<QWidget> guard(anchor);
	if (guard.isNull())
		return;

	ensure_settings_migrated();

	const LLMConfig config = get_config(task);
	const LLMResolvedSettings settings = read_resolved_settings(task);
	const QVector<LLMConnection> connections = read_connections();
	const bool free_mode = config.mode == "free";

	QVector<LLMPromptMenuItem> items;
	items.append(LLMPromptMenuItem{
		QString(free_mode ? QStringLiteral("[check on]") : QStringLiteral("[check off]")) + QStringLiteral("Free (Radium relay)"),
		QStringLiteral("free"),
	});

	for (const LLMConnection &connection : connections)
	{
		const bool is_current = !free_mode && connection.id == settings.connection_id;
		items.append(LLMPromptMenuItem{
			QString(is_current ? QStringLiteral("[check on]") : QStringLiteral("[check off]")) + connection.name,
			QStringLiteral("connection:") + connection.id,
		});
	}

	llm_show_radium_popup_menu(guard.data(), items, [task, on_selected](const QString &selected)
	{
		QString display_name;
		bool applied = false;

		if (selected == QStringLiteral("free"))
		{
			applied = llm_apply_task_provider(task, QString());
			display_name = QStringLiteral("Free (Radium relay)");
		}
		else if (selected.startsWith(QStringLiteral("connection:")))
		{
			const QString connection_id = selected.mid(QStringLiteral("connection:").size());
			const QVector<LLMConnection> latest_connections = read_connections();
			const LLMConnection *connection = find_connection_by_id(latest_connections, connection_id);
			display_name = connection != NULL ? connection->name : connection_id;
			applied = llm_apply_task_provider(task, connection_id);
		}

		if (applied && on_selected)
			on_selected(display_name);
	});
}

// Shows a popup menu for the thinking effort. "/variants" and "/thinking" are
// aliases. Free mode has a fixed Off effort, matching the settings dialog.
static inline void llm_show_thinking_menu(QWidget *anchor,
                                          LLMTask task,
                                          std::function<void(const QString &selected_effort)> on_selected)
{
	QPointer<QWidget> guard(anchor);
	if (guard.isNull())
		return;

	ensure_settings_migrated();

	const LLMConfig config = get_config(task);
	const LLMResolvedSettings settings = read_resolved_settings(task);
	const bool free_mode = config.mode == "free";
	const QString current_effort = free_mode ? QStringLiteral("off") : settings.reasoning_effort;

	QVector<LLMPromptMenuItem> items;

	if (free_mode)
	{
		items.append(LLMPromptMenuItem{
			QStringLiteral("[check on]Off (fastest) - fixed in Free mode"),
			QStringLiteral("off"),
		});
	}
	else
	{
		const QStringList efforts = {QStringLiteral("off"), QStringLiteral("low"), QStringLiteral("high")};
		for (const QString &effort : efforts)
		{
			const bool is_current = effort == current_effort;
			items.append(LLMPromptMenuItem{
				QString(is_current ? QStringLiteral("[check on]") : QStringLiteral("[check off]")) + llm_thinking_effort_label(effort),
				effort,
			});
		}
	}

	llm_show_radium_popup_menu(guard.data(), items, [task, free_mode, current_effort, on_selected](const QString &selected)
	{
		if (selected.isEmpty())
			return;

		if (!free_mode && selected != current_effort)
			llm_apply_task_thinking_effort(task, selected);

		if (on_selected)
			on_selected(selected);
	});
}

} // namespace llm
} // namespace radium
