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

#include <QHash>
#include <QJsonArray>
#include <QJsonDocument>
#include <QJsonObject>
#include <QString>
#include <QStringList>
#include <QUuid>
#include <QVector>

#include <algorithm>
#include <cstdio>

#include "../common/settings_proc.h"

namespace radium
{
namespace llm
{

// Which LLM consumer a setting belongs to. Default is the shared parent that
// the two task scopes inherit from unless they opt out.
enum class LLMTask
{
	Default,
	FaustDev2,
	FxTune,
	Main
};

static constexpr int LLM_SETTINGS_VERSION = 2;

// Defaults for the reasoning-loop cutoffs (configurable in the LLM settings
// dialog). A request that streams more reasoning than this without producing
// any code is aborted and retried at the next lower thinking effort.
static constexpr int LLM_DEFAULT_REASONING_CUTOFF_HIGH = 20000;
static constexpr int LLM_DEFAULT_REASONING_CUTOFF_LOW  = 12000;
static constexpr int LLM_MIN_REASONING_CUTOFF = 1000;

static inline QString default_base_url(void)
{
	return "https://api.deepseek.com/chat/completions";
}

static inline QString default_model(void)
{
	return "deepseek-v4-flash";
}

// A saved provider account: where to connect and how to authenticate. Models
// are deliberately not part of a connection; they are selected per task (or
// inherited from Default). recent_models is the per-connection MRU list used
// by the model combos.
struct LLMConnection
{
	QString id;
	QString name;
	QString base_url;
	QString api_key;
	QStringList recent_models;
};

// A starting point for "New..." in the settings dialog. Only OpenAI-compatible
// endpoints are listed, since that is the protocol the LLM client speaks.
struct LLMProviderPreset
{
	QString label;
	QString base_url;
	QString model;
};

static inline QVector<LLMProviderPreset> provider_presets(void)
{
	QVector<LLMProviderPreset> presets;
	presets.push_back(LLMProviderPreset{QString("DeepSeek"), default_base_url(), default_model()});
	presets.push_back(LLMProviderPreset{QString("OpenAI"), QString("https://api.openai.com/v1/chat/completions"), QString("gpt-5")});
	presets.push_back(LLMProviderPreset{QString("OpenRouter"), QString("https://openrouter.ai/api/v1/chat/completions"), QString("openrouter/auto")});
	presets.push_back(LLMProviderPreset{QString("Groq"), QString("https://api.groq.com/openai/v1/chat/completions"), QString("llama-3.3-70b-versatile")});
	presets.push_back(LLMProviderPreset{QString("Ollama (local)"), QString("http://127.0.0.1:11434/v1/chat/completions"), QString("llama3.1")});
	presets.push_back(LLMProviderPreset{QString("LM Studio (local)"), QString("http://127.0.0.1:1234/v1/chat/completions"), QString("local-model")});
	return presets;
}

static inline QString default_connection_name(const QString &base_url)
{
	const QString url = base_url.toLower();
	if (url.contains("deepseek"))
		return "DeepSeek";
	if (url.contains("openai.com"))
		return "OpenAI";
	if (url.contains("openrouter"))
		return "OpenRouter";
	if (url.contains("groq"))
		return "Groq";
	if (url.contains("localhost") || url.contains("127.0.0.1"))
		return "Local";
	return "Custom";
}

static inline QString new_connection_id(void)
{
	return QUuid::createUuid().toString(QUuid::WithoutBraces);
}

static inline int index_of_connection(const QVector<LLMConnection> &connections, const QString &id)
{
	if (id.isEmpty())
		return -1;
	for (int i = 0; i < connections.size(); i++)
	{
		if (connections[i].id == id)
			return i;
	}
	return -1;
}

static inline const LLMConnection *find_connection_by_id(const QVector<LLMConnection> &connections, const QString &id)
{
	const int index = index_of_connection(connections, id);
	return index < 0 ? NULL : &connections[index];
}

static inline bool has_connection_named(const QVector<LLMConnection> &connections, const QString &name)
{
	for (const LLMConnection &connection : connections)
	{
		if (connection.name.compare(name, Qt::CaseInsensitive) == 0)
			return true;
	}
	return false;
}

static inline QString unique_connection_name(const QVector<LLMConnection> &connections, const QString &wanted)
{
	QString base = wanted.trimmed();
	if (base.isEmpty())
		base = "Custom";

	QString name = base;
	int number = 2;
	while (has_connection_named(connections, name))
		name = QString("%1 %2").arg(base).arg(number++);
	return name;
}

static inline void remember_connection_model(QVector<LLMConnection> &connections, const QString &connection_id, const QString &model)
{
	const QString trimmed = model.trimmed();
	if (trimmed.isEmpty())
		return;

	const int index = index_of_connection(connections, connection_id);
	if (index < 0)
		return;

	QStringList &models = connections[index].recent_models;
	models.removeAll(trimmed);
	models.prepend(trimmed);
	while (models.size() > 20)
		models.removeLast();
}

// The connections are stored as one compact base64-encoded JSON array. The
// config file is line based and strips everything after '#' from values, so
// base64 keeps arbitrary API keys, URLs and model names intact.
static inline QVector<LLMConnection> read_connections(void)
{
	QVector<LLMConnection> connections;

	const QString encoded = SETTINGS_read_qstring("llm_connections", "");
	if (encoded.isEmpty())
		return connections;

	const QJsonDocument document = QJsonDocument::fromJson(QByteArray::fromBase64(encoded.toLatin1()));
	if (!document.isArray())
	{
		printf("LLM: Warning: could not parse the saved provider connections.\n");
		return connections;
	}

	const QJsonArray array = document.array();
	for (int i = 0; i < array.size(); i++)
	{
		const QJsonObject object = array.at(i).toObject();

		LLMConnection connection;
		connection.id = object.value(QStringLiteral("id")).toString();
		connection.name = object.value(QStringLiteral("name")).toString();
		connection.base_url = object.value(QStringLiteral("base_url")).toString();
		connection.api_key = object.value(QStringLiteral("api_key")).toString();

		const QJsonArray models = object.value(QStringLiteral("recent_models")).toArray();
		for (int j = 0; j < models.size(); j++)
		{
			const QString model = models.at(j).toString();
			if (!model.isEmpty() && !connection.recent_models.contains(model))
				connection.recent_models.push_back(model);
		}

		if (connection.id.isEmpty())
			connection.id = new_connection_id();
		if (connection.name.isEmpty())
			connection.name = default_connection_name(connection.base_url);
		if (!connection.name.isEmpty())
			connections.push_back(connection);
	}

	return connections;
}

static inline void write_connections(const QVector<LLMConnection> &connections)
{
	QJsonArray array;
	for (const LLMConnection &connection : connections)
	{
		QJsonObject object;
		object.insert(QStringLiteral("id"), connection.id);
		object.insert(QStringLiteral("name"), connection.name);
		object.insert(QStringLiteral("base_url"), connection.base_url);
		object.insert(QStringLiteral("api_key"), connection.api_key);

		QJsonArray models;
		for (const QString &model : connection.recent_models)
			models.append(model);
		object.insert(QStringLiteral("recent_models"), models);

		array.append(object);
	}

	const QByteArray json = QJsonDocument(array).toJson(QJsonDocument::Compact);
	SETTINGS_write_string("llm_connections", QString::fromLatin1(json.toBase64()));
	// The blob contains the API keys, so keep the config file private.
	SETTINGS_make_config_file_private("llm_connections");
}

// The settings resolved for one task: the default values, or the task's own
// override for everything except the Faust-only extras (which always come
// from the Faust keys).
struct LLMResolvedSettings
{
	QString mode; // "free" or "custom"
	QString connection_id;
	QString model;
	QString reasoning_effort; // "off", "low", or "high"
	int reasoning_cutoff_high;
	int reasoning_cutoff_low;
	int max_fixes;
	QString library_context; // "off", "compact", or "full"
};

static inline const char *task_prefix(LLMTask task)
{
	switch (task)
	{
	case LLMTask::Default:
		return "llm_default_";
	case LLMTask::FaustDev2:
		return "llm_faust_";
	case LLMTask::FxTune:
		return "llm_fx_";
	case LLMTask::Main:
		return "llm_main_";
	}
	return "llm_default_";
}

static inline QString task_key(LLMTask task, const char *name)
{
	return QString(task_prefix(task)) + name;
}

static inline bool task_inherits_default(LLMTask task)
{
	if (task == LLMTask::Default)
		return false;
	return SETTINGS_read_bool(task_key(task, "inherit").toUtf8().constData(), true);
}

static inline QString validated_mode(const QString &mode, const QString &fallback)
{
	return (mode == "free" || mode == "custom") ? mode : fallback;
}

static inline QString validated_effort(const QString &effort, const QString &fallback)
{
	return (effort == "off" || effort == "low" || effort == "high") ? effort : fallback;
}

static inline int validated_cutoff(int64_t cutoff)
{
	return (int)std::max<int64_t>(LLM_MIN_REASONING_CUTOFF, cutoff);
}

// Pre-profile settings that are still the fallbacks for a missing migrated
// value (or a config from before this version).
static inline QString legacy_reasoning_effort(void)
{
	QString effort = SETTINGS_read_qstring("llm_reasoning_effort", "");
	if (effort.isEmpty())
	{
		// First run after the "llm_thinking" upgrade: keep the old behavior
		// when it was explicitly enabled, otherwise default to "low".
		effort = (SETTINGS_has_key("llm_thinking") && SETTINGS_read_bool("llm_thinking", true))
		         ? "high"
		         : "low";
	}
	return validated_effort(effort, "low");
}

static inline QString legacy_library_context(void)
{
	QString context = SETTINGS_read_qstring("llm_library_context", "");
	if (context != "off" && context != "compact" && context != "full")
	{
		// First run after the "llm_library_context" upgrade: honor the old
		// bool if it was set explicitly, otherwise default to "compact".
		context = SETTINGS_has_key("llm_library_context")
		          ? (SETTINGS_read_bool("llm_library_context", true) ? "full" : "off")
		          : "compact";
	}
	return context;
}

static inline int legacy_max_fixes(void)
{
	return (int)std::max<int64_t>(0, SETTINGS_read_int("llm_max_fixes", 5));
}

static inline int read_faust_max_fixes(void)
{
	if (SETTINGS_has_key("llm_faust_max_fixes"))
		return (int)std::max<int64_t>(0, SETTINGS_read_int("llm_faust_max_fixes", 5));
	return legacy_max_fixes();
}

static inline QString read_faust_library_context(void)
{
	const QString context = SETTINGS_read_qstring("llm_faust_library_context", "");
	if (context == "off" || context == "compact" || context == "full")
		return context;
	return legacy_library_context();
}

static inline LLMResolvedSettings read_default_settings(void)
{
	LLMResolvedSettings settings;
	settings.mode = validated_mode(SETTINGS_read_qstring("llm_default_mode", "free"), "free");
	settings.connection_id = SETTINGS_read_qstring("llm_default_connection", "");
	settings.model = SETTINGS_read_qstring("llm_default_model", default_model());
	if (settings.model.isEmpty())
		settings.model = default_model();
	settings.reasoning_effort = validated_effort(SETTINGS_read_qstring("llm_default_reasoning_effort", ""),
	                                             legacy_reasoning_effort());
	settings.reasoning_cutoff_high = validated_cutoff(
		SETTINGS_read_int("llm_default_reasoning_cutoff_high", LLM_DEFAULT_REASONING_CUTOFF_HIGH));
	settings.reasoning_cutoff_low = validated_cutoff(
		SETTINGS_read_int("llm_default_reasoning_cutoff_low", LLM_DEFAULT_REASONING_CUTOFF_LOW));
	settings.max_fixes = read_faust_max_fixes();
	settings.library_context = read_faust_library_context();
	return settings;
}

static inline LLMResolvedSettings read_resolved_settings(LLMTask task)
{
	LLMResolvedSettings defaults = read_default_settings();
	if (task == LLMTask::Default)
		return defaults;

	const bool inherit = task_inherits_default(task);
	if (inherit)
	{
		if (task == LLMTask::FxTune || task == LLMTask::Main)
		{
			// These prompts supply their own system prompt, and never use
			// the Faust compile-fix budget or library table.
			defaults.max_fixes = 0;
			defaults.library_context = "off";
		}
		return defaults;
	}

	LLMResolvedSettings settings = defaults;

	const QString override_mode = SETTINGS_read_qstring(task_key(task, "mode").toUtf8().constData(), "");
	if (!override_mode.isEmpty())
		settings.mode = validated_mode(override_mode, defaults.mode);

	const QString override_connection = SETTINGS_read_qstring(task_key(task, "connection").toUtf8().constData(), "");
	if (!override_connection.isEmpty())
		settings.connection_id = override_connection;

	const QString override_model = SETTINGS_read_qstring(task_key(task, "model").toUtf8().constData(), "");
	if (!override_model.isEmpty())
		settings.model = override_model;

	const QString override_effort = SETTINGS_read_qstring(task_key(task, "reasoning_effort").toUtf8().constData(), "");
	if (!override_effort.isEmpty())
		settings.reasoning_effort = validated_effort(override_effort, defaults.reasoning_effort);

	const QString high_key = task_key(task, "reasoning_cutoff_high");
	const QString low_key = task_key(task, "reasoning_cutoff_low");
	if (SETTINGS_has_key(high_key.toUtf8().constData()))
		settings.reasoning_cutoff_high = validated_cutoff(SETTINGS_read_int(high_key.toUtf8().constData(), defaults.reasoning_cutoff_high));
	if (SETTINGS_has_key(low_key.toUtf8().constData()))
		settings.reasoning_cutoff_low = validated_cutoff(SETTINGS_read_int(low_key.toUtf8().constData(), defaults.reasoning_cutoff_low));

	if (task == LLMTask::FxTune || task == LLMTask::Main)
	{
		settings.max_fixes = 0;
		settings.library_context = "off";
	}

	return settings;
}

struct LegacyLLMProfile
{
	QString name;
	QString base_url;
	QString model;
	QString api_key;
};

static inline void set_task_inherits_default(LLMTask task, bool inherit)
{
	if (task == LLMTask::Default)
		return;
	SETTINGS_write_bool(task_key(task, "inherit").toUtf8().constData(), inherit);
}

// Starts a task override from exactly what it currently inherits, so turning
// "Use default settings" off does not change any effective value.
static inline void copy_default_settings_to_task(LLMTask task)
{
	if (task == LLMTask::Default)
		return;

	const LLMResolvedSettings defaults = read_default_settings();
	SETTINGS_write_string(task_key(task, "mode"), defaults.mode);
	SETTINGS_write_string(task_key(task, "connection"), defaults.connection_id);
	SETTINGS_write_string(task_key(task, "model"), defaults.model);
	SETTINGS_write_string(task_key(task, "reasoning_effort"), defaults.reasoning_effort);
	SETTINGS_write_int(task_key(task, "reasoning_cutoff_high").toUtf8().constData(), defaults.reasoning_cutoff_high);
	SETTINGS_write_int(task_key(task, "reasoning_cutoff_low").toUtf8().constData(), defaults.reasoning_cutoff_low);
}

// Reads the pre-connections profile format (one base64 JSON array with
// name/base_url/model/api_key entries).
static inline QVector<LegacyLLMProfile> read_legacy_profiles(void)
{
	QVector<LegacyLLMProfile> profiles;

	const QString encoded = SETTINGS_read_qstring("llm_profiles", "");
	if (encoded.isEmpty())
		return profiles;

	const QJsonDocument document = QJsonDocument::fromJson(QByteArray::fromBase64(encoded.toLatin1()));
	if (!document.isArray())
	{
		printf("LLM: Warning: could not parse the old provider profiles during migration.\n");
		return profiles;
	}

	const QJsonArray array = document.array();
	for (int i = 0; i < array.size(); i++)
	{
		const QJsonObject object = array.at(i).toObject();
		LegacyLLMProfile profile;
		profile.name = object.value(QStringLiteral("name")).toString();
		profile.base_url = object.value(QStringLiteral("base_url")).toString();
		profile.model = object.value(QStringLiteral("model")).toString();
		profile.api_key = object.value(QStringLiteral("api_key")).toString();
		if (!profile.name.isEmpty())
			profiles.push_back(profile);
	}

	return profiles;
}

struct LegacyMigrationResult
{
	QVector<LLMConnection> connections;
	QString active_connection_id;
	QString model;
};

static inline LegacyMigrationResult migrate_legacy_profiles(void)
{
	LegacyMigrationResult result;

	const bool has_profiles_key = SETTINGS_has_key("llm_profiles");
	QVector<LegacyLLMProfile> profiles = has_profiles_key ? read_legacy_profiles() : QVector<LegacyLLMProfile>();
	const QString legacy_mode = SETTINGS_read_qstring("llm_mode", "free");
	const QString active_name = SETTINGS_read_qstring("llm_current_profile", "");

	result.model = SETTINGS_read_qstring("llm_model", default_model());
	if (result.model.isEmpty())
		result.model = default_model();

	// A pre-profile config, or custom mode with no surviving profiles, gets
	// one connection built from the old single-provider keys.
	if (profiles.isEmpty() && (!has_profiles_key || legacy_mode == "custom"))
	{
		LegacyLLMProfile profile;
		profile.base_url = SETTINGS_read_qstring("llm_base_url", default_base_url());
		profile.model = result.model;
		profile.api_key = SETTINGS_read_qstring("llm_api_key", "");
		profile.name = default_connection_name(profile.base_url);
		profiles.push_back(profile);
	}

	QHash<QString, int> groups;
	for (const LegacyLLMProfile &profile : profiles)
	{
		const QString group_key = profile.base_url + QChar(0x1f) + profile.api_key;
		int index = groups.value(group_key, -1);
		if (index < 0)
		{
			LLMConnection connection;
			connection.id = new_connection_id();
			connection.name = unique_connection_name(result.connections, profile.name);
			connection.base_url = profile.base_url;
			connection.api_key = profile.api_key;
			result.connections.push_back(connection);
			index = result.connections.size() - 1;
			groups.insert(group_key, index);
		}

		if (!profile.model.isEmpty() && !result.connections[index].recent_models.contains(profile.model))
			result.connections[index].recent_models.push_back(profile.model);

		if (profile.name == active_name)
			result.active_connection_id = result.connections[index].id;
	}

	if (result.active_connection_id.isEmpty() && !result.connections.isEmpty())
		result.active_connection_id = result.connections[0].id;

	// The old global provider keys belong to the active profile. Use them as
	// fallbacks when the profile itself has an empty field (an older config
	// could have the key only in llm_api_key).
	const int active_index = index_of_connection(result.connections, result.active_connection_id);
	if (active_index >= 0)
	{
		LLMConnection &active = result.connections[active_index];
		if (active.api_key.isEmpty())
			active.api_key = SETTINGS_read_qstring("llm_api_key", "");
		if (active.base_url.isEmpty())
			active.base_url = SETTINGS_read_qstring("llm_base_url", default_base_url());
	}

	// The model that was actually in use should be first in the MRU list.
	if (!result.active_connection_id.isEmpty())
		remember_connection_model(result.connections, result.active_connection_id, result.model);

	return result;
}

// Splits the old global configuration into the shared connection list,
// Default, and the task-specific keys. Called from the getters so it runs
// once, before anything reads a task config. The old keys are left alone.
static inline void ensure_settings_migrated(void)
{
	if ((int)SETTINGS_read_int("llm_settings_version", 0) >= LLM_SETTINGS_VERSION)
		return;

	LegacyMigrationResult migrated;
	if (SETTINGS_has_key("llm_connections"))
		migrated.connections = read_connections();
	else
	{
		migrated = migrate_legacy_profiles();
		write_connections(migrated.connections);
	}

	// Only fill in missing values, so an interrupted migration (or one where
	// an early value was already written) does not overwrite newer settings.
	if (migrated.model.isEmpty())
		migrated.model = SETTINGS_read_qstring("llm_default_model", default_model());

	QString connection_id = migrated.active_connection_id;
	if (connection_id.isEmpty())
		connection_id = SETTINGS_read_qstring("llm_default_connection", "");
	if (connection_id.isEmpty() && !migrated.connections.isEmpty())
		connection_id = migrated.connections[0].id;

	QString mode = SETTINGS_read_qstring("llm_mode", "free");
	mode = validated_mode(mode, "free");
	if (mode == "custom" && migrated.connections.isEmpty())
		mode = "free";

	if (!SETTINGS_has_key("llm_default_mode"))
		SETTINGS_write_string("llm_default_mode", mode);
	if (!SETTINGS_has_key("llm_default_connection"))
		SETTINGS_write_string("llm_default_connection", connection_id);
	if (!SETTINGS_has_key("llm_default_model"))
		SETTINGS_write_string("llm_default_model", migrated.model);
	if (!SETTINGS_has_key("llm_default_reasoning_effort"))
		SETTINGS_write_string("llm_default_reasoning_effort", legacy_reasoning_effort());
	if (!SETTINGS_has_key("llm_default_reasoning_cutoff_high"))
		SETTINGS_write_int("llm_default_reasoning_cutoff_high",
		                   std::max<int64_t>(LLM_MIN_REASONING_CUTOFF,
		                                     SETTINGS_read_int("llm_reasoning_cutoff_high", LLM_DEFAULT_REASONING_CUTOFF_HIGH)));
	if (!SETTINGS_has_key("llm_default_reasoning_cutoff_low"))
		SETTINGS_write_int("llm_default_reasoning_cutoff_low",
		                   std::max<int64_t>(LLM_MIN_REASONING_CUTOFF,
		                                     SETTINGS_read_int("llm_reasoning_cutoff_low", LLM_DEFAULT_REASONING_CUTOFF_LOW)));

	if (!SETTINGS_has_key("llm_faust_inherit"))
		SETTINGS_write_bool("llm_faust_inherit", true);
	if (!SETTINGS_has_key("llm_fx_inherit"))
		SETTINGS_write_bool("llm_fx_inherit", true);
	if (!SETTINGS_has_key("llm_main_inherit"))
		SETTINGS_write_bool("llm_main_inherit", true);
	if (!SETTINGS_has_key("llm_faust_max_fixes"))
		SETTINGS_write_int("llm_faust_max_fixes", legacy_max_fixes());
	if (!SETTINGS_has_key("llm_faust_library_context"))
		SETTINGS_write_string("llm_faust_library_context", legacy_library_context());

	SETTINGS_write_int("llm_settings_version", LLM_SETTINGS_VERSION);
}

// The settings dialog does not delete a connection while it is referenced.
// This clears the references so a deletion can never leave a task pointing at
// a connection that no longer exists. Referencing task overrides fall back to
// inheriting Default; Default falls back to Free.
static inline void clear_connection_references(const QString &connection_id)
{
	if (connection_id.isEmpty())
		return;

	if (SETTINGS_read_qstring("llm_default_connection", "") == connection_id)
	{
		SETTINGS_write_string("llm_default_connection", "");
		if (SETTINGS_read_qstring("llm_default_mode", "free") == "custom")
			SETTINGS_write_string("llm_default_mode", "free");
	}

	const LLMTask tasks[] = {LLMTask::FaustDev2, LLMTask::FxTune, LLMTask::Main};
	for (LLMTask task : tasks)
	{
		const QString inherit_key = task_key(task, "inherit");
		if (SETTINGS_read_bool(inherit_key.toUtf8().constData(), true))
			continue;

		const QString connection_key = task_key(task, "connection");
		if (SETTINGS_read_qstring(connection_key.toUtf8().constData(), "") == connection_id)
			SETTINGS_write_bool(inherit_key.toUtf8().constData(), true);
	}
}

} // namespace llm
} // namespace radium
