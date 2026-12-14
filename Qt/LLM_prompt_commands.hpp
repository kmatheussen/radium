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

#include <QString>
#include <QVector>


namespace radium
{
namespace llm
{

struct LLMPromptCommand
{
	QString name;
	QString usage;
	QString description;
};

static inline const QVector<LLMPromptCommand> &llm_prompt_commands(void)
{
	static const QVector<LLMPromptCommand> commands{
		{
			QStringLiteral("/new"),
			QStringLiteral("/new"),
			QStringLiteral("Start a new session"),
		},
		{
			QStringLiteral("/providers"),
			QStringLiteral("/providers"),
			QStringLiteral("Choose the LLM provider"),
		},
		{
			QStringLiteral("/models"),
			QStringLiteral("/models"),
			QStringLiteral("Choose the LLM model"),
		},
		{
			QStringLiteral("/thinking"),
			QStringLiteral("/thinking"),
			QStringLiteral("Choose thinking effort"),
		},
		{
			QStringLiteral("/variants"),
			QStringLiteral("/variants"),
			QStringLiteral("Choose thinking effort (alias for /thinking)"),
		},
	};
	return commands;
}

static inline QString llm_prompt_commands_help_text(void)
{
	const QVector<LLMPromptCommand> &commands = llm_prompt_commands();

	int usage_width = 0;
	for (const LLMPromptCommand &command : commands)
	{
		if (command.usage.size() > usage_width)
			usage_width = command.usage.size();
	}

	QString text = QStringLiteral("Commands:");
	for (const LLMPromptCommand &command : commands)
		text += QStringLiteral("\n  %1  %2").arg(command.usage.leftJustified(usage_width), command.description);

	return text;
}

struct LLMPromptCommandParseResult
{
	enum Kind
	{
		NORMAL_PROMPT,
		EXECUTE_COMMAND,
		SHOW_HELP,
	};

	Kind kind = NORMAL_PROMPT;
	QString command;
	QString help_text;
};

static inline LLMPromptCommandParseResult parse_llm_prompt_command(const QString &raw_prompt)
{
	LLMPromptCommandParseResult result;
	const QString prompt = raw_prompt.trimmed();

	if (!prompt.startsWith('/'))
		return result;

	// The command is the first whitespace-delimited token. Any trailing text
	// makes it an invalid invocation (currently no command takes arguments).
	QString command_name = prompt;
	for (int i = 0; i < prompt.size(); i++)
	{
		if (prompt.at(i).isSpace())
		{
			command_name = prompt.left(i);
			break;
		}
	}

	const QVector<LLMPromptCommand> &commands = llm_prompt_commands();

	if (prompt == command_name)
	{
		for (const LLMPromptCommand &command : commands)
		{
			if (command.name == command_name)
			{
				result.kind = LLMPromptCommandParseResult::EXECUTE_COMMAND;
				result.command = command_name;
				return result;
			}
		}
	}

	result.kind = LLMPromptCommandParseResult::SHOW_HELP;
	for (const LLMPromptCommand &command : commands)
	{
		if (command.name == command_name)
		{
			result.help_text = QStringLiteral("%1 takes no arguments.\n%2").arg(command_name, llm_prompt_commands_help_text());
			return result;
		}
	}

	result.help_text = QStringLiteral("Unknown command: %1\n%2").arg(command_name, llm_prompt_commands_help_text());
	return result;
}

} // namespace llm
} // namespace radium
