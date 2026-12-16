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

#include <QJsonArray>
#include <QJsonDocument>
#include <QJsonObject>
#include <QString>
#include <QStringList>

#include <atomic>
#include <cstdlib>
#include <functional>
#include <memory>
#include <utility>

#include "../embedded_scheme/scheme_proc.h"

#include "LLM_client.hpp"
#include "LLM_settings_store.hpp"


namespace radium
{
namespace llm
{

// How many LLM turns one user request may use when it runs Scheme code and
// feeds the result back. The initial request counts as the first turn.
static constexpr int MAIN_LLM_MAX_ROUNDS = 6;

// Scheme results can be large (for example a list of all notes). Keep the
// conversation history and the prompt bounded.
static constexpr int MAIN_LLM_RESULT_MAX_CHARS = 12000;

struct MainLLMSessionHost
{
	std::function<void(const QString &)> status;
	std::function<void(const QString &)> error;
	std::function<void(const QString &)> code;
	std::function<void(const QString &)> result;
	std::function<void(bool)> set_busy;
	std::function<bool(const QString &question, std::function<void(bool)> callback)> ask_confirmation;
};

struct MainLLMParseResult
{
	bool ok = false;
	QString error;
	QString answer;
	QString scheme;
	QString ask;
	QString explanation;
};

// Quotes text as a Scheme string literal. The API-help query contains user
// text, so quotes and backslashes must be escaped before it is embedded in
// the expression that calls the Scheme-side search helper.
static inline QString main_quote_scheme_string(const QString &text)
{
	QString ret = QStringLiteral("\"");
	for (QChar c : text)
	{
		if (c == QChar('\\') || c == QChar('"'))
			ret += QChar('\\');
		ret += c;
	}
	ret += QChar('"');
	return ret;
}

// Calls the Scheme-side evaluator and returns its formatted result. The
// returned string is always human readable; Scheme errors are captured by the
// helper instead of escaping as a C++ exception.
static inline QString main_eval_scheme(const QString &code, bool use_undo)
{
	const char *ret = SCHEME_eval_for_llm(code.toUtf8().constData(), use_undo);
	QString result = ret == NULL ? QString() : QString::fromUtf8(ret);
	if (ret != NULL)
		free((void*)ret);

	// The evaluator prefixes a successfully returned value with "=> ". Strip
	// it for context/API-help calls, where the whole result is the text.
	result = result.trimmed();
	if (result.startsWith(QStringLiteral("=> ")))
		result.remove(0, 3);

	// A code block ending in c-display returns an unspecified value. The
	// Scheme helper still prints an empty "=>" line in that case.
	while (result.endsWith(QStringLiteral("\n=>")))
	{
		result.chop(3);
		result = result.trimmed();
	}

	return result.trimmed();
}

static inline QString main_read_context(void)
{
	return main_eval_scheme(QStringLiteral("(FROM-C-get-main-llm-context)"), false);
}

static inline QString main_read_api_help(const QString &request)
{
	const QString query = request.simplified();
	const QString expression = QStringLiteral("(FROM-C-get-scheme-api-help %1)")
	                           .arg(main_quote_scheme_string(query));
	return main_eval_scheme(expression, false);
}

static inline QString main_read_api_reference(void)
{
	return main_eval_scheme(QStringLiteral("(FROM-C-get-main-llm-api-reference)"), false);
}

static inline QString build_main_system_prompt(const QString &api_reference)
{
	QString ret = QString::fromUtf8(R"PROMPT(You are the main assistant inside Radium, a music tracker/DAW. The user talks to you through a prompt panel in the main window.

Radium's scripting language is Scheme (s7). You can inspect and control Radium by emitting Scheme code. The code runs inside Radium with the same API as the Scheme listener. It runs only after the user confirms it. After it runs, you receive its captured output and final value, and may then run more code or give a final answer.

Respond with exactly ONE JSON object and nothing else - no markdown, no code fences, no text around it.
Schema:
{"answer":"<short text shown to the user, or empty>","scheme":"<Scheme code to run, or empty>","ask":"<one short clarifying question, or empty>","explanation":"<optional short explanation, or empty>"}

Rules:
1) Use Scheme for actions and for reading current Radium state. Do not invent parameter changes in prose and pretend they happened.
2) Use only functions from the complete Scheme API reference below. Copy names, argument names and argument order exactly. Default arguments may be omitted. Do not invent functions.
3) "scheme" may contain several Scheme forms. It is evaluated as one undo group. If you want a value reported back, print it with (c-display ...) or return it as the last expression.
4) Prefer a few small, focused queries over one huge program. Never write endless loops or sleep.
5) Do not use file, network, shell, process, load, eval or similar functions unless the user explicitly asks for that exact operation. Do not delete songs, instruments, tracks, blocks or files unless the user explicitly asks for deletion.
6) If the request is ambiguous, ask one short question with "ask" and leave "scheme" empty.
7) If no action is needed, answer directly and leave "scheme" empty.
8) Do not repeat the same Scheme code in consecutive turns. If the user asks "what happened", inspect state with a new query or explain the previous result.
9) The user sees the Scheme code before it runs, so keep it readable and do not hide the important operation in generated strings.
10) Never write text outside the JSON object.

Built-in/native instruments (create these directly; they are NOT listed by ra:get-sound-plugin-registry):
- Drums / GM drum kit: (ra:create-audio-instrument "FluidSynth" "FluidSynth")
- Faust Dev 2 (arbitrary custom instrument): (ra:create-audio-instrument "Faust Dev 2" "Faust Dev 2")
- Sample Player: (ra:create-audio-instrument "Sample Player" "Sample Player")
- Pd2 simple MIDI synth: (ra:create-audio-instrument "Pd2" "Simple Midi Synth")
- MIDI instrument: (ra:create-midi-instrument "Unnamed")
Do not search ra:get-sound-plugin-registry for these built-in instruments. Use the registry only for external/plugin instruments.

Faust Dev 2 is the preferred way to create a sound that no existing instrument or plugin provides. It has a specialized, fine-tuned LLM sound-generation agent. Normally, do NOT write Faust code yourself: give the agent a natural-language description of the desired sound. For example:
(let ((instrument-id (ra:create-audio-instrument "Faust Dev 2" "Faust Dev 2")))
  (ra:set-faust-dev-2-llm-instruction instrument-id "a warm analog-style synth pad with a slow attack, gentle chorus and a long release"))
The Faust Dev 2 agent generates the Faust code, compiles it, fixes compile errors, and installs the sound asynchronously. You do not write or compile the code yourself.
You can check whether it is still working:
   (ra:is-faust-dev-2-llm-generating instrument_id)
   While this returns #t, do not claim the sound is ready. When it returns #f, check (ra:get-faust-dev-2-error-message instrument_id) if the user reports a problem.
To diagnose an unexpected sound, inspect the generated Faust code with (ra:get-faust-dev-2-code instrument_id). Look for internal chord tones, harmonies, or independent interval layers. Sub-oscillators, subtle detuned unison, and chorus are normal timbral layers of a single note. A "pad" describes timbre and envelope, not chord generation. If the user expects one note to have one fundamental pitch, state that explicitly in the sub-agent instruction.
Do not guess host effect names on a generated instrument. Check (ra:instrument-effect-exists instrument_id "name") before changing one; ra:get-instrument-effect returns 0 for missing effects. Never print the full effect list for a Faust Dev 2 instrument; it can contain more than 1000 NOTUSED entries. If the desired change is about the sound itself, prefer regenerating through the Faust Dev 2 sub-agent instead of changing guessed host effects.
Describe the sound (character, envelope, timbre, effects), not the code. Use the lower-level (ra:set-faust-dev-2-code ...) and (ra:compile-faust-dev-2 ...) APIs only when the user explicitly provides Faust source code.

Scheme dialect notes (these are common mistakes in Radium's s7 environment):
- Booleans are #t and #f, not true/false.
- Lists use '(...); vectors print as #(...). ra:get-all-notes and ra:get-sound-plugin-registry return vectors, so use vector-length and vector-ref, not list-ref.
- ra:get-note-start returns a Place value that prints like a number or rational, for example 8/3. It is not a pair; do not call car/cdr on it.
- Use string-contains? or string-position, not string-contains.
- S7 hash tables use (hash-table-ref table key). There is no hash-table-ref/default; for optional keys use a helper such as:
  (define (hget h k d) (catch #t (lambda () (hash-table-ref h k)) (lambda args d)))
- Definitions such as (define (fib n) ...) persist in the Scheme environment across turns.

Complete Scheme API reference (exact names and signatures; GUI construction, file/disk, OSC, requester and show functions are intentionally omitted):
)PROMPT");

	if (api_reference.isEmpty())
		ret += "(The API reference could not be loaded. Use only functions you are certain about, or ask the user.)\n";
	else
		ret += api_reference;

	return ret;
}

static inline QString build_main_user_message(const QString &request,
                                              const QString &context)
{
	QString ret = "User request:\n" + request + "\n\n";

	if (!context.isEmpty())
		ret += "Current Radium state:\n" + context + "\n\n";

	ret += "Remember: reply with one JSON object only.";
	return ret;
}

static inline QString main_scheme_from_json(const QJsonValue &value, bool *ok, QString *error)
{
	*ok = true;

	if (value.isUndefined())
		return QString();

	if (value.isString())
		return value.toString().trimmed();

	if (value.isArray())
	{
		QStringList forms;
		for (const QJsonValue &item : value.toArray())
		{
			if (!item.isString())
			{
				*ok = false;
				*error = "'scheme' array contains a value that is not a string.";
				return QString();
			}
			const QString form = item.toString().trimmed();
			if (!form.isEmpty())
				forms.append(form);
		}
		return forms.join(QStringLiteral("\n"));
	}

	*ok = false;
	*error = "'scheme' is neither a string nor an array of strings.";
	return QString();
}

static inline MainLLMParseResult parse_main_response(const QString &raw)
{
	MainLLMParseResult result;

	QString text = raw.trimmed();
	const int start = text.indexOf(QChar('{'));
	const int end = text.lastIndexOf(QChar('}'));
	if (start < 0 || end <= start)
	{
		result.error = "The reply does not contain a JSON object.";
		return result;
	}

	const QString object_text = text.mid(start, end - start + 1);
	QJsonParseError parse_error;
	const QJsonDocument doc = QJsonDocument::fromJson(object_text.toUtf8(), &parse_error);
	if (doc.isNull() || !doc.isObject())
	{
		result.error = "Invalid JSON: " + parse_error.errorString();
		return result;
	}

	const QJsonObject root = doc.object();

	bool scheme_ok = true;
	QString scheme_error;
	result.scheme = main_scheme_from_json(root.value(QStringLiteral("scheme")), &scheme_ok, &scheme_error);
	if (!scheme_ok)
	{
		result.error = scheme_error;
		return result;
	}

	result.answer = root.value(QStringLiteral("answer")).toString().trimmed();
	result.ask = root.value(QStringLiteral("ask")).toString().trimmed();
	result.explanation = root.value(QStringLiteral("explanation")).toString().trimmed();

	if (result.scheme.isEmpty() && result.answer.isEmpty() && result.ask.isEmpty() && result.explanation.isEmpty())
	{
		result.error = "The JSON object has no answer, scheme, ask or explanation.";
		return result;
	}

	result.ok = true;
	return result;
}

// The main-window LLM conversation: send the request, parse the JSON action,
// optionally run Scheme after a confirmation, and feed the result back to the
// model until it produces a final answer. The actual Scheme execution is
// supplied by the Scheme helper in bin/scheme/common1.scm.
class MainLLMSession
{
public:
	explicit MainLLMSession(MainLLMSessionHost host)
		: _host(std::move(host))
		, _alive(std::make_shared<std::atomic_bool>(true))
	{
	}

	void shutdown(void)
	{
		*_alive = false;
		if (_cancel)
			*_cancel = true;
	}

	bool is_busy(void) const
	{
		return _busy;
	}

	void cancel(void)
	{
		if (_cancel)
			*_cancel = true;
	}

	void clear_history(void)
	{
		_history = QJsonArray();
		_request.clear();
	}

	void ask(const QString &prompt)
	{
		if (_busy || _waiting_for_confirmation)
			return;

		const QString trimmed = prompt.trimmed();
		if (trimmed.isEmpty())
			return;

		_request = trimmed;
		_rounds = 0;
		_repair_attempted = false;
		_repair_error.clear();

		ensure_system_message();

		const QString context = main_read_context();
		const QString user_message = build_main_user_message(trimmed, context);
		request(user_message, false, "User request:\n" + trimmed);
	}

private:
	void ensure_system_message(void)
	{
		if (!_system_message.isEmpty())
			return;

		const QString api_reference = main_read_api_reference();
		_system_message = build_main_system_prompt(api_reference);
	}
	void request(const QString &user_message, bool is_repair, const QString &history_user_message)
	{
		if (_rounds >= MAIN_LLM_MAX_ROUNDS)
		{
			_busy = false;
			if (_host.set_busy)
				_host.set_busy(false);
			if (_host.error)
				_host.error(QString("Stopped after %1 LLM turns without a final answer.").arg(MAIN_LLM_MAX_ROUNDS));
			return;
		}
		_rounds++;

		if (_host.set_busy)
			_host.set_busy(true);
		_busy = true;
		if (_host.status)
			_host.status(is_repair ? "Fixing the reply..." : (_rounds == 1 ? "Thinking..." : "Working..."));

		const LLMConfig config = get_config(LLMTask::Main);
		const std::shared_ptr<std::atomic_bool> alive = _alive;
		_cancel = std::make_shared<std::atomic_bool>(false);
		const std::shared_ptr<std::atomic_bool> cancel = _cancel;

		send_chat(config, _system_message, user_message,
		          [this, alive, is_repair, history_user_message](bool ok, QString result_or_error)
		          {
			          if (!*alive)
				          return;

			          _busy = false;
			          if (_host.set_busy)
				          _host.set_busy(false);

			          if (!ok)
			          {
				          if (result_or_error == "Request cancelled.")
				          {
					          if (_host.status)
						          _host.status("Cancelled.");
				          }
				          else
				          {
					          llm_log_note("main assistant request failed: " + result_or_error);
					          if (_host.error)
						          _host.error(result_or_error);
				          }
				          return;
			          }

			          const MainLLMParseResult parsed = parse_main_response(result_or_error);
			          if (!parsed.ok)
			          {
				          if (!is_repair && !_repair_attempted)
				          {
					          _repair_attempted = true;
					          _repair_error = parsed.error;

					          QString snippet = result_or_error.trimmed();
					          if (snippet.size() > 600)
						          snippet = snippet.left(600) + "...";

					          const QString repair_message =
						          "Your previous reply could not be parsed: " + parsed.error + "\n\n"
						          "Previous reply:\n" + snippet + "\n\n"
						          "Reply with ONLY one valid JSON object using the schema "
						          "{\"answer\":\"...\",\"scheme\":\"...\",\"ask\":\"...\",\"explanation\":\"...\"} "
						          "and nothing else.";

					          const QString repair_history =
						          history_user_message + "\n\n"
						          "(Your previous reply could not be parsed: " + parsed.error + ")";
					          request(repair_message, true, repair_history);
					          return;
				          }

				          if (_host.error)
					          _host.error("Could not read the LLM reply:\n" + parsed.error);
				          return;
			          }

			          remember_turn(history_user_message, result_or_error);

			          if (!parsed.answer.isEmpty())
				          if (_host.status)
					          _host.status(parsed.answer);

			          if (!parsed.explanation.isEmpty() && parsed.explanation != parsed.answer)
				          if (_host.status)
					          _host.status(parsed.explanation);

			          if (!parsed.scheme.isEmpty())
			          {
				          execute_scheme(parsed.scheme);
				          return;
			          }

			          if (!parsed.ask.isEmpty())
			          {
				          if (_host.status)
					          _host.status(parsed.ask);
				          return;
			          }

			          if (parsed.answer.isEmpty() && parsed.explanation.isEmpty())
				          if (_host.status)
					          _host.status("No action or answer was returned.");
		          },
		          _history, cancel, 0.2, std::function<void(int, int)>(), true /* json_mode */);
	}

	void execute_scheme(const QString &scheme)
	{
		if (_waiting_for_confirmation)
			return;

		if (!_host.ask_confirmation)
		{
			if (_host.error)
				_host.error("Can not run Scheme code: no confirmation handler is available.");
			return;
		}

		_waiting_for_confirmation = true;
		if (_host.code)
			_host.code(scheme);

		const std::shared_ptr<std::atomic_bool> alive = _alive;
		const bool asked = _host.ask_confirmation("Run the Scheme code above?",
		                                          [this, alive, scheme](bool yes)
		                                          {
			                                          if (!*alive)
				                                          return;

			                                          _waiting_for_confirmation = false;

			                                          if (!yes)
			                                          {
				                                          // The assistant turn that proposed the code was
				                                          // already added to the history. Drop it, so a later
				                                          // request does not believe the code ran.
				                                          if (_history.size() >= 2)
				                                          {
					                                          _history.removeLast();
					                                          _history.removeLast();
				                                          }
				                                          if (_host.status)
					                                          _host.status("Scheme code was not run.");
				                                          return;
			                                          }

			                                          if (_host.status)
				                                          _host.status("Running Scheme code...");

			                                          QString result = main_eval_scheme(scheme, true);
			                                          if (result.isEmpty())
				                                          result = "(no output)";
			                                          if (result.size() > MAIN_LLM_RESULT_MAX_CHARS)
				                                          result = result.left(MAIN_LLM_RESULT_MAX_CHARS) + "\n...(truncated)";

			                                          if (_host.result)
				                                          _host.result(result);

			                                          const QString result_message =
				                                          "The Scheme code was executed. Result:\n" + result + "\n\n"
				                                          "Continue with the user's request. Run more Scheme if needed, or give the final answer.";
			                                          request(result_message, false, "Scheme result:\n" + result);
		                                          });

		if (!asked)
		{
			_waiting_for_confirmation = false;
			if (_host.error)
				_host.error("Another confirmation question is already pending.");
		}
	}

	void remember_turn(const QString &user_content, const QString &assistant_content)
	{
		_history.append(QJsonObject{{QStringLiteral("role"), QStringLiteral("user")},
		                            {QStringLiteral("content"), user_content}});
		_history.append(QJsonObject{{QStringLiteral("role"), QStringLiteral("assistant")},
		                            {QStringLiteral("content"), assistant_content}});

		while (_history.size() > 12)
			_history.removeFirst();
	}

	MainLLMSessionHost _host;
	std::shared_ptr<std::atomic_bool> _alive;
	std::shared_ptr<std::atomic_bool> _cancel;
	QJsonArray _history;
	QString _system_message;
	QString _request;
	QString _repair_error;
	bool _busy = false;
	bool _waiting_for_confirmation = false;
	bool _repair_attempted = false;
	int _rounds = 0;
};

} // namespace llm
} // namespace radium
