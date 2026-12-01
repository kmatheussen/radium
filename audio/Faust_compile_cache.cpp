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

#include "Faust_compile_cache.hpp"

#include <QCoreApplication>
#include <QCryptographicHash>
#include <QDataStream>
#include <QDir>
#include <QDirIterator>
#include <QFile>
#include <QFileInfo>
#include <QMap>
#include <QSysInfo>

#ifndef R_ASSERT_RETURN_IF_FALSE2
#  define R_ASSERT_RETURN_IF_FALSE2(a, b) do { if (!(a)) return (b); } while(0)
#endif
#include "../Qt/MyQTemporaryDir.hpp"

#include <stdio.h>

// Qt defines "signals" as a macro, which collides with the parameter name in
// Faust's signal API headers.
#pragma push_macro("signals")
#undef signals
#include "faust/dsp/interpreter-dsp.h"
#if !defined(WITHOUT_LLVM_IN_FAUST_DEV)
#include "faust/dsp/llvm-dsp.h"
#endif
#pragma pop_macro("signals")

namespace{

constexpr int CACHE_FORMAT_VERSION = 1;

bool cache_debug(void)
{
	static const bool debug = !qgetenv("RADIUM_FAUST_CACHE_DEBUG").isEmpty();
	return debug;
}

QString cache_root(void)
{
	QByteArray env_dir = qgetenv("RADIUM_FAUST_CACHE_DIR");

	QString root;
	if (env_dir.isEmpty())
		root = QDir(QDir::homePath()).filePath(".radium/faust_cache");
	else
		root = QString::fromLocal8Bit(env_dir);

	return QDir(root).filePath(QString("v%1").arg(CACHE_FORMAT_VERSION));
}

void add_hash_field(QCryptographicHash &hash, const QByteArray &data)
{
	hash.addData(QByteArray::number(data.size()));
	hash.addData(QByteArrayLiteral(":"));
	hash.addData(data);
	hash.addData(QByteArrayLiteral("\n"));
}

void log_cache(const char *what, const QString &path)
{
	if (cache_debug())
		fprintf(stderr, "Faust factory cache %s: %s\n", what, path.toUtf8().constData());
}

QString write_temp_path(const QString &path, bool use_interpreter)
{
	return path
		+ QString(".tmp.%1.").arg(QCoreApplication::applicationPid())
		+ QString(use_interpreter ? "fbc" : "bc");
}

QString ensure_cache_root(void)
{
	QString dirname = cache_root();
	if (!QDir().mkpath(dirname))
		return QString();

	// Bitcode files are private to the user, but keep the directory private
	// as an extra precaution on systems where permissions are meaningful.
	QFile::setPermissions(dirname,
	                      QFileDevice::ReadOwner
	                      | QFileDevice::WriteOwner
	                      | QFileDevice::ExeOwner);

	return dirname;
}

QString svg_cache_path(const QString &key)
{
	if (key.isEmpty() || !FAUST_cache_is_enabled())
		return QString();

	QString dirname = ensure_cache_root();
	if (dirname.isEmpty())
		return QString();

	return QDir(dirname).filePath(key + ".svgz");
}

bool serialize_svg_dir(const QString &from, QByteArray &compressed)
{
	QDir source(from);
	if (!source.exists())
		return false;

	QMap<QString, QByteArray> files;
	QDirIterator it(from, QDir::Files | QDir::NoDotAndDotDot, QDirIterator::Subdirectories);
	while (it.hasNext())
	{
		const QString path = it.next();
		QFile file(path);
		if (!file.open(QIODevice::ReadOnly))
			return false;
		files.insert(source.relativeFilePath(path), file.readAll());
	}

	if (files.isEmpty())
		return false;

	QByteArray blob;
	QDataStream stream(&blob, QIODevice::WriteOnly);
	stream << files;
	if (stream.status() != QDataStream::Ok)
		return false;

	compressed = qCompress(blob, 1);
	return !compressed.isEmpty();
}

bool deserialize_svg_dir(const QByteArray &compressed, const QString &to)
{
	const QByteArray blob = qUncompress(compressed);
	if (blob.isEmpty())
		return false;

	QDataStream stream(blob);
	QMap<QString, QByteArray> files;
	stream >> files;
	if (stream.status() != QDataStream::Ok || files.isEmpty())
		return false;

	for (auto it = files.constBegin(); it != files.constEnd(); ++it)
	{
		const QString path = QDir(to).filePath(it.key());
		if (!QDir().mkpath(QFileInfo(path).path()))
			return false;

		QFile file(path);
		if (!file.open(QIODevice::WriteOnly | QIODevice::Truncate))
			return false;
		if (file.write(it.value()) != it.value().size())
			return false;
	}

	return true;
}

} // anonymous namespace


bool FAUST_cache_is_enabled(void)
{
	return qgetenv("RADIUM_DISABLE_FAUST_CACHE").isEmpty();
}


QString FAUST_cache_key(const QString &code,
                        const QString &options,
                        const QString &radium_path,
                        bool use_interpreter,
                        int optlevel,
                        int sample_rate,
                        const QString &target)
{
	QCryptographicHash hash(QCryptographicHash::Sha256);

	add_hash_field(hash, QByteArray::number(CACHE_FORMAT_VERSION));
	add_hash_field(hash, QByteArray(getCLibFaustVersion()));
	add_hash_field(hash, use_interpreter ? QByteArray("interpreter") : QByteArray("llvm"));
	add_hash_field(hash, target.toUtf8());
	add_hash_field(hash, QSysInfo::currentCpuArchitecture().toUtf8());
	add_hash_field(hash, QByteArray::number(optlevel));
	add_hash_field(hash, QByteArray::number(sample_rate));
	add_hash_field(hash, radium_path.toUtf8());
	add_hash_field(hash, options.toUtf8());
	add_hash_field(hash, code.toUtf8());

	return QString::fromLatin1(hash.result().toHex());
}


QString FAUST_cache_path(const QString &key, bool use_interpreter)
{
	if (key.isEmpty() || !FAUST_cache_is_enabled())
		return QString();

	QString dirname = cache_root();
	if (!QDir().mkpath(dirname))
		return QString();

	// Bitcode files are private to the user, but keep the directory private
	// as an extra precaution on systems where permissions are meaningful.
	QFile::setPermissions(dirname,
	                      QFileDevice::ReadOwner
	                      | QFileDevice::WriteOwner
	                      | QFileDevice::ExeOwner);

	QString filename = key + (use_interpreter ? QString(".fbc") : QString(".bc"));
	return QDir(dirname).filePath(filename);
}


void FAUST_cache_clear(void)
{
	QDir dir(cache_root());
	if (dir.exists())
		dir.removeRecursively();
}


MyQTemporaryDir *FAUST_cache_read_svg(const QString &key, QString &error_message)
{
	QString path = svg_cache_path(key);
	if (path.isEmpty() || !QFile::exists(path))
		return NULL;

	QFile file(path);
	if (!file.open(QIODevice::ReadOnly))
		return NULL;
	const QByteArray compressed = file.readAll();
	file.close();

	MyQTemporaryDir *dir = new MyQTemporaryDir(QDir::tempPath() + QDir::separator() + "radium_faust_svg_XXXXXX");
	if (!dir->isValid())
	{
		error_message = QString("Unable to create temporary directory \"%1\": %2").arg(dir->_path, dir->errorString());
		delete dir;
		return NULL;
	}

	if (!deserialize_svg_dir(compressed, dir->path()))
	{
		error_message = QString("Unable to restore cached SVG data \"%1\"").arg(path);
		delete dir;
		QFile::remove(path);
		return NULL;
	}

	log_cache("svg hit", path);
	return dir;
}


bool FAUST_cache_write_svg(const QString &key, const MyQTemporaryDir *svg_dir)
{
	QString path = svg_cache_path(key);
	if (path.isEmpty() || svg_dir == NULL || !svg_dir->isValid())
		return false;

	QByteArray compressed;
	if (!serialize_svg_dir(svg_dir->path(), compressed))
		return false;

	QString temp = path + QString(".tmp.%1").arg(QCoreApplication::applicationPid());
	QFile::remove(temp);

	QFile file(temp);
	if (!file.open(QIODevice::WriteOnly | QIODevice::Truncate))
		return false;
	if (file.write(compressed) != compressed.size())
	{
		file.close();
		QFile::remove(temp);
		return false;
	}
	file.close();

	QFile::remove(path);
	if (!QFile::rename(temp, path))
	{
		QFile::remove(temp);
		return false;
	}

	log_cache("svg written", path);
	return true;
}


#if !defined(WITHOUT_LLVM_IN_FAUST_DEV)
llvm_dsp_factory *FAUST_cache_read_llvm(const QString &key,
                                       const QString &target,
                                       int optlevel,
                                       std::string &error_message)
{
	QString path = FAUST_cache_path(key, false);
	if (path.isEmpty() || !QFile::exists(path))
		return NULL;

	llvm_dsp_factory *factory = readDSPFactoryFromBitcodeFile(path.toUtf8().constData(),
	                                                          target.toUtf8().constData(),
	                                                          error_message,
	                                                          optlevel);
	if (factory == NULL)
	{
		// A stale or corrupt cache entry must never block a real compile.
		log_cache("read failed, removing", path);
		QFile::remove(path);
		error_message.clear();
		return NULL;
	}

	log_cache("hit", path);
	return factory;
}


bool FAUST_cache_write_llvm(const QString &key, llvm_dsp_factory *factory)
{
	QString path = FAUST_cache_path(key, false);
	if (path.isEmpty() || factory == NULL)
		return false;

	QString temp = write_temp_path(path, false);
	QFile::remove(temp);

	if (!writeDSPFactoryToBitcodeFile(factory, temp.toUtf8().constData()))
	{
		QFile::remove(temp);
		return false;
	}

	QFile::remove(path);
	if (!QFile::rename(temp, path))
	{
		QFile::remove(temp);
		return false;
	}

	log_cache("written", path);
	return true;
}
#endif


interpreter_dsp_factory *FAUST_cache_read_interpreter(const QString &key,
                                                      std::string &error_message)
{
	QString path = FAUST_cache_path(key, true);
	if (path.isEmpty() || !QFile::exists(path))
		return NULL;

	interpreter_dsp_factory *factory = readInterpreterDSPFactoryFromBitcodeFile(path.toUtf8().constData(),
	                                                                            error_message);
	if (factory == NULL)
	{
		log_cache("read failed, removing", path);
		QFile::remove(path);
		error_message.clear();
		return NULL;
	}

	log_cache("hit", path);
	return factory;
}


bool FAUST_cache_write_interpreter(const QString &key, interpreter_dsp_factory *factory)
{
	QString path = FAUST_cache_path(key, true);
	if (path.isEmpty() || factory == NULL)
		return false;

	QString temp = write_temp_path(path, true);
	QFile::remove(temp);

	if (!writeInterpreterDSPFactoryToBitcodeFile(factory, temp.toUtf8().constData()))
	{
		QFile::remove(temp);
		return false;
	}

	QFile::remove(path);
	if (!QFile::rename(temp, path))
	{
		QFile::remove(temp);
		return false;
	}

	log_cache("written", path);
	return true;
}
