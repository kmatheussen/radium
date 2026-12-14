#if defined(__GNUC__) && !defined(__clang__)
#  include "../Qt/Qt_precompiled.hpp"
#endif

#include <QNetworkAccessManager>
#include <QNetworkRequest>
#include <QNetworkReply>
#include <QByteArray>
#include <QFile>
#include <QApplication>
#include <QMessageBox>

#ifndef TEST_MAIN

#include "../common/nsmtracker.h"
#include "../common/settings_proc.h"
#include "../OpenGL/Widget_proc.h"

#include "helpers.h"

#else
#include <assert.h>

static void RError(const char *fmt, const char *arg){
  fprintf(stderr, "RError ");
  fprintf(stderr, fmt, arg);
}
#define R_ASSERT_RETURN_IF_FALSE2(a,b) assert(a)

static void GL_lock(void){}
static void GL_unlock(void){}
#endif




static bool getVersionNumbers(QString versionString, int &major, int &minor, int &revision){
  QStringList list = versionString.split(".");
  if (list.size()<3) {
#if !defined(RELEASE)
    RError("getVersionNumbers error: -%s-",versionString.toUtf8().constData());
#endif
    return false;
  }
  
  major = list[0].toInt();
  minor = list[1].toInt();
  revision = list[2].toInt();

  return true;
}

static bool hasNewer(QString newestversion, QString thisversion){

  int major1, minor1, revision1;
  int major2, minor2, revision2;

  if (getVersionNumbers(newestversion, major1, minor1, revision1)==false)
    return false;
  
  R_ASSERT_RETURN_IF_FALSE2(getVersionNumbers(thisversion, major2, minor2, revision2), false);

  int a = major1*10000 + minor1*100 + revision1;
  int b = major2*10000 + minor2*100 + revision2;

  return a > b;
}

#ifndef TEST_MAIN
static QString last_informed_version(void){
  return SETTINGS_read_string("latest_informed_update_version", "");
}

static void set_last_informed_version(QString version){
  SETTINGS_write_string("latest_informed_update_version", version.toUtf8().constData());
}
#else
#define RADIUM_VERSION "2.0.0"
static QString last_informed_version(void){
  return "9.9.9";
}

static void set_last_informed_version(QString version){}
#endif

static void maybeInformAboutNewVersion(QString newestversion = "3.5.1"){
  fprintf(stderr,"newestversion: -%s-, VERSION: -%s-, last_informed: -%s-\n",newestversion.toUtf8().constData(), RADIUM_VERSION, last_informed_version().toUtf8().constData());
  //abort();
  if (false || (hasNewer(newestversion, RADIUM_VERSION) && last_informed_version()!=newestversion)) {
    printf("Version %s of Radium is available for download at https://radium.dog (%s)\n", newestversion.toUtf8().constData(), RADIUM_VERSION);
    //MyQMessageBox *msgBox = new MyQMessageBox;
    MyQMessageBox *msgBox = MyQMessageBox::create(false, g_main_window);
    msgBox->setAttribute(Qt::WA_DeleteOnClose);

    msgBox->setIcon(QMessageBox::Information);
    msgBox->setText("You are running Radium V" RADIUM_VERSION ".<p>"
                   "A newer version (V" + newestversion + ") is available for download at <A href=\"https://radium.dog\">https://radium.dog</a>");
    msgBox->setStandardButtons(QMessageBox::Ok);

    safeShow(msgBox);
    
    set_last_informed_version(newestversion);
  } else
    printf("Nope, %s is actually newer than (or just as old) as %s\n", RADIUM_VERSION, newestversion.toUtf8().constData());
}



// Sent with the update-check requests so the server can distinguish them
// from bots and other HTTP clients. This is a statistics marker, not a
// security credential: Radium is open source, so the value is public.
// Must match the UPDATE_CHECK_SECRET secret configured for the
// download-radium worker.
#define UPDATE_CHECK_SECRET "33060ec869725dc9cf6785300d295360464e8e10bb9e79788e68b3463028e0d1"

#if defined(FOR_LINUX)
#  define UPDATE_CHECK_PLATFORM "linux"
#elif defined(FOR_WINDOWS)
#  define UPDATE_CHECK_PLATFORM "windows"
#elif defined(FOR_MACOSX)
#  define UPDATE_CHECK_PLATFORM "macos"
#else
#  define UPDATE_CHECK_PLATFORM "unknown"
#endif

#if defined(FULL_VERSION) && FULL_VERSION==0
#  define UPDATE_CHECK_DEMO "1"
#else
#  define UPDATE_CHECK_DEMO "0"
#endif

#if defined(IS_LINUX_BINARY) || defined(IS_MACOS_BINARY) || defined(IS_WINDOWS_BINARY)
#  define UPDATE_CHECK_BINARY "1"
#else
#  define UPDATE_CHECK_BINARY "0"
#endif

#if defined(RELEASE)
static QByteArray update_check_headers(void){
  return QString("User-Agent: Radium/" RADIUM_VERSION "\r\n"
                 "X-Radium-Client: update-check/1\r\n"
                 "X-Radium-Version: " RADIUM_VERSION "\r\n"
                 "X-Radium-Platform: " UPDATE_CHECK_PLATFORM "\r\n"
                 "X-Radium-Demo: " UPDATE_CHECK_DEMO "\r\n"
                 "X-Radium-Binary: " UPDATE_CHECK_BINARY "\r\n"
                 "X-Radium-Secret: " UPDATE_CHECK_SECRET)
    .toUtf8();
}
#endif

#include <QThread>
#include <QTimer>
#include "../audio/Juce_plugins_proc.h"

namespace{
  struct MyThread : public QThread , public QTimer {
    DEFINE_ATOMIC(char *, gakk) = NULL;
    DEFINE_ATOMIC(char *, gakk2) = NULL;

    MyThread(){
      QThread::setObjectName("Check_for_updates_thread");
      QTimer::setInterval(1000);
      QTimer::start();
      QThread::start();
    }

    void run() override {
#if defined(RELEASE)
      const QByteArray headers = update_check_headers();
#  if defined(FOR_LINUX)
      // Must use http and not https since JUCE on Linux is built with JUCE_USE_CURL=0
      ATOMIC_SET(gakk, JUCE_download_with_headers("http://download.radium.dog/latest-version", headers.constData()));
      ATOMIC_SET(gakk2, JUCE_download_with_headers("http://download.radium.dog/unstable-versions", headers.constData()));
#  else
      ATOMIC_SET(gakk, JUCE_download_with_headers("https://download.radium.dog/latest-version", headers.constData()));
      ATOMIC_SET(gakk2, JUCE_download_with_headers("https://download.radium.dog/unstable-versions", headers.constData()));
#  endif
#else
      ATOMIC_SET(gakk, strdup(""));
      ATOMIC_SET(gakk2, strdup(""));
#endif
    }

    bool got_gakk1 = false;
    bool got_gakk2 = false;

    void timerEvent(QTimerEvent * e) override {
      
      const char* text = ATOMIC_GET(gakk);

      if(text != NULL && got_gakk1==false){

        QString versionString = QString::fromUtf8(text).trimmed();

        if (versionString != "")
        {
          int major, minor, revision;
          if (getVersionNumbers(versionString, major, minor, revision))
          {
            printf("versionString: _%s_\n",versionString.toUtf8().constData());
            maybeInformAboutNewVersion(versionString);
          }
        }

        got_gakk1 = true;
      }


      const char* text2 = ATOMIC_GET(gakk2);

      //printf("Timerthread called -%s- -%s- -%s-\n", text, text2, JUCE_download("https://users.notam02.no/~kjetism/radium/demos/windows64/?C=M&O=D"));
      //getchar();

      if(text2 != NULL && got_gakk2==false){

        QString all(text2);

        QString searchString = "\"" RADIUM_VERSION "\"";
 
        int startPos = all.indexOf(searchString);

        //printf("   TEXT2: -%s-\n\nsearchString: -%s-\nstartPos: %d\n",text2,searchString.toUtf8().constData(), startPos);
        
        if (startPos >= 0) {

          MyQMessageBox *msgBox = MyQMessageBox::create(false, g_main_window);
          msgBox->setAttribute(Qt::WA_DeleteOnClose);
          
          msgBox->setIcon(QMessageBox::Warning);
          msgBox->setText("You are running Radium V" RADIUM_VERSION ".<p>"
                          "This version is known to be unstable.");
          msgBox->setStandardButtons(QMessageBox::Ok);
          
          safeShow(msgBox);
        }

        got_gakk2 = true;

      }


      if (got_gakk1 && got_gakk2){
        QThread::wait();

        free((void*)text);
        free((void*)text2);

        delete this;
      }

    }
  };
}


//static MyNetworkAccessManager *nam;

void UPDATECHECKER_doit(void){
  //MyThread *thread =
  new MyThread;
  //nam = new MyNetworkAccessManager;
}





#ifdef TEST_MAIN

// moc-qt4 Qt_check_for_updates.cpp >mQt_check_for_updates.cpp && g++ Qt_check_for_updates.cpp -DTEST_MAIN `pkg-config --libs --cflags QtNetwork QtGui` -Wall && ./a.out 


int main(int argc, char **argv){
  QApplication app (argc, argv);

  QString version = "531.3.2345";
  MyNetworkAccessManager nam;
  int major, minor, revision;
  getVersionNumbers(version,major,minor,revision);
  printf("%s: %d.%d.%d\n",version.toUtf8().constData(),major,minor,revision);

  maybeInformAboutNewVersion("2.5.0");
  maybeInformAboutNewVersion("2.5.1");
  maybeInformAboutNewVersion("2.5.7");

  maybeInformAboutNewVersion("1.5.7");

  maybeInformAboutNewVersion("2.4.70");

  return app.exec();
}

#endif


#include "mQt_check_for_updates.cpp"

