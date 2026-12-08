#pragma once

#include <QWindow>
#include <QSemaphore>
#include <QOffscreenSurface>

#if 0
#include <functional>
#include <utility>
#endif // 0

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wfloat-equal"
#  include <rhi/qrhi.h>
#pragma GCC diagnostic pop

#include "../Qt/Qt_MainWindow_proc.h"

#define THREADED_GFX 1
#define USE_RENDER_BUFFER 1 // At least one of opengl/directx/metal/vulkan systems required this one, don't remember which.


#if 0
namespace radium
{
class RhiThread : public QThread
{
public:
	RhiThread(const QString &name, std::function<void(void)> callback)
		: _callback(std::move(callback))
	{
		setObjectName(name);
	}

protected:
	void run() override
	{
		_callback();
	}

private:
	std::function<void(void)> _callback;
};
}
#endif // 0

static inline QThread *qthread2(const QString &name, std::function<void(void)> callback)
{
#if 0
	// Don't use QThread::create() here. It is implemented using
	// std::async(std::launch::deferred, ...) and std::future, and completing
	// that deferred future on the new thread crashes inside pthread_once with
	// the current MinGW/GCC runtime. A plain QThread subclass runs the callback
	// directly and avoids the std::future path entirely.
	QThread *thread = new radium::RhiThread(name, std::move(callback));
#else
	// Actually, we want to use this one instead. Although it crashes on windows using gcc15,
	// we actually want that to happen, because we want to know as early as possible if we
	// have an unstable system.
	QThread *thread = QThread::create(callback);
	thread->setObjectName(name);
#endif
	
	if (QThread::currentThread() != qApp->thread())
	{
		R_ASSERT(thread->thread() == QThread::currentThread()); // If not, 'QObject::moveToThread' doesn't work.

		R_ASSERT(qApp->thread() != NULL);

		thread->moveToThread(qApp->thread());
	}

	thread->start();

	return thread;
}



namespace radium
{
class RhiWindow : public QWindow
{
	std::atomic<bool> _please_shut_down_qrhi_thread{false};
	std::atomic<bool> _qrhi_thread_has_shut_down{false};
	std::atomic<bool> _stop_rendering{false};

	// False while the window is not on screen (covered by other windows,
	// minimised/hidden, or the display is asleep). Rendering in that state makes
	// macOS leak one window-sized IOSurface per frame, so the render loop pauses.
	std::atomic<bool> _window_is_on_screen{true};
#if defined(FOR_MACOSX)
	bool _watching_window_visibility = false;
#endif
	int _num_visibility_waits = 0;
	
public:
    RhiWindow(QRhi::Implementation graphicsApi);
    QString graphicsApiName() const;
    void QRHI_releaseSwapChain();
    void QRHI_stop_rendering(void);
    void QRHI_render_once_and_wait(void);

	virtual ~RhiWindow()
	{
		MAIN_unwatch_window_visibility();

		fprintf(stderr, "A1\n");

		MAIN_put_event_sync([this]()
			{
#if QT_CONFIG(opengl)
				delete _fallbackSurface;
#endif
				fprintf(stderr, "A2\n");
				_hasSwapChain = false;
				delete _swap_chain;
				//fprintf(stderr, "A3\n");
#if USE_RENDER_BUFFER
				delete _ds;
#endif
				fprintf(stderr, "A4\n");
				delete _render_pass_descriptor;
				fprintf(stderr, "A5\n");

				if (_graphicsApi != QRhi::OpenGLES2) // Crash if deleting _rhi when using OpenGL.
					delete _rhi;
				
				fprintf(stderr, "A6\n");
				fprintf(stderr, "A7\n");
			});

		fprintf(stderr, "A8\n");
		fprintf(stderr, "A9\n");

		_please_shut_down_qrhi_thread = true;

		MAIN_put_event([]()
			{
				return;
			});
		
		while(_qrhi_thread_has_shut_down == false)
			QThread::msleep(10);
	}
	
protected:
	
    virtual void QRHI_customInit(const QFont &font) = 0;
    virtual void QRHI_customRender() = 0;

    // destruction order matters to a certain degree: the fallbackSurface must
    // outlive the rhi, the rhi must outlive all other resources.  The resources
    // need no special order when destroying.
#if QT_CONFIG(opengl)
    QOffscreenSurface *_fallbackSurface = NULL;
#endif
	
    QRhi *_rhi = nullptr;
//! [swapchain-data]
    QRhiSwapChain *_swap_chain;
#if USE_RENDER_BUFFER
    QRhiRenderBuffer *_ds = nullptr;
#endif
    QRhiRenderPassDescriptor *_render_pass_descriptor;
//! [swapchain-data]
	bool _hasSwapChain = false;
    QMatrix4x4 _viewProjection;

private:
    void MAIN_init(const QFont &font);
    void MAIN_watch_window_visibility(void);
    void MAIN_unwatch_window_visibility(void);
    void MAIN_refresh_window_visibility(void);
    void MAIN_refresh_window_visibility_async(void);
    void QRHI_resizeSwapChain();
    void QRHI_render();
    void QRHI_render_in_autorelease_pool();

    void exposeEvent(QExposeEvent *) override;
    bool event(QEvent *) override;

    QRhi::Implementation _graphicsApi;
    bool _initialized = false;
    bool _notExposed = false;
    bool _newlyExposed = false;
	
	void QRHI_handle_thread_events(void);

public:
	
	void MAIN_put_event(std::function<void(void)> event);
	void MAIN_put_event_sync(std::function<void(void)> event);
	void QRHI_request_update_from_thread(void);
	void MAIN_set_window_is_on_screen(bool is_on_screen);

	static void QRHI_set_thread_priority(bool high);
};
}


