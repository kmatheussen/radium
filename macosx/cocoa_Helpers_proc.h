#pragma once

extern LANGSPEC void OS_OSX_show_icon_in_dock(void);

extern LANGSPEC void OS_OSX_set_cursorpos(int x, int y);

extern LANGSPEC bool OS_OSX_is_key_window(void *void_nsview);
//extern LANGSPEC void OS_WINDOWS_set_key_window(void *win);


extern LANGSPEC void OS_OSX_show_very_fullscreen(void *void_nsview);
extern LANGSPEC void OS_OSX_unshow_very_fullscreen(void *void_nsview);
extern LANGSPEC bool OS_OSX_window_is_fullscreen(void *void_nsview);

// Reroute the native macOS fullscreen operation (green button) to the
// home-made fullscreen used by F11.
extern LANGSPEC void OS_OSX_install_fullscreen_button_redirect(void *void_nsview);
extern LANGSPEC void OS_OSX_toggle_main_window_fullscreen(void);

bool OS_OSX_has_notch(void *void_nsview);
#ifdef __cplusplus
// Returns false if there is no notch.
bool OS_OSX_get_notch_rect(void *void_nsview, int &x1, int &y1, int &x2, int &y2);
#endif

// Called on the main thread when the window starts or stops being visible on
// screen: covered by other windows, minimised/hidden, or the display it is on
// going to sleep. Rendering while the window is not composited makes macOS
// allocate a brand new IOSurface-backed drawable for every frame and then never
// reclaim them, which eventually exhausts the per-process IOSurface limit
// (16384) and makes drawable allocation fail. RhiWindow uses this to pause
// rendering. The callback is also invoked once with the current state when the
// watch is installed.
//
// void_nsview is the QWindow's winId() (an NSView*).
typedef void (*OS_OSX_visibility_callback_t)(void *userdata, bool is_visible);

extern LANGSPEC void OS_OSX_watch_window_visibility(void *void_nsview, OS_OSX_visibility_callback_t callback, void *userdata);
extern LANGSPEC void OS_OSX_unwatch_window_visibility(void);

// Re-read the window's visibility right now and invoke the callback if it
// changed. Used as a safety net while rendering is paused, in case a
// notification was missed.
extern LANGSPEC void OS_OSX_refresh_window_visibility(void);

// The RHI thread has no autorelease pool of its own, so each rendered frame
// must be wrapped in one of these. Do not mix the two calls.
extern LANGSPEC void *OS_OSX_autorelease_pool_push(void);
extern LANGSPEC void OS_OSX_autorelease_pool_pop(void *pool);
