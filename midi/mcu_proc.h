#pragma once

#include <stdbool.h>

// Number of extender units that can be assigned in the preferences. The MCU
// protocol has no limit (each extender is its own MIDI port), this is only a
// practical limit for the UI and for the bank size.
#define MCU_MAX_EXTENDERS 3

#ifdef __cplusplus
extern "C" {
#endif

// Called from the MIDI input thread. Only fader (pitch bend) messages are
// currently queued. byte1/byte2/byte3 are the raw MIDI bytes.
extern void MCU_InputMessageHasBeenReceived(const char *port_name, int byte1, int byte2, int byte3);

// Main thread.
extern void MCU_add_port(const char *port_name);
extern void MCU_remove_port(const char *port_name);
extern void MCU_call_very_often(void);
extern void MCU_recalibrate_faders(void);

// Called once during program shutdown, before the MIDI ports are closed.
extern void MCU_shut_down(void);

// The order of the MCU units (unit 0 is the main unit). Called from the
// preferences when the unit list is changed. 'names' may contain NULL or an
// empty string for unused unit types. 'single_fader_name' is the port used as
// a single-fader unit (X-Touch One), or NULL/"" for none.
extern void MCU_set_unit_order(const char *const *names, int num_names, const char *single_fader_name);

// Type of the unit with this port name: 0 = main unit, 1.. = extenders, -1 =
// not used as an MCU unit. Read from the saved unit order.
extern int MCU_get_unit_index(const char *name);

// True when this port is configured as a single-fader unit (X-Touch One).
extern bool MCU_is_single_fader_unit(const char *name);

// Called when keyboard focus changes.
extern void MCU_set_sequencer_has_focus(bool has_focus);
extern void MCU_set_editor_has_focus(bool has_focus);
extern void MCU_set_mixer_has_focus(bool has_focus);

// Global MCU settings.
extern bool MCU_jog_moves_by_bars(void);
extern void MCU_set_jog_moves_by_bars(bool by_bars);
extern bool MCU_display_bars_and_beats(void);
extern void MCU_set_display_bars_and_beats(bool show_bars_and_beats);
extern bool MCU_editor_touch_selects_track(void);
extern void MCU_set_editor_touch_selects_track(bool doit);
extern bool MCU_reset_on_exit(void);
extern void MCU_set_reset_on_exit(bool reset);
extern int MCU_get_touch_sensitivity(void);
extern void MCU_set_touch_sensitivity(int sensitivity);
extern bool MCU_get_backlight(void);
extern void MCU_set_backlight(bool on);

// Whether the MCU controls are enabled for the different keyboard focus modes.
extern bool MCU_editor_enabled(void);
extern void MCU_set_editor_enabled(bool enabled);
extern bool MCU_mixer_enabled(void);
extern void MCU_set_mixer_enabled(bool enabled);
extern bool MCU_sequencer_enabled(void);
extern void MCU_set_sequencer_enabled(bool enabled);

#ifdef __cplusplus
}
#endif
