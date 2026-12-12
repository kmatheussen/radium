#pragma once

#include <stdbool.h>

// Maximum number of MCU units (the main unit plus extenders). The MCU protocol
// has no limit (each unit is its own MIDI port), this is only a practical limit
// for the UI and for the bank size.
#define MCU_MAX_UNITS 16

// Number of extenders that can be assigned in the preferences ("Extender 1" -
// "Extender 3"). The settings file accepts more, this is only a UI limit.
#define MCU_MAX_EXTENDERS 3

// Unit types, as shown in the Units table in the preferences.
#define MCU_UNIT_MAIN     0 // 8 faders and the master fader
#define MCU_UNIT_EXTENDER 1 // 8 faders, no master fader
#define MCU_UNIT_SINGLE   2 // single-fader unit (e.g. X-Touch One)

// Bits for enabling a unit for the different focus modes (the Editor/Mixer/
// Sequencer checkboxes in the preferences).
#define MCU_ENABLE_EDITOR    1
#define MCU_ENABLE_MIXER     2
#define MCU_ENABLE_SEQUENCER 4
#define MCU_ENABLE_ALL (MCU_ENABLE_EDITOR|MCU_ENABLE_MIXER|MCU_ENABLE_SEQUENCER)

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

// Called after the MIDI input ports have been opened at startup. Flags (and
// opens) the ports that are configured as MCU units, so that the unit table in
// the preferences and the MIDI port's MCU flag cannot get out of sync.
extern void MCU_apply_saved_units(void);

// The MCU units: 'names' holds 'num_units' port names, 'types' the MCU_UNIT_*
// type of each of them, 'numbers' their extender number (1 for "extender1", 0
// for other types), and 'modes' its MCU_ENABLE_* mask. A NULL or empty name, or
// a negative type, is skipped. The physical order is given by the types
// (extenders by number, then the main unit). Called from the preferences when
// the unit table is changed.
extern void MCU_set_units(const char *const *names, const int *types, const int *numbers,
                          const int *modes, int num_units);

// Type of this port as an MCU unit (MCU_UNIT_*), or -1 when the port is not
// configured as a unit.
extern int MCU_get_unit_type(const char *name);

// Extender number of this port (1 for "extender1"), or 0 when it is not an
// extender.
extern int MCU_get_unit_number(const char *name);

// Position of this port in the unit list (0 is the leftmost unit), or -1 when
// the port is not configured as a unit.
extern int MCU_get_unit_position(const char *name);

// True when this port is configured as a single-fader unit (X-Touch One).
extern bool MCU_is_single_fader_unit(const char *name);

// MCU_ENABLE_* mask for this port. MCU_ENABLE_ALL when it is not used as a unit.
extern int MCU_get_unit_modes(const char *name);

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
extern bool MCU_immediate_fader_feedback(void);
extern void MCU_set_immediate_fader_feedback(bool doit);
extern bool MCU_reset_on_exit(void);
extern void MCU_set_reset_on_exit(bool reset);
extern int MCU_get_touch_sensitivity(void);
extern void MCU_set_touch_sensitivity(int sensitivity);
extern bool MCU_get_backlight(void);
extern void MCU_set_backlight(bool on);

// Whether any unit is enabled for the different keyboard focus modes.
extern bool MCU_editor_enabled(void);
extern bool MCU_mixer_enabled(void);
extern bool MCU_sequencer_enabled(void);

#ifdef __cplusplus
}
#endif
