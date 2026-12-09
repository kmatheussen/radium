#pragma once

#include <stdbool.h>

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
