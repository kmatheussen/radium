

#if defined(__GNUC__) && !defined(__clang__)
#  include "../Qt/Qt_precompiled.hpp"
#endif

#include <QHash>

#include "../common/nsmtracker.h"
#include "../common/Mutex.hpp"
#include "../common/Vector.hpp"
#include "../common/threading_lowlevel.h"
#include "../common/settings_proc.h"

#include "OS_midi_proc.h"
#include "midi_i_input_proc.h"
#include "mcu_proc.h"


#include "midi_ports_proc.h"


namespace radium{

struct MidiOutputPort {
  radium::Mutex _midi_out_mutex;

  int _num_users = 0;

  const symbol_t *_port_name;
  
  radium::MidiOutputPortOs *_os_port;
  
  bool _is_RT;
  
  MidiOutputPort(const symbol_t *port_name, radium::MidiOutputPortOs *os_port, bool is_RT)
    : _port_name(port_name)
    , _os_port(os_port)
    , _is_RT(is_RT)
  {}

  ~MidiOutputPort(){
    if (_num_users==0){
      close_os_port();
    } else {
      R_ASSERT_NON_RELEASE(false);
    }
  }

  void close_os_port(void){
    R_ASSERT_RETURN_IF_FALSE(_num_users==0);
    R_ASSERT_RETURN_IF_FALSE(_os_port != NULL);
    MIDI_OS_delete_output_port(_os_port);
    _os_port = NULL;
  }
    
  /* Keep track of last used LSB/MSB/preset. If patchdata has different values than this (when playing a note), new values are sent to the midi port. */
  char _LSB[16] = {};
  char _MSB[16] = {};
  char _preset[16] = {};

  /* To keep track of how many times the notes has to be turned off. */
  int _num_ons[16][128] = {};
};

}

static QHash<const symbol_t*, radium::MidiOutputPort*> g_output_ports;

const symbol_t *MIDIPORT_get_port_name(radium::MidiOutputPort *port){
  return port->_port_name;
}




/******************************************************/
/**************** Output ******************************/
/******************************************************/


radium::MidiOutputPort *MIDIPORT_open_output(const char *name, bool create_new_if_not_existing, bool may_be_used_in_realtime_code){
  const symbol_t *port_name = MIDI_OS_get_port_name(name);
  
  radium::MidiOutputPort *port = g_output_ports.value(port_name, NULL);

  if (port==NULL){
    
    radium::MidiOutputPortOs *os_port = MIDI_OS_create_output_port(port_name, create_new_if_not_existing);
    
    if (os_port==NULL) {
      R_ASSERT(create_new_if_not_existing==false);
      return NULL;
    }
    
    port = new radium::MidiOutputPort(port_name, os_port, may_be_used_in_realtime_code);

    R_ASSERT(!g_output_ports.contains(port_name));
    
    g_output_ports[port_name] = port;
  }

  if (may_be_used_in_realtime_code && !port->_is_RT) {
    radium::ScopedMutex lock(port->_midi_out_mutex);

    port->_is_RT = true;
  }
    
  port->_num_users++;

  return port;  
}

void MIDIPORT_close_output(radium::MidiOutputPort *port){
  R_ASSERT_RETURN_IF_FALSE(port != NULL);
  R_ASSERT_RETURN_IF_FALSE(port->_num_users > 0);

  port->_num_users--;

  if (port->_num_users==0) {
    R_ASSERT_RETURN_IF_FALSE(g_output_ports.remove(port->_port_name)==1);

    // FIX: This is a memory leak. It's here because I got a crash once that could indicate that we were using a deleted port.
#if 0
    delete port;
#else
    port->close_os_port();
#endif
    
  }
}

static void OnOffNotesTrack(
                            radium::MidiOutputPort *midi_port,
                            const int cc,
                            const int data1,
                            const int data2
){
  if (cc >= 0xa0 || cc < 0x80)
    return;
  
  const int channel = cc & 0xf;
  const int command = cc & 0xf0;

  if (command < 0x90) {
    
    if(midi_port->_num_ons[channel][data1]>0)
      midi_port->_num_ons[channel][data1]--;
    
  } else {

    if (data2==0) {
      
      if(midi_port->_num_ons[channel][data1]>0)
        midi_port->_num_ons[channel][data1]--;
      
    } else {

      midi_port->_num_ons[channel][data1]++;
      
    }
  }
}

static void HandlePreset(radium::MidiOutputPort *midi_port,
                         const int cc,
                         const int data1,
                         const int data2,
                         const int LSB,
                         const int MSB,
                         const int preset
                         )
{

    if (cc >= 0xa0 || cc < 0x80)
      return;
    
    const int channel = cc & 0xf;

    bool set_preset = false;
    
    if (LSB != -1 && (midi_port->_LSB[channel] != LSB || midi_port->_MSB[channel] != MSB)) {

      if(MSB!=-1){
        MIDI_OS_sendMessage(midi_port->_os_port,
                            0xb0|channel,
                            32,
                            MSB
                            );
        
        midi_port->_MSB[channel] = MSB;
      }

      MIDI_OS_sendMessage(midi_port->_os_port,
                          0xb0|channel,
                          32,
                          LSB
                          );

      midi_port->_LSB[channel] = LSB;

      set_preset = true;

    } else if (preset!=-1 && midi_port->_preset[channel] != preset) {

      set_preset = true;      

    }

    if (set_preset) {
      
      MIDI_OS_sendMessage(midi_port->_os_port,
                          0xc0|channel,
                          preset,
                          0
                          );
      
      midi_port->_preset[channel] = preset;

    }
}


void MIDIPORT_send_message(
                           radium::MidiOutputPort *midi_port,
                           const int data1,
                           const int data2,
                           const int data3,
                           const int LSB,
                           const int MSB,
                           const int preset
                           )
{
#if !defined(RELEASE)
#if !defined(FOR_MACOSX)
  if (THREADING_has_player_thread_priority()) {
    
    if (!midi_port->_is_RT)
      abort();

  } else {

    if (!THREADING_is_main_thread())
      abort();
  }
#endif
#endif

  R_ASSERT_RETURN_IF_FALSE(midi_port->_num_users > 0);
                           
  R_ASSERT_RETURN_IF_FALSE(data1 < 0xf0);
  R_ASSERT_RETURN_IF_FALSE(data2 < 0x100);
  R_ASSERT_RETURN_IF_FALSE(data3 < 0x100);
  
  R_ASSERT_RETURN_IF_FALSE(data1 >= 0);
  R_ASSERT_RETURN_IF_FALSE(data2 >= 0);
  R_ASSERT_RETURN_IF_FALSE(data3 >= 0);

  if (midi_port->_os_port==NULL)
    return;

  {
    radium::ScopedPlayerThreadPriority player_thread_priority(THREADING_is_main_thread() && midi_port->_is_RT); // prevent priority inversion.
    
    radium::ScopedMutex lock(midi_port->_midi_out_mutex);
    
    HandlePreset(midi_port, data1, data2, data3, LSB, MSB, preset);
    
    MIDI_OS_sendMessage(midi_port->_os_port,data1,data2,data3);
    
    OnOffNotesTrack(midi_port, data1, data2, data3);
  }
}

namespace{
  struct SysexLock : public radium::AbstractMutex{

    const bool _do_boost_priority;
    priority_t _priority_before;
    radium::Mutex &_midi_out_mutex;
    
    SysexLock(radium::MidiOutputPort *midi_port)
      : _do_boost_priority(THREADING_is_main_thread() && midi_port->_is_RT)
      , _midi_out_mutex(midi_port->_midi_out_mutex)
    {
    }
    
    void lock(void) override {
      if (_do_boost_priority) {
        _priority_before = THREADING_get_priority();
        THREADING_acquire_player_thread_priority();
      }

      _midi_out_mutex.lock();
    }
    
    void unlock(void)  override {
      _midi_out_mutex.unlock();
      
      if (_do_boost_priority)
        THREADING_set_priority(_priority_before);
    }
  };
}

void MIDIPORT_send_sysex(
                         radium::MidiOutputPort *midi_port,
                         int len,
                         uint8_t *data)
{
#if !defined(RELEASE)
#if !defined(FOR_MACOSX)
  if (THREADING_has_player_thread_priority())
    abort();
#endif
  
  if (!THREADING_is_main_thread())
    abort();
#endif
  
  R_ASSERT_NON_RELEASE(len >= 2);
  R_ASSERT_NON_RELEASE(data[0]==0xf0);
  R_ASSERT_NON_RELEASE(data[len-1]==0xf7);
                       
  SysexLock lock(midi_port);
  
  MIDI_OS_sendMessage(midi_port->_os_port, len, data, &lock);
}

void MIDIPORT_stop_all_notes(radium::MidiOutputPort *midi_port){
  R_ASSERT_RETURN_IF_FALSE(midi_port->_num_users > 0);
  
  for(int ch=0;ch<16;ch++){
      
    PLAYER_maybe_pause_lock_a_little_bit(ch);

    for(int notenum=0;notenum<128;notenum++) {

      int security = 10000;
    
      while(midi_port->_num_ons[ch][notenum] > 0 && security > 0){
        //printf("%p/%d: Sending stop to note %d\n", patch, ch, notenum);

        MIDIPORT_send_message(midi_port,
                              0x80|ch,
                              notenum,
                              0x00
                              );

        security--;
      }
    }
    
  }
}







/*****************************************************/
/**************** INPUT ******************************/
/*****************************************************/

namespace radium{
  
struct MidiInputPort {
  
  const symbol_t *_port_name;

  Midi_input_callback _callback;
  void *_callback_arg;
  DEFINE_ATOMIC(bool, _is_keyboard);
  DEFINE_ATOMIC(bool, _is_mcu);
    
  MidiInputPort(const symbol_t *port_name, Midi_input_callback callback, void *callback_arg, bool is_keyboard, bool is_mcu)
    : _port_name(port_name)
    , _callback(callback)
    , _callback_arg(callback_arg)
    , _is_keyboard_atomic(is_keyboard)
    , _is_mcu_atomic(is_mcu)
  {}

  void input_message_has_been_received(const radium::MidiMessage &message) const {
    _callback(_port_name, message, _callback_arg, ATOMIC_GET(_is_keyboard), ATOMIC_GET(_is_mcu));
  }
};

}

namespace{
struct MidiInputPortOs_Holder{
  int _num_users = 0;
  radium::MidiInputPortOs *_os_port;
};
}

static QHash<const symbol_t*, MidiInputPortOs_Holder> g_midi_input_port_os_holder; // only accessed from main thread. (could use shared_ptr here, but code usually becomes messy when using them)

static radium::Mutex g_input_ports_lock;
static radium::Vector<radium::MidiInputPort*> g_input_ports;

const symbol_t *MIDIPORT_get_port_name(radium::MidiInputPort *port){
  return port->_port_name;
}


// called from juce_midi.cpp
void MIDI_InputMessageHasBeenReceived(const symbol_t *port_name, const radium::MidiMessage &message){
  radium::ScopedMutex lock(g_input_ports_lock);
  
  for(const radium::MidiInputPort *port : g_input_ports){
    //printf("N1: \"%s\" N2: \"%s\". Equal: %d\n", port_name->name, port->_port_name->name, port->_port_name==port_name);
    if (port->_port_name==port_name)
      port->input_message_has_been_received(message);
  }
}

radium::MidiInputPort *MIDIPORT_open_input(const char *name, Midi_input_callback callback, void *callback_arg, bool create_new_if_not_existing, bool is_keyboard, bool is_mcu){
  R_ASSERT(THREADING_is_main_thread());

  const symbol_t *port_name = MIDI_OS_get_port_name(name);
  
  MidiInputPortOs_Holder &holder = g_midi_input_port_os_holder[port_name];

  if (holder._os_port != NULL && !MIDI_OS_is_input_port_still_available(holder._os_port)){

    // The device disappeared while the port was open. Remove the dead OS port.
    // Existing MidiInputPort users for this name will receive messages from
    // the replacement OS port, since input messages are dispatched by name.
    MIDI_OS_delete_input_port(holder._os_port);
    holder._os_port = NULL;

  }

  if (holder._os_port==NULL){
    
    holder._os_port = MIDI_OS_create_input_port(port_name, create_new_if_not_existing);
    
    if (holder._os_port==NULL){

      if (holder._num_users==0)
        g_midi_input_port_os_holder.remove(port_name); // Free memory only. Not needed othervice.
      return NULL;

    }
  }

  holder._num_users++;
  
  radium::MidiInputPort *port = new radium::MidiInputPort(port_name, callback, callback_arg, is_keyboard, is_mcu);

  g_input_ports.ensure_there_is_room_for_more_without_having_to_allocate_memory();
  
  {
    radium::ScopedPlayerThreadPriority player_thread_priority; // prevent priority inversion.
    radium::ScopedMutex lock(g_input_ports_lock);
    g_input_ports.push_back(port);
  }

  g_input_ports.post_add();
  
  return port;
}


void MIDIPORT_close_input(radium::MidiInputPort *port){
  R_ASSERT_RETURN_IF_FALSE(port != NULL);
  R_ASSERT_RETURN_IF_FALSE(g_input_ports.contains(port));

  MidiInputPortOs_Holder &holder = g_midi_input_port_os_holder[port->_port_name];

  R_ASSERT_RETURN_IF_FALSE(holder._num_users > 0);

  int pos = g_input_ports.find_pos(port);
  R_ASSERT_RETURN_IF_FALSE(pos >= 0);
  
  {
    radium::ScopedPlayerThreadPriority player_thread_priority; // prevent priority inversion.
    radium::ScopedMutex lock(g_input_ports_lock);
    g_input_ports.remove_pos(pos);
  }
    
  holder._num_users--;

  if (holder._num_users==0) {
    if (holder._os_port != NULL)
      MIDI_OS_delete_input_port(holder._os_port);
    g_midi_input_port_os_holder.remove(port->_port_name);
  }

  delete port;
}



/************************************************************************/
/**************** Editor input ports and MIDI learn input ports *********/
/************************************************************************/

// Note: for simplicity, we only use the word "editor" in variable and function names. But these ports are also used for MIDI learn.

namespace{
struct EditorInputPort{
  const symbol_t *_port_name;
  bool _is_keyboard;
  bool _is_mcu;
  radium::MidiInputPort *_port; // NULL if the port is not currently available.
};
}

static radium::Vector<EditorInputPort> g_editor_inports;

static bool g_has_shut_down = false;
static DEFINE_ATOMIC(bool, g_check_editor_input_ports_is_scheduled) = false;

static int find_editor_input_port_pos(const char *name){
  for(int i = 0 ; i < g_editor_inports.size() ; i++)
    if (!strcmp(g_editor_inports.at(i)._port_name->name, name))
      return i;

  return -1;
}

// Characters that are kept as-is when a port name is stored in the settings
// file. Everything else, including '%', '#', ';', '=' and control characters,
// is percent-encoded. Spaces are encoded at the ends, since the settings file
// trims values. Bytes of UTF-8 sequences are kept as-is.
static bool is_plain_port_name_char(unsigned char c)
{
  if (c >= 0x80)
    return true;

  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
    || c == ' ' || c == ':' || c == '.' || c == '_' || c == '/' || c == '('
    || c == ')' || c == '+' || c == '-';
}

void MIDI_encode_port_name(const char *name, char *encoded, int encoded_size)
{
  const size_t len = strlen(name);
  int pos = 0;

  for(size_t i=0 ; i<len && pos < encoded_size-4 ; i++)
  {
    const unsigned char c = name[i];
    const bool is_edge_space = c == ' ' && (i == 0 || i == len-1);

    if (is_edge_space || !is_plain_port_name_char(c))
      pos += snprintf(encoded+pos, encoded_size-pos, "%%%02X", c);
    else
      encoded[pos++] = c;
  }

  encoded[pos] = '\0';
}

static int hex_to_int(int c)
{
  if (c >= '0' && c <= '9')
    return c - '0';

  if (c >= 'A' && c <= 'F')
    return c - 'A' + 10;

  if (c >= 'a' && c <= 'f')
    return c - 'a' + 10;

  return -1;
}

// A '%' that is not followed by two hex digits is kept as-is, so that names
// written by hand in the settings file work too.
void MIDI_decode_port_name(const char *encoded, char *decoded, int decoded_size)
{
  int pos = 0;

  for(size_t i=0 ; encoded[i] != '\0' && pos < decoded_size-1 ; i++)
  {
    if (encoded[i] == '%' && hex_to_int(encoded[i+1]) >= 0 && hex_to_int(encoded[i+2]) >= 0)
    {
      decoded[pos++] = (char)((hex_to_int(encoded[i+1]) << 4) + hex_to_int(encoded[i+2]));
      i += 2;
    }
    else
    {
      decoded[pos++] = encoded[i];
    }
  }

  decoded[pos] = '\0';
}

static void update_editor_ports_config_settings(void){
  SETTINGS_write_int("midi_num_inports", g_editor_inports.size());
  
  for(int i = 0 ; i < g_editor_inports.size() ; i++) {
    const EditorInputPort &port = g_editor_inports.at(i);
    char encoded[1024];
    MIDI_encode_port_name(port._port_name->name, encoded, sizeof(encoded));
    SETTINGS_write_string(talloc_format("midi_input_port_%d",i), encoded);
    SETTINGS_write_bool(talloc_format("midi_input_port_%d_is_keyboard",i), port._is_keyboard);
  }
}

static void editor_midi_input_callback(const symbol_t *port_name, const radium::MidiMessage &message, void *arg, bool is_keyboard, bool is_mcu)
{
	if (message._sysex_msg!=NULL)
		return;

	if (is_mcu)
	{
		MCU_InputMessageHasBeenReceived(
			port_name->name,
			MIDI_msg_byte1(message._msg),
			MIDI_msg_byte2(message._msg),
			MIDI_msg_byte3(message._msg)
		);
		return;
	}

	MIDI_editor_and_midi_learn_InputMessageHasBeenReceived(
		port_name,
		MIDI_msg_byte1(message._msg),
		MIDI_msg_byte2(message._msg),
		MIDI_msg_byte3(message._msg),
		is_keyboard
	);
}

static bool try_open_editor_input_port(EditorInputPort &port){
  R_ASSERT_RETURN_IF_FALSE2(port._port==NULL, true);

  radium::MidiInputPort *midi_port = MIDIPORT_open_input(port._port_name->name, editor_midi_input_callback, NULL, false, port._is_keyboard, port._is_mcu);

  if (midi_port==NULL)
    return false;

  R_ASSERT_NON_RELEASE(midi_port->_port_name==port._port_name);

  port._port = midi_port;

  if (port._is_mcu)
    MCU_add_port(port._port_name->name);

  return true;
}

bool MIDI_has_editor_input_port(const char *name){
  return find_editor_input_port_pos(name) >= 0;
}

bool MIDI_editor_input_port_is_open(const char *name){
  R_ASSERT(THREADING_is_main_thread());

  int pos = find_editor_input_port_pos(name);

  return pos >= 0 && g_editor_inports.at(pos)._port != NULL;
}

bool MIDI_editor_input_port_try_open(const char *name){
  R_ASSERT(THREADING_is_main_thread());

  int pos = find_editor_input_port_pos(name);
  if (pos < 0)
    return false;

  EditorInputPort &port = g_editor_inports.at_ref(pos);

  if (port._port != NULL)
    return true;

  return try_open_editor_input_port(port);
}

static bool add_editor_input_port(const char *name, bool is_keyboard, bool is_mcu){
  if (MIDI_has_editor_input_port(name)){
    R_ASSERT_NON_RELEASE(false);
    return false;
  }

  radium::MidiInputPort *port = MIDIPORT_open_input(name, editor_midi_input_callback, NULL, true, is_keyboard, is_mcu);

  if (port==NULL)
    return false;

  EditorInputPort editor_port = {port->_port_name, is_keyboard, is_mcu, port};

  g_editor_inports.push_back(editor_port);

  if (is_mcu)
    MCU_add_port(name);

  return true;
}

void MIDI_add_editor_input_port(const char *name)
{
	if (add_editor_input_port(name, true, false))
	{
		update_editor_ports_config_settings();
		PREFERENCES_update();
	}
}

bool MIDI_add_editor_input_port_with_flags(const char *name, bool is_keyboard, bool is_mcu)
{
	if (MIDI_has_editor_input_port(name))
	{
		MIDI_set_editor_input_port_is_mcu(name, is_mcu);
		return true;
	}

	if (add_editor_input_port(name, is_keyboard, is_mcu) == false)
		return false;

	update_editor_ports_config_settings();
	return true;
}

void MIDI_remove_editor_input_port(const char *name){
  int pos = find_editor_input_port_pos(name);

  if (pos < 0) {
    R_ASSERT(false);
    return;
  }

  EditorInputPort &port = g_editor_inports.at_ref(pos);

  if (port._is_mcu)
    MCU_remove_port(name);

  if (port._port != NULL)
    MIDIPORT_close_input(port._port);

  g_editor_inports.remove_pos(pos);

  update_editor_ports_config_settings();
}

bool MIDI_assign_editor_input_port(const char *old_name, const char *new_name){
  R_ASSERT(THREADING_is_main_thread());

  int old_pos = find_editor_input_port_pos(old_name);
  if (old_pos < 0)
    return false;

  const symbol_t *new_port_name = MIDI_OS_get_port_name(new_name);

  int existing_pos = find_editor_input_port_pos(new_port_name->name);
  if (existing_pos == old_pos)
    return MIDI_editor_input_port_try_open(old_name);

  if (existing_pos >= 0)
    return false;

  EditorInputPort &old_port = g_editor_inports.at_ref(old_pos);

  radium::MidiInputPort *new_midi_port = MIDIPORT_open_input(new_name, editor_midi_input_callback, NULL, false, old_port._is_keyboard, old_port._is_mcu);

  if (new_midi_port==NULL)
    return false;

  if (old_port._port != NULL)
    MIDIPORT_close_input(old_port._port);

  if (old_port._is_mcu) {
    MCU_remove_port(old_name);
    MCU_add_port(new_name);
  }

  old_port._port_name = new_port_name;
  old_port._port = new_midi_port;

  update_editor_ports_config_settings();
  PREFERENCES_update();

  return true;
}

const char **MIDIPORT_get_editor_input_ports(int *retsize){
  
  const char **ret = (const char**)talloc(sizeof(const char*)*g_editor_inports.size());
  int i = 0;
  for(int pos=0;pos<g_editor_inports.size();pos++)
    ret[i++] = g_editor_inports.at(pos)._port_name->name;

  R_ASSERT(i==g_editor_inports.size());
  
  *retsize = i;
  
  return ret;
}

bool MIDI_editor_input_port_is_keyboard(const char *name){
  R_ASSERT(THREADING_is_main_thread());

  int pos = find_editor_input_port_pos(name);

  if (pos >= 0)
    return g_editor_inports.at(pos)._is_keyboard;

  R_ASSERT_NON_RELEASE(false);
  return true;
}

void MIDI_set_editor_input_port_is_keyboard(const char *name, bool is_keyboard){
  R_ASSERT(THREADING_is_main_thread());

  int pos = find_editor_input_port_pos(name);

  if (pos >= 0) {
    EditorInputPort &port = g_editor_inports.at_ref(pos);

    port._is_keyboard = is_keyboard;

    if (port._port != NULL)
      ATOMIC_SET(port._port->_is_keyboard, is_keyboard);

    update_editor_ports_config_settings();
    return;
  }

  R_ASSERT_NON_RELEASE(false);
}

bool MIDI_editor_input_port_is_mcu(const char *name)
{
	R_ASSERT(THREADING_is_main_thread());

	int pos = find_editor_input_port_pos(name);

	if (pos >= 0)
		return g_editor_inports.at(pos)._is_mcu;

	R_ASSERT_NON_RELEASE(false);
	return false;
}

void MIDI_set_editor_input_port_is_mcu(const char *name, bool is_mcu)
{
	R_ASSERT(THREADING_is_main_thread());

	int pos = find_editor_input_port_pos(name);

	if (pos >= 0)
	{
		EditorInputPort &port = g_editor_inports.at_ref(pos);

		if (port._is_mcu == is_mcu)
			return;

		port._is_mcu = is_mcu;

		if (port._port != NULL)
			ATOMIC_SET(port._port->_is_mcu, is_mcu);

		update_editor_ports_config_settings();

		if (port._port != NULL)
		{
			if (is_mcu)
				MCU_add_port(name);
			else
				MCU_remove_port(name);
		}

		return;
	}

	R_ASSERT_NON_RELEASE(false);
}



static void check_editor_input_port_availability(EditorInputPort &port)
{
  if (port._port == NULL){
    try_open_editor_input_port(port);
    return;
  }

  auto iter = g_midi_input_port_os_holder.find(port._port_name);

  if (iter != g_midi_input_port_os_holder.end() && iter->_os_port != NULL && MIDI_OS_is_input_port_still_available(iter->_os_port))
    return;

  // The device disappeared. Close the editor port so that it shows up as
  // "(not connected)" in the preferences, and keep the saved name. If the
  // device was replaced instead of removed, try to reconnect immediately.
  MIDIPORT_close_input(port._port);
  port._port = NULL;

  try_open_editor_input_port(port);
}

void MIDI_check_editor_input_ports_availability(void)
{
  R_ASSERT(THREADING_is_main_thread());

  if (g_has_shut_down)
    return;

  bool preferences_must_be_updated = false;

  for(int i = 0 ; i < g_editor_inports.size() ; i++){
    EditorInputPort &port = g_editor_inports.at_ref(i);
    const bool was_open = port._port != NULL;

    check_editor_input_port_availability(port);

    if (was_open != (port._port != NULL))
      preferences_must_be_updated = true;
  }

  if (preferences_must_be_updated)
    PREFERENCES_update();
}

static void editor_input_devices_have_changed(void)
{
  if (!ATOMIC_COMPARE_AND_SET_BOOL(g_check_editor_input_ports_is_scheduled, false, true))
    return;

  THREADING_run_on_main_thread_async([]{
      ATOMIC_SET(g_check_editor_input_ports_is_scheduled, false);
      MIDI_check_editor_input_ports_availability();
    });
}



/*****************************************************/
/**************** INIT / SHUTDOWN ********************/
/*****************************************************/

void MIDIPORT_init(void){
  static bool s_has_inited = false;

  if (s_has_inited)
    return;
  else
    s_has_inited = true;

  int num_inports = SETTINGS_read_int("midi_num_inports",0);
  for(int i = 0 ; i < num_inports ; i++){
    const char *encoded_name = SETTINGS_read_string(talloc_format("midi_input_port_%d",i),NULL);
    if(encoded_name!=NULL){
      char decoded_name[1024];
      MIDI_decode_port_name(encoded_name, decoded_name, sizeof(decoded_name));

      bool is_keyboard = SETTINGS_read_bool(talloc_format("midi_input_port_%d_is_keyboard",i), true);

      // Whether a port is an MCU port is not stored: the MCU unit list in the
      // preferences is the configuration, and MCU_apply_saved_units() below
      // flags the ports that are in it.
      bool is_mcu = false;

      const symbol_t *port_name = MIDI_OS_get_port_name(decoded_name);

      if (find_editor_input_port_pos(port_name->name) >= 0){
        R_ASSERT_NON_RELEASE(false);
        continue;
      }

      EditorInputPort port = {port_name, is_keyboard, is_mcu, NULL};

      g_editor_inports.push_back(port);
    }
  }

  // Remove settings from older versions. Whether a port is an MCU port is now
  // derived from the MCU unit list, not stored per MIDI port.
  for(int i = 0 ; i < num_inports ; i++){
    char key[64];
    snprintf(key, sizeof(key), "midi_input_port_%d_is_mcu", i);

    if (SETTINGS_has_key(key))
      SETTINGS_remove(key);
  }

  // Open the ports that are currently available. Ports that are not available
  // are kept in the configuration, but are not opened. In particular, we must
  // not create a new virtual port with the saved name if the hardware is
  // missing.
  for(int i = 0 ; i < g_editor_inports.size() ; i++)
    try_open_editor_input_port(g_editor_inports.at_ref(i));

  // Reconnect saved ports when their devices become available later, and close
  // them again if a device disappears while it is in use.
  MIDI_OS_start_monitoring_input_devices(editor_input_devices_have_changed);

  // Close the small window between opening the saved ports above and starting
  // the device monitor.
  MIDI_check_editor_input_ports_availability();

  // The MCU preferences are authoritative for which ports are MCU ports.
  MCU_apply_saved_units();
}

void MIDIPORT_shut_down(void){
  g_has_shut_down = true;
  MIDI_OS_stop_monitoring_input_devices();

  while(g_input_ports.size() > 0)
    MIDIPORT_close_input(g_input_ports.at_ref(0));
      
  R_ASSERT_NON_RELEASE(g_input_ports.size()==0);

  while(g_output_ports.size() > 0)
    MIDIPORT_close_output(g_output_ports.values().first());

  R_ASSERT_NON_RELEASE(g_output_ports.size()==0);

  for(int i = 0 ; i < g_editor_inports.size() ; i++)
    g_editor_inports.at_ref(i)._port = NULL;
}
  
