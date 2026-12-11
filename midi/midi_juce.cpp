/* Copyright 2016 Kjetil S. Matheussen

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


/* This file is #include-d from ../audio/Juce_plugins.cpp */
//
// Note that compilation settings are a bit different here. FOR_LINUX/etc. are not defined, etc. */


#include "../common/Mutex.hpp"


#include "midi_ports_proc.h"

#include "OS_midi_proc.h"



namespace radium{
  
struct MidiOutputPortOs{
  std::unique_ptr<juce::MidiOutput> _midi_out;
};

  
struct MidiInputPortOs : juce::MidiInputCallback{
  std::unique_ptr<juce::MidiInput> _midi_input;
  const symbol_t *_port_name;
  bool _is_virtual = false;
    
  MidiInputPortOs(const symbol_t *port_name)
    : _port_name(port_name)
  {}

  ~MidiInputPortOs(){
    if (_midi_input.get()!=NULL)
      _midi_input->stop();
    
    printf("_________________Deleted \"%s\"\n", _port_name->name);
    //getchar();
  }
    
  void handleIncomingMidiMessage(juce::MidiInput *source,
                                 const juce::MidiMessage &message 
                                 )
    override
  {

#if !defined(RELEASE)
    // This thread is shared between MIDI message delivery and ALSA sequencer
    // housekeeping (port announcements etc.). The housekeeping posts
    // AsyncUpdater messages to the JUCE message queue, which allocates memory
    // in JUCE. Mark the thread as RT only while executing Radium's MIDI
    // callback, so those JUCE-internal allocations are not reported as RT
    // allocations by the ASAN malloc/free hooks in Qt_Main.cpp.
    const enum R_thread_is_RT thread_is_RT_before = g_t_current_thread_is_RT;
    g_t_current_thread_is_RT = R_IS_RT;

    struct RestoreThreadIsRT{
      enum R_thread_is_RT thread_is_RT_before;
      ~RestoreThreadIsRT(){
        g_t_current_thread_is_RT = thread_is_RT_before;
      }
    } restore_thread_is_RT = {thread_is_RT_before};

    (void)restore_thread_is_RT;
#endif
    
    /*
      int64_t message_ms = message.timeStamp;
      int64_t now_ms = Time::getMillisecondCounter();
    */

    const juce::uint8* raw = message.getRawData();
    int length = message.getRawDataSize();

    if(length < 1)
      return;
      
    // Check for sysEx before checking the length. A sysEx can be as short as
    // two bytes (0xf0 0xf7), and radium::MidiMessage only has a special
    // constructor for sysEx, not for short messages starting with 0xf0.
    if(raw[0]==0xf0){

      // juce::MidiDataConcatenator only calls us for complete sysEx messages.
      if(length < 2 || raw[length-1] != 0xf7){
        R_ASSERT_NON_RELEASE(false);
        return;
      }

#if !defined(RELEASE)
      printf("Received MIDI sysex. Name: \"%s\". Length: %d:", _port_name->name, length);
      for(int i=0;i<length;i++)
        printf(" %x", raw[i]);
      printf("\n");
#endif

      // juce::MidiMessage stores messages that are not larger than
      // sizeof(RT_Mem<uint8>*) bytes inline in the MidiMessage object, and
      // getRT_Mem() returns NULL for those. Copy the data into an RT_Mem
      // buffer of our own in that case.
      RT_Mem<uint8_t> *sysex_data = message.getRT_Mem();
      RT_Mem<uint8_t> *allocated_sysex_data = NULL;

      if (sysex_data==NULL){
        allocated_sysex_data = RT_alloc<uint8_t>(length, "MidiInputPortOs::handleIncomingMidiMessage");
        memcpy(RT_data(allocated_sysex_data), raw, length);
        sysex_data = allocated_sysex_data;
      }

      {
        radium::MidiMessage message2(sysex_data, length);

        // message2 has made its own reference to the data.
        if (allocated_sysex_data!=NULL)
          RT_free(allocated_sysex_data, "MidiInputPortOs::handleIncomingMidiMessage");

        MIDI_InputMessageHasBeenReceived(_port_name, message2);
      }

    } else if(length==1)
      MIDI_InputMessageHasBeenReceived(_port_name, radium::MidiMessage(raw[0],0,0));
    else if(length==2)
      MIDI_InputMessageHasBeenReceived(_port_name, radium::MidiMessage(raw[0],raw[1],0));
    else if(length==3)
      MIDI_InputMessageHasBeenReceived(_port_name, radium::MidiMessage(raw[0],raw[1],raw[2]));
    else{
#if !defined(RELEASE)
      printf("Received MIDI message > 3. Name: \"%s\". Length: %d:", _port_name->name, length);
      for(int i=0;i<length;i++)
        printf(" %x", raw[i]);
      printf("\n");
#endif
      radium::MidiMessage message2(message.getRT_Mem(), length);
      MIDI_InputMessageHasBeenReceived(_port_name, message2);
    }
      
    //printf("got message to %s (%d %d %d)\n",(const char*)midi_input->getName().toUTF8(),(int)raw[0],(int)raw[1],(int)raw[2]);
  }
};
  
}



int MIDI_msg_len(uint32_t msg){

  int byte1 = MIDI_msg_byte1(msg);
  
  R_ASSERT(byte1!=0xf0);
  R_ASSERT(byte1!=0xf7);
  
  if (byte1<0x80 || byte1>0xff){
    RT_message("Illegal msg: %x",msg);
    return 0;
  }
  
  return juce::MidiMessage::getMessageLengthFromFirstByte(byte1);
}


static void send_message(radium::MidiOutputPortOs *port,
                         const juce::MidiMessage &message,
                         radium::AbstractMutex *mutex
                         )
{
#if 0
  if(true || time<0)
    printf("got midi. time: %f. startup_time: %f, jack time: %f. %x/%x/%x (%d/%d/%d)\n",
           ((double)time/(double)pc->pfreq),(float)startup_time,(float)RtMidiOut::getCurrentTime(myport->midiout->getCurrentApi()),
           cc,data1,data2,cc,data1,data2
           );
#endif

  juce::MidiOutput *output = port->_midi_out.get();

  if (output==NULL){// I.e. the "dummy" driver. (necessary on windows)
#if !defined(FOR_WINDOWS)
    R_ASSERT_NON_RELEASE(false);
#endif
    return;
  }

  
  //printf("current time: %f\n",(float)RtMidiOut::getCurrentTime(myport->midiout->getCurrentApi()));

  //printf("got midi: %x,%x,%x at time %f (rtmidi_time: %f) (current_time: %f)\n",cc,data1,data2,(float)time/(double)PFREQ,rtmidi_time,(float)RtMidiOut::getCurrentTime(midiout->getCurrentApi()));

  if (mutex != NULL)
    mutex->lock();
  
  output->sendMessageNow(message);

  if (mutex != NULL)
    mutex->unlock();
}

void MIDI_OS_sendMessage(radium::MidiOutputPortOs *port,
                         int cc,
                         int data1,
                         int data2
                         )
{
  int len = juce::MidiMessage::getMessageLengthFromFirstByte(cc);

  /*
  {
    radium::MidiOutputPortOs *myport = static_cast<radium::MidiOutputPortOs*>(port);
    printf("Sending to %s. len: %d, (%d %d %d)\n",port==NULL?"Null":strdup(myport->midiout->getName().toUTF8()), len, cc, data1, data2);
  }
  */
  
  if(len==0){
    R_ASSERT_NON_RELEASE(false);
    return;
  }

  if(port==NULL){
    R_ASSERT_NON_RELEASE(false);
    return;
  }

  if(len==1)
    send_message(port, juce::MidiMessage(cc), NULL);
  else if(len==2)
    send_message(port, juce::MidiMessage(cc, data1), NULL);
  else
    send_message(port, juce::MidiMessage(cc, data1, data2), NULL);
}

void MIDI_OS_sendMessage(radium::MidiOutputPortOs *port,
                         int len,
                         uint8_t *data,
                         radium::AbstractMutex *mutex)
{
  R_ASSERT_NON_RELEASE(!PLAYER_current_thread_has_lock());

#if !defined(RELEASE)
      printf("Sending MIDI message > 3. Length: %d:", len);
      for(int i=0;i<len;i++)
        printf(" %x", data[i]);
      printf("\n");
#endif

  send_message(port, juce::MidiMessage(data, len), mutex);
}
  
static const char** string_array_to_char_array(const juce::StringArray &devices, int *retsize){
  *retsize = devices.size();
  
  const char **ret = (const char**)talloc(sizeof(const char*)*devices.size());
  
  for(int i=0 ; i < devices.size() ; i++)
    ret[i] = talloc_strdup(devices[i].toUTF8());

  return ret;
}

// On Linux, JUCE's ALSA backend also lists the ports Radium has created
// itself for its MIDI inputs and outputs. They are named "Radium: <port>"
// (the ALSA client is named "Radium"), and are not real MIDI devices the
// user should connect an instrument to. They also duplicate the hardware
// port names, so filter them out.
static bool is_radium_port_name(const juce::String &name)
{
#if defined(FOR_LINUX)
	return name.startsWith("Radium: ");
#else
	(void)name;
	return false;
#endif
}

static juce::StringArray remove_radium_port_names(const juce::StringArray &devices)
{
	juce::StringArray ret;

	for(int i=0;i<devices.size();i++)
		if (!is_radium_port_name(devices[i]))
			ret.add(devices[i]);

	return ret;
}

const char **MIDI_OS_getInputPortNames(int *retsize){ // returns all ports that's possible to connect to (whether we are connected or not)
  juce::StringArray devices = remove_radium_port_names(juce::MidiInput::getDevices());
  return string_array_to_char_array(devices, retsize);
}


const char **MIDI_OS_getOutputPortNames(int *retsize){ // returns all ports that's possible to connect to (whether we are connected or not)
  juce::StringArray devices = remove_radium_port_names(juce::MidiOutput::getDevices());
  return string_array_to_char_array(devices, retsize);
}

const char *MIDI_OS_getDefaultOutputPort(void){
  juce::StringArray devices = remove_radium_port_names(juce::MidiOutput::getDevices());
  if (devices.size()==0)
    return NULL;

  int device_id = juce::MidiOutput::getDefaultDeviceIndex();
  if (device_id < 0 || device_id >= devices.size())
    device_id = 0;
  
  return talloc_strdup(devices[device_id].toUTF8());
}

const symbol_t *MIDI_OS_get_port_name(const char *name_c){
  juce::String name(name_c);

#if defined(FOR_LINUX)
  if (name.startsWith("Radium: "))
    name = name.substring(juce::String("Radium: ").length());
#endif

  return get_symbol(name.toUTF8());
}

bool MIDI_OS_is_own_port_name(const char *name){
#if defined(FOR_LINUX)
  // The name of Radium's ALSA client is "Radium", so ALSA presents the
  // virtual ports Radium creates itself as "Radium: <port name>".
  return !strncmp(name, "Radium: ", 8);
#else
  (void)name;
  return false;
#endif
}

// Also matches JUCE names whose stored representation has had a
// "Radium: " prefix removed by MIDI_OS_get_port_name.
static int find_device_id(const juce::StringArray &devices, const juce::String &name){
  int device_id = devices.indexOf(name);

  if (device_id >= 0)
    return device_id;

  for(int i = 0 ; i < devices.size() ; i++)
    if (name == MIDI_OS_get_port_name(devices[i].toUTF8())->name)
      return i;

  return -1;
}
                                        
radium::MidiOutputPortOs *MIDI_OS_create_output_port(const symbol_t *port_name, bool create_new_if_not_existing){

  juce::String name(port_name->name);

  juce::StringArray devices = juce::MidiOutput::getDevices();

  int device_id = devices.indexOf(name);

  /*
  for(int i=0;i<devices.size();i++){
    printf("AIAIAIAI. %d: %s (%d: %s)\n", i, talloc_strdup(devices[i].toUTF8()), device_id, name_c);
  }
  */

  if (device_id == -1 && !create_new_if_not_existing)
    return NULL;


  radium::MidiOutputPortOs *ret = new radium::MidiOutputPortOs;
  

  if (device_id>=0)
    //ret->_midi_out = juce::MidiOutput::openDevice(name);
    ret->_midi_out = juce::MidiOutput::openDevice(device_id);

#if !JUCE_WINDOWS
  else if (create_new_if_not_existing)
    ret->_midi_out = juce::MidiOutput::createNewDevice(name);
#endif

  if (ret->_midi_out.get()==NULL){
    
    if (create_new_if_not_existing)
      GFX_Message(NULL, "Error. Unable to open MIDI output device %s.\n", (const char*)name.toUTF8());
    
  }

  printf("midi output device opened. name: %s, device id: %d\n",(const char*)name.toUTF8(), device_id);

  return ret;
}

radium::MidiInputPortOs *MIDI_OS_create_input_port(const symbol_t *port_name, bool create_new_if_not_existing){
  juce::String name(port_name->name);
  
  juce::StringArray devices = juce::MidiInput::getDevices();

  int device_id = find_device_id(devices, name);

  if (device_id==-1 && !create_new_if_not_existing)
    return NULL;

  /*
  for(int i=0;i<devices.size();i++){
    printf("%d: -%s- (%d: -%s- -%s-)\n", i, talloc_strdup(devices[i].toUTF8()), device_id, name_c, talloc_strdup(name.toUTF8()));
  }
  */
  
  radium::MidiInputPortOs *midi_input_callback = new radium::MidiInputPortOs(port_name);

  bool is_virtual = false;

  if (device_id>=0)
    midi_input_callback->_midi_input = juce::MidiInput::openDevice(device_id, midi_input_callback);
  
#if !JUCE_WINDOWS
  else if (create_new_if_not_existing) {
    midi_input_callback->_midi_input = juce::MidiInput::createNewDevice(name, midi_input_callback);
    is_virtual = true;
  }
#endif
  
  if (midi_input_callback->_midi_input.get()==NULL){
    
    if (create_new_if_not_existing)
      GFX_Message(NULL, "Error. Unable to open MIDI input device %s.\n", (const char*)name.toUTF8());

    delete midi_input_callback;
    return NULL;

  }

  midi_input_callback->_is_virtual = is_virtual;

  midi_input_callback->_midi_input->start();

  return midi_input_callback;
}

void MIDI_OS_delete_input_port(radium::MidiInputPortOs *port){
  delete port;
}

void MIDI_OS_delete_output_port(radium::MidiOutputPortOs *port){
  delete port;
}

bool MIDI_OS_is_input_port_still_available(radium::MidiInputPortOs *port)
{
  if (port == NULL || port->_midi_input.get() == NULL)
    return false;

  if (port->_is_virtual)
    return true;

  const juce::String identifier = port->_midi_input->getIdentifier();

  for (const juce::MidiDeviceInfo &device : juce::MidiInput::getAvailableDevices())
    if (device.identifier == identifier)
      return true;

  return false;
}

namespace{
  juce::MidiDeviceListConnection *g_input_device_list_connection = NULL;

  void *create_input_device_list_connection(void *arg)
  {
    MIDI_OS_input_device_change_callback_t callback = *(MIDI_OS_input_device_change_callback_t*)arg;

    // JUCE invokes the callback on the message thread. The connection must also
    // be created and destroyed there.
    g_input_device_list_connection = new juce::MidiDeviceListConnection(
        juce::MidiDeviceListConnection::make([callback](){
            callback();
          }));

    return NULL;
  }

  void *delete_input_device_list_connection(void *arg)
  {
    delete static_cast<juce::MidiDeviceListConnection*>(arg);
    return NULL;
  }
}

void MIDI_OS_start_monitoring_input_devices(MIDI_OS_input_device_change_callback_t callback)
{
  if (g_input_device_list_connection != NULL)
    return;

  juce::MessageManager *message_manager = juce::MessageManager::getInstanceWithoutCreating();
  if (message_manager == NULL)
    return;

  if (message_manager->isThisTheMessageThread())
    create_input_device_list_connection(&callback);
  else
    message_manager->callFunctionOnMessageThread(create_input_device_list_connection, &callback);
}

void MIDI_OS_stop_monitoring_input_devices(void)
{
  juce::MidiDeviceListConnection *connection = g_input_device_list_connection;

  if (connection == NULL)
    return;

  g_input_device_list_connection = NULL;

  juce::MessageManager *message_manager = juce::MessageManager::getInstanceWithoutCreating();
  if (message_manager == NULL)
    return;

  if (message_manager->isThisTheMessageThread())
    delete_input_device_list_connection(connection);
  else
    message_manager->callFunctionOnMessageThread(delete_input_device_list_connection, connection);
}

