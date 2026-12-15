
#if defined(__GNUC__) && !defined(__clang__)
#  include "../Qt/Qt_precompiled.hpp"
#endif

#include <stdlib.h>

#include <QHash>
#include <QVector>
#include <QString>

#include "nsmtracker.h"
#include "TimeData.hpp"
#include "FX.hpp"
#include "disk.h"
#include "disk_save_proc.h"
#include "disk_load_proc.h"
#include "disk_wblock_proc.h"
#include "disk_block_proc.h"
#include "disk_wtrack_proc.h"
#include "disk_track_proc.h"
#include "patch_proc.h"
#include "instruments_proc.h"
#include "hashmap_proc.h"
#include "OS_settings_proc.h"
#include "OS_disk_proc.h"
#include "placement_proc.h"
#include "tempos_proc.h"
#include "LPB_proc.h"
#include "block_insert_proc.h"
#include "undo.h"
#include "undo_block_insertdelete_proc.h"
#include "undo_tracks_proc.h"
#include "OS_Bs_edit_proc.h"
#include "visual_proc.h"
#include "player_pause_proc.h"
#include "wblocks_proc.h"
#include "track_insert_proc.h"
#include "clipboard_track_paste_proc.h"

#include "../config/config.h"

#include "../OpenGL/Widget_proc.h"

#include "../audio/Mixer_proc.h"
#include "../audio/SoundPlugin.h"
#include "../audio/SoundPlugin_proc.h"
#include "../audio/audio_instrument_proc.h"
#include "../mixergui/QM_MixerWidget.h"

#include "../api/api_proc.h"

#include "disk_saveload_blocktrack_proc.h"


static void add_track_patches(vector_t *v, const struct Tracks *track){
  if (track->patch != NULL && !VECTOR_is_in_vector(v, track->patch))
    VECTOR_push_back(v, track->patch);
  
  VECTOR_FOR_EACH(struct FXs *, fxs, &track->fxs){
    struct FX *fx = fxs->fx;
    if (fx->patch != NULL && !VECTOR_is_in_vector(v, fx->patch))
      VECTOR_push_back(v, fx->patch);
  }END_VECTOR_FOR_EACH;
}

static void save_block_patches(const struct Blocks *block){
  vector_t v = {};

  const struct Tracks *track = block->tracks;
  while(track!=NULL){
    add_track_patches(&v, track);
    track = NextTrack(track);
  }

  // Block files should be self-contained, so embed samples in them.
  bool org_embed_samples = g_embed_samples;
  g_embed_samples = true;
  {
    hash_t *state = PATCHES_get_state(&v, true);
    HASH_put_int(state, "main_bpm", root->tempo);
    HASH_put_int(state, "main_lpb", root->lpb);
    HASH_save(state, dc.file);
  }
  g_embed_samples = org_embed_samples;
}

static void save_track_patches(const struct Tracks *track){
  vector_t v = {};

  add_track_patches(&v, track);

  // Track files should be self-contained, so embed samples in them.
  bool org_embed_samples = g_embed_samples;
  g_embed_samples = true;
  {
    hash_t *state = PATCHES_get_state(&v, true);
    HASH_save(state, dc.file);
  }
  g_embed_samples = org_embed_samples;
}

static bool parse_permanent_patch_string(const char *permanent_patch, bool *is_main, int *bus_num){
  if (permanent_patch==NULL)
    return false;

  if (!strcmp(permanent_patch, "main")){
    *is_main = true;
    *bus_num = -1;
    return true;
  }

  if (!strncmp(permanent_patch, "bus", 3)){
    char *endptr = NULL;
    long busnum = strtol(permanent_patch+3, &endptr, 10);
    if (endptr != NULL && *endptr == '\0' && busnum >= 1 && busnum <= 5){
      *is_main = false;
      *bus_num = (int)busnum-1;
      return true;
    }
  }

  return false;
}

static bool get_bus_num_from_audio_state(hash_t *audio_state, int *bus_num){
  R_ASSERT_RETURN_IF_FALSE2(audio_state!=NULL, false);

  if (!HASH_has_key(audio_state, "type_name") || !HASH_has_key(audio_state, "name"))
    return false;

  const char *type_name = HASH_get_chars(audio_state, "type_name");
  const char *name = HASH_get_chars(audio_state, "name");

  if (type_name==NULL || name==NULL)
    return false;

  if (strcmp(type_name, "Bus"))
    return false;

  if (strncmp(name, "Bus ", 4))
    return false;

  char *endptr = NULL;
  long busnum = strtol(name+4, &endptr, 10);
  if (endptr==NULL || *endptr!='\0' || busnum < 1 || busnum > 5)
    return false;

  *bus_num = (int)busnum-1;
  return true;
}

// Bus UUIDs from historical versions of bin/sounds/new_song.rad. This makes it
// possible to identify the permanent buses in old block files that were saved
// before we started storing "permanent_patch" in the patch state.
static bool get_known_permanent_patch_from_uuid(const char *uuid, bool *is_main, int *bus_num){
  static const struct{
    const char *uuid;
    const char *permanent_patch;
  } known[] = {
    {"{a65441b8-45e2-48a7-844d-93e197d49117}", "bus1"},
    {"{6e321e8f-65a3-4a44-90c3-35abe24c3948}", "bus2"},
    {"{eafa13f7-6745-4b3a-a33e-91882051a949}", "bus3"},
    {"{72933815-9ebf-4753-b47d-6b4c29a0b2b7}", "bus4"},
    {"{23f8afa8-84ad-4cdf-a9c0-b72bdb724d47}", "bus5"},
    {"{f70ba9bf-0a04-40aa-9ad1-eb7d2b053506}", "main"}, // Old "Main Pipe"
    {"{aedefc9f-5f25-4601-8699-afadd9fc3d0a}", "main"}, // New "Main Bus"
  };

  if (uuid==NULL)
    return false;

  for(size_t i=0 ; i < sizeof(known)/sizeof(known[0]) ; i++)
    if (!strcmp(uuid, known[i].uuid))
      return parse_permanent_patch_string(known[i].permanent_patch, is_main, bus_num);

  return false;
}

static bool get_permanent_patch_info(hash_t *patch_state, instrument_t old_id, bool *is_main, int *bus_num){
  if (HASH_has_key(patch_state, "permanent_patch"))
    if (parse_permanent_patch_string(HASH_get_chars(patch_state, "permanent_patch"), is_main, bus_num))
      return true;

  // Patch id 0 is always the main output, also in old block files.
  if (old_id.id==0){
    *is_main = true;
    *bus_num = -1;
    return true;
  }

  if (HASH_has_key(patch_state, "uuid"))
    if (get_known_permanent_patch_from_uuid(HASH_get_chars(patch_state, "uuid"), is_main, bus_num))
      return true;

  // Old block files might not have a known UUID, but the plugin type name is
  // stable and cannot be edited by the user.
  if (HASH_has_key(patch_state, "audio"))
    if (get_bus_num_from_audio_state(HASH_get_hash(patch_state, "audio"), bus_num)){
      *is_main = false;
      return true;
    }

  return false;
}

static struct Patch *get_current_permanent_patch(bool is_main, int bus_num){
  if (is_main)
    return get_main_pipe_patch();

  R_ASSERT_RETURN_IF_FALSE2(bus_num >= 0 && bus_num < 5, NULL);

  return MIXER_get_bus(bus_num);
}

static bool patch_state_is_midi(hash_t *patch_state){
  if (!HASH_has_key(patch_state, "instrument"))
    return false;

  const char *instrument = HASH_get_chars(patch_state, "instrument");
  return instrument != NULL && !strcmp(instrument, "MIDI");
}

static bool audio_plugin_states_are_equal(hash_t *saved_audio, hash_t *current_audio){
  hash_t *saved_plugin = HASH_get_hash(saved_audio, "plugin_state");
  hash_t *current_plugin = HASH_get_hash(current_audio, "plugin_state");

  if (saved_plugin == NULL || current_plugin == NULL)
    return false;

  const char *saved_audiofile = HASH_get_chars(saved_plugin, "audiofile");

  if (saved_audiofile==NULL || !HASH_has_key(current_plugin, "filename"))
    return false;

  filepath_t current_filename = HASH_get_filepath(current_plugin, "filename");
  const char *current_audiofile = DISK_file_to_base64(current_filename);

  if (current_audiofile == NULL || strcmp(saved_audiofile, current_audiofile))
    return false;

  hash_t *saved_plugin_copy = HASH_copy(saved_plugin);
  hash_t *current_plugin_copy = HASH_copy(current_plugin);

  HASH_remove(saved_plugin_copy, "audiofile");
  HASH_remove(saved_plugin_copy, "filename");
  HASH_remove(current_plugin_copy, "filename");

  return HASH_equal(saved_plugin_copy, current_plugin_copy);
}

static bool patch_state_settings_are_equal(hash_t *saved_state, struct Patch *existing_patch){
  hash_t *saved = HASH_copy(saved_state);
  hash_t *current = PATCH_get_state(existing_patch);

  if (current == NULL)
    return false;

  // The id, UUID, and name_is_edited flag are identifiers/metadata, not
  // instrument settings.
  HASH_remove(saved, "id");
  HASH_remove(saved, "uuid");
  HASH_remove(saved, "permanent_patch");
  HASH_remove(saved, "name_is_edited");

  HASH_remove(current, "id");
  HASH_remove(current, "uuid");
  HASH_remove(current, "permanent_patch");
  HASH_remove(current, "name_is_edited");

  // If the block embeds the sample data, compare the actual sample bytes
  // instead of the filename. The extracted sample in the song has a different
  // filename than the sample the block was saved with.
  hash_t *saved_audio = HASH_get_hash(saved, "audio");
  hash_t *current_audio = HASH_get_hash(current, "audio");

  if (saved_audio != NULL && current_audio != NULL){
    hash_t *saved_plugin = HASH_get_hash(saved_audio, "plugin_state");

    if (saved_plugin != NULL && HASH_has_key(saved_plugin, "audiofile")){
      if (!audio_plugin_states_are_equal(saved_audio, current_audio))
        return false;

      HASH_remove(saved_audio, "plugin_state");
      HASH_remove(current_audio, "plugin_state");
    }
  }

  return HASH_equal(saved, current);
}

struct ExistingPatchMatch{
  instrument_t old_id;
  struct Patch *existing_patch;
  const char *block_name;
  const char *existing_name;
};

static bool ask_user_about_existing_patches(QVector<ExistingPatchMatch> &matches, QHash<instrument_t, bool> &use_existing){
  if (matches.isEmpty())
    return true;

  bool has_multiple_matches = matches.size() > 1;

  QString message;

  if (has_multiple_matches) {
    message = "The block contains instruments that already exist in the song, but with different settings:\n\n";

    for(const ExistingPatchMatch &match : matches)
      message += QString("- \"%1\" in block, \"%2\" in song\n")
        .arg(QString::fromUtf8(match.block_name == NULL ? "" : match.block_name),
             QString::fromUtf8(match.existing_name == NULL ? "" : match.existing_name));

    message += "\nDo you want to use the existing instruments, load the instruments from the block file, or decide for each?";

  } else {
    const ExistingPatchMatch &match = matches[0];

    message = QString("The block instrument \"%1\" already exists in the song as \"%2\", but with different settings.\n\nDo you want to use the existing instrument, or load the instrument from the block file?")
      .arg(QString::fromUtf8(match.block_name == NULL ? "" : match.block_name),
           QString::fromUtf8(match.existing_name == NULL ? "" : match.existing_name));
  }

  vector_t buttons = {};
  int use_all = VECTOR_push_back(&buttons, has_multiple_matches ? "Use existing instruments" : "Use existing instrument");
  int load_all = VECTOR_push_back(&buttons, has_multiple_matches ? "Load instruments from block" : "Load instrument from block");
  int decide_each = has_multiple_matches ? VECTOR_push_back(&buttons, "Decide for each") : -1;
  int cancel = VECTOR_push_back(&buttons, "Cancel block load");

  int selection = GFX_Message(&buttons, "%s", message.toUtf8().constData());

  if (selection < 0 || selection == cancel)
    return false;

  if (selection == use_all){
    for(const ExistingPatchMatch &match : matches)
      use_existing[match.old_id] = true;
    return true;
  }

  if (selection == load_all){
    for(const ExistingPatchMatch &match : matches)
      use_existing[match.old_id] = false;
    return true;
  }

  if (selection != decide_each)
    return false;

  for(const ExistingPatchMatch &match : matches){
    QString item_message = QString("The block instrument \"%1\" and the existing instrument \"%2\" have the same UUID, but different settings.\n\nDo you want to use the existing instrument, or load the instrument from the block file?")
      .arg(QString::fromUtf8(match.block_name == NULL ? "" : match.block_name),
           QString::fromUtf8(match.existing_name == NULL ? "" : match.existing_name));

    vector_t item_buttons = {};
    int use = VECTOR_push_back(&item_buttons, "Use existing instrument");
    int load = VECTOR_push_back(&item_buttons, "Load instrument from block");
    int item_cancel = VECTOR_push_back(&item_buttons, "Cancel block load");

    int item_selection = GFX_Message(&item_buttons, "%s", item_message.toUtf8().constData());

    if (item_selection < 0 || item_selection == item_cancel)
      return false;

    if (item_selection == use)
      use_existing[match.old_id] = true;
    else if (item_selection == load)
      use_existing[match.old_id] = false;
    else
      return false;
  }

  return true;
}

static bool find_existing_patches(hash_t *patches_state,
                                  QHash<instrument_t, struct Patch*> &existing_by_old_id,
                                  QHash<instrument_t, bool> &use_existing){
  if (patches_state==NULL)
    return true;

  QVector<ExistingPatchMatch> matches_to_ask;
  int num_patches = HASH_get_array_size(patches_state, "patch");

  for(int i=0 ; i < num_patches ; i++){
    hash_t *patch_state = HASH_get_hash_at(patches_state, "patch", i);

    if (patch_state==NULL || !HASH_has_key(patch_state, "id") || !HASH_has_key(patch_state, "uuid"))
      continue;

    instrument_t old_id = HASH_get_instrument(patch_state, "id");
    bool is_midi = patch_state_is_midi(patch_state);

    if (!is_midi){
      bool is_main = false;
      int bus_num = -1;
      if (get_permanent_patch_info(patch_state, old_id, &is_main, &bus_num))
        continue;
    }

    const char *uuid = HASH_get_chars(patch_state, "uuid");

    if (uuid==NULL || uuid[0]=='\0')
      continue;

    struct Patch *existing_patch = PATCH_get_from_uuid(uuid);

    if (existing_patch==NULL || existing_patch->patchdata==NULL)
      continue;

    if (existing_patch->instrument != (is_midi ? get_MIDI_instrument() : get_audio_instrument()))
      continue;

    existing_by_old_id[old_id] = existing_patch;

    if (patch_state_settings_are_equal(patch_state, existing_patch))
      use_existing[old_id] = true;
    else {
      ExistingPatchMatch match;
      match.old_id = old_id;
      match.existing_patch = existing_patch;
      match.block_name = HASH_has_key(patch_state, "name") ? HASH_get_chars(patch_state, "name") : "(unknown)";
      match.existing_name = existing_patch->name;
      matches_to_ask.push_back(match);
    }
  }

  return ask_user_about_existing_patches(matches_to_ask, use_existing);
}

static void create_patch_from_state(hash_t *patch_state,
                                    QHash<instrument_t, instrument_t> &patch_id_mapper,
                                    const QHash<instrument_t, struct Patch*> &existing_by_old_id,
                                    const QHash<instrument_t, bool> &use_existing){
  R_ASSERT_RETURN_IF_FALSE(patch_state!=NULL);

  if (!HASH_has_key(patch_state, "id")){
    RError("Block patch state has no id");
    return;
  }

  instrument_t old_id = HASH_get_instrument(patch_state, "id");
  bool is_midi = patch_state_is_midi(patch_state);

  if (!is_midi){
    bool is_main = false;
    int bus_num = -1;
    if (get_permanent_patch_info(patch_state, old_id, &is_main, &bus_num)){
      struct Patch *permanent_patch = get_current_permanent_patch(is_main, bus_num);
      if (permanent_patch==NULL){
        GFX_addMessage("Could not find the system instrument \"%s\" in the current song.\n", is_main ? "main output" : talloc_format("bus %d", bus_num+1));
        patch_id_mapper[old_id] = make_instrument(-1);
      } else {
        patch_id_mapper[old_id] = permanent_patch->id;
      }
      return;
    }
  }

  if (use_existing.value(old_id, false)){
    R_ASSERT_RETURN_IF_FALSE(existing_by_old_id.contains(old_id));
    patch_id_mapper[old_id] = existing_by_old_id[old_id]->id;
    return;
  }

  struct Patch *new_patch = NULL;

  if (is_midi){
    new_patch = PATCH_create_midi_from_state(patch_state);
  } else {
    new_patch = PATCH_create_audio(NULL, NULL, NULL, patch_state, false, true, 0, 0);
  }

  if (new_patch==NULL){
    const char *name = HASH_has_key(patch_state, "name") ? HASH_get_chars(patch_state, "name") : "(unknown)";
    GFX_addMessage("Could not create the instrument \"%s\" from the block file.\n", name);
    patch_id_mapper[old_id] = make_instrument(-1);
    return;
  }

  // If there was no existing instrument with this UUID, keep the UUID from
  // the block file so that loading the block again can recognize it.
  if (!existing_by_old_id.contains(old_id) && HASH_has_key(patch_state, "uuid")){
    const char *uuid = HASH_get_chars(patch_state, "uuid");
    if (uuid != NULL && uuid[0] != '\0')
      new_patch->uuid = talloc_strdup(uuid);
  }

  patch_id_mapper[old_id] = new_patch->id;

  if (is_midi){
    if (new_patch->instrument != NULL && new_patch->instrument->PP_Update != NULL)
      (*new_patch->instrument->PP_Update)(new_patch->instrument, new_patch, false, false);
  } else {
    SoundPlugin *plugin = (SoundPlugin*)new_patch->patchdata;
    if (plugin != NULL && plugin->type->is_instrument)
      connectAudioInstrumentToMainPipe(new_patch->id);
  }
}

static void create_patches_from_state(hash_t *patches_state,
                                      QHash<instrument_t, instrument_t> &patch_id_mapper,
                                      const QHash<instrument_t, struct Patch*> &existing_by_old_id,
                                      const QHash<instrument_t, bool> &use_existing){
  if (patches_state==NULL)
    return;

  int num_patches = HASH_get_array_size(patches_state, "patch");

  for(int i=0 ; i < num_patches ; i++)
    create_patch_from_state(HASH_get_hash_at(patches_state, "patch", i), patch_id_mapper, existing_by_old_id, use_existing);
}

static void remap_track_patch_ids(struct Tracks *track, const QHash<instrument_t, instrument_t> &patch_id_mapper){
  bool track_patch_is_valid = false;

  if (track->patch != NULL && track->patch->id.id != -1){
    instrument_t old_id = track->patch->id;
    if (patch_id_mapper.contains(old_id)){
      track->patch->id = patch_id_mapper[old_id];
      track_patch_is_valid = track->patch->id.id != -1;
    } else {
      track->patch->id = make_instrument(-1);
    }
  }

  if (track->patch == NULL)
    track_patch_is_valid = false;

  QVector<struct FXs*> to_remove;

  VECTOR_FOR_EACH(struct FXs *, fxs, &track->fxs){
    if (fxs->fx == NULL || fxs->fx->patch == NULL){
      to_remove.push_back(fxs);
      continue;
    }

    instrument_t old_id = fxs->fx->patch->id;

    if (old_id.id == -1){
      // Special value: use the track's instrument.
      if (!track_patch_is_valid)
        to_remove.push_back(fxs);
      continue;
    }

    if (patch_id_mapper.contains(old_id)){
      fxs->fx->patch->id = patch_id_mapper[old_id];
      if (fxs->fx->patch->id.id == -1)
        to_remove.push_back(fxs);
    } else {
      to_remove.push_back(fxs);
    }
  }END_VECTOR_FOR_EACH;

  for(struct FXs *fxs : to_remove)
    VECTOR_remove(&track->fxs, fxs);
}

static void remap_block_patch_ids(struct Blocks *block, const QHash<instrument_t, instrument_t> &patch_id_mapper){
  struct Tracks *track = block->tracks;

  while(track!=NULL){
    remap_track_patch_ids(track, patch_id_mapper);
    track = NextTrack(track);
  }
}

static bool maybe_add_main_bpm_to_imported_block(struct Blocks *block, int main_bpm){
  if (main_bpm <= 1 || main_bpm == root->tempo)
    return false;

  for(struct Tempos *tempo = block->tempos ; tempo != NULL ; tempo = NextTempo(tempo))
    if (tempo->l.p.line == 0)
      return false;

  Place place = p_Create(0,0,1);
  SetTempo(block, &place, main_bpm, LOGTYPE_HOLD);
  return true;
}

static bool maybe_add_main_lpb_to_imported_block(struct Blocks *block, int main_lpb){
  if (main_lpb <= 0 || main_lpb == root->lpb)
    return false;

  for(struct LPBs *lpb = block->lpbs ; lpb != NULL ; lpb = NextLPB(lpb))
    if (lpb->l.p.line == 0)
      return false;

  Place place = p_Create(0,0,1);
  SetLPB(block, &place, main_lpb);
  return true;
}
  

/******** Block **********************/

void SaveBlockToDisk(filepath_t filename, const struct WBlocks *wblock){
  struct Tracker_Windows *window=root->song->tracker_windows;
  
  R_ASSERT_RETURN_IF_FALSE(wblock!=NULL);

  if (isIllegalFilepath(filename))
    filename = GFX_GetSaveFileName(window,NULL,"Select filename for block to save", createIllegalFilepath(), "*.rad_block", "Block files", ".rad_block", true);

  if (isIllegalFilepath(filename))
    return;

  filepath_t org_filename = dc.filename;
  
  if (Save_Initialize(filename, "RADIUM BLOCK")==false)
	  goto exit;
  
  DC_SSF("blockdiskversion",BLOCKDISKVERSION);
  
  save_block_patches(wblock->block);
  SaveWBlock(wblock, false);
  SaveBlock(wblock->block, false);

  if( ! dc.success){
    GFX_Message2(NULL, true, "Problems writing to file.\n");
  }
  
  DISK_close_and_delete(dc.file);

exit:
  dc.filename = org_filename;
}

void LoadBlockFromDisk(filepath_t filename){
  struct Tracker_Windows *window=root->song->tracker_windows;
    
  bool success = false;
  bool have_made_undo = false;

  filepath_t org_filename = dc.filename;
  filepath_t org_filename_with_full_path = dc.filename_with_full_path;

  hash_t *patches_state = NULL;
  int main_bpm = -1;
  int main_lpb = -1;

  QHash<instrument_t, struct Patch*> existing_by_old_id;
  QHash<instrument_t, bool> use_existing;

  if (isIllegalFilepath(filename) || !wcscmp(filename.id, L""))
    filename = GFX_GetLoadFileName(window,NULL,"Select block to load", createIllegalFilepath(), "*.rad_block", "Block files", true);

  if (isIllegalFilepath(filename)){
    goto exit;
    return;
  }
    

  NInt blockpos; blockpos=window->wblock->l.num+1;
  
  if (Load_Initialize(filename, "RADIUM BLOCK")==false) {
    goto exit;
    return;
  }

  if(dc.type!=LS_VARIABLE){
    R_ASSERT(false);
    goto exit;
    return;
  }

  float block_version; block_version = DC_LoadF();
  if (block_version>BLOCKDISKVERSION+0.05){
    GFX_Message2(NULL,true,"Need a newer version of Radium to load this file. The file version is %f, while this program only supports %f.\n",block_version,BLOCKDISKVERSION);
    goto exit;
    return;
  }
    
  patches_state = HASH_load(dc.file);

  if (patches_state != NULL && HASH_has_key(patches_state, "main_bpm"))
    main_bpm = HASH_get_int(patches_state, "main_bpm");

  if (patches_state != NULL && HASH_has_key(patches_state, "main_lpb"))
    main_lpb = HASH_get_int(patches_state, "main_lpb");

  DC_Next();  
  if (dc.success==false){
    GFX_Message2(NULL,true,"Loading failed. File too short. (3)\n");
    goto exit;
    return;
  }

  if(strcmp(dc.ls,"WBLOCK")){
    GFX_Message(NULL, "Loading failed.\nExpected \"WBLOCK\", but found instead: '%s'.\nFile: '%S'\n",dc.ls,filename.id);
    DISK_close_and_delete(dc.file);
    goto exit;
    return;
  }

  struct WBlocks *wblock; wblock = LoadWBlock();
  wblock->l.num = blockpos;

  DC_Next();
  if(strcmp(dc.ls,"BLOCK")){
    GFX_Message(NULL, "Loading failed.\nExpected \"BLOCK\", but found instead: '%s'.\nFile: '%S'\n",dc.ls,filename.id);
    DISK_close_and_delete(dc.file);
    goto exit;
  }

  struct Blocks *block; block = LoadBlock();
  block->l.num = blockpos;
  
  DISK_close_and_delete(dc.file);

  if(!dc.success){
    GFX_Message2(NULL, true, "Loading failed.\n");
    goto exit;
  }
  
  printf("Got it: %p / %p\n",wblock,block);

  if (find_existing_patches(patches_state, existing_by_old_id, use_existing) == false)
    goto exit;

  {
    QHash<instrument_t, instrument_t> patch_id_mapper;

    g_is_loading = true;

    OS_set_loading_path(filename);
    UNDO_OPEN_REC();{
      create_patches_from_state(patches_state, patch_id_mapper, existing_by_old_id, use_existing);
      OS_unset_loading_path();

      remap_block_patch_ids(block, patch_id_mapper);

      ADD_UNDO(Block_Insert(blockpos));
      have_made_undo = true;

      PC_Pause();{
        wblock->block = block;
        window->curr_track = 0;

        InsertBlock_IncBlockNums(blockpos);
        ListAddElement1(&root->song->blocks,&block->l);
        ListAddElement1(&window->wblocks, &wblock->l);

        DLoadBlocks(root, block, false);

        bool made_bpm_entry = maybe_add_main_bpm_to_imported_block(block, main_bpm);
        bool made_lpb_entry = maybe_add_main_lpb_to_imported_block(block, main_lpb);

        bool show_bpm_track = made_bpm_entry && !window->show_bpm_track;
        bool show_lpb_track = made_lpb_entry && !window->show_lpb_track;
        if (show_bpm_track)
          window->show_bpm_track = true;
        if (show_lpb_track)
          window->show_lpb_track = true;

        DLoadWBlocks(root, window, wblock, false);

        if (show_bpm_track || show_lpb_track)
          UpdateAllWBlockCoordinates(window);

        DLoadAudioInstrumentForBlock(block);

        SelectWBlock(window,wblock,true);

        BS_UpdateBlockList();
        BS_UpdatePlayList();

        // Not necessary since current opengl realline is set when rendering.
        //GE_set_curr_realline(window->wblock->curr_realline);
      }PC_StopPause(NULL);
    }UNDO_CLOSE();

    remakeMixerStrips(make_instrument(-1));
  }
  
  window->must_redraw = true;

  if (isLegalFilepath(org_filename))
    GFX_SetWindowTitle(window, talloc_wformat(L"** %S **", org_filename.id));
  else
    GFX_SetWindowTitle(window, STRING_create("Radium - New song."));

  success = true;
  
 exit:
  if (success==false)
    if (have_made_undo)
      UNDO_CANCEL_LAST_UNDO();

  g_is_loading = false;

  // Loading a block must not change which file the song is saved to.
  dc.filename = org_filename;
  dc.filename_with_full_path = org_filename_with_full_path;
}



/******** Track **********************/


void SaveTrackToDisk(filepath_t filename, const struct WTracks *wtrack){
  struct Tracker_Windows *window=root->song->tracker_windows;
  
  R_ASSERT_RETURN_IF_FALSE(wtrack!=NULL);

  if (isIllegalFilepath(filename) || !wcscmp(filename.id, L""))
    filename=GFX_GetSaveFileName(window,NULL,"Select filename for track to save", createIllegalFilepath(), "*.rad_track", "Track files", ".rad_track", true);
  
  if (isIllegalFilepath(filename))
    return;

  if (Save_Initialize(filename, "RADIUM TRACK")==false)
    return;
  
  DC_SSF("trackdiskversion",TRACKDISKVERSION);
  
  save_track_patches(wtrack->track);
  SaveWTrack(wtrack, false);
  SaveTrack(wtrack->track, false);

  if( ! dc.success){
    GFX_Message2(NULL, true, "Problems writing to file.\n");
  }
  
  DISK_close_and_delete(dc.file);
}

void LoadTrackFromDisk(filepath_t filename, struct Tracker_Windows *window, struct WBlocks *wblock, struct WTracks *old_wtrack){
  
  bool success = false;
  bool have_made_undo = false;

  filepath_t org_filename = dc.filename;
  filepath_t org_filename_with_full_path = dc.filename_with_full_path;

  hash_t *patches_state = NULL;

  QHash<instrument_t, struct Patch*> existing_by_old_id;
  QHash<instrument_t, bool> use_existing;

  if (isIllegalFilepath(filename) || !wcscmp(filename.id, L""))
    filename=GFX_GetLoadFileName(window,NULL,"Select track to load", createIllegalFilepath(), "*.rad_track", "Track files", true);
  
  if (isIllegalFilepath(filename)){
    goto exit;
    return;
  }
    

  if (Load_Initialize(filename, "RADIUM TRACK")==false) {
    goto exit;
    return;
  }

  if(dc.type!=LS_VARIABLE){
    R_ASSERT(false);
    goto exit;
    return;
  }

  float track_version; track_version = DC_LoadF();
  if (track_version>TRACKDISKVERSION+0.05){
    GFX_Message2(NULL,true,"Need a newer version of Radium to load this file. The file version is %f, while this program only supports %f.\n",track_version,TRACKDISKVERSION);
    goto exit;
    return;
  }
    
  patches_state = HASH_load(dc.file);

  DC_Next();  
  if (dc.success==false){
    GFX_Message2(NULL,true,"Loading failed. File too short. (3)\n");
    goto exit;
    return;
  }

  if(strcmp(dc.ls,"WTRACK")){
    GFX_Message2(NULL, true,"Loading failed.\nExpected \"WTRACK\", but found instead: '%s'.\nFile: '%S'\n",dc.ls,filename.id);
    DISK_close_and_delete(dc.file);
    goto exit;
    return;
  }

  struct WTracks *wtrack; wtrack = LoadWTrack();
  wtrack->l.num = old_wtrack->l.num;

  DC_Next();
  if(strcmp(dc.ls,"TRACK")){
    GFX_Message(NULL, "Loading failed.\nExpected \"TRACK\", but found instead: '%s'.\nFile: '%S'\n",dc.ls,filename.id);
    DISK_close_and_delete(dc.file);
    goto exit;
  }

  struct Tracks *track; track = LoadTrack();
  track->l.num = old_wtrack->l.num;

  DISK_close_and_delete(dc.file);

  if(!dc.success){
    GFX_Message2(NULL, true,"Loading failed.\n");
    goto exit;
  }
  
  printf("Got it: %p / %p\n",wtrack,track);

  if (find_existing_patches(patches_state, existing_by_old_id, use_existing) == false)
    goto exit;

  {
    QHash<instrument_t, instrument_t> patch_id_mapper;

    g_is_loading = true;

    OS_set_loading_path(filename);
    UNDO_OPEN_REC();{
      create_patches_from_state(patches_state, patch_id_mapper, existing_by_old_id, use_existing);
      OS_unset_loading_path();

      remap_track_patch_ids(track, patch_id_mapper);

      PC_Pause();{
        DLoadTracks(root, track, false);
        DLoadWTracks(root, window, wblock, wtrack, false);
        wtrack->track = track; // DLoadWTracks overrides wtrack->track.

        DLoadAudioInstrumentForTrack(track);

        ADD_UNDO(Track_CurrPos(wblock->l.num, old_wtrack->l.num));
        have_made_undo = true;

        co_CB_PasteTrack(wblock, wtrack, old_wtrack);
      }PC_StopPause(NULL);
    }UNDO_CLOSE();

    remakeMixerStrips(make_instrument(-1));
  }

  window->must_redraw = true;

  if (isLegalFilepath(org_filename))
    GFX_SetWindowTitle(window, talloc_wformat(L"** %S **", org_filename.id));
  else
    GFX_SetWindowTitle(window, STRING_create("Radium - New song."));

  success = true;
  
 exit:
  if (success==false)
    if (have_made_undo)
      UNDO_CANCEL_LAST_UNDO();
  
  g_is_loading = false;

  // Loading a track must not change which file the song is saved to.
  dc.filename = org_filename;
  dc.filename_with_full_path = org_filename_with_full_path;
}


