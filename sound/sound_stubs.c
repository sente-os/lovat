/* Sounds over SDL2, mixed here: SDL2 alone plays one at a time. A sound is kept
   until the device is closed, as one may play at any moment. */

#include <SDL.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#define VOICES 32
#define RATE 22050

struct sound {
  Sint16 *samples; /* left and right by turns */
  int length;      /* in pairs of them */
};

struct voice {
  const struct sound *sound; /* NULL where none plays */
  int at;
  int left, right; /* out of 256 */
};

static SDL_AudioDeviceID device;
static struct sound **sounds;
static int sound_count;
static struct voice voices[VOICES]; /* the device's, so only under its lock */
static int loudness = 256;          /* of all of them, out of 256; as they are */

static value result(value payload, int is_error) {
  CAMLparam1(payload);
  CAMLlocal1(r);
  r = caml_alloc(1, is_error);
  Store_field(r, 0, payload);
  CAMLreturn(r);
}

static value failed(void) { return result(caml_copy_string(SDL_GetError()), 1); }

static Sint16 clipped(int n) {
  return (Sint16)(n > 32767 ? 32767 : n < -32768 ? -32768 : n);
}

/* On SDL2's own thread: nothing of OCaml's is touched. */
static void mix(void *unused, Uint8 *bytes, int size) {
  Sint16 *out = (Sint16 *)bytes;
  const int length = size / (int)(2 * sizeof *out);
  (void)unused;
  for (int n = 0; n < length; n++) {
    int left = 0, right = 0;
    for (int v = 0; v < VOICES; v++) {
      struct voice *voice = &voices[v];
      if (!voice->sound) continue;
      left += voice->sound->samples[2 * voice->at] * voice->left / 256;
      right += voice->sound->samples[2 * voice->at + 1] * voice->right / 256;
      if (++voice->at >= voice->sound->length) voice->sound = NULL;
    }
    out[2 * n] = clipped(left * loudness / 256);
    out[2 * n + 1] = clipped(right * loudness / 256);
  }
}

value commandos_sound_open(value unit) {
  CAMLparam1(unit);
  SDL_AudioSpec wanted = {0};
  if (device) CAMLreturn(result(Val_unit, 0));
  if (SDL_InitSubSystem(SDL_INIT_AUDIO) != 0) CAMLreturn(failed());
  wanted.freq = RATE;
  wanted.format = AUDIO_S16SYS;
  wanted.channels = 2;
  wanted.samples = 512;
  wanted.callback = mix;
  device = SDL_OpenAudioDevice(NULL, 0, &wanted, NULL, 0);
  if (!device) {
    value error = failed();
    SDL_QuitSubSystem(SDL_INIT_AUDIO);
    CAMLreturn(error);
  }
  SDL_PauseAudioDevice(device, 0);
  CAMLreturn(result(Val_unit, 0));
}

value commandos_sound_close(value unit) {
  CAMLparam1(unit);
  if (device) {
    SDL_CloseAudioDevice(device);
    SDL_QuitSubSystem(SDL_INIT_AUDIO);
    device = 0;
  }
  SDL_memset(voices, 0, sizeof voices);
  for (int n = 0; n < sound_count; n++) {
    SDL_free(sounds[n]->samples);
    SDL_free(sounds[n]);
  }
  SDL_free(sounds);
  sounds = NULL;
  sound_count = 0;
  CAMLreturn(Val_unit);
}

/* In the one form that is mixed. NULL, with SDL2's error set, on failure. */
static struct sound *converted(const void *bytes, size_t size) {
  SDL_AudioSpec spec;
  SDL_AudioCVT change;
  Uint8 *read = NULL, *room;
  Uint32 length = 0;
  struct sound *sound;

  if (!SDL_LoadWAV_RW(SDL_RWFromConstMem(bytes, (int)size), 1, &spec, &read,
                      &length))
    return NULL;
  if (SDL_BuildAudioCVT(&change, spec.format, spec.channels, spec.freq,
                        AUDIO_S16SYS, 2, RATE) < 0) {
    SDL_FreeWAV(read);
    return NULL;
  }
  room = SDL_malloc((size_t)length * (size_t)change.len_mult + 1);
  sound = SDL_malloc(sizeof *sound);
  if (!room || !sound) {
    SDL_free(room);
    SDL_free(sound);
    SDL_FreeWAV(read);
    SDL_OutOfMemory();
    return NULL;
  }
  SDL_memcpy(room, read, length);
  SDL_FreeWAV(read);
  change.buf = room;
  change.len = (int)length;
  change.len_cvt = (int)length; /* where there is nothing to change */
  if (change.needed && SDL_ConvertAudio(&change) != 0) {
    SDL_free(room);
    SDL_free(sound);
    return NULL;
  }
  sound->samples = (Sint16 *)room;
  sound->length = change.len_cvt / (int)(2 * sizeof(Sint16));
  return sound;
}

value commandos_sound_load(value bytes) {
  CAMLparam1(bytes);
  struct sound **more;
  struct sound *sound = NULL;
  if (caml_string_length(bytes) > 0)
    sound = converted(String_val(bytes), caml_string_length(bytes));
  else
    SDL_SetError("an empty sound");
  if (!sound) CAMLreturn(failed());
  more = SDL_realloc(sounds, (size_t)(sound_count + 1) * sizeof *sounds);
  if (!more) {
    SDL_free(sound->samples);
    SDL_free(sound);
    SDL_OutOfMemory();
    CAMLreturn(failed());
  }
  sounds = more;
  sounds[sound_count] = sound;
  CAMLreturn(result(Val_int(sound_count++), 0));
}

value commandos_sound_play(value number, value left, value right) {
  CAMLparam3(number, left, right);
  const int n = Int_val(number);
  if (device && n >= 0 && n < sound_count && sounds[n]->length > 0) {
    SDL_LockAudioDevice(device);
    for (int v = 0; v < VOICES; v++)
      if (!voices[v].sound) {
        voices[v].at = 0;
        voices[v].left = (int)(Double_val(left) * 256);
        voices[v].right = (int)(Double_val(right) * 256);
        voices[v].sound = sounds[n];
        break;
      }
    SDL_UnlockAudioDevice(device);
  }
  CAMLreturn(Val_unit);
}

static int is_of(const struct voice *voice, int n) {
  return n >= 0 && n < sound_count && voice->sound == sounds[n];
}

value commandos_sound_sounds(value number) {
  CAMLparam1(number);
  int found = 0;
  if (device) {
    SDL_LockAudioDevice(device);
    for (int v = 0; v < VOICES; v++)
      found |= is_of(&voices[v], Int_val(number));
    SDL_UnlockAudioDevice(device);
  }
  CAMLreturn(Val_bool(found));
}

value commandos_sound_stop(value number) {
  CAMLparam1(number);
  if (device) {
    SDL_LockAudioDevice(device);
    for (int v = 0; v < VOICES; v++)
      if (is_of(&voices[v], Int_val(number))) voices[v].sound = NULL;
    SDL_UnlockAudioDevice(device);
  }
  CAMLreturn(Val_unit);
}

value commandos_sound_volume(value part) {
  CAMLparam1(part);
  if (device) {
    SDL_LockAudioDevice(device);
    loudness = (int)(Double_val(part) * 256);
    SDL_UnlockAudioDevice(device);
  }
  CAMLreturn(Val_unit);
}

value commandos_sound_playing(value unit) {
  CAMLparam1(unit);
  int count = 0;
  if (device) {
    SDL_LockAudioDevice(device);
    for (int v = 0; v < VOICES; v++) count += voices[v].sound != NULL;
    SDL_UnlockAudioDevice(device);
  }
  CAMLreturn(Val_int(count));
}
