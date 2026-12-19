/* The window over SDL2. What window.ml checks is not checked again here. */

#include <SDL.h>
#include <caml/alloc.h>
#include <caml/bigarray.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

struct window {
  SDL_Window *window;
  SDL_Renderer *renderer;
  SDL_Texture *texture;
  Uint64 shown; /* when the last frame was, in performance counts */
};

#define Window_val(v) ((struct window *)Data_custom_val(v))

/* Closed by commandos_window_close, never by the collector: SDL2 is only to be
   called from the main thread. */
static struct custom_operations window_operations = {
    "sente.commandos.window",   custom_finalize_default,
    custom_compare_default,     custom_hash_default,
    custom_serialize_default,   custom_deserialize_default,
    custom_compare_ext_default, custom_fixed_length_default};

static value result(value payload, int is_error) {
  CAMLparam1(payload);
  CAMLlocal1(r);
  r = caml_alloc(1, is_error);
  Store_field(r, 0, payload);
  CAMLreturn(r);
}

static void destroy(struct window *w) {
  if (w->texture) SDL_DestroyTexture(w->texture);
  if (w->renderer) SDL_DestroyRenderer(w->renderer);
  if (w->window) SDL_DestroyWindow(w->window);
  w->texture = NULL;
  w->renderer = NULL;
  w->window = NULL;
}

value commandos_window_open(value title, value width, value height) {
  CAMLparam3(title, width, height);
  CAMLlocal1(v);
  struct window w = {0};
  int wide = Int_val(width), high = Int_val(height);

  SDL_SetHint(SDL_HINT_RENDER_SCALE_QUALITY, "nearest");
  if (SDL_Init(SDL_INIT_VIDEO) == 0 &&
      (w.window = SDL_CreateWindow(String_val(title), SDL_WINDOWPOS_CENTERED,
                                   SDL_WINDOWPOS_CENTERED, wide, high,
                                   SDL_WINDOW_RESIZABLE)) &&
      (w.renderer = SDL_CreateRenderer(w.window, -1,
                                       SDL_RENDERER_PRESENTVSYNC)) &&
      SDL_RenderSetLogicalSize(w.renderer, wide, high) == 0 &&
      (w.texture = SDL_CreateTexture(w.renderer, SDL_PIXELFORMAT_RGB565,
                                     SDL_TEXTUREACCESS_STREAMING, wide,
                                     high))) {
    v = caml_alloc_custom(&window_operations, sizeof(struct window), 0, 1);
    *Window_val(v) = w;
    SDL_ShowCursor(SDL_DISABLE); /* the picture has its own */
    CAMLreturn(result(v, 0));
  }
  v = caml_copy_string(SDL_GetError());
  destroy(&w);
  SDL_Quit();
  CAMLreturn(result(v, 1));
}

value commandos_window_close(value window) {
  CAMLparam1(window);
  destroy(Window_val(window));
  SDL_Quit();
  CAMLreturn(Val_unit);
}

value commandos_window_input(value window) {
  CAMLparam1(window);
  CAMLlocal2(input, text);
  struct window *w = Window_val(window);
  SDL_Event event;
  int quit = 0, x, y, wide, high, clicks = 0, click_x = 0, click_y = 0, shift = 0;
  char typed[32];
  size_t letters = 0;
  Uint32 buttons;
  float shown_x = 0, shown_y = 0;
  const Uint8 *keys;

  while (SDL_PollEvent(&event)) {
    if (event.type == SDL_QUIT) {
      quit = 1;
    } else if (event.type == SDL_KEYDOWN && !event.key.repeat) {
      const SDL_Keycode key = event.key.keysym.sym;
      if (key == SDLK_ESCAPE) quit = 1;
      if (key == SDLK_RETURN && letters < sizeof typed - 1)
        typed[letters++] = '\n';
      if (((key >= SDLK_a && key <= SDLK_z) ||
           (key >= SDLK_0 && key <= SDLK_9)) &&
          letters < sizeof typed - 1)
        typed[letters++] = (char)key;
    } else if (event.type == SDL_MOUSEBUTTONDOWN &&
               event.button.button == SDL_BUTTON_LEFT) {
      /* Where in the picture: SDL2 has scaled it already. */
      clicks = event.button.clicks;
      click_x = event.button.x;
      click_y = event.button.y;
      shift = (SDL_GetModState() & KMOD_SHIFT) != 0;
    }
  }
  typed[letters] = '\0';
  keys = SDL_GetKeyboardState(NULL);
  buttons = SDL_GetMouseState(&x, &y);
  SDL_RenderWindowToLogical(w->renderer, x, y, &shown_x, &shown_y);
  SDL_RenderGetLogicalSize(w->renderer, &wide, &high);

  text = caml_copy_string(typed);
  input = caml_alloc_tuple(14);
  Store_field(input, 0, Val_bool(quit));
  Store_field(input, 1, Val_bool(keys[SDL_SCANCODE_LEFT]));
  Store_field(input, 2, Val_bool(keys[SDL_SCANCODE_RIGHT]));
  Store_field(input, 3, Val_bool(keys[SDL_SCANCODE_UP]));
  Store_field(input, 4, Val_bool(keys[SDL_SCANCODE_DOWN]));
  Store_field(input, 5,
              Val_bool(SDL_GetMouseFocus() == w->window && shown_x >= 0 &&
                       shown_y >= 0 && shown_x < wide && shown_y < high));
  Store_field(input, 6, Val_int((int)shown_x));
  Store_field(input, 7, Val_int((int)shown_y));
  Store_field(input, 8, Val_int(clicks));
  Store_field(input, 9, Val_int(click_x));
  Store_field(input, 10, Val_int(click_y));
  Store_field(input, 11, Val_bool(shift));
  Store_field(input, 12, Val_bool((buttons & SDL_BUTTON_RMASK) != 0));
  Store_field(input, 13, text);
  CAMLreturn(input);
}

/* A hidden window, and a system whose SDL2 cannot wait for its screen, show at
   once: without this the program would take a whole processor. */
static Uint64 wait_out_frame(Uint64 shown) {
  const Uint64 second = SDL_GetPerformanceFrequency();
  Uint64 passed = SDL_GetPerformanceCounter() - shown;
  Uint64 passed_ms = passed * 1000 / second;
  const Uint64 shortest_ms = 1000 / 125;

  if (passed_ms < shortest_ms) {
    caml_release_runtime_system();
    SDL_Delay((Uint32)(shortest_ms - passed_ms));
    caml_acquire_runtime_system();
  }
  return SDL_GetPerformanceCounter();
}

value commandos_window_show(value window, value pixels, value first,
                            value pitch) {
  CAMLparam4(window, pixels, first, pitch);
  struct window *w = Window_val(window);
  const Uint16 *from = (const Uint16 *)Caml_ba_data_val(pixels);
  Uint64 now;

  if (SDL_UpdateTexture(w->texture, NULL, from + Long_val(first),
                        Int_val(pitch)) != 0 ||
      SDL_RenderClear(w->renderer) != 0 ||
      SDL_RenderCopy(w->renderer, w->texture, NULL, NULL) != 0)
    CAMLreturn(result(caml_copy_string(SDL_GetError()), 1));
  SDL_RenderPresent(w->renderer);
  now = wait_out_frame(w->shown);
  Window_val(window)->shown = now;
  CAMLreturn(result(Val_unit, 0));
}

value commandos_window_seconds(value unit) {
  CAMLparam1(unit);
  CAMLreturn(caml_copy_double((double)SDL_GetPerformanceCounter() /
                              (double)SDL_GetPerformanceFrequency()));
}
