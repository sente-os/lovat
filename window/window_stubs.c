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
  SDL_Texture *texture; /* of the size of the last picture shown */
  int width, height;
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

/* Room for the window's tab and borders, which SDL2 can't tell of before there
   is a window: a guess that is enough on Haiku. */
static const int beside = 20, above = 60;

static int at_most(int wanted, int room, int smallest) {
  if (wanted > room) wanted = room;
  return wanted < smallest ? smallest : wanted;
}

value commandos_window_open(value title, value full, value size,
                            value smallest, value largest) {
  CAMLparam5(title, full, size, smallest, largest);
  CAMLlocal1(v);
  struct window w = {0};
  SDL_Rect screen;
  int wide = Int_val(Field(size, 0)), high = Int_val(Field(size, 1));

  SDL_SetHint(SDL_HINT_RENDER_SCALE_QUALITY, "nearest");
  if (SDL_Init(SDL_INIT_VIDEO) == 0 &&
      SDL_GetDisplayUsableBounds(0, &screen) == 0) {
    wide = at_most(wide, screen.w - beside, Int_val(Field(smallest, 0)));
    high = at_most(high, screen.h - above, Int_val(Field(smallest, 1)));
  }
  if (SDL_WasInit(SDL_INIT_VIDEO) &&
      (w.window = SDL_CreateWindow(String_val(title), SDL_WINDOWPOS_CENTERED,
                                   SDL_WINDOWPOS_CENTERED, wide, high,
                                   SDL_WINDOW_RESIZABLE |
                                       (Bool_val(full)
                                            ? SDL_WINDOW_FULLSCREEN_DESKTOP
                                            : 0))) &&
      (w.renderer = SDL_CreateRenderer(w.window, -1,
                                       SDL_RENDERER_PRESENTVSYNC))) {
    SDL_SetWindowMinimumSize(w.window, Int_val(Field(smallest, 0)),
                             Int_val(Field(smallest, 1)));
    SDL_SetWindowMaximumSize(w.window, Int_val(Field(largest, 0)),
                             Int_val(Field(largest, 1)));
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

/* What window.ml reads a key as: 0 for one the game has no use for. */
static char key_typed(const SDL_Keysym *key) {
  const int control = (key->mod & KMOD_CTRL) != 0;

  switch (key->sym) {
  case SDLK_RETURN:
  case SDLK_KP_ENTER:
    return '\n';
  case SDLK_ESCAPE:
    return '\x1b';
  case SDLK_TAB:
    return '\t';
  case SDLK_BACKSPACE:
    return '\b';
  case SDLK_UP:
    return '\x01';
  case SDLK_DOWN:
    return '\x02';
  case SDLK_LEFT:
    return '\x03';
  case SDLK_RIGHT:
    return '\x04';
  default:
    break;
  }
  if (key->sym >= SDLK_a && key->sym <= SDLK_z)
    return (char)(control ? key->sym - SDLK_a + 'A' : key->sym);
  if (key->sym >= SDLK_0 && key->sym <= SDLK_9) return (char)key->sym;
  if (key->sym == SDLK_SPACE || key->sym == SDLK_MINUS ||
      key->sym == SDLK_PERIOD)
    return (char)key->sym;
  if (key->sym >= SDLK_F1 && key->sym <= SDLK_F12)
    return (char)(key->sym - SDLK_F1 + 0x10);
  return 0;
}

value commandos_window_input(value window) {
  CAMLparam1(window);
  CAMLlocal2(input, text);
  struct window *w = Window_val(window);
  SDL_Event event;
  SDL_Keymod held = KMOD_NONE, now;
  int quit = 0, x, y, wide, high, clicks = 0, click_x = 0, click_y = 0;
  char typed[32];
  size_t letters = 0;
  Uint32 buttons;
  const Uint8 *keys;

  while (SDL_PollEvent(&event)) {
    if (event.type == SDL_QUIT) {
      quit = 1;
    } else if (event.type == SDL_KEYDOWN && !event.key.repeat) {
      const char key = key_typed(&event.key.keysym);
      if (key && letters < sizeof typed - 1) typed[letters++] = key;
    } else if (event.type == SDL_MOUSEBUTTONDOWN &&
               event.button.button == SDL_BUTTON_LEFT) {
      clicks = event.button.clicks;
      click_x = event.button.x;
      click_y = event.button.y;
      held = SDL_GetModState();
    }
  }
  typed[letters] = '\0';
  keys = SDL_GetKeyboardState(NULL);
  now = SDL_GetModState();
  buttons = SDL_GetMouseState(&x, &y);
  SDL_GetWindowSize(w->window, &wide, &high);

  text = caml_copy_string(typed);
  input = caml_alloc_tuple(23);
  Store_field(input, 0, Val_bool(quit));
  Store_field(input, 1, Val_bool(keys[SDL_SCANCODE_LEFT]));
  Store_field(input, 2, Val_bool(keys[SDL_SCANCODE_RIGHT]));
  Store_field(input, 3, Val_bool(keys[SDL_SCANCODE_UP]));
  Store_field(input, 4, Val_bool(keys[SDL_SCANCODE_DOWN]));
  Store_field(input, 5,
              Val_bool(SDL_GetMouseFocus() == w->window && x >= 0 && y >= 0 &&
                       x < wide && y < high));
  Store_field(input, 6, Val_int(x));
  Store_field(input, 7, Val_int(y));
  Store_field(input, 8, Val_int(clicks));
  Store_field(input, 9, Val_int(click_x));
  Store_field(input, 10, Val_int(click_y));
  Store_field(input, 11, Val_bool((held & KMOD_SHIFT) != 0));
  Store_field(input, 12, Val_bool((held & KMOD_CTRL) != 0));
  Store_field(input, 13, Val_bool((held & KMOD_ALT) != 0));
  Store_field(input, 14, Val_bool((buttons & SDL_BUTTON_RMASK) != 0));
  Store_field(input, 15, text);
  Store_field(input, 16, Val_int(wide));
  Store_field(input, 17, Val_int(high));
  /* Not every keyboard has a number pad: the same signs are on the row of
     digits, the star as Shift+8. */
  Store_field(input, 18,
              Val_bool(keys[SDL_SCANCODE_KP_MULTIPLY] ||
                       (keys[SDL_SCANCODE_8] && (now & KMOD_SHIFT) != 0)));
  Store_field(input, 19,
              Val_bool(keys[SDL_SCANCODE_KP_PLUS] ||
                       keys[SDL_SCANCODE_EQUALS]));
  Store_field(input, 20,
              Val_bool(keys[SDL_SCANCODE_KP_MINUS] ||
                       keys[SDL_SCANCODE_MINUS]));
  Store_field(input, 21, Val_bool((now & KMOD_SHIFT) != 0));
  Store_field(input, 22, Val_bool((now & KMOD_CTRL) != 0));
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

/* A texture for a picture of that size. */
static int fit(struct window *w, int width, int height) {
  if (w->texture && w->width == width && w->height == height) return 0;
  if (w->texture) SDL_DestroyTexture(w->texture);
  w->width = width;
  w->height = height;
  w->texture =
      SDL_CreateTexture(w->renderer, SDL_PIXELFORMAT_RGB565,
                        SDL_TEXTUREACCESS_STREAMING, width, height);
  return w->texture ? 0 : -1;
}

value commandos_window_show(value window, value pixels, value width,
                            value height) {
  CAMLparam4(window, pixels, width, height);
  struct window *w = Window_val(window);
  const int wide = Int_val(width);
  Uint64 now;

  if (fit(w, wide, Int_val(height)) != 0 ||
      SDL_UpdateTexture(w->texture, NULL, Caml_ba_data_val(pixels),
                        wide * (int)sizeof(Uint16)) != 0 ||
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
