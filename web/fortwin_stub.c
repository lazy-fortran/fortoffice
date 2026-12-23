#include <stdint.h>

/* Browser builds never connect to X11/XCB; satisfy the dead symbol referenced
 * by fortwin so wasm-ld finishes linking. */
void fortwin_xcb_pixels(void *connection, uint32_t window, const uint8_t *rgba,
                        int width, int height, int depth, int background) {
  (void)connection;
  (void)window;
  (void)rgba;
  (void)width;
  (void)height;
  (void)depth;
  (void)background;
}
