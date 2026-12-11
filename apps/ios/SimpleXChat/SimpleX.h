//
//  SimpleX.h
//  SimpleX
//
//  Created by Evgeny on 30/05/2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//

#ifndef SimpleX_h
#define SimpleX_h

#include "hs_init.h"
#include "objc.h"

extern void hs_init(int argc, char **argv[]);

typedef void* chat_ctrl;

// the last parameter is used to return the pointer to chat controller
extern char *chat_migrate_init_key(char *path, char *key, int keepKey, char *confirm, int backgroundMode, chat_ctrl *ctrl);
extern char *chat_close_store(chat_ctrl ctl);
extern char *chat_reopen_store(chat_ctrl ctl);
extern char *chat_send_cmd_retry(chat_ctrl ctl, char *cmd, int retryNum);
extern char *chat_recv_msg_wait(chat_ctrl ctl, int wait);
extern char *chat_parse_markdown(char *str);
extern char *chat_parse_server(char *str);
extern char *chat_parse_uri(char *str, int safe);
extern char *chat_password_hash(char *pwd, char *salt);
extern char *chat_valid_name(char *name);
// returns the canonical form of a badge code, or an empty string if it does not parse
extern char *chat_parse_badge_code(char *code);
extern int chat_json_length(char *str);
extern char *chat_encrypt_media(chat_ctrl ctl, char *key, char *frame, int len);
extern char *chat_decrypt_media(char *key, char *frame, int len);

// chat_resize_image returns base64 of at most maxSize bytes of PNG (png > 0), JPEG (png == 0), or PNG for an image with transparency, otherwise JPEG (png < 0), or an empty string
extern char *chat_resize_image(char *data, int len, int maxSize, int png);

// chat_resize_image_uri returns a data URI of at most maxSize characters, or an empty string
extern char *chat_resize_image_uri(char *data, int len, int maxSize);

// chat_resize_image_file is chat_resize_image with the image read from the file at path
extern char *chat_resize_image_file(char *path, int maxSize, int png);

// chat_resize_image_file_uri is chat_resize_image_uri with the image read from the file at path
extern char *chat_resize_image_file_uri(char *path, int maxSize);

// chat_image_prepare decodes the picture of the file at path once and returns JSON of PreparedImageResult: the outputs of chat_resize_image_file with png -1 and of chat_resize_image_file_uri, from the picture fitted within 2000 when share is 1, within memoryMB when it is above 0
extern char *chat_image_prepare(char *path, int share, int maxSize, int previewMaxSize, int memoryMB);

// chat_write_file returns null-terminated string with JSON of WriteFileResult
extern char *chat_write_file(chat_ctrl ctl, char *path, char *data, int len);

// chat_read_file returns a buffer with:
// result status (1 byte), then if
//   status == 0 (success): buffer length (uint32, 4 bytes), buffer of specified length.
//   status == 1 (error): null-terminated error message string.
extern char *chat_read_file(char *path, char *key, char *nonce);

// chat_encrypt_file returns null-terminated string with JSON of WriteFileResult
extern char *chat_encrypt_file(chat_ctrl ctl, char *fromPath, char *toPath);

// chat_decrypt_file returns null-terminated string with the error message
extern char *chat_decrypt_file(char *fromPath, char *key, char *nonce, char *toPath);

typedef struct {
  int32_t width;
  int32_t height;
  int32_t frame_count;
  int32_t loop_count;
  int32_t has_alpha;
  int32_t status;
  int32_t colour_profile;
} chat_image_info;

// chat_image_open_file opens the picture of the file at path, decrypted with key and nonce unless both are NULL, within the limits of pictures from others and at its size fitted within max_w x max_h, writes info with status 0 (opened), 1 (a format other than JPEG, PNG, WebP, GIF, BMP and TIFF, or a camera RAW file), 2 (refused or stopped) or 3 (an animation outside the bounds, opened as its first frame), and returns the picture, or NULL unless status is 0 or 3
extern void *chat_image_open_file(const char *path, const char *key, const char *nonce, int max_w, int max_h, chat_image_info *info);

// chat_image_open_picked_file is chat_image_open_file for the plain file at path that the user picked, within the limits of picked pictures, writing status 4 in place of 3, and returning the picture, for an animation beyond the limits of pictures from others
extern void *chat_image_open_picked_file(const char *path, int max_w, int max_h, chat_image_info *info);

// chat_image_open_data_uri is chat_image_open_file for the picture of a data:image/...;base64, uri
extern void *chat_image_open_data_uri(const char *uri, int max_w, int max_h, chat_image_info *info);

// chat_image_next_frame writes the next frame, of the width and height in info, into pixels of at least (height - 1) * row_bytes + width * 4 bytes as premultiplied RGBA (format 0) or BGRA (format 1) rows of row_bytes, and returns its duration in milliseconds, 0 for a still picture, or -1 for an error; a frame after the first that fails to decode, and each frame after it, is written as the last frame decoded, with duration 0
extern int chat_image_next_frame(void *image, uint8_t *pixels, int row_bytes, int format);

// chat_image_close frees the picture, which may be NULL, once, after the last chat_image_next_frame of the picture has returned
extern void chat_image_close(void *image);

#endif /* SimpleX_h */
