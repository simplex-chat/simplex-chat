//
//  SimpleX.h
//  SimpleX
//
//  Created by Evgeny on 30/05/2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//

#ifndef SimpleX_h
#define SimpleX_h

#include <stdint.h>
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

// status: 0 a still; 1 unsupported format; 2 refused; 3 the first frame of an animation that is not played;
// 4 an animation to play; 5 a failure other than the picture's
typedef struct {
    int32_t status;
    int32_t width;
    int32_t height;
    int32_t frame_count;
    int32_t loop_count;
    int32_t has_alpha;
    int32_t colour_profile;
} chat_image_info;

// chat_prepare_image returns JSON of PreparedPicture for the file at path, or of fd when path is NULL, with options as JSON
extern char *chat_prepare_image(char *path, int fd, char *options);

// chat_image_open returns the handle of a picture's frames, or NULL unless info's status is 0, 3 or 4;
// origin is 0 for a picture from others, 1 for the user's own picture and 2 for a preview from others;
// with maxWidth and maxHeight 0 it reads only the header and returns NULL, with the status, the width and height as shown,
// the frame count and the loop count in info
extern void *chat_image_open(char *source, char *key, char *nonce, int origin, int maxWidth, int maxHeight, chat_image_info *info);

// chat_image_next_frame writes the next frame's pixels into a buffer of height rows and returns its duration in ms, 0 for a still, or -1
extern int chat_image_next_frame(void *image, uint8_t *pixels, int rowBytes, int height, int bgra);

extern void chat_image_close(void *image);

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

#endif /* SimpleX_h */
