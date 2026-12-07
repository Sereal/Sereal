#ifndef SRL_RB_CHECKSUM_H
#define SRL_RB_CHECKSUM_H

#include "sereal.h"

int s_copy_checksum_key(VALUE key, u8 out[16]);
size_t s_checksum_length(u8 type);
void s_checksum(const u8 key[16], u8 type, const u8 *packet, size_t length,
                size_t tag_start, u8 out[16]);
VALUE s_prepare_checksum_key(int argc, VALUE *argv, VALUE self);

#endif
