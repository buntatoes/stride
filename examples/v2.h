#pragma once
#include <stdint.h>
#include <stddef.h>

#pragma pack(push, 1)
struct WireHeader {
  uint8_t version;
  uint8_t flags;
  uint16_t msg_type;
  uint32_t payload_len;
};
#pragma pack(pop)

struct FrameEvent {
  uint8_t channel;
  uint16_t priority;
  uint64_t timestamp_ns;
  uint32_t sequence;
  long os_handle;
  void *user_ctx;
};

union MetricValue {
  uint64_t counter;
  double gauge;
  uint8_t raw[12];
};

struct Envelope {
  struct WireHeader header;
  union MetricValue metric;
  size_t tag_len;
};
