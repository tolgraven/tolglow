#include <AudioToolbox/AudioToolbox.h>
#include <CoreAudio/CoreAudio.h>
#include <CoreFoundation/CoreFoundation.h>
#include <errno.h>
#include <fcntl.h>
#include <math.h>
#include <poll.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

#define MAX_FRAMES 16384
#define MAX_BLOCKS 64

// Exit codes are part of the Java adapter's private protocol.
enum Result { SUCCESS = 0, BAD_ARGUMENT = 2, MISSING_INPUT, BAD_FORMAT, HAL_FAILURE, DISCONTINUITY };

static AudioObjectPropertyAddress address(AudioObjectPropertySelector selector, AudioObjectPropertyScope scope) {
    return (AudioObjectPropertyAddress){selector, scope, kAudioObjectPropertyElementMain};
}

static bool get(AudioObjectID id, const AudioObjectPropertyAddress *property, UInt32 bytes, void *value) {
    return AudioObjectGetPropertyData(id, property, 0, NULL, &bytes, value) == noErr;
}

static void *read_vector(AudioObjectID id, const AudioObjectPropertyAddress *property, UInt32 *bytes) {
    for (unsigned attempt = 0; attempt < 3; ++attempt) {
        if (AudioObjectGetPropertyDataSize(id, property, 0, NULL, bytes) != noErr) return NULL;
        void *value = malloc(*bytes ? *bytes : 1);
        if (!value) return NULL;
        if (AudioObjectGetPropertyData(id, property, 0, NULL, bytes, value) == noErr) return value;
        free(value);
    }
    return NULL;
}

static UInt32 input_channels(AudioObjectID device) {
    AudioObjectPropertyAddress property = address(kAudioDevicePropertyStreamConfiguration, kAudioObjectPropertyScopeInput);
    UInt32 bytes = 0, total = 0;
    AudioBufferList *buffers = read_vector(device, &property, &bytes);
    if (!buffers) return 0;
    const size_t header = offsetof(AudioBufferList, mBuffers);
    if (bytes >= header && buffers->mNumberBuffers <= (bytes - header) / sizeof(AudioBuffer)) {
        for (UInt32 i = 0; i < buffers->mNumberBuffers; ++i) total += buffers->mBuffers[i].mNumberChannels;
    }
    free(buffers);
    return total;
}

static CFStringRef property_string(AudioObjectID device, AudioObjectPropertySelector selector) {
    CFStringRef value = NULL;
    AudioObjectPropertyAddress property = address(selector, kAudioObjectPropertyScopeGlobal);
    return get(device, &property, sizeof value, &value) ? value : NULL;
}

static void write_json_string(CFStringRef value) {
    if (!value) { fputs("null", stdout); return; }
    CFIndex space = CFStringGetMaximumSizeForEncoding(CFStringGetLength(value), kCFStringEncodingUTF8) + 1;
    char *text = malloc((size_t)space);
    if (!text || !CFStringGetCString(value, text, space, kCFStringEncodingUTF8)) exit(HAL_FAILURE);
    putchar('"');
    for (const unsigned char *p = (const unsigned char *)text; *p; ++p) {
        if (*p == '"' || *p == '\\') printf("\\%c", *p);
        else if (*p < 0x20) printf("\\u%04x", *p);
        else putchar(*p);
    }
    putchar('"');
    free(text);
}

static int list_inputs(void) {
    AudioObjectPropertyAddress property = address(kAudioHardwarePropertyDevices, kAudioObjectPropertyScopeGlobal);
    UInt32 size = 0;
    AudioObjectID *devices = read_vector(kAudioObjectSystemObject, &property, &size);
    if (!devices || size % sizeof *devices) { free(devices); return HAL_FAILURE; }
    property.mSelector = kAudioHardwarePropertyDefaultInputDevice;
    AudioObjectID default_input = kAudioObjectUnknown;
    get(kAudioObjectSystemObject, &property, sizeof default_input, &default_input);
    property.mSelector = kAudioDevicePropertyNominalSampleRate;
    bool first = true;
    fputs("{\"protocol\":1,\"inputs\":[", stdout);
    for (size_t i = 0; i < size / sizeof *devices; ++i) {
        AudioObjectID device = devices[i];
        UInt32 channels = input_channels(device);
        if (!channels) continue;
        CFStringRef uid = property_string(device, kAudioDevicePropertyDeviceUID);
        CFStringRef name = property_string(device, kAudioObjectPropertyName);
        CFStringRef vendor = property_string(device, kAudioObjectPropertyManufacturer);
        Float64 sample_rate = 0;
        get(device, &property, sizeof sample_rate, &sample_rate);
        if (uid && name) {
            printf("%s{\"uid\":", first ? "" : ",");
            write_json_string(uid);
            fputs(",\"name\":", stdout);
            write_json_string(name);
            fputs(",\"vendor\":", stdout);
            write_json_string(vendor);
            printf(",\"channels\":%u,\"sampleRate\":%.17g,\"defaultInput\":%s}",
                   channels, isfinite(sample_rate) ? sample_rate : 0, device == default_input ? "true" : "false");
            first = false;
        }
        if (uid) CFRelease(uid);
        if (name) CFRelease(name);
        if (vendor) CFRelease(vendor);
    }
    puts("]}");
    free(devices);
    return fflush(stdout) == 0 ? SUCCESS : HAL_FAILURE;
}

static AudioObjectID resolve_uid(const char *identifier) {
    CFStringRef uid = CFStringCreateWithCString(NULL, identifier, kCFStringEncodingUTF8);
    AudioObjectID device = kAudioObjectUnknown;
    if (uid) {
        AudioValueTranslation selector = {&uid, sizeof uid, &device, sizeof device};
        AudioObjectPropertyAddress property = address(kAudioHardwarePropertyDeviceForUID, kAudioObjectPropertyScopeGlobal);
        if (!get(kAudioObjectSystemObject, &property, sizeof selector, &selector)) device = kAudioObjectUnknown;
        CFRelease(uid);
    }
    return device;
}

struct Capture {
    AudioUnit unit;
    UInt32 channels, max_frames, capacity;
    unsigned char *pcm;
    UInt32 frames[MAX_BLOCKS];
    _Atomic unsigned head, tail;
    _Atomic bool discontinuity;
    bool has_sample;
    Float64 next_sample;
};

static OSStatus receive(void *context, AudioUnitRenderActionFlags *flags, const AudioTimeStamp *time,
                        UInt32 bus, UInt32 frames, AudioBufferList *unused) {
    (void)bus;
    (void)unused;
    struct Capture *capture = context;
    if (atomic_load_explicit(&capture->discontinuity, memory_order_relaxed)) return noErr;
    unsigned head = atomic_load_explicit(&capture->head, memory_order_relaxed);
    unsigned tail = atomic_load_explicit(&capture->tail, memory_order_acquire);
    if (!frames || frames > capture->max_frames || head - tail >= capture->capacity ||
        !(time->mFlags & kAudioTimeStampSampleTimeValid) || !isfinite(time->mSampleTime) ||
        (capture->has_sample && fabs(time->mSampleTime - capture->next_sample) > 0.001)) goto lost;
    unsigned slot = head % capture->capacity;
    UInt32 bytes = frames * capture->channels * sizeof(int16_t);
    size_t stride = capture->max_frames * capture->channels * sizeof(int16_t);
    AudioBufferList buffer = {.mNumberBuffers = 1, .mBuffers = {{capture->channels, bytes, capture->pcm + stride * slot}}};
    if (AudioUnitRender(capture->unit, flags, time, 1, frames, &buffer) != noErr) goto lost;
    if (buffer.mBuffers[0].mDataByteSize != bytes) goto lost;
    capture->frames[slot] = frames;
    capture->next_sample = time->mSampleTime + frames;
    capture->has_sample = true;
    atomic_store_explicit(&capture->head, head + 1, memory_order_release);
    return noErr;
lost:
    atomic_store_explicit(&capture->discontinuity, true, memory_order_release);
    return noErr;
}

static enum Result stream_pcm(struct Capture *capture) {
    unsigned previous_head = 0;
    const uint64_t timeout_ns = UINT64_C(2000000000);
    uint64_t last_input = clock_gettime_nsec_np(CLOCK_UPTIME_RAW);
    size_t offset = 0;
    size_t stride = capture->max_frames * capture->channels * sizeof(int16_t);
    struct pollfd control = {STDIN_FILENO, POLLIN, 0};
    int output_flags = fcntl(STDOUT_FILENO, F_GETFL);
    if (output_flags < 0 || fcntl(STDOUT_FILENO, F_SETFL, output_flags | O_NONBLOCK) < 0) return HAL_FAILURE;
    for (;;) {
        if (atomic_load_explicit(&capture->discontinuity, memory_order_acquire)) return DISCONTINUITY;
        unsigned tail = atomic_load_explicit(&capture->tail, memory_order_relaxed);
        unsigned head = atomic_load_explicit(&capture->head, memory_order_acquire);
        uint64_t now = clock_gettime_nsec_np(CLOCK_UPTIME_RAW);
        if (head != previous_head) { previous_head = head; last_input = now; }
        if (now - last_input > timeout_ns) return DISCONTINUITY;
        int active = poll(&control, 1, tail == head ? 2 : 0);
        if (active > 0) return SUCCESS;
        if (active < 0 && errno != EINTR) return HAL_FAILURE;
        if (tail == head) continue;
        unsigned slot = tail % capture->capacity;
        size_t bytes = capture->frames[slot] * capture->channels * sizeof(int16_t);
        ssize_t sent = write(STDOUT_FILENO, capture->pcm + slot * stride + offset, bytes - offset);
        if (sent < 0) {
            if (errno == EPIPE) return SUCCESS;
            if (errno != EAGAIN && errno != EINTR) return HAL_FAILURE;
            if (poll(&control, 1, 2) > 0) return SUCCESS;
            continue;
        }
        offset += (size_t)sent;
        if (offset == bytes) {
            atomic_store_explicit(&capture->tail, tail + 1, memory_order_release);
            offset = 0;
        }
    }
}

static enum Result open_input(struct Capture *capture, AudioObjectID device, const char *uid, Float64 rate, bool big_endian) {
    AudioComponentDescription type = {kAudioUnitType_Output, kAudioUnitSubType_HALOutput, kAudioUnitManufacturer_Apple, 0, 0};
    AudioComponent component = AudioComponentFindNext(NULL, &type);
    if (!component || AudioComponentInstanceNew(component, &capture->unit) != noErr) return HAL_FAILURE;
    AudioUnit unit = capture->unit;
    UInt32 enable = 1, disable = 0;
    if (AudioUnitSetProperty(unit, kAudioOutputUnitProperty_EnableIO, kAudioUnitScope_Input, 1, &enable, sizeof enable) != noErr ||
        AudioUnitSetProperty(unit, kAudioOutputUnitProperty_EnableIO, kAudioUnitScope_Output, 0, &disable, sizeof disable) != noErr ||
        AudioUnitSetProperty(unit, kAudioOutputUnitProperty_CurrentDevice, kAudioUnitScope_Global, 0, &device, sizeof device) != noErr)
        return HAL_FAILURE;
    AudioObjectID bound = kAudioObjectUnknown;
    UInt32 size = sizeof bound;
    if (AudioUnitGetProperty(unit, kAudioOutputUnitProperty_CurrentDevice, kAudioUnitScope_Global, 0, &bound, &size) != noErr)
        return HAL_FAILURE;
    if (bound != device || resolve_uid(uid) != bound) return MISSING_INPUT;
    size = sizeof disable;
    if (AudioUnitGetProperty(unit, kAudioOutputUnitProperty_EnableIO, kAudioUnitScope_Output, 0, &disable, &size) != noErr || disable)
        return HAL_FAILURE;
    AudioStreamBasicDescription hardware;
    size = sizeof hardware;
    if (AudioUnitGetProperty(unit, kAudioUnitProperty_StreamFormat, kAudioUnitScope_Input, 1, &hardware, &size) != noErr) return HAL_FAILURE;
    // AUHAL binds the live device at its current rate. Never retune a device or change the system default.
    if (fabs(hardware.mSampleRate - rate) > 0.001 || hardware.mChannelsPerFrame < capture->channels) return BAD_FORMAT;
    UInt32 frame_bytes = capture->channels * sizeof(int16_t);
    AudioStreamBasicDescription pcm = {.mSampleRate = rate, .mFormatID = kAudioFormatLinearPCM,
        .mFormatFlags = kAudioFormatFlagIsSignedInteger | kAudioFormatFlagIsPacked | (big_endian ? kAudioFormatFlagIsBigEndian : 0),
        .mBytesPerPacket = frame_bytes, .mFramesPerPacket = 1, .mBytesPerFrame = frame_bytes,
        .mChannelsPerFrame = capture->channels, .mBitsPerChannel = 16};
    if (AudioUnitSetProperty(unit, kAudioUnitProperty_StreamFormat, kAudioUnitScope_Output, 1, &pcm, sizeof pcm) != noErr)
        return BAD_FORMAT;
    if (hardware.mChannelsPerFrame != capture->channels) {
        SInt32 map[64];
        for (UInt32 channel = 0; channel < capture->channels; ++channel) map[channel] = (SInt32)channel;
        if (AudioUnitSetProperty(unit, kAudioOutputUnitProperty_ChannelMap, kAudioUnitScope_Output, 1, map,
                                 capture->channels * sizeof *map) != noErr) return BAD_FORMAT;
    }
    size = sizeof capture->max_frames;
    if (AudioUnitGetProperty(unit, kAudioUnitProperty_MaximumFramesPerSlice, kAudioUnitScope_Global, 0, &capture->max_frames, &size) != noErr ||
        !capture->max_frames || capture->max_frames > MAX_FRAMES) return BAD_FORMAT;
    size_t bytes = (size_t)capture->capacity * capture->max_frames * frame_bytes;
    capture->pcm = calloc(1, bytes);
    if (!capture->pcm || !atomic_is_lock_free(&capture->head) || !atomic_is_lock_free(&capture->discontinuity)) return HAL_FAILURE;
    // Touch each page off the callback thread before Core Audio can write it.
    for (size_t offset = 0; offset < bytes; offset += (size_t)getpagesize()) ((volatile unsigned char *)capture->pcm)[offset] = 0;
    AURenderCallbackStruct callback = {receive, capture};
    if (AudioUnitSetProperty(unit, kAudioOutputUnitProperty_SetInputCallback, kAudioUnitScope_Global, 0, &callback, sizeof callback) != noErr ||
        AudioUnitInitialize(unit) != noErr) return HAL_FAILURE;
    return SUCCESS;
}

static int capture_input(const char *uid, Float64 rate, UInt32 channels, UInt32 blocks, bool big_endian) {
    AudioObjectID device = resolve_uid(uid);
    if (device == kAudioObjectUnknown) return MISSING_INPUT;
    struct Capture capture = {.channels = channels, .capacity = blocks};
    enum Result result = open_input(&capture, device, uid, rate, big_endian);
    if (result == SUCCESS) {
        int command = EOF;
        if (puts("TGA1") >= 0 && fflush(stdout) == 0) command = getchar();
        if (command == 'g') {
            if (AudioOutputUnitStart(capture.unit) != noErr) result = HAL_FAILURE;
            else {
                result = stream_pcm(&capture);
                if (AudioOutputUnitStop(capture.unit) != noErr) result = HAL_FAILURE;
            }
        }
        if (AudioUnitUninitialize(capture.unit) != noErr) result = HAL_FAILURE;
    }
    if (capture.unit && AudioComponentInstanceDispose(capture.unit) != noErr) result = HAL_FAILURE;
    free(capture.pcm);
    return result;
}

int main(int argc, char **argv) {
    signal(SIGPIPE, SIG_IGN);
    if (argc == 2 && !strcmp(argv[1], "list")) return list_inputs();
    if (argc != 7 || strcmp(argv[1], "capture")) return BAD_ARGUMENT;
    char *end;
    double rate = strtod(argv[3], &end);
    if (*end || !isfinite(rate) || rate < 8000 || rate > 192000) return BAD_ARGUMENT;
    long channels = strtol(argv[4], &end, 10);
    if (*end || channels < 1 || channels > 64) return BAD_ARGUMENT;
    long blocks = strtol(argv[5], &end, 10);
    if (*end || blocks < 2 || blocks > MAX_BLOCKS) return BAD_ARGUMENT;
    const bool big_endian = !strcmp(argv[6], "be");
    if (!big_endian && strcmp(argv[6], "le")) return BAD_ARGUMENT;
    return capture_input(argv[2], rate, (UInt32)channels, (UInt32)blocks, big_endian);
}
