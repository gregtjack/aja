// Included once in the generated C translation unit. Raylib owns the pointer
// fields; only typed keys cross into Aja. All calls run on the main thread.
#include <string.h>
#include <raylib.h>
#include <rlgl.h>
#include <stdint.h>
#include <stdlib.h>
#include <limits.h>

typedef enum { AR_EMPTY, AR_MESH, AR_MODEL, AR_SHADER, AR_CLIPS, AR_SOUND, AR_MUSIC } ArKind;
typedef struct {
    uint64_t key;
    ArKind kind;
    union {
        Mesh mesh;
        Model model;
        Shader shader;
        struct { ModelAnimation *items; int count; } clips;
        Sound sound;
        Music music;
    };
} ArSlot;

// Reuse slots but never keys. Zero denotes failure. Don't keep a slot pointer
// across ar_store: growing the table can move it.
static ArSlot *ar_slots;
static uint32_t ar_count, ar_generation;
static uint64_t ar_active_shader;

static ArSlot *ar_get(uint64_t key, ArKind kind) {
    uint32_t i = (uint32_t)key;
    if (!key || i >= ar_count) return NULL;
    ArSlot *s = &ar_slots[i];
    return s->key == key && s->kind == kind ? s : NULL;
}

static uint64_t ar_store(ArSlot value) {
    if (ar_generation == UINT32_MAX) abort();
    uint32_t i = 0;
    while (i < ar_count && ar_slots[i].kind != AR_EMPTY) i++;
    if (i == ar_count) {
        ArSlot *slots = realloc(ar_slots, (size_t)(i + 1)*sizeof(ArSlot));
        if (!slots) abort();
        ar_slots = slots;
        ar_count++;
    }
    value.key = ((uint64_t)++ar_generation << 32) | i;
    ar_slots[i] = value;
    return value.key;
}

static void ar_end_shader(void) {
    EndShaderMode();
    ar_active_shader = 0;
}

// Raylib's UnloadModel frees material maps, but leaves their textures to
// the caller. The adapter owns file-loaded textures; a shader is borrowed.
static void ar_unload_model(Model model) {
    for (int i = 0; i < model.materialCount; i++) {
        MaterialMap *maps = model.materials[i].maps;
        if (!maps) continue;
        for (int j = 0; j <= MATERIAL_MAP_BRDF; j++) {
            Texture2D t = maps[j].texture;
            if (!t.id || t.id == rlGetTextureIdDefault()) continue;
            // Several materials may reference one texture.
            for (int k = i; k < model.materialCount; k++) {
                MaterialMap *other = model.materials[k].maps;
                if (!other) continue;
                for (int m = 0; m <= MATERIAL_MAP_BRDF; m++) {
                    if (other[m].texture.id == t.id) other[m].texture.id = 0;
                }
            }
            UnloadTexture(t);
        }
    }
    UnloadModel(model);
}

static void ar_drop(uint64_t key) {
    uint32_t i = (uint32_t)key;
    if (!key || i >= ar_count || ar_slots[i].key != key) return;
    ArSlot *s = &ar_slots[i];
    switch (s->kind) {
        case AR_MESH: UnloadMesh(s->mesh); break;
        case AR_MODEL: ar_unload_model(s->model); break;
        case AR_CLIPS: UnloadModelAnimations(s->clips.items, s->clips.count); break;
        case AR_SOUND: UnloadSound(s->sound); break;
        case AR_MUSIC: UnloadMusicStream(s->music); break;
        case AR_SHADER:
            if (ar_active_shader == key) ar_end_shader();
            // Materials borrow the shader, including its locations pointer.
            for (uint32_t j = 0; j < ar_count; j++) {
                if (ar_slots[j].kind != AR_MODEL) continue;
                Model *m = &ar_slots[j].model;
                for (int k = 0; k < m->materialCount; k++) {
                    Shader *sh = &m->materials[k].shader;
                    if (sh->id == s->shader.id)
                        *sh = (Shader){ rlGetShaderIdDefault(), rlGetShaderLocsDefault() };
                }
            }
            UnloadShader(s->shader);
            break;
        case AR_EMPTY: return;
    }
    *s = (ArSlot){0};
}

static void ar_close_window(void) {
    for (uint32_t i = 0; i < ar_count; i++) ar_drop(ar_slots[i].key);
    free(ar_slots);
    ar_slots = NULL;
    ar_count = 0;
    CloseWindow();
}

static uint64_t ar_model(Model model) {
    if (!IsModelValid(model)) { ar_unload_model(model); return 0; }
    return ar_store((ArSlot){ .kind = AR_MODEL, .model = model });
}
static uint64_t ar_load_model(const char *path) { return ar_model(LoadModel(path)); }
static bool ar_model_valid(uint64_t key) { return ar_get(key, AR_MODEL) != NULL; }
static BoundingBox ar_model_bounds(uint64_t key) {
    ArSlot *s = ar_get(key, AR_MODEL);
    return s ? GetModelBoundingBox(s->model) : (BoundingBox){0};
}
static void ar_draw(uint64_t key, Vector3 pos, Vector3 axis, float angle, Vector3 scale, Color tint, bool wires) {
    ArSlot *s = ar_get(key, AR_MODEL);
    if (!s) return;
    if (wires) DrawModelWiresEx(s->model, pos, axis, angle, scale, tint);
    else DrawModelEx(s->model, pos, axis, angle, scale, tint);
}
static bool ar_model_shader(uint64_t key, uint64_t shader) {
    ArSlot *s = ar_get(key, AR_MODEL), *sh = ar_get(shader, AR_SHADER);
    if (!s || !sh) return false;
    for (int i = 0; i < s->model.materialCount; i++) s->model.materials[i].shader = sh->shader;
    return true;
}

static uint64_t ar_mesh(Mesh mesh) {
    if (!mesh.vertices || !mesh.vertexCount) { UnloadMesh(mesh); return 0; }
    return ar_store((ArSlot){ .kind = AR_MESH, .mesh = mesh });
}
static uint64_t ar_cube(float x, float y, float z) { return ar_mesh(GenMeshCube(x,y,z)); }
static uint64_t ar_sphere(float r, int rings, int slices) {
    if (rings < 3 || slices < 3 || (int64_t)rings*slices > 1000000) return 0;
    return ar_mesh(GenMeshSphere(r,rings,slices));
}
static uint64_t ar_plane(float w, float h, int x, int z) {
    if (x < 1 || z < 1 || (x+1LL)*(z+1LL) > 65536) return 0;
    return ar_mesh(GenMeshPlane(w,h,x,z));
}
static bool ar_mesh_valid(uint64_t key) { return ar_get(key, AR_MESH) != NULL; }
static BoundingBox ar_mesh_bounds(uint64_t key) {
    ArSlot *s = ar_get(key, AR_MESH);
    return s ? GetMeshBoundingBox(s->mesh) : (BoundingBox){0};
}
static uint64_t ar_mesh_model(uint64_t key) {
    ArSlot *s = ar_get(key, AR_MESH);
    if (!s || !s->mesh.vboId) return 0;
    // LoadModelFromMesh takes ownership of the same arrays and GPU buffers.
    Model model = LoadModelFromMesh(s->mesh);
    *s = (ArSlot){0};
    return ar_model(model);
}

// Triangle lists are copied into Raylib-allocated buffers, never borrowed
// from Aja.
static uint64_t ar_vertices(int64_t n) {
    // Raylib's GPU upload APIs take signed byte counts.
    if (n <= 0 || n%3 || n > (int64_t)(INT_MAX/(3*sizeof(float)))) return 0;
    Mesh m = {0};
    m.vertexCount = (int)n;
    m.triangleCount = (int)(n/3);
    m.vertices = MemAlloc(n*3*sizeof(float));
    m.normals = MemAlloc(n*3*sizeof(float));
    m.texcoords = MemAlloc(n*2*sizeof(float));
    m.colors = MemAlloc(n*4);
    if (!m.vertices || !m.normals || !m.texcoords || !m.colors) { UnloadMesh(m); return 0; }
    return ar_mesh(m);
}
// Whole attribute arrays, as Aja's Array arguments arrive: each a C array
// with one element per vertex. A missing attribute gets no buffer, on the
// CPU or the GPU: a shader that reads it sees Raylib's default instead,
// normals (0, 0, 1), texture coordinates zero and colors white.
_Static_assert(sizeof(Vector3) == 3*sizeof(float), "Vector3 is three floats");
_Static_assert(sizeof(Vector2) == 2*sizeof(float), "Vector2 is two floats");
_Static_assert(sizeof(Color) == 4, "Color is four bytes");
static uint64_t ar_mesh_arrays(int64_t n, const Vector3 *p, const Vector3 *normals, bool has_normals,
                               const Vector2 *uv, bool has_uv, const Color *colors, bool has_colors) {
    uint64_t key = ar_vertices(n);
    ArSlot *s = ar_get(key, AR_MESH);
    if (!s) return 0;
    Mesh *m = &s->mesh;
    memcpy(m->vertices, p, n*sizeof(Vector3));
    // UploadMesh skips null attributes and sets their default values.
    if (has_normals) memcpy(m->normals, normals, n*sizeof(Vector3));
    else { MemFree(m->normals); m->normals = NULL; }
    if (has_uv) memcpy(m->texcoords, uv, n*sizeof(Vector2));
    else { MemFree(m->texcoords); m->texcoords = NULL; }
    if (has_colors) memcpy(m->colors, colors, n*sizeof(Color));
    else { MemFree(m->colors); m->colors = NULL; }
    UploadMesh(m, false);
    if (!m->vboId) { ar_drop(key); return 0; }
    return key;
}
static uint64_t ar_shader(const char *vs, const char *fs, bool memory) {
    if (!*vs && !*fs) return 0;
    if (!*vs) vs = NULL;
    if (!*fs) fs = NULL;
    if (!memory && ((vs && !FileExists(vs)) || (fs && !FileExists(fs)))) return 0;
    Shader sh = memory ? LoadShaderFromMemory(vs,fs) : LoadShader(vs,fs);
    // Raylib can fall back to its shared default program after a compile error.
    if (!IsShaderValid(sh) || sh.id == rlGetShaderIdDefault()) {
        // 5.5 may allocate locations even for a fallback; 6.x can share them.
        if (sh.locs && sh.locs != rlGetShaderLocsDefault()) MemFree(sh.locs);
        return 0;
    }
    return ar_store((ArSlot){ .kind = AR_SHADER, .shader = sh });
}
static bool ar_shader_valid(uint64_t key) { return ar_get(key, AR_SHADER) != NULL; }
static void ar_begin_shader(uint64_t key) {
    ArSlot *s = ar_get(key, AR_SHADER);
    if (s) { BeginShaderMode(s->shader); ar_active_shader = key; }
}
static int ar_location(uint64_t key, const char *name) {
    ArSlot *s = ar_get(key, AR_SHADER);
    return s ? GetShaderLocation(s->shader, name) : -1;
}
static void ar_uniform(uint64_t key, int loc, const void *value, int type) {
    ArSlot *s = ar_get(key, AR_SHADER);
    if (s && loc >= 0) SetShaderValue(s->shader, loc, value, type);
}
static void ar_float(uint64_t key, int loc, float x) { ar_uniform(key, loc, &x, SHADER_UNIFORM_FLOAT); }
static void ar_int(uint64_t key, int loc, int x) { ar_uniform(key, loc, &x, SHADER_UNIFORM_INT); }
static void ar_vec2(uint64_t key, int loc, Vector2 v) { ar_uniform(key, loc, &v, SHADER_UNIFORM_VEC2); }
static void ar_vec3(uint64_t key, int loc, Vector3 v) { ar_uniform(key, loc, &v, SHADER_UNIFORM_VEC3); }
static void ar_vec4(uint64_t key, int loc, Vector4 v) { ar_uniform(key, loc, &v, SHADER_UNIFORM_VEC4); }
static void ar_matrix(uint64_t key, int loc, Matrix m) {
    ArSlot *s = ar_get(key, AR_SHADER);
    if (s && loc >= 0) SetShaderValueMatrix(s->shader, loc, m);
}
static void ar_texture(uint64_t key, int loc, Texture2D t) {
    ArSlot *s = ar_get(key, AR_SHADER);
    if (s && loc >= 0) SetShaderValueTexture(s->shader, loc, t);
}

static uint64_t ar_animations(const char *path) {
    int count = 0;
    ModelAnimation *items = LoadModelAnimations(path, &count);
    if (!items) return 0;
    if (count <= 0) { UnloadModelAnimations(items, 0); return 0; }
    return ar_store((ArSlot){ .kind = AR_CLIPS, .clips = { items, count } });
}
static int ar_clip_count(uint64_t key) {
    ArSlot *s = ar_get(key, AR_CLIPS);
    return s ? s->clips.count : 0;
}
static ModelAnimation *ar_clip(uint64_t key, int index) {
    ArSlot *s = ar_get(key, AR_CLIPS);
    return s && index >= 0 && index < s->clips.count ? &s->clips.items[index] : NULL;
}
static int ar_frames(uint64_t key, int index) {
    ModelAnimation *clip = ar_clip(key, index);
#if RAYLIB_VERSION_MAJOR >= 6
    return clip && clip->keyframePoses ? clip->keyframeCount : 0;
#else
    return clip && clip->framePoses ? clip->frameCount : 0;
#endif
}
static bool ar_compatible(uint64_t model, uint64_t key, int index) {
    ArSlot *s = ar_get(model, AR_MODEL);
    ModelAnimation *clip = ar_clip(key, index);
    if (!s || !clip || !clip->boneCount || ar_frames(key,index) <= 0) return false;
#if RAYLIB_VERSION_MAJOR < 6
    // Raylib 5 CPU skinning dereferences these arrays for every mesh.
    if (!clip->bones || !s->model.bones || !s->model.bindPose) return false;
    for (int i = 0; i < s->model.meshCount; i++) {
        Mesh *m = &s->model.meshes[i];
        if (!m->animVertices || !m->boneIds || !m->boneWeights || !m->boneMatrices) return false;
    }
#endif
    return IsModelAnimationValid(s->model, *clip);
}
static bool ar_update(uint64_t model, uint64_t key, int index, int frame) {
    if (frame < 0 || frame >= ar_frames(key,index) || !ar_compatible(model,key,index)) return false;
    UpdateModelAnimation(ar_get(model, AR_MODEL)->model, *ar_clip(key,index), frame);
    return true;
}

// Audio. Sounds and music streams need an open device, so loading fails
// without one, and closing the device unloads every sound and stream first.
static void ar_close_audio(void) {
    for (uint32_t i = 0; i < ar_count; i++) {
        if (ar_slots[i].kind == AR_SOUND || ar_slots[i].kind == AR_MUSIC) ar_drop(ar_slots[i].key);
    }
    if (IsAudioDeviceReady()) CloseAudioDevice();
}

static uint64_t ar_sound(Sound sound) {
    if (!IsSoundValid(sound)) { UnloadSound(sound); return 0; }
    return ar_store((ArSlot){ .kind = AR_SOUND, .sound = sound });
}
static uint64_t ar_load_sound(const char *path) {
    if (!IsAudioDeviceReady() || !FileExists(path)) return 0;
    return ar_sound(LoadSound(path));
}
// Mono samples in -1..1, as Aja's Array<f32> arrives. Raylib converts them
// into its own buffer, so the array is only borrowed for the call.
static uint64_t ar_sound_samples(int64_t n, const float *samples, int rate) {
    if (!IsAudioDeviceReady() || n <= 0 || n > INT_MAX || rate <= 0) return 0;
    Wave wave = { .frameCount = (unsigned int)n, .sampleRate = (unsigned int)rate,
                  .sampleSize = 32, .channels = 1, .data = (void *)samples };
    return ar_sound(LoadSoundFromWave(wave));
}
static bool ar_sound_valid(uint64_t key) { return ar_get(key, AR_SOUND) != NULL; }
// One switch for the operations without arguments, so each needs no adapter.
typedef enum { AR_PLAY, AR_STOP, AR_PAUSE, AR_RESUME } ArPlayback;
static void ar_sound_do(uint64_t key, int op) {
    ArSlot *s = ar_get(key, AR_SOUND);
    if (!s) return;
    switch (op) {
        case AR_PLAY: PlaySound(s->sound); break;
        case AR_STOP: StopSound(s->sound); break;
        case AR_PAUSE: PauseSound(s->sound); break;
        case AR_RESUME: ResumeSound(s->sound); break;
    }
}
static bool ar_sound_playing(uint64_t key) {
    ArSlot *s = ar_get(key, AR_SOUND);
    return s && IsSoundPlaying(s->sound);
}
typedef enum { AR_VOLUME, AR_PITCH, AR_PAN } ArControl;
// Aja always uses -1 (left) to 1 (right); Raylib 5 centers pan on 0.5.
static float ar_pan(float pan) {
    pan = pan < -1 ? -1 : pan > 1 ? 1 : pan;
#if RAYLIB_VERSION_MAJOR < 6
    return pan * 0.5f + 0.5f;
#else
    return pan;
#endif
}
static void ar_sound_set(uint64_t key, int control, float value) {
    ArSlot *s = ar_get(key, AR_SOUND);
    if (!s) return;
    switch (control) {
        case AR_VOLUME: SetSoundVolume(s->sound, value); break;
        case AR_PITCH: if (value > 0) SetSoundPitch(s->sound, value); break;
        case AR_PAN: SetSoundPan(s->sound, ar_pan(value)); break;
    }
}

static uint64_t ar_load_music(const char *path) {
    if (!IsAudioDeviceReady() || !FileExists(path)) return 0;
    Music music = LoadMusicStream(path);
    if (!IsMusicValid(music)) { UnloadMusicStream(music); return 0; }
    return ar_store((ArSlot){ .kind = AR_MUSIC, .music = music });
}
static bool ar_music_valid(uint64_t key) { return ar_get(key, AR_MUSIC) != NULL; }
static void ar_music_do(uint64_t key, int op) {
    ArSlot *s = ar_get(key, AR_MUSIC);
    if (!s) return;
    switch (op) {
        case AR_PLAY: PlayMusicStream(s->music); break;
        case AR_STOP: StopMusicStream(s->music); break;
        case AR_PAUSE: PauseMusicStream(s->music); break;
        case AR_RESUME: ResumeMusicStream(s->music); break;
    }
}
static void ar_music_update(uint64_t key) {
    ArSlot *s = ar_get(key, AR_MUSIC);
    if (s) UpdateMusicStream(s->music);
}
static bool ar_music_playing(uint64_t key) {
    ArSlot *s = ar_get(key, AR_MUSIC);
    return s && IsMusicStreamPlaying(s->music);
}
static void ar_music_set(uint64_t key, int control, float value) {
    ArSlot *s = ar_get(key, AR_MUSIC);
    if (!s) return;
    switch (control) {
        case AR_VOLUME: SetMusicVolume(s->music, value); break;
        case AR_PITCH: if (value > 0) SetMusicPitch(s->music, value); break;
        case AR_PAN: SetMusicPan(s->music, ar_pan(value)); break;
    }
}
static void ar_music_loop(uint64_t key, bool looping) {
    ArSlot *s = ar_get(key, AR_MUSIC);
    if (s) s->music.looping = looping;
}
static void ar_music_seek(uint64_t key, float seconds) {
    ArSlot *s = ar_get(key, AR_MUSIC);
    if (s && seconds >= 0 && seconds <= GetMusicTimeLength(s->music)) SeekMusicStream(s->music, seconds);
}
static float ar_music_length(uint64_t key) {
    ArSlot *s = ar_get(key, AR_MUSIC);
    return s ? GetMusicTimeLength(s->music) : 0;
}
static float ar_music_played(uint64_t key) {
    ArSlot *s = ar_get(key, AR_MUSIC);
    return s ? GetMusicTimePlayed(s->music) : 0;
}
